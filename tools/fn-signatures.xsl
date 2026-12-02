<?xml version="1.0" encoding="UTF-8"?>
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:fs="urn:x-cl-xml-vocabularies:fn-signatures"
    xpath-default-namespace="http://www.w3.org/1999/xhtml"
    exclude-result-prefixes="xs fs"
    version="3.0">

  <!-- tools/fn-signatures.xsl — the F&O function signature table,
       read out of the specification's own markup.

       WHY THIS EXISTS. XPath 3.1 §3.1.5.2, the function conversion
       rules, is a total arrow from (argument value, expected
       SequenceType) to either a converted value or err:XPTY0004. The
       engine had the arrow — CONVERT-FN-VALUE / CONVERT-FN-ITEM in
       src/eval/eval.lisp implement the pipeline, cardinality check
       included — and no way to feed it, because a call to a BUILT-IN
       function has no declared SequenceType anywhere in the engine.
       What stood in for one was `*FN-ARG-CONVENTIONS*`: a hand-curated
       alist of coarse keywords (:node, :atomic, :item*, :integer)
       whose default, :atomic, converts and never refuses. So the
       refusal the spec requires could not be reached from the door
       most calls come through.

       tools/fn-signature-conformance.lisp's own header records two bug
       classes that regenerated out of that table being hand-curated —
       node-atomization (2026-06-12) and :atomic-doesn't-cast
       (2026-08-26), where "a manifest row that stops short does not
       read as a gap; it reads as a pass". A derived table retires the
       class: a position nobody thought about still gets F&O's type.

       WHAT IT READS. F&O 3.1 marks every signature up structurally:

         <div class="proto"><code class="function">fn:has-children</code>
           (<code class="arg">$node</code><code class="as"> as </code>
            <code class="type">node()?</code>)
           <code class="as"> as </code>
           <code class="return-type">xs:boolean</code></div>

       so (function, arity) -> (per-position SequenceType, return type)
       is a read, not an interpretation. XPath 3.1 and XQuery 3.1 carry
       ZERO protos, measured — F&O is the whole source.

       THREE WAYS TO LOSE ROWS FROM THIS ONE CONVENTION, all measured
       on 2026-08-31 while scoping, all silent, and each is an
       assertion below rather than a comment.

       (1) THE POPULATION IS 402, NOT 493. The census target that
       commissioned this said "493 class='proto' divs, each a fully
       structured signature". 493 is the count of proto-CLASSED
       ELEMENTS: 402 <div> plus 91 <table>, and every one of the 91
       tables is nested INSIDE its own wrapper div — a table is the
       layout a LONG signature gets, not a signature of its own. So
       `//*[@class='proto']` double-counts and `//div[@class='proto']`
       is right only by accident. This walks the OUTERMOST proto and
       asserts the arithmetic: outermost + nested = all.

       (2) THE CODE ELEMENTS ARE DESCENDANTS, NOT CHILDREN. In the 91
       table-form signatures the name and the arg/type pairs sit inside
       <td>s. A child-axis select emits those rows NAMELESS with zero
       arguments — `fn:error/3` came out as an empty name, one
       plausible-looking row in 402. Hence the empty-name assertion.

       (3) @class IS MULTI-VALUED. A long function name is marked
       `class="small function"`, and likewise `small arg`, `small
       type`, `small return-type` — a PRESENTATION token orthogonal to
       the semantic one. An `@class='function'` equality test misses
       all nine of them (op:divide-yearMonthDuration-by-yearMonthDuration
       and its siblings) with descendant axes already in place. Every
       class test here is tokenized membership.

       NOTHING IS FILTERED, deliberately, and the prefix is carried so
       the consumer can. 402 protos are 230 fn:, 66 op:, 50 xs:, 21
       array:, 14 math:, 11 map:, 10 eg:. Only fn/math/map/array are
       callable by name and so subject to the function conversion
       rules; op: are operator functions (§3.5's door), xs: are
       constructor functions (§3.14.2's door), eg: are §14's
       non-normative examples, and three fn: rows in §1.4 are the
       NOTATION being explained rather than functions that exist
       (fn:function-name with a literal `parameter-type`, and an
       fn:median F&O 3.1 does not define). Deciding any of that here
       would be this stylesheet exporting its own judgment as the
       document's — the rule tools/error-raise-sites.xsl states for the
       same reason. The consumer filters on data that is present.

       THE CONTEXT-ITEM COLUMN CARRIES ONE VERBATIM NORMATIVE SENTENCE,
       and finding the right sentence took two wrong ones. F&O states
       per function that an omitted argument defaults to the context
       item, and the refusal that goes with it, in prose — so the
       question is which words to test for.

         "defaults to the context item"   matches 8 of the 33 sections
           that declare a zero-arity signature, and misses fn:string,
           fn:base-uri, fn:namespace-uri, fn:root, fn:path, fn:number,
           fn:string-length and fn:normalize-space, all of which do
           exactly that in other words. A paraphrase test UNDER-counts,
           and an under-count here is a refusal silently not made.

         "context item" anywhere in the section  separates all 33
           correctly and is still the wrong test, because it is a proxy.
           It typed fn:string-length()'s context item as its 1-arity
           argument, xs:string? — and fn:string-length() is
           fn:string-length(fn:string(.)), not fn:string-length(.), so
           `1 ! fn:string-length()` started raising XPTY0004 for a call
           the specification defines. Caught by a positive control, not
           by the refusal cells; a proxy that separates the set you
           looked at can still be about the wrong thing.

       What is emitted instead is the sentence that STATES THE REFUSAL:

         "If the context item is not a node, type error [err:XPTY0004]."

       Fifteen sections carry it, in exactly those words, with no
       variation at all — fn:node-name, fn:nilled, fn:base-uri,
       fn:document-uri, fn:name, fn:local-name, fn:namespace-uri,
       fn:lang, fn:root, fn:path, fn:has-children, fn:id,
       fn:element-with-id, fn:idref, fn:generate-id. It excludes exactly
       the five the proxy got wrong (fn:string, fn:string-length,
       fn:normalize-space, fn:number, fn:data all admit a non-node
       context item) and the four that have nothing to do with the focus
       (fn:error, fn:collection, fn:uri-collection,
       fn:random-number-generator). This is a MEASUREMENT — does this
       section contain this sentence — and the consumer composes it with
       the arity facts to get the rule; see BUILD-FN-SIGNATURE-INDEX.

       RUNS ON THE SEMANTIC DOCUMENT (specs/to-semantic-xhtml.xsl),
       which is what puts a section's id ON the section; in the raw
       source the id is an empty <a id=""/> inside a heading with no
       ancestor to ask. -->

  <xsl:output method="text" encoding="UTF-8"/>
  <xsl:param name="spec-key" as="xs:string" select="'fn-31'"/>

  <xsl:variable name="nl" select="'&#10;'"/>

  <xsl:function name="fs:lisp-string" as="xs:string">
    <xsl:param name="v" as="xs:string"/>
    <xsl:sequence select="concat('&quot;',
        replace(replace($v, '\\', '\\\\'), '&quot;', '\\&quot;'), '&quot;')"/>
  </xsl:function>

  <!-- Tokenized class membership. Never `@class = $c`: see (3) above. -->
  <xsl:function name="fs:cls" as="xs:boolean">
    <xsl:param name="e" as="element()"/>
    <xsl:param name="c" as="xs:string"/>
    <xsl:sequence select="$c = tokenize(normalize-space(string($e/@class)), ' ')"/>
  </xsl:function>

  <!-- A signature's text runs through &#160; and stray line breaks;
       the type as WRITTEN is what the consumer parses, so it is
       squeezed but never otherwise touched. -->
  <xsl:function name="fs:type" as="xs:string">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="normalize-space(translate(string($e), '&#160;', ' '))"/>
  </xsl:function>

  <xsl:function name="fs:section" as="xs:string">
    <xsl:param name="n" as="node()?"/>
    <xsl:sequence
        select="string($n/ancestor::*[(self::section or self::body) and @id][1]/@id)"/>
  </xsl:function>

  <xsl:template match="/">
    <xsl:variable name="tagged" select="//*[fs:cls(., 'proto')]"/>
    <xsl:variable name="protos"
        select="$tagged[not(ancestor::*[fs:cls(., 'proto')])]"/>
    <xsl:variable name="nested"
        select="$tagged[ancestor::*[fs:cls(., 'proto')]]"/>

    <!-- CLOSURE (1): every proto-classed element is either an
         outermost signature or nested inside one. If a third kind
         ever appears the table would quietly cover part of the
         document, which reads exactly like covering all of it. -->
    <xsl:if test="count($protos) + count($nested) != count($tagged)">
      <xsl:message terminate="yes"
        select="concat('fn-signatures: ', $spec-key, ' has ', count($tagged),
                       ' proto-classed elements but ', count($protos), ' outermost + ',
                       count($nested), ' nested — the partition does not close.')"/>
    </xsl:if>

    <xsl:value-of select="concat('  (:', $spec-key, $nl)"/>
    <xsl:value-of select="concat('   ;; ', count($protos), ' signatures (',
                                 count($nested),
                                 ' of them written as a nested layout table); ',
                                 count(distinct-values(
                                   $protos/descendant::code[fs:cls(., 'function')][1]/string())),
                                 ' distinct names.', $nl)"/>

    <xsl:for-each select="$protos">
      <xsl:sort select="string(descendant::code[fs:cls(., 'function')][1])"/>
      <xsl:sort select="count(descendant::code[fs:cls(., 'arg')])"/>
      <xsl:variable name="qname"
          select="normalize-space(string(descendant::code[fs:cls(., 'function')][1]))"/>
      <xsl:variable name="args" select="descendant::code[fs:cls(., 'arg')]"/>
      <xsl:variable name="types" select="descendant::code[fs:cls(., 'type')]"/>
      <xsl:variable name="ret" select="descendant::code[fs:cls(., 'return-type')][1]"/>

      <!-- CLOSURE (2) and (3), ASSERTED OVER THE VARIABLES THE ROW IS
           BUILT FROM, which is the whole point and was learned the hard
           way. Both checks used to live above this loop with their own
           independent selects, and the falsification variant that moved
           the row's `$args` to the child axis PASSED THEM — because they
           were still looking at descendants. An assertion that
           re-derives its own operand does not guard the emission; it
           guards a second expression that happens to agree today.

           (2) A signature with no function name is the child-axis
           defect, and it emits a row that looks like every other one:
           `fn:error/3` came out as an empty name, one plausible row
           among 402.

           (3) One declared type per declared argument. F&O 3.1 holds
           this for all 402; a document where it did not would misalign
           every position after the gap, which is the one defect a
           signature table must never have. -->
      <xsl:if test="$qname = ''">
        <xsl:message terminate="yes"
          select="concat('fn-signatures: ', $spec-key,
                         ' emitted a signature with no function name — ',
                         normalize-space(.))"/>
      </xsl:if>
      <xsl:if test="count($args) != count($types)">
        <xsl:message terminate="yes"
          select="concat('fn-signatures: ', $spec-key, ' emitted ', count($args),
                         ' argument(s) but ', count($types), ' type(s) for ',
                         $qname, ' — ', normalize-space(.))"/>
      </xsl:if>
      <xsl:variable name="section"
          select="ancestor::*[(self::section or self::body) and @id][1]"/>
      <xsl:value-of select="concat(
        '   (', fs:lisp-string(substring-before(concat($qname, ':'), ':')),
        ' ', fs:lisp-string(substring-after($qname, ':')),
        ' ', count($args),
        ' ', (if (exists(descendant::*[fs:cls(., 'varargs')])) then 'T' else 'NIL'),
        ' ', (if (exists($ret)) then fs:lisp-string(fs:type($ret)) else 'NIL'),
        ' ', fs:lisp-string(fs:section(.)),
        ' ', (if (contains(string($section),
                           'If the context item is not a node, type error'))
              then 'T' else 'NIL'),
        ' (', string-join(for $t in $types return fs:lisp-string(fs:type($t)), ' '),
        '))', $nl)"/>
    </xsl:for-each>

    <xsl:value-of select="concat('   )', $nl)"/>
  </xsl:template>

</xsl:stylesheet>
