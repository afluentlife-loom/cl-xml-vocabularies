<?xml version="1.0" encoding="UTF-8"?>
<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:b2="urn:x-cl-xml-vocabularies:b2-arith"
    xpath-default-namespace="http://www.w3.org/1999/xhtml"
    exclude-result-prefixes="xs b2"
    version="3.0">

  <!-- tools/b2-arith.xsl — XPath 3.1 appendix B.2's ARITHMETIC half,
       read out of the specification's own markup.

       WHY THIS EXISTS. src/types/compare-table.lisp already holds B.2
       as data — but only the COMPARISON half (+b2-eq+, +b2-ord+).
       B.2 is one table and it declares both halves: for every
       (operator, operand type, operand type) it names the F&O function
       that implements it, or names nothing, and naming nothing is
       err:XPTY0004. The arithmetic half had no table, and the
       arithmetic dispatch had no way to ask the question.

       Measured 2026-08-31, the 20 QT3 cases this closes are all one
       shape: every datetime-arithmetic CLOS method in the engine
       specialises on the BASE class XPATH-DURATION, which admits all
       three duration types, where B.2 declares rows only for the two
       SUBTYPES and never for xs:duration itself. So
       `xs:date("1997-01-01") + xs:duration("P1D")` answered 1997-01-02
       and `xs:time("08:01:23") + xs:yearMonthDuration("P1Y")` answered
       08:01:23 — the time unchanged. Not a missing refusal; a wrong
       answer. Same shape REQUIRE-MATCHED-DURATION-KIND already names
       for duration+duration: "the CLOS method's SIGNATURE admits a
       pair the declared table does not".

       The unary rows matter for the same reason and are two lines of
       the same table: `+ A` and `- A` are declared for `numeric` ONLY,
       so `+"a string"` and `+xs:date('2007-11-29')` are XPTY0004 —
       both of which this engine answered by returning the operand.

       WHY IT EMITS LISP: same reason as tools/spec-sections.xsl — the
       consumer is a Lisp table beside the dispatch that reads it, and
       a generated Lisp source is what ASDF compiles for free. -->

  <xsl:output method="text" encoding="UTF-8"/>
  <xsl:param name="spec-key" select="'xpath-31'"/>
  <xsl:variable name="nl" select="'&#10;'"/>

  <xsl:function name="b2:cell" as="xs:string">
    <xsl:param name="c" as="node()"/>
    <xsl:value-of select="normalize-space(string($c))"/>
  </xsl:function>

  <xsl:function name="b2:lisp-string" as="xs:string">
    <xsl:param name="s" as="xs:string"/>
    <xsl:value-of select="concat('&quot;',
                                 replace(replace($s, '\\', '\\\\'), '&quot;', '\\&quot;'),
                                 '&quot;')"/>
  </xsl:function>

  <xsl:template match="/">
    <!-- normalize-space, not string equality: the tracked XPath 3.1 source
         is built by cl-html5-parser since 2026-09-02, and that port places
         the whitespace following a closed </caption> INSIDE the caption
         (libxml2 placed it after). Exact equality found 0 of the two
         tables the day the converter landed; this is the repair. -->
    <!-- XPath 4.0 moved the arithmetic half out of appendix B.2 into §4.9
         Arithmetic Expressions, as two tables captioned `Binary Arithmetic
         Operators' and `Unary Arithmetic Operators' that hold the
         arithmetic rows alone (3.1's B.2 table holds every operator, the
         comparisons too) — so the 4.0 captions, and a 4.0 floor
         (afl-q4c Q2c, 2026-10-22). -->
    <xsl:variable name="v40" select="$spec-key = 'xpath-40'"/>
    <xsl:variable name="binary-caption" select="if ($v40) then 'Binary Arithmetic Operators' else 'Binary Operators'"/>
    <xsl:variable name="unary-caption" select="if ($v40) then 'Unary Arithmetic Operators' else 'Unary Operators'"/>
    <xsl:variable name="binary-floor" select="if ($v40) then 30 else 100"/>
    <xsl:variable name="binary" select="//table[normalize-space(caption) = $binary-caption]"/>
    <xsl:variable name="unary"  select="//table[normalize-space(caption) = $unary-caption]"/>

    <!-- REFUSE rather than emit a partial table. Each assertion below is
         a way this one markup convention could silently lose rows, and a
         lost row is a refusal NOT made — the direction in which a defect
         is rewarded, so nothing here may degrade to a smaller number. -->
    <xsl:if test="count($binary) != 1 or count($unary) != 1">
      <xsl:message terminate="yes"
        select="concat('b2-arith: expected exactly one Binary Operators table and one ',
                       'Unary Operators table; found ', count($binary), ' and ',
                       count($unary), '.')"/>
    </xsl:if>

    <xsl:variable name="brows" select="$binary//tr[td]"/>
    <xsl:variable name="urows" select="$unary//tr[td]"/>

    <xsl:if test="some $r in $brows satisfies count($r/td) != 5">
      <xsl:message terminate="yes"
        select="'b2-arith: a Binary Operators row does not have five cells.'"/>
    </xsl:if>
    <xsl:if test="some $r in $urows satisfies count($r/td) != 4">
      <xsl:message terminate="yes"
        select="'b2-arith: a Unary Operators row does not have four cells.'"/>
    </xsl:if>
    <!-- Floors, not equalities: a later REC may add rows. A miner must
         REFUSE rather than report zero (or a suspiciously small count),
         which is the failure the fn-signatures generator was built
         around. -->
    <xsl:if test="count($brows) &lt; $binary-floor or count($urows) &lt; 2">
      <xsl:message terminate="yes"
        select="concat('b2-arith: row floor not met — ', count($brows),
                       ' binary (expect >= ', $binary-floor, '), ', count($urows),
                       ' unary (expect >= 2).')"/>
    </xsl:if>

    <xsl:value-of select="concat('   (:binary', $nl)"/>
    <xsl:for-each select="$brows">
      <xsl:value-of select="concat('    (', b2:lisp-string(b2:cell(td[1])),
                                   ' ', b2:lisp-string(b2:cell(td[2])),
                                   ' ', b2:lisp-string(b2:cell(td[3])),
                                   ' ', b2:lisp-string(b2:cell(td[4])),
                                   ' ', b2:lisp-string(b2:cell(td[5])), ')', $nl)"/>
    </xsl:for-each>
    <xsl:value-of select="concat('    )', $nl)"/>

    <xsl:value-of select="concat('   (:unary', $nl)"/>
    <xsl:for-each select="$urows">
      <xsl:value-of select="concat('    (', b2:lisp-string(b2:cell(td[1])),
                                   ' ', b2:lisp-string(b2:cell(td[2])),
                                   ' ', b2:lisp-string(b2:cell(td[3])),
                                   ' ', b2:lisp-string(b2:cell(td[4])), ')', $nl)"/>
    </xsl:for-each>
    <xsl:value-of select="concat('    )', $nl)"/>
  </xsl:template>

</xsl:stylesheet>
