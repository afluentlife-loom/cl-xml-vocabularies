<?xml version="1.0" encoding="UTF-8"?>
<!-- xforms/xsl/graph.xsl — the GRAPH pass of the XForms compiler (Q4; XL4,
     2026-10-16): the static dependency graph over the normalized binds.

     An EDGE from bind A to (bind B, aspect M) when a path B's M expression
     reads may select nodes of A's nodeset: the compile-time image of XForms
     1.1 Appendix C.1's depList ("the vertices other than v whose
     computational expressions reference v"). Overlap is conservative: a step
     mismatch means none, `*' matches one step of its kind, `**' any number,
     and an expression the depend pass could not resolve depends on every
     bind (from="*"). A read of the bind's own node by `.' or current() is
     the self-reference Appendix C.1 excludes ("Vertex v is excluded from its
     own depList to allow self-references to occur without causing a
     circular reference exception"); any other read reaching the bind's own
     nodeset is an edge to itself — XForms 1.1 §4.3.2's circular example,
     <bind nodeset="A|B" calculate="../A + ../B"/>.

     A cycle through calculates is a compile-time WARNING per bind in it
     (XForms 1.1 Appendix C makes it a run-time xforms-compute-exception);
     edges from "*" are left out of the cycle test, which they would make
     universal. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:xfc="urn:cl-xml-vocabularies:xforms-compiler"
    exclude-result-prefixes="#all">

  <xsl:function name="xfc:step-match" as="xs:boolean">
    <xsl:param name="x" as="xs:string"/>
    <xsl:param name="y" as="xs:string"/>
    <xsl:sequence select="$x eq $y
                          or ($x eq '*' and not(starts-with($y, '@'))) or ($y eq '*' and not(starts-with($x, '@')))
                          or ($x eq '@*' and starts-with($y, '@')) or ($y eq '@*' and starts-with($x, '@'))"/>
  </xsl:function>

  <!-- Every recursive call shrinks A or B, and each is reached through
       if-then-else, never as an operand of `or' / `and': XPath 3.1 leaves
       the order in which a logical expression's operands are evaluated to
       the implementation, so neither operand may be one that only
       terminates when the other has decided (measured 2026-10-16: written
       with `or', it recursed without end on this engine). -->
  <xsl:function name="xfc:steps-match" as="xs:boolean">
    <xsl:param name="a" as="xs:string*"/>
    <xsl:param name="b" as="xs:string*"/>
    <xsl:sequence select="if (empty($a)) then (every $s in $b satisfies $s eq '**')
                          else if (empty($b)) then (every $s in $a satisfies $s eq '**')
                          else if ($a[1] eq '**')
                          then (if (xfc:steps-match(subsequence($a, 2), $b)) then true()
                                else xfc:steps-match($a, subsequence($b, 2)))
                          else if ($b[1] eq '**')
                          then (if (xfc:steps-match($a, subsequence($b, 2))) then true()
                                else xfc:steps-match(subsequence($a, 2), $b))
                          else if (xfc:step-match($a[1], $b[1]))
                          then xfc:steps-match(subsequence($a, 2), subsequence($b, 2))
                          else false()"/>
  </xsl:function>

  <!-- May the node paths P and Q select a common node? -->
  <xsl:function name="xfc:overlap" as="xs:boolean">
    <xsl:param name="p" as="xs:string"/>
    <xsl:param name="q" as="xs:string"/>
    <xsl:sequence select="xfc:path-instance($p) eq xfc:path-instance($q)
                          and xfc:steps-match(xfc:path-steps($p), xfc:path-steps($q))"/>
  </xsl:function>

  <!-- May the node path P select a proper ANCESTOR of a node path Q selects?
       Some proper prefix of Q's steps overlaps P's: the test inherited model
       item properties need (XForms 1.1 §6.1.4: relevant "If any ancestor
       node evaluates to XPath false, this value is treated as false";
       XForms 1.1 §6.1.2: readonly "If any ancestor node evaluates to true,
       this value is treated as true"). X4a, 2026-10-16. -->
  <xsl:function name="xfc:overlap-ancestor" as="xs:boolean">
    <xsl:param name="p" as="xs:string"/>
    <xsl:param name="q" as="xs:string"/>
    <xsl:variable name="qs" select="xfc:path-steps($q)"/>
    <xsl:sequence select="xfc:path-instance($p) eq xfc:path-instance($q)
                          and (some $k in 1 to count($qs) - 1
                               satisfies xfc:steps-match(xfc:path-steps($p), subsequence($qs, 1, $k)))"/>
  </xsl:function>

  <!-- WHICH BINDS AN ACTION'S WRITES CAN DIRTY (X4c, 2026-10-16): the
       compile-time image of XForms 1.1 Appendix C.2's pertinent dependency
       subgraph, its changed vertices the nodes an action writes
       (actions.xsl's <write>s), in the action's MODEL. A <dirty bind
       aspect>:
         value      a value write may select the bind's own nodes (their
                    calculate, type and constraint are recomputed);
         nodeset    a structural write (insert, delete) may create or
                    destroy the bind's nodes, or nodes below them: its node
                    set is rebuilt (XForms 1.1 §10.3 / §10.4 set the rebuild
                    flag);
         M          the bind's model item property M reads a node the write
                    may change — for a structural write, a node it may
                    create or destroy, or one below them; a dynamic M is
                    dirtied by every write (it depends on everything);
       and a write of the repeat index (setindex) dirties every M that reads
       index() of that repeat. Self-reads are the bind's own node, which
       `value' already covers (XForms 1.1 Appendix C.1 excludes them from the
       depList). Each test is reached through if-then-else, as xfc:steps-match
       is, so a dynamic write (no path) never meets an overlap test. -->
  <xsl:function name="xfc:dirties" as="element(dirty)*">
    <xsl:param name="writes" as="element(write)*"/>
    <xsl:param name="model" as="element(model)?"/>
    <xsl:variable name="all" as="element(dirty)*">
      <xsl:for-each select="$model//bind">
        <xsl:variable name="bind" select="."/>
        <xsl:for-each select="$writes">
          <xsl:variable name="w" select="."/>
          <xsl:variable name="s" select="$w/@structure = 'true'"/>
          <xsl:choose>
            <xsl:when test="$w/@index">
              <xsl:for-each select="$bind/mip[index/@repeat = $w/@index or @dynamic = 'true']">
                <dirty bind="{$bind/@key}" aspect="{@aspect}"/>
              </xsl:for-each>
            </xsl:when>
            <xsl:otherwise>
              <xsl:if test="if ($w/@dynamic = 'true' or $bind/@dynamic = 'true') then true()
                            else some $p in $bind/path/@p
                                 satisfies (if (xfc:overlap($p, $w/@p)) then true()
                                            else if ($s) then xfc:overlap-ancestor($w/@p, $p) else false())">
                <dirty bind="{$bind/@key}" aspect="{if ($s) then 'nodeset' else 'value'}"/>
              </xsl:if>
              <xsl:for-each select="$bind/mip">
                <xsl:if test="if (@dynamic = 'true' or $w/@dynamic = 'true') then true()
                              else some $r in read[not(@self = 'true')]/@p
                                   satisfies (if (xfc:overlap($r, $w/@p)) then true()
                                              else if ($s) then xfc:overlap-ancestor($w/@p, $r) else false())">
                  <dirty bind="{$bind/@key}" aspect="{@aspect}"/>
                </xsl:if>
              </xsl:for-each>
            </xsl:otherwise>
          </xsl:choose>
        </xsl:for-each>
      </xsl:for-each>
    </xsl:variable>
    <xsl:for-each-group select="$all" group-by="concat(@bind, ' ', @aspect)">
      <xsl:sequence select="current-group()[1]"/>
    </xsl:for-each-group>
  </xsl:function>

  <xsl:function name="xfc:edges" as="element(edge)*">
    <xsl:param name="models" as="element(model)*"/>
    <xsl:for-each select="$models">
      <xsl:variable name="binds" select=".//bind"/>
      <xsl:for-each select="$binds/mip">
        <xsl:variable name="mip" select="."/>
        <xsl:variable name="to" select="string(../@key)"/>
        <xsl:choose>
          <xsl:when test="@dynamic = 'true'">
            <edge from="*" to="{$to}" aspect="{@aspect}"/>
          </xsl:when>
          <xsl:otherwise>
            <xsl:for-each select="$binds[some $p in path/@p, $r in $mip/read[not(@self = 'true')]/@p
                                         satisfies xfc:overlap($p, $r)]">
              <edge from="{@key}" to="{$to}" aspect="{$mip/@aspect}"/>
            </xsl:for-each>
            <!-- A CHANGE INSIDE AN ELEMENT (via="ancestor"): the mip atomizes
                 a node (a value read) that may be a proper ancestor of A's
                 nodes, whose string value A's values are part of. Not an
                 edge under XForms 1.1's literal reference (§7.3: the
                 ancestor is selected, its descendant is not); the engine
                 follows it under its default change marking and leaves it
                 out under the literal reading (form-model.lisp). An
                 attribute is not part of its element's string value. -->
            <xsl:for-each select="$binds[not(some $p in path/@p, $r in $mip/read[not(@self = 'true')]/@p
                                             satisfies xfc:overlap($p, $r))]
                                        [some $p in path/@p[not(starts-with(xfc:path-steps(.)[last()], '@'))],
                                              $r in $mip/read[not(@self = 'true')][@value = 'true']/@p
                                         satisfies xfc:overlap-ancestor($r, $p)]">
              <edge from="{@key}" to="{$to}" aspect="{$mip/@aspect}" via="ancestor"/>
            </xsl:for-each>
          </xsl:otherwise>
        </xsl:choose>
      </xsl:for-each>
    </xsl:for-each>
  </xsl:function>

  <!-- Every key reachable from FRONTIER along calculate edges between
       calculated binds. -->
  <xsl:function name="xfc:reach" as="xs:string*">
    <xsl:param name="frontier" as="xs:string*"/>
    <xsl:param name="seen" as="xs:string*"/>
    <xsl:param name="arcs" as="element(edge)*"/>
    <xsl:variable name="next" select="distinct-values($arcs[@from = $frontier]/@to)[not(. = $seen)]"/>
    <xsl:sequence select="if (empty($next)) then $seen else xfc:reach($next, ($seen, $next), $arcs)"/>
  </xsl:function>

  <xsl:function name="xfc:cycle-warnings" as="element(warning)*">
    <xsl:param name="models" as="element(model)*"/>
    <xsl:param name="edges" as="element(edge)*"/>
    <xsl:variable name="calculated" select="$models//bind[mip/@aspect = 'calculate']/@key/string()"/>
    <xsl:variable name="arcs" select="$edges[@aspect = 'calculate'][@from = $calculated][@to = $calculated]"/>
    <xsl:for-each select="$calculated">
      <xsl:sort select="."/>
      <xsl:if test=". = xfc:reach(., (), $arcs)">
        <warning kind="cycle" bind="{.}"/>
      </xsl:if>
    </xsl:for-each>
  </xsl:function>

</xsl:stylesheet>
