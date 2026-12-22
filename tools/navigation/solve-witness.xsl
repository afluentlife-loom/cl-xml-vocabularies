<?xml version="1.0" encoding="UTF-8"?>
<!-- solve-witness.xsl — for each station of a navigation map (derive-map.xsl's, the source), a
     WITNESS: the smallest instance of the map's form that reaches it from the start, or a refusal
     that says why there is none. Answers navigation.rnc's WITNESSES.

     A path is a sequence of transitions from the start, each from the station it stands in (or
     one of that station's areas), never entering a station twice. Taking transition T from S needs
     T's guard to hold AND every earlier transition of S's selection order with T's event to be
     disabled (SCXML takes the first enabled one), so each step's formula is T's guard and the
     negation of each earlier guard (an earlier unguarded one makes T unreachable from S). A leaf
     the CHART writes (an onentry assign of a literal) is not the witness's: on each step it has
     the value the last assign on the path gave it (or its initial value), and the atoms on it are
     decided there (witness-lib.xsl's W:FOLD). Everything else the guards read is data a user or a
     server supplies: the witness. The form's own rules are the witness's too: a bind's constraint
     on a leaf the witness reads must hold (valid data), a bind's xs:integer type gives integers.

     The search is breadth first: a station's witness is from its SHORTEST path that has one,
     then the one changing fewest leaves, then the first found. A path whose formula cannot hold
     is dropped where it fails. When no path to a station has a solved formula the station is
     REFUSED, with the first guard outside the solvable class met on a path to it (witness-lib.xsl
     names the class), or "contradiction" when every path's guards contradict, or "no path".
     Limits, said rather than hidden: simple paths only (a station reachable only by entering a
     screen twice, e.g. to have the chart write a leaf first, is refused as "no path"); events
     match by their whole name (SCXML's prefix matching is not used); the chart's areas' own
     onentry assigns are not read (none in the booking chart). -->
<xsl:stylesheet version="3.0" xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:map="http://www.w3.org/2005/xpath-functions/map"
    xmlns:xf="http://www.w3.org/2002/xforms"
    xmlns:n="urn:cl-xml-vocabularies:navigation"
    xmlns:f="urn:cl-xml-vocabularies:navigation/formula"
    xmlns:w="urn:cl-xml-vocabularies:navigation/witness"
    exclude-result-prefixes="#all">
  <xsl:include href="witness-lib.xsl"/>
  <xsl:output method="xml" indent="yes"/>

  <xsl:variable name="map" select="/n:map"/>
  <xsl:variable name="form-uri" select="resolve-uri($map/@form, w:abs($map/@journeys))"/>
  <xsl:variable name="form" select="doc($form-uri)"/>
  <xsl:variable name="inst" select="($form//xf:model)[1]/xf:instance[1]/*[1]"/>
  <xsl:variable name="root-name" select="local-name($inst)"/>
  <xsl:variable name="initial" select="w:initial($inst)"/>

  <xsl:variable name="binds" select="($form//xf:model)[1]//xf:bind[not(ancestor::xf:bind)][map:contains($initial, string(@nodeset))]"/>
  <xsl:variable name="integers" select="$binds[@type = ('xs:integer', 'integer')]/string(@nodeset)"/>
  <xsl:variable name="constraints" as="map(xs:string, element(f:and)*)" select="map:merge(
      $binds[@constraint] ! map:entry(string(@nodeset), w:dnf(w:formula(@constraint, $root-name, string(@nodeset)))))"/>

  <xsl:variable name="owned" select="distinct-values($map/n:station/n:assign[@value]/string(@location))"/>
  <xsl:variable name="owned-by-expr" select="distinct-values($map/n:station/n:assign[@expr]/string(@location))"/>

  <xsl:variable name="guards" as="map(xs:string, element())" select="map:merge(
      $map/n:transition[@cond] ! map:entry(string(@id), w:formula(@cond, $root-name, ())))"/>

  <!-- ====================================================================== the chart's side -->

  <xsl:function name="n:areas" as="xs:string*">
    <xsl:param name="id" as="xs:string?"/>
    <xsl:variable name="a" select="$map/(n:station | n:area)[@id = $id]/@area"/>
    <xsl:sequence select="if ($a) then (string($a), n:areas(string($a))) else ()"/>
  </xsl:function>

  <!-- the transitions STATION selects from, in order -->
  <xsl:function name="n:selection" as="element(n:transition)*">
    <xsl:param name="station" as="xs:string"/>
    <xsl:sequence select="for $s in ($station, n:areas($station)) return $map/n:transition[@source = $s]"/>
  </xsl:function>

  <xsl:function name="n:target" as="xs:string?">
    <xsl:param name="t" as="element(n:transition)"/>
    <xsl:variable name="id" select="tokenize($t/@target)[1]"/>
    <xsl:sequence select="if ($map/n:station[@id = $id]) then $id else string($map/n:area[@id = $id]/@enters)[. ne '']"/>
  </xsl:function>

  <xsl:function name="n:after-entering" as="map(xs:string, xs:string)">
    <xsl:param name="owned" as="map(xs:string, xs:string)"/>
    <xsl:param name="station" as="xs:string"/>
    <xsl:iterate select="$map/n:station[@id = $station]/n:assign[@value]">
      <xsl:param name="m" select="$owned"/>
      <xsl:on-completion select="$m"/>
      <xsl:next-iteration><xsl:with-param name="m" select="map:put($m, string(@location), string(@value))"/></xsl:next-iteration>
    </xsl:iterate>
  </xsl:function>

  <!-- the formula of taking T from STATION, as conjunctions over the witness's leaves, the
       chart's own leaves decided by OWNED; an unknown carries the transition it came from -->
  <xsl:function name="n:step" as="element(f:and)*">
    <xsl:param name="station" as="xs:string"/>
    <xsl:param name="t" as="element(n:transition)"/>
    <xsl:param name="owned" as="map(xs:string, xs:string)"/>
    <xsl:variable name="ev" select="tokenize($t/@event)[1]"/>
    <xsl:variable name="sel" select="n:selection($station)"/>
    <xsl:variable name="at" select="index-of(for $s in $sel return string($s/@id), string($t/@id))[1]"/>
    <xsl:variable name="earlier" select="subsequence($sel, 1, $at - 1)[tokenize(@event) = $ev]"/>
    <xsl:variable name="parts" as="element()*">
      <xsl:sequence select="if ($t/@cond) then n:tagged($guards($t/@id), $t/@id) else ()"/>
      <xsl:for-each select="$earlier[@cond]">
        <xsl:sequence select="w:neg(n:tagged($guards(@id), @id))"/>
      </xsl:for-each>
    </xsl:variable>
    <xsl:variable name="whole" as="element()"><f:and><xsl:sequence select="$parts"/><xsl:if test="$earlier[not(@cond)]"><f:false/></xsl:if></f:and></xsl:variable>
    <xsl:for-each select="w:dnf($whole)">
      <xsl:variable name="c" select="."/>
      <xsl:choose>
        <xsl:when test="$c/f:atom[@leaf = $owned-by-expr or @other = $owned-by-expr]">
          <f:and><f:unknown why="a leaf the chart writes by an expression, not a literal" in="{$t/@id}"/></f:and>
        </xsl:when>
        <xsl:otherwise><xsl:sequence select="w:fold($c, $owned)"/></xsl:otherwise>
      </xsl:choose>
    </xsl:for-each>
  </xsl:function>

  <!-- a guard's unknowns marked with the transition they are in -->
  <xsl:function name="n:tagged" as="element()">
    <xsl:param name="x" as="element()"/>
    <xsl:param name="id" as="xs:string"/>
    <xsl:apply-templates select="$x" mode="tag"><xsl:with-param name="id" select="$id" tunnel="yes"/></xsl:apply-templates>
  </xsl:function>
  <xsl:template match="f:unknown" mode="tag">
    <xsl:param name="id" tunnel="yes"/>
    <f:unknown why="{@why}" in="{$id}"/>
  </xsl:template>
  <xsl:template match="*" mode="tag">
    <xsl:copy><xsl:sequence select="@*"/><xsl:apply-templates select="*" mode="tag"/></xsl:copy>
  </xsl:template>

  <!-- CONJ with the form's constraints on the leaves it reads, as conjunctions -->
  <xsl:function name="n:valid" as="element(f:and)*">
    <xsl:param name="conj" as="element(f:and)"/>
    <xsl:variable name="leaves" select="distinct-values($conj/f:atom/(@leaf, @other) ! string(.))[map:contains($constraints, .)]"/>
    <xsl:sequence select="w:product((w:wrap($conj), $leaves ! w:wrap($constraints(.))))"/>
  </xsl:function>

  <xsl:function name="n:key" as="xs:string">
    <xsl:param name="conj" as="element(f:and)"/>
    <xsl:sequence select="string-join($conj/* ! string-join((local-name(), @* ! string()), ' '), '|')"/>
  </xsl:function>

  <!-- ACC and STEP joined, kept only where they can still hold (or are unknown), distinct -->
  <xsl:function name="n:join" as="element(f:and)*">
    <xsl:param name="acc" as="element(f:and)*"/>
    <xsl:param name="step" as="element(f:and)*"/>
    <xsl:variable name="all" as="element(f:and)*">
      <xsl:for-each select="$acc">
        <xsl:variable name="a" select="."/>
        <xsl:for-each select="$step"><f:and><xsl:sequence select="$a/*, ./*"/></f:and></xsl:for-each>
      </xsl:for-each>
    </xsl:variable>
    <xsl:variable name="alive" select="$all[some $v in n:valid(.) satisfies not(w:solve($v, $initial, $integers, map{})/self::f:unsolved)]"/>
    <xsl:for-each-group select="$alive" group-by="n:key(.)">
      <xsl:sequence select="current-group()[1]"/>
    </xsl:for-each-group>
  </xsl:function>

  <xsl:function name="n:solve" as="element()">
    <xsl:param name="conjs" as="element(f:and)*"/>
    <xsl:sequence select="w:best($conjs ! n:valid(.), $initial, $integers, map{})"/>
  </xsl:function>

  <!-- ============================================================================ the search -->

  <xsl:variable name="always" as="element(f:and)"><f:and/></xsl:variable>
  <xsl:variable name="nothing" as="element(f:solution)"><f:solution changed="0"/></xsl:variable>
  <xsl:variable name="start" select="string($map/@start)"/>
  <xsl:variable name="start-owned" select="n:after-entering(map:merge($owned ! map:entry(., string($initial(.)))), $start)"/>

  <xsl:variable name="found" as="map(xs:string, item())">
    <xsl:iterate select="1 to count($map/n:station)">
      <xsl:param name="frontier" as="map(*)*" select="map{'at': $start, 'hops': (), 'seen': $start, 'owned': $start-owned, 'conj': $always}"/>
      <xsl:param name="won" as="map(xs:string, item())" select="map{$start: map{'hops': (), 'sol': $nothing}}"/>
      <xsl:param name="why" as="map(xs:string, item())" select="map{}"/>
      <xsl:on-completion select="map{'won': $won, 'why': $why}"/>
      <xsl:variable name="next" as="map(*)*">
        <xsl:for-each select="$frontier">
          <xsl:variable name="p" select="."/>
          <xsl:for-each select="n:selection($p('at'))">
            <xsl:variable name="to" select="n:target(.)"/>
            <xsl:if test="exists($to) and not($to = $p('seen'))">
              <xsl:variable name="conj" select="n:join($p('conj'), n:step($p('at'), ., $p('owned')))"/>
              <xsl:sequence select="map{'at': $to, 'hops': ($p('hops'), string(@id)), 'seen': ($p('seen'), $to),
                                        'owned': n:after-entering($p('owned'), $to), 'conj': $conj,
                                        'dead': empty($conj)}"/>
            </xsl:if>
          </xsl:for-each>
        </xsl:for-each>
      </xsl:variable>
      <xsl:variable name="arrivals" as="map(*)*">
        <xsl:for-each select="$next[not(map:contains($won, .('at')))][not(.('dead'))]">
          <xsl:sequence select="map:put(., 'sol', n:solve(.('conj')))"/>
        </xsl:for-each>
      </xsl:variable>
      <xsl:variable name="won2" as="map(xs:string, item())">
        <xsl:iterate select="distinct-values($arrivals[.('sol')/self::f:solution] ! .('at'))">
          <xsl:param name="m" select="$won"/>
          <xsl:on-completion select="$m"/>
          <xsl:variable name="s" select="."/>
          <xsl:variable name="mine" select="$arrivals[.('at') = $s][.('sol')/self::f:solution]"/>
          <xsl:variable name="least" select="min($mine ! xs:integer(.('sol')/@changed))"/>
          <xsl:next-iteration>
            <xsl:with-param name="m" select="map:put($m, $s, $mine[xs:integer(.('sol')/@changed) eq $least][1])"/>
          </xsl:next-iteration>
        </xsl:iterate>
      </xsl:variable>
      <xsl:variable name="why2" as="map(xs:string, item())">
        <xsl:iterate select="$next[not(map:contains($won2, .('at')))]">
          <xsl:param name="m" select="$why"/>
          <xsl:on-completion select="$m"/>
          <xsl:variable name="s" select=".('at')"/>
          <xsl:variable name="u" select="(.('conj')/f:unknown)[1]"/>
          <xsl:variable name="reason" select="
              if ($u) then concat('unknown: ', $u/@why, ' (transition ', $u/@in, ')')
              else if (.('dead')) then 'contradiction' else ()"/>
          <xsl:next-iteration>
            <xsl:with-param name="m" select="
                if (exists($reason) and not(starts-with(string($m($s)), 'unknown'))) then map:put($m, $s, $reason) else $m"/>
          </xsl:next-iteration>
        </xsl:iterate>
      </xsl:variable>
      <xsl:variable name="alive" select="$next[not(.('dead'))]"/>
      <xsl:choose>
        <xsl:when test="empty($alive)"><xsl:break select="map{'won': $won2, 'why': $why2}"/></xsl:when>
        <xsl:otherwise>
          <xsl:next-iteration>
            <xsl:with-param name="frontier" select="$alive"/>
            <xsl:with-param name="won" select="$won2"/>
            <xsl:with-param name="why" select="$why2"/>
          </xsl:next-iteration>
        </xsl:otherwise>
      </xsl:choose>
    </xsl:iterate>
  </xsl:variable>

  <xsl:template match="/">
    <xsl:variable name="won" select="$found('won')"/>
    <n:witnesses map="{w:rel(string(base-uri($map)))}" form="{w:rel(string($form-uri))}" start="{$start}"
                 stations="{count($map/n:station)}" witnessed="{map:size($won)}">
      <xsl:for-each select="$map/n:station">
        <xsl:variable name="id" select="string(@id)"/>
        <xsl:choose>
          <xsl:when test="map:contains($won, $id)">
            <xsl:variable name="w" select="$won($id)"/>
            <n:witness station="{$id}" hops="{count($w('hops'))}" changed="{$w('sol')/@changed}">
              <xsl:for-each select="$w('hops')">
                <xsl:variable name="t" select="$map/n:transition[@id = current()]"/>
                <n:hop transition="{.}" event="{tokenize($t/@event)[1]}" to="{n:target($t)}">
                  <xsl:if test="$t/@cond"><xsl:attribute name="cond" select="$t/@cond"/></xsl:if>
                </n:hop>
              </xsl:for-each>
              <xsl:for-each select="$w('sol')/f:set">
                <n:set leaf="{@leaf}" value="{@value}"/>
              </xsl:for-each>
            </n:witness>
          </xsl:when>
          <xsl:otherwise>
            <n:refused station="{$id}" reason="{($found('why')($id), 'no path')[1]}"/>
          </xsl:otherwise>
        </xsl:choose>
      </xsl:for-each>
    </n:witnesses>
  </xsl:template>
</xsl:stylesheet>
