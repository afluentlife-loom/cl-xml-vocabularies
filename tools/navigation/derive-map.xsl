<?xml version="1.0" encoding="UTF-8"?>
<!-- derive-map.xsl — the TRANSIT MAP of a UI's navigation, derived as XML (navigation.rnc, MAP) from
     an SCXML navigation chart (the source), its JOURNEYS ($journeys) and, when there is one, a RUN
     TRACE of sessions on it ($trace, scxml-trace.rnc). Nothing is placed by hand:

       station      an ATOMIC state (or a final): a screen. A compound state is an AREA, not a
                    station: its transitions apply on every station inside it;
       line         a journey; its stops are stations, each hop resolved to the TRANSITION a
                    chart would take: the first, in SCXML's selection order (the station's own
                    transitions in document order, then each enclosing area's), whose event is
                    the hop's and whose target is the next stop; a hop with none is kept, with
                    its problem, for the join check;
       interchange  a station on two or more lines;
       signal       a transition with a guard (cond);
       tunnel       a transition's count in the trace, joined by the chart's build order (the
                    reader numbers the root 1, then every state and transition in document order:
                    measured, and checked by the instrument against the engine's own reading);
       rank         a station's place along the lines: 0 for a stop no hop reaches, else one more
                    than the highest-ranked stop before it on any line (the longest path over the
                    union of the journeys); when the journeys disagree on an order (a cycle),
                    no rank, and the map says so.

     The chart's onentry assigns are kept (literal values read, anything else kept as written):
     the witness solver reads what the chart itself writes from them. Parallel regions, history
     and eventless transitions are not part of this map: a chart with them is marked, not drawn
     as if it had none. -->
<xsl:stylesheet version="3.0" xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:sc="http://www.w3.org/2005/07/scxml"
    xmlns:t="urn:cl-xml-vocabularies:scxml-trace"
    xmlns:map="http://www.w3.org/2005/xpath-functions/map"
    xmlns:n="urn:cl-xml-vocabularies:navigation"
    xmlns:dm="urn:cl-xml-vocabularies:navigation/derive"
    exclude-result-prefixes="#all">
  <xsl:output method="xml" indent="yes"/>

  <!-- the chart's URI as the map should name it, the journeys and the trace, absolute -->
  <xsl:param name="chart-name" as="xs:string" select="string(base-uri(/))"/>
  <xsl:param name="journeys" as="xs:string" required="yes"/>
  <xsl:param name="trace" as="xs:string?" select="()"/>
  <!-- the repository's root as a URI: the map names the journeys and the trace relative to it -->
  <xsl:param name="root" as="xs:string" select="''"/>

  <xsl:function name="dm:rel" as="xs:string">
    <xsl:param name="uri" as="xs:string"/>
    <xsl:sequence select="if ($root ne '' and starts-with($uri, $root)) then substring-after($uri, $root) else $uri"/>
  </xsl:function>

  <xsl:variable name="chart" select="/sc:scxml"/>
  <xsl:variable name="jdoc" select="doc($journeys)/n:journeys"/>
  <xsl:variable name="tdoc" select="if ($trace) then doc($trace) else ()"/>
  <xsl:variable name="statelike" select="$chart//(sc:state | sc:parallel | sc:final | sc:history)"/>
  <xsl:variable name="numbered" select="$chart//(sc:state | sc:parallel | sc:final | sc:history | sc:transition)"/>

  <!-- the build order the engine's reader gives an element: the root is 1 -->
  <xsl:function name="dm:order" as="xs:integer">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="count($e/(ancestor::* | preceding::*)[. intersect $numbered]) + 2"/>
  </xsl:function>

  <xsl:function name="dm:atomic" as="xs:boolean">
    <xsl:param name="s" as="element()"/>
    <xsl:sequence select="($s/self::sc:state and not($s/(sc:state | sc:parallel | sc:final))) or exists($s/self::sc:final)"/>
  </xsl:function>

  <xsl:variable name="stations" select="$statelike[dm:atomic(.)]"/>

  <!-- the atomic state entered by entering E: its initial, or its first child state -->
  <xsl:function name="dm:enter" as="element()?">
    <xsl:param name="e" as="element()"/>
    <xsl:variable name="kids" select="$e/(sc:state | sc:parallel | sc:final)"/>
    <xsl:variable name="init" select="if ($e/@initial) then $statelike[@id = tokenize($e/@initial)[1]] else $kids[1]"/>
    <xsl:sequence select="if (dm:atomic($e) or empty($init)) then $e[dm:atomic(.)] else dm:enter($init)"/>
  </xsl:function>

  <xsl:function name="dm:id" as="xs:string">
    <xsl:param name="s" as="element()"/>
    <xsl:sequence select="string(($s/@id, concat('state.', dm:order($s)))[1])"/>
  </xsl:function>

  <!-- the transitions a station selects from, in SCXML's selection order -->
  <xsl:function name="dm:selection" as="element(sc:transition)*">
    <xsl:param name="s" as="element()"/>
    <xsl:sequence select="$s/sc:transition, reverse($s/ancestor::*[self::sc:state | self::sc:parallel])/sc:transition"/>
  </xsl:function>

  <xsl:function name="dm:literal" as="xs:string?">
    <xsl:param name="expr" as="xs:string?"/>
    <xsl:variable name="x" select="normalize-space($expr)"/>
    <xsl:sequence select="if (matches($x, &quot;^'[^']*'$&quot;) or matches($x, '^&quot;[^&quot;]*&quot;$'))
                          then substring($x, 2, string-length($x) - 2) else ()"/>
  </xsl:function>

  <!-- the journeys' hops: (journey, n, from, to, event, transition-or-empty, problem?) -->
  <xsl:variable name="hops" as="element(n:hop)*">
    <xsl:for-each select="$jdoc/n:journey">
      <xsl:variable name="j" select="."/>
      <xsl:for-each select="n:stop[position() gt 1]">
        <xsl:variable name="k" select="count(preceding-sibling::n:stop)"/>
        <xsl:variable name="from" select="string(preceding-sibling::n:stop[1]/@state)"/>
        <xsl:variable name="to" select="string(@state)"/>
        <xsl:variable name="fs" select="$stations[@id = $from]"/>
        <xsl:variable name="ev" select="string(@event)"/>
        <xsl:variable name="tr" select="(dm:selection($fs)[tokenize(@event) = $ev and tokenize(@target) = $to])[1]"/>
        <n:hop journey="{$j/@id}" n="{$k}" from="{$from}" to="{$to}" event="{$ev}"
               transition="{if ($tr) then concat('t', dm:order($tr)) else ''}">
          <xsl:if test="empty($tr)">
            <xsl:attribute name="problem" select="
              if (empty($fs)) then concat('no station ', $from)
              else if (empty($stations[@id = $to])) then concat('no station ', $to)
              else concat('no transition on ', $ev, ' from ', $from, ' to ', $to)"/>
          </xsl:if>
        </n:hop>
      </xsl:for-each>
    </xsl:for-each>
  </xsl:variable>

  <!-- ranks by relaxation over the hops: at most one pass per station, or the journeys cycle -->
  <xsl:variable name="on-lines" select="distinct-values($jdoc/n:journey/n:stop/string(@state))"/>
  <xsl:variable name="ranks" as="map(xs:string, xs:integer)?">
    <xsl:iterate select="1 to count($on-lines) + 1">
      <xsl:param name="r" as="map(xs:string, xs:integer)" select="map:merge($on-lines ! map:entry(., 0))"/>
      <xsl:on-completion select="()"/>
      <xsl:variable name="next" as="map(xs:string, xs:integer)"
                    select="map:merge(for $s in $on-lines return map:entry($s, max((0, $hops[@to = $s][@from = $on-lines] ! ($r(string(@from)) + 1)))))"/>
      <xsl:choose>
        <xsl:when test="every $s in $on-lines satisfies $next($s) eq $r($s)">
          <xsl:break select="$r"/>
        </xsl:when>
        <xsl:otherwise>
          <xsl:next-iteration><xsl:with-param name="r" select="$next"/></xsl:next-iteration>
        </xsl:otherwise>
      </xsl:choose>
    </xsl:iterate>
  </xsl:variable>

  <xsl:template match="/">
    <xsl:variable name="start" select="dm:enter($chart)"/>
    <n:map name="{($chart/@name, 'chart')[1]}" chart="{$chart-name}" journeys="{dm:rel($journeys)}"
           form="{$jdoc/@form}" start="{dm:id($start)}" max-stops="{$jdoc/@max-stops}"
           ordered="{exists($ranks)}">
      <xsl:if test="$tdoc"><xsl:attribute name="trace" select="dm:rel($trace)"/></xsl:if>
      <xsl:if test="$chart//(sc:parallel | sc:history) or $chart//sc:transition[not(@event)]">
        <xsl:attribute name="outside" select="string-join((
            if ($chart//sc:parallel) then 'parallel regions' else (),
            if ($chart//sc:history) then 'history' else (),
            if ($chart//sc:transition[not(@event)]) then 'eventless transitions' else ()), ', ')"/>
      </xsl:if>
      <xsl:for-each select="$statelike[not(dm:atomic(.))][self::sc:state]">
        <n:area id="{dm:id(.)}" order="{dm:order(.)}" enters="{dm:id(dm:enter(.))}">
          <xsl:if test="parent::sc:state"><xsl:attribute name="area" select="dm:id(parent::sc:state)"/></xsl:if>
        </n:area>
      </xsl:for-each>
      <xsl:for-each select="$stations">
        <xsl:variable name="id" select="dm:id(.)"/>
        <n:station id="{$id}" order="{dm:order(.)}" final="{exists(self::sc:final)}">
          <xsl:if test="parent::sc:state"><xsl:attribute name="area" select="dm:id(parent::sc:state)"/></xsl:if>
          <xsl:if test="exists($ranks) and $id = $on-lines"><xsl:attribute name="rank" select="$ranks($id)"/></xsl:if>
          <xsl:for-each select="$jdoc/n:journey[n:stop/@state = $id]">
            <n:on journey="{@id}" stop="{count(n:stop[@state = $id][1]/preceding-sibling::n:stop) + 1}"/>
          </xsl:for-each>
          <xsl:for-each select="sc:onentry/sc:assign">
            <n:assign location="{@location}">
              <xsl:variable name="lit" select="dm:literal(@expr)"/>
              <xsl:choose>
                <xsl:when test="exists($lit)"><xsl:attribute name="value" select="$lit"/></xsl:when>
                <xsl:otherwise><xsl:attribute name="expr" select="@expr"/></xsl:otherwise>
              </xsl:choose>
            </n:assign>
          </xsl:for-each>
        </n:station>
      </xsl:for-each>
      <xsl:for-each select="$chart//sc:transition">
        <n:transition id="t{dm:order(.)}" order="{dm:order(.)}" source="{dm:id(..)}"
                      event="{@event}" target="{@target}"
                      rank-in-source="{count(preceding-sibling::sc:transition) + 1}">
          <xsl:if test="@cond"><xsl:attribute name="cond" select="@cond"/></xsl:if>
          <xsl:if test="not(dm:atomic(..))"><xsl:attribute name="area" select="'true'"/></xsl:if>
          <xsl:if test="$tdoc">
            <xsl:attribute name="taken" select="count($tdoc//t:step/t:transition[@source = dm:id(current()/..) and xs:integer(@order) = dm:order(current())])"/>
          </xsl:if>
        </n:transition>
      </xsl:for-each>
      <xsl:for-each select="$jdoc/n:journey">
        <n:journey id="{@id}" name="{@name}" colour="{@colour}" stops="{count(n:stop)}">
          <n:stop station="{n:stop[1]/@state}"/>
          <xsl:sequence select="$hops[@journey = current()/@id]"/>
        </n:journey>
      </xsl:for-each>
      <xsl:if test="$tdoc">
        <xsl:variable name="known" select="$chart//sc:transition ! concat(dm:id(..), '#', dm:order(.))"/>
        <xsl:for-each-group select="$tdoc//t:step/t:transition[not(concat(@source, '#', @order) = $known)]" group-by="concat(@source, '#', @order)">
          <n:unknown-transition source="{@source}" order="{@order}" n="{count(current-group())}">
            <!-- built by the reader after every element of the document, from no state of it:
                 a transition the reader makes itself (the document's initial transition) -->
            <xsl:if test="xs:integer(@order) gt count($numbered) + 1 and not(@source = $statelike/@id)">
              <xsl:attribute name="synthesized" select="'true'"/>
            </xsl:if>
          </n:unknown-transition>
        </xsl:for-each-group>
      </xsl:if>
    </n:map>
  </xsl:template>
</xsl:stylesheet>
