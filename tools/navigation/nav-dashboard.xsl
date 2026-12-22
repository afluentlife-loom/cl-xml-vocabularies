<?xml version="1.0" encoding="UTF-8"?>
<!-- nav-dashboard.xsl — the TRANSIT MAP of a UI's navigation, drawn by the perception dashboard's
     own drawing (tools/perception/dashboard.xsl, imported unchanged): run by the engine over a
     navigation map (derive-map.xsl's), with the witnesses ($witnesses), their confirmations
     ($confirmations) and the checks ($checks).

     $page = 'index'    THE OVERVIEW: the journeys as lines and the screens as stations, drawn
                        across (wide screens) and down (a phone) by the dashboard's LAYERS-ACROSS
                        and LAYERS-DOWN, called as they are; each journey as a strip of its stops
                        with its signals (guarded hops) and tunnels (how often the run trace took
                        each hop); the stations with their witnesses; the checks.
     $page = STATION    A STATION OPENED: its screen, the scene target's scene of the form with
                        the station's witness in it, drawn as a thumbnail from the scene's fold;
                        the buttons that leave it, enabled or not under the witness; the witness
                        (its path and its data) and the engine's confirmation of it, or the
                        refusal; the statechart around it, exactly (every transition in and out,
                        in selection order, with its guard; what the chart writes on entry).

     WHAT IS OVERRIDDEN of dashboard.xsl, and why (a journey map means these differently):
       $lines      the journeys, in the journeys document's order (not spec families);
       $stations   the screens on a journey, each on the lines it is a stop of, in JOURNEY ORDER
                   (rank: the longest path over the journeys' hops; then the first journey and
                   stop it appears at; then its id) — the dashboard's barycentre order, kept
                   for comparison as $order = 'barycentre', draws journeys out of order;
       d:colour    a journey's own colour;
       station     a station's label is its id and it links to its page; an interchange is a
                   station on two or more lines (the dashboard's is three, among thirteen).
     Everything else drawn on the overview is the dashboard's. Read-only like it: no form
     control, no script, no event handler; a "button" here is a picture with its words. -->
<xsl:stylesheet version="3.0" xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:map="http://www.w3.org/2005/xpath-functions/map"
    xmlns:m="urn:cl-xml-vocabularies:subsystem-map"
    xmlns:v="urn:cl-xml-vocabularies:subsystem-map/view"
    xmlns:d="urn:cl-xml-vocabularies:subsystem-map/dashboard"
    xmlns:n="urn:cl-xml-vocabularies:navigation"
    xmlns:nd="urn:cl-xml-vocabularies:navigation/dashboard"
    xmlns:svg="http://www.w3.org/2000/svg"
    xmlns:s="http://afluentlife.com/ns/ui-scene"
    exclude-result-prefixes="#all">
  <xsl:import href="../perception/dashboard.xsl"/>
  <xsl:import href="solve-witness.xsl"/>
  <xsl:output method="html" html-version="5" indent="no"/>

  <xsl:param name="witnesses" as="xs:string" required="yes"/>
  <xsl:param name="confirmations" as="xs:string" required="yes"/>
  <xsl:param name="checks" as="xs:string" required="yes"/>
  <xsl:param name="order" as="xs:string" select="'journey'"/>

  <xsl:variable name="wit" select="doc($witnesses)/n:witnesses"/>
  <xsl:variable name="conf" select="doc($confirmations)/n:confirmations"/>
  <xsl:variable name="obs" select="doc($checks)/n:observations"/>
  <xsl:variable name="journeys" select="$map/n:journey"/>

  <!-- ===================================================== the dashboard's four, overridden -->

  <xsl:variable name="lines" as="xs:string*" select="$journeys/string(@name)"/>

  <xsl:function name="d:colour" as="xs:string">
    <xsl:param name="f" as="xs:string"/>
    <xsl:sequence select="string(($journeys[@name = $f]/@colour, '#333')[1])"/>
  </xsl:function>

  <xsl:variable name="stations" as="element(d:station)*">
    <xsl:variable name="raw" as="element(d:station)*">
      <xsl:for-each select="$map/n:station[n:on]">
        <xsl:variable name="on" select="n:on"/>
        <d:station module="{@id}" rank="{(@rank, 0)[1]}"
                   first="{min($on ! (index-of($journeys/@id, string(@journey))[1] * 1000 + xs:integer(@stop)))}"
                   bary="{avg($on ! (index-of($journeys/@id, string(@journey))[1] - 1))}" size="0">
          <xsl:for-each select="$journeys[@id = $on/@journey]">
            <d:on family="{@name}" n="{$on[@journey = current()/@id]/@stop}"/>
          </xsl:for-each>
        </d:station>
      </xsl:for-each>
    </xsl:variable>
    <xsl:choose>
      <xsl:when test="$order = 'barycentre'">
        <xsl:perform-sort select="$raw">
          <xsl:sort select="xs:double(@bary)"/>
          <xsl:sort select="xs:integer(@size)" order="descending"/>
          <xsl:sort select="@module"/>
        </xsl:perform-sort>
      </xsl:when>
      <xsl:otherwise>
        <xsl:perform-sort select="$raw">
          <xsl:sort select="xs:integer(@rank)"/>
          <xsl:sort select="xs:integer(@first)"/>
          <xsl:sort select="@module"/>
        </xsl:perform-sort>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:variable>

  <xsl:template name="station">
    <xsl:param name="st" as="element(d:station)"/>
    <xsl:param name="pts" as="xs:double*"/>
    <xsl:param name="from" as="xs:double+"/>
    <xsl:param name="to" as="xs:double+"/>
    <xsl:param name="label" as="xs:double+"/>
    <xsl:param name="rotate" as="xs:integer"/>
    <xsl:param name="small" as="xs:boolean" select="false()"/>
    <xsl:variable name="big" select="count($st/d:on) ge 2"/>
    <xsl:variable name="name" select="string($st/@module)"/>
    <a href="station-{$name}.html">
      <xsl:if test="count($st/d:on) gt 1">
        <line x1="{$from[1]}" y1="{$from[2]}" x2="{$to[1]}" y2="{$to[2]}" class="{if ($big) then 'conn big' else 'conn'}"/>
      </xsl:if>
      <xsl:for-each select="$st/d:on">
        <xsl:variable name="i" select="position()"/>
        <circle cx="{$pts[2 * $i - 1]}" cy="{$pts[2 * $i]}"
                r="{if ($small) then (if ($big) then 5.5 else 4.5) else (if ($big) then 8 else 6)}"
                class="tstop" stroke="{if (count($st/d:on) gt 1) then 'currentColor' else d:colour(@family)}">
          <title><xsl:value-of select="concat($name, ': stop ', @n, ' of ', @family)"/></title>
        </circle>
      </xsl:for-each>
      <text class="{string-join(('sta', if ($big) then 'big' else (), if ($small) then 'small-s' else ()), ' ')}">
        <xsl:choose>
          <xsl:when test="$rotate ne 0">
            <xsl:attribute name="transform" select="concat('translate(', $label[1], ',', $label[2], ') rotate(', $rotate, ')')"/>
          </xsl:when>
          <xsl:otherwise>
            <xsl:attribute name="x" select="$label[1]"/><xsl:attribute name="y" select="$label[2]"/>
            <xsl:attribute name="text-anchor" select="'end'"/>
          </xsl:otherwise>
        </xsl:choose>
        <xsl:value-of select="$name"/>
      </text>
    </a>
  </xsl:template>

  <!-- ============================================================================ helpers -->

  <!-- stops drawn out of their journey's order: pairs of a journey's stops whose columns run
       backwards, summed over the journeys -->
  <xsl:function name="nd:inversions" as="xs:integer">
    <xsl:sequence select="sum(for $j in $journeys return
        let $order := for $s in $stations return string($s/@module),
            $cols := for $stop in ($j/n:stop/@station, $j/n:hop/@to) return index-of($order, string($stop))[1]
        return count(for $a in 1 to count($cols), $b in $a + 1 to count($cols) return
                     if ($cols[$a] gt $cols[$b]) then 1 else ()))"/>
  </xsl:function>

  <xsl:function name="nd:hop-text" as="xs:string">
    <xsl:param name="t" as="element(n:transition)"/>
    <xsl:sequence select="concat(tokenize($t/@event)[1], if ($t/@cond) then concat(' [', $t/@cond, ']') else '')"/>
  </xsl:function>

  <xsl:variable name="ncss" as="xs:string">
.journeys { display: grid; gap: .6rem; grid-template-columns: repeat(auto-fit, minmax(18rem, 1fr)); }
.journey { background: var(--card); border-radius: .5rem; padding: .4rem .7rem; }
svg.strip .signal { stroke: var(--bg); stroke-width: 1.5; }
svg.strip .signal.guard { fill: var(--warn); }
svg.strip .tunnel { font-size: 10px; fill: var(--muted); }
.screen { display: grid; gap: 1rem; grid-template-columns: repeat(auto-fit, minmax(14rem, 1fr)); align-items: start; }
svg.thumb { width: 100%; max-width: 15rem; height: auto; display: block; }
svg.thumb .frame { fill: var(--card); stroke: var(--line); stroke-width: 2; }
svg.thumb .bar { fill: var(--accent); }
svg.thumb .title { font-size: 13px; font-weight: 700; fill: var(--bg); }
svg.thumb .lbl { font-size: 10px; fill: var(--muted); }
svg.thumb .box { fill: var(--bg); stroke: var(--line); }
svg.thumb .val { font: 12px ui-monospace, Menlo, monospace; fill: var(--fg); }
svg.thumb .btn { fill: var(--accent); } svg.thumb .btn.off { fill: none; stroke: var(--muted); stroke-dasharray: 3 2; }
svg.thumb .btxt { font-size: 10px; fill: var(--bg); } svg.thumb .btxt.off { fill: var(--muted); }
svg.chart { width: 100%; max-width: 40rem; height: auto; display: block; background: var(--card); border-radius: .5rem; }
svg.chart .node { fill: var(--bg); stroke: var(--fg); stroke-width: 1.5; }
svg.chart .node.here { stroke: var(--accent); stroke-width: 3; }
svg.chart .nname { font-size: 11px; fill: var(--fg); }
svg.chart .arc { stroke: var(--muted); stroke-width: 1.5; fill: none; }
svg.chart .arc.guard { stroke: var(--warn); }
svg.chart .elbl { font-size: 9px; fill: var(--muted); }
table.ntab { border-collapse: collapse; width: 100%; font-size: .88rem; margin: .4rem 0; }
table.ntab th, table.ntab td { border-bottom: 1px solid var(--line); padding: .2rem .3rem; text-align: left; vertical-align: top; overflow-wrap: anywhere; }
.refused { border-left: 4px solid var(--warn); padding-left: .6rem; }
  </xsl:variable>

  <!-- ========================================================================= the shell -->

  <xsl:template match="/">
    <xsl:variable name="st" select="$map/n:station[@id = $page]"/>
    <html lang="en">
      <head>
        <meta name="viewport" content="width=device-width, initial-scale=1"/>
        <title><xsl:value-of select="if ($st) then concat($page, ' — ', $map/@name, ' navigation')
                                     else concat($map/@name, ' — the navigation as a transit map')"/></title>
        <style><xsl:value-of select="$css"/><xsl:value-of select="$dcss"/><xsl:value-of select="$ncss"/></style>
      </head>
      <body>
        <nav class="crumbs" aria-label="Pages">
          <a href="index.html">
            <xsl:if test="not($st)"><xsl:attribute name="aria-current" select="'page'"/></xsl:if>
            <xsl:text>Map</xsl:text></a>
          <xsl:if test="$st"> · <a href="station-{$page}.html" aria-current="page"><xsl:value-of select="$page"/></a></xsl:if>
        </nav>
        <main>
          <xsl:choose>
            <xsl:when test="$st"><xsl:apply-templates select="$st" mode="page"/></xsl:when>
            <xsl:otherwise><xsl:call-template name="nav-overview"/></xsl:otherwise>
          </xsl:choose>
        </main>
        <footer>
          <p>Generated by the engine from the navigation chart <code><xsl:value-of select="$map/@chart"/></code>,
          its journeys and a run trace of scripted sessions (tools/navigation/), drawn by the perception
          dashboard's stylesheet. Read-only: nothing on these pages acts. Witnesses are the smallest data
          the guards allow, not plausible data.</p>
        </footer>
      </body>
    </html>
  </xsl:template>

  <!-- ======================================================================= the overview -->

  <xsl:template name="nav-overview">
    <xsl:variable name="inter" select="$stations[count(d:on) ge 2]"/>
    <h1><xsl:value-of select="$map/@name"/>: the navigation as a transit map</h1>
    <p class="lead">Each line is a journey, what a user means to do; each station a screen (a state of the
    navigation chart); an interchange (bold) a screen on two or more journeys. Tap a station to open its
    screen with the smallest data that reaches it.</p>
    <nav class="toc" aria-label="On this page">
      <a href="#lines">Lines</a> · <a href="#journeys">Journeys</a> · <a href="#stations">Stations</a> ·
      <a href="#checks">Checks</a> · <a href="#tables">Tables</a>
    </nav>
    <section>
      <h2 id="lines">Lines</h2>
      <figure class="transit">
        <div class="across"><xsl:call-template name="layers-across"/></div>
        <div class="down"><xsl:call-template name="layers-down"/></div>
        <figcaption class="small"><xsl:value-of select="count($stations)"/> stations on
          <xsl:value-of select="count($lines)"/> lines, <xsl:value-of select="count($inter)"/> interchanges;
          <xsl:value-of select="count($map/n:station[not(n:on)])"/> screen(s) on no line
          (<xsl:value-of select="string-join($map/n:station[not(n:on)]/@id, ', ')"/>);
          stops out of journey order: <span id="inversions"><xsl:value-of select="nd:inversions()"/></span>
          (<xsl:value-of select="if ($order = 'barycentre') then 'the dashboard''s barycentre order' else 'journey order'"/>).</figcaption>
      </figure>
    </section>
    <section>
      <h2 id="journeys">Journeys: signals and tunnels</h2>
      <p>Each journey down the page. A diamond on a hop is a SIGNAL: the hop's transition has a guard,
      so the button goes nowhere until the data allows it. The number beside a hop is its TUNNEL: how often
      the scripted sessions' run trace took that transition.</p>
      <div class="journeys">
        <xsl:for-each select="$journeys">
          <xsl:call-template name="journey-strip"><xsl:with-param name="j" select="."/></xsl:call-template>
        </xsl:for-each>
      </div>
    </section>
    <section>
      <h2 id="stations">Stations</h2>
      <table class="ntab">
        <thead><tr><th>screen</th><th>lines</th><th>witness</th></tr></thead>
        <tbody>
          <xsl:for-each select="$map/n:station">
            <xsl:variable name="w" select="$wit/n:witness[@station = current()/@id]"/>
            <tr>
              <td><a href="station-{@id}.html"><xsl:value-of select="@id"/></a></td>
              <td><xsl:value-of select="string-join(n:on ! concat(@journey, ' ', @stop), ', ')"/></td>
              <td><xsl:choose>
                <xsl:when test="$w"><xsl:value-of select="concat($w/@hops, ' hops, ', $w/@changed, ' leaves set')"/>
                  <xsl:if test="$conf/n:confirmation[@station = current()/@id][@arrived = 'true']"> · confirmed</xsl:if></xsl:when>
                <xsl:otherwise>refused: <xsl:value-of select="$wit/n:refused[@station = current()/@id]/@reason"/></xsl:otherwise>
              </xsl:choose></td>
            </tr>
          </xsl:for-each>
        </tbody>
      </table>
    </section>
    <section>
      <h2 id="checks">Checks</h2>
      <p>Observations, not verdicts (check-navigation.xsl).</p>
      <ul>
        <xsl:for-each select="$obs/n:check">
          <li><b><xsl:value-of select="@title"/></b>: <xsl:value-of select="@count"/>
            <xsl:if test="*"> — <xsl:value-of select="string-join(* ! string-join((@id, @station, @journey, @transition, @why, @problem)[. ne ''] ! string(.), ' '), '; ')"/></xsl:if></li>
        </xsl:for-each>
      </ul>
    </section>
    <section>
      <h2 id="tables">Tables</h2>
      <details>
        <summary>Signals: the guarded transitions</summary>
        <ul class="small">
          <xsl:for-each select="$map/n:transition[@cond]">
            <li><xsl:value-of select="concat(@source, ' → ', @target, ' on ', @event, ': ')"/><code><xsl:value-of select="@cond"/></code></li>
          </xsl:for-each>
        </ul>
      </details>
      <details>
        <summary>Tunnels: transitions by how often the trace took them</summary>
        <ul class="small">
          <xsl:for-each select="$map/n:transition[xs:integer(@taken) gt 0]">
            <xsl:sort select="xs:integer(@taken)" order="descending"/>
            <li><xsl:value-of select="concat(@source, ' → ', @target, ' on ', @event, ': ', @taken)"/></li>
          </xsl:for-each>
        </ul>
      </details>
    </section>
  </xsl:template>

  <xsl:template name="journey-strip">
    <xsl:param name="j" as="element(n:journey)"/>
    <xsl:variable name="stops" select="($j/n:stop/@station, $j/n:hop/@to) ! string(.)"/>
    <xsl:variable name="row" select="40"/>
    <xsl:variable name="h" select="30 + count($stops) * $row"/>
    <article class="journey" id="journey-{$j/@id}">
      <h3 style="color: {$j/@colour}"><xsl:value-of select="$j/@name"/>
        <span class="small"> · <xsl:value-of select="count($stops)"/> stops · <xsl:value-of select="count($j/n:hop[@transition = $map/n:transition[@cond]/@id])"/> signals</span></h3>
      <svg xmlns="http://www.w3.org/2000/svg" class="strip" viewBox="0 0 340 {$h}" role="img"
           aria-label="{$j/@name}: {count($stops)} stops">
        <title><xsl:value-of select="$j/@name"/></title>
        <line x1="22" y1="16" x2="22" y2="{$h - 14}" stroke="{$j/@colour}" stroke-width="6" stroke-linecap="round"/>
        <xsl:for-each select="$stops">
          <xsl:variable name="k" select="position()"/>
          <xsl:variable name="y" select="30 + ($k - 1) * $row"/>
          <xsl:variable name="hop" select="$j/n:hop[$k - 1]"/>
          <xsl:variable name="t" select="$map/n:transition[@id = $hop/@transition]"/>
          <xsl:if test="$k gt 1">
            <xsl:if test="$t/@cond">
              <polygon class="signal guard" points="22,{$y - 27} 28,{$y - 21} 22,{$y - 15} 16,{$y - 21}">
                <title><xsl:value-of select="concat('signal: ', $t/@cond)"/></title>
              </polygon>
            </xsl:if>
            <text x="36" y="{$y - 17}" class="tunnel"><xsl:value-of select="concat($hop/@event, if ($t) then concat(' · taken ', $t/@taken) else concat(' · ', $hop/@problem))"/></text>
          </xsl:if>
          <a href="station-{.}.html">
            <circle cx="22" cy="{$y}" r="{if (count($map/n:station[@id = current()]/n:on) ge 2) then 8 else 6}" class="stop none"
                    style="stroke: var(--fg); stroke-dasharray: none"/>
            <text x="42" y="{$y + 4}" class="sname"><xsl:value-of select="."/></text>
          </a>
        </xsl:for-each>
      </svg>
    </article>
  </xsl:template>

  <!-- ===================================================================== a station opened -->

  <xsl:template match="n:station" mode="page">
    <xsl:variable name="id" select="string(@id)"/>
    <xsl:variable name="w" select="$wit/n:witness[@station = $id]"/>
    <xsl:variable name="c" select="$conf/n:confirmation[@station = $id]"/>
    <xsl:variable name="sel" select="n:selection($id)"/>
    <h1><xsl:value-of select="$id"/></h1>
    <p class="lead">A screen of <xsl:value-of select="$map/@name"/>
      <xsl:if test="@area"> in the area <code><xsl:value-of select="@area"/></code></xsl:if>.
      <xsl:choose>
        <xsl:when test="n:on">On <xsl:for-each select="n:on">
            <xsl:variable name="j" select="$journeys[@id = current()/@journey]"/>
            <xsl:variable name="stops" select="($j/n:stop/@station, $j/n:hop/@to) ! string(.)"/>
            <xsl:variable name="k" select="xs:integer(@stop)"/>
            <b style="color: {$j/@colour}"><xsl:value-of select="$j/@name"/></b>
            <xsl:text> (stop </xsl:text><xsl:value-of select="$k"/> of <xsl:value-of select="count($stops)"/>
            <xsl:if test="$k gt 1">; from <a href="station-{$stops[$k - 1]}.html"><xsl:value-of select="$stops[$k - 1]"/></a></xsl:if>
            <xsl:if test="$k lt count($stops)">; to <a href="station-{$stops[$k + 1]}.html"><xsl:value-of select="$stops[$k + 1]"/></a></xsl:if>
            <xsl:text>)</xsl:text><xsl:if test="position() ne last()">, </xsl:if></xsl:for-each>.</xsl:when>
        <xsl:otherwise>On no journey.</xsl:otherwise>
      </xsl:choose></p>

    <section>
      <h2 id="screen">The screen</h2>
      <xsl:choose>
        <xsl:when test="$c">
          <div class="screen">
            <xsl:call-template name="thumbnail">
              <xsl:with-param name="fold" select="doc(resolve-uri($c/@scene, $confirmations))/*"/>
              <xsl:with-param name="station" select="$id"/>
              <xsl:with-param name="exits" select="$sel"/>
              <xsl:with-param name="c" select="$c"/>
            </xsl:call-template>
            <div>
              <h3>The witness</h3>
              <p>The smallest data that reaches this screen from <a href="station-{$map/@start}.html"><xsl:value-of select="$map/@start"/></a>
                (solve-witness.xsl, from the guards alone):</p>
              <xsl:choose>
                <xsl:when test="$w/n:set"><ul><xsl:for-each select="$w/n:set"><li><code><xsl:value-of select="@leaf"/></code> = <code>"<xsl:value-of select="@value"/>"</code></li></xsl:for-each></ul></xsl:when>
                <xsl:otherwise><p>None: the form as it starts.</p></xsl:otherwise>
              </xsl:choose>
              <p>Path, <xsl:value-of select="$w/@hops"/> hops:
                <xsl:value-of select="$map/@start"/>
                <xsl:for-each select="$w/n:hop"> —<xsl:value-of select="@event"/><xsl:if test="@cond"> [<code><xsl:value-of select="@cond"/></code>]</xsl:if>→ <a href="station-{@to}.html"><xsl:value-of select="@to"/></a></xsl:for-each></p>
              <p class="small">Confirmed by the engine: the chart, driven along the path with this data,
                <xsl:value-of select="if ($c/@arrived = 'true') then 'stands here' else 'does NOT stand here'"/>
                (active: <xsl:value-of select="$c/@active"/>); <xsl:value-of select="$c/@guards-held"/> of
                <xsl:value-of select="$c/@guards"/> guards held when their events were sent.</p>
            </div>
          </div>
        </xsl:when>
        <xsl:otherwise>
          <p class="refused">No witness: <xsl:value-of select="$wit/n:refused[@station = $id]/@reason"/>. The solver
          refuses rather than guesses; this screen opens only with data a person supplies.</p>
        </xsl:otherwise>
      </xsl:choose>
    </section>

    <section>
      <h2 id="statechart">The statechart around it</h2>
      <xsl:call-template name="neighbourhood"><xsl:with-param name="id" select="$id"/><xsl:with-param name="sel" select="$sel"/></xsl:call-template>
      <table class="ntab">
        <caption class="small">Leaving, in the order the chart selects (this screen's transitions, then its areas'); the first enabled one is taken.</caption>
        <thead><tr><th>event</th><th>guard</th><th>to</th><th>taken</th></tr></thead>
        <tbody>
          <xsl:for-each select="$sel">
            <tr><td><xsl:value-of select="@event"/><xsl:if test="@area"> (area <xsl:value-of select="@source"/>)</xsl:if></td>
              <td><code><xsl:value-of select="@cond"/></code></td>
              <td><a href="station-{n:target(.)}.html"><xsl:value-of select="@target"/></a></td>
              <td><xsl:value-of select="@taken"/></td></tr>
          </xsl:for-each>
        </tbody>
      </table>
      <table class="ntab" id="arriving">
        <caption class="small">Arriving.</caption>
        <thead><tr><th>from</th><th>event</th><th>guard</th><th>taken</th></tr></thead>
        <tbody>
          <xsl:for-each select="$map/n:transition[n:target(.) = $id]">
            <tr><td><xsl:choose>
                  <xsl:when test="@area">anywhere in the area <xsl:value-of select="@source"/></xsl:when>
                  <xsl:otherwise><a href="station-{@source}.html"><xsl:value-of select="@source"/></a></xsl:otherwise>
                </xsl:choose></td><td><xsl:value-of select="@event"/></td>
              <td><code><xsl:value-of select="@cond"/></code></td><td><xsl:value-of select="@taken"/></td></tr>
          </xsl:for-each>
        </tbody>
      </table>
      <xsl:if test="n:assign">
        <p class="small">On entry the chart writes: <xsl:value-of select="string-join(n:assign ! concat(@location, ' = ', (@value, @expr)[1]), '; ')"/>.</p>
      </xsl:if>
    </section>
  </xsl:template>

  <!-- the scene's fold drawn as a phone-sized card: the visible screen group (a group hidden by
       its relevance hides everything in it, as XForms has it: the fold marks a control by its own
       binding's relevance only); each control its label and its value; under it the buttons that
       leave the screen, enabled or not under the witness -->
  <xsl:template name="thumbnail">
    <xsl:param name="fold" as="element()"/>
    <xsl:param name="station" as="xs:string"/>
    <xsl:param name="exits" as="element(n:transition)*"/>
    <xsl:param name="c" as="element(n:confirmation)"/>
    <xsl:variable name="g" select="$fold/svg:g[@visibility = 'visible']"/>
    <xsl:variable name="ctl" select="$g[1]/svg:g"/>
    <xsl:variable name="btns" select="$exits[not(@area)]"/>
    <xsl:variable name="H" select="56 + 40 * count($ctl) + 26 * count($btns) + 10"/>
    <svg xmlns="http://www.w3.org/2000/svg" class="thumb" viewBox="0 0 220 {$H}" role="img"
         aria-label="The {$station} screen with its witness: {count($g)} screen group(s) visible">
      <title>The <xsl:value-of select="$station"/> screen, from the scene target's fold</title>
      <rect x="2" y="2" width="216" height="{$H - 4}" rx="14" class="frame"/>
      <rect x="2" y="2" width="216" height="34" rx="14" class="bar"/>
      <text x="16" y="24" class="title"><xsl:value-of select="$g[1]/@s:label"/></text>
      <xsl:for-each select="$ctl">
        <xsl:variable name="y" select="48 + 40 * (position() - 1)"/>
        <text x="14" y="{$y + 8}" class="lbl"><xsl:value-of select="@s:label"/></text>
        <rect x="12" y="{$y + 12}" width="196" height="20" rx="4" class="box"/>
        <text x="18" y="{$y + 26}" class="val"><xsl:value-of select="string(.)"/></text>
      </xsl:for-each>
      <xsl:for-each select="$btns">
        <xsl:variable name="y" select="56 + 40 * count($ctl) + 26 * (position() - 1)"/>
        <xsl:variable name="on" select="not(@cond) or $c/n:exit[@transition = current()/@id]/@enabled = 'true'"/>
        <rect x="12" y="{$y}" width="196" height="20" rx="10" class="{if ($on) then 'btn' else 'btn off'}"/>
        <text x="110" y="{$y + 14}" text-anchor="middle" class="{if ($on) then 'btxt' else 'btxt off'}">
          <xsl:value-of select="concat(tokenize(@event)[1], ' → ', @target, if ($on) then '' else ' (guard closed)')"/></text>
      </xsl:for-each>
    </svg>
  </xsl:template>

  <!-- the statechart's neighbourhood: sources left, this state centre, targets right -->
  <xsl:template name="neighbourhood">
    <xsl:param name="id" as="xs:string"/>
    <xsl:param name="sel" as="element(n:transition)*"/>
    <xsl:variable name="ins" select="distinct-values($map/n:transition[n:target(.) = $id]/string(@source))"/>
    <xsl:variable name="outs" select="$sel"/>
    <xsl:variable name="rows" select="max((count($ins), count($outs), 1))"/>
    <xsl:variable name="H" select="20 + 30 * $rows"/>
    <xsl:variable name="cy" select="$H div 2"/>
    <svg xmlns="http://www.w3.org/2000/svg" class="chart" viewBox="0 0 640 {$H}" role="img"
         aria-label="{$id}: {count($ins)} states lead here, {count($outs)} transitions leave">
      <title>The statechart around <xsl:value-of select="$id"/></title>
      <xsl:for-each select="$ins">
        <xsl:variable name="y" select="15 + 30 * (position() - 1) + 15 * ($rows - count($ins))"/>
        <path d="M 130 {$y + 10} C 200 {$y + 10}, 200 {$cy}, 250 {$cy}" class="arc"/>
        <a href="{if ($map/n:station[@id = current()]) then concat('station-', ., '.html') else '#arriving'}">
          <rect x="10" y="{$y}" width="120" height="20" rx="8" class="node"/>
          <text x="70" y="{$y + 14}" text-anchor="middle" class="nname"><xsl:value-of select="if ($map/n:station[@id = current()]) then string(.) else concat('(area) ', .)"/></text></a>
      </xsl:for-each>
      <rect x="250" y="{$cy - 14}" width="120" height="28" rx="10" class="node here"/>
      <text x="310" y="{$cy + 4}" text-anchor="middle" class="nname"><xsl:value-of select="$id"/></text>
      <xsl:for-each select="$outs">
        <xsl:variable name="y" select="15 + 30 * (position() - 1) + 15 * ($rows - count($outs))"/>
        <path d="M 370 {$cy} C 420 {$cy}, 420 {$y + 10}, 510 {$y + 10}" class="{if (@cond) then 'arc guard' else 'arc'}"/>
        <text x="440" y="{$y + 7}" class="elbl"><xsl:value-of select="concat(tokenize(@event)[1], if (@cond) then ' [guard]' else '', if (@area) then ' (area)' else '')"/></text>
        <a href="station-{n:target(.)}.html"><rect x="510" y="{$y}" width="120" height="20" rx="8" class="node"/>
          <text x="570" y="{$y + 14}" text-anchor="middle" class="nname"><xsl:value-of select="n:target(.)"/></text></a>
      </xsl:for-each>
    </svg>
  </xsl:template>
</xsl:stylesheet>
