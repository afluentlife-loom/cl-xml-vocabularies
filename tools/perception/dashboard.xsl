<?xml version="1.0" encoding="UTF-8"?>
<!-- dashboard.xsl — the PERCEPTION DASHBOARD (decision of 2026-12-13: "Ultimate expression would probably be
     a control panel / dashboard. The transit map like view of the project was a great overview of
     architecture"). Run by the engine over a VIEWS manifest with an OVERVIEW (map.rnc), it imports
     view.xsl and adds:

     $page = 'index'     THE OVERVIEW, a transit map of the architecture, drawn here from data:
                         - LAYERS: the geometry review's map re-derived. Lines are the spec
                           families (the QT stack), stations the src/ modules; a module is on a
                           line when it carries at least MIN citations of the family. Station
                           order is the barycentre of the tracks a station serves, heaviest
                           module first on a tie, then by name. Every number comes from the
                           transit sources (transit.rnc); nothing is placed by hand. Drawn twice
                           from the same data: across (wide screens) and down (a phone);
                         - SUBSYSTEMS: one line per subsystem, its stations its doors. A mapped
                           line links each station to the door on its panel; a door relied on from
                           another module is an interchange with that module. A subsystem named but
                           not mapped is a dashed line with no stations;
                         - the controls proposed for exposing first.
     $page = KEY         A PANEL: view.xsl's subsystem page, with the declared self, the promises
                         (final only by a decision; the candidate shown), and the controls on it.
     $page = 'controls'  Every control (controls.rnc) in order of usefulness: its binding read
                         live (xsl:evaluate), what operating it would do and the dry run of it,
                         its level, its operator (not yet exposed), how its effect would be seen.

     Read-only: no form control, no script, no event handler. Every drawn control is an image with
     its words beside it.

     From the warp catalogue (decision of 2026-11-25), beyond view.xsl's:
       perceptual-control      levels, references, who sets them: each control placed on the ladder;
       svg-controls            controls drawn in SVG from data (a limit as a track with its doors,
                               a promise as a switch), read-only;
       xpath-bindings          a control bound by XPath to the live node it would change, never a
                               copy of its value;
       headless-first          the controls are data a meta agent could read before any human
                               control is wired;
       xforms-superset         read-only as XForms' readonly property is: declared, not drawn;
       dita-map-navigation     the overview a map, each panel a topic, the controls a reference. -->
<xsl:stylesheet version="3.0" xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:math="http://www.w3.org/2005/xpath-functions/math"
    xmlns:m="urn:cl-xml-vocabularies:subsystem-map"
    xmlns:o="urn:cl-xml-vocabularies:compilation-observations"
    xmlns:v="urn:cl-xml-vocabularies:subsystem-map/view"
    xmlns:d="urn:cl-xml-vocabularies:subsystem-map/dashboard"
    exclude-result-prefixes="#all">
  <xsl:import href="view.xsl"/>
  <xsl:output method="html" html-version="5" indent="no"/>

  <xsl:variable name="ov" select="$views/m:overview"/>
  <xsl:variable name="controls-uri" select="resolve-uri(string($ov/@controls), $base)"/>
  <xsl:variable name="transit" select="v:doc($ov/@transit)/m:transit"/>
  <xsl:variable name="fam" select="v:doc($ov/@families)/m:families"/>
  <xsl:variable name="controls" select="doc($controls-uri)/m:controls"/>
  <xsl:variable name="dry" select="v:doc($ov/@dry-runs)/m:dry-runs"/>
  <xsl:variable name="trials" select="v:doc($ov/@trials)/m:trials"/>
  <xsl:variable name="min" select="xs:integer($fam/@min)"/>

  <!-- ================================================================ the transit data -->

  <xsl:function name="d:family" as="xs:string?">
    <xsl:param name="key" as="xs:string"/>
    <xsl:sequence select="string(($fam/m:prefix[starts-with(upper-case($key), @key)])[1]/@family)[. ne '']"/>
  </xsl:function>

  <xsl:function name="d:module" as="xs:string?">
    <xsl:param name="file" as="xs:string?"/>
    <xsl:variable name="p" select="tokenize(string($file), '/')"/>
    <xsl:sequence select="if ($p[1] = 'src' and count($p) gt 2) then concat('src/', $p[2]) else ()"/>
  </xsl:function>

  <!-- citations per module and family -->
  <xsl:variable name="cells" as="element(d:cell)*">
    <xsl:for-each-group select="$transit/m:cite[exists(d:family(@key))]" group-by="concat(@module, '&#9;', d:family(@key))">
      <d:cell module="{@module}" family="{d:family(@key)}" n="{sum(current-group()/@n)}"/>
    </xsl:for-each-group>
  </xsl:variable>

  <xsl:variable name="lines" as="xs:string*" select="$fam/m:family[@name = $cells[xs:integer(@n) ge $min]/@family]/string(@name)"/>

  <xsl:function name="d:track" as="xs:integer">
    <xsl:param name="f" as="xs:string"/>
    <xsl:sequence select="index-of($lines, $f)[1] - 1"/>
  </xsl:function>

  <xsl:variable name="stations" as="element(d:station)*">
    <xsl:variable name="raw" as="element(d:station)*">
      <xsl:for-each-group select="$cells[xs:integer(@n) ge $min]" group-by="@module">
        <xsl:variable name="on" select="current-group()"/>
        <d:station module="{current-grouping-key()}"
                   bary="{sum($on ! (d:track(@family) * xs:integer(@n))) div sum($on/@n ! xs:integer(.))}"
                   size="{($transit/m:module[@name = current-grouping-key()]/@functions, 0)[1]}">
          <xsl:for-each select="$lines[. = $on/@family]">
            <d:on family="{.}" n="{$on[@family = current()]/@n}"/>
          </xsl:for-each>
        </d:station>
      </xsl:for-each-group>
    </xsl:variable>
    <xsl:perform-sort select="$raw">
      <xsl:sort select="xs:double(@bary)"/>
      <xsl:sort select="xs:integer(@size)" order="descending"/>
      <xsl:sort select="@module"/>
    </xsl:perform-sort>
  </xsl:variable>

  <!-- which panel a module is the home of -->
  <xsl:function name="d:panel-of" as="element(m:subsystem)*">
    <xsl:param name="module" as="xs:string"/>
    <xsl:sequence select="$views/m:subsystem[tokenize(string(v:doc(@map)/m:map/m:subsystem/@home)) = $module]"/>
  </xsl:function>

  <xsl:function name="d:colour" as="xs:string">
    <xsl:param name="f" as="xs:string"/>
    <xsl:sequence select="string(($fam/m:family[@name = $f]/@colour, '#333')[1])"/>
  </xsl:function>

  <!-- ===================================================================== the page shell -->

  <xsl:template match="/">
    <xsl:variable name="s" select="$views/m:subsystem[@key = $page]"/>
    <html lang="en">
      <head>
        <meta name="viewport" content="width=device-width, initial-scale=1"/>
        <title>
          <xsl:value-of select="if ($s) then concat($s/@title, ' — control panel')
                                else if ($page = 'controls') then 'Controls — perception dashboard'
                                else 'The engine — perception dashboard'"/>
        </title>
        <style><xsl:value-of select="$css"/><xsl:value-of select="$dcss"/></style>
      </head>
      <body>
        <nav class="crumbs" aria-label="Pages">
          <a href="index.html">
            <xsl:if test="$page = 'index'"><xsl:attribute name="aria-current" select="'page'"/></xsl:if>
            <xsl:text>Overview</xsl:text></a>
          <xsl:for-each select="$views/m:subsystem">
            <xsl:text> · </xsl:text>
            <a href="{@key}.html">
              <xsl:if test="@key = $page"><xsl:attribute name="aria-current" select="'page'"/></xsl:if>
              <xsl:value-of select="@title"/></a>
          </xsl:for-each>
          <xsl:text> · </xsl:text>
          <a href="controls.html">
            <xsl:if test="$page = 'controls'"><xsl:attribute name="aria-current" select="'page'"/></xsl:if>
            <xsl:text>Controls</xsl:text></a>
        </nav>
        <main>
          <xsl:choose>
            <xsl:when test="$s"><xsl:apply-templates select="$s" mode="page"/></xsl:when>
            <xsl:when test="$page = 'controls'"><xsl:call-template name="controls-page"/></xsl:when>
            <xsl:otherwise><xsl:call-template name="overview"/></xsl:otherwise>
          </xsl:choose>
        </main>
        <footer>
          <p>Generated by the engine from the transit, map, observation, check and controls XML
          (tools/perception/dashboard.xsl over view.xsl). Read-only: no control on these pages acts.
          Nothing here is a verdict. Transit sources at <xsl:value-of select="$transit/@engine"/>;
          maps at <xsl:value-of select="string-join(distinct-values($views/m:subsystem ! v:doc(@map)/m:map/@engine), ', ')"/>.</p>
        </footer>
      </body>
    </html>
  </xsl:template>

  <!-- ======================================================================= the overview -->

  <xsl:template name="overview">
    <h1>The engine, as a transit map</h1>
    <p class="lead"><xsl:value-of select="$ov/m:lead"/></p>
    <nav class="toc" aria-label="On this page">
      <a href="#subsystems">Subsystems</a> · <a href="#layers">Layers</a> ·
      <a href="#first-controls">Controls</a> · <a href="#tables">Tables</a>
    </nav>

    <section>
      <h2 id="subsystems">Subsystems: lines of doors</h2>
      <p>Each line is a subsystem; each station is one of its doors, the members other code calls.
      A mapped line links to its control panel and each station to its door there. A ring around a
      station is an interchange: the door is relied on from another module (named beside it). A
      dashed line is a subsystem that has been named but not mapped: no doors are known yet.<xsl:if test="$views/m:subsystem[d:status(v:doc(@map)/m:map/m:subsystem) = 'candidate']"> A
      long-dashed line marked <i>candidate</i> has been drawn as evidence only (from seed doors, or
      from a census candidate); its boundary is not declared until a decision declares it. A solid
      line marked <i>declared</i> is a boundary a decision made, which others may rely on.</xsl:if></p>
      <div class="lines">
        <xsl:for-each select="$views/m:subsystem">
          <xsl:call-template name="subsystem-line">
            <xsl:with-param name="s" select="."/>
          </xsl:call-template>
        </xsl:for-each>
        <xsl:for-each select="$ov/m:unmapped">
          <xsl:call-template name="unmapped-line">
            <xsl:with-param name="u" select="."/>
          </xsl:call-template>
        </xsl:for-each>
      </div>
    </section>

    <section>
      <h2 id="layers">Layers: the specifications and the modules that serve them</h2>
      <p>The geometry review's transit map, drawn again from its sources. Each line is a family of
      specifications, the QT stack from the bottom (XML, XSD, XDM) up, then the side branches. Each
      station is a module of <code>src/</code>; it stops on a line when its code cites that family
      at least <xsl:value-of select="$min"/> times. An interchange (bold, heavy connector) serves
      three or more lines. A module that is the home of a mapped subsystem links to its panel.
      Tap a station for its counts.</p>
      <figure class="transit">
        <div class="across"><xsl:call-template name="layers-across"/></div>
        <div class="down"><xsl:call-template name="layers-down"/></div>
        <figcaption class="small"><xsl:value-of select="count($stations)"/> stations,
          <xsl:value-of select="count($lines)"/> lines,
          <xsl:value-of select="count($stations[count(d:on) ge 3])"/> interchanges; from
          <xsl:value-of select="v:num($transit/@citation-edges)"/> citation edges and
          <xsl:value-of select="v:num($transit/@call-edges)"/> call edges.</figcaption>
      </figure>
    </section>

    <section>
      <h2 id="first-controls">Controls to expose first</h2>
      <p><xsl:value-of select="$controls/m:lead"/></p>
      <ol class="first">
        <xsl:for-each select="$controls/m:control[@first = 'true']">
          <xsl:sort select="xs:integer(@rank)"/>
          <li><a href="controls.html#{@id}"><xsl:value-of select="m:name"/></a>
            <span class="small"> · <xsl:value-of select="@kind"/> · read at <xsl:value-of select="m:level/@name"/>, set by <xsl:value-of select="m:level/@set-by"/></span></li>
        </xsl:for-each>
      </ol>
      <p class="small"><a href="controls.html">All <xsl:value-of select="count($controls/m:control)"/> controls</a>, in order of usefulness.</p>
    </section>

    <section>
      <h2 id="tables">Tables</h2>
      <details id="table-lines">
        <summary>Lines and their stations</summary>
        <ul class="small">
          <xsl:for-each select="reverse($lines)">
            <xsl:variable name="f" select="."/>
            <li><b style="color: {d:colour($f)}"><xsl:value-of select="$f"/></b>:
              <xsl:for-each select="$stations[d:on/@family = $f]">
                <xsl:sort select="xs:integer(d:on[@family = $f]/@n)" order="descending"/>
                <a href="#{v:id('station', @module)}"><xsl:value-of select="substring-after(@module, 'src/')"/></a>
                <xsl:text> </xsl:text><xsl:value-of select="d:on[@family = $f]/@n"/>
                <xsl:if test="position() ne last()">, </xsl:if>
              </xsl:for-each></li>
          </xsl:for-each>
        </ul>
      </details>
      <details id="table-stations">
        <summary>Stations, in map order</summary>
        <ul class="small">
          <xsl:for-each select="$stations">
            <li id="{v:id('station', @module)}"><code><xsl:value-of select="@module"/></code>
              <xsl:if test="count(d:on) ge 3"> (interchange)</xsl:if>
              · <xsl:value-of select="v:num(@size)"/> functions ·
              <xsl:value-of select="string-join(d:on ! concat(@family, ' ', @n), ', ')"/>
              <xsl:for-each select="d:panel-of(@module)"> · home of <a href="{@key}.html"><xsl:value-of select="@title"/></a></xsl:for-each></li>
          </xsl:for-each>
        </ul>
      </details>
      <details id="table-tunnels">
        <summary>Tunnels: the busiest call links between two stations</summary>
        <ul class="small">
          <xsl:for-each select="$transit/m:tunnel[@a = $stations/@module and @b = $stations/@module]">
            <xsl:sort select="xs:integer(@n)" order="descending"/>
            <xsl:if test="position() le 25">
              <li><xsl:value-of select="substring-after(@a, 'src/')"/> — <xsl:value-of select="substring-after(@b, 'src/')"/>: <xsl:value-of select="v:num(@n)"/></li>
            </xsl:if>
          </xsl:for-each>
        </ul>
      </details>
    </section>
  </xsl:template>

  <!-- one mapped subsystem as a line of doors, drawn down the page -->
  <xsl:template name="subsystem-line">
    <xsl:param name="s" as="element(m:subsystem)"/>
    <xsl:variable name="sub" select="v:doc($s/@map)/m:map/m:subsystem"/>
    <xsl:variable name="obs" select="v:doc($s/@observation)/m:observation"/>
    <xsl:variable name="doors" select="$sub/m:door[@visibility = ('public', 'final')]"/>
    <xsl:variable name="home" select="tokenize(string($sub/@home))"/>
    <xsl:variable name="row" select="44"/>
    <xsl:variable name="h" select="34 + count($doors) * $row"/>
    <xsl:variable name="cand" select="d:status($sub) = 'candidate'"/>
    <article class="line {if ($cand) then 'mapped candidate' else 'mapped'}" id="line-{$s/@key}">
      <h3><a href="{$s/@key}.html"><xsl:value-of select="$s/@title"/></a>
        <xsl:text> </xsl:text><xsl:choose><xsl:when test="$cand"><span class="chip proposed">candidate</span></xsl:when><xsl:otherwise><span class="chip final">declared</span></xsl:otherwise></xsl:choose>
        <span class="small"> · <xsl:value-of select="if ($cand) then 'a candidate, not declared' else concat('declared by decision ', $sub/m:declared/@by)"/> · <xsl:value-of select="count($doors)"/> doors<xsl:variable name="wide" select="distinct-values(v:doc($s/@check)/*/o:learning/@door)"/><xsl:if test="exists($wide)"> · <a href="{$s/@key}.html#learning"><xsl:value-of select="count($wide)"/> wide (learning)</a></xsl:if> · home <code><xsl:value-of select="$sub/@home"/></code></span></h3>
      <svg xmlns="http://www.w3.org/2000/svg" class="strip" viewBox="0 0 340 {$h}" role="img"
           aria-label="{$s/@title}{if ($cand) then ' (a candidate, not declared)' else ''}: {count($doors)} doors, each a station">
        <title><xsl:value-of select="$s/@title"/><xsl:if test="$cand"> (a candidate, not declared)</xsl:if>: a line of <xsl:value-of select="count($doors)"/> doors</title>
        <line x1="22" y1="18" x2="22" y2="{$h - 16}" class="{if ($cand) then 'sline cand' else 'sline'}"/>
        <xsl:for-each select="$doors">
          <xsl:variable name="y" select="34 + (position() - 1) * $row"/>
          <xsl:variable name="away" select="distinct-values(m:caller/d:module(@file))[not(. = $home)]"/>
          <xsl:variable name="cr" select="v:crossed($obs, @name)"/>
          <a href="{$s/@key}.html#{v:id('door', @name)}">
            <xsl:if test="exists($away)"><circle cx="22" cy="{$y}" r="11" class="ring"/></xsl:if>
            <circle cx="22" cy="{$y}" r="7" class="stop {v:orient(.)}"/>
            <text x="42" y="{$y - 2}" class="sname"><xsl:value-of select="replace(v:short(@name), '^[^:]+::', '')"/></text>
            <text x="42" y="{$y + 13}" class="ssub">
              <xsl:value-of select="string-join((
                  if (@visibility = 'final') then 'final (promised)' else if (@promise = 'candidate') then 'promise candidate' else if (@stable) then 'stable' else 'public',
                  if ($cr) then concat('crossed at ', $cr) else 'never crossed',
                  if (exists($away)) then concat('↔ ', string-join($away ! substring-after(., 'src/'), ', ')) else ()), ' · ')"/>
            </text>
          </a>
        </xsl:for-each>
      </svg>
    </article>
  </xsl:template>

  <xsl:template name="unmapped-line">
    <xsl:param name="u" as="element(m:unmapped)"/>
    <article class="line unmapped">
      <h3><xsl:value-of select="$u/@name"/> <span class="small"> · unmapped · home <code><xsl:value-of select="$u/@home"/></code></span></h3>
      <svg xmlns="http://www.w3.org/2000/svg" class="strip" viewBox="0 0 340 52" role="img"
           aria-label="{$u/@name}: unmapped, no doors known">
        <title><xsl:value-of select="$u/@name"/>: unmapped</title>
        <line x1="22" y1="10" x2="22" y2="44" class="sline dashed"/>
        <circle cx="22" cy="27" r="7" class="stop none"/>
        <text x="42" y="24" class="ssub">no doors known yet</text>
        <text x="42" y="39" class="ssub"><xsl:value-of select="normalize-space($u)"/></text>
      </svg>
    </article>
  </xsl:template>

  <!-- the layers map across the page (wide screens) -->
  <xsl:template name="layers-across">
    <xsl:variable name="L" select="190"/><xsl:variable name="T" select="150"/>
    <xsl:variable name="DX" select="74"/><xsl:variable name="DY" select="46"/>
    <xsl:variable name="n" select="count($lines)"/>
    <xsl:variable name="W" select="$L + $DX * count($stations) + 60"/>
    <xsl:variable name="H" select="$T + $DY * $n + 40"/>
    <svg xmlns="http://www.w3.org/2000/svg" class="tmap" viewBox="0 0 {$W} {$H}" role="img"
         style="width: {$W div 16}rem; max-width: none"
         aria-label="Transit map: {$n} lines of specifications, {count($stations)} module stations">
      <title>The layers: spec families as lines, modules as stations</title>
      <xsl:for-each select="$lines">
        <xsl:variable name="f" select="."/>
        <xsl:variable name="y" select="$T + $DY * ($n - 1 - d:track($f))"/>
        <xsl:variable name="xs" select="for $i in 1 to count($stations) return
                                        if ($stations[$i]/d:on/@family = $f) then $L + $DX * ($i - 1) + $DX div 2 else ()"/>
        <text x="{$L - 12}" y="{$y + 4}" text-anchor="end" fill="{d:colour($f)}" class="lname"><xsl:value-of select="$f"/></text>
        <line x1="{min($xs)}" y1="{$y}" x2="{max($xs)}" y2="{$y}" stroke="{d:colour($f)}" class="track"/>
      </xsl:for-each>
      <xsl:for-each select="$stations">
        <xsl:variable name="cx" select="$L + $DX * (position() - 1) + $DX div 2"/>
        <xsl:variable name="ys" select="sort(d:on ! ($T + $DY * ($n - 1 - d:track(@family))))"/>
        <xsl:call-template name="station">
          <xsl:with-param name="st" select="."/>
          <xsl:with-param name="pts" select="for $o in d:on return ($cx, $T + $DY * ($n - 1 - d:track($o/@family)))"/>
          <xsl:with-param name="from" select="($cx, $ys[1])"/>
          <xsl:with-param name="to" select="($cx, $ys[last()])"/>
          <xsl:with-param name="label" select="($cx, $T - 30)"/>
          <xsl:with-param name="rotate" select="-50"/>
        </xsl:call-template>
      </xsl:for-each>
    </svg>
  </xsl:template>

  <!-- the same map down the page (a phone): lines are columns, stations rows -->
  <xsl:template name="layers-down">
    <xsl:variable name="L" select="122"/><xsl:variable name="T" select="150"/>
    <xsl:variable name="DX" select="16"/><xsl:variable name="DY" select="26"/>
    <xsl:variable name="n" select="count($lines)"/>
    <xsl:variable name="W" select="$L + $DX * $n + 14"/>
    <xsl:variable name="H" select="$T + $DY * count($stations) + 10"/>
    <svg xmlns="http://www.w3.org/2000/svg" class="tmap" viewBox="0 0 {$W} {$H}" role="img"
         aria-label="Transit map, down the page: {$n} lines of specifications, {count($stations)} module stations">
      <title>The layers, drawn down the page</title>
      <xsl:for-each select="$lines">
        <xsl:variable name="f" select="."/>
        <xsl:variable name="x" select="$L + $DX * d:track($f)"/>
        <xsl:variable name="ys" select="for $i in 1 to count($stations) return
                                        if ($stations[$i]/d:on/@family = $f) then $T + $DY * ($i - 1) + 10 else ()"/>
        <text transform="translate({$x + 4},{$T - 10}) rotate(-90)" fill="{d:colour($f)}" class="lname small-l"><xsl:value-of select="$f"/></text>
        <line x1="{$x}" y1="{min($ys)}" x2="{$x}" y2="{max($ys)}" stroke="{d:colour($f)}" class="track thin"/>
      </xsl:for-each>
      <xsl:for-each select="$stations">
        <xsl:variable name="cy" select="$T + $DY * (position() - 1) + 10"/>
        <xsl:variable name="xs" select="sort(d:on ! ($L + $DX * d:track(@family)))"/>
        <xsl:call-template name="station">
          <xsl:with-param name="st" select="."/>
          <xsl:with-param name="pts" select="for $o in d:on return ($L + $DX * d:track($o/@family), $cy)"/>
          <xsl:with-param name="from" select="($xs[1], $cy)"/>
          <xsl:with-param name="to" select="($xs[last()], $cy)"/>
          <xsl:with-param name="label" select="($L - 8, $cy + 4)"/>
          <xsl:with-param name="rotate" select="0"/>
          <xsl:with-param name="small" select="true()"/>
        </xsl:call-template>
      </xsl:for-each>
    </svg>
  </xsl:template>

  <xsl:template name="station">
    <xsl:param name="st" as="element(d:station)"/>
    <xsl:param name="pts" as="xs:double*"/>
    <xsl:param name="from" as="xs:double+"/>
    <xsl:param name="to" as="xs:double+"/>
    <xsl:param name="label" as="xs:double+"/>
    <xsl:param name="rotate" as="xs:integer"/>
    <xsl:param name="small" as="xs:boolean" select="false()"/>
    <xsl:variable name="big" select="count($st/d:on) ge 3"/>
    <xsl:variable name="panel" select="d:panel-of($st/@module)"/>
    <xsl:variable name="name" select="substring-after($st/@module, 'src/')"/>
    <a href="{if ($panel) then concat($panel[1]/@key, '.html') else concat('#', v:id('station', $st/@module))}">
      <xsl:if test="count($st/d:on) gt 1">
        <line x1="{$from[1]}" y1="{$from[2]}" x2="{$to[1]}" y2="{$to[2]}" class="{if ($big) then 'conn big' else 'conn'}"/>
      </xsl:if>
      <xsl:for-each select="$st/d:on">
        <xsl:variable name="i" select="position()"/>
        <circle cx="{$pts[2 * $i - 1]}" cy="{$pts[2 * $i]}"
                r="{if ($small) then (if ($big) then 5.5 else 4.5) else (if ($big) then 8 else 6)}"
                class="tstop" stroke="{if (count($st/d:on) gt 1) then 'currentColor' else d:colour(@family)}">
          <title><xsl:value-of select="concat($name, ' on ', @family, ': ', @n, ' citations')"/></title>
        </circle>
      </xsl:for-each>
      <text class="{string-join(('sta', if ($big) then 'big' else (), if ($panel) then 'home' else (), if ($small) then 'small-s' else ()), ' ')}">
        <xsl:choose>
          <xsl:when test="$rotate ne 0">
            <xsl:attribute name="transform" select="concat('translate(', $label[1], ',', $label[2], ') rotate(', $rotate, ')')"/>
          </xsl:when>
          <xsl:otherwise>
            <xsl:attribute name="x" select="$label[1]"/><xsl:attribute name="y" select="$label[2]"/>
            <xsl:attribute name="text-anchor" select="'end'"/>
          </xsl:otherwise>
        </xsl:choose>
        <xsl:value-of select="$name"/><xsl:if test="$panel"> ▸</xsl:if>
      </text>
    </a>
  </xsl:template>

  <!-- ============================================================== a panel's additions -->

  <xsl:template name="toc-extra">
    <xsl:text> · </xsl:text><a href="#self">Self</a> · <a href="#promises">Promises</a> · <a href="#served">Served hooks</a> · <a href="#stability">Stability</a> · <a href="#controls">Controls</a>
  </xsl:template>

  <!-- a subsystem's status: DECLARED only when a decision declared it (its declaration carries no
       candidate mark); everything else, a census candidate included, is a CANDIDATE (decision of 2026-12-13) -->
  <xsl:function name="d:status" as="xs:string">
    <xsl:param name="sub" as="element(m:subsystem)?"/>
    <xsl:sequence select="if (exists($sub/m:declared[empty(@status)])) then 'declared' else 'candidate'"/>
  </xsl:function>

  <!-- the levels' order, fastest first, for the lean beside give and take -->
  <xsl:function name="d:level-n" as="xs:integer?">
    <xsl:param name="levels" as="element(m:levels)?"/>
    <xsl:param name="name" as="xs:string?"/>
    <xsl:sequence select="$levels/m:level[@name = $name]/xs:integer(@n)"/>
  </xsl:function>

  <xsl:function name="d:median" as="xs:double?">
    <xsl:param name="xs" as="xs:integer*"/>
    <xsl:variable name="s" select="sort($xs)"/>
    <xsl:variable name="n" select="count($s)"/>
    <xsl:sequence select="if ($n = 0) then () else if ($n mod 2 = 1) then xs:double($s[($n + 1) idiv 2])
                          else ($s[$n idiv 2] + $s[$n idiv 2 + 1]) div 2"/>
  </xsl:function>

  <xsl:function name="d:level-span" as="xs:string">
    <xsl:param name="levels" as="element(m:levels)?"/>
    <xsl:param name="x" as="xs:double?"/>
    <xsl:sequence select="if (empty($x)) then 'none'
                          else string-join(distinct-values(($levels/m:level[xs:integer(@n) = floor($x)]/@name,
                                                            $levels/m:level[xs:integer(@n) = ceiling($x)]/@name)), ' to ')"/>
  </xsl:function>

  <!-- Cramér's V over a map's specials, level x ownership (the rule of the earlier rounds' tables) -->
  <xsl:function name="d:cramers-v" as="xs:double?">
    <xsl:param name="specials" as="element(m:special)*"/>
    <xsl:variable name="s" select="$specials[@level]"/>
    <xsl:variable name="levels" select="distinct-values($s/@level)"/>
    <xsl:variable name="owns" select="distinct-values($s/@ownership)"/>
    <xsl:variable name="n" select="count($s)"/>
    <xsl:variable name="k" select="min((count($levels), count($owns))) - 1"/>
    <xsl:if test="$n gt 0 and $k ge 1">
      <xsl:variable name="chi2" select="sum(
          for $lv in $levels, $o in $owns return
            let $obs := count($s[@level = $lv][@ownership = $o]),
                $exp := count($s[@level = $lv]) * count($s[@ownership = $o]) div $n
            return ($obs - $exp) * ($obs - $exp) div $exp)"/>
      <xsl:sequence select="math:sqrt($chi2 div ($n * $k))"/>
    </xsl:if>
  </xsl:function>

  <!-- beside the give and take by level (view.xsl's axes table): the lean between the axes for this
       subsystem alone, and the levels what it gives and what it takes sit at -->
  <xsl:template name="axes-extra">
    <xsl:param name="s" as="element(m:subsystem)"/>
    <xsl:variable name="map" select="v:doc($s/@map)/m:map"/>
    <xsl:variable name="sub" select="$map/m:subsystem"/>
    <xsl:variable name="obs" select="v:doc($s/@observation)/m:observation"/>
    <xsl:variable name="lv" select="$map/m:levels"/>
    <xsl:variable name="V" select="d:cramers-v($sub/m:special)"/>
    <xsl:variable name="gives" select="($sub/m:door[@visibility = ('public', 'final')] ! d:level-n($lv, v:crossed($obs, @name)),
                                        $sub/m:special[@visibility = 'overrides'] ! d:level-n($lv, @level))"/>
    <xsl:variable name="takes" select="$sub/m:special[@orientation = 'alloic'][@direction = 'takes'] ! d:level-n($lv, @level)"/>
    <xsl:variable name="gm" select="d:median($gives)"/>
    <xsl:variable name="tm" select="d:median($takes)"/>
    <p class="lean" id="lean"><b>The lean between the axes, for this subsystem alone:</b>
      <xsl:choose>
        <xsl:when test="exists($V)"> Cramér's V <b><xsl:value-of select="format-number($V, '0.00')"/></b> over
          <xsl:value-of select="count($sub/m:special[@level])"/> specials (level against owned or handed in).
          <xsl:value-of select="if ($V ge 0.5) then 'Strong: here, where a special is set predicts whose it is.'
                                else if ($V ge 0.3) then 'Moderate: where a special is set says something about whose it is.'
                                else 'Weak: where a special is set says little about whose it is.'"/></xsl:when>
        <xsl:otherwise> not defined: its specials sit on one level, or are all owned or all handed in.</xsl:otherwise>
      </xsl:choose>
      What it gives (doors where they are crossed, hooks it fills where they are set) sits at
      <b><xsl:value-of select="d:level-span($lv, $gm)"/></b> (median of <xsl:value-of select="count($gives)"/>); what it
      takes (handed-in and abstract specials) at <b><xsl:value-of select="d:level-span($lv, $tm)"/></b> (median of
      <xsl:value-of select="count($takes)"/>).<xsl:if test="exists($gm) and exists($tm)">
      <xsl:value-of select="if ($gm gt $tm) then ' It gives on slower levels than it takes: others can rely on it over a longer window than it relies on them.'
                            else if ($gm = $tm) then ' It gives and takes at the same level.'
                            else ' It gives on faster levels than it takes.'"/></xsl:if></p>
  </xsl:template>

  <xsl:template name="panel-top">
    <xsl:param name="s" as="element(m:subsystem)"/>
    <xsl:variable name="map" select="v:doc($s/@map)/m:map"/>
    <xsl:variable name="sub" select="$map/m:subsystem"/>
    <xsl:variable name="status" select="d:status($sub)"/>
    <xsl:variable name="mine" select="$controls/m:control[tokenize(@panels) = $s/@key]"/>
    <section>
      <h2 id="self">The self</h2>
      <xsl:choose>
        <xsl:when test="$status = 'declared'">
          <p><span class="chip final">declared</span> <b>Declared by decision <xsl:value-of select="$sub/m:declared/@by"/>.</b>
          Its <xsl:value-of select="count($sub/m:declared/m:seed)"/> seed doors and every member they
          dominate (<xsl:value-of select="v:num($sub/@members)"/> members) are a boundary others may rely
          on; only a decision changes or withdraws it. Doors and specials read "outside" against this
          one self.</p>
        </xsl:when>
        <xsl:when test="$sub/m:declared">
          <p><span class="chip proposed">candidate</span> <b>Not declared.</b> Drawn from
          <xsl:value-of select="count($sub/m:declared/m:seed)"/> seed doors and every member they
          dominate (<xsl:value-of select="v:num($sub/@members)"/> members)<xsl:if test="$sub/m:declared/@by">,
          and kept a candidate by decision <xsl:value-of select="$sub/m:declared/@by"/> until its own
          investigation and a decision declare it</xsl:if>. That is evidence only: its boundary becomes
          something others may rely on when a decision declares it. Doors and specials read "outside"
          against this candidate self.</p>
        </xsl:when>
        <xsl:otherwise>
          <p><span class="chip proposed">candidate</span> <b>Not declared.</b> Found from a census
          candidate: its members are the candidate's originals and what they dominate; doors read
          "outside" against the members, specials against the home directory
          <code><xsl:value-of select="$sub/@home"/></code>. No decision has declared it.</p>
        </xsl:otherwise>
      </xsl:choose>
      <xsl:if test="$sub/m:declared/m:seed">
        <ul class="small">
          <xsl:for-each select="$sub/m:declared/m:seed">
            <li>seed <a href="#{v:id('door', @name)}"><code><xsl:value-of select="v:short(@name)"/></code></a> (<xsl:value-of select="@file"/>)</li>
          </xsl:for-each>
        </ul>
      </xsl:if>
      <xsl:if test="$s/m:seeds-chosen">
        <p class="small"><b>How the seeds were chosen.</b> <xsl:value-of select="$s/m:seeds-chosen"/></p>
      </xsl:if>
      <xsl:variable name="sh" select="if ($s/@shared) then v:doc($s/@shared)/shared-helpers else ()"/>
      <xsl:if test="$sh">
        <xsl:variable name="multi" select="$sh/helper[count(tokenize(@seeds)) ge 2]"/>
        <xsl:variable name="others" select="$sh/helper[xs:integer(@planner) gt 0 or xs:integer(@globals) gt 0]"/>
        <h3 id="shared">Shared helpers</h3>
        <p><xsl:value-of select="count($sh/helper)"/> functions outside the subsystem are called by its
        members. <b><xsl:value-of select="count($multi)"/></b> are called from two seeds' parts, and
        <b><xsl:value-of select="count($others)"/></b> are also called from another mapped
        subsystem.</p>
        <details>
          <summary>Called from two or more seeds (<xsl:value-of select="count($multi)"/>)</summary>
          <ul class="small">
            <xsl:for-each select="$multi">
              <li><code><xsl:value-of select="v:short(@name)"/></code>
                <xsl:value-of select="if (@other-callers = '0') then ' · no other caller: inside, taken together'
                                      else concat(' · ', @other-callers, ' other callers in ', string-join(tokenize(@dirs), ', '))"/></li>
            </xsl:for-each>
          </ul>
        </details>
        <details>
          <summary>Also called from another mapped subsystem (<xsl:value-of select="count($others)"/>)</summary>
          <ul class="small">
            <xsl:for-each select="$others">
              <li><code><xsl:value-of select="v:short(@name)"/></code> ·
                <xsl:value-of select="string-join((if (@planner != '0') then concat('planner ', @planner) else (),
                                                   if (@globals != '0') then concat('globals ', @globals) else ()), ', ')"/></li>
            </xsl:for-each>
          </ul>
        </details>
      </xsl:if>
    </section>

    <section>
      <h2 id="promises">Promises</h2>
      <xsl:variable name="made" select="$sub/m:door[m:promise]"/>
      <p><b>Final: <xsl:value-of select="count($sub/m:door[@visibility = 'final'])"/>.</b> A door is
      final only when a decision promises it to others, and only a decision withdraws the promise.
      <em>Stable</em> is evidence (its callers held over the last landings), never a promise.</p>
      <xsl:for-each select="$made">
        <xsl:variable name="p" select="m:promise"/>
        <article class="promise" id="{v:id('promise', @name)}">
          <h3><span class="chip final">final</span> <a href="#{v:id('door', @name)}"><code><xsl:value-of select="v:short(@name)"/></code></a></h3>
          <dl class="cdl">
            <dt>What</dt><dd><xsl:value-of select="$p/@what"/></dd>
            <dt>To whom</dt><dd><xsl:value-of select="$p/@to"/></dd>
            <dt>Evidence</dt><dd><xsl:value-of select="$p/@evidence"/></dd>
            <dt>Made by</dt><dd>decision <xsl:value-of select="$p/@by"/> (<xsl:value-of select="$p/@date"/>); withdrawn by <xsl:value-of select="$p/@withdrawn-by"/></dd>
            <dt>Kept now?</dt>
            <dd><xsl:variable name="from" select="m:caller[not(starts-with(@file, concat($sub/@home, '/')))]"/>
              <xsl:value-of select="count($from)"/> outside caller<xsl:if test="count($from) ne 1">s</xsl:if> beyond
              <code><xsl:value-of select="$sub/@home"/></code> (<xsl:value-of select="string-join(distinct-values($from/@file), ', ')"/>);
              <xsl:value-of select="if (@stable) then concat('callers unchanged over the last ', @stable, ' landings') else 'callers changed within the window: the check reports it'"/>.</dd>
          </dl>
        </article>
      </xsl:for-each>
      <xsl:variable name="cands" select="$sub/m:door[@promise = 'candidate']"/>
      <xsl:for-each select="$cands">
        <p class="cand"><span class="chip proposed">promise candidate</span> <a href="#{v:id('door', @name)}"><code><xsl:value-of select="v:short(@name)"/></code></a>: relied on from beyond <code><xsl:value-of select="$sub/@home"/></code>.</p>
      </xsl:for-each>
      <xsl:if test="$status = 'candidate' and $cands">
        <p class="small">This subsystem is itself only a candidate. A promise is made by a subsystem to
        those who rely on it, so it waits on two decisions, in order: one that declares this boundary,
        then one that makes the promise.</p>
      </xsl:if>
      <xsl:if test="empty($made) and empty($cands)">
        <p class="small">No promise and no candidate here: no stable door of this subsystem is relied
        on from beyond its home. The one promise made so far is on the
        <a href="controls.html#{($controls/m:control[@kind = 'promise'])[1]/@id}">controls page</a>.</p>
      </xsl:if>
    </section>

    <xsl:call-template name="served">
      <xsl:with-param name="s" select="$s"/>
    </xsl:call-template>
    <xsl:call-template name="stability">
      <xsl:with-param name="s" select="$s"/>
    </xsl:call-template>
  </xsl:template>

  <!-- the hooks the subsystem fills in someone else's code (overrides), each as a component it
       serves to another party, with the swap-layer question (decision of 2026-12-13) and its evidence -->
  <xsl:template name="served">
    <xsl:param name="s" as="element(m:subsystem)"/>
    <xsl:variable name="sub" select="v:doc($s/@map)/m:map/m:subsystem"/>
    <xsl:variable name="sv" select="if ($s/@served) then v:doc($s/@served)/served else ()"/>
    <xsl:variable name="ovs" select="$sub/m:special[@visibility = 'overrides']"/>
    <section>
      <h2 id="served">Served hooks: components another party relies on</h2>
      <p>An <em>override</em> is a hook declared in someone else's code that this subsystem fills.
      Once others rely on it, it is a component this subsystem serves to them: reliance across the
      home, like a promise candidate. For each, the question an investigation asks is whether it
      needs a <em>swap layer</em> (a stated contract with replaceable providers). It is answered from
      the evidence below; none is built by default.</p>
      <xsl:if test="empty($ovs)">
        <p class="small">None: this subsystem fills no hook declared outside it.</p>
      </xsl:if>
      <xsl:for-each select="$ovs">
        <xsl:variable name="e" select="$sv/special[@name = current()/@name]"/>
        <article class="served" id="{v:id('served', @name)}">
          <h3><code><xsl:value-of select="v:short(@name)"/></code> <span class="chip overrides">served</span></h3>
          <dl class="cdl">
            <dt>Served to</dt><dd>the code that declares and reads the hook, in <code><xsl:value-of select="@defined-in"/></code><xsl:if test="$e">: <xsl:value-of select="$e/@outside-readers"/> reader<xsl:if test="$e/@outside-readers != '1'">s</xsl:if> outside this subsystem (<xsl:value-of select="string-join(tokenize($e/@reader-dirs), ', ')"/>)</xsl:if></dd>
            <dt>How it is filled</dt>
            <dd><xsl:choose>
                <xsl:when test="tokenize($e/@installed-as) = 'function-object'">installed as a function <b>object</b> when the image loads: a call through the hook bypasses the function's name, so neither the mention graph nor a watcher on the door sees who relies on it (hidden)</xsl:when>
                <xsl:when test="tokenize($e/@installed-as) = 'name'">installed by <b>name</b> when the image loads: each call looks the function up, so the reliance is visible and the name is already a minimal swap point</xsl:when>
                <xsl:when test="$e">set by <xsl:value-of select="$e/@member-setters"/> member<xsl:if test="$e/@member-setters != '1'">s</xsl:if><xsl:if test="normalize-space($e/@installed-as)">; installed as <xsl:value-of select="$e/@installed-as"/></xsl:if></xsl:when>
                <xsl:otherwise>not recorded</xsl:otherwise>
              </xsl:choose> · set at <a href="#level-{@level}"><xsl:value-of select="(@level, 'no level')[1]"/></a></dd>
            <dt>Swap layer?</dt>
            <dd><span class="chip proposed">open question</span> Asked, not answered: how much is relied on
              (<xsl:value-of select="($e/@outside-readers, '?')[1]"/> static readers; run-time reliance where watched),
              how hidden (<xsl:value-of select="if (tokenize($e/@installed-as) = 'function-object') then 'hidden from the watcher' else 'visible'"/>),
              how stable (see <a href="#stability">stability</a>).</dd>
          </dl>
        </article>
      </xsl:for-each>
    </section>
  </xsl:template>

  <!-- stability per level, each over its own window (decisions of 2026-12-13, 2026-12-13) -->
  <xsl:template name="stability">
    <xsl:param name="s" as="element(m:subsystem)"/>
    <xsl:variable name="st" select="if ($s/@stability) then v:doc($s/@stability)/m:stability else ()"/>
    <section>
      <h2 id="stability">Stability per level</h2>
      <p>Stability is judged at each control level over that level's own window: a run repeated at
      evaluation, a compilation repeated, one landing to the next, the last landings at the
      trajectory. It is evidence for others, never a promise; its purpose is less work for whoever
      relies on this subsystem.</p>
      <xsl:choose>
        <xsl:when test="$st">
          <table class="ctab stab">
            <caption>Each level, its window, what was compared</caption>
            <thead><tr><th scope="col">level</th><th scope="col">window</th><th scope="col">result</th></tr></thead>
            <tbody>
              <xsl:for-each select="$st/m:level">
                <tr><th scope="row"><a href="#level-{@name}"><xsl:value-of select="@name"/></a></th>
                  <td><xsl:value-of select="@window"/><br/><span class="small"><xsl:value-of select="@compared"/></span></td>
                  <td><span class="chip {if (@result = 'stable') then 'public' else if (@result = 'changed') then 'proposed' else 'none'}"><xsl:value-of select="@result"/></span>
                    <br/><span class="small"><xsl:value-of select="normalize-space(.)"/></span></td></tr>
              </xsl:for-each>
            </tbody>
          </table>
        </xsl:when>
        <xsl:otherwise><p class="small">Not measured for this subsystem.</p></xsl:otherwise>
      </xsl:choose>
    </section>
  </xsl:template>

  <xsl:template name="panel-bottom">
    <xsl:param name="s" as="element(m:subsystem)"/>
    <xsl:variable name="mine" select="$controls/m:control[tokenize(@panels) = $s/@key]"/>
    <section>
      <h2 id="controls">Controls on this panel</h2>
      <p class="small">Declared as data, read-only: none acts. In order of usefulness; the full list
      is on the <a href="controls.html">controls page</a>.</p>
      <xsl:for-each select="$mine">
        <xsl:sort select="xs:integer(@rank)"/>
        <xsl:apply-templates select="." mode="card">
          <xsl:with-param name="here" select="$s/@key"/>
        </xsl:apply-templates>
      </xsl:for-each>
    </section>
  </xsl:template>

  <!-- ===================================================================== the controls -->

  <!-- the one node a control is bound to, read live -->
  <xsl:function name="d:target" as="node()*">
    <xsl:param name="c" as="element(m:control)"/>
    <xsl:evaluate xpath="string($c/m:binds/@select)"
                  context-item="doc(resolve-uri(string($c/m:binds/@document), $controls-uri))"
                  namespace-context="$c/m:binds"/>
  </xsl:function>

  <xsl:function name="d:value" as="xs:string">
    <xsl:param name="t" as="node()*"/>
    <xsl:sequence select="
      if (count($t) ne 1) then concat('binding selects ', count($t), ' nodes')
      else if ($t instance of attribute()) then v:num(string($t))
      else if ($t/self::m:declared) then string-join($t/m:seed ! v:short(@name), ', ')
      else if ($t/self::m:frame) then concat($t/@name, ': ', normalize-space($t))
      else normalize-space(string($t))"/>
  </xsl:function>

  <xsl:template name="controls-page">
    <h1>Controls</h1>
    <p class="lead"><xsl:value-of select="$controls/m:lead"/></p>
    <p class="small">Who may operate each: <b>not yet exposed</b>, for every control. The candidates
    for later are David, a decision, a landing and a meta agent. A control <em>held in code</em>
    lives in a Lisp form today: exposing it needs a change under <code>src/</code> first.</p>
    <table class="ctab">
      <caption>All controls, most useful first</caption>
      <thead><tr><th scope="col">#</th><th scope="col">control</th><th scope="col">ladder</th><th scope="col">held</th></tr></thead>
      <tbody>
        <xsl:for-each select="$controls/m:control">
          <xsl:sort select="xs:integer(@rank)"/>
          <tr><td><xsl:value-of select="@rank"/><xsl:if test="@first"> ★</xsl:if></td>
            <td><a href="#{@id}"><xsl:value-of select="m:name"/></a></td>
            <td><xsl:value-of select="m:level/@name"/></td>
            <td><xsl:value-of select="m:binds/@held"/></td></tr>
        </xsl:for-each>
      </tbody>
    </table>
    <p class="small">★ proposed for exposing first.</p>
    <xsl:for-each select="$controls/m:control">
      <xsl:sort select="xs:integer(@rank)"/>
      <xsl:apply-templates select="." mode="card">
        <xsl:with-param name="here" select="'controls'"/>
      </xsl:apply-templates>
    </xsl:for-each>
  </xsl:template>

  <xsl:template match="m:control" mode="card">
    <xsl:param name="here" as="xs:string"/>
    <xsl:variable name="t" select="d:target(.)"/>
    <xsl:variable name="c" select="."/>
    <article class="control {@kind}" id="{if ($here = 'controls') then @id else concat('control-', @id)}"
             data-binding-count="{count($t)}">
      <h3><xsl:value-of select="m:name"/>
        <span class="score">#<xsl:value-of select="@rank"/><xsl:if test="@first"> ★</xsl:if></span></h3>
      <p class="status"><span class="chip {@kind}"><xsl:value-of select="@kind"/></span>
        <xsl:text> </xsl:text><span class="chip read">read-only</span>
        <xsl:text> </xsl:text><span class="chip {if (m:binds/@held = 'code') then 'folded' else 'public'}">held in <xsl:value-of select="m:binds/@held"/></span></p>
      <xsl:call-template name="appearance">
        <xsl:with-param name="c" select="$c"/>
        <xsl:with-param name="t" select="$t"/>
        <xsl:with-param name="here" select="$here"/>
      </xsl:call-template>
      <dl class="cdl">
        <dt>Now</dt>
        <dd><xsl:value-of select="d:value($t)"/><xsl:if test="m:binds/@unit"> (<xsl:value-of select="m:binds/@unit"/>)</xsl:if>
          <br/><span class="small">bound to <code><xsl:value-of select="m:binds/@select"/></code> in <code><xsl:value-of select="replace(m:binds/@document, '^(\.\./)+', '')"/></code><xsl:if test="m:binds/@source">; the value lives in <code><xsl:value-of select="m:binds/@source"/></code></xsl:if></span></dd>
        <dt>Operating it would</dt><dd><xsl:value-of select="m:effect"/></dd>
        <xsl:variable name="dr" select="$dry/m:control[@id = $c/@id]"/>
        <xsl:if test="$dr">
          <dt>Dry run</dt>
          <dd>
            <table class="dry">
              <caption class="small">The check again with the value changed on a copy; nothing adopted</caption>
              <thead><tr><th scope="col">value</th>
                <xsl:for-each select="distinct-values($dr/m:at/@subsystem)"><th scope="col"><xsl:value-of select="."/>: doors ready</th></xsl:for-each></tr></thead>
              <tbody>
                <xsl:for-each select="distinct-values($dr/m:at/@factor)">
                  <xsl:variable name="f" select="."/>
                  <xsl:variable name="row" select="$dr/m:at[@factor = $f]"/>
                  <tr><th scope="row">×<xsl:value-of select="$f"/> (<xsl:value-of select="v:num($row[1]/@value)"/>)</th>
                    <xsl:for-each select="$row">
                      <td><xsl:value-of select="@ready"/> of <xsl:value-of select="@of"/>
                        <xsl:if test="normalize-space(@moved)"><br/><span class="small">readiness moves: <xsl:value-of select="string-join(tokenize(@moved) ! replace(v:short(.), '^[^:]+::', ''), ', ')"/></span></xsl:if>
                        <br/><span class="small"><xsl:value-of select="@within"/> within this limit<xsl:if test="normalize-space(@aspect-moved)">; crosses it: <xsl:value-of select="string-join(tokenize(@aspect-moved) ! replace(v:short(.), '^[^:]+::', ''), ', ')"/></xsl:if></span></td>
                    </xsl:for-each></tr>
                </xsl:for-each>
              </tbody>
            </table>
          </dd>
        </xsl:if>
        <dt>On the ladder</dt>
        <dd><xsl:choose>
            <xsl:when test="m:level/@name = 'reorganisation'">beside it: a reorganisation, which changes which loops exist rather than a level's reference</xsl:when>
            <xsl:otherwise>read at <a href="{if ($here = 'controls' or $here = 'index') then 'planner.html' else ''}#level-{m:level/@name}"><xsl:value-of select="m:level/@name"/></a>, set by <xsl:value-of select="m:level/@set-by"/></xsl:otherwise>
          </xsl:choose></dd>
        <dt>Who may operate it</dt><dd>not yet exposed</dd>
        <dt>Its effect seen in</dt>
        <dd><code><xsl:value-of select="m:observed/@check"/></code>, run by <code><xsl:value-of select="m:observed/@run"/></code>: <xsl:value-of select="m:observed/@reads"/>. <span class="small"><xsl:value-of select="m:observed"/></span></dd>
        <xsl:variable name="tr" select="$trials/m:control[@id = $c/@id]"/>
        <xsl:if test="$here = 'controls' and $tr">
          <dt>Tried by an AI agent</dt>
          <dd id="trial-{$c/@id}">
            <table class="dry">
              <caption class="small"><xsl:value-of select="$tr/m:question"/> Each change made on a copy, compared with the unchanged run; nothing adopted.</caption>
              <thead><tr><th scope="col">changed to</th><th scope="col">rows differ</th><th scope="col">what it showed</th></tr></thead>
              <tbody>
                <xsl:for-each select="$tr/m:trial">
                  <tr><th scope="row"><xsl:value-of select="@change"/></th>
                    <td><xsl:value-of select="@differs"/><br/><span class="small"><xsl:value-of select="@seconds"/> s</span></td>
                    <td><xsl:value-of select="."/></td></tr>
                </xsl:for-each>
              </tbody>
            </table>
            <p><b>Did it help? <xsl:value-of select="$tr/m:helped/@verdict"/>.</b><xsl:text> </xsl:text><xsl:value-of select="$tr/m:helped"/></p>
            <p><b>Before it acts on a running system:</b><xsl:text> </xsl:text><xsl:value-of select="$tr/m:needs"/></p>
          </dd>
        </xsl:if>
        <xsl:if test="$here = 'controls'">
          <dt>Why it ranks here</dt><dd><xsl:value-of select="m:why"/></dd>
          <dt>Shown on</dt><dd><xsl:for-each select="tokenize(@panels)"><a href="{if (. = 'overview') then 'index' else .}.html"><xsl:value-of select="."/></a><xsl:if test="position() ne last()">, </xsl:if></xsl:for-each></dd>
        </xsl:if>
      </dl>
    </article>
  </xsl:template>

  <!-- a control's appearance, drawn read-only (svg-controls): a limit as a track with the doors'
       observed values on it (log scale), a promise as a switch, a declaration as its seeds, a
       value held in code as a closed box -->
  <xsl:template name="appearance">
    <xsl:param name="c" as="element(m:control)"/>
    <xsl:param name="t" as="node()*"/>
    <xsl:param name="here" as="xs:string"/>
    <xsl:choose>
      <xsl:when test="$c/@kind = 'limit'">
        <xsl:variable name="aspect" select="string($t/../@aspect)"/>
        <xsl:variable name="limit" select="xs:double($t)"/>
        <xsl:variable name="subs" select="if ($here = ('controls', 'index')) then $views/m:subsystem else $views/m:subsystem[@key = $here]"/>
        <xsl:variable name="rows" select="$subs ! v:doc(@check)/o:observations/o:frame[@aspect = $aspect][@observed]"/>
        <xsl:variable name="top" select="max((($rows/@observed ! xs:double(.)), $limit * 4, 10))"/>
        <xsl:variable name="span" select="math:log10($top + 1)"/>
        <svg xmlns="http://www.w3.org/2000/svg" class="ctl" viewBox="0 0 320 46" role="img"
             aria-label="{$c/m:name}: limit {$t}; {count($rows[@relation = 'within'])} doors within, {count($rows[@relation = 'above'])} above; read-only">
          <title><xsl:value-of select="$c/m:name"/>, read-only</title>
          <line x1="10" y1="22" x2="310" y2="22" class="rail"/>
          <xsl:for-each select="$rows">
            <circle cx="{10 + 300 * math:log10(xs:double(@observed) + 1) div $span}" cy="{if (@relation = 'above') then 12 else 32}" r="4" class="{@relation}">
              <title><xsl:value-of select="concat(v:short(@door), ': ', @observed)"/></title>
            </circle>
          </xsl:for-each>
          <rect x="{10 + 300 * math:log10($limit + 1) div $span - 4}" y="10" width="8" height="24" rx="2" class="thumb"/>
          <text x="10" y="44" class="tick">0</text>
          <text x="310" y="44" class="tick" text-anchor="end"><xsl:value-of select="v:num(string(xs:integer($top)))"/></text>
        </svg>
        <p class="small">The thumb is the limit; dots below the rail are doors within it, above the rail doors above it (log scale). Unmeasured doors are not drawn.</p>
      </xsl:when>
      <xsl:when test="$c/@kind = 'promise'">
        <xsl:variable name="on" select="normalize-space(string($t)) != '' and not(string($t) = 'candidate')"/>
        <svg xmlns="http://www.w3.org/2000/svg" class="ctl sw" viewBox="0 0 160 34" role="img" aria-label="{$c/m:name}: {if ($on) then concat('on (promised by ', $t, ')') else 'off (candidate, not promised)'}; read-only">
          <title><xsl:value-of select="if ($on) then concat('A switch, on: promised by ', $t, '. Read-only.') else 'A switch, off: candidate, not promised. Read-only.'"/></title>
          <rect x="4" y="5" width="52" height="24" rx="12" class="{if ($on) then 'swtrack on' else 'swtrack'}"/>
          <circle cx="{if ($on) then 43 else 17}" cy="17" r="9" class="swknob"/>
          <text x="64" y="21" class="tick"><xsl:value-of select="if ($on) then 'promised' else 'candidate'"/></text>
        </svg>
      </xsl:when>
      <xsl:when test="$c/@kind = 'declaration'">
        <p class="seeds"><xsl:for-each select="$t/m:seed"><span class="chip gives"><xsl:value-of select="replace(v:short(@name), '^[^:]+::', '')"/></span><xsl:text> </xsl:text></xsl:for-each></p>
      </xsl:when>
      <xsl:otherwise>
        <svg xmlns="http://www.w3.org/2000/svg" class="ctl sw" viewBox="0 0 200 34" role="img" aria-label="{$c/m:name}: held in code; read-only">
          <title>Held in code: no data to bind yet. Read-only.</title>
          <rect x="4" y="5" width="40" height="24" rx="4" class="closed"/>
          <line x1="12" y1="17" x2="36" y2="17" class="closed-l"/>
          <text x="52" y="21" class="tick">held in code</text>
        </svg>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>

  <!-- ============================================================================ the CSS -->

  <xsl:variable name="dcss" as="xs:string">
.lines { display: grid; gap: .6rem; grid-template-columns: repeat(auto-fit, minmax(18rem, 1fr)); }
.line { background: var(--card); border-radius: .5rem; padding: .4rem .7rem; }
.line.unmapped { opacity: .85; }
.line h3 a { color: var(--accent); }
svg.strip { width: 100%; height: auto; display: block; }
svg.strip .sline { stroke: var(--accent); stroke-width: 6; stroke-linecap: round; }
svg.strip .sline.dashed { stroke: var(--muted); stroke-dasharray: 6 5; }
svg.strip .sline.cand { stroke: var(--prop); stroke-dasharray: 14 6; }
svg.strip .stop { fill: var(--bg); stroke: var(--fg); stroke-width: 3; }
svg.strip .stop.none { stroke: var(--muted); stroke-dasharray: 3 2; }
svg.strip .ring { fill: none; stroke: var(--fg); stroke-width: 2; }
svg.strip .sname { font: 13px ui-monospace, Menlo, monospace; fill: var(--fg); }
svg.strip .ssub { font-size: 11px; fill: var(--muted); }
figure.transit { margin: .5rem 0; }
.transit .across { display: none; overflow-x: auto; }
.transit .down { display: block; }
@media (min-width: 60rem) { .transit .across { display: block; } .transit .down { display: none; } main { max-width: 80rem; } }
svg.tmap { width: 100%; height: auto; display: block; background: var(--card); border-radius: .5rem; }
svg.tmap .track { stroke-width: 6; stroke-linecap: round; opacity: .85; }
svg.tmap .track.thin { stroke-width: 4; }
svg.tmap .lname { font-size: 12px; font-weight: 600; }
svg.tmap .small-l { font-size: 10px; }
svg.tmap .tstop { fill: var(--bg); stroke-width: 2.5; color: var(--fg); }
svg.tmap .conn { stroke: var(--fg); stroke-width: 2; }
svg.tmap .conn.big { stroke-width: 4; }
svg.tmap .sta { font-size: 12px; fill: var(--fg); }
svg.tmap .sta.small-s { font-size: 11px; }
svg.tmap .sta.big { font-weight: 700; }
svg.tmap .sta.home { fill: var(--accent); }
.first li { margin: .3rem 0; }
.control { background: var(--card); border-radius: .5rem; padding: .6rem .8rem; margin: .7rem 0; border-left: 4px solid var(--muted); }
.control.limit { border-left-color: var(--accent); } .control.promise { border-left-color: var(--prop); }
.control.declaration { border-left-color: var(--ok); } .control.guard, .control.budget { border-left-color: var(--warn); }
.cdl dt { font-weight: 600; margin-top: .45rem; font-size: .9rem; }
.cdl dd { margin-left: 0; font-size: .92rem; }
svg.ctl { width: 100%; max-width: 22rem; height: auto; display: block; margin: .3rem 0; }
svg.ctl.sw { max-width: 12rem; }
svg.ctl .rail { stroke: var(--line); stroke-width: 4; stroke-linecap: round; }
svg.ctl .within { fill: var(--ok); } svg.ctl .above { fill: none; stroke: var(--warn); stroke-width: 2; }
svg.ctl .thumb { fill: var(--muted); opacity: .8; }
svg.ctl .tick { font-size: 10px; fill: var(--muted); }
svg.ctl .swtrack { fill: var(--line); } svg.ctl .swtrack.on { fill: var(--prop); } svg.ctl .swknob { fill: var(--bg); stroke: var(--muted); stroke-width: 2; }
svg.ctl .closed { fill: none; stroke: var(--muted); stroke-width: 2; } svg.ctl .closed-l { stroke: var(--muted); stroke-width: 2; }
.chip.limit, .chip.declaration { color: var(--accent); } .chip.promise { color: var(--prop); }
.chip.guard, .chip.budget, .chip.window { color: var(--warn); }
table.ctab, table.dry { border-collapse: collapse; width: 100%; font-size: .88rem; margin: .4rem 0; }
table.ctab th, table.ctab td, table.dry th, table.dry td { border-bottom: 1px solid var(--line); padding: .2rem .3rem; text-align: left; vertical-align: top; }
table.ctab caption, table.dry caption { text-align: left; color: var(--muted); }
.cand { margin: .4rem 0; }
.promise, .served { background: var(--card); border-radius: .5rem; padding: .5rem .8rem; margin: .6rem 0; border-left: 4px solid var(--prop); }
.served { border-left-color: var(--warn); }
.lean { font-size: .92rem; }
table.ctab td, table.ctab th { overflow-wrap: normal; }
table.ctab td:nth-child(n+3), table.ctab th:nth-child(n+3) { white-space: nowrap; font-size: .8rem; }
  </xsl:variable>
</xsl:stylesheet>
