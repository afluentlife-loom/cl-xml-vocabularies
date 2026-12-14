<?xml version="1.0" encoding="UTF-8"?>
<!-- view.xsl — a HUMAN VIEW of subsystem maps and their checks (decision of 2026-12-12: "I'd need a human
     view for my perception to be useful on that actual map"). Run by the engine; its source is a
     VIEWS manifest (map.rnc, views) naming, per subsystem, its map, its observation and its check
     (check-map.xsl's output), by hrefs resolved against $base (the manifest's own URI).

     TWO AXES (decision of 2026-12-12): CADENCE, the control ladder (how often a thing is set or crossed),
     and ORIENTATION, autic or alloic (whether a thing is the subsystem's own, or gives to others,
     or takes from them). Every page shows both, and a table of the one against the other.

     $page = 'index'  the two subsystems side by side, both axes for each, the words;
     $page = KEY      one subsystem: its doors with their reliance (stable, a promise candidate,
                      final only when a decision promised it), the orientation of every door and
                      special, the mixing findings each linked to its door, readiness per door
                      for each frame (within, above, unmeasured), and the levels ladder with this
                      subsystem's specials (where set) and doors (where crossed) on it.

     Built from the warp catalogue's ideas (decision of 2026-11-25), named where they are used:
       literate-xhtml          every view a stylesheet over one source, run by the engine;
       specification-as-data   views generated, never authored; each comparator names its output;
       dita-map-navigation     the index as a map, each subsystem page a topic, related links;
       xlink-linkbase          a finding links to the door it is about (source to reference);
       svg-controls            the ladder and the readiness marks drawn in SVG from the data;
       accessibility           SVG title and desc, ARIA roles, text beside every colour;
       three-layer-binding     the XML is the truth; emphasis is declared in CSS, which the
                               browser (the render substrate) implements;
       perceptual-control      the ladder shows levels, cycles and who sets whose reference.
     Phone first: one column, no fixed width, long lists folded in details. Nothing is judged
     here: the page shows what the documents say. -->
<xsl:stylesheet version="3.0" xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:m="urn:cl-xml-vocabularies:subsystem-map"
    xmlns:o="urn:cl-xml-vocabularies:compilation-observations"
    xmlns:v="urn:cl-xml-vocabularies:subsystem-map/view"
    xmlns:svg="http://www.w3.org/2000/svg"
    exclude-result-prefixes="#all">
  <xsl:output method="html" html-version="5" indent="no"/>

  <xsl:param name="page" as="xs:string" select="'index'"/>
  <xsl:param name="base" as="xs:string" required="yes"/>

  <xsl:variable name="views" select="/m:views"/>

  <!-- ===================================================================== small functions -->

  <xsl:function name="v:short" as="xs:string">
    <xsl:param name="name" as="xs:string?"/>
    <xsl:sequence select="replace(string($name), '^cl-xml-vocabularies/', '')"/>
  </xsl:function>

  <xsl:function name="v:id" as="xs:string">
    <xsl:param name="prefix" as="xs:string"/>
    <xsl:param name="name" as="xs:string?"/>
    <xsl:sequence select="concat($prefix, '-', replace(lower-case(v:short($name)), '[^a-z0-9]+', '-'))"/>
  </xsl:function>

  <xsl:function name="v:doc" as="document-node()?">
    <xsl:param name="href" as="xs:string?"/>
    <xsl:sequence select="if ($href) then doc(resolve-uri($href, $base)) else ()"/>
  </xsl:function>

  <xsl:function name="v:aspect" as="xs:string">
    <xsl:param name="a" as="xs:string"/>
    <xsl:sequence select="
      if ($a = 'code-generated-at-run-time') then 'generates no code at run time'
      else if ($a = 'calls-per-call') then 'member calls per call'
      else if ($a = 'ledger-bytes-per-call') then 'ledger bytes per call'
      else if ($a = 'declared-types-at-tight-doors') then 'a type at every position (doors others rely on)'
      else if ($a = 'ms-per-call') then 'milliseconds, slowest call'
      else if ($a = 'host-bytes-per-call') then 'host bytes, largest call'
      else if ($a = 'handed-in-specials-read') then 'reads no handed-in special'
      else $a"/>
  </xsl:function>

  <!-- a door's or special's place on the orientation axis, as a key and as words -->
  <xsl:function name="v:orient" as="xs:string">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="if ($e/@orientation = 'autic') then 'autic'
                          else if ($e/@orientation = 'alloic') then string($e/@direction) else 'none'"/>
  </xsl:function>

  <xsl:function name="v:orient-words" as="xs:string">
    <xsl:param name="k" as="xs:string"/>
    <xsl:sequence select="if ($k = 'autic') then 'Autic: its own'
                          else if ($k = 'gives') then 'Alloic: gives to others'
                          else if ($k = 'takes') then 'Alloic: takes from others' else 'No orientation'"/>
  </xsl:function>

  <!-- the level a door is crossed at most often (the observation's first), or () -->
  <xsl:function name="v:crossed" as="xs:string?">
    <xsl:param name="obs" as="element()?"/>
    <xsl:param name="name" as="xs:string?"/>
    <xsl:sequence select="tokenize(string($obs/m:door[@name = $name]/@crossed))[1]"/>
  </xsl:function>

  <xsl:function name="v:num" as="xs:string">
    <xsl:param name="n" as="xs:string?"/>
    <xsl:sequence select="if ($n castable as xs:integer) then format-number(xs:integer($n), '#,##0') else string($n)"/>
  </xsl:function>

  <!-- ============================================================================ the page -->

  <xsl:template match="/">
    <xsl:variable name="s" select="$views/m:subsystem[@key = $page]"/>
    <html lang="en">
      <head>
        <meta name="viewport" content="width=device-width, initial-scale=1"/>
        <title>
          <xsl:value-of select="if ($s) then concat($s/@title, ' — subsystem map') else 'Subsystem maps'"/>
        </title>
        <style><xsl:value-of select="$css"/></style>
      </head>
      <body>
        <nav class="crumbs" aria-label="Pages">
          <a href="index.html">All subsystems</a>
          <xsl:for-each select="$views/m:subsystem">
            <xsl:text> · </xsl:text>
            <a href="{@key}.html">
              <xsl:if test="@key = $page"><xsl:attribute name="aria-current" select="'page'"/></xsl:if>
              <xsl:value-of select="@title"/>
            </a>
          </xsl:for-each>
        </nav>
        <main>
          <xsl:choose>
            <xsl:when test="$s"><xsl:apply-templates select="$s" mode="page"/></xsl:when>
            <xsl:otherwise><xsl:call-template name="index"/></xsl:otherwise>
          </xsl:choose>
        </main>
        <footer>
          <p>Generated by the engine from the map, observation and check XML
          (tools/perception/view.xsl). Nothing on this page is a verdict: it shows what the
          documents say. Map engine <xsl:value-of select="string-join(distinct-values($views/m:subsystem ! v:doc(@map)/m:map/@engine), ', ')"/>.</p>
        </footer>
      </body>
    </html>
  </xsl:template>

  <!-- ========================================================================= the index -->

  <xsl:template name="index">
    <h1>Subsystem maps</h1>
    <p class="lead"><xsl:value-of select="$views/m:lead"/></p>
    <div class="cards">
      <xsl:for-each select="$views/m:subsystem">
        <xsl:variable name="sub" select="v:doc(@map)/m:map/m:subsystem"/>
        <xsl:variable name="chk" select="v:doc(@check)/o:observations"/>
        <section class="card">
          <h2><a href="{@key}.html"><xsl:value-of select="@title"/></a></h2>
          <p><xsl:value-of select="m:gloss"/></p>
          <ul class="facts">
            <li><b><xsl:value-of select="count($sub/m:door[@visibility = ('public', 'final')])"/></b> doors of <xsl:value-of select="v:num($sub/@members)"/> members:
              <xsl:value-of select="$sub/@stable"/> stable, <xsl:value-of select="$sub/@candidates"/> promise candidate<xsl:if test="$sub/@candidates != '1'">s</xsl:if>, <xsl:value-of select="$sub/@final"/> final</li>
            <li><b><xsl:value-of select="$sub/@owned"/></b> specials owned, <b><xsl:value-of select="$sub/@handed-in"/></b> handed in<xsl:if test="$sub/@overrides != '0'"> (<xsl:value-of select="$sub/@overrides"/> of them overridden by it)</xsl:if></li>
            <li><b><xsl:value-of select="count($chk/o:mixing)"/></b> mixing findings
              (<xsl:value-of select="count($chk/o:mixing[@kind = 'slack-inside-a-commitment'])"/> slack,
              <xsl:value-of select="count($chk/o:mixing[@kind = 'committing-too-early'])"/> too early)</li>
            <li><b><xsl:value-of select="count($chk/o:ready[@within = @of])"/></b> of <xsl:value-of select="count($chk/o:ready)"/> doors ready for the phone frame<xsl:if test="$chk/o:ready[normalize-space(@unmeasured)]">; <xsl:value-of select="count($chk/o:ready[normalize-space(@unmeasured)])"/> with a limit unmeasured</xsl:if></li>
          </ul>
        </section>
      </xsl:for-each>
    </div>
    <section>
      <h2 id="axes">Two axes: cadence and orientation</h2>
      <p>Cadence is how often a thing is set or crossed: the control ladder. Orientation is whose
      it is: the subsystem's own (autic), or a relation with others that gives to them or takes
      from them (alloic). Each table counts specials (where their value is set) and doors (where
      they are crossed) by both.</p>
      <xsl:for-each select="$views/m:subsystem">
        <h3><a href="{@key}.html#axes"><xsl:value-of select="@title"/></a></h3>
        <xsl:call-template name="axes">
          <xsl:with-param name="s" select="."/>
        </xsl:call-template>
      </xsl:for-each>
    </section>
    <section>
      <h2 id="ladder">Where each subsystem's specials are set</h2>
      <p>The engine's control levels, fastest at the bottom. A dot is one special whose value is
      set at that level (by its census role); a ring is a door, crossed there most often.</p>
      <xsl:call-template name="ladder">
        <xsl:with-param name="subs" select="$views/m:subsystem"/>
      </xsl:call-template>
      <xsl:call-template name="level-list">
        <xsl:with-param name="levels" select="v:doc($views/m:subsystem[1]/@map)/m:map/m:levels"/>
      </xsl:call-template>
    </section>
    <section>
      <h2 id="words">The words</h2>
      <dl class="words">
        <dt>cadence</dt><dd>How often a thing is set or crossed: its level on the control ladder.</dd>
        <dt>orientation: autic / alloic</dt><dd>Autic: the subsystem's own; both ends of the relation are inside it. Alloic: one end is someone else's. An alloic relation <em>gives</em> (others rely on what the subsystem does) or <em>takes</em> (the subsystem relies on what others do).</dd>
        <dt>door, public</dt><dd>A member that code outside the subsystem calls. Alloic: it gives.</dd>
        <dt>private</dt><dd>A member only the subsystem itself calls. Autic.</dd>
        <dt>stable</dt><dd>A public door whose outside callers have not changed over the last 5 commits. Evidence of reliance, not a promise.</dd>
        <dt>promise candidate</dt><dd>A stable door relied on from beyond its home directory: by others who cannot change with it.</dd>
        <dt>final</dt><dd>A promise to others that the door will not change under them. Only a decision makes one; no evidence does.</dd>
        <dt>abstract</dt><dd>A special the subsystem declares and code outside it supplies. Alloic: it takes.</dd>
        <dt>overrides</dt><dd>A special declared outside the subsystem that it installs or sets: it fills a hook in someone else's code (XSLT's xsl:override). Alloic: it gives.</dd>
        <dt>hidden</dt><dd>In the vocabulary, never found: no evidence can show it.</dd>
        <dt>owned / handed in</dt><dd>Owned: every place that binds, sets or installs the special is inside the subsystem (autic). Handed in: at least one is outside (alloic, takes).</dd>
        <dt>slack inside a commitment</dt><dd>A door others rely on draws on something loose: a special written outside, or a position whose type joins to nothing useful.</dd>
        <dt>committing too early</dt><dd>A door others rely on whose evidence is thin: never observed, or a position that has only ever carried NIL.</dd>
        <dt>within / above / unmeasured</dt><dd>A limit in units of work (member calls, ledger bytes) met, exceeded, or not measured because nothing was observed. Time is shown beside, never as a limit.</dd>
        <dt>read / folded</dt><dd>A level's reference is read at each cycle, or folded into what it governs (changing it rebuilds that level).</dd>
      </dl>
    </section>
  </xsl:template>

  <!-- ================================================================ one subsystem's page -->

  <xsl:template match="m:subsystem" mode="page">
    <xsl:variable name="map" select="v:doc(@map)/m:map"/>
    <xsl:variable name="sub" select="$map/m:subsystem"/>
    <xsl:variable name="obs" select="v:doc(@observation)/m:observation"/>
    <xsl:variable name="chk" select="v:doc(@check)/o:observations"/>
    <xsl:variable name="doors" select="$sub/m:door[@visibility = ('public', 'final')]"/>
    <h1><xsl:value-of select="@title"/></h1>
    <p class="lead"><xsl:value-of select="m:gloss"/></p>
    <ul class="facts">
      <li><b><xsl:value-of select="count($doors)"/></b> doors of <xsl:value-of select="v:num($sub/@members)"/> members, home <code><xsl:value-of select="$sub/@home"/></code></li>
      <li><b><xsl:value-of select="$sub/@stable"/></b> stable, <b><xsl:value-of select="$sub/@candidates"/></b> promise candidate<xsl:if test="$sub/@candidates != '1'">s</xsl:if>, <b><xsl:value-of select="$sub/@final"/></b> final (promised)</li>
      <li><b><xsl:value-of select="$sub/@owned"/></b> of <xsl:value-of select="$sub/@specials"/> specials owned, <b><xsl:value-of select="$sub/@handed-in"/></b> handed in<xsl:if test="xs:integer($sub/@abstract) gt 0">, <xsl:value-of select="$sub/@abstract"/> abstract</xsl:if><xsl:if test="xs:integer($sub/@overrides) gt 0">, <xsl:value-of select="$sub/@overrides"/> overridden by it</xsl:if></li>
      <li><b><xsl:value-of select="count($chk/o:mixing)"/></b> mixing findings</li>
      <li><b><xsl:value-of select="count(distinct-values($chk/o:learning/@door))"/></b> wide door<xsl:if test="count(distinct-values($chk/o:learning/@door)) ne 1">s</xsl:if> (learning candidates)</li>
      <li><b><xsl:value-of select="count($chk/o:ready[@within = @of])"/></b> of <xsl:value-of select="count($chk/o:ready)"/> doors ready for the <xsl:value-of select="($chk/o:ready/@profile)[1]"/> frame</li>
    </ul>
    <nav class="toc" aria-label="On this page">
      <a href="#axes">Two axes</a> · <a href="#doors">Doors</a> · <a href="#orientation">Orientation</a> ·
      <a href="#specials">Specials</a> · <a href="#mixing">Mixing</a> · <a href="#learning">Wide doors</a> ·
      <a href="#readiness">Readiness</a> · <a href="#ladder">Levels</a><xsl:call-template name="toc-extra"/>
    </nav>
    <xsl:call-template name="panel-top">
      <xsl:with-param name="s" select="."/>
    </xsl:call-template>

    <!-- both axes -->
    <section>
      <h2 id="axes">Two axes: cadence and orientation</h2>
      <p>Each thing counted once, by how often it is set or crossed (rows) and by whose it is
      (columns). Specials sit where their value is set; doors where they are crossed most often.</p>
      <xsl:call-template name="axes">
        <xsl:with-param name="s" select="."/>
      </xsl:call-template>
      <xsl:call-template name="axes-extra">
        <xsl:with-param name="s" select="."/>
      </xsl:call-template>
    </section>

    <!-- doors -->
    <section>
      <h2 id="doors">Doors</h2>
      <xsl:for-each select="$doors">
        <xsl:variable name="d" select="."/>
        <xsl:variable name="o" select="$obs/m:door[@name = $d/@name]"/>
        <xsl:variable name="mix" select="$chk/o:mixing[@door = $d/@name]"/>
        <xsl:variable name="ready" select="$chk/o:ready[@door = $d/@name]"/>
        <article class="door {@visibility}" id="{v:id('door', @name)}">
          <h3><code><xsl:value-of select="v:short(@name)"/></code></h3>
          <p class="status">
            <xsl:choose>
              <xsl:when test="@visibility = 'final'">
                <span class="chip final">final</span> promised by <xsl:value-of select="@promised"/>
              </xsl:when>
              <xsl:when test="@promise = 'candidate'">
                <span class="chip proposed">stable · promise candidate</span> relied on from beyond <code><xsl:value-of select="$sub/@home"/></code>
              </xsl:when>
              <xsl:when test="@stable">
                <span class="chip public">stable</span> relied on only inside <code><xsl:value-of select="$sub/@home"/></code>: no promise asked
              </xsl:when>
              <xsl:otherwise><span class="chip public">public</span> not yet stable</xsl:otherwise>
            </xsl:choose>
            <xsl:text> </xsl:text><span class="chip {v:orient(.)}"><xsl:value-of select="v:orient-words(v:orient(.))"/></span>
          </p>
          <p class="where"><xsl:value-of select="@file"/><xsl:if test="@line">:<xsl:value-of select="@line"/></xsl:if>
            <xsl:variable name="cr" select="tokenize(string($o/@crossed))"/>
            · <xsl:choose>
                <xsl:when test="exists($cr)">crossed at <xsl:for-each select="$cr"><a href="#level-{.}"><xsl:value-of select="."/></a><xsl:if test="position() ne last()"> and </xsl:if></xsl:for-each></xsl:when>
                <xsl:otherwise>never crossed by the workloads</xsl:otherwise>
              </xsl:choose>
            · <xsl:value-of select="count(m:caller)"/> outside caller<xsl:if test="count(m:caller) ne 1">s</xsl:if>
            · <xsl:value-of select="v:num(string(sum($o/m:work/@calls)))"/> calls watched</p>
          <p class="links">
            <xsl:choose>
              <xsl:when test="$mix">
                <a href="#{v:id('mix', @name)}"><xsl:value-of select="count($mix)"/> mixing finding<xsl:if test="count($mix) ne 1">s</xsl:if></a>
              </xsl:when>
              <xsl:otherwise>no mixing findings</xsl:otherwise>
            </xsl:choose>
            <xsl:if test="$ready">
              · <a href="#{v:id('ready', @name)}">phone: <xsl:value-of select="$ready/@within"/> of <xsl:value-of select="$ready/@of"/> within</a>
            </xsl:if>
          </p>
          <details>
            <summary>Callers and types</summary>
            <ul class="small">
              <xsl:for-each select="m:caller">
                <li>called by <code><xsl:value-of select="v:short(@name)"/></code> (<xsl:value-of select="@file"/>)</li>
              </xsl:for-each>
              <xsl:for-each select="$o/m:position">
                <li>position <xsl:value-of select="@index"/>:
                  <xsl:choose>
                    <xsl:when test="@join = 'item()*'"><span class="chip wide">wide</span> proposed <code>item()*</code>, the widest type: <a href="#learning">a learning candidate</a></xsl:when>
                    <xsl:when test="@proposal">proposed <code><xsl:value-of select="v:short(@proposal)"/></code></xsl:when>
                    <xsl:otherwise>no proposal (joins to <code><xsl:value-of select="@join"/></code>)</xsl:otherwise>
                  </xsl:choose>
                  <xsl:text> · seen by </xsl:text><xsl:value-of select="@workloads"/> workloads</li>
              </xsl:for-each>
              <xsl:if test="empty($o/m:position)"><li>never observed by the workloads</li></xsl:if>
            </ul>
          </details>
        </article>
      </xsl:for-each>
      <details>
        <summary><xsl:value-of select="count($sub/m:door[@visibility = 'private'])"/> private members</summary>
        <ul class="small cols">
          <xsl:for-each select="$sub/m:door[@visibility = 'private']">
            <li><code><xsl:value-of select="v:short(@name)"/></code></li>
          </xsl:for-each>
        </ul>
      </details>
    </section>

    <!-- orientation -->
    <section>
      <h2 id="orientation">Orientation: its own, giving, taking</h2>
      <p>Every door and special on the autic/alloic axis. Autic: the subsystem's own. Alloic,
      gives: others rely on it. Alloic, takes: it relies on others.</p>
      <div class="orient">
        <xsl:for-each select="('autic', 'gives', 'takes')">
          <xsl:variable name="k" select="."/>
          <xsl:variable name="ds" select="$doors[v:orient(.) = $k]"/>
          <xsl:variable name="ps" select="$sub/m:door[@visibility = 'private'][v:orient(.) = $k]"/>
          <xsl:variable name="ss" select="$sub/m:special[v:orient(.) = $k]"/>
          <div class="col {$k}" id="orient-{$k}">
            <h3><xsl:value-of select="v:orient-words($k)"/></h3>
            <p class="small"><xsl:value-of select="count($ds) + count($ps)"/> doors, <xsl:value-of select="count($ss)"/> specials</p>
            <ul class="small">
              <xsl:for-each select="$ds">
                <li>door <a href="#{v:id('door', @name)}"><code><xsl:value-of select="v:short(@name)"/></code></a><xsl:if test="@promise"> (promise candidate)</xsl:if></li>
              </xsl:for-each>
              <xsl:for-each select="$ss">
                <li>special <a href="#{v:id('special', @name)}"><code><xsl:value-of select="v:short(@name)"/></code></a><xsl:if test="@visibility"> (<xsl:value-of select="@visibility"/>)</xsl:if></li>
              </xsl:for-each>
            </ul>
            <xsl:if test="$ps">
              <details><summary><xsl:value-of select="count($ps)"/> private members</summary>
                <p class="small">Listed under <a href="#doors">Doors</a>.</p></details>
            </xsl:if>
          </div>
        </xsl:for-each>
      </div>
    </section>

    <!-- specials -->
    <section>
      <h2 id="specials">Specials: owned and handed in</h2>
      <xsl:choose>
        <xsl:when test="$sub/m:declared">
          <p>Who writes each global variable the subsystem touches, against the <xsl:value-of select="if ($sub/m:declared/@status = 'candidate') then 'candidate' else 'declared'"/> subsystem
          (its seed doors and every member they dominate). <em>Owned</em>: every writer is a member.
          <em>Handed in</em>: a writer is not, including a definition shared with code outside it.</p>
        </xsl:when>
        <xsl:otherwise>
      <p>Who writes each global variable the subsystem touches. <em>Owned</em>: every writer is
      inside <code><xsl:value-of select="$sub/@home"/></code>. <em>Handed in</em>: a writer is outside.</p>
        </xsl:otherwise>
      </xsl:choose>
      <xsl:for-each select="('handed-in', 'owned', 'unknown')">
        <xsl:variable name="kind" select="."/>
        <xsl:variable name="rows" select="$sub/m:special[@ownership = $kind]"/>
        <xsl:if test="$rows">
          <details id="specials-{$kind}">
          <xsl:if test="$kind = 'handed-in' or count($rows) le 12"><xsl:attribute name="open" select="'open'"/></xsl:if>
          <summary class="h3"><xsl:value-of select="if ($kind = 'handed-in') then 'Handed in' else if ($kind = 'owned') then 'Owned' else 'Unknown'"/> (<xsl:value-of select="count($rows)"/>)</summary>
          <ul class="specials">
            <xsl:for-each select="$rows">
              <li class="{$kind}" id="{v:id('special', @name)}">
                <code><xsl:value-of select="v:short(@name)"/></code>
                <xsl:if test="@visibility"> <span class="chip {@visibility}"><xsl:value-of select="@visibility"/></span></xsl:if>
                <xsl:text> </xsl:text><span class="chip {v:orient(.)}"><xsl:value-of select="v:orient(.)"/></span>
                <br/><span class="small"><xsl:value-of select="@role"/> · set at
                <a href="#level-{@level}"><xsl:value-of select="(@level, 'no level')[1]"/></a><xsl:if test="@also"> (also <xsl:value-of select="@also"/>)</xsl:if>
                · <xsl:value-of select="@access"/> · writers in <xsl:value-of select="@owner"/><xsl:if test="m:writer/@self">
                (<xsl:value-of select="sum(m:writer[@self = 'inside']/@count)"/> inside the subsystem, <xsl:value-of select="sum(m:writer[@self = 'outside']/@count)"/> outside)</xsl:if></span>
              </li>
            </xsl:for-each>
          </ul>
          </details>
        </xsl:if>
      </xsl:for-each>
    </section>

    <!-- wide doors: learning candidates (decision of 2026-12-13) -->
    <section>
      <h2 id="learning">Wide doors: learning candidates</h2>
      <p>A position whose type is <code>item()*</code>, the widest type, is marked <span class="chip wide">wide</span>.
      It still counts as a proposal. Each such door is a learning candidate: the types that really reach
      it are gathered at each landing, and after five landings they propose a narrower type, or confirm
      it wide. A proposal only: nothing is ever applied by itself.</p>
      <xsl:choose>
        <xsl:when test="$chk/o:learning">
          <xsl:for-each select="$chk/o:learning">
            <p class="learning"><a href="#{v:id('door', @door)}"><code><xsl:value-of select="v:short(@door)"/></code></a>,
            position <xsl:value-of select="@position"/>: <b><xsl:value-of select="@reading"/></b>
            (<xsl:value-of select="@landings"/> of <xsl:value-of select="@window"/> landings sampled).
            Seen: <xsl:value-of select="string-join(tokenize(@families), ' and ')"/>
            values together.</p>
            <details>
              <summary>The <xsl:value-of select="count(tokenize(@kinds))"/> types seen</summary>
              <p class="small"><xsl:for-each select="tokenize(@kinds)"><code><xsl:value-of select="."/></code><xsl:if test="position() ne last()">, </xsl:if></xsl:for-each></p>
            </details>
          </xsl:for-each>
        </xsl:when>
        <xsl:otherwise><p>No wide position here.</p></xsl:otherwise>
      </xsl:choose>
    </section>

    <!-- mixing -->
    <section>
      <h2 id="mixing">Mixing findings</h2>
      <p>Where a door others rely on (stable, a tight budget) still draws on something loose.
      Each finding links back to its door.</p>
      <xsl:if test="empty($chk/o:mixing)"><p>None: no door is relied on, or every such door is clean.</p></xsl:if>
      <xsl:for-each-group select="$chk/o:mixing" group-by="@door">
        <div class="mixgroup" id="{v:id('mix', current-grouping-key())}">
          <h3><a href="#{v:id('door', current-grouping-key())}"><code><xsl:value-of select="v:short(current-grouping-key())"/></code></a></h3>
          <xsl:for-each-group select="current-group()" group-by="@kind">
            <p class="kind {current-grouping-key()}">
              <xsl:value-of select="if (current-grouping-key() = 'slack-inside-a-commitment') then 'Slack inside a commitment' else 'Committing too early'"/>
              (<xsl:value-of select="count(current-group())"/>)</p>
            <ul class="small">
              <xsl:for-each select="current-group()">
                <li>
                  <xsl:choose>
                    <xsl:when test="@draws-on">reads <code><xsl:value-of select="v:short(@draws-on)"/></code>, written outside the subsystem</xsl:when>
                    <xsl:when test="@position">position <xsl:value-of select="@position"/>: <xsl:value-of select="@why"/></xsl:when>
                    <xsl:otherwise><xsl:value-of select="@why"/></xsl:otherwise>
                  </xsl:choose>
                </li>
              </xsl:for-each>
            </ul>
          </xsl:for-each-group>
        </div>
      </xsl:for-each-group>
    </section>

    <!-- readiness -->
    <section>
      <h2 id="readiness">Readiness per frame</h2>
      <p>Each door against the <xsl:value-of select="string-join(distinct-values($chk/o:ready/@profile), ', ')"/>
      profile: a frame measured, not adopted, its limits in units of work only (member calls,
      ledger bytes). A filled mark is within the limit, an open one above it, a dashed one
      unmeasured: nothing was observed to compare. Time and the host's bytes are shown beside,
      never as limits.</p>
      <xsl:for-each select="$chk/o:ready">
        <xsl:variable name="r" select="."/>
        <xsl:variable name="rows" select="$chk/o:frame[@door = $r/@door and @profile = $r/@profile]"/>
        <div class="ready" id="{v:id('ready', @door)}">
          <h3><a href="#{v:id('door', @door)}"><code><xsl:value-of select="v:short(@door)"/></code></a>
            <span class="score"><xsl:value-of select="@within"/> of <xsl:value-of select="@of"/></span></h3>
          <svg xmlns="http://www.w3.org/2000/svg" class="marks" viewBox="0 0 {count($rows) * 22} 20" role="img">
            <title><xsl:value-of select="@within"/> of <xsl:value-of select="@of"/> limits within, <xsl:value-of select="@profile"/> frame</title>
            <xsl:for-each select="$rows">
              <circle cx="{position() * 22 - 11}" cy="10" r="8" class="{@relation}"/>
            </xsl:for-each>
          </svg>
          <ul class="small">
            <xsl:for-each select="$rows">
              <li class="{@relation}"><xsl:value-of select="if (@relation = 'within') then '●' else if (@relation = 'above') then '○' else '◌'"/>
                <xsl:text> </xsl:text><xsl:value-of select="v:aspect(@aspect)"/>:
                <xsl:value-of select="if (@observed) then v:num(@observed) else 'not observed'"/> (limit <xsl:value-of select="v:num(@limit)"/>)
                <xsl:value-of select="@relation"/></li>
            </xsl:for-each>
            <xsl:for-each select="$chk/o:reported[@door = $r/@door and @profile = $r/@profile]">
              <li class="reported">· <xsl:value-of select="v:aspect(@aspect)"/>: <xsl:value-of select="if (@observed castable as xs:integer) then v:num(@observed) else format-number(xs:double(@observed), '#,##0.0')"/> (reported, not a limit)</li>
            </xsl:for-each>
          </ul>
        </div>
      </xsl:for-each>
    </section>

    <!-- ladder -->
    <section>
      <h2 id="ladder">The levels ladder</h2>
      <p>The engine's control levels, fastest at the bottom: cadence only. Dots: this subsystem's
      specials, by the level their value is set at. Rings: its doors, by the level they are
      crossed at most often.</p>
      <xsl:call-template name="ladder">
        <xsl:with-param name="subs" select="."/>
      </xsl:call-template>
      <xsl:call-template name="level-list">
        <xsl:with-param name="levels" select="$map/m:levels"/>
        <xsl:with-param name="sub" select="$sub"/>
        <xsl:with-param name="obs" select="$obs"/>
      </xsl:call-template>
      <xsl:if test="$chk/o:reference-from-below">
        <h3 id="from-below">References set from below</h3>
        <p>Frames whose reference is set by their own level or a faster one: the rule is that a
        level may tighten its own reference, and only a level above may loosen one.</p>
        <ul class="small">
          <xsl:for-each select="$chk/o:reference-from-below">
            <li><a href="#level-{@level}"><xsl:value-of select="@level"/></a>: <xsl:value-of select="@frame"/>, set by <xsl:value-of select="@set-by"/></li>
          </xsl:for-each>
        </ul>
      </xsl:if>
    </section>
    <xsl:call-template name="panel-bottom">
      <xsl:with-param name="s" select="."/>
    </xsl:call-template>
  </xsl:template>

  <!-- hooks for a stylesheet that imports this one (the dashboard): empty here -->
  <xsl:template name="toc-extra"/>
  <xsl:template name="axes-extra">
    <xsl:param name="s" as="element(m:subsystem)"/>
  </xsl:template>
  <xsl:template name="panel-top">
    <xsl:param name="s" as="element(m:subsystem)"/>
  </xsl:template>
  <xsl:template name="panel-bottom">
    <xsl:param name="s" as="element(m:subsystem)"/>
  </xsl:template>

  <!-- =========================================================================== the ladder -->

  <xsl:template name="ladder">
    <xsl:param name="subs" as="element(m:subsystem)+"/>
    <xsl:variable name="levels" select="v:doc($subs[1]/@map)/m:map/m:levels/m:level"/>
    <xsl:variable name="n" select="count($levels)"/>
    <xsl:variable name="rung" select="30"/>
    <xsl:variable name="col" select="150"/>
    <xsl:variable name="w" select="120 + count($subs) * $col"/>
    <svg xmlns="http://www.w3.org/2000/svg" class="ladder" viewBox="0 0 {$w} {$n * $rung + 34}" role="img"
         style="max-width: {$w div 16}rem"
         aria-labelledby="ladder-title ladder-desc">
      <title id="ladder-title">Control levels, fastest at the bottom</title>
      <desc id="ladder-desc">
        <xsl:for-each select="$levels">
          <xsl:variable name="l" select="@name"/>
          <xsl:value-of select="@name"/>
          <xsl:for-each select="$subs">
            <xsl:variable name="sub" select="v:doc(@map)/m:map/m:subsystem"/>
            <xsl:variable name="obs" select="v:doc(@observation)/m:observation"/>
            <xsl:value-of select="concat(': ', @title, ' ', count($sub/m:special[@level = $l]), ' specials, ',
                                  count($sub/m:door[@visibility = ('public','final')][v:crossed($obs, @name) = $l]), ' doors')"/>
          </xsl:for-each>
          <xsl:text>. </xsl:text>
        </xsl:for-each>
      </desc>
      <line x1="112" y1="24" x2="112" y2="{$n * $rung + 30}" class="rail"/>
      <xsl:for-each select="$subs">
        <xsl:variable name="i" select="position()"/>
        <text x="{120 + ($i - 1) * $col + 4}" y="16" class="head"><xsl:value-of select="(@short, @title)[1]"/></text>
      </xsl:for-each>
      <xsl:for-each select="$levels">
        <xsl:variable name="l" select="@name"/>
        <xsl:variable name="y" select="($n - position()) * $rung + 30"/>
        <a href="#level-{@name}">
          <line x1="8" y1="{$y + 22}" x2="{$w - 4}" y2="{$y + 22}" class="rung"/>
          <text x="104" y="{$y + 17}" class="lvl" text-anchor="end"><xsl:value-of select="@name"/></text>
        </a>
        <xsl:for-each select="$subs">
          <xsl:variable name="i" select="position()"/>
          <xsl:variable name="sub" select="v:doc(@map)/m:map/m:subsystem"/>
          <xsl:variable name="k" select="count($sub/m:special[@level = $l])"/>
          <xsl:variable name="obs" select="v:doc(@observation)/m:observation"/>
          <xsl:variable name="dk" select="count($sub/m:door[@visibility = ('public','final')][v:crossed($obs, @name) = $l])"/>
          <xsl:variable name="x0" select="120 + ($i - 1) * $col"/>
          <xsl:for-each select="1 to min(($dk, 4))">
            <circle cx="{$x0 + 8 + (. - 1) * 12}" cy="{$y + 12}" r="4.5" class="door-mark"/>
          </xsl:for-each>
          <xsl:if test="$dk gt 4">
            <text x="{$x0 + 4 + 4 * 12 + 2}" y="{$y + 16}" class="count"><xsl:value-of select="$dk"/></text>
          </xsl:if>
          <xsl:variable name="dx" select="if ($dk gt 4) then 4 * 12 + 24 else if ($dk gt 0) then $dk * 12 + 6 else 0"/>
          <xsl:for-each select="1 to min(($k, 8))">
            <circle cx="{$x0 + $dx + 8 + (. - 1) * 10}" cy="{$y + 12}" r="4" class="dot"/>
          </xsl:for-each>
          <xsl:if test="$k gt 0">
            <text x="{$x0 + $dx + 4 + min(($k, 8)) * 10 + 6}" y="{$y + 16}" class="count"><xsl:value-of select="$k"/></text>
          </xsl:if>
        </xsl:for-each>
      </xsl:for-each>
    </svg>
  </xsl:template>

  <!-- ================================================ cadence x orientation, one table -->

  <xsl:template name="axes">
    <xsl:param name="s" as="element(m:subsystem)"/>
    <xsl:variable name="map" select="v:doc($s/@map)/m:map"/>
    <xsl:variable name="sub" select="$map/m:subsystem"/>
    <xsl:variable name="obs" select="v:doc($s/@observation)/m:observation"/>
    <xsl:variable name="doors" select="$sub/m:door[@visibility = ('public', 'final')]"/>
    <xsl:variable name="cols" select="('autic', 'gives', 'takes')"/>
    <table class="axes">
      <caption><xsl:value-of select="$s/@title"/>: specials · doors, by level (rows) and orientation (columns)</caption>
      <thead><tr><th scope="col">level</th>
        <xsl:for-each select="$cols"><th scope="col"><xsl:value-of select="if (. = 'autic') then 'autic' else concat('alloic, ', .)"/></th></xsl:for-each>
      </tr></thead>
      <tbody>
        <xsl:for-each select="reverse($map/m:levels/m:level)">
          <xsl:variable name="l" select="string(@name)"/>
          <xsl:variable name="sp" select="$sub/m:special[@level = $l]"/>
          <xsl:variable name="dr" select="$doors[v:crossed($obs, @name) = $l]"/>
          <xsl:if test="$sp or $dr">
            <tr><th scope="row"><a href="#level-{$l}"><xsl:value-of select="$l"/></a></th>
              <xsl:for-each select="$cols">
                <xsl:variable name="k" select="."/>
                <xsl:variable name="a" select="count($sp[v:orient(.) = $k])"/>
                <xsl:variable name="b" select="count($dr[v:orient(.) = $k])"/>
                <td class="{if ($a + $b gt 0) then $k else 'empty'}"><xsl:value-of select="$a"/> · <xsl:value-of select="$b"/></td>
              </xsl:for-each>
            </tr>
          </xsl:if>
        </xsl:for-each>
        <xsl:variable name="unplaced" select="$doors[empty(v:crossed($obs, @name))]"/>
        <xsl:if test="$unplaced">
          <tr><th scope="row">never crossed</th>
            <xsl:for-each select="$cols">
              <xsl:variable name="k" select="."/>
              <td>0 · <xsl:value-of select="count($unplaced[v:orient(.) = $k])"/></td>
            </xsl:for-each>
          </tr>
        </xsl:if>
      </tbody>
    </table>
  </xsl:template>

  <xsl:template name="level-list">
    <xsl:param name="levels" as="element(m:levels)?"/>
    <xsl:param name="sub" as="element(m:subsystem)?" select="()"/>
    <xsl:param name="obs" as="element(m:observation)?" select="()"/>
    <details>
      <summary>Each level: its cycle, who sets it, its frames (read or folded)</summary>
      <ol class="levels" reversed="reversed" start="{count($levels/m:level) - 1}">
        <xsl:for-each select="reverse($levels/m:level)">
          <xsl:variable name="l" select="@name"/>
          <li id="level-{@name}">
            <b><xsl:value-of select="@name"/></b> — <xsl:value-of select="@cycle"/>
            <xsl:if test="@window">; window <xsl:value-of select="@window"/></xsl:if>.
            Set by <xsl:value-of select="@set-by"/> (<xsl:value-of select="@evidence"/>).
            <xsl:if test="$sub">
              <br/><span class="small">Here: <xsl:value-of select="count($sub/m:special[@level = $l])"/> specials,
              <xsl:value-of select="count($sub/m:door[@visibility = ('public','final')][v:crossed($obs, @name) = $l])"/> doors crossed here.</span>
            </xsl:if>
            <xsl:if test="m:frame">
              <ul class="small">
                <xsl:for-each select="m:frame">
                  <li><span class="chip {@reference}"><xsl:value-of select="@reference"/></span>
                    <xsl:text> </xsl:text><xsl:value-of select="@name"/> (set by <xsl:value-of select="@set-by"/>): <xsl:value-of select="."/></li>
                </xsl:for-each>
              </ul>
            </xsl:if>
          </li>
        </xsl:for-each>
      </ol>
      <p class="small"><xsl:value-of select="$levels/m:reorganisation"/></p>
    </details>
  </xsl:template>

  <!-- ============================================================================== the CSS -->

  <xsl:variable name="css" as="xs:string">
:root { --fg:#1b1b1b; --muted:#5b5b5b; --bg:#fff; --card:#f5f5f3; --line:#d4d4d0;
        --accent:#1f5fa8; --warn:#9a4d00; --ok:#2f6b2f; --prop:#6a3fa0; }
@media (prefers-color-scheme: dark) {
  :root { --fg:#e8e8e6; --muted:#a8a8a4; --bg:#151515; --card:#212120; --line:#3a3a38;
          --accent:#7fb0ec; --warn:#e5a256; --ok:#8fcf8f; --prop:#c3a2ef; } }
* { box-sizing: border-box; }
body { margin:0; overflow-wrap: anywhere; font:16px/1.5 -apple-system, system-ui, "Segoe UI", sans-serif; color:var(--fg); background:var(--bg); }
main, .crumbs, footer { max-width: 46rem; margin: 0 auto; padding: 0 1rem; }
.crumbs { padding-top: .75rem; font-size: .9rem; }
h1 { font-size: 1.6rem; margin: .8rem 0 .3rem; }
h2 { font-size: 1.25rem; margin-top: 2rem; border-bottom: 1px solid var(--line); }
h3 { font-size: 1rem; margin: .4rem 0; overflow-wrap: anywhere; }
code { font: .88em ui-monospace, Menlo, monospace; overflow-wrap: anywhere; }
a { color: var(--accent); }
.lead { color: var(--muted); }
.facts { padding-left: 1.1rem; }
.toc { position: sticky; top: 0; background: var(--bg); padding: .4rem 0; border-bottom: 1px solid var(--line); font-size: .95rem; }
.cards { display: grid; gap: .8rem; grid-template-columns: repeat(auto-fit, minmax(16rem, 1fr)); }
.card, .door, .mixgroup, .ready { background: var(--card); border-radius: .5rem; padding: .6rem .8rem; margin: .6rem 0; }
.door.final { border-left: 4px solid var(--prop); }
.door.public { border-left: 4px solid var(--accent); }
.where, .links, .small { font-size: .88rem; color: var(--muted); }
.links a, .small a { color: var(--accent); }
.chip { display: inline-block; font-size: .78rem; padding: 0 .45rem; border-radius: 1rem; border: 1px solid currentColor; }
.chip.proposed { color: var(--prop); } .chip.final { color: var(--ok); } .chip.public { color: var(--accent); }
.chip.abstract { color: var(--warn); } .chip.folded { color: var(--warn); } .chip.read { color: var(--muted); }
.specials { list-style: none; padding: 0; }
.specials li { padding: .35rem 0; border-bottom: 1px solid var(--line); }
.specials li.handed-in { border-left: 3px solid var(--warn); padding-left: .5rem; }
.specials li.owned { border-left: 3px solid var(--ok); padding-left: .5rem; }
.kind { font-weight: 600; margin: .4rem 0 0; }
.kind.slack-inside-a-commitment { color: var(--warn); } .kind.committing-too-early { color: var(--prop); }
.score { float: right; font-weight: normal; color: var(--muted); }
svg.marks { height: 1.2rem; width: auto; display: block; margin: .2rem 0; }
svg.marks .within { fill: var(--ok); } svg.marks .above { fill: none; stroke: var(--warn); stroke-width: 2; }
li.above { color: var(--warn); }
svg.ladder { width: 100%; height: auto; display: block; margin: .6rem 0; }
svg.ladder .rail, svg.ladder .rung { stroke: var(--line); stroke-width: 1.5; }
svg.ladder .lvl { font-size: 12px; fill: var(--fg); }
svg.ladder .head { font-size: 11px; fill: var(--muted); }
svg.ladder .count { font-size: 11px; fill: var(--muted); }
svg.ladder .dot { fill: var(--warn); }
svg.ladder .door-mark { fill: none; stroke: var(--prop); stroke-width: 2; }
.levels li { margin: .4rem 0; }
.words dt { font-weight: 600; margin-top: .5rem; }
.words dd { margin-left: 1rem; }
.cols { columns: 14rem; }
.orient { display: grid; gap: .6rem; grid-template-columns: repeat(auto-fit, minmax(13rem, 1fr)); }
.orient .col { background: var(--card); border-radius: .5rem; padding: .5rem .7rem; }
.orient .col.autic { border-top: 4px solid var(--ok); } .orient .col.gives { border-top: 4px solid var(--accent); }
.orient .col.takes { border-top: 4px solid var(--warn); }
.chip.autic { color: var(--ok); } .chip.gives { color: var(--accent); } .chip.takes { color: var(--warn); }
.chip.overrides { color: var(--accent); }
.chip.wide { color: var(--warn); }
table.axes { border-collapse: collapse; width: 100%; font-size: .9rem; margin: .4rem 0 1rem; }
table.axes caption { text-align: left; color: var(--muted); font-size: .85rem; }
table.axes th, table.axes td { border-bottom: 1px solid var(--line); padding: .2rem .3rem; text-align: left; }
table.axes td.empty { color: var(--muted); }
table.axes th { overflow-wrap: normal; word-break: keep-all; }
table.axes td.autic { border-left: 3px solid var(--ok); } table.axes td.gives { border-left: 3px solid var(--accent); }
table.axes td.takes { border-left: 3px solid var(--warn); }
svg.marks .unmeasured { fill: none; stroke: var(--muted); stroke-width: 2; stroke-dasharray: 3 2; }
li.unmeasured, li.reported { color: var(--muted); }
details { margin: .5rem 0; }
summary { cursor: pointer; color: var(--accent); }
summary.h3 { font-weight: 600; color: var(--fg); margin: .6rem 0 .2rem; }
footer { color: var(--muted); font-size: .8rem; margin-top: 2rem; padding-bottom: 2rem; }
  </xsl:variable>
</xsl:stylesheet>
