<?xml version="1.0" encoding="UTF-8"?>
<!-- check-map.xsl — the compilation report's CHECK, EXTENDED to a subsystem map
     (tools/perception/map.rnc). It imports src/compilation-report/check.xsl UNCHANGED:

     - for a compilation report (the source) and a reference ($reference) it answers exactly as
       check.xsl does (xsl:apply-imports);
     - for an OBSERVATION document (the source) with the MAP it was observed against ($map),
       and optionally a deployment PROFILE ($profile), it reports, per door:
         the comparison   convergence (the map's door was seen as the map says), divergence
                          (seen, and not as the map says), absence (in the map, never seen);
         MIXING of the visibility map's two budgets:
           slack-inside-a-commitment  a door others rely on (a TIGHT budget: alloic and
                                      stable) that draws on the generous pool: it reads a
                                      special code outside the subsystem writes, or a
                                      position's joined type is uninformative;
           committing-too-early       such a door whose evidence is missing: never observed,
                                      or a position with no proposal (seen in fewer than three
                                      workloads, or only ever NIL);
         orientation                  how many doors and specials are autic, and how many are
                                      alloic and give or take (decision of 2026-12-12);
         proposals                    the types the observation proposes (observe, then
                                      propose: never imposed); each WIDE position (item()*,
                                      decision of 2026-12-13) as a LEARNING candidate with what its
                                      types read so far; each PROMISE CANDIDATE (a
                                      stable door relied on from beyond its home: only a
                                      decision makes it final); each promise MADE, kept or at
                                      risk as its evidence reads now (only a decision withdraws
                                      it); and each stable door relied on only inside its home
                                      (RELIANCE: no promise asked);
         references from below        each frame of the map's levels whose reference is set
                                      by its own level or a faster one (decision of 2026-12-12's claim
                                      that references come only from above, checked);
         the frame                    each of the profile's limits (in units of work only:
                                      calls and ledger bytes, decision of 2026-12-13), observed WITHIN or
                                      ABOVE, or UNMEASURED where nothing was observed to compare;
                                      what the profile names as reported (time, host bytes)
                                      beside it; and per door the limits within, above and
                                      unmeasured. A door is ready only when every limit is
                                      within: never observed is not ready.
     Like check.xsl it gives OBSERVATIONS and no verdict: nothing here passes or fails, and a
     build never stops on it. Every list is in document order of the map and the observation,
     so two runs over the same documents give the same output. -->
<xsl:stylesheet version="3.0" xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:m="urn:cl-xml-vocabularies:subsystem-map"
    xmlns="urn:cl-xml-vocabularies:compilation-observations"
    exclude-result-prefixes="#all">
  <xsl:import href="../../src/compilation-report/check.xsl"/>
  <xsl:output method="xml" indent="yes"/>

  <!-- check.xsl's own parameter, no longer required here: a map's check does not read it -->
  <xsl:param name="reference" as="document-node()?" required="no" select="()"/>
  <xsl:param name="map" as="document-node()?" required="no" select="()"/>
  <xsl:param name="profile" as="document-node()?" required="no" select="()"/>

  <xsl:template match="/">
    <xsl:choose>
      <xsl:when test="m:observation">
        <xsl:apply-templates select="m:observation" mode="map"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:apply-imports/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>

  <xsl:template match="m:observation" mode="map">
    <xsl:variable name="obs" select="."/>
    <xsl:variable name="sub" select="$map/m:map/m:subsystem"/>
    <observations engine="{@engine}" map-engine="{$map/m:map/@engine}" subsystem="{$sub/@name}"
                  map-status="{$map/m:map/@status}">
      <!-- the comparison: every door the map makes public or final, then every observed door
           the map does not -->
      <xsl:for-each select="$sub/m:door[@visibility = ('public', 'final')]">
        <xsl:variable name="seen" select="$obs/m:door[@name = current()/@name]"/>
        <door name="{@name}" map="{@visibility}" budget="{@budget}"
              relation="{if (empty($seen) or empty($seen/m:position)) then 'absence' else 'convergence'}"
              observed-calls="{sum($seen/m:work/@calls)}">
          <xsl:copy-of select="$seen/@crossed, @orientation, @direction, @reach, @stable"/>
        </door>
      </xsl:for-each>
      <xsl:for-each select="$obs/m:door[not(@name = $sub/m:door[@visibility = ('public', 'final')]/@name)]">
        <door name="{@name}" map="{($sub/m:door[@name = current()/@name]/@visibility, 'not in the map')[1]}"
              relation="divergence" observed-calls="{sum(m:work/@calls)}"/>
      </xsl:for-each>
      <!-- mixing of the two budgets, at the doors the map commits (final: a tight budget) -->
      <xsl:for-each select="$sub/m:door[@budget = 'tight']">
        <xsl:variable name="seen" select="$obs/m:door[@name = current()/@name]"/>
        <xsl:for-each select="$seen/m:reads">
          <mixing kind="slack-inside-a-commitment" door="{$seen/@name}" draws-on="{@special}"
                  why="a door others rely on reads a special written outside its subsystem"/>
        </xsl:for-each>
        <xsl:for-each select="$seen/m:position[@informative = 'false' and @join != 'null']">
          <mixing kind="slack-inside-a-commitment" door="{$seen/@name}" position="{@index}" join="{@join}"
                  why="a door others rely on has a position that joins to an uninformative type"/>
        </xsl:for-each>
        <xsl:if test="empty($seen) or empty($seen/m:position)">
          <mixing kind="committing-too-early" door="{@name}" why="a door others rely on, never observed"/>
        </xsl:if>
        <!-- a position without a proposal because its join is uninformative is slack (above),
             not thin evidence: reported once (the planner's widening, 2026-12-13, found 13
             such positions reported twice, the second time as "only ever NIL") -->
        <xsl:for-each select="$seen/m:position[empty(@proposal)][xs:integer(@workloads) lt 3 or @join = 'null']">
          <mixing kind="committing-too-early" door="{$seen/@name}" position="{@index}"
                  workloads="{@workloads}" join="{@join}"
                  why="{if (xs:integer(@workloads) lt 3) then 'relied on before three workloads saw this position'
                        else 'relied on while this position has only ever carried NIL'}"/>
        </xsl:for-each>
      </xsl:for-each>
      <!-- observe, then propose: never imposed -->
      <xsl:for-each select="$obs/m:door/m:position[@proposal]">
        <proposal door="{../@name}" position="{@index}" type="{@proposal}" workloads="{@workloads}"/>
      </xsl:for-each>
      <!-- WIDE (decision of 2026-12-13): a position whose type joins to item()*, the widest XPath type. It
           counts as informative (its proposal stands) and is marked wide; its door is a LEARNING
           CANDIDATE: the types that actually reach it are collected across landings, and after the
           window they propose a narrower type, or confirm it wide. A proposal only, never applied.
           READING is what this observation's types say so far: the narrowest family top that holds
           every kind seen (node()*, function(*)*, one atomic type or xs:anyAtomicType*), else
           "wide so far"; LANDINGS counts the landings sampled (an observation is one) against the
           stable rule's window of five. -->
      <xsl:for-each select="$obs/m:door/m:position[@join = 'item()*']">
        <xsl:variable name="kinds" select="distinct-values(m:seen/@xpath ! tokenize(.)[. != ''])"/>
        <xsl:variable name="bare" select="distinct-values($kinds ! replace(., '[?*+]$', '')[. != 'empty-sequence()'])"/>
        <xsl:variable name="families" select="distinct-values($bare ! (
            if (starts-with(., 'xs:')) then 'atomic'
            else if (matches(., '^(node|element|attribute|text|comment|document-node|processing-instruction|namespace-node)\(')) then 'node'
            else if (matches(., '^(map|array|function)\(')) then 'function'
            else 'other'))"/>
        <xsl:variable name="reading" select="
            if (count($families) ne 1) then 'wide so far'
            else if ($families = 'node') then 'node()*'
            else if ($families = 'function') then 'function(*)*'
            else if ($families = 'atomic') then (if (count($bare) eq 1) then concat($bare, '*') else 'xs:anyAtomicType*')
            else 'wide so far'"/>
        <learning door="{../@name}" position="{@index}" join="item()*" mark="wide"
                  landings="1" window="5" families="{sort($families)}" kinds="{sort($kinds)}"
                  reading="{$reading}"
                  why="{if ($reading = 'wide so far') then concat('values of ', string-join(sort($families), ' and '), ' reach it together: after five landings like this it would be confirmed wide')
                        else concat('every value seen is in ', $reading, ': after five landings like this it would propose ', $reading)}"/>
      </xsl:for-each>
      <!-- orientation (decision of 2026-12-12): autic, or alloic giving or taking -->
      <xsl:for-each select="('doors', 'specials')">
        <xsl:variable name="items" select="if (. = 'doors') then $sub/m:door else $sub/m:special"/>
        <orientation part="{.}" autic="{count($items[@orientation = 'autic'])}"
                     gives="{count($items[@orientation = 'alloic'][@direction = 'gives'])}"
                     takes="{count($items[@orientation = 'alloic'][@direction = 'takes'])}"
                     none="{count($items[empty(@orientation)])}"/>
      </xsl:for-each>
      <!-- a promise is made to others, by a decision; the evidence only proposes it -->
      <xsl:for-each select="$sub/m:door[@promise = 'candidate']">
        <promise door="{@name}" status="candidate" reach="{@reach}" stable="{@stable}"
                 why="relied on, unchanged over {@stable} landings, from beyond its home: a promise would be to others who cannot change with it; only a decision makes it final"/>
      </xsl:for-each>
      <!-- a promise MADE (a decision; the door's PROMISED): the evidence it was made on, read again.
           KEPT while the door is stable and still relied on from beyond its home; AT RISK when
           either fails. Either way the promise stands: only a decision withdraws it (decision of 2026-12-13),
           and the check only reports -->
      <xsl:for-each select="$sub/m:door[@promised]">
        <xsl:variable name="held" select="exists(@stable) and @reach = 'home'"/>
        <promise door="{@name}" status="{if ($held) then 'kept' else 'at-risk'}" promised="{@promised}"
                 reach="{@reach}" stable="{(@stable, 0)[1]}"
                 why="{if ($held) then concat('promised by ', @promised, '; still relied on from beyond its home and unchanged over ', @stable, ' landings')
                       else concat('promised by ', @promised, '; the evidence it was made on no longer holds (',
                                   string-join((if (empty(@stable)) then 'its callers changed within the window' else (),
                                                if (@reach != 'home') then 'no caller beyond its home' else ()), '; '),
                                   '): the promise stands until a decision withdraws it')}"/>
      </xsl:for-each>
      <xsl:for-each select="$sub/m:door[@stable][@reach = 'members'][empty(@promise)][empty(@promised)]">
        <reliance door="{@name}" reach="members" stable="{@stable}"
                  why="relied on, unchanged over {@stable} landings, only inside its home: its callers can change with it, so no promise is asked"/>
      </xsl:for-each>
      <!-- references only from above: a frame set by its own level or a faster one -->
      <xsl:variable name="levels" select="$map/m:map/m:levels/m:level"/>
      <xsl:for-each select="$levels[@name != 'design']/m:frame">
        <xsl:variable name="own" select="xs:integer(../@n)"/>
        <xsl:variable name="by" select="xs:integer($levels[@name = current()/@set-by]/@n)"/>
        <xsl:if test="$by le $own">
          <reference-from-below level="{../@name}" frame="{@name}" set-by="{@set-by}"
                                distance="{$by - $own}"/>
        </xsl:if>
      </xsl:for-each>
      <!-- a deployment frame, measured, not adopted -->
      <xsl:if test="exists($profile)">
        <xsl:variable name="p" select="$profile/m:profile"/>
        <xsl:for-each select="$obs/m:door">
          <xsl:variable name="d" select="."/>
          <xsl:variable name="tight" select="$sub/m:door[@name = $d/@name]/@budget = 'tight'"/>
          <xsl:variable name="worked" select="exists($d/m:work)"/>
          <xsl:variable name="ledgered" select="$d/m:work[xs:integer((@ledger-calls, 0)[1]) gt 0]"/>
          <xsl:variable name="rows" as="element()*">
            <xsl:for-each select="$p/m:limit">
              <!-- the observed value, or the empty sequence when nothing was observed to compare -->
              <xsl:variable name="observed" as="xs:double?" select="
                  if (@aspect = 'code-generated-at-run-time') then (if (normalize-space($d/@compile-reach)) then 1 else 0)
                  else if (@aspect = 'calls-per-call') then (if ($worked) then max($d/m:work/@steps-max ! xs:double(.)) else ())
                  else if (@aspect = 'ledger-bytes-per-call') then (if ($ledgered) then max($ledgered/@ledger-bytes-max ! xs:double(.)) else ())
                  else if (@aspect = 'declared-types-at-tight-doors')
                       then (if (not($tight)) then 0 else if (exists($d/m:position)) then count($d/m:position[empty(@proposal)]) else ())
                  else count($d/m:reads)"/>
              <frame profile="{$p/@name}" door="{$d/@name}" aspect="{@aspect}">
                <xsl:if test="exists($observed)">
                  <xsl:attribute name="observed" select="if ($observed = floor($observed)) then xs:integer($observed) else $observed"/>
                </xsl:if>
                <xsl:attribute name="limit" select="@max"/>
                <xsl:attribute name="relation" select="if (empty($observed)) then 'unmeasured'
                                                       else if ($observed gt xs:double(@max)) then 'above' else 'within'"/>
              </frame>
            </xsl:for-each>
          </xsl:variable>
          <xsl:sequence select="$rows"/>
          <xsl:for-each select="$p/m:reported[$worked]">
            <reported profile="{$p/@name}" door="{$d/@name}" aspect="{@aspect}"
                      observed="{if (@aspect = 'ms-per-call') then max($d/m:work/@ms-max ! xs:double(.))
                                 else xs:integer(max($d/m:work/@bytes-max ! xs:double(.)))}"/>
          </xsl:for-each>
          <ready profile="{$p/@name}" door="{$d/@name}"
                 within="{count($rows[@relation = 'within'])}" of="{count($rows)}"
                 above="{string-join($rows[@relation = 'above']/@aspect, ' ')}"
                 unmeasured="{string-join($rows[@relation = 'unmeasured']/@aspect, ' ')}"/>
        </xsl:for-each>
      </xsl:if>
    </observations>
  </xsl:template>
</xsl:stylesheet>
