<?xml version="1.0" encoding="UTF-8"?>
<!-- place-levels.xsl — stamps BOTH AXES onto a subsystem map the finder wrote (map.rnc 0.1),
     giving map.rnc 0.3:

     CADENCE (decision of 2026-12-12), the control ladder:
     - the levels table ($levels, tools/perception/levels.xml) copied into the map;
     - on each special, LEVEL: the level its census role is set at (a lookup in the table), and
       ALSO where the census says the same variable moves with the circumstance.
     A door carries no level here: where a door sits on the ladder is where it is CROSSED, which
     is observed (the observation's door/@crossed), not found.

     ORIENTATION (decision of 2026-12-12), autic or alloic, and for alloic whether it GIVES or TAKES:
     - a private door is autic; a public door is alloic and gives, with its REACH: "home" when a
       caller sits outside the subsystem's home directory, "members" otherwise;
     - the finder's earned "final" is evidence, not a promise: the door is written PUBLIC with
       STABLE = $stable (the landings its callers held), a TIGHT budget (a mistake there falls
       on others who rely on it), and PROMISE "candidate" when its reach is the home. FINAL is
       left for a promise someone makes (PROMISED, a decision), which no finder can write;
     - a special: owned is autic; handed in or abstract takes; OVERRIDES (a special declared
       outside the home that the subsystem installs or sets: the mirror of abstract, XSLT's
       xsl:override) gives; for a DECLARED subsystem, outside and inside are its writers' SELF,
       not the home directory;
     - the subsystem's counts follow.

     A lookup, nothing judged: run it again on the same documents and the output is the same. -->
<xsl:stylesheet version="3.0" xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:m="urn:cl-xml-vocabularies:subsystem-map"
    xmlns="urn:cl-xml-vocabularies:subsystem-map"
    exclude-result-prefixes="#all">
  <xsl:output method="xml" indent="no" encoding="UTF-8"/>

  <xsl:param name="levels" as="document-node()" required="yes"/>
  <!-- the finder's window: a final door's callers held over this many commits -->
  <xsl:param name="stable" as="xs:integer" select="5"/>

  <xsl:key name="role" match="m:role" use="@name"/>

  <xsl:variable name="home" select="string(/m:map/m:subsystem/@home)"/>

  <xsl:template match="/">
    <xsl:text>&#10;</xsl:text>
    <xsl:comment> The map of one subsystem, FOUND from evidence. Written by internal record of 2026-12-12, then tools/perception/place-levels.xsl with tools/perception/levels.xml: the run's evidence as the instruments wrote it; to change it, run them again. </xsl:comment>
    <xsl:text>&#10;</xsl:text>
    <xsl:apply-templates select="m:map"/>
  </xsl:template>

  <xsl:template match="m:map">
    <map version="0.3" status="found" engine="{@engine}" src-tree="{@src-tree}">
      <xsl:text>&#10;  </xsl:text>
      <xsl:copy-of select="$levels/m:levels"/>
      <xsl:apply-templates select="node() except (m:provisional, m:provisional/preceding-sibling::node()[1][self::text()])"/>
    </map>
  </xsl:template>

  <!-- is this file inside the subsystem's home directory? -->
  <xsl:function name="m:at-home" as="xs:boolean">
    <xsl:param name="file" as="xs:string?"/>
    <xsl:param name="home" as="xs:string"/>
    <xsl:sequence select="starts-with(string($file), concat($home, '/'))"/>
  </xsl:function>

  <xsl:template match="m:subsystem">
    <xsl:variable name="doors" as="element()*">
      <xsl:apply-templates select="m:door"/>
    </xsl:variable>
    <xsl:variable name="specials" as="element()*">
      <xsl:apply-templates select="m:special"/>
    </xsl:variable>
    <subsystem name="{@name}" home="{@home}" members="{@members}"
               public="{count($doors[@visibility = ('public', 'final')])}"
               final="{count($doors[@visibility = 'final'])}"
               stable="{count($doors[@stable])}"
               candidates="{count($doors[@promise = 'candidate'])}"
               specials="{@specials}" owned="{@owned}" handed-in="{@handed-in}" unknown="{@unknown}"
               abstract="{@abstract}" overrides="{count($specials[@visibility = 'overrides'])}"
               stable-rule="{(@final-rule, @stable-rule)[1]}"
               promise-rule="proposed, not adopted: a door stable over {$stable} landings and relied on from beyond its home is a candidate; only a decision makes it final, and only a decision withdraws it">
      <xsl:for-each select="node()">
        <xsl:choose>
          <xsl:when test="self::m:door"><xsl:sequence select="$doors[@name = current()/@name][1]"/></xsl:when>
          <xsl:when test="self::m:special"><xsl:sequence select="$specials[@name = current()/@name][1]"/></xsl:when>
          <xsl:otherwise><xsl:copy-of select="."/></xsl:otherwise>
        </xsl:choose>
      </xsl:for-each>
    </subsystem>
  </xsl:template>

  <xsl:template match="m:door">
    <xsl:variable name="alloic" select="@visibility = ('public', 'final')"/>
    <xsl:variable name="held" select="@visibility = 'final' or exists(@stable)"/>
    <xsl:variable name="reach" select="if (some $c in m:caller satisfies not(m:at-home($c/@file, $home))) then 'home' else 'members'"/>
    <door name="{@name}" visibility="{if (@promised) then 'final' else if ($alloic) then 'public' else @visibility}">
      <xsl:choose>
        <xsl:when test="$alloic">
          <xsl:attribute name="orientation" select="'alloic'"/>
          <xsl:attribute name="direction" select="'gives'"/>
          <xsl:attribute name="reach" select="$reach"/>
          <xsl:if test="$held"><xsl:attribute name="stable" select="(@stable, $stable)[1]"/></xsl:if>
          <xsl:if test="$held and $reach = 'home' and empty(@promised)">
            <xsl:attribute name="promise" select="'candidate'"/>
          </xsl:if>
          <xsl:copy-of select="@promised"/>
        </xsl:when>
        <xsl:otherwise><xsl:attribute name="orientation" select="'autic'"/></xsl:otherwise>
      </xsl:choose>
      <xsl:attribute name="budget" select="if ($alloic and $held) then 'tight' else 'generous'"/>
      <xsl:copy-of select="@file, @line, @original"/>
      <xsl:apply-templates/>
    </door>
  </xsl:template>

  <xsl:template match="m:special">
    <xsl:variable name="role" select="key('role', @role, $levels)[1]"/>
    <!-- a declared subsystem (map.rnc's DECLARED) reads it against its one self: the definition
         outside it and an installer or setter inside; otherwise against the home directory -->
    <xsl:variable name="overrides" select="
        if (exists(ancestor::m:subsystem/m:declared))
        then exists(m:writer[@kind = 'definition'][@self = 'outside'])
             and exists(m:writer[@kind = ('installer', 'setter')][@self = 'inside'])
        else @defined-in != $home
             and exists(m:writer[@kind = ('installer', 'setter')][@directory = $home])"/>
    <xsl:copy>
      <xsl:copy-of select="@* except @visibility"/>
      <xsl:choose>
        <xsl:when test="$overrides"><xsl:attribute name="visibility" select="'overrides'"/></xsl:when>
        <xsl:otherwise><xsl:copy-of select="@visibility"/></xsl:otherwise>
      </xsl:choose>
      <xsl:choose>
        <xsl:when test="@ownership = 'unknown'"/>
        <xsl:when test="@ownership = 'owned'"><xsl:attribute name="orientation" select="'autic'"/></xsl:when>
        <xsl:when test="$overrides">
          <xsl:attribute name="orientation" select="'alloic'"/>
          <xsl:attribute name="direction" select="'gives'"/>
        </xsl:when>
        <xsl:otherwise>
          <xsl:attribute name="orientation" select="'alloic'"/>
          <xsl:attribute name="direction" select="'takes'"/>
        </xsl:otherwise>
      </xsl:choose>
      <xsl:if test="$role">
        <xsl:attribute name="level" select="$role/../@name"/>
        <xsl:if test="$role/@also">
          <xsl:attribute name="also" select="$role/@also"/>
        </xsl:if>
      </xsl:if>
      <xsl:apply-templates/>
    </xsl:copy>
  </xsl:template>

  <xsl:template match="@* | node()">
    <xsl:copy>
      <xsl:apply-templates select="@* | node()"/>
    </xsl:copy>
  </xsl:template>
</xsl:stylesheet>
