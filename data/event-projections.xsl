<?xml version="1.0" encoding="UTF-8"?>
<!-- data/event-projections.xsl — the LIFECYCLE projection as a STREAMED fold (internal record of 2026-12-17 S5).

     The same fold as tools/event-store.lisp's LIFECYCLE class, written as one streamable xsl:accumulator over a
     store's view (an events: URI, served by the store's scheme handler as a file the streaming reader reads
     through its bounded window): per stream its state and since when, per state the exits from it, their
     seconds and the longest. Memory is the map: the size of the streams and states, not the log.

     WHY THE RULE MATCHES A TEXT NODE. An event's fields are its <d k="NAME">VALUE</d> children. A streamable
     accumulator rule must be motionless (XSLT 3.0 §18.2.9): a rule on <event> at phase="end" that reads its
     d children is grounded and CONSUMING, and the engine refuses it (XTSE3430). A rule on the `to' field's
     TEXT node is motionless: the text node's own value, and its ancestors' attributes (the event's @stream
     and @at, climbing) are all available when it is met.

     Parameters: href (the view's URI), final (the states nothing waits in). Output: <lifecycle> with
     <where>, <stage> and <waiting> rows in the order tools/event-store.lisp's views give them. -->
<xsl:stylesheet version="3.0" xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
                xmlns:e="urn:cl-xml-vocabularies:events" xmlns:map="http://www.w3.org/2005/xpath-functions/map"
                xmlns:xs="http://www.w3.org/2001/XMLSchema" exclude-result-prefixes="#all">
  <xsl:param name="href" as="xs:string" required="yes"/>
  <xsl:param name="final" as="xs:string*" select="()"/>
  <xsl:output method="xml" indent="no" omit-xml-declaration="yes"/>

  <xsl:accumulator name="lifecycle" as="map(*)" streamable="yes"
                   initial-value="map{'streams': map{}, 'stages': map{}}">
    <!-- the time of the last event folded: what a wait is measured to -->
    <xsl:accumulator-rule match="e:event" phase="start" select="map:put($value, 'last', xs:dateTime(@at))"/>
    <!-- a `to' field moves its event's stream; leaving a state records how long it held the stream -->
    <xsl:accumulator-rule match="e:d[@k = 'to']/text()">
      <xsl:variable name="stream" select="string(../../@stream)"/>
      <xsl:variable name="at" select="xs:dateTime(../../@at)"/>
      <xsl:variable name="to" select="string(.)"/>
      <xsl:variable name="old" select="$value?streams($stream)"/>
      <xsl:variable name="moves" select="exists($old) and $old(1) ne $to"/>
      <xsl:variable name="held" select="if ($moves) then max((0, xs:integer(($at - $old(2)) div xs:dayTimeDuration('PT1S')))) else 0"/>
      <xsl:variable name="stage" select="if ($moves) then ($value?stages($old(1)), [0, 0, 0])[1] else ()"/>
      <xsl:sequence select="map:put(map:put($value, 'stages',
                                    if ($moves) then map:put($value?stages, $old(1),
                                                             [$stage(1) + 1, $stage(2) + $held, max(($stage(3), $held))])
                                    else $value?stages),
                            'streams', map:put($value?streams, $stream, [$to, if ($moves or empty($old)) then $at else $old(2)]))"/>
    </xsl:accumulator-rule>
  </xsl:accumulator>

  <xsl:mode streamable="yes" use-accumulators="lifecycle"/>

  <xsl:template name="xsl:initial-template">
    <xsl:source-document href="{$href}" streamable="yes" use-accumulators="lifecycle">
      <xsl:variable name="m" select="accumulator-after('lifecycle')"/>
      <xsl:variable name="streams" select="sort(map:keys($m?streams))"/>
      <lifecycle>
        <xsl:for-each select="$streams">
          <where stream="{.}" state="{$m?streams(.)(1)}" since="{$m?streams(.)(2)}"/>
        </xsl:for-each>
        <xsl:for-each select="sort(map:keys($m?stages))">
          <xsl:variable name="s" select="$m?stages(.)"/>
          <stage state="{.}" exits="{$s(1)}" seconds="{$s(2)}" max="{$s(3)}"/>
        </xsl:for-each>
        <!-- the constraint: each non-final state holding streams, its oldest wait to the last event; longest first -->
        <xsl:variable name="rows" as="element()*">
          <xsl:for-each-group select="$streams[not($m?streams(.)(1) = $final)]" group-by="$m?streams(.)(1)">
            <xsl:variable name="waits" select="current-group() ! xs:integer(($m?last - $m?streams(.)(2)) div xs:dayTimeDuration('PT1S'))"/>
            <xsl:variable name="oldest" select="max($waits)"/>
            <waiting state="{current-grouping-key()}" streams="{count(current-group())}" oldest-seconds="{$oldest}"
                     oldest="{current-group()[index-of($waits, $oldest)[1]]}"/>
          </xsl:for-each-group>
        </xsl:variable>
        <xsl:for-each select="sort($rows, (), function($r) { -xs:integer($r/@oldest-seconds) })">
          <waiting>
            <xsl:copy-of select="@*"/>
            <xsl:if test="position() = 1"><xsl:attribute name="drum" select="'true'"/></xsl:if>
          </waiting>
        </xsl:for-each>
      </lifecycle>
    </xsl:source-document>
  </xsl:template>
</xsl:stylesheet>
