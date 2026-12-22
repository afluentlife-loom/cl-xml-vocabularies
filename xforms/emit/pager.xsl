<?xml version="1.0" encoding="UTF-8"?>
<!-- xforms/emit/pager.xsl — THE PAGER: a form that will not fit its device,
     cut into steps (the remedy preflight.xsl's plan declares).

     INPUT: an XForms document (the source form, not the IR: the steps must
     be the served form's own, so that the server's FormModel and every
     emitter see the same switch). OUTPUT: the same document with its UI
     cut into one switch of cases, a case per step; EVERYTHING ELSE COPIED
     UNCHANGED, the model above all (truth never moves for a presentation
     choice: the catalogue's "Truth, declared effects, render substrate").

     XForms already has the construct (XForms 1.1 §9.2: switch and case,
     §10.6 toggle), and uikit.xsl already draws a top-level switch as
     navigation, a scene per case with a back button (its A SWITCH: a
     trigger with appearance sr:back, urn:selvedge:rendering, is the
     navigation bar's back button): so a step is a case; its Next is a
     trigger that toggles to the next case; its Back, from the second step
     on, a trigger that toggles to the one before, with appearance sr:back.
     The triggers write nothing: no action of a step reaches the model.

     PARAMETERS (from preflight.xsl's plan):
       $breaks   the positions, among the pageable container's UI children,
                 at which each step starts ("1 4 7")
       $depth    how many single, unbound groups the container is beneath
                 the body (the plan's chain: an OpenUI Card is one): each
                 step repeats them around its units, so a step keeps the
                 group's heading; a copy after the first takes the step's
                 number as a suffix to its id, and only the first keeps the
                 group's own actions (no handler runs twice)

     The switch stands at the top of the body, where uikit.xsl takes it for
     navigation. Each case's label is the outermost group's label (or the
     document's title) and its place, "Order (1 of 2)": the navigation
     bar's title. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:xf="http://www.w3.org/2002/xforms"
    xmlns:ev="http://www.w3.org/2001/xml-events"
    xmlns:sr="urn:selvedge:rendering"
    xmlns:xfc="urn:cl-xml-vocabularies:xforms-compiler"
    exclude-result-prefixes="xs xfc">

  <xsl:output method="xml" encoding="UTF-8" indent="no"/>

  <xsl:param name="breaks" as="xs:string" select="'1'"/>
  <xsl:param name="depth" as="xs:string" select="'0'"/>

  <xsl:variable name="starts" as="xs:integer*" select="tokenize(normalize-space($breaks), ' ') ! xs:integer(.)"/>
  <xsl:variable name="n" as="xs:integer" select="count($starts)"/>

  <xsl:variable name="ui-names" as="xs:string+"
      select="('input', 'secret', 'textarea', 'output', 'upload', 'range', 'trigger', 'submit',
               'select', 'select1', 'group', 'switch', 'repeat')"/>

  <!-- Is E an XForms UI element (a control or a container)? -->
  <xsl:function name="xfc:pg-ui-p" as="xs:boolean">
    <xsl:param name="e" as="node()"/>
    <xsl:sequence select="$e instance of element() and namespace-uri($e) eq 'http://www.w3.org/2002/xforms'
                          and local-name($e) = $ui-names"/>
  </xsl:function>

  <!-- The body: the host's body element, else the document element. -->
  <xsl:variable name="body" select="(//*[local-name() eq 'body'], /*)[1]"/>

  <!-- The chain of single groups descended (the plan's depth). -->
  <xsl:function name="xfc:pg-chain" as="element()*">
    <xsl:param name="parent" as="element()"/>
    <xsl:param name="left" as="xs:integer"/>
    <xsl:variable name="ui" select="$parent/*[xfc:pg-ui-p(.)]"/>
    <xsl:sequence select="if ($left gt 0 and count($ui) eq 1 and $ui/self::xf:group)
                          then ($ui, xfc:pg-chain($ui, $left - 1)) else ()"/>
  </xsl:function>

  <xsl:variable name="chain" select="xfc:pg-chain($body, xs:integer($depth))"/>
  <xsl:variable name="container" select="($chain[last()], $body)[1]"/>
  <xsl:variable name="units" select="$container/*[xfc:pg-ui-p(.)]"/>

  <xsl:variable name="heading" as="xs:string"
      select="normalize-space(string(($chain[1]/xf:label, //*[local-name() eq 'title'])[1]))"/>

  <!-- ===================================================== COPY -->

  <xsl:template match="node() | @*">
    <xsl:copy><xsl:apply-templates select="@* | node()"/></xsl:copy>
  </xsl:template>

  <!-- The body (or the outermost group's place in it): the switch of steps
       where the chain, or the units, stood. -->
  <xsl:template match="*[. is $body]">
    <xsl:copy>
      <xsl:apply-templates select="@*"/>
      <xsl:variable name="first" select="($chain[1], $units[1])[1]"/>
      <xsl:apply-templates select="node()[. &lt;&lt; $first]"/>
      <xsl:call-template name="steps"/>
      <xsl:apply-templates select="if (exists($chain)) then node()[. &gt;&gt; $chain[1]]
                                   else node()[not(xfc:pg-ui-p(.))][. &gt;&gt; $first]"/>
    </xsl:copy>
  </xsl:template>

  <xsl:template name="steps">
    <xf:switch id="xfl-steps">
      <xsl:for-each select="1 to $n">
        <xsl:variable name="i" select="."/>
        <xsl:variable name="from" select="$starts[$i]"/>
        <xsl:variable name="to" select="($starts[$i + 1] - 1, count($units))[1]"/>
        <xf:case id="xfl-step-{$i}" selected="{$i eq 1}">
          <xf:label><xsl:value-of select="concat(if ($heading ne '') then concat($heading, ' ') else 'Step ', '(', $i, ' of ', $n, ')')"/></xf:label>
          <xsl:if test="$i gt 1">
            <xf:trigger id="xfl-back-{$i}" appearance="sr:back">
              <xf:label>Back</xf:label>
              <xf:toggle ev:event="DOMActivate" case="xfl-step-{$i - 1}"/>
            </xf:trigger>
          </xsl:if>
          <xsl:call-template name="wrap">
            <xsl:with-param name="chain" select="$chain"/>
            <xsl:with-param name="step" select="$i"/>
            <xsl:with-param name="units" select="$units[position() ge $from and position() le $to]"/>
          </xsl:call-template>
          <xsl:if test="$i lt $n">
            <xf:trigger id="xfl-next-{$i}">
              <xf:label>Next</xf:label>
              <xf:toggle ev:event="DOMActivate" case="xfl-step-{$i + 1}"/>
            </xf:trigger>
          </xsl:if>
        </xf:case>
      </xsl:for-each>
    </xf:switch>
  </xsl:template>

  <!-- UNITS inside a copy of each group of CHAIN, outermost first: the
       group's attributes (its id suffixed after the first step), its
       label, help, hint and alert, and — in the first step only — its
       other non-UI children (its actions). -->
  <xsl:template name="wrap">
    <xsl:param name="chain" as="element()*"/>
    <xsl:param name="step" as="xs:integer"/>
    <xsl:param name="units" as="element()*"/>
    <xsl:choose>
      <xsl:when test="empty($chain)">
        <xsl:apply-templates select="$units"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:variable name="g" select="$chain[1]"/>
        <xsl:element name="{name($g)}" namespace="{namespace-uri($g)}">
          <xsl:for-each select="$g/@*">
            <xsl:choose>
              <xsl:when test="local-name() eq 'id' and namespace-uri() eq '' and $step gt 1">
                <xsl:attribute name="id" select="concat(., '-', $step)"/>
              </xsl:when>
              <xsl:otherwise><xsl:copy-of select="."/></xsl:otherwise>
            </xsl:choose>
          </xsl:for-each>
          <xsl:apply-templates select="$g/(xf:label | xf:help | xf:hint | xf:alert)"/>
          <xsl:if test="$step eq 1">
            <xsl:apply-templates select="$g/*[not(xfc:pg-ui-p(.))][not(self::xf:label or self::xf:help or self::xf:hint or self::xf:alert)]"/>
          </xsl:if>
          <xsl:call-template name="wrap">
            <xsl:with-param name="chain" select="subsequence($chain, 2)"/>
            <xsl:with-param name="step" select="$step"/>
            <xsl:with-param name="units" select="$units"/>
          </xsl:call-template>
        </xsl:element>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>

</xsl:stylesheet>
