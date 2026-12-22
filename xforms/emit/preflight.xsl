<?xml version="1.0" encoding="UTF-8"?>
<!-- xforms/emit/preflight.xsl — THE PRE-FLIGHT LAYOUT ESTIMATE: how tall a
     compiled form will be on each device class a target is laid out for,
     which of its controls fall below the fold, which the keyboard covers
     when a field is focused, and — when it will not fit — the steps it pages
     into (pager.xsl writes them).

     WHY AN ESTIMATE, AND WHOSE (CATALOGUE: "The native client draws,
     measures and lays out"): the client is the authority on geometry; this
     is the guess made before the form is sent, so that a form that would
     not fit is caught at compile or save, not on the device. Every number
     it uses is DATA (xforms/data/layout-metrics.xml, each value naming its
     source), and a device's own report, passed as $reports in the same
     shape, replaces any value by its key with no change here.

     INPUT: the compiled-form IR (compiled-form.rnc), as every emitter's.
     PARAMETERS:
       $metrics    the metrics document (required)
       $reports    a device report overlay, or ()
       $target     uikit | swiftui | html
       $layout     compact (the emitters' row styles, form-layout.xsl) or
                   stacked (every label above its value: the emitters
                   before the compact layout, kept to measure against)
       $title-shown    yes when the scene shows the form's title above it
       $version-shown  yes when the scene shows the version block under it
                   (uikit; selvedge-remote's publish-form passes both)
       $focus      a control's key: the keyboard estimate for it focused
       $fit        CLASS:ORIENTATION … the cells the form must fit; empty,
                   the target's own (layout-metrics.xml's fit)
       $output     estimate (the report) or plan (the paging plan alone)

     WHAT IT MODELS, PER TARGET: the arranged views of each emitter, in
     order, with the spacing each puts between them; a view the target does
     not draw has no height and takes no spacing (uikit.xsl's comments
     where an element is not emitted). A top-level switch is estimated per
     case: in uikit each case is a scene of its own under a navigation bar
     (uikit.xsl's A SWITCH).

     THE FOLD: the content's top is the visible area's top (the scroll view
     is inset by the system bars); a control whose bottom is below the
     visible height is BELOW THE FOLD: the person must scroll to see all of
     it. A cell FITS when no control is below the fold (the version block
     under the form may be). THE KEYBOARD: its top is the screen's height less its height; the
     focused field is assumed scrolled just above it when it would be
     covered (the client must do this: a scroll view does not by itself),
     and every control then lower than the keyboard's top is COVERED.

     THE PLAN (when the content overflows a cell it must fit): the form's
     pageable sequence — the UI children of its outermost group, descending
     while the form is one unbound group — cut into the fewest steps that
     each fit every such cell (a step is a case of one switch: its Next and
     Back, its title in the navigation bar), unless the author declared
     xfl:scroll (form-layout.xsl), which is honoured: one page, and the
     overflow is warned of instead. A unit taller than a step alone cannot
     be paged: that is warned of too.
     THE COUNT, THEN THE CUT: a greedy pass counts the steps; the cut then
     spreads the units evenly over that many, each cut where the running
     height comes nearest its share of the whole, so no step is left with
     the submit alone; each step must still fit, or the greedy cut stands.
     A unit is a child of the pageable container: a group is never split.
     A STEP IS CHARGED WHAT THE FIT TEST COUNTS: a cell fits when every
     control is visible, so a step's budget counts what lies above its last
     control (the scene's top, the wrapping groups' headings, the step's
     triggers) and not what may fall below the fold (the version block, the
     scene's bottom margin). Charging those would make a step hold less
     than fits, and more steps than the device needs.
     THREE UNITS A STEP, OR SCROLL: where a step would hold fewer than three
     units (the chrome every step carries plus the form's three shortest
     drawn units and their spacing taller than the cell's visible height),
     the cell is not served by paging. Steps of one or two units are worse
     than scrolling: a form of 25 rows in 13 steps of two is a Next away
     from every other row, where one scroll shows them. Such a cell neither
     decides the paging nor bounds a step; it is named in the plan
     (scroll-in-step), each step scrolls there, and fit-form warns of it
     (:layout-scroll-in-step, the host's orange line), never refuses it. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:xfc="urn:cl-xml-vocabularies:xforms-compiler"
    exclude-result-prefixes="#all">

  <xsl:include href="form-layout.xsl"/>

  <xsl:output method="xml" encoding="UTF-8" indent="yes"/>

  <xsl:param name="metrics" as="document-node()"/>
  <xsl:param name="reports" as="document-node()?" select="()"/>
  <xsl:param name="target" as="xs:string" select="'uikit'"/>
  <xsl:param name="layout" as="xs:string" select="'compact'"/>
  <xsl:param name="title-shown" as="xs:string" select="'yes'"/>
  <xsl:param name="version-shown" as="xs:string" select="'yes'"/>
  <xsl:variable name="title" as="xs:boolean" select="$title-shown eq 'yes'"/>
  <xsl:variable name="version" as="xs:boolean" select="$version-shown eq 'yes'"/>
  <xsl:param name="focus" as="xs:string" select="''"/>
  <xsl:param name="fit" as="xs:string" select="''"/>
  <xsl:param name="output" as="xs:string" select="'estimate'"/>

  <xsl:variable name="ir" select="/compiled-form"/>
  <xsl:variable name="m" select="$metrics/layout-metrics"/>
  <xsl:variable name="r" select="$reports/layout-metrics"/>

  <!-- ===================================================== THE DATA -->

  <!-- Metric NAME of the target: the report's, else the table's; a name in
       neither is an error (H6: every number is data). -->
  <xsl:function name="xfc:pf-m" as="xs:double">
    <xsl:param name="name" as="xs:string"/>
    <xsl:variable name="v" select="($r/target[@name eq $target]/metric[@name eq $name],
                                    $m/target[@name eq $target]/metric[@name eq $name])[1]/@value"/>
    <xsl:if test="empty($v)">
      <xsl:message terminate="yes">preflight: no metric <xsl:value-of select="$name"/> for <xsl:value-of select="$target"/></xsl:message>
    </xsl:if>
    <xsl:sequence select="xs:double($v)"/>
  </xsl:function>

  <!-- A device entry (device, inset, navigation-bar, keyboard) of CLASS in
       ORIENTATION: the report's, else the table's. -->
  <xsl:function name="xfc:pf-entry" as="element()?">
    <xsl:param name="name" as="xs:string"/>
    <xsl:param name="class" as="xs:string"/>
    <xsl:param name="orientation" as="xs:string?"/>
    <xsl:sequence select="(($r, $m)/*[local-name() eq $name][@class eq $class]
                             [empty($orientation) or not(@orientation) or @orientation eq $orientation])[1]"/>
  </xsl:function>

  <!-- The cells estimated: every class of the target, in each orientation
       it has (a window has one), as (CLASS ORIENTATION FIT) elements. -->
  <xsl:variable name="cells" as="element(cell)*">
    <xsl:variable name="asked" select="tokenize(normalize-space($fit), ' ')"/>
    <xsl:for-each select="$m/target[@name eq $target]/class">
      <xsl:variable name="class" select="string(@ref)"/>
      <xsl:variable name="default" select="string(@fit)"/>
      <xsl:variable name="device" select="xfc:pf-entry('device', $class, ())"/>
      <xsl:for-each select="if ($device/@window eq 'true') then 'landscape' else ('portrait', 'landscape')">
        <cell class="{$class}" orientation="{.}"
              fit="{if (exists($asked)) then concat($class, ':', .) = $asked else . eq $default}"/>
      </xsl:for-each>
    </xsl:for-each>
  </xsl:variable>

  <!-- A cell's screen: width, height (oriented), the visible height under
       the system bars (NAV: with a navigation bar), the keyboard. -->
  <xsl:function name="xfc:pf-screen" as="element(screen)">
    <xsl:param name="cell" as="element(cell)"/>
    <xsl:param name="nav" as="xs:boolean"/>
    <xsl:variable name="d" select="xfc:pf-entry('device', $cell/@class, ())"/>
    <xsl:variable name="o" select="string($cell/@orientation)"/>
    <xsl:variable name="landscape" select="$o eq 'landscape' and not($d/@window eq 'true')"/>
    <xsl:variable name="w" select="xs:double(if ($landscape) then $d/@height else $d/@width)"/>
    <xsl:variable name="h" select="xs:double(if ($landscape) then $d/@width else $d/@height)"/>
    <xsl:variable name="inset" select="xfc:pf-entry('inset', $cell/@class, $o)"/>
    <xsl:variable name="bar" select="if ($nav) then xs:double(xfc:pf-entry('navigation-bar', $cell/@class, $o)/@height) else 0"/>
    <xsl:variable name="kb" select="xs:double((xfc:pf-entry('keyboard', $cell/@class, $o)/@height, 0)[1])"/>
    <screen width="{$w}" height="{$h}"
            visible="{$h - xs:double($inset/@top) - xs:double($inset/@bottom) - $bar}"
            keyboard-visible="{$h - xs:double($inset/@top) - $bar - $kb}" keyboard="{$kb}"
            content-width="{min((xfc:pf-m-or('form-width', $w), $w - 2 * xfc:pf-m-or('form-margin', 0)))}"/>
  </xsl:function>

  <xsl:function name="xfc:pf-m-or" as="xs:double">
    <xsl:param name="name" as="xs:string"/>
    <xsl:param name="default" as="xs:double"/>
    <xsl:variable name="v" select="($r/target[@name eq $target]/metric[@name eq $name],
                                    $m/target[@name eq $target]/metric[@name eq $name])[1]/@value"/>
    <xsl:sequence select="if (exists($v)) then xs:double($v) else $default"/>
  </xsl:function>

  <!-- ===================================================== WHAT IS DRAWN -->

  <!-- The switch uikit draws as navigation: the first top-level one. -->
  <xsl:variable name="navigation" select="$ir/ui/switch[1]"/>

  <!-- Does the target draw E (uikit.xsl's xfc:uk-unemitted, read the same
       way; the other targets draw every kind)? -->
  <xsl:function name="xfc:pf-drawn-p" as="xs:boolean">
    <xsl:param name="e" as="element()"/>
    <xsl:variable name="kind" select="($e/@kind, local-name($e))[1]"/>
    <xsl:sequence select="
      if (not($e/self::control or $e/self::group or $e/self::switch or $e/self::repeat)) then false()
      else if ($target ne 'uikit') then true()
      else if (exists($e/ancestor::template[parent::repeat])) then false()
      else if ($kind = ('input', 'secret', 'textarea', 'output', 'range', 'submit', 'group')) then true()
      else if ($kind eq 'trigger') then
        not($e/presentation[@property eq 'appearance'][@value eq 'Q{urn:selvedge:rendering}back']
            and $e/parent::case/parent::switch is $navigation)
      else if ($kind eq 'select1') then xfc:fl-segmented-p($e)
      else false()"/>
  </xsl:function>

  <!-- E's row style in this layout: the compact rule (form-layout.xsl), or
       every label above its value (stacked). -->
  <xsl:function name="xfc:pf-row" as="xs:string">
    <xsl:param name="e" as="element()"/>
    <xsl:variable name="row" select="xfc:fl-row($e)"/>
    <xsl:sequence select="if ($layout eq 'stacked' and $row = ('beside', 'value')) then 'above' else $row"/>
  </xsl:function>

  <!-- The height of E's value, in a row with its label above it. -->
  <xsl:function name="xfc:pf-value-height" as="xs:double">
    <xsl:param name="e" as="element()"/>
    <xsl:variable name="kind" select="string($e/@kind)"/>
    <xsl:sequence select="
      if ($kind eq 'textarea') then xfc:pf-m('textarea')
      else if ($kind = ('input', 'secret', 'upload')) then xfc:pf-m('field')
      else if ($kind eq 'output') then xfc:pf-m('output-value-stacked')
      else if ($kind eq 'range') then
        (if (xfc:pf-ticks($e)) then xfc:pf-m('slider-ticks') else xfc:pf-m('slider'))
      else if ($kind eq 'select1') then
        (if (xfc:fl-segmented-p($e)) then xfc:pf-m('segmented') else xfc:pf-m('row-line'))
      else if ($kind eq 'select') then count($e/(item | choices//item)) * xfc:pf-m('row-line')
      else xfc:pf-m('field')"/>
  </xsl:function>

  <!-- uikit.xsl's marks over a range of 2 to 41 whole values -->
  <xsl:function name="xfc:pf-ticks" as="xs:boolean">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="count($e/(@start, @end, @step)) eq 3
                          and (every $a in $e/(@start, @end, @step) satisfies $a castable as xs:integer)
                          and xs:integer($e/@step) gt 0
                          and (let $n := (xs:integer($e/@end) - xs:integer($e/@start)) idiv xs:integer($e/@step) + 1
                               return $n ge 2 and $n le 41)"/>
  </xsl:function>

  <!-- A control's row height (not a container's). -->
  <xsl:function name="xfc:pf-row-height" as="xs:double">
    <xsl:param name="e" as="element()"/>
    <xsl:variable name="row" select="xfc:pf-row($e)"/>
    <xsl:variable name="output" select="$e/@kind eq 'output'"/>
    <xsl:sequence select="
      if ($row eq 'button') then xfc:pf-m(if ($layout eq 'stacked') then 'button-stacked' else 'button')
      else if ($row = ('beside', 'value'))
        then xfc:pf-m('row-line') + xfc:pf-m(if ($output) then 'row-captions-output' else 'row-captions')
      else xfc:pf-m('above-label') + xfc:pf-m(if ($output) then 'above-extra-output' else 'above-extra')
           + xfc:pf-value-height($e)"/>
  </xsl:function>

  <!-- ===================================================== BOXES -->

  <!-- The boxes of ITEMS (IR elements, or chrome) laid out from Y with
       SPACING between the drawn ones: each a <box key kind row top
       height depth/>, a container's box followed by its children's. -->
  <xsl:function name="xfc:pf-boxes" as="element(box)*">
    <xsl:param name="items" as="element()*"/>
    <xsl:param name="y" as="xs:double"/>
    <xsl:param name="spacing" as="xs:double"/>
    <xsl:param name="depth" as="xs:integer"/>
    <xsl:iterate select="$items[self::chrome or xfc:pf-drawn-p(.)]">
      <xsl:param name="top" as="xs:double" select="$y"/>
      <xsl:variable name="boxes" select="xfc:pf-item(., $top, $depth)"/>
      <xsl:sequence select="$boxes"/>
      <xsl:next-iteration>
        <xsl:with-param name="top" select="$top + xs:double($boxes[1]/@height) + $spacing"/>
      </xsl:next-iteration>
    </xsl:iterate>
  </xsl:function>

  <!-- The spacing between a group's rows. -->
  <xsl:function name="xfc:pf-section-spacing" as="xs:double">
    <xsl:sequence select="xfc:pf-m(if ($layout eq 'stacked') then 'section-spacing-stacked' else 'section-spacing')"/>
  </xsl:function>

  <xsl:function name="xfc:pf-item" as="element(box)+">
    <xsl:param name="e" as="element()"/>
    <xsl:param name="top" as="xs:double"/>
    <xsl:param name="depth" as="xs:integer"/>
    <xsl:choose>
      <xsl:when test="$e/self::chrome">
        <box key="#{$e/@name}" kind="chrome" row="chrome" top="{$top}" height="{xfc:pf-m($e/@name)}" depth="{$depth}"/>
      </xsl:when>
      <xsl:when test="$e/self::group">
        <xsl:variable name="label" select="if ($e/label) then xfc:pf-m('section-label') else 0"/>
        <xsl:variable name="frame" select="xfc:pf-m-or('section-frame', 0)"/>
        <xsl:variable name="drawn" select="$e/*[xfc:pf-drawn-p(.)]"/>
        <xsl:variable name="spacing" select="xfc:pf-section-spacing()"/>
        <xsl:variable name="start" select="$top + $frame + $label + (if ($label gt 0 and exists($drawn)) then $spacing else 0)"/>
        <xsl:variable name="children" select="xfc:pf-boxes($e/*, $start, $spacing, $depth + 1)"/>
        <xsl:variable name="last" select="$children[@depth = $depth + 1][last()]"/>
        <xsl:variable name="bottom" select="if ($last) then xs:double($last/@top) + xs:double($last/@height) else $top + $frame + $label"/>
        <box key="{$e/@key}" kind="group" row="section" top="{$top}" height="{$bottom - $top + $frame}" depth="{$depth}"/>
        <xsl:sequence select="$children"/>
      </xsl:when>
      <xsl:when test="$e/self::repeat">
        <!-- an assumed number of items (a repeat's size is data): flagged -->
        <xsl:variable name="n" select="xfc:pf-m('repeat-assumed-items')"/>
        <xsl:variable name="item" select="sum($e/template/*[xfc:pf-drawn-p(.)][self::control] ! xfc:pf-row-height(.))"/>
        <box key="{$e/@key}" kind="repeat" row="repeat" top="{$top}" height="{$n * max(($item, xfc:pf-m('repeat-item')))}"
             depth="{$depth}" assumed-items="{$n}"/>
      </xsl:when>
      <xsl:when test="$e/self::switch">
        <!-- not the navigation switch (that is scenes): its selected case -->
        <xsl:variable name="case" select="($e/case[@selected eq 'true'], $e/case)[1]"/>
        <xsl:variable name="children" select="xfc:pf-boxes($case/*, $top, xfc:pf-section-spacing(), $depth + 1)"/>
        <xsl:variable name="last" select="$children[@depth = $depth + 1][last()]"/>
        <box key="{$e/@key}" kind="switch" row="switch" top="{$top}"
             height="{if ($last) then xs:double($last/@top) + xs:double($last/@height) - $top else 0}" depth="{$depth}"/>
        <xsl:sequence select="$children"/>
      </xsl:when>
      <xsl:otherwise>
        <box key="{$e/@key}" kind="{$e/@kind}" row="{xfc:pf-row($e)}" top="{$top}" height="{xfc:pf-row-height($e)}"
             depth="{$depth}" label-chars="{string-length(xfc:fl-label-text($e))}"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>

  <!-- ===================================================== SCENES -->

  <!-- The chrome above and below a scene's content. -->
  <xsl:function name="xfc:pf-chrome" as="element(chrome)*">
    <xsl:param name="names" as="xs:string*"/>
    <xsl:for-each select="$names"><chrome name="{.}"/></xsl:for-each>
  </xsl:function>

  <!-- One scene's estimate: CONTENT laid out with the scene's chrome, then
       each cell's viewport. -->
  <xsl:template name="scene">
    <xsl:param name="id" as="xs:string"/>
    <xsl:param name="content" as="element()*"/>
    <xsl:param name="nav" as="xs:boolean"/>
    <xsl:param name="shows-title" as="xs:boolean"/>
    <xsl:variable name="items" as="element()*"
        select="(xfc:pf-chrome('title')[$shows-title and xfc:pf-m('title') gt 0], $content,
                 xfc:pf-chrome(('version', 'app-version', 'link-row'))[$version and $target eq 'uikit'])"/>
    <xsl:variable name="boxes" select="xfc:pf-boxes($items, xfc:pf-m('scene-top'), xfc:pf-m('scene-spacing'), 0)"/>
    <xsl:variable name="last" select="$boxes[@depth = 0][last()]"/>
    <xsl:variable name="height" select="(if ($last) then xs:double($last/@top) + xs:double($last/@height) else 0) + xfc:pf-m('scene-bottom')"/>
    <scene id="{$id}" navigation="{$nav}" content="{$height}">
      <xsl:sequence select="$boxes"/>
      <xsl:for-each select="$cells">
        <xsl:variable name="s" select="xfc:pf-screen(., $nav)"/>
        <xsl:variable name="visible" select="xs:double($s/@visible)"/>
        <xsl:variable name="controls" select="$boxes[@kind ne 'chrome'][not(@row = ('section', 'switch'))]"/>
        <!-- it fits when every control is wholly visible: the chrome under
             the form (the version block) may need a scroll -->
        <xsl:variable name="bottom" select="max((0, $controls ! (xs:double(@top) + xs:double(@height))))"/>
        <viewport class="{@class}" orientation="{@orientation}" fit="{@fit}"
                  width="{$s/@width}" height="{$s/@height}" visible="{$visible}" content="{$height}"
                  controls-bottom="{$bottom}" overflow="{max((0, $bottom - $visible))}" fits="{$bottom le $visible}">
          <xsl:for-each select="$controls[xs:double(@top) + xs:double(@height) gt $visible]">
            <below key="{@key}" kind="{@kind}"/>
          </xsl:for-each>
          <!-- a beside row whose label and value need more than the width -->
          <xsl:for-each select="$controls[@row eq 'beside']
                                [xs:double(@label-chars) * xfc:pf-m('char-width') + xfc:pf-m('beside-gap')
                                 + xfc:pf-m('beside-value-min') gt xs:double($s/@content-width)]">
            <cramped key="{@key}"/>
          </xsl:for-each>
          <xsl:if test="$focus ne '' and $boxes[@key eq $focus]">
            <xsl:variable name="f" select="$boxes[@key eq $focus][1]"/>
            <xsl:variable name="kv" select="xs:double($s/@keyboard-visible)"/>
            <xsl:variable name="fb" select="xs:double($f/@top) + xs:double($f/@height)"/>
            <xsl:variable name="offset" select="max((0, $fb - $kv))"/>
            <keyboard focus="{$focus}" height="{$s/@keyboard}" visible="{$kv}" offset="{$offset}"
                      focus-covered-unscrolled="{$fb gt $kv}">
              <xsl:for-each select="$controls[xs:double(@top) + xs:double(@height) gt $offset + $kv]">
                <covered key="{@key}" kind="{@kind}"/>
              </xsl:for-each>
              <xsl:for-each select="$controls[xs:double(@top) lt $offset]">
                <scrolled-off key="{@key}" kind="{@kind}"/>
              </xsl:for-each>
            </keyboard>
          </xsl:if>
        </viewport>
      </xsl:for-each>
    </scene>
  </xsl:template>

  <!-- ===================================================== THE PLAN -->

  <!-- The pageable container: descend from the UI while it is one drawn,
       unbound group (an OpenUI Card); the chain of groups descended. -->
  <xsl:function name="xfc:pf-chain" as="element(group)*">
    <xsl:param name="parent" as="element()"/>
    <xsl:variable name="ui" select="$parent/*[self::control or self::group or self::switch or self::repeat]"/>
    <xsl:sequence select="if (count($ui) eq 1 and $ui/self::group and empty($ui/(@ref, @bind)))
                          then ($ui, xfc:pf-chain($ui)) else ()"/>
  </xsl:function>

  <xsl:template name="plan">
    <xsl:param name="scenes" as="element(scene)*"/>
    <xsl:variable name="chain" select="xfc:pf-chain($ir/ui)"/>
    <xsl:variable name="container" select="($chain[last()], $ir/ui)[1]"/>
    <xsl:variable name="units" select="$container/*[self::control or self::group or self::switch or self::repeat]"/>
    <xsl:variable name="preference" select="xfc:fl-overflow($ir/ui)"/>
    <xsl:variable name="nav" select="$target eq 'uikit'"/>
    <xsl:variable name="spacing" select="xfc:pf-m('scene-spacing')"/>
    <xsl:variable name="section" select="xfc:pf-section-spacing()"/>
    <!-- the space between two units: a group's rows, or the scene's -->
    <xsl:variable name="between" select="if (exists($chain)) then $section else $spacing"/>
    <!-- what every step holds besides its units, COUNTED AS THE FIT TEST
         COUNTS IT (the scene template: the bottom of the last control): the
         scene's top margin; where there is no navigation bar, the title the
         scene shows above the steps; each wrapping group's heading and frame;
         a Next (and, with no navigation bar, a Back), each with the spacing
         the step lays it out with. Not the version block under the form nor
         the scene's bottom margin: the fit test lets those fall below the
         fold, so a step charged them would hold less than fits. -->
    <xsl:variable name="trigger-spacing" select="if ($nav) then $spacing else $section"/>
    <xsl:variable name="fixed" select="xfc:pf-m('scene-top')
        + (if (not($nav) and $title and xfc:pf-m('title') gt 0) then xfc:pf-m('title') + $spacing else 0)
        + sum($chain ! (if (label) then xfc:pf-m('section-label') + $section else 0) ! (. + 2 * xfc:pf-m-or('section-frame', 0)))
        + (if ($nav) then 1 else 2) * ($trigger-spacing + xfc:pf-m('step-trigger'))"/>
    <xsl:variable name="heights" as="xs:double*"
        select="$units ! (if (xfc:pf-drawn-p(.)) then xs:double(xfc:pf-item(., 0, 0)[1]/@height) else 0)"/>
    <!-- A CELL PAGING CANNOT SERVE: one where a step would hold fewer than
         THREE units — the chrome every step carries plus the form's three
         shortest drawn units, and the spacing between them (all of them,
         when it has fewer), is taller than its visible height. Steps of one
         or two units are worse than one scroll within a step: thirteen
         steps of two, each a Next away from the last, hide more of the form
         than a scroll does. So such a cell is left out of the decision to
         page and out of the steps' room; on it each step scrolls, and
         fit-form says so (:layout-scroll-in-step, a warning, never a
         refusal). -->
    <xsl:variable name="fewest" select="3"/>
    <xsl:variable name="drawn-heights" select="sort($heights[. gt 0])"/>
    <xsl:variable name="least-units" select="subsequence($drawn-heights, 1, $fewest)"/>
    <xsl:variable name="least" select="sum($least-units) + $between * max((0, count($least-units) - 1))"/>
    <xsl:variable name="fitted" select="$cells[@fit eq 'true']"/>
    <xsl:variable name="pageable" select="$fitted[$fixed + $least le xs:double(xfc:pf-screen(., $nav)/@visible)]"/>
    <xsl:variable name="unpageable" select="$fitted except $pageable"/>
    <xsl:variable name="overflowing"
        select="$scenes/viewport[@fit eq 'true'][@fits eq 'false']
                [for $v in . return some $c in $pageable satisfies ($c/@class eq $v/@class and $c/@orientation eq $v/@orientation)]"/>
    <!-- a step's room: the least visible height of the cells a step can fit,
         under a navigation bar where the target draws one -->
    <xsl:variable name="budget" select="min($pageable ! xs:double(xfc:pf-screen(., $nav)/@visible))"/>
    <plan target="{$target}" preference="{$preference}" budget="{$budget}" fixed="{$fixed}"
          depth="{count($chain)}" units="{count($units)}">
      <xsl:choose>
        <xsl:when test="empty($overflowing)">
          <xsl:attribute name="pages" select="1"/>
          <xsl:attribute name="why" select="'fits'"/>
        </xsl:when>
        <xsl:when test="exists($navigation)">
          <xsl:attribute name="pages" select="1"/>
          <xsl:attribute name="why" select="'declared-steps'"/>
        </xsl:when>
        <xsl:when test="$preference eq 'scroll'">
          <xsl:attribute name="pages" select="1"/>
          <xsl:attribute name="why" select="'author-scroll'"/>
        </xsl:when>
        <xsl:otherwise>
          <!-- greedy: a unit joins the step while the step still fits; this
               counts the steps (the fewest that fit) -->
          <xsl:variable name="greedy" as="xs:integer*">
            <xsl:iterate select="1 to count($units)">
              <xsl:param name="used" as="xs:double" select="0"/>
              <xsl:param name="drawn" as="xs:integer" select="0"/>
              <xsl:variable name="h" select="$heights[current()]"/>
              <xsl:variable name="add" select="if ($h gt 0 and $drawn gt 0) then $between + $h else $h"/>
              <xsl:choose>
                <xsl:when test=". eq 1 or $h eq 0 or $fixed + $used + $add le $budget">
                  <xsl:if test=". eq 1"><xsl:sequence select="1"/></xsl:if>
                  <xsl:next-iteration>
                    <xsl:with-param name="used" select="$used + $add"/>
                    <xsl:with-param name="drawn" select="$drawn + (if ($h gt 0) then 1 else 0)"/>
                  </xsl:next-iteration>
                </xsl:when>
                <xsl:otherwise>
                  <xsl:sequence select="."/>
                  <xsl:next-iteration>
                    <xsl:with-param name="used" select="$h"/>
                    <xsl:with-param name="drawn" select="1"/>
                  </xsl:next-iteration>
                </xsl:otherwise>
              </xsl:choose>
            </xsl:iterate>
          </xsl:variable>
          <!-- BALANCED: the same count of steps, the k-th cut where the
               running height comes nearest k/n of the whole (a tie keeps a
               unit that is not drawn with the step before it); each step
               must still fit, or the greedy cut stands. A unit is a child of
               the pageable container, so a group stays whole. -->
          <xsl:variable name="k" select="count($greedy)"/>
          <xsl:variable name="weights" select="for $h in $heights return (if ($h gt 0) then $h + $between else 0)"/>
          <xsl:variable name="running" select="for $j in 0 to count($units) return sum(subsequence($weights, 1, $j))"/>
          <xsl:variable name="whole" select="$running[last()]"/>
          <xsl:variable name="cuts" as="xs:integer*">
            <xsl:iterate select="1 to $k - 1">
              <xsl:param name="previous" as="xs:integer" select="1"/>
              <xsl:variable name="i" select="."/>
              <xsl:variable name="candidates" select="($previous + 1) to (count($units) - ($k - 1 - $i))"/>
              <!-- $running[$s] is the height before unit $s -->
              <xsl:variable name="distances" select="for $s in $candidates return abs($running[$s] - $i * $whole div $k)"/>
              <xsl:variable name="best" select="$candidates[index-of($distances, min($distances))[last()]]"/>
              <xsl:sequence select="$best"/>
              <xsl:next-iteration><xsl:with-param name="previous" select="$best"/></xsl:next-iteration>
            </xsl:iterate>
          </xsl:variable>
          <xsl:variable name="balanced" select="(1, $cuts)"/>
          <xsl:variable name="balanced-fits" as="xs:boolean"
              select="every $i in 1 to $k satisfies
                        (let $from := $balanced[$i],
                             $to := ($balanced[$i + 1] - 1, count($units))[1],
                             $hs := subsequence($heights, $from, $to - $from + 1)
                         return $fixed + sum($hs) + $between * max((0, count($hs[. gt 0]) - 1)) le $budget)"/>
          <xsl:variable name="starts" select="if ($k gt 1 and count($balanced) eq $k and $balanced-fits) then $balanced else $greedy"/>
          <xsl:attribute name="pages" select="count($starts)"/>
          <xsl:attribute name="cut" select="if ($k gt 1 and count($balanced) eq $k and $balanced-fits) then 'balanced' else 'greedy'"/>
          <xsl:attribute name="why" select="'overflow'"/>
          <xsl:for-each select="$starts">
            <xsl:variable name="i" select="position()"/>
            <xsl:variable name="from" select="."/>
            <xsl:variable name="to" select="($starts[$i + 1] - 1, count($units))[1]"/>
            <page n="{$i}" from="{$from}" to="{$to}">
              <xsl:for-each select="$from to $to">
                <unit position="{.}" key="{$units[current()]/@key}" height="{$heights[current()]}"/>
              </xsl:for-each>
            </page>
          </xsl:for-each>
          <!-- a unit that alone does not fit a step: paging cannot help it -->
          <xsl:for-each select="1 to count($units)">
            <xsl:if test="$fixed + $heights[current()] gt $budget">
              <too-tall key="{$units[current()]/@key}" height="{$heights[current()]}"/>
            </xsl:if>
          </xsl:for-each>
        </xsl:otherwise>
      </xsl:choose>
      <!-- the cells paging cannot serve (above): each step scrolls there.
           LEAST is the height of the FEWEST (three) shortest units with
           their spacing: a step there needs CHROME + LEAST. -->
      <xsl:for-each select="$unpageable">
        <scroll-in-step class="{@class}" orientation="{@orientation}"
                        room="{xfc:pf-screen(., $nav)/@visible}" chrome="{$fixed}"
                        fewest="{count($least-units)}" least="{$least}"/>
      </xsl:for-each>
    </plan>
  </xsl:template>

  <!-- ===================================================== ENTRY -->

  <xsl:template match="/">
    <xsl:variable name="scenes" as="element(scene)*">
      <xsl:choose>
        <xsl:when test="$navigation and $target eq 'uikit'">
          <xsl:for-each select="$navigation/case">
            <xsl:variable name="case" select="."/>
            <xsl:call-template name="scene">
              <xsl:with-param name="id" select="string(@key)"/>
              <xsl:with-param name="content" select="$ir/ui/* ! (if (. is $navigation) then $case/* else .)"/>
              <xsl:with-param name="nav" select="true()"/>
              <xsl:with-param name="shows-title" select="false()"/>
            </xsl:call-template>
          </xsl:for-each>
        </xsl:when>
        <xsl:otherwise>
          <xsl:call-template name="scene">
            <xsl:with-param name="id" select="'Form'"/>
            <xsl:with-param name="content" select="$ir/ui/*"/>
            <xsl:with-param name="nav" select="false()"/>
            <xsl:with-param name="shows-title" select="$title"/>
          </xsl:call-template>
        </xsl:otherwise>
      </xsl:choose>
    </xsl:variable>
    <xsl:variable name="plan" as="element(plan)">
      <xsl:call-template name="plan"><xsl:with-param name="scenes" select="$scenes"/></xsl:call-template>
    </xsl:variable>
    <xsl:choose>
      <xsl:when test="$output eq 'plan'"><xsl:sequence select="$plan"/></xsl:when>
      <xsl:otherwise>
        <layout-estimate target="{$target}" layout="{$layout}" source-hash="{$ir/@source-hash}"
                         metrics="{$m/@version}" reported="{exists($r)}">
          <xsl:sequence select="$scenes"/>
          <xsl:sequence select="$plan"/>
        </layout-estimate>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>

</xsl:stylesheet>
