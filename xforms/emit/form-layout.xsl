<?xml version="1.0" encoding="UTF-8"?>
<!-- xforms/emit/form-layout.xsl — THE ROW STYLE, one owner for every
     emitter and for the pre-flight estimate (preflight.xsl): where a
     control's label stands relative to its value.

     A PRESENTATION CHOICE, of the three-layer rule's middle layer (declared
     effects; the catalogue's "Truth, declared effects, render substrate"):
     it is decided from what the IR already declares — the control's kind,
     its items, its label, its appearance — and never moves the model. The
     emitters draw it; the substrate (a target's look and feel) may restyle
     it; the compiler never reads this module, and the IR carries no row
     style of its own.

     THE STYLES, and what each rests on (CATALOGUE or GUIDANCE, said for
     each, since layout is chosen here by rule and not by a designer's eye):

       beside   the label at the leading edge and the value on the same
                line, trailing, one row of at least 44 points. For a SHORT
                value: an output; a select1 shown as a segmented control of
                a few short items, or as a menu; an input or secret whose
                label is short; a single toggle.
                GUIDANCE: Apple's Human Interface Guidelines, Buttons: "a
                button needs a hit region of at least 44x44 pt" (the row's
                height, for the interactive value it holds); Lists and
                tables: the grouped style "uses headers, footers, and
                additional space to separate groups of data" (a form as one
                list of rows, a group as its section).
       above    the label on a line of its own and the value below it, the
                row's whole width. For a LONG value: a textarea, a range's
                track, an upload, a select of several toggles, a segmented
                control of many or long items, and any field whose label is
                long.
                GUIDANCE: Human Interface Guidelines, Layout: "horizontally
                adjacent views may need to stack vertically to provide more
                space for text". The label length at which a field stacks
                (20 characters) is THIS MODULE'S CHOICE, not the guidance's:
                at Body size (17 points, about 9 points a character) 20
                characters and a 120-point field fit, with 12 points
                between, inside the narrowest iPhone's form width (375 less
                two 20-point margins) — layout-metrics.xml holds each of
                those numbers with its source.
       value    an output with no label: its value alone, one row.
       button   a trigger or submit: a full-width row of at least 44 points
                (GUIDANCE: the same hit region).
       section  a group: its label as the section's heading, then its rows
                (GUIDANCE: Lists and tables' grouped style, as above).
       switch, repeat   containers whose content is estimated per case and
                per item (preflight.xsl); the emitters draw them as before.

     THE AUTHOR'S WORD WINS (CATALOGUE: three-layer-binding, "intervene at
     the right layer"): an appearance in this module's namespace,
     urn:cl-xml-vocabularies:xforms-layout, is a declared effect the
     compiler already carries (hints.xsl passes a QName appearance through
     as an EQName), so no compiler change is needed:
       xfl:above, xfl:beside   on a control: its row style, whatever the rule
       xfl:steps, xfl:scroll   on a group or switch: what to do when the form
                               would not fit (preflight.xsl, pager.xsl) —
                               page it into steps (the default), or keep
                               one scrolling page and be warned. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:xfc="urn:cl-xml-vocabularies:xforms-compiler"
    exclude-result-prefixes="#all">

  <!-- This module's namespace, for the author's layout appearances. -->
  <xsl:variable name="xfc:fl-namespace" as="xs:string" select="'urn:cl-xml-vocabularies:xforms-layout'"/>

  <!-- The label length (characters) past which a field's row stacks: see
       the header. -->
  <xsl:variable name="xfc:fl-short-label" as="xs:integer" select="20"/>

  <!-- The most items, and their labels' total length, a segmented control
       shows beside its label: two or three items of a word each (tea,
       coffee; yes, no, maybe), the same width reasoning as a field's. -->
  <xsl:variable name="xfc:fl-segments-beside" as="xs:integer" select="3"/>
  <xsl:variable name="xfc:fl-segment-text-beside" as="xs:integer" select="18"/>

  <!-- The author's layout appearance on E, its local name, or (). -->
  <xsl:function name="xfc:fl-declared" as="xs:string?">
    <xsl:param name="e" as="element()"/>
    <xsl:variable name="v" select="string($e/presentation[@property eq 'appearance'][1]/@value)"/>
    <xsl:sequence select="if (starts-with($v, concat('Q{', $xfc:fl-namespace, '}')))
                          then substring-after($v, '}') else ()"/>
  </xsl:function>

  <!-- E's label text as written, '' when it has none or it comes from the
       data. -->
  <xsl:function name="xfc:fl-label-text" as="xs:string">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="string($e/label[1]/@text)"/>
  </xsl:function>

  <!-- Does E have a label to show (fixed text, or from the data)? -->
  <xsl:function name="xfc:fl-labelled-p" as="xs:boolean">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="exists($e/label[1]/(@text, @ref, @bind)[normalize-space(.) ne ''])"/>
  </xsl:function>

  <!-- Is E's label short enough to share its row (a label from the data
       counts as short: its length is not known until it is served)? -->
  <xsl:function name="xfc:fl-short-label-p" as="xs:boolean">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="string-length(xfc:fl-label-text($e)) le $xfc:fl-short-label"/>
  </xsl:function>

  <!-- A select1 drawn as a segmented control (selvedge-rendering.xsl's
       rule, repeated here so this module stands alone: two to five fixed
       items). -->
  <xsl:function name="xfc:fl-segmented-p" as="xs:boolean">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="$e/@kind eq 'select1' and empty($e/itemset)
                          and count($e/item) = (2 to 5)
                          and (every $i in $e/item satisfies exists($i/label/@text) and exists($i/value/@text))"/>
  </xsl:function>

  <!-- THE SEAM: E's row style, one of beside, above, value, button,
       section, switch, repeat, or '' for what is not a row (see the
       header). -->
  <xsl:function name="xfc:fl-row" as="xs:string">
    <xsl:param name="e" as="element()"/>
    <xsl:variable name="kind" select="($e/@kind, local-name($e))[1]"/>
    <xsl:variable name="declared" select="xfc:fl-declared($e)"/>
    <xsl:sequence select="
      if ($kind eq 'group') then 'section'
      else if ($kind = ('switch', 'repeat')) then $kind
      else if (not($e/self::control)) then ''
      else if ($kind = ('trigger', 'submit')) then 'button'
      else if ($declared = ('above', 'beside')) then $declared
      else if ($kind eq 'output') then (if (xfc:fl-labelled-p($e)) then 'beside' else 'value')
      else if ($kind eq 'select1') then
        (if (not(xfc:fl-segmented-p($e))) then 'beside'
         else if (count($e/item) le $xfc:fl-segments-beside
                  and sum($e/item ! string-length(label/@text)) le $xfc:fl-segment-text-beside
                  and xfc:fl-short-label-p($e)) then 'beside'
         else 'above')
      else if ($kind = ('input', 'secret')) then (if (xfc:fl-short-label-p($e)) then 'beside' else 'above')
      else 'above'"/>
  </xsl:function>

  <!-- The author's overflow preference on the form: xfl:scroll or
       xfl:steps on its outermost group or switch, or 'steps' when none is
       declared. -->
  <xsl:function name="xfc:fl-overflow" as="xs:string">
    <xsl:param name="ui" as="element()?"/>
    <xsl:variable name="declared" select="($ui/(group | switch) ! xfc:fl-declared(.))[. = ('steps', 'scroll')][1]"/>
    <xsl:sequence select="($declared, 'steps')[1]"/>
  </xsl:function>

</xsl:stylesheet>
