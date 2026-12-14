<?xml version="1.0" encoding="UTF-8"?>
<!-- xforms/emit/selvedge-rendering.xsl — what the native emitters read the
     same way (internal record of 2026-10-26 C2, 2026-10-26): the selvedge rendering vocabulary
     (urn:selvedge:rendering, selvedge-remote/spec/rendering.xml), the one
     choice control every native target draws as a segmented control, and
     the spelling of the keys selvedge-remote serves a form's controls
     under.

     ONE OWNER PER SHAPE: uikit.xsl wrote these first (A SWITCH and A
     RENDERING HINT, 2026-10-26) and compose.xsl needs them unchanged, so
     both include this module; uikit.xsl's own names (xfc:uk-back-p,
     xfc:uk-hint, xfc:uk-segmented-p, xfc:uk-key) answer from here, and its
     storyboards are byte for byte what they were. An appearance in the IR is a
     presentation of the declared-effects layer, its value an EQName
     (compiled-form.rnc). -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:xfc="urn:cl-xml-vocabularies:xforms-compiler"
    exclude-result-prefixes="#all">

  <!-- An IR key as a key-value coding key: its alphanumeric runs, each
       capitalized, joined, the first letter lower case; a leading digit gets
       K. The same spelling as appkit.xsl's xfc:ak-kvc, and as
       selvedge-remote/xforms serves (first-name is firstName). -->
  <xsl:function name="xfc:sr-key" as="xs:string">
    <xsl:param name="key" as="xs:string"/>
    <xsl:variable name="s" select="string-join(tokenize($key, '[^A-Za-z0-9]+')[. ne '']
                                     ! concat(upper-case(substring(., 1, 1)), substring(., 2)), '')"/>
    <xsl:variable name="o" select="if (matches($s, '^[0-9]')) then concat('K', $s) else $s"/>
    <xsl:sequence select="concat(lower-case(substring($o, 1, 1)), substring($o, 2))"/>
  </xsl:function>

  <!-- A select1 shown as a segmented control: two to five items, each of
       fixed label and value (no itemset, which waits for the collection
       controller), every choice visible at once. -->
  <xsl:function name="xfc:sr-segmented-p" as="xs:boolean">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="$e/@kind eq 'select1' and empty($e/itemset)
                          and count($e/item) = (2 to 5)
                          and (every $i in $e/item satisfies exists($i/label/@text) and exists($i/value/@text))"/>
  </xsl:function>

  <!-- E's rendering hint: the local name of an appearance in the namespace
       urn:selvedge:rendering (selvedge-remote/spec/rendering.xml), which
       an XForms processor ignores and a renderer may act on. Nothing for
       back, which is navigation's. -->
  <xsl:function name="xfc:sr-hint" as="xs:string?">
    <xsl:param name="e" as="element()"/>
    <xsl:variable name="v" select="string($e/presentation[@property eq 'appearance'][1]/@value)"/>
    <xsl:sequence select="if (starts-with($v, 'Q{urn:selvedge:rendering}') and $v ne 'Q{urn:selvedge:rendering}back')
                          then substring-after($v, '}') else ()"/>
  </xsl:function>

  <!-- A case's back trigger: appearance sr:back (urn:selvedge:rendering). -->
  <xsl:function name="xfc:sr-back-p" as="xs:boolean">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="$e/@kind eq 'trigger'
                          and exists($e/presentation[@property eq 'appearance']
                                                    [@value eq 'Q{urn:selvedge:rendering}back'])"/>
  </xsl:function>

  <!-- TEXT INPUT: what a field does to what is typed, from an input's,
       secret's or textarea's inputmode (XForms 1.1 Appendix E.3.2's
       modifier tokens, case-insensitive): nothing unless the inputmode
       asks for it (David, 2026-10-26: "Only have autocapitalisation and
       autocorrect when specifically asked for"). UIKit's defaults turned
       "uk" into "Uk" and "narnia" into "Nat is" on the way to the model
       (internal record of 2026-10-26 R5). -->
  <xsl:function name="xfc:sr-input-modes" as="xs:string*">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="tokenize(lower-case(string($e/presentation[@property eq 'input-mode'][1]/@value)), ' ')[. ne '']"/>
  </xsl:function>

  <!-- The letters a field capitalizes: 'characters' (upperCase), 'words'
       (titleCase), 'sentences' (startUpper), else 'none'. -->
  <xsl:function name="xfc:sr-capitalization" as="xs:string">
    <xsl:param name="e" as="element()"/>
    <xsl:variable name="m" select="xfc:sr-input-modes($e)"/>
    <xsl:sequence select="if ($m = 'uppercase') then 'characters'
                          else if ($m = 'titlecase') then 'words'
                          else if ($m = 'startupper') then 'sentences'
                          else 'none'"/>
  </xsl:function>

  <!-- Whether a field corrects and predicts what is typed: predictOn, and
       not predictOff beside it. -->
  <xsl:function name="xfc:sr-predict-p" as="xs:boolean">
    <xsl:param name="e" as="element()"/>
    <xsl:variable name="m" select="xfc:sr-input-modes($e)"/>
    <xsl:sequence select="$m = 'predicton' and not($m = 'predictoff')"/>
  </xsl:function>

</xsl:stylesheet>
