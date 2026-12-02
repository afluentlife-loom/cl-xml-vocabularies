<?xml version="1.0" encoding="UTF-8"?>
<!-- xforms/xsl/hints.xsl — THE PRESENTATION-HINTS DOOR of the XForms
     compiler (Q4 continued; XD1, 2026-10-17; the layer, XE2, 2026-10-17).

     The design note's §4.4: a control carries "presentation hints. The
     presentation hints follow the three-layer rule: truth, declared effects,
     substrate. They are CSS-like declarations, never target-specific
     geometry." The layers were defined by David on 2026-10-17: "decoupling
     structural from presentation with the middle layer being structure to
     aid presentation … preserving the inner core would preserve business
     decisions that have become relied on while being able to update your
     presentation layers" (XForms 1.1 Abstract: an architecture "that
     separates presentation, purpose and content"):

       TRUTH             the model — instances, binds, MIPs, calculations,
                         actions' writes; never moved by a presentation
                         change. The IR's model and actions.
       DECLARED EFFECTS  target-neutral presentation structure the form
                         declares — grouping, order, emphasis, the label /
                         help / hint / alert roles, appearance, input mode,
                         relevance shown or disabled. Every IR hint is here,
                         and only here: layer="effects".
       SUBSTRATE         the target's look and feel — CSS, AppKit / SwiftUI
                         styling, a theme — supplied per target in a
                         substrate document (substrate.rnc), replaceable
                         without touching the other two, NEVER in the IR. A
                         host language's class attribute ("a list of strings
                         that can be matched by CSS class selectors", XForms
                         1.1 §3.2.1) and style are substrate hooks: no
                         compiler module writes either into the IR.

     xfc:hint-layer is the one seam a hint's layer is decided in (all
     declared effects); xfc:hints the one writer of a hint. It is fed ONLY
     from XForms 1.1's own presentation attributes, as
     <presentation layer="effects" property=… value=…/> (not `hint', which
     is XForms 1.1 §8.2.3's element and already in the IR):

       appearance → appearance. XForms 1.1 §8.1: the UI Common attribute
         group's "appearance ("full"|"compact"|"minimal" |
         QNameButNotNCName) … Author-optional attribute to define an
         appearance hint. If absent, the user agent may freely choose any
         suitable rendering". UI Common is on every core form control but
         output, which "does not use the UI Common attribute group, but
         nevertheless still contains an author-optional appearance
         attribute" (XForms 1.1 §8.1.5), and on group, switch and repeat
         (XForms 1.1 §9.1.1, §9.2.1, §9.3.1); not on case or itemset. A
         QNameButNotNCName is written as an EQName Q{uri}local, as a bind's
         type is (the IR keeps none of the form's prefixes); a value that is
         none of those is not an appearance hint, and none is written.
       inputmode → input-mode. XForms 1.1 §8.1.2 – §8.1.4: input, secret
         and textarea each "accepts an input mode hint"; XForms 1.1
         Appendix E.1: "a white space separated list of tokens", written
         with its white space normalized (the tokens are case-insensitive:
         matching them is the target's, by Appendix E.2's algorithm). -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:xf="http://www.w3.org/2002/xforms"
    xmlns:xfc="urn:cl-xml-vocabularies:xforms-compiler"
    exclude-result-prefixes="#all">

  <!-- The UI elements an appearance is defined on, and an inputmode (see
       the header). -->
  <xsl:variable name="xfc:appearance-carriers" as="xs:string+"
                select="('input', 'secret', 'textarea', 'output', 'upload', 'range',
                         'trigger', 'submit', 'select', 'select1', 'group', 'switch', 'repeat')"/>
  <xsl:variable name="xfc:inputmode-carriers" as="xs:string+"
                select="('input', 'secret', 'textarea')"/>

  <!-- An appearance attribute's value as a hint: a pre-defined value, a
       QNameButNotNCName as an EQName by the element's in-scope namespaces,
       else none. -->
  <xsl:function name="xfc:appearance-value" as="xs:string?">
    <xsl:param name="a" as="attribute()"/>
    <xsl:variable name="v" select="normalize-space($a)"/>
    <xsl:variable name="prefix" select="substring-before($v, ':')"/>
    <xsl:sequence select="if ($v = ('full', 'compact', 'minimal')) then $v
                          else if (matches($v, '^[\i-[:]][\c-[:]]*:[\i-[:]][\c-[:]]*$')
                                   and $prefix = in-scope-prefixes($a/..))
                          then concat('Q{', namespace-uri-for-prefix($prefix, $a/..), '}', substring-after($v, ':'))
                          else ()"/>
  </xsl:function>

  <!-- THE LAYER SEAM: the three-layer rule's layer of a hint on PROPERTY —
       every presentation hint is a declared effect (see the header); were
       one ever classed otherwise, it is decided here, and compiled-form.rnc
       admits "effects" alone until the IR carries another layer. -->
  <xsl:function name="xfc:hint-layer" as="xs:string">
    <xsl:param name="property" as="xs:string"/>
    <xsl:sequence select="'effects'"/>
  </xsl:function>

  <!-- THE SEAM: the presentation hints of the UI element E. -->
  <xsl:function name="xfc:hints" as="element(presentation)*">
    <xsl:param name="e" as="element()"/>
    <xsl:variable name="kind" select="local-name($e)"/>
    <xsl:if test="$kind = $xfc:appearance-carriers and $e/@appearance">
      <xsl:for-each select="xfc:appearance-value($e/@appearance)">
        <presentation layer="{xfc:hint-layer('appearance')}" property="appearance" value="{.}"/>
      </xsl:for-each>
    </xsl:if>
    <xsl:if test="$kind = $xfc:inputmode-carriers and normalize-space($e/@inputmode) ne ''">
      <presentation layer="{xfc:hint-layer('input-mode')}" property="input-mode" value="{normalize-space($e/@inputmode)}"/>
    </xsl:if>
  </xsl:function>

</xsl:stylesheet>
