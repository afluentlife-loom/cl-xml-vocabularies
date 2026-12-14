<?xml version="1.0" encoding="UTF-8"?>
<!-- xforms/substrate/scene-substrate.xsl — the DEFAULT SCENE SUBSTRATE of an
     SVG-hosted form (internal record of 2026-11-14; David, 2026-11-14: "compiler splits it").

     The other half of ui.xsl's split. The IR gets the bound host attributes
     (host bindings); this pass writes everything static — the SVG elements,
     their static attributes, their text — as a substrate document for the
     scene target (substrate.rnc), so XE2 holds: no geometry in the IR, and an
     integrator restyles the scene by overriding this document, never by
     recompiling. The compiler WRITES this document; it never reads one.

     THE SHAPE. One <fragment> for the form's root, and one for="KEY" for each
     keyed XForms element (ui.xsl's xfc:ui-keyed, keyed by the same
     xfc:keys) whose content holds SVG: a repeat's per-item glyph, a case's
     page, a group's panel. Inside a fragment:
       - an SVG element is copied with its static attributes; one holding an
         AVT carries s:host="hN" instead of the bound attributes (ui.xsl's
         xfc:host-key, the IR host binding that supplies them);
       - a pointing-device sensor (s:TouchSensor, s:PlaneSensor,
         s:CylinderSensor; internal record of 2026-11-26) is copied with its fields;
       - a keyed XForms element is a <s:slot key="KEY"/> where it stands; its
         own content, if it holds SVG, is its own fragment;
       - any other XForms element (the model, actions, support elements) is
         left out: truth and declared effects are the IR's;
       - text inside an SVG element is copied when it is not white space;
       - a doubled brace in a static attribute is written single (it was an
         AVT escape; a substrate's values are literal). -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:map="http://www.w3.org/2005/xpath-functions/map"
    xmlns:xf="http://www.w3.org/2002/xforms"
    xmlns:xfc="urn:cl-xml-vocabularies:xforms-compiler"
    xmlns:svg="http://www.w3.org/2000/svg"
    xmlns:s="http://afluentlife.com/ns/ui-scene"
    exclude-result-prefixes="xs map xf xfc">

  <xsl:include href="../xsl/profile.xsl"/>
  <xsl:include href="../xsl/depend.xsl"/>
  <xsl:include href="../xsl/normalize.xsl"/>
  <xsl:include href="../xsl/graph.xsl"/>
  <xsl:include href="../xsl/binding.xsl"/>
  <xsl:include href="../xsl/ui.xsl"/>
  <xsl:include href="../xsl/actions.xsl"/>
  <xsl:include href="../xsl/hash.xsl"/>
  <xsl:include href="../xsl/lens.xsl"/>
  <xsl:include href="../xsl/hints.xsl"/>

  <xsl:output method="xml" indent="no" omit-xml-declaration="yes"/>

  <xsl:mode name="xfc:substrate" on-no-match="shallow-skip"/>

  <xsl:template match="/">
    <xsl:variable name="keyed" select="xfc:ui-keyed(/)"/>
    <xsl:variable name="keys" select="xfc:keys($keyed)"/>
    <substrate target="scene">
      <fragment>
        <xsl:apply-templates select="/*" mode="xfc:substrate">
          <xsl:with-param name="keys" tunnel="yes" select="$keys"/>
        </xsl:apply-templates>
      </fragment>
      <xsl:for-each select="$keyed[.//svg:*]">
        <fragment for="{$keys(generate-id(.))}">
          <xsl:apply-templates select="node()" mode="xfc:substrate">
            <xsl:with-param name="keys" tunnel="yes" select="$keys"/>
          </xsl:apply-templates>
        </fragment>
      </xsl:for-each>
    </substrate>
  </xsl:template>

  <xsl:template match="svg:*" mode="xfc:substrate">
    <xsl:variable name="avts" select="xfc:avt-attributes(.)"/>
    <xsl:copy copy-namespaces="no">
      <xsl:for-each select="@* except $avts">
        <xsl:attribute name="{name()}" namespace="{namespace-uri()}"
                       select="if (namespace-uri() eq '') then replace(replace(., '\{\{', '{'), '\}\}', '}') else string(.)"/>
      </xsl:for-each>
      <xsl:if test="exists($avts)">
        <xsl:attribute name="s:host" select="xfc:host-key(.)"/>
      </xsl:if>
      <xsl:apply-templates select="node()" mode="xfc:substrate"/>
    </xsl:copy>
  </xsl:template>

  <!-- a pointing-device sensor (ISO/IEC 19775-1:2023 clause 20; internal record of 2026-11-26):
       static, copied with its s: fields as written -->
  <xsl:template match="s:TouchSensor | s:PlaneSensor | s:CylinderSensor" mode="xfc:substrate">
    <xsl:copy copy-namespaces="no">
      <xsl:copy-of select="@*"/>
    </xsl:copy>
  </xsl:template>

  <xsl:template match="svg:*/text()[normalize-space()]" mode="xfc:substrate">
    <xsl:value-of select="."/>
  </xsl:template>
  <xsl:template match="text()" mode="xfc:substrate" priority="-1"/>

  <!-- a keyed XForms element: a slot; its content is its own fragment -->
  <xsl:template match="xf:*" mode="xfc:substrate">
    <xsl:param name="keys" as="map(*)" tunnel="yes"/>
    <xsl:variable name="key" select="$keys(generate-id(.))"/>
    <xsl:if test="exists($key)"><s:slot key="{$key}"/></xsl:if>
  </xsl:template>

</xsl:stylesheet>
