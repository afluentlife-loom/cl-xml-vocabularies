<?xml version="1.0" encoding="UTF-8"?>
<!-- xforms/xsl/xfc-compile.xsl — the XForms compiler's first slice (Q4,
     docs/backlog/xforms-compiler.xhtml §4.3 and §F7; XL4, 2026-10-16):

       read       the form, and its profile through the version door
                  (profile.xsl, xfc:profile — the one reader of @version)
       normalize  models, instances, binds and their contexts and keys
                  (normalize.xsl)
       depend     each expression's references, off its XQueryX
                  (depend.xsl, through xfc:module, the one seam onto
                  xfc:xqueryx or the sidecar)
       graph      the static dependency graph and its cycle warnings
                  (graph.xsl)
       ui         the form's controls with their bindings and the binds
                  deciding their state (ui.xsl, every binding through
                  binding.xsl; X4a), its containers (X4b)
       actions    every action as data, in its model or where the UI holds
                  it: its listener, its expressions, what it writes and which
                  binds that can dirty (actions.xsl; X4c)
       hashes     the source form's and the compiler's (hash.xsl; X4d)
       seams      each bind's ValueLens (lens.xsl, xfc:lens: the author's
                  xfc:lens attribute on the bind, else xml-text; XD1, XE1)
                  and each UI element's presentation hints (hints.xsl,
                  xfc:hints; XD1)

     The output is the compiled-form IR (compiled-form.rnc). XSLT 3.0, its
     non-optional core only: no streaming, no higher-order functions, no
     schema awareness (the design note's §4.2). Containers, repeats, actions
     and the emitters are the next slices. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:xf="http://www.w3.org/2002/xforms"
    xmlns:xfc="urn:cl-xml-vocabularies:xforms-compiler"
    exclude-result-prefixes="#all">

  <xsl:include href="profile.xsl"/>
  <xsl:include href="depend.xsl"/>
  <xsl:include href="normalize.xsl"/>
  <xsl:include href="graph.xsl"/>
  <xsl:include href="binding.xsl"/>
  <xsl:include href="ui.xsl"/>
  <xsl:include href="actions.xsl"/>
  <xsl:include href="hash.xsl"/>
  <xsl:include href="lens.xsl"/>
  <xsl:include href="hints.xsl"/>

  <xsl:output method="xml" indent="no" omit-xml-declaration="yes"/>

  <xsl:template match="/">
    <xsl:variable name="profile" select="xfc:profile((//xf:model)[1])"/>
    <xsl:variable name="keys" select="xfc:bind-keys(/)"/>
    <xsl:variable name="models" as="element(model)*">
      <xsl:apply-templates select="//xf:model" mode="xfc:normalize">
        <xsl:with-param name="keys" select="$keys"/>
      </xsl:apply-templates>
    </xsl:variable>
    <xsl:variable name="edges" select="xfc:edges($models)"/>
    <compiled-form profile="{$profile}"
                   expressions="{if (xfc:xforms-20-p(/)) then 'xpath-2.0' else 'xpath-1.0-compat'}"
                   source-hash="{xfc:source-hash(/)}"
                   compiler-hash="{xfc:compiler-hash()}">
      <!-- an xfc:lens declared where no bind reads it halts the compile (lens.xsl) -->
      <xsl:sequence select="xfc:lens-placement(/)"/>
      <xsl:variable name="ui-elements" select="xfc:ui-keyed(/)"/>
      <xsl:variable name="ui-keys" select="xfc:keys($ui-elements)"/>
      <!-- each model with the actions written in it (XForms 1.1 §7.2: an
           outermost element "contained by a model" has that model's default
           instance as its context) -->
      <xsl:variable name="form-models" select="//xf:model"/>
      <xsl:for-each select="$models">
        <xsl:variable name="i" select="position()"/>
        <xsl:copy>
          <xsl:sequence select="@*, node()"/>
          <xsl:apply-templates select="$form-models[$i]/xf:*[local-name() = $xfc:action-kinds]" mode="xfc:ui">
            <xsl:with-param name="ctx" tunnel="yes" select="xfc:outermost-context(.)"/>
            <xsl:with-param name="models" tunnel="yes" select="$models"/>
            <xsl:with-param name="keys" tunnel="yes" select="$ui-keys"/>
          </xsl:apply-templates>
        </xsl:copy>
      </xsl:for-each>
      <xsl:if test="exists(($ui-elements | //xf:*[local-name() = $xfc:action-kinds])[not(ancestor::xf:model)])">
        <ui>
          <xsl:apply-templates select="/*" mode="xfc:ui">
            <xsl:with-param name="ctx" tunnel="yes" select="xfc:outermost-context($models[1])"/>
            <xsl:with-param name="models" tunnel="yes" select="$models"/>
            <xsl:with-param name="keys" tunnel="yes" select="$ui-keys"/>
          </xsl:apply-templates>
        </ui>
      </xsl:if>
      <xsl:for-each-group select="$edges" group-by="concat(@from, ' ', @to, ' ', @aspect)">
        <xsl:sequence select="current-group()[1]"/>
      </xsl:for-each-group>
      <xsl:sequence select="xfc:cycle-warnings($models, $edges)"/>
    </compiled-form>
  </xsl:template>

</xsl:stylesheet>
