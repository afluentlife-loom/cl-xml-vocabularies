<?xml version="1.0" encoding="UTF-8"?>
<!-- xforms/xsl/normalize.xsl — the NORMALIZE pass of the XForms compiler (Q4;
     XL4, 2026-10-16): models, instances and binds as the compiled-form IR
     (xforms/xsl/compiled-form.rnc), every bind's nodeset resolved to paths
     in its evaluation context, every model item property expression with
     the references the depend pass reads off it.

     XForms 1.1 §7.2 sets the context: a bind's nodeset is evaluated with the
     root element of the model's default (first) instance as the context
     node, and a nested bind's with each node of its parent bind's nodeset;
     each computed expression is evaluated "for each node" of its bind's
     nodeset, so from the bind's own paths.

     Keys (design note §4.4): an NCName minted from the bind's id, else its
     nodeset's last step's local name, else `bind'; unique in the form, a
     later bind of the same minted name suffixed -2, -3 … in document order,
     an id never suffixed. Generated code derives its names from them, so a
     key changes only when the form does. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:map="http://www.w3.org/2005/xpath-functions/map"
    xmlns:xf="http://www.w3.org/2002/xforms"
    xmlns:xfc="urn:cl-xml-vocabularies:xforms-compiler"
    exclude-result-prefixes="#all">

  <!-- The model item properties whose value is an expression (XForms 1.1
       §6.1; p3ptype is outside the first slice, type is not an expression). -->
  <xsl:variable name="xfc:computed-mips" as="xs:string+"
                select="('calculate', 'relevant', 'readonly', 'required', 'constraint')"/>

  <!-- An element's binding expression as written: nodeset, or ref (a bind's
       XForms 2.0 spelling, accepted; a control's Single-Node Binding, XForms
       1.1 §3.2.3); "" when it has neither. -->
  <xsl:function name="xfc:bind-expression" as="xs:string">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="string(($e/@nodeset, $e/@ref)[1])"/>
  </xsl:function>

  <!-- THE KEY CANDIDATE of a bind or a UI element: its id, else its binding
       expression's last step's local name, else the id its bind attribute
       names, else its own local name (`bind' for a bind, the kind for a
       control). -->
  <xsl:function name="xfc:key-candidate" as="xs:string">
    <xsl:param name="e" as="element()"/>
    <xsl:variable name="last" select="(tokenize(replace(xfc:bind-expression($e), '\[[^\]]*\]', ''), '/')
                                       [normalize-space()])[last()]"/>
    <!-- the step's local name: an attribute's @ and any prefix dropped -->
    <xsl:variable name="local" select="normalize-space(replace(replace(string($last), '^@', ''), '^.*:', ''))"/>
    <xsl:sequence select="if ($e/@id) then string($e/@id)
                          else if (matches($local, '^[A-Za-z_][A-Za-z0-9_.\-]*$')) then $local
                          else if ($e/@bind) then string($e/@bind)
                          else local-name($e)"/>
  </xsl:function>

  <!-- THE KEY OWNER: generate-id of each of ELEMENTS to its key, unique
       among them — the binds are one key space, the UI elements another
       (X4a, 2026-10-16: generalized from the binds' own minting, unchanged
       for them). -->
  <xsl:function name="xfc:keys" as="map(*)">
    <xsl:param name="elements" as="element()*"/>
    <xsl:map>
      <xsl:for-each select="$elements">
        <xsl:variable name="e" select="."/>
        <xsl:variable name="c" select="xfc:key-candidate($e)"/>
        <xsl:variable name="before" select="count($elements[not(@id)][. &lt;&lt; $e][xfc:key-candidate(.) eq $c])"/>
        <xsl:variable name="taken" select="if (exists($elements[@id = $c])) then 1 else 0"/>
        <xsl:map-entry key="generate-id($e)"
                       select="if ($e/@id or $before + $taken eq 0) then $c
                               else concat($c, '-', $before + $taken + 1)"/>
      </xsl:for-each>
    </xsl:map>
  </xsl:function>

  <!-- generate-id of each bind to its key -->
  <xsl:function name="xfc:bind-keys" as="map(*)">
    <xsl:param name="form" as="node()"/>
    <xsl:sequence select="xfc:keys($form//xf:bind)"/>
  </xsl:function>

  <!-- A model's instances: key (id, else instance-N), the path of the root
       element, the default the first. -->
  <xsl:function name="xfc:instance-table" as="element(instance)*">
    <xsl:param name="model" as="element(xf:model)"/>
    <xsl:for-each select="$model/xf:instance">
      <xsl:variable name="key" select="string((@id, concat('instance-', position()))[1])"/>
      <xsl:variable name="root" select="*[1]"/>
      <instance key="{$key}">
        <xsl:if test="@id"><xsl:attribute name="id" select="@id"/></xsl:if>
        <xsl:attribute name="root"
                       select="if ($root) then concat($key, '#/Q{', namespace-uri($root), '}', local-name($root))
                               else concat($key, '#')"/>
        <xsl:if test="position() eq 1"><xsl:attribute name="default" select="'true'"/></xsl:if>
      </instance>
    </xsl:for-each>
  </xsl:function>

  <!-- A model's key: its id, else model-N in document order — the one
       owner, read by normalize and by an event listener whose observer is a
       model (X4c, 2026-10-16). -->
  <xsl:function name="xfc:model-key" as="xs:string">
    <xsl:param name="m" as="element(xf:model)"/>
    <xsl:sequence select="string(($m/@id, concat('model-', count($m/preceding::xf:model) + 1))[1])"/>
  </xsl:function>

  <xsl:template match="xf:model" mode="xfc:normalize">
    <xsl:param name="keys" as="map(*)"/>
    <xsl:variable name="instances" select="xfc:instance-table(.)"/>
    <model key="{xfc:model-key(.)}">
      <xsl:if test="@id"><xsl:attribute name="id" select="@id"/></xsl:if>
      <!-- held to an XML Schema (XForms 1.1 §3.3.1: its schema attribute's
           links, or an inline xs:schema child): its nodes' validity is then
           one of three, pending as distinct from invalid, so a target binds
           every control's validity (form partial validation, intel-fe E1,
           2026-10-22) -->
      <xsl:if test="normalize-space(@schema) or *[local-name() = 'schema'][namespace-uri() = 'http://www.w3.org/2001/XMLSchema']">
        <xsl:attribute name="schema" select="'true'"/>
      </xsl:if>
      <xsl:sequence select="$instances"/>
      <xsl:apply-templates select="xf:bind" mode="xfc:normalize">
        <xsl:with-param name="keys" select="$keys"/>
        <xsl:with-param name="instances" select="$instances"/>
        <xsl:with-param name="ctx" select="string($instances[@default = 'true']/@root)"/>
        <xsl:with-param name="context-key" select="''"/>
      </xsl:apply-templates>
    </model>
  </xsl:template>

  <xsl:template match="xf:bind" mode="xfc:normalize">
    <xsl:param name="keys" as="map(*)"/>
    <xsl:param name="instances" as="element()*"/>
    <xsl:param name="ctx" as="xs:string*"/>
    <xsl:param name="context-key" as="xs:string"/>
    <xsl:variable name="bind" select="."/>
    <xsl:variable name="key" select="$keys(generate-id(.))"/>
    <xsl:variable name="paths" select="xfc:select-paths(xfc:bind-expression(.), ., $ctx, $instances)"/>
    <bind key="{$key}" nodeset="{xfc:bind-expression(.)}" lens="{xfc:lens(.)}">
      <xsl:if test="@id"><xsl:attribute name="id" select="@id"/></xsl:if>
      <xsl:if test="$context-key ne ''"><xsl:attribute name="context" select="$context-key"/></xsl:if>
      <!-- the type as an EQName: the IR keeps no prefix bindings of the
           form's, so a QName would lose its meaning in it -->
      <xsl:if test="@type">
        <xsl:variable name="t" select="resolve-QName(string(@type), .)"/>
        <xsl:attribute name="type" select="concat('Q{', namespace-uri-from-QName($t), '}', local-name-from-QName($t))"/>
      </xsl:if>
      <xsl:if test="$paths = '?'"><xsl:attribute name="dynamic" select="'true'"/></xsl:if>
      <xsl:for-each select="$paths[. ne '?']"><path p="{.}"/></xsl:for-each>
      <xsl:for-each select="$xfc:computed-mips">
        <xsl:variable name="aspect" select="."/>
        <xsl:variable name="expr" select="$bind/@*[local-name() eq $aspect and namespace-uri() eq '']"/>
        <xsl:if test="$expr">
          <xsl:variable name="refs" select="xfc:depend(string($expr), $bind, $paths[. ne '?'], $instances)"/>
          <mip aspect="{$aspect}" expr="{$expr}">
            <xsl:if test="$refs/self::dynamic or $paths = '?'"><xsl:attribute name="dynamic" select="'true'"/></xsl:if>
            <xsl:sequence select="$refs"/>
          </mip>
        </xsl:if>
      </xsl:for-each>
      <xsl:apply-templates select="xf:bind" mode="xfc:normalize">
        <xsl:with-param name="keys" select="$keys"/>
        <xsl:with-param name="instances" select="$instances"/>
        <xsl:with-param name="ctx" select="$paths[. ne '?']"/>
        <xsl:with-param name="context-key" select="$key"/>
      </xsl:apply-templates>
    </bind>
  </xsl:template>

</xsl:stylesheet>
