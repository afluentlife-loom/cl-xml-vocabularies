<?xml version="1.0" encoding="UTF-8"?>
<!-- xforms/xsl/binding.xsl — THE BINDING of every XForms element outside
     the model that can carry one (Q4 continued, X4a, 2026-10-16): a form
     control's, a support element's (label, help, hint, alert, value, copy,
     filename, mediatype), an itemset's — the one owner of XForms 1.1 §7.2's
     in-scope evaluation context and of XForms 1.1 §3.2.3 / §3.2.4's binding
     attributes, so no element kind resolves a ref, a bind or a model of its
     own.

     An IN-SCOPE CONTEXT is a map:
       model  the key of the model whose instance holds the context node
       paths  the context node's paths (`?' where unresolved)
       from   the key of the nearest ancestor BOUND element that set it, or
              "" (the outermost context, or a model attribute's move)
     XForms 1.1 §7.2: an outermost binding element's context node is the
     document element of the default instance of the default model; a
     non-outermost one's is the node its nearest ancestor binding element's
     binding selects, or that element's own in-scope context when it is not
     bound ("scoped resolution"); a model attribute naming another model
     moves the context node to that model's default instance's document
     element.

     A BINDING is a map {bound, model, paths, ref?, bind?}: by bind, the
     named bind's paths ("When bind is used, the node is determined by the
     referenced bind"); by ref / nodeset, the expression's paths from the
     in-scope context; unbound, the in-scope model alone.

     The static checks are XForms 1.1 §3.2.3's: "It is an exception (4.5.1
     The xforms-binding-exception Event) if the XForms Processor encounters
     a model attribute IDREF value that refers to an ID not on a model
     element, or a bind attribute IDREF value that refers to an ID not on a
     bind element" — raised here as err:xforms-binding-exception, a QName in
     the XForms namespace, as the version door raises its own. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:map="http://www.w3.org/2005/xpath-functions/map"
    xmlns:xf="http://www.w3.org/2002/xforms"
    xmlns:xfc="urn:cl-xml-vocabularies:xforms-compiler"
    exclude-result-prefixes="#all">

  <!-- XForms 1.1 §4.5.1 The xforms-binding-exception Event: "Default
       Action: Fatal error (halts processing)". -->
  <xsl:function name="xfc:binding-exception">
    <xsl:param name="e" as="element()"/>
    <xsl:param name="why" as="xs:string"/>
    <xsl:sequence select="error(QName('http://www.w3.org/2002/xforms', 'xforms-binding-exception'),
                                concat(name($e), ': ', $why, ' (XForms 1.1 §3.2.3, XForms 1.1 §4.5.1)'))"/>
  </xsl:function>

  <!-- The in-scope context of an outermost binding element in MODEL: its
       default instance's document element (XForms 1.1 §7.2); no node for a
       model with no instance. -->
  <xsl:function name="xfc:outermost-context" as="map(*)">
    <xsl:param name="model" as="element(model)"/>
    <xsl:sequence select="map{'model': string($model/@key),
                              'paths': $model/instance[@default = 'true']/@root ! string(),
                              'from': ''}"/>
  </xsl:function>

  <!-- E's in-scope context, from CTX, the context it inherits: a model
       attribute naming another model moves it (XForms 1.1 §7.2); one naming
       no model is the binding exception, a bind attribute present or not
       (the IDREF is encountered either way; only its meaning is void). -->
  <xsl:function name="xfc:in-scope" as="map(*)">
    <xsl:param name="e" as="element()"/>
    <xsl:param name="ctx" as="map(*)"/>
    <xsl:param name="models" as="element(model)*"/>
    <xsl:variable name="m" select="$models[@id = $e/@model]"/>
    <xsl:sequence select="if (not($e/@model)) then $ctx
                          else if (empty($m))
                          then xfc:binding-exception($e, concat('model=&quot;', $e/@model, '&quot; names no model element'))
                          else if ($e/@bind or $m/@key eq $ctx?model) then $ctx
                          else xfc:outermost-context($m)"/>
  </xsl:function>

  <!-- E's binding in its in-scope context CTX (see the header). -->
  <xsl:function name="xfc:binding" as="map(*)">
    <xsl:param name="e" as="element()"/>
    <xsl:param name="ctx" as="map(*)"/>
    <xsl:param name="models" as="element(model)*"/>
    <xsl:variable name="expr" select="xfc:bind-expression($e)"/>
    <xsl:choose>
      <xsl:when test="$e/@bind">
        <xsl:variable name="b" select="$models//bind[@id = $e/@bind]"/>
        <xsl:sequence select="if (empty($b))
                              then xfc:binding-exception($e, concat('bind=&quot;', $e/@bind, '&quot; names no bind element'))
                              else map{'bound': true(),
                                       'model': string($b/ancestor::model/@key),
                                       'paths': if ($b/@dynamic = 'true') then '?' else $b/path/@p ! string(),
                                       'bind': string($b/@key)}"/>
      </xsl:when>
      <xsl:when test="$expr ne ''">
        <xsl:sequence select="map{'bound': true(),
                                  'model': $ctx?model,
                                  'paths': xfc:select-paths($expr, $e, $ctx?paths, $models[@key = $ctx?model]/instance),
                                  'ref': $expr}"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:sequence select="map{'bound': false(), 'model': $ctx?model}"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:function>

  <!-- The context E's children inherit: its binding's, from E (KEY), when
       it is bound; else its own in-scope context CTX. -->
  <xsl:function name="xfc:inner-context" as="map(*)">
    <xsl:param name="b" as="map(*)"/>
    <xsl:param name="ctx" as="map(*)"/>
    <xsl:param name="key" as="xs:string"/>
    <xsl:sequence select="if ($b?bound) then map{'model': $b?model, 'paths': $b?paths, 'from': $key} else $ctx"/>
  </xsl:function>

  <!-- A binding B as the IR writes it, in CTX: the attributes model, ref or
       bind, context (the key of the bound element whose node is the context
       node, for a ref), dynamic; then a path per resolved path. Nothing for
       an unbound element. -->
  <xsl:function name="xfc:binding-ir" as="node()*">
    <xsl:param name="b" as="map(*)"/>
    <xsl:param name="ctx" as="map(*)"/>
    <xsl:if test="$b?bound">
      <xsl:attribute name="model" select="$b?model"/>
      <xsl:if test="map:contains($b, 'ref')"><xsl:attribute name="ref" select="$b?ref"/></xsl:if>
      <xsl:if test="map:contains($b, 'bind')"><xsl:attribute name="bind" select="$b?bind"/></xsl:if>
      <xsl:if test="map:contains($b, 'ref') and $ctx?from ne ''">
        <xsl:attribute name="context" select="$ctx?from"/>
      </xsl:if>
      <xsl:if test="$b?paths = '?'"><xsl:attribute name="dynamic" select="'true'"/></xsl:if>
      <xsl:for-each select="$b?paths[. ne '?']"><path p="{.}"/></xsl:for-each>
    </xsl:if>
  </xsl:function>

  <!-- An XPath expression in a special attribute ATTR (output/@value,
       value/@value, …), evaluated in the in-scope context CTX: its
       references, as a bind's model item property carries them. -->
  <xsl:function name="xfc:expression" as="element(expression)">
    <xsl:param name="attr" as="attribute()"/>
    <xsl:param name="ctx" as="map(*)"/>
    <xsl:param name="models" as="element(model)*"/>
    <xsl:variable name="refs" select="xfc:depend(string($attr), $attr/.., $ctx?paths[. ne '?'], $models[@key = $ctx?model]/instance)"/>
    <expression attribute="{local-name($attr)}" expr="{$attr}">
      <xsl:if test="$refs/self::dynamic or $ctx?paths = '?'"><xsl:attribute name="dynamic" select="'true'"/></xsl:if>
      <xsl:sequence select="$refs"/>
    </expression>
  </xsl:function>

</xsl:stylesheet>
