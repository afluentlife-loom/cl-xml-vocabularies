<?xml version="1.0" encoding="UTF-8"?>
<!-- xforms/xsl/ui.xsl — the UI pass of the XForms compiler (Q4 continued;
     X4a, 2026-10-16): the form's user interface as the compiled-form IR's
     <ui>, in document order, every element's binding resolved by the one
     owner, binding.xsl.

     THE CORE FORM CONTROLS (XForms 1.1 §8.1.2 – §8.1.11): input, secret,
     textarea, output, upload, range, trigger, submit, select, select1, each
     a <control kind=…> with
       - its key (the key owner, normalize.xsl's xfc:keys, over the UI
         elements: a key space of their own);
       - its binding (binding.xsl);
       - the special attributes that change what it does: incremental, with
         its per-control default ("The default value for this attribute is
         false" for input, secret, textarea, upload and range; "true" for
         select and select1), selection ("Default is "closed""), mediatype,
         submission, and range's start / end / step; the presentation
         attributes are hints.xsl's (XD1);
       - its STATE, as references to the binds that decide it (XForms 1.1
         §8.1.1: a control renders its bound node's relevance, readonly,
         required and validity): <state aspect=… bind=…/> for each bind of
         the bound node's model whose node set may select the bound node — or,
         for relevant and readonly, an ancestor of it, which they inherit
         (inherited="true"). readonly's binds include those with a calculate:
         XForms 1.1 §6.1.2 "Default Value: false(), unless a calculate is
         specified for the value property, then true()". valid's are those
         with a type, a constraint or required: XForms 1.1 §13 "An instance
         data node is valid if and only if the constraint model item property
         is true, the value is non-empty if the required model item property
         is true, and the node satisfies all applicable XML Schema
         definitions (including those associated byt the type model item
         property …)";
       - output's value expression, when it is not bound (XForms 1.1 §8.1.5:
         "If binding attributes are present to select a node, this attribute
         has no effect. The evaluation context is the same as would be applied
         to the evaluation of the single node binding").
     THE SUPPORT ELEMENTS (XForms 1.1 §8.2, §8.3, §9.3.6, §9.3.7, §8.1.6.1,
     §8.1.6.2): label, help, hint, alert, filename, mediatype, value and copy
     with their binding, else value's @value expression or the inline text
     ("the order of precedence is: single node binding attributes, inline
     text"; value: binding, then @value, then content); choices and item as
     they nest; itemset with its Node-Set Binding, the context of its label,
     value and copy (XForms 1.1 §9.3.6: "the in-scope evaluation context …
     is based on the node for which the item was generated").

     THE CONTAINERS (X4b, 2026-10-16; XForms 1.1 §9): group, switch and case,
     repeat — and itemset — through the same keyed-element template, a
     repeat's and an itemset's content as a <template for=KEY>, nesting as
     the form nests. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:map="http://www.w3.org/2005/xpath-functions/map"
    xmlns:xf="http://www.w3.org/2002/xforms"
    xmlns:xfc="urn:cl-xml-vocabularies:xforms-compiler"
    xmlns:svg="http://www.w3.org/2000/svg"
    exclude-result-prefixes="#all">

  <xsl:mode name="xfc:ui" on-no-match="shallow-skip"/>

  <xsl:variable name="xfc:control-kinds" as="xs:string+"
                select="('input', 'secret', 'textarea', 'output', 'upload', 'range',
                         'trigger', 'submit', 'select', 'select1')"/>

  <!-- The UI elements that carry a key. -->
  <xsl:function name="xfc:ui-keyed" as="element()*">
    <xsl:param name="form" as="node()"/>
    <!-- a model holds controls only inside its actions' messages; a toggle's
         case child names a case, it is none (X4c) -->
    <xsl:sequence select="$form//xf:*[local-name() = ($xfc:control-kinds, 'itemset', 'group', 'switch', 'case', 'repeat')]
                                    [not(parent::xf:toggle)]"/>
  </xsl:function>

  <!-- The binds that decide ASPECT of a node (see the header). -->
  <xsl:function name="xfc:decides" as="xs:boolean">
    <xsl:param name="aspect" as="xs:string"/>
    <xsl:param name="bind" as="element(bind)"/>
    <xsl:sequence select="if ($aspect eq 'readonly') then exists($bind/mip[@aspect = ('readonly', 'calculate')])
                          else if ($aspect eq 'valid') then exists($bind/@type | $bind/mip[@aspect = ('constraint', 'required')])
                          else exists($bind/mip[@aspect = $aspect])"/>
  </xsl:function>

  <!-- A bound element's state: the binds deciding each aspect of its node
       (see the header). An unresolved side may select anything, so it is
       decided by every bind of the aspect. -->
  <xsl:function name="xfc:states" as="element(state)*">
    <xsl:param name="b" as="map(*)"/>
    <xsl:param name="models" as="element(model)*"/>
    <xsl:if test="$b?bound">
      <xsl:variable name="mine" select="$b?paths"/>
      <xsl:variable name="binds" select="$models[@key = $b?model]//bind"/>
      <xsl:for-each select="('relevant', 'readonly', 'required', 'valid')">
        <xsl:variable name="aspect" select="."/>
        <xsl:for-each select="$binds[xfc:decides($aspect, .)]">
          <xsl:variable name="self" select="@dynamic = 'true' or $mine = '?'
                                            or (some $p in path/@p, $q in $mine satisfies xfc:overlap($p, $q))"/>
          <xsl:variable name="ancestor" select="$aspect = ('relevant', 'readonly')
                                                and (some $p in path/@p, $q in $mine[. ne '?']
                                                     satisfies xfc:overlap-ancestor($p, $q))"/>
          <xsl:if test="$self or $ancestor">
            <state aspect="{$aspect}" bind="{@key}">
              <xsl:if test="not($self)"><xsl:attribute name="inherited" select="'true'"/></xsl:if>
            </state>
          </xsl:if>
        </xsl:for-each>
      </xsl:for-each>
    </xsl:if>
  </xsl:function>

  <!-- A keyed UI element's special attributes, their defaults filled in:
       a control's, a case's selected state, a repeat's startindex and
       number. -->
  <xsl:function name="xfc:control-attributes" as="attribute()*">
    <xsl:param name="c" as="element()"/>
    <xsl:variable name="kind" select="local-name($c)"/>
    <xsl:if test="$kind = ('input', 'secret', 'textarea', 'upload', 'range', 'select', 'select1')">
      <xsl:attribute name="incremental"
                     select="if ($c/@incremental) then normalize-space($c/@incremental)
                             else if ($kind = ('select', 'select1')) then 'true' else 'false'"/>
    </xsl:if>
    <xsl:if test="$kind = ('select', 'select1')">
      <xsl:attribute name="selection" select="($c/@selection/normalize-space(), 'closed')[1]"/>
    </xsl:if>
    <xsl:if test="$kind = ('output', 'upload') and $c/@mediatype">
      <xsl:attribute name="mediatype" select="$c/@mediatype"/>
    </xsl:if>
    <xsl:if test="$kind eq 'submit' and $c/@submission">
      <xsl:attribute name="submission" select="$c/@submission"/>
    </xsl:if>
    <xsl:if test="$kind eq 'range'">
      <xsl:sequence select="$c/(@start | @end | @step)"/>
    </xsl:if>
    <!-- XForms 1.1 §9.2.2: "The default value is "false". If multiple cases
         within a switch are marked as selected="true", the first selected
         case remains and all others are deselected. If none are selected,
         the first becomes selected." -->
    <xsl:if test="$kind eq 'case'">
      <xsl:attribute name="selected"
                     select="$c is ($c/../xf:case[normalize-space(@selected) = ('true', '1')], $c/../xf:case)[1]"/>
    </xsl:if>
    <!-- XForms 1.1 §9.3.1: startindex "The default value is 1"; number a
         hint, as written -->
    <xsl:if test="$kind eq 'repeat'">
      <xsl:attribute name="startindex" select="($c/@startindex/normalize-space(), '1')[1]"/>
      <xsl:sequence select="$c/@number"/>
    </xsl:if>
  </xsl:function>

  <!-- The host language's markup is walked through; an XForms element this
       pass does not read is skipped WITH its content, so nothing in it is
       read out of its context (the model; the containers and actions until
       their slices read them). -->
  <xsl:template match="xf:*" mode="xfc:ui" priority="-1"/>

  <!-- The elements a support element belongs to: one under anything else
       labels nothing this pass reads, and is skipped. A case's label is
       kept (2026-10-26, R6 of internal record of 2026-10-26): XForms 1.1 §9.2.2 gives a case no
       content of its own beyond a group's behaviour, and a group's begins
       with its label; a renderer showing a switch as navigation titles the
       case's scene with it. -->
  <xsl:variable name="xfc:support-parents" as="xs:string+"
                select="($xfc:control-kinds, 'item', 'choices', 'itemset', 'group', 'switch', 'case', 'repeat')"/>

  <xsl:template match="xf:label | xf:help | xf:hint | xf:alert | xf:filename | xf:mediatype | xf:value | xf:copy"
                mode="xfc:ui" priority="1">
    <xsl:if test="parent::xf:*[local-name() = $xfc:support-parents]">
      <xsl:next-match/>
    </xsl:if>
  </xsl:template>

  <!-- THE KEYED UI ELEMENT, the one shape a control, a container and an
       itemset share: NAME with its key (and a control's kind), id, special
       attributes, binding, state, an output's value expression, then its
       content in the context its binding sets — wrapped, when TEMPLATED, in
       <template for=KEY>: a repeat's or an itemset's content, generated
       once per node of the node set (XForms 1.1 §9.3.3: "For each node of
       the repeat collection, a repeat item is defined to be the aggregation
       of the node, its position, the size of the repeat collection, and a
       repeat object"; XForms 1.1 §9.3.6: "For each node of the Node Set
       Binding, an associated item element is created"). The template is
       the reusable fragment; its context node is each node of the element's
       paths, which its content names by context=KEY. -->
  <xsl:template name="xfc:ui-element">
    <xsl:param name="ctx" as="map(*)" tunnel="yes"/>
    <xsl:param name="models" as="element(model)*" tunnel="yes"/>
    <xsl:param name="keys" as="map(*)" tunnel="yes"/>
    <xsl:param name="name" as="xs:string"/>
    <xsl:param name="templated" as="xs:boolean" select="false()"/>
    <xsl:variable name="in-scope" select="xfc:in-scope(., $ctx, $models)"/>
    <xsl:variable name="b" select="xfc:binding(., $in-scope, $models)"/>
    <xsl:variable name="key" select="$keys(generate-id(.))"/>
    <xsl:element name="{$name}">
      <xsl:attribute name="key" select="$key"/>
      <xsl:if test="$name eq 'control'"><xsl:attribute name="kind" select="local-name()"/></xsl:if>
      <xsl:if test="@id"><xsl:attribute name="id" select="@id"/></xsl:if>
      <xsl:sequence select="xfc:control-attributes(.)"/>
      <xsl:sequence select="xfc:binding-ir($b, $in-scope)"/>
      <xsl:if test="$name ne 'itemset'"><xsl:sequence select="xfc:states($b, $models)"/></xsl:if>
      <!-- XML Events attributes attached to the observer element (XML Events
           1.0 §3.2), X4c -->
      <xsl:sequence select="xfc:listen(., $keys)"/>
      <xsl:if test="self::xf:output and @value and not($b?bound)">
        <xsl:sequence select="xfc:expression(@value, $in-scope, $models)"/>
      </xsl:if>
      <!-- presentation hints, by the one seam (hints.xsl, XD1) -->
      <xsl:sequence select="xfc:hints(.)"/>
      <xsl:choose>
        <xsl:when test="$templated">
          <template for="{$key}">
            <xsl:apply-templates select="node()" mode="xfc:ui">
              <xsl:with-param name="ctx" tunnel="yes" select="xfc:inner-context($b, $in-scope, $key)"/>
            </xsl:apply-templates>
          </template>
        </xsl:when>
        <xsl:otherwise>
          <xsl:apply-templates select="node()" mode="xfc:ui">
            <xsl:with-param name="ctx" tunnel="yes" select="xfc:inner-context($b, $in-scope, $key)"/>
          </xsl:apply-templates>
        </xsl:otherwise>
      </xsl:choose>
    </xsl:element>
  </xsl:template>

  <!-- A core form control. -->
  <xsl:template match="xf:*[local-name() = $xfc:control-kinds]" mode="xfc:ui">
    <xsl:call-template name="xfc:ui-element"><xsl:with-param name="name" select="'control'"/></xsl:call-template>
  </xsl:template>

  <!-- The containers (XForms 1.1 §9.1.1, §9.2.1, §9.2.2): group and switch
       with an author-optional Single-Node Binding, case with none. A
       control's relevance is its own state AND its containers', read off
       the IR's nesting: XForms 1.1 §8.1.1 makes it non-relevant when "the
       form control is contained by a non-relevant switch or group (which
       includes a non-relevant repeat item), or the form control is
       contained by a non-selected case element of a switch". -->
  <xsl:template match="xf:group | xf:switch | xf:case" mode="xfc:ui">
    <xsl:call-template name="xfc:ui-element"><xsl:with-param name="name" select="local-name()"/></xsl:call-template>
  </xsl:template>

  <!-- repeat (XForms 1.1 §9.3.1): a Node-Set Binding and its template. A
       repeat in a template is a nested repeat (XForms 1.1 §9.3.2), and its
       context is the outer template's node: nesting, nothing more. -->
  <xsl:template match="xf:repeat" mode="xfc:ui">
    <xsl:call-template name="xfc:ui-element">
      <xsl:with-param name="name" select="'repeat'"/>
      <xsl:with-param name="templated" select="true()"/>
    </xsl:call-template>
  </xsl:template>

  <!-- A support element with an author-optional Single-Node Binding. -->
  <xsl:template match="xf:label | xf:help | xf:hint | xf:alert | xf:filename | xf:mediatype | xf:value | xf:copy"
                mode="xfc:ui">
    <xsl:param name="ctx" as="map(*)" tunnel="yes"/>
    <xsl:param name="models" as="element(model)*" tunnel="yes"/>
    <xsl:variable name="in-scope" select="xfc:in-scope(., $ctx, $models)"/>
    <xsl:variable name="b" select="xfc:binding(., $in-scope, $models)"/>
    <xsl:variable name="text" select="normalize-space(string-join(text(), ''))"/>
    <xsl:element name="{local-name()}">
      <xsl:sequence select="xfc:binding-ir($b, $in-scope)"/>
      <xsl:choose>
        <xsl:when test="$b?bound"/>
        <xsl:when test="@value and (self::xf:value or self::xf:mediatype)">
          <xsl:sequence select="xfc:expression(@value, $in-scope, $models)"/>
        </xsl:when>
        <xsl:when test="$text ne ''"><xsl:attribute name="text" select="$text"/></xsl:when>
      </xsl:choose>
      <xsl:apply-templates select="*" mode="xfc:inline">
        <xsl:with-param name="ctx" tunnel="yes" select="xfc:inner-context($b, $in-scope, '')"/>
      </xsl:apply-templates>
    </xsl:element>
  </xsl:template>

  <!-- A support element's content: XForms 1.1 §8.1's content sets, "UI
       Content (output)*" — "A host language may add markup to the UI Content
       set". The host's markup is walked through, an output read, any other
       XForms element skipped with its content (X4b, 2026-10-16: measured on
       the test suite's 7.8.4.d, a group inside a label). -->
  <xsl:mode name="xfc:inline" on-no-match="shallow-skip"/>
  <xsl:template match="xf:*" mode="xfc:inline" priority="-1"/>
  <xsl:template match="xf:output" mode="xfc:inline">
    <xsl:apply-templates select="." mode="xfc:ui"/>
  </xsl:template>

  <!-- The selection controls' static choices (XForms 1.1 §8.3.1, §8.3.2):
       no binding of their own. -->
  <xsl:template match="xf:choices | xf:item" mode="xfc:ui">
    <xsl:element name="{local-name()}">
      <xsl:apply-templates select="*" mode="xfc:ui"/>
    </xsl:element>
  </xsl:template>

  <!-- itemset: a Node-Set Binding and its template, the context of its
       label, value and copy (XForms 1.1 §9.3.6: "the in-scope evaluation
       context for these XForms Actions is based on the node for which the
       item was generated"; "As with the repeat element, the itemset template
       content … is made unavailable"). -->
  <xsl:template match="xf:itemset" mode="xfc:ui">
    <xsl:call-template name="xfc:ui-element">
      <xsl:with-param name="name" select="'itemset'"/>
      <xsl:with-param name="templated" select="true()"/>
    </xsl:call-template>
  </xsl:template>

  <!-- SVG-HOSTED FORMS (internal record of 2026-11-14; David, 2026-11-14: "compiler splits
       it"). XForms 1.1's abstract names SVG as a host; XForms 2.0's
       attribute value templates bind a host attribute to the model. The split
       keeps XE2: an SVG attribute holding an AVT reads the model, so it is
       truth-derived and comes into the IR as a HOST BINDING — its parts in
       order, each expression with its references (xfc:expression's, so
       depend.xsl reads them like every other expression), in the in-scope
       context of where it stands (a repeat template's item). Everything
       static — the elements, their other attributes, text — is substrate:
       scene-substrate.xsl writes it to the default scene substrate, never to
       the IR. A host binding's key is hN, N the element's place among the
       form's SVG elements holding an AVT, in document order: a key space of
       its own, so no XForms element's key moves. The walk goes on into the
       element's content, as it always has for host markup. -->
  <xsl:variable name="xfc:avt-regex" as="xs:string" select="'\{\{|\}\}|\{([^{}]*)\}'"/>

  <xsl:function name="xfc:avt-attributes" as="attribute()*">
    <xsl:param name="e" as="element()"/>
    <!-- a plain attribute (no namespace: SVG's own) holding an AVT; a
         doubled brace alone is an escape, not an AVT -->
    <xsl:sequence select="$e/@*[namespace-uri() eq ''][matches(replace(., '\{\{|\}\}', ''), '\{')]"/>
  </xsl:function>

  <xsl:function name="xfc:host-key" as="xs:string">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="concat('h', count(($e/preceding::svg:* | $e/ancestor::svg:*)[exists(xfc:avt-attributes(.))]) + 1)"/>
  </xsl:function>

  <xsl:template match="svg:*" mode="xfc:ui">
    <xsl:param name="ctx" as="map(*)" tunnel="yes"/>
    <xsl:param name="models" as="element(model)*" tunnel="yes"/>
    <xsl:variable name="avts" select="xfc:avt-attributes(.)"/>
    <xsl:if test="exists($avts)">
      <xsl:variable name="in-scope" select="xfc:in-scope(., $ctx, $models)"/>
      <host key="{xfc:host-key(.)}" element="{local-name()}">
        <xsl:for-each select="$avts">
          <xsl:variable name="attr" select="."/>
          <avt name="{local-name()}">
            <xsl:analyze-string select="string(.)" regex="{$xfc:avt-regex}">
              <xsl:matching-substring>
                <xsl:choose>
                  <xsl:when test=". eq '{{'"><literal text="{{"/></xsl:when>
                  <xsl:when test=". eq '}}'"><literal text="}}"/></xsl:when>
                  <xsl:otherwise>
                    <!-- built as xfc:expression builds one, with the host
                         element as depend.xsl's scope for prefixes -->
                    <xsl:sequence select="xfc:avt-expression(regex-group(1), $attr/.., $in-scope, $models)"/>
                  </xsl:otherwise>
                </xsl:choose>
              </xsl:matching-substring>
              <xsl:non-matching-substring><literal text="{.}"/></xsl:non-matching-substring>
            </xsl:analyze-string>
          </avt>
        </xsl:for-each>
      </host>
    </xsl:if>
    <xsl:apply-templates select="node()" mode="xfc:ui"/>
  </xsl:template>

  <!-- An AVT's expression part, as xfc:expression builds one: its text, its
       references read by depend.xsl with SCOPE (the host element) for its
       namespaces, dynamic when unresolved. -->
  <xsl:function name="xfc:avt-expression" as="element(expression)">
    <xsl:param name="text" as="xs:string"/>
    <xsl:param name="scope" as="element()"/>
    <xsl:param name="ctx" as="map(*)"/>
    <xsl:param name="models" as="element(model)*"/>
    <xsl:variable name="refs" select="xfc:depend($text, $scope, $ctx?paths[. ne '?'], $models[@key = $ctx?model]/instance)"/>
    <expression attribute="avt" expr="{$text}">
      <xsl:if test="$refs/self::dynamic or $ctx?paths = '?'"><xsl:attribute name="dynamic" select="'true'"/></xsl:if>
      <xsl:sequence select="$refs"/>
    </expression>
  </xsl:function>

</xsl:stylesheet>
