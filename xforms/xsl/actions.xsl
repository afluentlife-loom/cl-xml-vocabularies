<?xml version="1.0" encoding="UTF-8"?>
<!-- xforms/xsl/actions.xsl — ACTIONS AND EVENTS in the compiled-form IR (Q4
     continued, X4c, 2026-10-16): every XForms action (XForms 1.1 §10) as an
     <action kind=…> with its binding (binding.xsl), its XML Events listener,
     its expressions with their references, and — the point of reading them
     as data — what it WRITES in the instance and which binds that write can
     DIRTY (graph.xsl's xfc:dirties), so the dependency pass can say what a
     handler may set off.

     THE LISTENER (XML Events 1.0, W3C Recommendation 14 October 2003,
     https://www.w3.org/TR/2003/REC-xml-events-20031014/ — XForms 1.1 §10:
     "All elements defined in this chapter explicitly allow global attributes
     from the XML Events namespace, and apply the processing defined in that
     specification"): <listen event observer target? handler? phase propagate
     default-action>, from the ev: attributes of the element they are on.
       XML Events 1.0 §3.1: "If this attribute is not present, the observer is
       the element that the event attribute is on" — §3.2: "If the observer
       attribute is omitted (but not the handler attribute), then the element
       that the other attributes are attached to is the observer element";
       §3.3: "If the observer attribute is also omitted, then the parent of
       the handler element is the observer element".
       §3.1: "The default behavior is phase="default"", "The default behavior
       is propagate="continue"", "The default value is
       defaultAction="perform"".
     The observer is written as a key — a UI element's, or a model's — or,
     for the host's markup, as the element's name (observer-host).

     THE CONTEXTS (XForms 1.1 §7.2: "The in-scope evaluation context of an
     element that is not a binding element is the same as if the element were
     a binding element"):
       - every action's in-scope context, from where it is written: in a
         model, the model's default instance (an outermost element "contained
         by a model"); in the UI, the element it is in;
       - insert and delete: the context attribute amends it first — XForms 1.1
         §10.3 "The result of the XPath expression is used to override the
         in-scope evaluation context … this attribute affects the subsequent
         evaluation of many other attributes that can appear on insert,
         including if, while, nodeset and origin"; at is evaluated "using the
         Node Set Binding node-set";
       - setvalue's value: XForms 1.1 §10.2 "The evaluation context for this
         XPath expression is the result from the Single Node Binding";
       - setindex's index: XForms 1.1 §10.5 "determined in the same manner as
         the evaluation context for a Single-Node Binding";
       - if and while: XForms 1.1 §10.17 / §10.18 "evaluated using the
         in-scope evaluation context before the action is executed" (for
         insert and delete, after context: "the attribute context is
         evaluated before the if attribute");
       - the child elements' value (toggle's case, setfocus's control,
         dispatch's name / targetid / delay, load's resource): "using the
         in-scope evaluation context".

     THE WRITES: setvalue its bound node (a value); insert and delete their
     Node Set Binding's nodes (a structure: nodes created or destroyed), or,
     without one, insert the context node's content and delete the context
     node; setindex the repeat index node (XForms 1.1 §7.3: index() "is
     considered to reference the repeat index instance node"). The deferred
     update flags each sets are its section's own Note (flags).

     IDREFs (case, control, repeat, targetid, submission, an observer) that
     name nothing are no exception for these actions — XForms 1.1 §4.7: "If
     there is a null search result for the target object and the source
     object is an XForms action such as dispatch, send, setfocus, setindex or
     toggle, then the action is terminated with no effect" — so an <idref>
     carries a key only when it resolves; a model or bind attribute naming
     nothing is the binding exception, by the binding owner. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:map="http://www.w3.org/2005/xpath-functions/map"
    xmlns:xf="http://www.w3.org/2002/xforms"
    xmlns:ev="http://www.w3.org/2001/xml-events"
    xmlns:xfc="urn:cl-xml-vocabularies:xforms-compiler"
    xmlns:s="http://afluentlife.com/ns/ui-scene"
    exclude-result-prefixes="#all">

  <!-- XForms 1.1 §10's content set "Action" -->
  <xsl:variable name="xfc:action-kinds" as="xs:string+"
                select="('action', 'setvalue', 'insert', 'delete', 'setindex', 'toggle', 'setfocus',
                         'dispatch', 'rebuild', 'recalculate', 'revalidate', 'refresh', 'reset',
                         'load', 'send', 'message')"/>

  <!-- The deferred update flags an action sets, its section's Note:
       XForms 1.1 §10.2 setvalue "setting the deferred update flags for
       recalculate, revalidate and refresh"; XForms 1.1 §10.3 / §10.4 insert
       and delete "for rebuild, recalculate, revalidate and refresh"; XForms
       1.1 §10.5 setindex "by setting the deferred update flags for
       recalculate, revalidate and refresh". -->
  <xsl:function name="xfc:update-flags" as="xs:string">
    <xsl:param name="kind" as="xs:string"/>
    <xsl:sequence select="if ($kind = ('setvalue', 'setindex')) then 'recalculate revalidate refresh'
                          else if ($kind = ('insert', 'delete')) then 'rebuild recalculate revalidate refresh'
                          else ''"/>
  </xsl:function>

  <!-- Does the action perform the deferred update before its own work?
       XForms 1.1 §10.5 setindex, §10.6 toggle, §10.7 setfocus: "This XForms
       Action begins by invoking the deferred update behavior". -->
  <xsl:function name="xfc:update-first" as="xs:boolean">
    <xsl:param name="kind" as="xs:string"/>
    <xsl:sequence select="$kind = ('setindex', 'toggle', 'setfocus')"/>
  </xsl:function>

  <!-- The element of the form an IDREF names: id or xml:id. -->
  <xsl:function name="xfc:by-id" as="element()?">
    <xsl:param name="from" as="node()"/>
    <xsl:param name="id" as="xs:string"/>
    <xsl:sequence select="(root($from)//*[@id = $id or @xml:id = $id])[1]"/>
  </xsl:function>

  <!-- E as the IR names it, in an attribute NAME: a keyed UI element's key,
       a model's key; an XForms element with no key (an item, an action) as
       (NAME)-element with its local name — it is the IR element the listener
       is written in; else (NAME)-host with the host element's name. -->
  <xsl:function name="xfc:element-reference" as="attribute()">
    <xsl:param name="e" as="element()"/>
    <xsl:param name="keys" as="map(*)"/>
    <xsl:param name="name" as="xs:string"/>
    <xsl:sequence select="if (map:contains($keys, generate-id($e)))
                          then xfc:attribute($name, $keys(generate-id($e)))
                          else if ($e/self::xf:model) then xfc:attribute($name, xfc:model-key($e))
                          else if ($e/self::xf:*) then xfc:attribute(concat($name, '-element'), local-name($e))
                          else xfc:attribute(concat($name, '-host'), name($e))"/>
  </xsl:function>

  <xsl:function name="xfc:attribute" as="attribute()">
    <xsl:param name="name" as="xs:string"/>
    <xsl:param name="value" as="xs:string"/>
    <xsl:attribute name="{$name}" select="$value"/>
  </xsl:function>

  <!-- E's XML Events listener, when it carries ev:event (see the header). -->
  <xsl:function name="xfc:listen" as="element(listen)?">
    <xsl:param name="e" as="element()"/>
    <xsl:param name="keys" as="map(*)"/>
    <xsl:if test="$e/@ev:event">
      <xsl:variable name="observer" as="element()?"
                    select="if ($e/@ev:observer) then xfc:by-id($e, string($e/@ev:observer))
                            else if ($e/@ev:handler) then $e
                            else $e/.."/>
      <listen event="{normalize-space($e/@ev:event)}">
        <xsl:choose>
          <xsl:when test="exists($observer)"><xsl:sequence select="xfc:element-reference($observer, $keys, 'observer')"/></xsl:when>
          <xsl:otherwise><xsl:attribute name="observer-id" select="$e/@ev:observer"/></xsl:otherwise>
        </xsl:choose>
        <xsl:if test="$e/@ev:target"><xsl:attribute name="target" select="$e/@ev:target"/></xsl:if>
        <xsl:if test="$e/@ev:handler"><xsl:attribute name="handler" select="$e/@ev:handler"/></xsl:if>
        <xsl:attribute name="phase" select="($e/@ev:phase/normalize-space(), 'default')[1]"/>
        <xsl:attribute name="propagate" select="($e/@ev:propagate/normalize-space(), 'continue')[1]"/>
        <xsl:attribute name="default-action" select="($e/@ev:defaultAction/normalize-space(), 'perform')[1]"/>
      </listen>
    </xsl:if>
  </xsl:function>

  <!-- An action's special attributes, their defaults filled in: insert's
       position ("the latter is the default", XForms 1.1 §10.3), message's
       level ("The default is "modal"", XForms 1.1 §10.16), load's show ("a
       default value of "replace" is assumed", XForms 1.1 §10.14); the model
       a rebuild / recalculate / revalidate / refresh / reset addresses ("If
       this attribute is omitted, then the default is the model associated
       with the in-scope evaluation context node", XForms 1.1 §10.9 –
       §10.13); dispatch's name, targetid, delay, bubbles, cancelable and the
       IDREF / URI attributes as written; the flags. -->
  <xsl:function name="xfc:action-attributes" as="attribute()*">
    <xsl:param name="a" as="element()"/>
    <xsl:param name="ctx" as="map(*)"/>
    <xsl:variable name="kind" select="local-name($a)"/>
    <xsl:if test="$kind eq 'insert'">
      <xsl:attribute name="position" select="($a/@position/normalize-space(), 'after')[1]"/>
    </xsl:if>
    <xsl:if test="$kind eq 'message'">
      <xsl:attribute name="level" select="($a/@level/normalize-space(), 'modal')[1]"/>
    </xsl:if>
    <xsl:if test="$kind eq 'load'">
      <xsl:attribute name="show" select="($a/@show/normalize-space(), 'replace')[1]"/>
      <xsl:sequence select="$a/@resource"/>
    </xsl:if>
    <xsl:if test="$kind = ('rebuild', 'recalculate', 'revalidate', 'refresh', 'reset')">
      <xsl:attribute name="model" select="$ctx?model"/>
    </xsl:if>
    <xsl:if test="$kind eq 'dispatch'">
      <xsl:sequence select="$a/(@name | @targetid | @delay | @bubbles | @cancelable)"/>
    </xsl:if>
    <xsl:sequence select="$a/(@case | @control | @repeat | @submission)"/>
    <xsl:if test="xfc:update-flags($kind) ne ''">
      <xsl:attribute name="flags" select="xfc:update-flags($kind)"/>
    </xsl:if>
    <xsl:if test="xfc:update-first($kind)"><xsl:attribute name="update-first" select="'true'"/></xsl:if>
    <!-- the gesture this action ends (internal record of 2026-11-14): a scene player's finished
         gesture names it, and the action runs with the gesture's result as
         its event context — a foreign attribute, XForms 1.1 §3.2.1, the
         route xfc:lens takes; it names the hook, the action stays truth -->
    <xsl:if test="$a/@s:ending">
      <xsl:attribute name="ending" select="normalize-space($a/@s:ending)"/>
    </xsl:if>
  </xsl:function>

  <!-- The IDREFs an action names, resolved (see the header). -->
  <xsl:function name="xfc:idrefs" as="element(idref)*">
    <xsl:param name="a" as="element()"/>
    <xsl:param name="keys" as="map(*)"/>
    <xsl:for-each select="$a/(@case | @control | @repeat | @targetid)">
      <xsl:variable name="target" select="xfc:by-id($a, normalize-space(.))"/>
      <idref attribute="{local-name()}" id="{normalize-space(.)}">
        <xsl:if test="exists($target)"><xsl:sequence select="xfc:element-reference($target, $keys, 'key')"/></xsl:if>
      </idref>
    </xsl:for-each>
  </xsl:function>

  <!-- What an action writes (see the header). -->
  <xsl:function name="xfc:writes" as="element(write)*">
    <xsl:param name="a" as="element()"/>
    <xsl:param name="b" as="map(*)"/>
    <xsl:param name="ctx" as="map(*)"/>
    <xsl:variable name="kind" select="local-name($a)"/>
    <xsl:variable name="bound" select="$b?bound and exists($b?paths)"/>
    <xsl:variable name="paths" as="xs:string*"
                  select="if ($kind eq 'setvalue' or (($kind = ('insert', 'delete')) and $bound)) then $b?paths
                          else if ($kind eq 'insert') then $ctx?paths ! (if (. eq '?') then . else concat(., '/**'))
                          else if ($kind eq 'delete') then $ctx?paths
                          else ()"/>
    <xsl:for-each select="distinct-values($paths)">
      <write>
        <xsl:choose>
          <xsl:when test=". eq '?'"><xsl:attribute name="dynamic" select="'true'"/></xsl:when>
          <xsl:otherwise><xsl:attribute name="p" select="."/></xsl:otherwise>
        </xsl:choose>
        <xsl:if test="$kind ne 'setvalue'"><xsl:attribute name="structure" select="'true'"/></xsl:if>
      </write>
    </xsl:for-each>
    <xsl:if test="$kind eq 'setindex' and $a/@repeat"><write index="{normalize-space($a/@repeat)}"/></xsl:if>
  </xsl:function>

  <!-- A child element providing an argument by value or content (XForms 1.1
       §10.6.1, §10.7.1, §10.8.1 – §10.8.3, §10.14.1: "If both are given,
       then the value attribute takes precedence"). -->
  <xsl:function name="xfc:argument" as="element(argument)">
    <xsl:param name="c" as="element()"/>
    <xsl:param name="ctx" as="map(*)"/>
    <xsl:param name="models" as="element(model)*"/>
    <argument name="{local-name($c)}">
      <xsl:choose>
        <xsl:when test="$c/@value"><xsl:sequence select="xfc:expression($c/@value, $ctx, $models)"/></xsl:when>
        <xsl:otherwise><xsl:attribute name="text" select="normalize-space($c)"/></xsl:otherwise>
      </xsl:choose>
    </argument>
  </xsl:function>

  <!-- An XForms action. -->
  <xsl:template match="xf:*[local-name() = $xfc:action-kinds]" mode="xfc:ui">
    <xsl:param name="ctx" as="map(*)" tunnel="yes"/>
    <xsl:param name="models" as="element(model)*" tunnel="yes"/>
    <xsl:param name="keys" as="map(*)" tunnel="yes"/>
    <xsl:variable name="kind" select="local-name()"/>
    <xsl:variable name="in-scope" select="xfc:in-scope(., $ctx, $models)"/>
    <xsl:variable name="amended" as="map(*)"
                  select="if ($kind = ('insert', 'delete') and @context)
                          then map{'model': $in-scope?model,
                                   'paths': xfc:select-paths(string(@context), ., $in-scope?paths,
                                                             $models[@key = $in-scope?model]/instance),
                                   'from': ''}
                          else $in-scope"/>
    <xsl:variable name="b" select="xfc:binding(., $amended, $models)"/>
    <xsl:variable name="writes" select="xfc:writes(., $b, $amended)"/>
    <action kind="{$kind}">
      <xsl:if test="@id"><xsl:attribute name="id" select="@id"/></xsl:if>
      <xsl:sequence select="xfc:action-attributes(., $in-scope)"/>
      <!-- the literal value or message, when nothing takes precedence over
           it: setvalue's content verbatim ("If neither a value attribute
           nor text content are present, the effect is to set the value of
           the selected node to the empty string"), a message's inline text -->
      <xsl:if test="$kind eq 'setvalue' and not(@value)">
        <xsl:attribute name="text" select="string-join(text(), '')"/>
      </xsl:if>
      <xsl:if test="$kind eq 'message' and not($b?bound) and normalize-space(string-join(text(), '')) ne ''">
        <xsl:attribute name="text" select="normalize-space(string-join(text(), ''))"/>
      </xsl:if>
      <xsl:sequence select="xfc:binding-ir($b, $amended)"/>
      <xsl:sequence select="xfc:listen(., $keys)"/>
      <xsl:if test="@context and $kind = ('insert', 'delete')">
        <xsl:sequence select="xfc:expression(@context, $in-scope, $models)"/>
      </xsl:if>
      <xsl:for-each select="@if | @while">
        <xsl:sequence select="xfc:expression(., $amended, $models)"/>
      </xsl:for-each>
      <xsl:if test="@value and $kind eq 'setvalue'">
        <xsl:sequence select="xfc:expression(@value, xfc:inner-context($b, $amended, ''), $models)"/>
      </xsl:if>
      <xsl:if test="@origin and $kind eq 'insert'">
        <xsl:sequence select="xfc:expression(@origin, $amended, $models)"/>
      </xsl:if>
      <xsl:if test="@at and $kind = ('insert', 'delete')">
        <xsl:sequence select="xfc:expression(@at, xfc:inner-context($b, $amended, ''), $models)"/>
      </xsl:if>
      <xsl:if test="@index and $kind eq 'setindex'">
        <xsl:sequence select="xfc:expression(@index, $in-scope, $models)"/>
      </xsl:if>
      <xsl:for-each select="xf:case[$kind eq 'toggle'] | xf:control[$kind eq 'setfocus']
                            | xf:name[$kind eq 'dispatch'] | xf:targetid[$kind eq 'dispatch'] | xf:delay[$kind eq 'dispatch']
                            | xf:resource[$kind eq 'load']">
        <xsl:sequence select="xfc:argument(., $in-scope, $models)"/>
      </xsl:for-each>
      <xsl:sequence select="xfc:idrefs(., $keys)"/>
      <xsl:sequence select="$writes"/>
      <xsl:sequence select="xfc:dirties($writes, $models[@key = ($b?model, $amended?model)[1]])"/>
      <xsl:choose>
        <xsl:when test="$kind eq 'action'">
          <xsl:apply-templates select="*" mode="xfc:ui">
            <xsl:with-param name="ctx" tunnel="yes" select="$in-scope"/>
          </xsl:apply-templates>
        </xsl:when>
        <xsl:when test="$kind eq 'message'">
          <xsl:apply-templates select="*" mode="xfc:inline">
            <xsl:with-param name="ctx" tunnel="yes" select="xfc:inner-context($b, $in-scope, '')"/>
          </xsl:apply-templates>
        </xsl:when>
      </xsl:choose>
    </action>
  </xsl:template>

</xsl:stylesheet>
