<?xml version="1.0" encoding="UTF-8"?>
<!-- xforms/emit/html.xsl — THE HTML EMITTER (the design note's Q10,
     docs/backlog/xforms-compiler.xhtml §4.5). Its state layer came first
     (form partial validation, intel-fe E1 and E2, 2026-10-22,
     docs/backlog/form-partial-validation.xhtml's "What the emitters would
     need"); every control came with intel-xsw X2 (2026-10-22).

     INPUT: the compiled-form IR (compiled-form.rnc); and, for a page
     rendered with the model's state, $states: a control-states document
     (form-targets.lisp's CONTROL-STATES-DOCUMENT, the one owner of its
     shape), <control-states submittable=…><control key=… validity=…
     required=…/>…</control-states>. Without $states the page is the form's
     skeleton and its feed client sets the state.
     OUTPUT, by $part:
       form         an HTML5 form element (the default);
       page         an HTML5 document holding it;
       conformance  an XML report, one <element key= kind= status=
                    reason=…/> per control, group, repeat and switch of the
                    form, read from the same shape functions the form is
                    written by (intel-xsw X3's table; never by hand).

     POLYGLOT: the XHTML output method, so the same bytes are well-formed
     XML and conforming HTML5 — every non-void element has an end tag, and
     the feed client's script holds no & and no < (raw text in HTML5,
     escaped text in XML: the two parsers would read different scripts).
     The engine's own HTML5 parser round trip is the pin.

     EACH CONTROL (xfc:ht-shape; XForms 1.1 §8.1), inside a div carrying
     data-xf-key and, with a state, ONE of the classes xforms-valid,
     xforms-pending, xforms-invalid (XForms 1.1 Appendix G.1's
     pseudo-classes, and pending beside them):
       input     input type=text          secret    input type=password
       textarea  textarea                 output    output
       range     input type=range         upload    input type=file
       select1   select, its items as options
       select    select multiple: the value a space-separated list
       trigger   button type=button       submit    button type=submit,
                                                    disabled unless nothing
                                                    is pending or invalid
       group     fieldset and legend
       repeat    a div holding a <template> of one item: the feed client
                 makes the items from it
       switch    a div of <section>s, one per case, every one but the
                 selected case hidden
     ACCESSIBLE: each field has a <label for>; aria-required="true" for
     pending and for the required property — pending is "still to fill",
     never an error; aria-invalid="true" for invalid only (WAI-ARIA 1.2:
     "the value entered by the user has failed validation");
     aria-describedby names the static hint (span.xforms-help) and the
     model's orientation hint (span.xforms-hint, intel-fe E2).

     THE FEED CLIENT (the script at the end): xformsApply(form, line) is the
     change feed's entries decoded — "valid" true / false then "validity"
     valid / pending / invalid; hint and value (E2); and the structure
     (intel-xsw X2): items (a repeat's items made from its template, each
     re-keyed KEY@ITEM), index, case (the selected section shown) and
     choices (an itemset's options). xformsConnect(form, controller) sends
     the user's actions out to a controller with setValue(key, value),
     activate(key) and setIndex(key, index): the FormController protocol of
     the SwiftUI emitter, keyed as the feed keys. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:xfc="urn:cl-xml-vocabularies:xforms-compiler"
    xmlns="http://www.w3.org/1999/xhtml"
    exclude-result-prefixes="#all">

  <!-- include-content-type no: the page declares its encoding once, by
       <meta charset> -->
  <xsl:output method="xhtml" html-version="5" encoding="UTF-8" indent="no" omit-xml-declaration="yes"
              include-content-type="no"/>

  <xsl:param name="states" as="document-node()?" select="()"/>

  <!-- the row style (form-layout.xsl, one owner for every emitter): each
       control's div says it as data-xf-row (beside, above, value), a
       declared effect for the substrate to style; the browser's own
       stylesheet already sets a label and its field side by side -->
  <xsl:include href="form-layout.xsl"/>
  <!-- form | page | conformance -->
  <xsl:param name="part" as="xs:string" select="'form'"/>

  <xsl:variable name="ir" select="/compiled-form"/>

  <!-- ===================================================== SHAPES (one owner) -->

  <!-- What E becomes: text, password, textarea, output, range, file,
       select, select-multiple, button, submit, group, repeat, switch, or
       '' (not emitted). -->
  <xsl:function name="xfc:ht-shape" as="xs:string">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="
      if ($e/self::group) then 'group'
      else if ($e/self::repeat) then 'repeat'
      else if ($e/self::switch) then 'switch'
      else if (not($e/self::control)) then ''
      else if ($e/@kind eq 'input') then 'text'
      else if ($e/@kind eq 'secret') then 'password'
      else if ($e/@kind eq 'textarea') then 'textarea'
      else if ($e/@kind eq 'output') then 'output'
      else if ($e/@kind eq 'range') then 'range'
      else if ($e/@kind eq 'upload') then 'file'
      else if ($e/@kind eq 'select1') then 'select'
      else if ($e/@kind eq 'select') then 'select-multiple'
      else if ($e/@kind eq 'trigger') then 'button'
      else if ($e/@kind eq 'submit') then 'submit'
      else ''"/>
  </xsl:function>

  <!-- Why E is not emitted, or () when it is. -->
  <xsl:function name="xfc:ht-unemitted" as="xs:string?">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="if (xfc:ht-shape($e) eq '')
                          then concat(($e/@kind, local-name($e))[1], ': no HTML shape')
                          else ()"/>
  </xsl:function>

  <!-- What E, emitted, does not do that XForms 1.1 says it should: each a
       named limitation, a comment beside it and in the conformance report. -->
  <xsl:function name="xfc:ht-limitations" as="xs:string*">
    <xsl:param name="e" as="element()"/>
    <xsl:variable name="shape" select="xfc:ht-shape($e)"/>
    <xsl:sequence select="(
      'select1: an itemset''s options arrive from the feed (its choices entry); the page as rendered has its static items only'[$shape eq 'select'][$e//itemset],
      'select: an itemset''s options arrive from the feed (its choices entry); the page as rendered has its static items only'[$shape eq 'select-multiple'][$e//itemset],
      'select1: selection=&quot;open&quot;, a free value is not offered'[$shape eq 'select'][$e/@selection eq 'open'],
      'select: selection=&quot;open&quot;, a free value is not offered'[$shape eq 'select-multiple'][$e/@selection eq 'open'],
      'range: no start or end, so the bound type''s bounds (XForms 1.1 §8.1.7) are the browser''s 0 and 100'[$shape eq 'range'][not($e/@start castable as xs:double and $e/@end castable as xs:double)],
      'upload: the browser keeps the file; its name is written, not its content, URI, filename or mediatype'[$shape eq 'file'])"/>
  </xsl:function>

  <xsl:variable name="common-limitations" as="xs:string*"
      select="('a bound label (label ref or bind) shows the control''s key: label text from instance data is not in the feed',
               'help and alert are not shown; a static hint is the field''s description (aria-describedby)')"/>

  <!-- KEY's state in $states: its first (top-level) entry, or () -->
  <xsl:function name="xfc:ht-state" as="element()?">
    <xsl:param name="key" as="xs:string"/>
    <xsl:sequence select="$states/control-states/control[@key = $key][not(@item)][1]"/>
  </xsl:function>

  <!-- the class a validity is shown by -->
  <xsl:function name="xfc:ht-validity-class" as="xs:string">
    <xsl:param name="validity" as="xs:string"/>
    <xsl:sequence select="concat('xforms-', $validity)"/>
  </xsl:function>

  <!-- ===================================================== ENTRY -->

  <xsl:template match="/">
    <xsl:choose>
      <xsl:when test="$part eq 'conformance'"><xsl:call-template name="conformance"/></xsl:when>
      <xsl:when test="$part eq 'page'">
        <html lang="en">
          <head>
            <meta charset="utf-8"/>
            <title><xsl:value-of select="($ir/ui//label/@text, 'Form')[1]"/></title>
          </head>
          <body><xsl:call-template name="form"/></body>
        </html>
      </xsl:when>
      <xsl:otherwise><xsl:call-template name="form"/></xsl:otherwise>
    </xsl:choose>
  </xsl:template>

  <xsl:template name="form">
    <form class="xforms-form" data-source-hash="{$ir/@source-hash}">
      <xsl:apply-templates select="$ir/ui/*" mode="html"/>
      <xsl:call-template name="feed-client"/>
    </form>
  </xsl:template>

  <!-- ===================================================== CONFORMANCE -->

  <xsl:template name="conformance">
    <xsl:result-document method="xml" indent="yes">
      <conformance target="html" xmlns="">
        <xsl:for-each select="$ir/ui//(control | group | repeat | switch)">
          <element key="{@key}" kind="{(@kind, local-name())[1]}"
                   in-repeat="{exists(ancestor::template[parent::repeat])}">
            <xsl:variable name="why" select="xfc:ht-unemitted(.)"/>
            <xsl:variable name="limits" select="xfc:ht-limitations(.)"/>
            <xsl:attribute name="status" select="if (exists($why)) then 'not-emitted' else if (exists($limits)) then 'limited' else 'emitted'"/>
            <xsl:attribute name="row" select="xfc:fl-row(.)"/>
            <xsl:for-each select="($why, $limits)"><reason text="{.}"/></xsl:for-each>
          </element>
        </xsl:for-each>
        <xsl:for-each select="$common-limitations"><common text="{.}"/></xsl:for-each>
      </conformance>
    </xsl:result-document>
  </xsl:template>

  <!-- ===================================================== PARTS -->

  <!-- KEY's hint span, when its state has a hint -->
  <xsl:template name="hint">
    <xsl:param name="state" as="element()?"/>
    <xsl:if test="normalize-space($state/@hint)">
      <span class="xforms-hint" id="{$state/@key}-hint"><xsl:value-of select="$state/@hint"/></span>
    </xsl:if>
  </xsl:template>

  <!-- the ids a field is described by: its static hint, its state's hint -->
  <xsl:function name="xfc:ht-described-by" as="xs:string*">
    <xsl:param name="e" as="element()"/>
    <xsl:param name="state" as="element()?"/>
    <xsl:sequence select="(concat($e/@key, '-help')[$e/hint/@text], concat($e/@key, '-hint')[normalize-space($state/@hint)])"/>
  </xsl:function>

  <!-- the state attributes of E's field: aria-describedby, aria-required,
       aria-invalid -->
  <xsl:template name="aria">
    <xsl:param name="e" as="element()"/>
    <xsl:param name="state" as="element()?"/>
    <xsl:variable name="described" select="xfc:ht-described-by($e, $state)"/>
    <xsl:if test="exists($described)">
      <xsl:attribute name="aria-describedby" select="string-join($described, ' ')"/>
    </xsl:if>
    <xsl:if test="$state/@validity = 'pending' or $state/@required = 'true'">
      <xsl:attribute name="aria-required" select="'true'"/>
    </xsl:if>
    <xsl:if test="$state/@validity = 'invalid'">
      <xsl:attribute name="aria-invalid" select="'true'"/>
    </xsl:if>
  </xsl:template>

  <!-- each named limitation, said beside the control -->
  <xsl:template name="limitations">
    <xsl:param name="e" as="element()"/>
    <xsl:for-each select="xfc:ht-limitations($e)">
      <xsl:comment> limitation: <xsl:value-of select="."/> (<xsl:value-of select="$e/@key"/>) </xsl:comment>
    </xsl:for-each>
  </xsl:template>

  <!-- the static items of a select or select1 (XForms 1.1 §8.1.10) -->
  <xsl:function name="xfc:ht-items" as="element(item)*">
    <xsl:param name="e" as="element(control)"/>
    <xsl:sequence select="$e/(item | choices//item)"/>
  </xsl:function>

  <!-- a control: its div, label, field, its descriptions -->
  <xsl:template match="control[xfc:ht-shape(.) = ('text', 'password', 'textarea', 'output', 'range', 'file', 'select', 'select-multiple')]" mode="html">
    <xsl:variable name="e" select="."/>
    <xsl:variable name="shape" select="xfc:ht-shape(.)"/>
    <xsl:variable name="state" select="xfc:ht-state(@key)"/>
    <xsl:call-template name="limitations"><xsl:with-param name="e" select="."/></xsl:call-template>
    <div data-xf-key="{@key}">
      <xsl:attribute name="class" select="string-join(('xforms-control', concat('xforms-', @kind),
                                                       $state/@validity ! xfc:ht-validity-class(.)), ' ')"/>
      <xsl:attribute name="data-xf-row" select="xfc:fl-row(.)"/>
      <xsl:if test="@incremental eq 'true'"><xsl:attribute name="data-xf-incremental" select="'true'"/></xsl:if>
      <label for="{@key}"><xsl:value-of select="(label/@text, @key)[1]"/></label>
      <xsl:element name="{if ($shape = ('text', 'password', 'range', 'file')) then 'input'
                          else if ($shape = ('select', 'select-multiple')) then 'select'
                          else $shape}">
        <xsl:attribute name="id" select="@key"/>
        <xsl:if test="$shape ne 'output'"><xsl:attribute name="name" select="@key"/></xsl:if>
        <xsl:if test="$shape = ('text', 'password', 'range', 'file')">
          <xsl:attribute name="type" select="$shape"/>
        </xsl:if>
        <xsl:if test="$shape eq 'range'">
          <xsl:if test="@start castable as xs:double"><xsl:attribute name="min" select="@start"/></xsl:if>
          <xsl:if test="@end castable as xs:double"><xsl:attribute name="max" select="@end"/></xsl:if>
          <xsl:if test="@step castable as xs:double"><xsl:attribute name="step" select="@step"/></xsl:if>
        </xsl:if>
        <xsl:if test="$shape eq 'select-multiple'"><xsl:attribute name="multiple" select="'multiple'"/></xsl:if>
        <xsl:if test="$state and $shape = ('text', 'password', 'range')">
          <xsl:attribute name="value" select="$state/@value"/>
        </xsl:if>
        <xsl:call-template name="aria">
          <xsl:with-param name="e" select="."/>
          <xsl:with-param name="state" select="$state"/>
        </xsl:call-template>
        <xsl:if test="$shape = ('textarea', 'output') and $state"><xsl:value-of select="$state/@value"/></xsl:if>
        <xsl:if test="$shape = ('select', 'select-multiple')">
          <xsl:variable name="chosen" select="tokenize(string($state/@value), '\s+')"/>
          <xsl:for-each select="xfc:ht-items($e)">
            <option value="{value/@text}">
              <xsl:if test="value/@text = $chosen"><xsl:attribute name="selected" select="'selected'"/></xsl:if>
              <xsl:value-of select="(label/@text, value/@text)[1]"/>
            </option>
          </xsl:for-each>
        </xsl:if>
      </xsl:element>
      <xsl:if test="hint/@text"><span class="xforms-help" id="{@key}-help"><xsl:value-of select="hint/@text"/></span></xsl:if>
      <xsl:call-template name="hint"><xsl:with-param name="state" select="$state"/></xsl:call-template>
    </div>
  </xsl:template>

  <!-- trigger and submit: a button; a submit enabled while nothing is
       pending or invalid -->
  <xsl:template match="control[xfc:ht-shape(.) = ('button', 'submit')]" mode="html">
    <button type="{if (@kind eq 'submit') then 'submit' else 'button'}" data-xf-key="{@key}" class="xforms-{@kind}">
      <xsl:if test="hint/@text"><xsl:attribute name="title" select="hint/@text"/></xsl:if>
      <xsl:if test="@kind eq 'submit' and $states/control-states/@submittable = 'false'">
        <xsl:attribute name="disabled" select="'disabled'"/>
      </xsl:if>
      <xsl:value-of select="(label/@text, if (@kind eq 'submit') then 'Submit' else @key)[1]"/>
    </button>
  </xsl:template>

  <xsl:template match="group" mode="html">
    <xsl:variable name="state" select="xfc:ht-state(@key)"/>
    <fieldset data-xf-key="{@key}">
      <xsl:if test="$state">
        <xsl:attribute name="class" select="xfc:ht-validity-class($state/@validity)"/>
      </xsl:if>
      <xsl:if test="label/@text"><legend><xsl:value-of select="label/@text"/></legend></xsl:if>
      <xsl:call-template name="hint"><xsl:with-param name="state" select="$state"/></xsl:call-template>
      <xsl:apply-templates select="*" mode="html"/>
    </fieldset>
  </xsl:template>

  <!-- a repeat: one item's content as a template; the feed's items entry
       makes the items (XForms 1.1 §9.3.1) -->
  <xsl:template match="repeat" mode="html">
    <div class="xforms-repeat" data-xf-key="{@key}">
      <template>
        <div class="xforms-repeat-item">
          <xsl:apply-templates select="template/*" mode="html"/>
        </div>
      </template>
    </div>
  </xsl:template>

  <!-- a switch: one section per case, all but the selected one hidden
       (XForms 1.1 §9.2.1) -->
  <xsl:template match="switch" mode="html">
    <xsl:variable name="selected" select="(case[@selected eq 'true'], case)[1]"/>
    <div class="xforms-switch" data-xf-key="{@key}">
      <xsl:for-each select="case">
        <section class="xforms-case" data-xf-case="{@key}">
          <xsl:if test=". is $selected"><xsl:attribute name="class" select="'xforms-case xforms-case-selected'"/></xsl:if>
          <xsl:if test="not(. is $selected)"><xsl:attribute name="hidden" select="'hidden'"/></xsl:if>
          <xsl:apply-templates select="*" mode="html"/>
        </section>
      </xsl:for-each>
    </div>
  </xsl:template>

  <!-- not emitted: said, never silently thinned -->
  <xsl:template match="control" mode="html">
    <xsl:comment> not emitted: <xsl:value-of select="@key"/> (<xsl:value-of select="xfc:ht-unemitted(.)"/>) </xsl:comment>
  </xsl:template>

  <xsl:template match="*" mode="html"/>

  <!-- ===================================================== THE FEED CLIENT -->

  <!-- Its text holds no ampersand and no less-than sign (polyglot: see the
       header); comparisons go through xformsMore. -->
  <xsl:template name="feed-client">
    <script type="text/javascript">
// The change feed's state entries, "KEY MIP VALUE", decoded: a control's
// validity after one entry (form partial validation, intel-fe E1).
function xformsValidity(current, mip, value) {
  if (mip === "valid") return value === "true" ? "valid" : "invalid";
  if (mip !== "validity") return current;
  return (value === "valid" || value === "pending" || value === "invalid") ? value : current;
}
// A text entry's value: \\ is \, \n a newline.
function xformsUnescape(text) {
  return text.replace(/\\(.)/g, function (m, c) { return c === "n" ? "\n" : c; });
}
// A is more than B.
function xformsMore(a, b) { return a !== b ? Math.max(a, b) === a : false; }
// An itemset's choices entry: one VALUE TAB LABEL a line.
function xformsChoices(text) {
  return text === "" ? [] : text.split("\n").map(function (line) {
    var f = line.split("\t");
    return { value: f[0], label: f.length === 1 ? f[0] : f.slice(1).join("\t") };
  });
}
// An item's path in a repeat inside the item BASE ("" at top level).
function xformsItemPath(base, i) { return base === "" ? String(i) : base + "." + i; }
// An id, a for or a describedby token of key OLD — the key itself or its
// -hint or -help — re-keyed to NOW; any other name kept.
function xformsRekeyName(name, old, now) {
  if (name === old) return now;
  if (name === old + "-hint" || name === old + "-help") return now + name.slice(old.length);
  return name;
}
// KEY's element on FORM.
function xformsElement(form, key) {
  return form.querySelector('[data-xf-key="' + key + '"]');
}
// An item cloned from a repeat's template, every key in it re-keyed
// KEY@PATH (as the feed keys a control inside an item; intel-xsw X2).
function xformsItem(template, path) {
  var item = template.content.firstElementChild.cloneNode(true);
  item.dataset.xfPath = path;
  Array.prototype.forEach.call(item.querySelectorAll("[data-xf-key]"), function (el) {
    var old = el.dataset.xfKey, now = old + "@" + path;
    el.dataset.xfKey = now;
    if (el.classList.contains("xforms-repeat")) el.dataset.xfItem = path;
    Array.prototype.forEach.call(el.querySelectorAll("[id], [for], [aria-describedby]"), function (n) {
      ["id", "for", "aria-describedby"].forEach(function (a) {
        if (n.hasAttribute(a)) n.setAttribute(a, n.getAttribute(a).split(" ").map(function (t) { return xformsRekeyName(t, old, now); }).join(" "));
      });
    });
  });
  return item;
}
// A repeat's items made N from its template.
function xformsItems(div, n) {
  var template = div.querySelector("template");
  var items = function () { return Array.prototype.filter.call(div.children, function (c) { return c.classList.contains("xforms-repeat-item"); }); };
  while (xformsMore(items().length, n)) div.removeChild(items()[items().length - 1]);
  while (xformsMore(n, items().length)) div.appendChild(xformsItem(template, xformsItemPath(div.dataset.xfItem || "", items().length + 1)));
}
// A value as written (kept when invalid) or a hint (intel-fe E2).
function xformsText(div, input, mip, text) {
  if (mip === "value") {
    if (!input) return;
    var tag = input.tagName.toLowerCase();
    if (tag === "select") {
      // kept, so that options an itemset's choices entry brings later are
      // chosen by it too
      div.dataset.xfValue = text;
      var chosen = text.split(" ");
      Array.prototype.forEach.call(input.options, function (o) { o.selected = chosen.indexOf(o.value) !== -1; });
    } else if (tag === "input" ? input.type !== "file" : false) input.value = text;
    else if (tag !== "input") input.textContent = text;
    return;
  }
  var span = div.querySelector(".xforms-hint");
  if (span === null ? text !== "" : false) {
    span = div.ownerDocument.createElement("span");
    span.className = "xforms-hint";
    span.id = div.dataset.xfKey + "-hint";
    div.appendChild(span);
  }
  if (span) span.textContent = text;
  if (input) {
    var ids = (input.getAttribute("aria-describedby") || "").split(" ").filter(function (t) { return t !== "" ? t !== div.dataset.xfKey + "-hint" : false; });
    if (text !== "") ids.push(div.dataset.xfKey + "-hint");
    if (ids.length === 0) input.removeAttribute("aria-describedby"); else input.setAttribute("aria-describedby", ids.join(" "));
  }
}
// One entry applied to FORM: a control's class, and aria-invalid for
// invalid only, aria-required for pending (and the required property);
// or the form's structure: items, index, case, choices (intel-xsw X2).
function xformsApply(form, line) {
  var f = line.split(" "), key = f[0], mip = f[1], value = f.slice(2).join(" ");
  var div = xformsElement(form, key);
  if (!div) return;
  if (mip === "items") { xformsItems(div, parseInt(value, 10)); return; }
  if (mip === "index") {
    Array.prototype.forEach.call(div.children, function (c, i) { c.classList.toggle("xforms-repeat-index", String(i) === value); });
    return;
  }
  if (mip === "case") {
    Array.prototype.forEach.call(div.querySelectorAll("section.xforms-case"), function (s) {
      if (s.parentNode !== div) return;
      s.hidden = s.dataset.xfCase !== value;
      s.classList.toggle("xforms-case-selected", s.dataset.xfCase === value);
    });
    return;
  }
  var input = div.querySelector("input, output, select, textarea");
  if (mip === "choices") {
    if (!input) return;
    Array.prototype.forEach.call(input.querySelectorAll("option.xforms-choice"), function (o) { input.removeChild(o); });
    xformsChoices(xformsUnescape(value)).forEach(function (c) {
      var o = form.ownerDocument.createElement("option");
      o.className = "xforms-choice"; o.value = c.value; o.textContent = c.label;
      input.appendChild(o);
    });
    if (div.dataset.xfValue !== undefined) xformsText(div, input, "value", div.dataset.xfValue);
    return;
  }
  if (mip === "required") { div.dataset.required = value; }
  if (mip === "value" || mip === "hint") { xformsText(div, input, mip, xformsUnescape(value)); return; }
  var was = div.dataset.validity || "valid";
  var now = xformsValidity(was, mip, value);
  div.dataset.validity = now;
  div.classList.remove("xforms-valid", "xforms-pending", "xforms-invalid");
  div.classList.add("xforms-" + now);
  if (input) {
    if (now === "invalid") input.setAttribute("aria-invalid", "true"); else input.removeAttribute("aria-invalid");
    if (now === "pending" || div.dataset.required === "true") input.setAttribute("aria-required", "true");
    else input.removeAttribute("aria-required");
  }
  var blocked = form.querySelectorAll(".xforms-pending, .xforms-invalid").length !== 0;
  Array.prototype.forEach.call(form.querySelectorAll('button[type="submit"]'), function (b) { b.disabled = blocked; });
}
// A field's value as the controller is sent it: a select's chosen values
// space-separated, a file's name.
function xformsFieldValue(field) {
  if (field.tagName.toLowerCase() === "select") {
    return Array.prototype.filter.call(field.options, function (o) { return o.selected; }).map(function (o) { return o.value; }).join(" ");
  }
  if (field.type === "file") return field.files.length === 0 ? "" : field.files[0].name;
  return field.value;
}
// The user's actions out to CONTROLLER (setValue, activate, setIndex),
// keyed as the feed keys: a value on change (on input when incremental),
// DOMActivate on a button, a repeat item chosen.
function xformsConnect(form, controller) {
  function send(e, incremental) {
    var div = e.target.closest("[data-xf-key]");
    if (!div) return;
    if (incremental ? div.dataset.xfIncremental !== "true" : false) return;
    controller.setValue(div.dataset.xfKey, xformsFieldValue(e.target));
  }
  form.addEventListener("input", function (e) { send(e, true); });
  form.addEventListener("change", function (e) { send(e, false); });
  form.addEventListener("submit", function (e) { e.preventDefault(); });
  form.addEventListener("click", function (e) {
    var button = e.target.closest("button[data-xf-key]");
    if (button) { e.preventDefault(); controller.activate(button.dataset.xfKey); return; }
    var item = e.target.closest(".xforms-repeat-item");
    if (!item) return;
    var path = item.dataset.xfPath.split(".");
    controller.setIndex(item.parentNode.dataset.xfKey, parseInt(path[path.length - 1], 10));
  });
}
</script>
  </xsl:template>
</xsl:stylesheet>
