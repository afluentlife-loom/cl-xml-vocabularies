<?xml version="1.0" encoding="UTF-8"?>
<!-- xforms/emit/compose.xsl — THE JETPACK COMPOSE EMITTER, first slice
     (internal record of 2026-10-26 C2, 2026-10-26; the design note is
     docs/backlog/xforms-compose.xhtml): Android, beside the UIKit
     storyboard emitter, rendering the same constructs.

     INPUT: the compiled-form IR (compiled-form.rnc), and nothing else, as
     every emitter (the compiler's design note §4.4).
     OUTPUT, Kotlin source text, by $part:
       runtime      what every form shares: Validity (valid / pending /
                    invalid), the FormStore the views observe (the served
                    object's keys, the navigator's stack, the user's
                    values not yet sent), the RemoteSession that joins it
                    to a selvedge-remote server, the XFormsRendering hook a
                    hint goes to, and one composable per shape;
       view         the form's own composable, and the name it is served
                    under ($remote-name);
       conformance  not Kotlin: the emitter's report on itself, one
                    <element key= kind= status=><reason text=…/></element>
                    per control, group, repeat and switch, read from the
                    same shape functions the view is written by.

     THE CONTRACT (the design note docs/backlog/xforms-compose.xhtml, its
     section 2): selvedge-remote's, the one the UIKit app speaks — JSON
     messages over a WebSocket (hello, watch, set, invoke out; values,
     changed in). The form is watched as $remote-name, each control's state
     under its key spelled as selvedge-remote serves it (xfc:sr-key, shared
     with uikit.xsl): KEY, KEYRelevant, KEYReadonly, KEYValidity, KEYHint,
     KEYLabel, KEYIndex, and submittable; a trigger's action is KEY, an
     input's Return KEYActivate; the top-level switch is watched as
     NAME.navigator, its stack's top entry Form-CASE the case shown, and
     going back is setting the stack one shorter (the server activates the
     case's back trigger). The app evaluates no XPath: values, MIP states,
     labels from the data and the selected case all come from the model, so
     a session is replayable against the FormModel.

     THE SHAPES, the only ones emitted (the UIKit emitter's, and range):
       input, secret  an OutlinedTextField (a secret's masked); its IME
                      action sends the value and activates the input —
                      DOMActivate on it (XForms 1.1 §4.4.12), as UIKit's
                      Return: Go when the form handles that event, else
                      Done. A value is sent on the IME action, when the
                      field loses focus or at the next activation, unless
                      incremental (XForms 1.1 §8.1.2)
       textarea       the same, several lines, no IME action
       output         label and value
       range          label and a Slider over start..end by step
       select1        of two to five fixed items (xfc:sr-segmented-p): a
                      segmented button row, by value
       trigger        a Button activating it; submit the same, enabled
                      while nothing relevant is pending or invalid
       group          a Column: its label, then its controls
       switch         one, at the top level: NAVIGATION. The screen shows
                      the navigator's top case with the
                      controls around the switch; a case's back trigger
                      (appearance sr:back, xfc:sr-back-p) is the top bar's
                      arrow and the system back, and is not drawn as a
                      button; a case without one consumes the system back
                      (Android cannot hide it, as iOS hides its back button)
     A control is composed only while relevant, disabled while readonly,
     its error state for invalid only (pending never), its supporting text
     the alert while invalid (XForms 1.1 §8.2.4), else the model's
     orientation hint (KEYHint); a trigger is only hidden while not
     relevant, never disabled by readonly (XForms 1.1 §8.1.8), as
     uikit.xsl's buttons. A label from the data
     (XForms 1.1 §8.2.1) is KEYLabel. A rendering hint (xfc:sr-hint) wraps the control in
     Hinted(HINT, KEY), the app's to render. Every view has the test tag
     xf-KEY-PART, uikit.xsl's id for the same view (field, value, label, button, segments, segment-N, slider,
     alert, hint), exported as resource ids. Every other UI element is NOT
     emitted, and the view says so in a comment where it would have been,
     with its reason: a form is never silently thinned. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:xfc="urn:cl-xml-vocabularies:xforms-compiler"
    exclude-result-prefixes="#all">

  <xsl:output method="text" encoding="UTF-8"/>

  <xsl:include href="selvedge-rendering.xsl"/>

  <!-- runtime | view | conformance -->
  <xsl:param name="part" as="xs:string" select="'view'"/>
  <!-- the Kotlin package both parts are in -->
  <xsl:param name="package" as="xs:string" select="'xforms.generated'"/>
  <!-- the view's function name; default from the source hash, as
       swiftui.xsl's type prefix -->
  <xsl:param name="view-name" as="xs:string" select="''"/>
  <!-- the name the FormModel is served under (selvedge-remote's
       SERVE-FORM), as uikit.xsl's -->
  <xsl:param name="remote-name" as="xs:string" select="'form'"/>
  <!-- the screen's title, the view's default -->
  <xsl:param name="title" as="xs:string" select="''"/>

  <xsl:variable name="ir" select="/compiled-form"/>
  <xsl:variable name="nl" select="'&#10;'"/>
  <xsl:variable name="name" as="xs:string"
      select="if ($view-name ne '') then $view-name
              else concat('XForm', substring-before(substring-after($ir/@source-hash, ':'), '-'), 'View')"/>

  <!-- The switch emitted as navigation, or nothing. -->
  <xsl:variable name="navigation" select="$ir/ui/switch[1]"/>

  <!-- ===================================================== TEXT -->

  <!-- TEXT as a Kotlin string literal: \ " $ and newlines escaped. -->
  <xsl:function name="xfc:kt-string" as="xs:string">
    <xsl:param name="text" as="xs:string"/>
    <xsl:sequence select="concat('&quot;',
                                 replace(replace(replace(replace($text, '\\', '\\\\'), '&quot;', '\\&quot;'), '\$', '\\\$'), '&#10;', '\\n'),
                                 '&quot;')"/>
  </xsl:function>

  <!-- TEXT as a Kotlin Float literal, or DEFAULT. -->
  <xsl:function name="xfc:kt-float" as="xs:string">
    <xsl:param name="text" as="xs:string?"/>
    <xsl:param name="default" as="xs:string"/>
    <xsl:sequence select="if ($text castable as xs:double) then concat(string(number($text)), 'f') else $default"/>
  </xsl:function>

  <!-- LINES at INDENT, each with its newline, as one string. -->
  <xsl:function name="xfc:kt-lines" as="xs:string">
    <xsl:param name="indent" as="xs:integer"/>
    <xsl:param name="lines" as="xs:string*"/>
    <xsl:sequence select="string-join($lines ! concat(string-join((1 to $indent) ! ' ', ''), ., $nl), '')"/>
  </xsl:function>

  <!-- ===================================================== SHAPES (one owner) -->

  <!-- Why E is not emitted, or nothing when it is. -->
  <xsl:function name="xfc:kt-unemitted" as="xs:string?">
    <xsl:param name="e" as="element()"/>
    <xsl:variable name="kind" select="($e/@kind, local-name($e))[1]"/>
    <xsl:sequence select="
      if (exists($e/ancestor::template[parent::repeat]))
        then 'inside a repeat: repeats wait for a lazy list'
      else if ($kind = ('input', 'secret', 'textarea', 'output', 'range', 'trigger', 'submit', 'group')) then ()
      else if (xfc:sr-segmented-p($e)) then ()
      else if ($kind = ('select1', 'select')) then 'a choice other than two to five fixed items: choices wait for a lazy list'
      else if ($kind eq 'repeat') then 'repeats wait for a lazy list'
      else if ($kind eq 'switch') then
        (if ($e is $navigation) then ()
         else 'only one switch, at the top level, is emitted (as navigation)')
      else if ($kind eq 'upload') then 'upload is not emitted: no document picker is bound'
      else concat($kind, ' is not emitted')"/>
  </xsl:function>

  <!-- What an emitted E lacks. -->
  <xsl:function name="xfc:kt-limitations" as="xs:string*">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="
      if ($e/@kind eq 'range' and empty($e/(@start, @end))) then 'no start or end: the slider runs from 0 to 1'
      else ()"/>
  </xsl:function>

  <xsl:variable name="common-limitations" as="xs:string*"
      select="('a value is sent on the IME action, when its field loses focus or at the next activation (XForms 1.1 §8.1.2); an incremental control sends as it changes',
               'help is not shown',
               'a case without a back trigger consumes the system back, which Android cannot hide')"/>

  <!-- E's served key as a Kotlin string literal (xfc:sr-key). -->
  <xsl:function name="xfc:kt-key" as="xs:string">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="xfc:kt-string(xfc:sr-key($e/@key))"/>
  </xsl:function>

  <!-- E's label as a Kotlin expression: KEYLabel when it is from the data
       (label ref or bind, XForms 1.1 §8.2.1), else its fixed text (its key
       when it has none). -->
  <xsl:function name="xfc:kt-label" as="xs:string">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="if (exists($e/label[1]/(@ref | @bind)))
                          then concat('store.label(', xfc:kt-key($e), ', &quot;&quot;)')
                          else xfc:kt-string(string(($e/label/@text, $e/@key)[1]))"/>
  </xsl:function>

  <!-- Whether the form handles DOMActivate on E (an action listening for
       it): its IME action is then Go. -->
  <xsl:function name="xfc:kt-activates-p" as="xs:boolean">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="exists($e/action//listen[@event eq 'DOMActivate'])"/>
  </xsl:function>

  <!-- STATEMENT wrapped in Hinted when E has a rendering hint. -->
  <xsl:function name="xfc:kt-hinted" as="xs:string">
    <xsl:param name="e" as="element()"/>
    <xsl:param name="statement" as="xs:string"/>
    <xsl:variable name="hint" select="xfc:sr-hint($e)"/>
    <xsl:sequence select="if (exists($hint))
                          then concat('Hinted(', xfc:kt-string($hint), ', ', xfc:kt-key($e), ') { ', $statement, ' }')
                          else $statement"/>
  </xsl:function>

  <!-- ===================================================== ENTRY -->

  <xsl:template match="/">
    <xsl:choose>
      <xsl:when test="$part eq 'conformance'"><xsl:call-template name="conformance"/></xsl:when>
      <xsl:otherwise>
        <xsl:value-of select="concat('// Generated by xforms/emit/compose.xsl from the compiled form ', $ir/@source-hash,
                                     ' (compiler ', $ir/@compiler-hash, '). Do not edit.', $nl)"/>
        <xsl:choose>
          <xsl:when test="$part eq 'runtime'"><xsl:call-template name="runtime"/></xsl:when>
          <xsl:otherwise><xsl:call-template name="view"/></xsl:otherwise>
        </xsl:choose>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>

  <xsl:template name="conformance">
    <xsl:result-document method="xml" indent="yes">
      <conformance target="compose">
        <xsl:for-each select="$ir/ui//(control | group | repeat | switch)">
          <element key="{@key}" kind="{(@kind, local-name())[1]}"
                   in-repeat="{exists(ancestor::template[parent::repeat])}">
            <xsl:variable name="why" select="xfc:kt-unemitted(.)"/>
            <xsl:variable name="limits" select="xfc:kt-limitations(.)"/>
            <xsl:attribute name="status" select="if (exists($why)) then 'not-emitted' else if (exists($limits)) then 'limited' else 'emitted'"/>
            <xsl:for-each select="($why, $limits)"><reason text="{.}"/></xsl:for-each>
          </element>
        </xsl:for-each>
        <xsl:for-each select="$common-limitations"><common text="{.}"/></xsl:for-each>
      </conformance>
    </xsl:result-document>
  </xsl:template>

  <!-- ===================================================== THE VIEW -->

  <xsl:template name="view">
    <xsl:variable name="body" as="xs:string">
      <xsl:choose>
        <xsl:when test="$navigation">
          <xsl:variable name="initial" select="string(($navigation/case[@selected eq 'true'], $navigation/case)[1]/@key)"/>
          <xsl:variable name="backs" select="$navigation/case[*[xfc:sr-back-p(.)]]"/>
          <xsl:sequence select="concat(
            xfc:kt-lines(4, (concat('val case = store.case(initial = ', xfc:kt-string($initial), ')'),
                             if (exists($backs))
                             then ('// each case''s back trigger (appearance sr:back): the arrow and the system back',
                                   'val back: String? = when (case) {',
                                   $backs ! concat('    ', xfc:kt-string(@key), ' -> ', xfc:kt-key((*[xfc:sr-back-p(.)])[1])),
                                   '    else -> null',
                                   '}')
                             else 'val back: String? = null',
                             concat('XNavigation(store, title, case, initial = ', xfc:kt-string($initial), ', back = back) {'))),
            string-join(xfc:kt-rows($ir/ui/*, 8), ''),
            xfc:kt-lines(4, '}'))"/>
        </xsl:when>
        <xsl:otherwise>
          <xsl:sequence select="concat(xfc:kt-lines(4, 'XForm(title) {'),
                                       string-join(xfc:kt-rows($ir/ui/*, 8), ''),
                                       xfc:kt-lines(4, '}'))"/>
        </xsl:otherwise>
      </xsl:choose>
    </xsl:variable>
    <xsl:value-of select="concat('package ', $package, $nl, $nl,
                                 'import androidx.compose.runtime.Composable', $nl, $nl,
                                 '/** The name the form is served under (selvedge-remote''s SERVE-FORM). */', $nl,
                                 'const val ', $name, 'RemoteName = ', xfc:kt-string($remote-name), $nl, $nl,
                                 '/** The form''s view: every control bound live to its store (compose.xsl). */', $nl,
                                 '@Composable', $nl,
                                 'fun ', $name, '(store: FormStore, title: String = ', xfc:kt-string($title), ') {', $nl,
                                 $body,
                                 '}', $nl)"/>
  </xsl:template>

  <!-- The statements of ELEMENTS at INDENT. -->
  <xsl:function name="xfc:kt-rows" as="xs:string*">
    <xsl:param name="elements" as="element()*"/>
    <xsl:param name="indent" as="xs:integer"/>
    <xsl:apply-templates select="$elements" mode="kt">
      <xsl:with-param name="indent" select="$indent" tunnel="yes"/>
    </xsl:apply-templates>
  </xsl:function>

  <!-- The navigation switch: its cases, by the selected one. -->
  <xsl:template match="switch[. is $navigation]" mode="kt" as="xs:string">
    <xsl:param name="indent" tunnel="yes"/>
    <xsl:sequence select="concat(
      xfc:kt-lines($indent, ('XCases(case) { c ->', '    when (c) {')),
      string-join(case ! concat(xfc:kt-lines($indent + 8, concat(xfc:kt-string(@key), ' -> {')),
                                string-join(xfc:kt-rows(*, $indent + 12), ''),
                                xfc:kt-lines($indent + 8, '}')), ''),
      xfc:kt-lines($indent, ('        else -> {}', '    }', '}')))"/>
  </xsl:template>

  <xsl:template match="control[@kind = ('input', 'secret', 'textarea')]" mode="kt" as="xs:string">
    <xsl:param name="indent" tunnel="yes"/>
    <xsl:sequence select="xfc:kt-lines($indent, xfc:kt-hinted(., concat(
      'XInput(store, ', xfc:kt-key(.), ', label = ', xfc:kt-label(.),
      if (alert/@text) then concat(', alert = ', xfc:kt-string(string(alert[1]/@text))) else '',
      if (@kind eq 'secret') then ', secret = true' else '',
      if (@kind eq 'textarea') then ', multiline = true' else '',
      if (@kind ne 'textarea' and xfc:kt-activates-p(.)) then ', activates = true' else '',
      if (@incremental eq 'true') then ', incremental = true' else '',
      (: capitalization and correction only when the inputmode asks
         (selvedge-rendering.xsl's TEXT INPUT) :)
      if (xfc:sr-capitalization(.) ne 'none')
      then concat(', capitalization = ', xfc:kt-string(xfc:sr-capitalization(.)))
      else '',
      if (xfc:sr-predict-p(.)) then ', predict = true' else '',
      ')')))"/>
  </xsl:template>

  <xsl:template match="control[@kind eq 'output']" mode="kt" as="xs:string">
    <xsl:param name="indent" tunnel="yes"/>
    <xsl:sequence select="xfc:kt-lines($indent, xfc:kt-hinted(., concat('XOutput(store, ', xfc:kt-key(.), ', label = ', xfc:kt-label(.), ')')))"/>
  </xsl:template>

  <xsl:template match="control[@kind eq 'range']" mode="kt" as="xs:string">
    <xsl:param name="indent" tunnel="yes"/>
    <xsl:sequence select="xfc:kt-lines($indent, (xfc:kt-limitations(.) ! concat('// limitation: ', .),
      xfc:kt-hinted(., concat('XRange(store, ', xfc:kt-key(.), ', label = ', xfc:kt-label(.),
                              ', start = ', xfc:kt-float(@start, '0f'), ', end = ', xfc:kt-float(@end, '1f'),
                              ', step = ', xfc:kt-float(@step, '0f'), ')'))))"/>
  </xsl:template>

  <xsl:template match="control[@kind eq 'select1'][xfc:sr-segmented-p(.)]" mode="kt" as="xs:string">
    <xsl:param name="indent" tunnel="yes"/>
    <xsl:sequence select="xfc:kt-lines($indent, xfc:kt-hinted(., concat(
      'XSegmented(store, ', xfc:kt-key(.), ', label = ', xfc:kt-label(.), ', items = listOf(',
      string-join(item ! concat(xfc:kt-string(string(value/@text)), ' to ', xfc:kt-string(string(label/@text))), ', '),
      '))')))"/>
  </xsl:template>

  <!-- a trigger; a navigation case's back trigger is the arrow instead -->
  <xsl:template match="control[@kind eq 'trigger']" mode="kt" as="xs:string">
    <xsl:param name="indent" tunnel="yes"/>
    <xsl:sequence select="xfc:kt-lines($indent,
      if (xfc:sr-back-p(.) and parent::case/parent::switch is $navigation)
      then concat('// ', @key, ': the back button (appearance sr:back)')
      else xfc:kt-hinted(., concat('XTrigger(store, ', xfc:kt-key(.), ', label = ', xfc:kt-label(.), ')')))"/>
  </xsl:template>

  <xsl:template match="control[@kind eq 'submit']" mode="kt" as="xs:string">
    <xsl:param name="indent" tunnel="yes"/>
    <xsl:sequence select="xfc:kt-lines($indent, xfc:kt-hinted(., concat('XSubmit(store, ', xfc:kt-key(.), ', label = ', xfc:kt-label(.), ')')))"/>
  </xsl:template>

  <xsl:template match="group" mode="kt" as="xs:string">
    <xsl:param name="indent" tunnel="yes"/>
    <xsl:sequence select="concat(
      xfc:kt-lines($indent, concat('XGroup(store, ', xfc:kt-key(.), ', label = ',
                                   if (label) then xfc:kt-label(.) else '&quot;&quot;',
                                   ', bound = ', if (@bind | @ref) then 'true' else 'false', ') {')),
      string-join(xfc:kt-rows(*, $indent + 4), ''),
      xfc:kt-lines($indent, '}'))"/>
  </xsl:template>

  <!-- not emitted: said where it would have been, never silently thinned -->
  <xsl:template match="control | repeat | switch" mode="kt" as="xs:string">
    <xsl:param name="indent" tunnel="yes"/>
    <xsl:sequence select="xfc:kt-lines($indent, concat('// not emitted: ', (@kind, local-name())[1], ' ', @key, ': ', xfc:kt-unemitted(.)))"/>
  </xsl:template>

  <!-- the IR's own children of a control or group that are not UI -->
  <xsl:template match="*" mode="kt" as="xs:string*"/>

  <!-- ===================================================== RUNTIME -->

  <xsl:template name="runtime">
    <xsl:value-of select="concat('@file:OptIn(androidx.compose.material3.ExperimentalMaterial3Api::class)', $nl, $nl,
                                 'package ', $package, $nl)"/>
    <xsl:text>
import android.os.Handler
import android.os.Looper
import android.util.Log
import androidx.activity.compose.BackHandler
import androidx.compose.animation.AnimatedContent
import androidx.compose.animation.fadeIn
import androidx.compose.animation.fadeOut
import androidx.compose.animation.togetherWith
import androidx.compose.foundation.layout.Arrangement
import androidx.compose.foundation.layout.Column
import androidx.compose.foundation.layout.fillMaxSize
import androidx.compose.foundation.layout.fillMaxWidth
import androidx.compose.foundation.layout.padding
import androidx.compose.foundation.rememberScrollState
import androidx.compose.foundation.text.KeyboardActions
import androidx.compose.foundation.text.KeyboardOptions
import androidx.compose.foundation.verticalScroll
import androidx.compose.material3.Button
import androidx.compose.material3.IconButton
import androidx.compose.material3.MaterialTheme
import androidx.compose.material3.OutlinedTextField
import androidx.compose.material3.Scaffold
import androidx.compose.material3.SegmentedButton
import androidx.compose.material3.SegmentedButtonDefaults
import androidx.compose.material3.SingleChoiceSegmentedButtonRow
import androidx.compose.material3.Slider
import androidx.compose.material3.Text
import androidx.compose.material3.TopAppBar
import androidx.compose.runtime.Composable
import androidx.compose.runtime.getValue
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.setValue
import androidx.compose.runtime.staticCompositionLocalOf
import androidx.compose.ui.Modifier
import androidx.compose.ui.focus.onFocusChanged
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.platform.LocalFocusManager
import androidx.compose.ui.platform.testTag
import androidx.compose.ui.semantics.contentDescription
import androidx.compose.ui.semantics.semantics
import androidx.compose.ui.semantics.testTagsAsResourceId
import androidx.compose.ui.text.input.ImeAction
import androidx.compose.ui.text.input.KeyboardCapitalization
import androidx.compose.ui.text.input.PasswordVisualTransformation
import androidx.compose.ui.text.input.VisualTransformation
import androidx.compose.ui.unit.dp
import okhttp3.OkHttpClient
import okhttp3.Request
import okhttp3.Response
import okhttp3.WebSocket
import okhttp3.WebSocketListener
import org.json.JSONArray
import org.json.JSONObject

/** A node's validity of three (form partial validation): valid; pending,
 *  which a later insertion can still satisfy; invalid, which only a change
 *  to what was written can. */
enum class Validity {
    VALID, PENDING, INVALID;

    companion object {
        /** KEYValidity's spelling. */
        fun served(text: String?): Validity = when (text) {
            "pending" -&gt; PENDING
            "invalid" -&gt; INVALID
            else -&gt; VALID
        }
    }
}

/** The form as the server serves it: the object watched as NAME, its keys
 *  (KEY, KEYRelevant, KEYReadonly, KEYValidity, KEYHint, KEYLabel,
 *  KEYIndex, submittable) as the latest values and changed messages give
 *  them; NAME.navigator's stack; and what the user has written and not yet
 *  sent (XForms 1.1 §8.1.2: a control that is not incremental sends on
 *  its IME action, when it loses focus, or at the next activation). A value
 *  sent is shown at once, until the server says otherwise. */
class FormStore(val name: String) {
    var session: RemoteSession? = null
    private var form by mutableStateOf(mapOf&lt;String, Any?&gt;())
    private var scenes by mutableStateOf(listOf&lt;String&gt;())
    private var stack: JSONArray? = null
    private var edits by mutableStateOf(mapOf&lt;String, String&gt;())
    private val unsent = mutableSetOf&lt;String&gt;()

    /** A values message: the whole object CONTROLLER. */
    fun values(controller: String, values: JSONObject) {
        if (controller == name) {
            form = values.keys().asSequence().associateWith { values.get(it) }
        } else if (controller == "$name.navigator") {
            navigate(values.opt("stack"))
        }
    }

    /** A changed message: one KEY of CONTROLLER. */
    fun changed(controller: String, key: String, value: Any?) {
        if (controller == name) {
            form = form + (key to value)
        } else if (controller == "$name.navigator" &amp;&amp; key == "stack") {
            navigate(value)
        }
    }

    private fun navigate(value: Any?) {
        val s = value as? JSONArray ?: JSONArray()
        stack = s
        scenes = (0 until s.length()).map { s.getJSONObject(it).optString("scene") }
    }

    private fun flag(key: String, default: Boolean): Boolean = form[key] as? Boolean ?: default
    private fun text(key: String): String = when (val v = form[key]) {
        null, JSONObject.NULL -&gt; ""
        is String -&gt; v
        else -&gt; v.toString()
    }

    fun value(key: String): String = edits[key] ?: text(key)
    fun relevant(key: String): Boolean = flag("${key}Relevant", true)
    fun readonly(key: String): Boolean = flag("${key}Readonly", false)
    fun validity(key: String): Validity = Validity.served(form["${key}Validity"] as? String)
    fun hint(key: String): String = text("${key}Hint")
    fun label(key: String, fixed: String): String = (form["${key}Label"] as? String) ?: fixed
    fun index(key: String): Int = (form["${key}Index"] as? Number)?.toInt() ?: -1
    val submittable: Boolean get() = flag("submittable", false)

    /** The case shown: the navigator's top scene, Form-CASE; INITIAL until
     *  the stack has arrived. */
    fun case(initial: String): String = scenes.lastOrNull()?.removePrefix("Form-") ?: initial

    /** KEY's value written: shown at once, sent now when INCREMENTAL. */
    fun write(key: String, value: String, incremental: Boolean) {
        edits = edits + (key to value)
        if (incremental) {
            unsent += key
            send(key)
        } else {
            unsent += key
        }
    }

    /** KEY's written value sent, as the user's input (set KEY). */
    fun send(key: String) {
        if (unsent.remove(key)) {
            val v = edits[key] ?: return
            form = form + (key to v)
            edits = edits - key
            session?.set(name, key, v)
        }
    }

    /** DOMActivate on a control: invoke ACTION (a trigger's KEY, an input's
     *  KEYActivate), its written values sent first. */
    fun activate(action: String) {
        for (k in unsent.sorted()) send(k)
        session?.invoke(name, action)
    }

    /** A select1's item chosen: KEYIndex, its position from 0. */
    fun choose(key: String, index: Int) {
        form = form + ("${key}Index" to index)
        session?.set(name, "${key}Index", index)
    }

    /** The user going back: the stack one shorter, which the server answers
     *  by activating the case's back trigger. */
    fun back() {
        val s = stack ?: return
        if (s.length() &lt; 2) return
        val shorter = JSONArray()
        for (i in 0 until s.length() - 1) shorter.put(s.get(i))
        for (k in unsent.sorted()) send(k)
        session?.set("$name.navigator", "stack", shorter)
    }
}

/** The connection to a selvedge-remote server: a WebSocket carrying one
 *  JSON object per text frame. Says hello, watches the form and its
 *  navigator, and reconnects a second after the link fails, watching
 *  again (each watch answers with the whole object). */
class RemoteSession(
    private val store: FormStore,
    private val url: String = "ws://10.0.2.2:7360/",
    private val client: String = "xforms-compose",
) : WebSocketListener() {
    private val http = OkHttpClient()
    private val main = Handler(Looper.getMainLooper())
    private var socket: WebSocket? = null

    fun start() {
        store.session = this
        socket = http.newWebSocket(Request.Builder().url(url).build(), this)
    }

    private fun send(message: JSONObject) {
        socket?.send(message.toString())
    }

    fun set(controller: String, key: String, value: Any) =
        send(JSONObject().put("type", "set").put("controller", controller).put("key", key).put("value", value))

    fun invoke(controller: String, action: String) =
        send(JSONObject().put("type", "invoke").put("controller", controller).put("action", action).put("arguments", JSONArray()))

    override fun onOpen(webSocket: WebSocket, response: Response) {
        Log.i("RemoteSession", "$url: open, watching ${store.name}")
        webSocket.send(JSONObject().put("type", "hello").put("client", client).put("follow", false).put("traits", JSONObject()).toString())
        for (name in listOf(store.name, "${store.name}.navigator")) {
            webSocket.send(JSONObject().put("type", "watch").put("controller", name).toString())
        }
    }

    override fun onMessage(webSocket: WebSocket, text: String) {
        if (Log.isLoggable("RemoteSession", Log.DEBUG)) Log.d("RemoteSession", text)
        val m = JSONObject(text)
        val controller = m.optString("controller")
        when (m.optString("type")) {
            "values" -&gt; {
                val values = m.getJSONObject("values")
                main.post { store.values(controller, values) }
            }
            "changed" -&gt; {
                val key = m.getString("key")
                val value = m.opt("value")
                main.post { store.changed(controller, key, value) }
            }
        }
    }

    override fun onFailure(webSocket: WebSocket, t: Throwable, response: Response?) {
        Log.w("RemoteSession", "$url: ${t.message}; again in a second")
        main.postDelayed({ start() }, 1000)
    }
}

/** Where a rendering hint goes (urn:selvedge:rendering, the porting spec's
 *  vocabulary): the app provides one through LocalXFormsRendering; the
 *  default renders the control unchanged. */
interface XFormsRendering {
    @Composable
    fun Hinted(hint: String, key: String, content: @Composable () -&gt; Unit) {
        content()
    }
}

val LocalXFormsRendering = staticCompositionLocalOf&lt;XFormsRendering&gt; { object : XFormsRendering {} }

@Composable
fun Hinted(hint: String, key: String, content: @Composable () -&gt; Unit) {
    LocalXFormsRendering.current.Hinted(hint, key, content)
}

/** A screen: the top bar (its back arrow when BACK is given), the form's
 *  controls in a scrolling column below. Test tags are resource ids. */
@Composable
fun XScreen(title: String, back: (() -&gt; Unit)?, backTag: String, content: @Composable () -&gt; Unit) {
    Scaffold(
        modifier = Modifier.semantics { testTagsAsResourceId = true },
        topBar = {
            TopAppBar(
                title = { Text(title) },
                navigationIcon = {
                    if (back != null) {
                        IconButton(onClick = back, modifier = Modifier.testTag(backTag).semantics { contentDescription = "Back" }) {
                            Text("←", style = MaterialTheme.typography.titleLarge)
                        }
                    }
                },
            )
        },
    ) { padding -&gt;
        Column(
            Modifier.padding(padding).fillMaxSize().verticalScroll(rememberScrollState())
                .padding(horizontal = 20.dp, vertical = 16.dp),
            verticalArrangement = Arrangement.spacedBy(16.dp),
        ) { content() }
    }
}

/** A form without navigation: one screen. */
@Composable
fun XForm(title: String, content: @Composable () -&gt; Unit) = XScreen(title, null, "", content)

/** A top-level switch as navigation: the screen shows CASE, the
 *  navigator's top case. BACK, the case's back trigger, makes the arrow
 *  and the system back go back (FormStore.back); a case without one, other
 *  than the INITIAL case, consumes the system back and stays (Android
 *  cannot hide it); on the initial case without one, back leaves the app,
 *  as Android's back does. */
@Composable
fun XNavigation(store: FormStore, title: String, case: String, initial: String, back: String?, content: @Composable () -&gt; Unit) {
    BackHandler(enabled = back != null || case != initial) { if (back != null) store.back() }
    XScreen(title, back?.let { { store.back() } }, "xf-$back-button", content)
}

/** The selected case's controls, cross-faded as the case changes. */
@Composable
fun XCases(case: String, content: @Composable (String) -&gt; Unit) {
    AnimatedContent(targetState = case, transitionSpec = { fadeIn() togetherWith fadeOut() }, label = "case") { c -&gt;
        Column(verticalArrangement = Arrangement.spacedBy(16.dp)) { content(c) }
    }
}

/** A field's supporting text: the alert while invalid, else the model's
 *  orientation hint; none when both are empty. */
fun supporting(key: String, validity: Validity, hint: String, alert: String): (@Composable () -&gt; Unit)? {
    val showAlert = validity == Validity.INVALID &amp;&amp; alert.isNotEmpty()
    val text = if (showAlert) alert else hint
    if (text.isEmpty()) return null
    val tag = if (showAlert) "xf-$key-alert" else "xf-$key-hint"
    val content: @Composable () -&gt; Unit = { Text(text, Modifier.testTag(tag)) }
    return content
}

/** input, secret, textarea: a text field; an input's or secret's IME
 *  action sends its value and invokes KEYActivate (DOMActivate), whether
 *  or not the form listens for it, then ends editing, putting the keyboard
 *  away (view state: the porting spec's Text Input). It capitalizes
 *  ("characters", "words", "sentences") and corrects what is typed only
 *  when the inputmode asks (capitalization, predict). */
@Composable
fun XInput(
    store: FormStore, key: String, label: String, alert: String = "", secret: Boolean = false,
    multiline: Boolean = false, activates: Boolean = false, incremental: Boolean = false,
    capitalization: String = "none", predict: Boolean = false,
) {
    if (!store.relevant(key)) return
    val validity = store.validity(key)
    val focus = LocalFocusManager.current
    val activate = {
        store.send(key)
        store.activate("${key}Activate")
        focus.clearFocus()
    }
    OutlinedTextField(
        value = store.value(key),
        onValueChange = { store.write(key, it, incremental) },
        modifier = Modifier.fillMaxWidth().testTag("xf-$key-field").onFocusChanged { if (!it.isFocused) store.send(key) },
        enabled = !store.readonly(key),
        label = { Text(label) },
        supportingText = supporting(key, validity, store.hint(key), alert),
        isError = validity == Validity.INVALID,
        visualTransformation = if (secret) PasswordVisualTransformation() else VisualTransformation.None,
        keyboardOptions = KeyboardOptions(
            capitalization = when (capitalization) {
                "characters" -> KeyboardCapitalization.Characters
                "words" -> KeyboardCapitalization.Words
                "sentences" -> KeyboardCapitalization.Sentences
                else -> KeyboardCapitalization.None
            },
            autoCorrectEnabled = predict,
            imeAction = if (multiline) ImeAction.Default else if (activates) ImeAction.Go else ImeAction.Done,
        ),
        keyboardActions = KeyboardActions(onGo = { activate() }, onDone = { activate() }),
        singleLine = !multiline,
        minLines = if (multiline) 3 else 1,
    )
}

/** output: its label and value. */
@Composable
fun XOutput(store: FormStore, key: String, label: String) {
    if (!store.relevant(key)) return
    Column(Modifier.fillMaxWidth()) {
        if (label.isNotEmpty()) Text(label, Modifier.testTag("xf-$key-label"), style = MaterialTheme.typography.labelLarge)
        Text(
            store.value(key), Modifier.testTag("xf-$key-value"), style = MaterialTheme.typography.titleMedium,
            color = if (store.validity(key) == Validity.INVALID) MaterialTheme.colorScheme.error else Color.Unspecified,
        )
    }
}

/** range: its label and a slider; a value written as XPath writes a number. */
@Composable
fun XRange(store: FormStore, key: String, label: String, start: Float, end: Float, step: Float) {
    if (!store.relevant(key)) return
    val v = store.value(key).toFloatOrNull() ?: start
    Column(Modifier.fillMaxWidth()) {
        Text(label, Modifier.testTag("xf-$key-label"), style = MaterialTheme.typography.labelLarge)
        Slider(
            value = v.coerceIn(start, end),
            onValueChange = { x -&gt;
                val n = Math.round(x)
                store.write(key, if (x == n.toFloat()) n.toString() else x.toString(), incremental = true)
            },
            valueRange = start..end,
            steps = if (step &gt; 0f) maxOf(0, Math.round((end - start) / step) - 1) else 0,
            enabled = !store.readonly(key),
            modifier = Modifier.fillMaxWidth().testTag("xf-$key-slider"),
        )
    }
}

/** select1 of a few fixed items: a segmented button row, the selected
 *  item KEYIndex. ITEMS are (value, label), in the form's order. */
@Composable
fun XSegmented(store: FormStore, key: String, label: String, items: List&lt;Pair&lt;String, String&gt;&gt;) {
    if (!store.relevant(key)) return
    val hint = store.hint(key)
    Column(Modifier.fillMaxWidth(), verticalArrangement = Arrangement.spacedBy(6.dp)) {
        if (label.isNotEmpty()) Text(label, Modifier.testTag("xf-$key-label"), style = MaterialTheme.typography.labelLarge)
        SingleChoiceSegmentedButtonRow(Modifier.fillMaxWidth().testTag("xf-$key-segments")) {
            items.forEachIndexed { i, (_, text) -&gt;
                SegmentedButton(
                    selected = store.index(key) == i,
                    onClick = { store.choose(key, i) },
                    shape = SegmentedButtonDefaults.itemShape(index = i, count = items.size),
                    modifier = Modifier.testTag("xf-$key-segment-${i + 1}"),
                    enabled = !store.readonly(key),
                    label = { Text(text) },
                )
            }
        }
        if (hint.isNotEmpty()) Text(hint, Modifier.testTag("xf-$key-hint"), style = MaterialTheme.typography.bodySmall)
    }
}

/** trigger: a button invoking KEY, hidden while not relevant; never
 *  disabled by readonly (XForms 1.1 §8.1.8: "the readonly model item
 *  property of a bound data node does not affect whether or not the
 *  trigger can be activated"; a bound trigger's node is often calculated,
 *  so readonly). */
@Composable
fun XTrigger(store: FormStore, key: String, label: String) {
    if (!store.relevant(key)) return
    Button(onClick = { store.activate(key) }, modifier = Modifier.fillMaxWidth().testTag("xf-$key-button")) {
        Text(label)
    }
}

/** submit: a button invoking KEY, enabled while submittable. */
@Composable
fun XSubmit(store: FormStore, key: String, label: String) {
    if (!store.relevant(key)) return
    Button(onClick = { store.activate(key) }, modifier = Modifier.fillMaxWidth().testTag("xf-$key-button"), enabled = store.submittable) {
        Text(label)
    }
}

/** group: its label, then its controls; not composed while a bound group
 *  is not relevant. */
@Composable
fun XGroup(store: FormStore, key: String, label: String, bound: Boolean, content: @Composable () -&gt; Unit) {
    if (bound &amp;&amp; !store.relevant(key)) return
    Column(Modifier.fillMaxWidth().testTag("xf-$key-row"), verticalArrangement = Arrangement.spacedBy(16.dp)) {
        if (label.isNotEmpty()) Text(label, Modifier.testTag("xf-$key-label"), style = MaterialTheme.typography.titleMedium)
        content()
    }
}
</xsl:text>
  </xsl:template>

</xsl:stylesheet>
