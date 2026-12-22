<?xml version="1.0" encoding="UTF-8"?>
<!-- xforms/emit/uikit.xsl — THE UIKIT STORYBOARD EMITTER, first slice
     (2026-10-22; for selvedge-remote, which serves the FormModel to its
     clients: selvedge-studio/BACKLOG.md's XForms pipeline entry, in that
     repository).

     INPUT: the compiled-form IR (compiled-form.rnc), and nothing else, as
     every emitter (the note's §4.4).
     OUTPUT, by $output:
       storyboard   an iOS storyboard for the form: one scene, whose views
                    are bound to the served FormModel by SelvedgeRemote's
                    runtime attributes, so it names no class of its own and
                    needs no app build: a client loads it as it is (hot swap)
       conformance  the emitter's report on itself, as the other emitters'
                    (xforms/src/conformance.lisp)

     UIKit has no Cocoa bindings, so where appkit.xsl writes controllers and
     bindings this writes the SelvedgeRemote binder's attributes. Every class
     named is the SelvedgeRemote package's (customModule="SelvedgeRemote"):
     the scene a RemoteViewController, the model a RemoteObjectController
     watching the object served as $remote-name.

     THE KEYS, served by selvedge-remote/xforms (one per control, named by
     xfc:uk-key, which spells a key as appkit.xsl's xfc:ak-kvc does):
       KEY            a control's value: bindKeyPath
       KEYRelevant    the control's row: bindRelevantKeyPath (hidden while
                      false; the stack closes up over it)
       KEYReadonly    the field: bindReadonlyKeyPath (disabled while true)
       KEYValidity    the field: bindValidityKeyPath (its text colour,
                      pending never the error colour)
       KEYHint        a label under the field: bindKeyPath
       KEYLabel       a label from the data (label ref or bind): the
                      control's label, or a button's title, bindKeyPath
       KEYBy          a caption at the foot of each control's row: who else
                      is changing it (selvedge-remote/xforms), empty when
                      nobody is
       submittable    a submit button: bindEnabledKeyPath
       xformsInstance with $inspect, below the form: the instance as it is
                      now
     A trigger is a button whose bindAction is its key; a bound one's row is
     hidden while it is not relevant (KEYRelevant). An input or secret's
     field invokes the action KEYActivate on Return (UIKit's
     primaryActionTriggered): XForms 1.1 §4.4.12's DOMActivate on the input.

     A RENDERING HINT (2026-10-26): an input's, secret's or trigger's
     appearance in the namespace urn:selvedge:rendering, other than back,
     is passed to its view as the runtime attribute bindHint, its local
     name (map, map-street, ...): what each means is
     selvedge-remote/spec/rendering.xml's, and the app's.

     A SWITCH (2026-10-26, selvedge-remote; directive David: interaction and
     navigation expressed in pure XForms, so that a session can be replayed
     against an oracle): one top-level switch is navigation. Each case is a
     scene of its own, identified as Form-CASEKEY, holding the controls
     around the switch with the case's in its place; the storyboard starts
     with a RemoteNavigationController watching $remote-name.navigator,
     whose root is the initially selected case. The server makes the stack
     from the switch's selected case and answers the user's going back by
     activating the case's back trigger: a trigger with appearance
     sr:back (urn:selvedge:rendering), which is therefore not drawn as a
     button; a case without one hides its back button. Every id in a case's
     scene takes the case's key as a suffix (mode xfc:uk-rename), so the
     scenes, made by one template, never share an id.

     THE SCENE: a scroll view, vertical only, holding the form's stack (560
     points wide where there is room, within 20-point margins where there is
     not), the storyboard's $version under it and the app's below that (the
     key appVersion of the client's own "session" object), and with $inspect
     what is behind the form below them (960 wide where there is room).

     THE SHAPES, the only ones emitted:
       input, secret  a row: label, text field (secure for secret), hint
       textarea       the same, one line (limitation: the binder binds no
                      text view yet)
       output         a row: label, value
       range          a row: label; the slider below, the row's whole width;
                      hint. The slider is bound to KEYPosition, so the view
                      model can tell where it is from what the model holds
                      (the range's transform, and who sees a drag, are the
                      view model's). It takes the range's start and end. A
                      range of whole numbers (2 to 41 of them) has a mark
                      over the slider for each value, the one over the thumb
                      showing it. No value label or stepper (a designer's
                      choice, not a slider's standard); without a start or
                      end, UIKit's 0 to 1
       select1        of two to five fixed items (no itemset): a row: label,
                      a segmented control of the items, bound to KEYIndex;
                      hint (2026-10-26: every choice visible at once)
       trigger        a button
       submit         a button enabled by submittable (limitation: the
                      submission is not run)
       group          its label, then its controls; its row's relevance
                      when it is bound
     Every other UI element is NOT emitted, and the storyboard says so in a
     comment where it would have been, with its reason (a form is never
     silently thinned, as appkit.xsl's manifest says).

     THE ROW STYLE (form-layout.xsl decides it; the IR does not change).
     A "row" above is one of:
       beside   one line, at least 44 points tall (xf-KEY-line): the label
                (Body) leading, the value trailing; then the hint. For a
                short value: an input or secret with a label of 20
                characters or fewer, a labelled output, a segmented
                select1 of at most 3 short items
       value    an unlabeled output: the value alone on that line (the
                old layout showed its key as a label)
       above    the label (Headline) over the value, then the hint. For a
                long value: a textarea, a range, a long label, a segmented
                select1 too wide to share a line
     The author's appearance xfl:above or xfl:beside on a control wins
     (urn:cl-xml-vocabularies:xforms-layout). A button is at least 44
     points tall; a group's rows are 8 points apart (16 before). Why each
     choice, citing the catalogue or Apple's guidance, is form-layout.xsl's
     header. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:xfc="urn:cl-xml-vocabularies:xforms-compiler"
    exclude-result-prefixes="#all">

  <xsl:output method="xml" encoding="UTF-8" indent="yes"/>

  <!-- storyboard | conformance -->
  <xsl:param name="output" as="xs:string" select="'storyboard'"/>
  <!-- the name the FormModel is served under (selvedge-remote/xforms'
       SERVE-FORM) -->
  <xsl:param name="remote-name" as="xs:string" select="'form'"/>
  <!-- a token naming this storyboard's marker: when given, the scene holds a
       RemoteObjectController named "ui@TOKEN", bound to its stack, which a
       client of any build watches as the scene appears, so the server learns
       which storyboard each client shows (selvedge-remote's PUBLISH-MARKER) -->
  <xsl:param name="marker" as="xs:string" select="''"/>
  <!-- the scene's title, shown above the form -->
  <xsl:param name="title" as="xs:string" select="''"/>
  <!-- the storyboard's own version, as the developer reads it (e.g. "booking
       1.2.0"): written under the form, so the scene says what it is -->
  <xsl:param name="version" as="xs:string" select="''"/>
  <!-- 'yes': below the form, what is behind it, as text the served form
       gives: its instance as it is now (xformsInstance) -->
  <xsl:param name="inspect" as="xs:string" select="'no'"/>
  <!-- 'yes': a long press on a control selects it (the form's action
       select:KEY), and under the form a panel shows the selected control's
       settings, bound to the client's own "selection" object -->
  <xsl:param name="select" as="xs:string" select="'no'"/>
  <!-- the Xcode targeted: 25098 is Xcode 27.1, as appkit.xsl's -->
  <xsl:param name="tools-version" as="xs:string" select="'25098'"/>
  <xsl:param name="plugin-version" as="xs:string" select="'25073'"/>

  <xsl:variable name="ir" select="/compiled-form"/>

  <!-- The switch emitted as navigation (A SWITCH, above), or nothing. -->
  <xsl:variable name="navigation" select="$ir/ui/switch[1]"/>

  <!-- The selvedge rendering vocabulary, the segmented select1 and the
       served keys' spelling, shared with compose.xsl (internal record of 2026-10-26 C2,
       2026-10-26: moved there unchanged, one owner for both native
       emitters). -->
  <xsl:include href="selvedge-rendering.xsl"/>

  <!-- The row style (form-layout.xsl, one owner for every emitter and the
       pre-flight estimate): a short value beside its label, a long one
       below it. -->
  <xsl:include href="form-layout.xsl"/>

  <!-- A select1 shown as a segmented control (xfc:sr-segmented-p). -->
  <xsl:function name="xfc:uk-segmented-p" as="xs:boolean">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="xfc:sr-segmented-p($e)"/>
  </xsl:function>

  <!-- E's rendering hint (xfc:sr-hint); the view gets it as bindHint. -->
  <xsl:function name="xfc:uk-hint" as="xs:string?">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="xfc:sr-hint($e)"/>
  </xsl:function>

  <!-- A case's back trigger (xfc:sr-back-p). -->
  <xsl:function name="xfc:uk-back-p" as="xs:boolean">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="xfc:sr-back-p($e)"/>
  </xsl:function>

  <!-- ===================================================== NAMES (one owner) -->

  <!-- An IR key as a key-value coding key (xfc:sr-key, shared with
       compose.xsl): the same spelling as appkit.xsl's xfc:ak-kvc, and as
       selvedge-remote/xforms serves. -->
  <xsl:function name="xfc:uk-key" as="xs:string">
    <xsl:param name="key" as="xs:string"/>
    <xsl:sequence select="xfc:sr-key($key)"/>
  </xsl:function>

  <!-- An Interface Builder id for PART of the element with KEY: readable and
       stable across regenerations. -->
  <xsl:function name="xfc:uk-id" as="xs:string">
    <xsl:param name="key" as="xs:string"/>
    <xsl:param name="part" as="xs:string"/>
    <xsl:sequence select="concat('xf-', xfc:uk-key($key), '-', $part)"/>
  </xsl:function>

  <xsl:variable name="model-id" select="'xf-model'"/>

  <!-- ===================================================== SHAPES (one owner) -->

  <!-- Why E is not emitted, or nothing when it is. -->
  <xsl:function name="xfc:uk-unemitted" as="xs:string?">
    <xsl:param name="e" as="element()"/>
    <xsl:variable name="kind" select="($e/@kind, local-name($e))[1]"/>
    <xsl:sequence select="
      if (exists($e/ancestor::template[parent::repeat]))
        then 'inside a repeat: repeats wait for the collection controller'
      else if ($kind = ('input', 'secret', 'textarea', 'output', 'range', 'trigger', 'submit', 'group')) then ()
      else if (xfc:uk-segmented-p($e)) then ()
      else if ($kind = ('select1', 'select')) then 'a choice: choices wait for the collection controller'
      else if ($kind eq 'repeat') then 'repeats wait for the collection controller'
      else if ($kind eq 'switch') then
        (if ($e is $navigation) then ()
         else 'only one switch, at the top level, is emitted (as navigation)')
      else if ($kind eq 'upload') then 'upload is not emitted: no file picker is bound'
      else concat($kind, ' is not emitted')"/>
  </xsl:function>

  <!-- What an emitted E lacks. -->
  <xsl:function name="xfc:uk-limitations" as="xs:string*">
    <xsl:param name="e" as="element()"/>
    <xsl:variable name="kind" select="($e/@kind, local-name($e))[1]"/>
    <xsl:sequence select="
      if ($kind eq 'textarea') then 'one line: the binder binds no text view yet'
      else if ($kind eq 'submit') then 'the submission is not run: the button is enabled while nothing is pending or invalid'
      else if ($kind eq 'group' and empty($e/(@bind, @ref))) then 'an unbound group is its label only'
      else if ($kind eq 'range') then
        (if (empty($e/(@start, @end))) then 'no start or end: the slider runs from 0 to 1' else ())
      else ()"/>
  </xsl:function>

  <!-- How many ticks a range's slider shows: one for each value it can take
       when its start, end and step are whole numbers and there are between
       2 and 41 of them; else 0, no ticks. -->
  <xsl:function name="xfc:uk-ticks" as="xs:integer">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="
      if (every $a in ($e/@start, $e/@end, $e/@step) satisfies $a castable as xs:integer
          and count($e/(@start, @end, @step)) eq 3 and xs:integer($e/@step) gt 0)
      then (let $n := (xs:integer($e/@end) - xs:integer($e/@start)) idiv xs:integer($e/@step) + 1
            return if ($n ge 2 and $n le 41) then $n else 0)
      else 0"/>
  </xsl:function>

  <xsl:variable name="common-limitations" as="xs:string*"
      select="('incremental is not honoured yet: a value is sent as it is typed',
               'no delegate answers: readonly disables a field rather than refusing its editing')"/>

  <xsl:function name="xfc:uk-label" as="xs:string">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="if (exists(xfc:uk-label-key($e))) then ''
                          else string(($e/label/@text, $e/@key)[1])"/>
  </xsl:function>

  <!-- The key of E's label when it comes from the data (label ref or bind,
       XForms 1.1 §8.2.1): KEYLabel, served by selvedge-remote from the
       model's structure feed (form-targets.lisp's LABEL-LINES); else
       nothing, and the label is its fixed text. -->
  <xsl:function name="xfc:uk-label-key" as="xs:string?">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="if (exists($e/label[1]/(@ref | @bind))) then concat(xfc:uk-key($e/@key), 'Label') else ()"/>
  </xsl:function>

  <!-- ===================================================== ENTRY -->

  <xsl:template match="/">
    <xsl:choose>
      <xsl:when test="$output eq 'conformance'"><xsl:call-template name="conformance"/></xsl:when>
      <xsl:otherwise><xsl:call-template name="storyboard"/></xsl:otherwise>
    </xsl:choose>
  </xsl:template>

  <xsl:template name="conformance">
    <conformance target="uikit">
      <xsl:for-each select="$ir/ui//(control | group | repeat | switch)">
        <element key="{@key}" kind="{(@kind, local-name())[1]}"
                 in-repeat="{exists(ancestor::template[parent::repeat])}">
          <xsl:variable name="why" select="xfc:uk-unemitted(.)"/>
          <xsl:variable name="limits" select="xfc:uk-limitations(.)"/>
          <xsl:attribute name="status" select="if (exists($why)) then 'not-emitted' else if (exists($limits)) then 'limited' else 'emitted'"/>
          <xsl:attribute name="row" select="xfc:fl-row(.)"/>
          <xsl:for-each select="($why, $limits)"><reason text="{.}"/></xsl:for-each>
        </element>
      </xsl:for-each>
      <xsl:for-each select="$common-limitations"><common text="{.}"/></xsl:for-each>
    </conformance>
  </xsl:template>

  <!-- ===================================================== STORYBOARD -->

  <xsl:template name="storyboard">
    <document type="com.apple.InterfaceBuilder3.CocoaTouch.Storyboard.XIB" version="3.0"
              toolsVersion="{$tools-version}" targetRuntime="iOS.CocoaTouch" propertyAccessControl="none"
              useAutolayout="YES" useTraitCollections="YES" useSafeAreas="YES" colorMatched="YES"
              initialViewController="{if ($navigation) then 'xf-nav' else 'xf-scene'}">
      <xsl:comment> Generated by xforms/emit/uikit.xsl from the compiled form <xsl:value-of select="$ir/@source-hash"/> (compiler <xsl:value-of select="$ir/@compiler-hash"/>). Do not edit. </xsl:comment>
      <device id="iPad13_0rounded" orientation="landscape" layout="fullscreen" appearance="light"/>
      <dependencies>
        <plugIn identifier="com.apple.InterfaceBuilder.IBCocoaTouchPlugin" version="{$plugin-version}"/>
        <capability name="Safe area layout guides" minToolsVersion="9.0"/>
        <capability name="System colors in document resources" minToolsVersion="11.0"/>
        <capability name="documents saved in the Xcode 8 format" minToolsVersion="8.0"/>
      </dependencies>
      <scenes>
        <xsl:choose>
          <xsl:when test="$navigation">
            <xsl:variable name="root" select="($navigation/case[@selected eq 'true'], $navigation/case)[1]"/>
            <scene sceneID="xf-nav-sc">
              <objects>
                <navigationController id="xf-nav" customClass="RemoteNavigationController"
                                      customModule="SelvedgeRemote" sceneMemberID="viewController">
                  <navigationBar key="navigationBar" contentMode="scaleToFill" id="xf-nav-bar">
                    <rect key="frame" x="0.0" y="24" width="1376" height="50"/>
                    <autoresizingMask key="autoresizingMask"/>
                  </navigationBar>
                  <userDefinedRuntimeAttributes>
                    <userDefinedRuntimeAttribute type="string" keyPath="remoteName" value="{$remote-name}.navigator"/>
                  </userDefinedRuntimeAttributes>
                  <connections>
                    <segue destination="xf-scene-{xfc:uk-key($root/@key)}" kind="relationship"
                           relationship="rootViewController" id="xf-nav-root"/>
                  </connections>
                </navigationController>
                <placeholder placeholderIdentifier="IBFirstResponder" id="xf-nav-first-responder" sceneMemberID="firstResponder"/>
              </objects>
              <point key="canvasLocation" x="-800.0" y="0.0"/>
            </scene>
            <xsl:for-each select="$navigation/case">
              <xsl:variable name="case" select="."/>
              <xsl:variable name="scene" as="element()">
                <xsl:call-template name="scene">
                  <xsl:with-param name="content" select="$ir/ui/* ! (if (. is $navigation) then $case/* else .)"/>
                  <xsl:with-param name="identifier" select="concat('Form-', @key)"/>
                  <xsl:with-param name="scene-title" select="''"/>
                  <!-- the case's own label (fixed text), else the form's title -->
                  <xsl:with-param name="navigation-title" select="string((label/@text, $title)[1])"/>
                  <xsl:with-param name="hides-back" select="not(. is $root) and not(some $c in * satisfies xfc:uk-back-p($c))"/>
                </xsl:call-template>
              </xsl:variable>
              <xsl:apply-templates select="$scene" mode="xfc:uk-rename">
                <xsl:with-param name="suffix" tunnel="yes" select="concat('-', xfc:uk-key(@key))"/>
              </xsl:apply-templates>
            </xsl:for-each>
          </xsl:when>
          <xsl:otherwise>
            <xsl:call-template name="scene">
              <xsl:with-param name="content" select="$ir/ui/*"/>
            </xsl:call-template>
          </xsl:otherwise>
        </xsl:choose>
      </scenes>
      <resources>
        <systemColor name="secondaryLabelColor">
          <color red="0.23529411764705882" green="0.23529411764705882" blue="0.2627450980392157" alpha="0.59999999999999998" colorSpace="custom" customColorSpace="sRGB"/>
        </systemColor>
        <systemColor name="tertiaryLabelColor">
          <color red="0.23529411764705882" green="0.23529411764705882" blue="0.2627450980392157" alpha="0.29803921568627451" colorSpace="custom" customColorSpace="sRGB"/>
        </systemColor>
        <systemColor name="systemGroupedBackgroundColor">
          <color red="0.94901960784313721" green="0.94901960784313721" blue="0.96862745098039216" alpha="1" colorSpace="custom" customColorSpace="sRGB"/>
        </systemColor>
      </resources>
    </document>
  </xsl:template>

  <!-- One scene showing CONTENT (IR elements), identified as IDENTIFIER;
       SCENE-TITLE above the form, NAVIGATION-TITLE in a navigation bar (a
       case's scene), its back button hidden with HIDES-BACK. The ids are
       the single scene's; a case's scene is renamed after (xfc:uk-rename). -->
  <xsl:template name="scene">
    <xsl:param name="content" as="element()*"/>
    <xsl:param name="identifier" as="xs:string" select="'Form'"/>
    <xsl:param name="scene-title" as="xs:string" select="$title"/>
    <xsl:param name="navigation-title" as="xs:string?" select="()"/>
    <xsl:param name="hides-back" as="xs:boolean" select="false()"/>
        <scene sceneID="xf-scene-sc">
          <objects>
            <viewController storyboardIdentifier="{$identifier}" id="xf-scene" customClass="RemoteViewController"
                            customModule="SelvedgeRemote" sceneMemberID="viewController">
              <view key="view" contentMode="scaleToFill" id="xf-view">
                <rect key="frame" x="0.0" y="0.0" width="1376" height="1032"/>
                <autoresizingMask key="autoresizingMask" widthSizable="YES" heightSizable="YES"/>
                <subviews>
                  <!-- The form scrolls, vertically only: its content is as
                       wide as the scroll view -->
                  <!-- delaysContentTouches NO: a scroll view otherwise holds
                       a touch back while it decides whether it is a scroll,
                       and a slider then starts tracking from where the
                       finger has got to, behind it for the whole drag -->
                  <scrollView clipsSubviews="YES" multipleTouchEnabled="YES" contentMode="scaleToFill"
                              keyboardDismissMode="interactive" delaysContentTouches="NO"
                              translatesAutoresizingMaskIntoConstraints="NO" id="xf-scroll">
                    <rect key="frame" x="0.0" y="0.0" width="1376" height="1032"/>
                    <subviews>
                      <stackView opaque="NO" contentMode="scaleToFill" axis="vertical" spacing="24"
                                 translatesAutoresizingMaskIntoConstraints="NO" id="xf-stack">
                        <rect key="frame" x="408" y="72" width="560" height="600"/>
                        <subviews>
                          <xsl:if test="$scene-title ne ''">
                            <xsl:call-template name="label">
                              <xsl:with-param name="id" select="'xf-title'"/>
                              <xsl:with-param name="text" select="$scene-title"/>
                              <!-- Interface Builder's name for Large Title -->
                              <xsl:with-param name="style" select="'UICTFontTextStyleTitle0'"/>
                            </xsl:call-template>
                          </xsl:if>
                          <xsl:apply-templates select="$content"/>
                          <xsl:if test="$version ne ''">
                            <xsl:call-template name="label">
                              <xsl:with-param name="id" select="'xf-version'"/>
                              <xsl:with-param name="text" select="$version"/>
                              <xsl:with-param name="style" select="'UICTFontTextStyleCaption1'"/>
                              <xsl:with-param name="secondary" select="true()"/>
                            </xsl:call-template>
                            <!-- and the app's own version, which each client
                                 reports and is served back on its own
                                 "session" object: empty, so no height, from
                                 a build that does not report it -->
                            <xsl:call-template name="label">
                              <xsl:with-param name="id" select="'xf-app-version'"/>
                              <xsl:with-param name="style" select="'UICTFontTextStyleCaption1'"/>
                              <xsl:with-param name="secondary" select="true()"/>
                              <xsl:with-param name="key" select="'appVersion'"/>
                              <xsl:with-param name="controller" select="'xf-session'"/>
                            </xsl:call-template>
                            <!-- and this client's link, on its own "session"
                                 object: whether it follows (shares everyone's
                                 objects, a drag elsewhere among them), and
                                 the round trip it asks to be paced for, so a
                                 device on a fast link can try what a slow
                                 one gets (selvedge-remote's assumedRoundTrip);
                                 the label last, so its width as the number
                                 changes moves nothing -->
                            <stackView opaque="NO" contentMode="scaleToFill" axis="horizontal" alignment="center"
                                       spacing="12" translatesAutoresizingMaskIntoConstraints="NO" id="xf-link">
                              <rect key="frame" x="0.0" y="0.0" width="560" height="32"/>
                              <subviews>
                                <xsl:call-template name="label">
                                  <xsl:with-param name="id" select="'xf-follow-label'"/>
                                  <xsl:with-param name="text" select="'Follow'"/>
                                  <xsl:with-param name="style" select="'UICTFontTextStyleCaption1'"/>
                                  <xsl:with-param name="secondary" select="true()"/>
                                </xsl:call-template>
                                <switch opaque="NO" contentMode="scaleToFill" horizontalHuggingPriority="750"
                                        verticalHuggingPriority="750" contentHorizontalAlignment="center"
                                        contentVerticalAlignment="center"
                                        translatesAutoresizingMaskIntoConstraints="NO" id="xf-follow">
                                  <rect key="frame" x="0.0" y="0.0" width="51" height="31"/>
                                  <userDefinedRuntimeAttributes>
                                    <userDefinedRuntimeAttribute type="string" keyPath="bindKeyPath" value="following"/>
                                  </userDefinedRuntimeAttributes>
                                  <xsl:call-template name="bound">
                                    <xsl:with-param name="id" select="'xf-follow'"/>
                                    <xsl:with-param name="controller" select="'xf-session'"/>
                                  </xsl:call-template>
                                </switch>
                                <stepper opaque="NO" contentMode="scaleToFill" horizontalHuggingPriority="750"
                                         verticalHuggingPriority="750" contentHorizontalAlignment="center"
                                         contentVerticalAlignment="center" value="0" minimumValue="0"
                                         maximumValue="2000" stepValue="100"
                                         translatesAutoresizingMaskIntoConstraints="NO" id="xf-assumed-stepper">
                                  <rect key="frame" x="0.0" y="0.0" width="94" height="32"/>
                                  <userDefinedRuntimeAttributes>
                                    <userDefinedRuntimeAttribute type="string" keyPath="bindKeyPath" value="assumedRoundTrip"/>
                                  </userDefinedRuntimeAttributes>
                                  <xsl:call-template name="bound">
                                    <xsl:with-param name="id" select="'xf-assumed-stepper'"/>
                                    <xsl:with-param name="controller" select="'xf-session'"/>
                                  </xsl:call-template>
                                </stepper>
                                <label opaque="NO" userInteractionEnabled="NO" contentMode="left"
                                       horizontalHuggingPriority="251" verticalHuggingPriority="251"
                                       text="" textAlignment="natural" lineBreakMode="tailTruncation"
                                       numberOfLines="1" baselineAdjustment="alignBaselines" adjustsFontSizeToFit="NO"
                                       translatesAutoresizingMaskIntoConstraints="NO" id="xf-assumed">
                                  <rect key="frame" x="0.0" y="0.0" width="200" height="21"/>
                                  <fontDescription key="fontDescription" style="UICTFontTextStyleCaption1"/>
                                  <color key="textColor" systemColor="secondaryLabelColor"/>
                                  <nil key="highlightedColor"/>
                                  <userDefinedRuntimeAttributes>
                                    <userDefinedRuntimeAttribute type="string" keyPath="bindKeyPath" value="assumedRoundTrip"/>
                                    <userDefinedRuntimeAttribute type="string" keyPath="bindFormat" value="Paced for %@ ms at least"/>
                                  </userDefinedRuntimeAttributes>
                                  <xsl:call-template name="bound">
                                    <xsl:with-param name="id" select="'xf-assumed'"/>
                                    <xsl:with-param name="controller" select="'xf-session'"/>
                                  </xsl:call-template>
                                </label>
                              </subviews>
                            </stackView>
                            <!-- and a newer build to install, when there is
                                 one for this app: the client's own "update"
                                 object (selvedge-remote's update.lisp) says
                                 when, what, and where; hidden until it does -->
                            <button opaque="NO" contentMode="scaleToFill" contentHorizontalAlignment="leading"
                                    contentVerticalAlignment="center" buttonType="system" lineBreakMode="middleTruncation"
                                    hidden="YES" translatesAutoresizingMaskIntoConstraints="NO" id="xf-update">
                              <rect key="frame" x="0.0" y="0.0" width="560" height="33"/>
                              <fontDescription key="fontDescription" style="UICTFontTextStyleSubhead"/>
                              <state key="normal" title="Install the new build"/>
                              <userDefinedRuntimeAttributes>
                                <userDefinedRuntimeAttribute type="string" keyPath="bindKeyPath" value="title"/>
                                <userDefinedRuntimeAttribute type="string" keyPath="bindRelevantKeyPath" value="available"/>
                                <userDefinedRuntimeAttribute type="string" keyPath="bindOpenURLKeyPath" value="url"/>
                                <userDefinedRuntimeAttribute type="string" keyPath="bindOpenURLFallbackKeyPath" value="page"/>
                              </userDefinedRuntimeAttributes>
                              <xsl:call-template name="bound">
                                <xsl:with-param name="id" select="'xf-update'"/>
                                <xsl:with-param name="controller" select="'xf-update-object'"/>
                              </xsl:call-template>
                            </button>
                          </xsl:if>
                          <xsl:if test="$select eq 'yes'">
                            <xsl:call-template name="settings"/>
                          </xsl:if>
                        </subviews>
                        <constraints>
                          <!-- 560 wide where there is room (an iPad), narrower
                               within the margins below where there is not (an
                               iPhone) -->
                          <constraint firstAttribute="width" constant="560" priority="750" id="xf-stack-width"/>
                        </constraints>
                        <xsl:if test="$marker ne ''">
                          <connections>
                            <outlet property="bindController" destination="xf-marker" id="xf-stack-marker"/>
                          </connections>
                        </xsl:if>
                      </stackView>
                      <xsl:if test="$inspect eq 'yes'">
                        <xsl:call-template name="inspector"/>
                      </xsl:if>
                    </subviews>
                    <constraints>
                      <constraint firstItem="xf-scroll-content" firstAttribute="width" secondItem="xf-scroll-frame" secondAttribute="width" id="xf-scroll-width"/>
                      <constraint firstItem="xf-stack" firstAttribute="centerX" secondItem="xf-scroll-frame" secondAttribute="centerX" id="xf-stack-x"/>
                      <constraint firstItem="xf-stack" firstAttribute="top" secondItem="xf-scroll-content" secondAttribute="top" constant="48" id="xf-stack-top"/>
                      <constraint firstItem="xf-stack" firstAttribute="leading" relation="greaterThanOrEqual" secondItem="xf-scroll-frame" secondAttribute="leading" constant="20" id="xf-stack-leading"/>
                      <constraint firstItem="xf-scroll-frame" firstAttribute="trailing" relation="greaterThanOrEqual" secondItem="xf-stack" secondAttribute="trailing" constant="20" id="xf-stack-trailing"/>
                      <xsl:choose>
                        <xsl:when test="$inspect eq 'yes'">
                          <constraint firstItem="xf-inspect" firstAttribute="top" secondItem="xf-stack" secondAttribute="bottom" constant="48" id="xf-inspect-top"/>
                          <constraint firstItem="xf-inspect" firstAttribute="centerX" secondItem="xf-scroll-frame" secondAttribute="centerX" id="xf-inspect-x"/>
                          <constraint firstItem="xf-inspect" firstAttribute="leading" relation="greaterThanOrEqual" secondItem="xf-scroll-frame" secondAttribute="leading" constant="20" id="xf-inspect-leading"/>
                          <constraint firstItem="xf-scroll-frame" firstAttribute="trailing" relation="greaterThanOrEqual" secondItem="xf-inspect" secondAttribute="trailing" constant="20" id="xf-inspect-trailing"/>
                          <constraint firstItem="xf-scroll-content" firstAttribute="bottom" secondItem="xf-inspect" secondAttribute="bottom" constant="48" id="xf-content-bottom"/>
                        </xsl:when>
                        <xsl:otherwise>
                          <constraint firstItem="xf-scroll-content" firstAttribute="bottom" secondItem="xf-stack" secondAttribute="bottom" constant="48" id="xf-content-bottom"/>
                        </xsl:otherwise>
                      </xsl:choose>
                    </constraints>
                    <viewLayoutGuide key="contentLayoutGuide" id="xf-scroll-content"/>
                    <viewLayoutGuide key="frameLayoutGuide" id="xf-scroll-frame"/>
                  </scrollView>
                </subviews>
                <viewLayoutGuide key="safeArea" id="xf-safe"/>
                <color key="backgroundColor" systemColor="systemGroupedBackgroundColor"/>
                <constraints>
                  <constraint firstItem="xf-scroll" firstAttribute="top" secondItem="xf-view" secondAttribute="top" id="xf-scroll-top"/>
                  <constraint firstItem="xf-scroll" firstAttribute="bottom" secondItem="xf-view" secondAttribute="bottom" id="xf-scroll-bottom"/>
                  <constraint firstItem="xf-scroll" firstAttribute="leading" secondItem="xf-view" secondAttribute="leading" id="xf-scroll-leading"/>
                  <constraint firstItem="xf-scroll" firstAttribute="trailing" secondItem="xf-view" secondAttribute="trailing" id="xf-scroll-trailing"/>
                </constraints>
              </view>
              <xsl:if test="exists($navigation-title)">
                <navigationItem key="navigationItem" title="{$navigation-title}" id="xf-scene-item">
                  <xsl:if test="$hides-back"><xsl:attribute name="hidesBackButton">YES</xsl:attribute></xsl:if>
                </navigationItem>
              </xsl:if>
              <connections>
                <outlet property="remoteController" destination="{$model-id}" id="xf-scene-model"/>
              </connections>
            </viewController>
            <placeholder placeholderIdentifier="IBFirstResponder" id="xf-first-responder" sceneMemberID="firstResponder"/>
            <customObject id="{$model-id}" customClass="RemoteObjectController" customModule="SelvedgeRemote">
              <userDefinedRuntimeAttributes>
                <userDefinedRuntimeAttribute type="string" keyPath="remoteName" value="{$remote-name}"/>
              </userDefinedRuntimeAttributes>
            </customObject>
            <xsl:if test="$version ne ''">
              <customObject id="xf-update-object" customClass="RemoteObjectController" customModule="SelvedgeRemote">
                <userDefinedRuntimeAttributes>
                  <userDefinedRuntimeAttribute type="string" keyPath="remoteName" value="update"/>
                </userDefinedRuntimeAttributes>
              </customObject>
              <customObject id="xf-session" customClass="RemoteObjectController" customModule="SelvedgeRemote">
                <userDefinedRuntimeAttributes>
                  <userDefinedRuntimeAttribute type="string" keyPath="remoteName" value="session"/>
                </userDefinedRuntimeAttributes>
              </customObject>
            </xsl:if>
            <xsl:if test="$select eq 'yes'">
              <customObject id="xf-selection" customClass="RemoteObjectController" customModule="SelvedgeRemote">
                <userDefinedRuntimeAttributes>
                  <userDefinedRuntimeAttribute type="string" keyPath="remoteName" value="selection"/>
                </userDefinedRuntimeAttributes>
              </customObject>
            </xsl:if>
            <xsl:if test="$marker ne ''">
              <customObject id="xf-marker" customClass="RemoteObjectController" customModule="SelvedgeRemote">
                <userDefinedRuntimeAttributes>
                  <userDefinedRuntimeAttribute type="string" keyPath="remoteName" value="ui@{$marker}"/>
                </userDefinedRuntimeAttributes>
              </customObject>
            </xsl:if>
          </objects>
          <point key="canvasLocation" x="0.0" y="0.0"/>
        </scene>
  </xsl:template>

  <!-- A case's scene with every id, and every reference to one, suffixed by
       the case's key: the scenes of one storyboard share no id. -->
  <xsl:template match="@id | @sceneID | @destination | @firstItem | @secondItem" mode="xfc:uk-rename">
    <xsl:param name="suffix" as="xs:string" tunnel="yes"/>
    <xsl:attribute name="{name()}" select="concat(., $suffix)"/>
  </xsl:template>
  <xsl:template match="node() | @*" mode="xfc:uk-rename">
    <xsl:copy><xsl:apply-templates select="@* | node()" mode="xfc:uk-rename"/></xsl:copy>
  </xsl:template>

  <!-- An element not emitted: a comment where it would have been. -->
  <xsl:template match="ui/* | group/*" priority="-1">
    <xsl:variable name="why" select="xfc:uk-unemitted(.)"/>
    <xsl:if test="exists($why)">
      <xsl:comment select="concat(' not emitted: ', (@kind, local-name())[1], ' ', @key, ': ', $why, ' ')"/>
    </xsl:if>
  </xsl:template>

  <!-- input, secret, textarea: label, field, hint; the field beside its
       label when the row style is beside (form-layout.xsl), below it
       otherwise -->
  <xsl:template match="control[@kind = ('input', 'secret', 'textarea')]">
    <xsl:variable name="k" select="xfc:uk-key(@key)"/>
    <xsl:variable name="field" as="element()">
        <textField opaque="NO" contentMode="scaleToFill" horizontalHuggingPriority="248"
                   contentHorizontalAlignment="left" contentVerticalAlignment="center"
                   borderStyle="roundedRect" textAlignment="natural" minimumFontSize="17"
                   translatesAutoresizingMaskIntoConstraints="NO" id="{xfc:uk-id(@key, 'field')}">
          <rect key="frame" x="0.0" y="0.0" width="560" height="34"/>
          <fontDescription key="fontDescription" style="UICTFontTextStyleBody"/>
          <!-- capitalization and correction only when the inputmode asks
               (selvedge-rendering.xsl's TEXT INPUT); Interface Builder's
               default capitalization is none, its correction on -->
          <xsl:variable name="capitalization" select="xfc:sr-capitalization(.)"/>
          <xsl:variable name="predict" select="if (xfc:sr-predict-p(.)) then 'yes' else 'no'"/>
          <textInputTraits key="textInputTraits">
            <xsl:if test="$capitalization ne 'none'">
              <xsl:attribute name="autocapitalizationType"
                             select="map{'characters': 'allCharacters', 'words': 'words', 'sentences': 'sentences'}($capitalization)"/>
            </xsl:if>
            <xsl:attribute name="autocorrectionType" select="$predict"/>
            <xsl:attribute name="spellCheckingType" select="$predict"/>
            <xsl:if test="@kind eq 'secret'"><xsl:attribute name="secureTextEntry">YES</xsl:attribute></xsl:if>
          </textInputTraits>
          <userDefinedRuntimeAttributes>
            <userDefinedRuntimeAttribute type="string" keyPath="bindKeyPath" value="{$k}"/>
            <userDefinedRuntimeAttribute type="string" keyPath="bindReadonlyKeyPath" value="{$k}Readonly"/>
            <userDefinedRuntimeAttribute type="string" keyPath="bindValidityKeyPath" value="{$k}Validity"/>
            <!-- Return: DOMActivate on the input (XForms 1.1 §4.4.12) -->
            <xsl:if test="@kind = ('input', 'secret')">
              <userDefinedRuntimeAttribute type="string" keyPath="bindAction" value="{$k}Activate"/>
            </xsl:if>
            <xsl:if test="exists(xfc:uk-hint(.))">
              <userDefinedRuntimeAttribute type="string" keyPath="bindHint" value="{xfc:uk-hint(.)}"/>
            </xsl:if>
          </userDefinedRuntimeAttributes>
          <xsl:call-template name="bound">
            <xsl:with-param name="id" select="xfc:uk-id(@key, 'field')"/>
          </xsl:call-template>
        </textField>
    </xsl:variable>
    <xsl:call-template name="labelled-row">
      <xsl:with-param name="value" select="$field"/>
      <xsl:with-param name="hint" select="concat($k, 'Hint')"/>
    </xsl:call-template>
  </xsl:template>

  <!-- select1 of a few fixed items: label, a segmented control of the
       items' labels, its selection KEYIndex (the selected item's position
       from 0, -1 for none; selvedge-remote maps it to and from the item's
       value), enabled unless readonly; hint -->
  <xsl:template match="control[@kind eq 'select1'][xfc:uk-segmented-p(.)]">
    <xsl:variable name="k" select="xfc:uk-key(@key)"/>
    <xsl:variable name="segments" as="element()">
        <segmentedControl opaque="NO" contentMode="scaleToFill" contentHorizontalAlignment="left"
                          contentVerticalAlignment="top" segmentControlStyle="plain" selectedSegmentIndex="0"
                          translatesAutoresizingMaskIntoConstraints="NO" id="{xfc:uk-id(@key, 'segments')}">
          <rect key="frame" x="0.0" y="0.0" width="560" height="32"/>
          <segments>
            <xsl:for-each select="item">
              <segment title="{label/@text}"/>
            </xsl:for-each>
          </segments>
          <userDefinedRuntimeAttributes>
            <userDefinedRuntimeAttribute type="string" keyPath="bindKeyPath" value="{$k}Index"/>
            <userDefinedRuntimeAttribute type="string" keyPath="bindReadonlyKeyPath" value="{$k}Readonly"/>
          </userDefinedRuntimeAttributes>
          <xsl:call-template name="bound">
            <xsl:with-param name="id" select="xfc:uk-id(@key, 'segments')"/>
          </xsl:call-template>
        </segmentedControl>
    </xsl:variable>
    <xsl:call-template name="labelled-row">
      <xsl:with-param name="value" select="$segments"/>
      <xsl:with-param name="hint" select="concat($k, 'Hint')"/>
    </xsl:call-template>
  </xsl:template>

  <!-- output: label, value; the value beside its label (row style
       beside), or alone on its line when the output has no label (value) —
       not its key standing in for a label, as before the compact layout;
       below its label only when the author asks (xfl:above) -->
  <xsl:template match="control[@kind eq 'output']">
    <xsl:variable name="k" select="xfc:uk-key(@key)"/>
    <xsl:variable name="style" select="xfc:fl-row(.)"/>
    <xsl:call-template name="labelled-row">
      <xsl:with-param name="value" as="element()">
        <xsl:call-template name="label">
          <xsl:with-param name="id" select="xfc:uk-id(@key, 'value')"/>
          <xsl:with-param name="style" select="if ($style eq 'above') then 'UICTFontTextStyleTitle2' else 'UICTFontTextStyleBody'"/>
          <xsl:with-param name="key" select="$k"/>
          <xsl:with-param name="validity" select="concat($k, 'Validity')"/>
          <xsl:with-param name="hugging" select="if ($style eq 'beside') then 750 else 251"/>
        </xsl:call-template>
      </xsl:with-param>
    </xsl:call-template>
  </xsl:template>

  <!-- range: label; slider, its value over the thumb; hint -->
  <xsl:template match="control[@kind eq 'range']">
    <xsl:variable name="k" select="xfc:uk-key(@key)"/>
    <xsl:variable name="start" select="(@start, '0')[1]"/>
    <xsl:variable name="end" select="(@end, '1')[1]"/>
    <xsl:call-template name="row">
      <xsl:with-param name="content">
        <!-- the label; the slider on a line of its own below, the row's
             whole width, so on an iPhone it has the room to tell its
             values apart. Its value is read from the mark over the thumb:
             no value label or stepper beside it (a designer may want them,
             but a slider does not standardly have them) -->
        <stackView opaque="NO" contentMode="scaleToFill" axis="horizontal" alignment="center" spacing="16"
                   translatesAutoresizingMaskIntoConstraints="NO" id="{xfc:uk-id(@key, 'controls')}">
          <rect key="frame" x="0.0" y="0.0" width="560" height="34"/>
          <subviews>
            <xsl:call-template name="label">
              <xsl:with-param name="id" select="xfc:uk-id(@key, 'label')"/>
              <xsl:with-param name="text" select="xfc:uk-label(.)"/>
              <xsl:with-param name="key" select="xfc:uk-label-key(.)"/>
              <xsl:with-param name="style" select="'UICTFontTextStyleHeadline'"/>
            </xsl:call-template>
            <!-- holding: spinning while this client waits for a late state
                 of a drag on another device (KEYPositionWaiting, the app's
                 own key; selvedge-remote's RemoteMotion.swift), as video
                 shows buffering. Bound as a value: an app that knows the
                 binding keeps it in place, faded out, so it never
                 moves the label; one that does not leaves it stopped, and so
                 hidden. -->
            <activityIndicatorView hidden="YES" opaque="NO" contentMode="scaleToFill"
                                   horizontalHuggingPriority="750" verticalHuggingPriority="750"
                                   hidesWhenStopped="YES" style="medium"
                                   translatesAutoresizingMaskIntoConstraints="NO" id="{xfc:uk-id(@key, 'waiting')}">
              <rect key="frame" x="0.0" y="0.0" width="20" height="20"/>
              <userDefinedRuntimeAttributes>
                <userDefinedRuntimeAttribute type="string" keyPath="bindKeyPath" value="{$k}PositionWaiting"/>
              </userDefinedRuntimeAttributes>
              <xsl:call-template name="bound">
                <xsl:with-param name="id" select="xfc:uk-id(@key, 'waiting')"/>
              </xsl:call-template>
            </activityIndicatorView>
          </subviews>
        </stackView>
        <xsl:variable name="slider">
          <slider opaque="NO" contentMode="scaleToFill" contentHorizontalAlignment="center"
                  contentVerticalAlignment="center" value="{$start}" minValue="{$start}" maxValue="{$end}"
                  translatesAutoresizingMaskIntoConstraints="NO" id="{xfc:uk-id(@key, 'slider')}">
            <rect key="frame" x="0.0" y="0.0" width="380" height="31"/>
            <userDefinedRuntimeAttributes>
              <userDefinedRuntimeAttribute type="string" keyPath="bindKeyPath" value="{$k}Position"/>
              <!-- its own readonly key, apart from the value's (a
                   stepper's, where a designer adds one): while one is in
                   use the other is served readonly, even in the same app
                   (one controller per model parameter, selvedge-remote's
                   TAKE-LEASE) -->
              <userDefinedRuntimeAttribute type="string" keyPath="bindReadonlyKeyPath" value="{$k}PositionReadonly"/>
            </userDefinedRuntimeAttributes>
            <xsl:call-template name="bound">
              <xsl:with-param name="id" select="xfc:uk-id(@key, 'slider')"/>
            </xsl:call-template>
          </slider>
        </xsl:variable>
        <xsl:variable name="ticks" select="xfc:uk-ticks(.)"/>
        <xsl:choose>
          <xsl:when test="$ticks gt 0">
            <!-- above the slider, where a finger on the thumb does not
                 hide it, a mark for each value it can take, each
                 centred where the thumb's centre goes for it: half a
                 thumb (iOS 26's, 38 points) in from each end, so the
                 row is the thumb's travel. Every mark is a 2-point
                 anchor, so equal spacing puts their centres evenly
                 apart and any number fits; each holds a tick and a
                 label of its value hung centred over it. The lowest
                 and highest show their labels; the rest their ticks,
                 but for the one nearest the slider's position, which
                 shows its label, bold and in Title 3, in place of its
                 tick, as the thumb moves here or elsewhere; the labels
                 share a bottom line (bindMarksKeyPath,
                 SelvedgeRemote's MarksBinding; a build without it
                 shows the ticks). -->
            <xsl:variable name="key" select="@key"/>
            <xsl:variable name="row" select="xfc:uk-id(@key, 'ticks')"/>
            <xsl:variable name="step" select="xs:integer(@step)"/>
            <stackView opaque="NO" contentMode="scaleToFill" axis="vertical" alignment="center" spacing="4"
                       translatesAutoresizingMaskIntoConstraints="NO" id="{xfc:uk-id(@key, 'track')}">
              <rect key="frame" x="0.0" y="0.0" width="380" height="53"/>
              <subviews>
                <stackView opaque="NO" contentMode="scaleToFill" axis="horizontal" distribution="equalSpacing"
                           alignment="center" translatesAutoresizingMaskIntoConstraints="NO" id="{$row}">
                  <rect key="frame" x="0.0" y="0.0" width="380" height="24"/>
                  <subviews>
                    <xsl:for-each select="1 to $ticks">
                      <xsl:variable name="i" select="."/>
                      <xsl:variable name="value" select="xs:integer($start) + ($i - 1) * $step"/>
                      <xsl:variable name="fixed" select="$i = 1 or $i = $ticks"/>
                      <xsl:variable name="mark" select="xfc:uk-id($key, concat('mark-', $i))"/>
                      <xsl:variable name="label" select="xfc:uk-id($key, concat('value-', $i))"/>
                      <xsl:variable name="tick" select="xfc:uk-id($key, concat('tick-', $i))"/>
                      <view contentMode="scaleToFill" translatesAutoresizingMaskIntoConstraints="NO" id="{$mark}">
                        <rect key="frame" x="0.0" y="0.0" width="2" height="24"/>
                        <subviews>
                          <view contentMode="scaleToFill" translatesAutoresizingMaskIntoConstraints="NO" id="{$tick}">
                            <xsl:if test="$fixed"><xsl:attribute name="hidden">YES</xsl:attribute></xsl:if>
                            <rect key="frame" x="0.0" y="18" width="2" height="6"/>
                            <!-- adaptive, so a tick shows in dark mode too -->
                            <color key="backgroundColor" systemColor="tertiaryLabelColor"/>
                            <constraints>
                              <constraint firstAttribute="width" constant="2" id="{$tick}-w"/>
                              <constraint firstAttribute="height" constant="6" id="{$tick}-h"/>
                            </constraints>
                          </view>
                          <label opaque="NO" userInteractionEnabled="NO" contentMode="left"
                                 horizontalHuggingPriority="251" verticalHuggingPriority="251"
                                 text="{$value}" textAlignment="center"
                                 lineBreakMode="clipping" baselineAdjustment="alignBaselines"
                                 adjustsFontSizeToFit="NO" translatesAutoresizingMaskIntoConstraints="NO"
                                 id="{$label}">
                            <xsl:if test="not($fixed)"><xsl:attribute name="hidden">YES</xsl:attribute></xsl:if>
                            <rect key="frame" x="-13" y="6" width="28" height="18"/>
                            <fontDescription key="fontDescription" style="UICTFontTextStyleFootnote"/>
                            <nil key="highlightedColor"/>
                          </label>
                        </subviews>
                        <constraints>
                          <constraint firstAttribute="width" constant="2" id="{$mark}-w"/>
                          <constraint firstAttribute="height" constant="24" id="{$mark}-h"/>
                          <constraint firstItem="{$tick}" firstAttribute="centerX" secondItem="{$mark}" secondAttribute="centerX" id="{$tick}-x"/>
                          <constraint firstItem="{$tick}" firstAttribute="bottom" secondItem="{$mark}" secondAttribute="bottom" id="{$tick}-y"/>
                          <constraint firstItem="{$label}" firstAttribute="centerX" secondItem="{$mark}" secondAttribute="centerX" id="{$label}-x"/>
                          <constraint firstItem="{$label}" firstAttribute="bottom" secondItem="{$mark}" secondAttribute="bottom" id="{$label}-y"/>
                        </constraints>
                        <userDefinedRuntimeAttributes>
                          <userDefinedRuntimeAttribute type="string" keyPath="bindMarkValue" value="{$value}"/>
                        </userDefinedRuntimeAttributes>
                      </view>
                    </xsl:for-each>
                  </subviews>
                  <userDefinedRuntimeAttributes>
                    <userDefinedRuntimeAttribute type="string" keyPath="bindMarksKeyPath" value="{$k}Position"/>
                    <!-- the value over the thumb as large as a value label
                         would be; the ends stay small -->
                    <userDefinedRuntimeAttribute type="string" keyPath="bindCurrentTextStyle" value="UICTFontTextStyleTitle3"/>
                  </userDefinedRuntimeAttributes>
                  <xsl:call-template name="bound">
                    <xsl:with-param name="id" select="$row"/>
                  </xsl:call-template>
                </stackView>
                <xsl:sequence select="$slider"/>
              </subviews>
              <constraints>
                <constraint firstItem="{xfc:uk-id(@key, 'slider')}" firstAttribute="width"
                            secondItem="{xfc:uk-id(@key, 'track')}" secondAttribute="width"
                            id="{xfc:uk-id(@key, 'slider-width')}"/>
                <!-- the thumb's travel: the slider less a thumb -->
                <constraint firstItem="{xfc:uk-id(@key, 'ticks')}" firstAttribute="width"
                            secondItem="{xfc:uk-id(@key, 'slider')}" secondAttribute="width" constant="-36"
                            id="{xfc:uk-id(@key, 'ticks-width')}"/>
              </constraints>
            </stackView>
          </xsl:when>
          <xsl:otherwise><xsl:sequence select="$slider"/></xsl:otherwise>
        </xsl:choose>
        <xsl:call-template name="label">
          <xsl:with-param name="id" select="xfc:uk-id(@key, 'hint')"/>
          <xsl:with-param name="style" select="'UICTFontTextStyleFootnote'"/>
          <xsl:with-param name="secondary" select="true()"/>
          <xsl:with-param name="key" select="concat($k, 'Hint')"/>
        </xsl:call-template>
      </xsl:with-param>
    </xsl:call-template>
  </xsl:template>

  <!-- trigger: a button invoking the action named by its key, hidden while
       a bound one is not relevant; a case's back trigger is the navigation
       bar's back button instead (A SWITCH) -->
  <xsl:template match="control[@kind eq 'trigger']">
    <xsl:choose>
      <xsl:when test="xfc:uk-back-p(.) and parent::case/parent::switch is $navigation">
        <xsl:comment select="concat(' ', @key, ': the back button (appearance sr:back) ')"/>
      </xsl:when>
      <xsl:otherwise>
        <xsl:call-template name="button">
          <xsl:with-param name="attributes" as="element()*">
            <userDefinedRuntimeAttribute type="string" keyPath="bindAction" value="{xfc:uk-key(@key)}"/>
            <xsl:if test="@bind | @ref">
              <userDefinedRuntimeAttribute type="string" keyPath="bindRelevantKeyPath" value="{xfc:uk-key(@key)}Relevant"/>
            </xsl:if>
            <xsl:if test="exists(xfc:uk-hint(.))">
              <userDefinedRuntimeAttribute type="string" keyPath="bindHint" value="{xfc:uk-hint(.)}"/>
            </xsl:if>
          </xsl:with-param>
        </xsl:call-template>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>

  <!-- submit: a button enabled while nothing is pending or invalid -->
  <xsl:template match="control[@kind eq 'submit']">
    <xsl:call-template name="button">
      <xsl:with-param name="attributes" as="element()*">
        <userDefinedRuntimeAttribute type="string" keyPath="bindEnabledKeyPath" value="submittable"/>
      </xsl:with-param>
    </xsl:call-template>
  </xsl:template>

  <!-- group: its label, then its controls, in a row of their own -->
  <xsl:template match="group">
    <!-- its rows 8 points apart: each is already a 44-point line (a list's
         rhythm, Lists and tables' grouped style; form-layout.xsl) -->
    <xsl:call-template name="row">
      <xsl:with-param name="spacing" select="8"/>
      <xsl:with-param name="relevant" select="exists(@bind | @ref)"/>
      <xsl:with-param name="content">
        <xsl:if test="label">
          <xsl:call-template name="label">
            <xsl:with-param name="id" select="xfc:uk-id(@key, 'label')"/>
            <xsl:with-param name="text" select="xfc:uk-label(.)"/>
          <xsl:with-param name="key" select="xfc:uk-label-key(.)"/>
            <xsl:with-param name="style" select="'UICTFontTextStyleTitle3'"/>
          </xsl:call-template>
        </xsl:if>
        <xsl:apply-templates select="*"/>
      </xsl:with-param>
    </xsl:call-template>
  </xsl:template>

  <!-- the IR's own children of a control or group that are not UI -->
  <xsl:template match="label | path | state | action | hint | help | alert | listen" priority="1"/>

  <!-- ===================================================== PARTS -->

  <!-- One control's row in its row style (form-layout.xsl): BESIDE, its
       label and VALUE on one line of at least 44 points (Apple's Human
       Interface Guidelines' hit region), the label in Body at the leading
       edge and the value taking the rest, trailing; VALUE, the value alone
       on such a line; ABOVE, the label (Headline) on a line of its own and
       VALUE under it, as every row was before the compact layout. Then, in
       either, the HINT caption (when the control has one) and the row's
       own. -->
  <xsl:template name="labelled-row">
    <xsl:param name="value" as="element()"/>
    <xsl:param name="hint" as="xs:string?" select="()"/>
    <xsl:variable name="style" select="xfc:fl-row(.)"/>
    <xsl:variable name="label" as="element()?">
      <xsl:if test="$style ne 'value'">
        <xsl:call-template name="label">
          <xsl:with-param name="id" select="xfc:uk-id(@key, 'label')"/>
          <xsl:with-param name="text" select="xfc:uk-label(.)"/>
          <xsl:with-param name="key" select="xfc:uk-label-key(.)"/>
          <xsl:with-param name="style" select="if ($style eq 'above') then 'UICTFontTextStyleHeadline' else 'UICTFontTextStyleBody'"/>
        </xsl:call-template>
      </xsl:if>
    </xsl:variable>
    <xsl:call-template name="row">
      <xsl:with-param name="spacing" select="if ($style eq 'above') then 6 else 2"/>
      <xsl:with-param name="content">
        <xsl:choose>
          <xsl:when test="$style eq 'above'">
            <xsl:sequence select="$label, $value"/>
          </xsl:when>
          <xsl:otherwise>
            <stackView opaque="NO" contentMode="scaleToFill" axis="horizontal" alignment="center" spacing="12"
                       translatesAutoresizingMaskIntoConstraints="NO" id="{xfc:uk-id(@key, 'line')}">
              <rect key="frame" x="0.0" y="0.0" width="560" height="44"/>
              <subviews>
                <xsl:sequence select="$label, $value"/>
              </subviews>
              <constraints>
                <constraint firstAttribute="height" relation="greaterThanOrEqual" constant="44" id="{xfc:uk-id(@key, 'line-height')}"/>
              </constraints>
            </stackView>
          </xsl:otherwise>
        </xsl:choose>
        <xsl:if test="exists($hint)">
          <xsl:call-template name="label">
            <xsl:with-param name="id" select="xfc:uk-id(@key, 'hint')"/>
            <xsl:with-param name="style" select="'UICTFontTextStyleFootnote'"/>
            <xsl:with-param name="secondary" select="true()"/>
            <xsl:with-param name="key" select="$hint"/>
          </xsl:call-template>
        </xsl:if>
      </xsl:with-param>
    </xsl:call-template>
  </xsl:template>

  <!-- A vertical stack for one control, hidden while it is not relevant. -->
  <xsl:template name="row">
    <xsl:param name="content"/>
    <xsl:param name="spacing" select="6"/>
    <xsl:param name="relevant" select="true()"/>
    <stackView opaque="NO" contentMode="scaleToFill" axis="vertical" spacing="{$spacing}"
               translatesAutoresizingMaskIntoConstraints="NO" id="{xfc:uk-id(@key, 'row')}">
      <rect key="frame" x="0.0" y="0.0" width="560" height="80"/>
      <subviews>
        <xsl:sequence select="$content"/>
        <!-- who else is changing this control, as the server tells this
             client (KEYBy, selvedge-remote/xforms): empty, and so no
             height, unless someone is -->
        <xsl:if test="exists(@kind)">
          <xsl:call-template name="label">
            <xsl:with-param name="id" select="xfc:uk-id(@key, 'by')"/>
            <xsl:with-param name="style" select="'UICTFontTextStyleCaption1'"/>
            <xsl:with-param name="secondary" select="true()"/>
            <xsl:with-param name="key" select="concat(xfc:uk-key(@key), 'By')"/>
          </xsl:call-template>
        </xsl:if>
      </subviews>
      <xsl:variable name="selectable" select="$select eq 'yes' and exists(@kind)"/>
      <xsl:if test="$relevant or $selectable">
        <userDefinedRuntimeAttributes>
          <xsl:if test="$relevant">
            <userDefinedRuntimeAttribute type="string" keyPath="bindRelevantKeyPath" value="{xfc:uk-key(@key)}Relevant"/>
          </xsl:if>
          <xsl:if test="$selectable">
            <userDefinedRuntimeAttribute type="string" keyPath="bindLongPressAction" value="select:{xfc:uk-key(@key)}"/>
          </xsl:if>
        </userDefinedRuntimeAttributes>
        <xsl:call-template name="bound">
          <xsl:with-param name="id" select="xfc:uk-id(@key, 'row')"/>
        </xsl:call-template>
      </xsl:if>
    </stackView>
  </xsl:template>

  <!-- Under the form, the selected control's settings: a panel bound to
       the client's own "selection" object (selvedge-remote's), shown while
       its key "shown" is true, which the server decides (on another of the
       developer's devices than the one the control was selected on, when
       there is one). Its fields are what the selected control has; a
       change is written to the form's document. -->
  <xsl:template name="settings">
    <stackView opaque="NO" contentMode="scaleToFill" axis="vertical" spacing="12"
               translatesAutoresizingMaskIntoConstraints="NO" id="xf-settings">
      <rect key="frame" x="0.0" y="0.0" width="560" height="300"/>
      <subviews>
        <xsl:call-template name="label">
          <xsl:with-param name="id" select="'xf-settings-title'"/>
          <xsl:with-param name="style" select="'UICTFontTextStyleTitle3'"/>
          <xsl:with-param name="key" select="'title'"/>
          <xsl:with-param name="controller" select="'xf-selection'"/>
        </xsl:call-template>
        <xsl:for-each select="('label', 'start', 'end', 'step')">
          <xsl:call-template name="setting">
            <xsl:with-param name="key" select="."/>
          </xsl:call-template>
        </xsl:for-each>
        <xsl:call-template name="label">
          <xsl:with-param name="id" select="'xf-settings-hint'"/>
          <xsl:with-param name="style" select="'UICTFontTextStyleFootnote'"/>
          <xsl:with-param name="secondary" select="true()"/>
          <xsl:with-param name="key" select="'hint'"/>
          <xsl:with-param name="controller" select="'xf-selection'"/>
        </xsl:call-template>
        <button opaque="NO" contentMode="scaleToFill" contentHorizontalAlignment="leading"
                contentVerticalAlignment="center" buttonType="system" lineBreakMode="middleTruncation"
                translatesAutoresizingMaskIntoConstraints="NO" id="xf-settings-done">
          <rect key="frame" x="0.0" y="0.0" width="560" height="44"/>
          <fontDescription key="fontDescription" style="UICTFontTextStyleHeadline"/>
          <state key="normal" title="Done"/>
          <userDefinedRuntimeAttributes>
            <userDefinedRuntimeAttribute type="string" keyPath="bindAction" value="done"/>
          </userDefinedRuntimeAttributes>
          <xsl:call-template name="bound">
            <xsl:with-param name="id" select="'xf-settings-done'"/>
            <xsl:with-param name="controller" select="'xf-selection'"/>
          </xsl:call-template>
        </button>
      </subviews>
      <userDefinedRuntimeAttributes>
        <userDefinedRuntimeAttribute type="string" keyPath="bindRelevantKeyPath" value="shown"/>
      </userDefinedRuntimeAttributes>
      <xsl:call-template name="bound">
        <xsl:with-param name="id" select="'xf-settings'"/>
        <xsl:with-param name="controller" select="'xf-selection'"/>
      </xsl:call-template>
    </stackView>
  </xsl:template>

  <!-- One setting of the selected control: its name and a field for it,
       shown while the control has it (KEYRelevant), coloured by whether
       what is in it can be written (KEYValidity). -->
  <xsl:template name="setting">
    <xsl:param name="key" as="xs:string"/>
    <stackView opaque="NO" contentMode="scaleToFill" axis="vertical" spacing="6"
               translatesAutoresizingMaskIntoConstraints="NO" id="xf-setting-{$key}">
      <rect key="frame" x="0.0" y="0.0" width="560" height="60"/>
      <subviews>
        <xsl:call-template name="label">
          <xsl:with-param name="id" select="concat('xf-setting-', $key, '-name')"/>
          <!-- Interface Builder's names where it has the setting (a range's
               start and end are a slider's Minimum and Maximum); it has no
               step -->
          <xsl:with-param name="text" select="map{'label': 'Label', 'start': 'Minimum', 'end': 'Maximum',
                                                  'step': 'Step'}($key)"/>
          <xsl:with-param name="style" select="'UICTFontTextStyleSubhead'"/>
        </xsl:call-template>
        <textField opaque="NO" contentMode="scaleToFill" horizontalHuggingPriority="248"
                   contentHorizontalAlignment="left" contentVerticalAlignment="center"
                   borderStyle="roundedRect" textAlignment="natural" minimumFontSize="17"
                   translatesAutoresizingMaskIntoConstraints="NO" id="xf-setting-{$key}-field">
          <rect key="frame" x="0.0" y="0.0" width="560" height="34"/>
          <fontDescription key="fontDescription" style="UICTFontTextStyleBody"/>
          <textInputTraits key="textInputTraits" autocorrectionType="no" spellCheckingType="no"/>
          <userDefinedRuntimeAttributes>
            <userDefinedRuntimeAttribute type="string" keyPath="bindKeyPath" value="{$key}"/>
            <userDefinedRuntimeAttribute type="string" keyPath="bindValidityKeyPath" value="{$key}Validity"/>
          </userDefinedRuntimeAttributes>
          <xsl:call-template name="bound">
            <xsl:with-param name="id" select="concat('xf-setting-', $key, '-field')"/>
            <xsl:with-param name="controller" select="'xf-selection'"/>
          </xsl:call-template>
        </textField>
      </subviews>
      <userDefinedRuntimeAttributes>
        <userDefinedRuntimeAttribute type="string" keyPath="bindRelevantKeyPath" value="{$key}Relevant"/>
      </userDefinedRuntimeAttributes>
      <xsl:call-template name="bound">
        <xsl:with-param name="id" select="concat('xf-setting-', $key)"/>
        <xsl:with-param name="controller" select="'xf-selection'"/>
      </xsl:call-template>
    </stackView>
  </xsl:template>

  <!-- Below the form, what is behind it: the instance now, a label of code
       bound to the form's text of it -->
  <xsl:template name="inspector">
    <stackView opaque="NO" contentMode="scaleToFill" axis="vertical" spacing="10"
               translatesAutoresizingMaskIntoConstraints="NO" id="xf-inspect">
      <rect key="frame" x="208" y="720" width="960" height="600"/>
      <subviews>
        <xsl:call-template name="label">
          <xsl:with-param name="id" select="'xf-inspect-title'"/>
          <xsl:with-param name="text" select="'Behind the form'"/>
          <xsl:with-param name="style" select="'UICTFontTextStyleTitle3'"/>
        </xsl:call-template>
        <xsl:call-template name="label">
          <xsl:with-param name="id" select="'xf-inspect-instance-label'"/>
          <xsl:with-param name="text" select="'The instance, as it is now'"/>
          <xsl:with-param name="style" select="'UICTFontTextStyleHeadline'"/>
        </xsl:call-template>
        <xsl:call-template name="label">
          <xsl:with-param name="id" select="'xf-inspect-instance'"/>
          <xsl:with-param name="style" select="''"/>
          <xsl:with-param name="code" select="true()"/>
          <xsl:with-param name="key" select="'xformsInstance'"/>
        </xsl:call-template>
      </subviews>
      <constraints>
        <constraint firstAttribute="width" constant="960" priority="750" id="xf-inspect-width"/>
      </constraints>
    </stackView>
  </xsl:template>

  <xsl:template name="label">
    <xsl:param name="id" as="xs:string"/>
    <xsl:param name="text" as="xs:string" select="''"/>
    <xsl:param name="style" as="xs:string"/>
    <xsl:param name="secondary" as="xs:boolean" select="false()"/>
    <xsl:param name="key" as="xs:string?" select="()"/>
    <xsl:param name="validity" as="xs:string?" select="()"/>
    <!-- the controller KEY is of, if not the form's model -->
    <xsl:param name="controller" as="xs:string" select="$model-id"/>
    <!-- code: in a fixed-width face, wrapped by character -->
    <xsl:param name="code" as="xs:boolean" select="false()"/>
    <!-- 750: the label keeps its own width in a line, so the other view
         (a label beside it) takes the rest -->
    <xsl:param name="hugging" as="xs:integer" select="251"/>
    <label opaque="NO" userInteractionEnabled="NO" contentMode="left" horizontalHuggingPriority="{$hugging}"
           verticalHuggingPriority="251" text="{$text}" textAlignment="natural"
           lineBreakMode="{if ($code) then 'characterWrap' else 'tailTruncation'}"
           numberOfLines="0" baselineAdjustment="alignBaselines" adjustsFontSizeToFit="NO"
           translatesAutoresizingMaskIntoConstraints="NO" id="{$id}">
      <rect key="frame" x="0.0" y="0.0" width="560" height="21"/>
      <xsl:choose>
        <xsl:when test="$code">
          <fontDescription key="fontDescription" name="Menlo-Regular" family="Menlo" pointSize="12"/>
        </xsl:when>
        <xsl:otherwise>
          <fontDescription key="fontDescription" style="{$style}"/>
        </xsl:otherwise>
      </xsl:choose>
      <xsl:if test="$secondary">
        <color key="textColor" systemColor="secondaryLabelColor"/>
      </xsl:if>
      <nil key="highlightedColor"/>
      <xsl:if test="exists($key)">
        <userDefinedRuntimeAttributes>
          <userDefinedRuntimeAttribute type="string" keyPath="bindKeyPath" value="{$key}"/>
          <xsl:if test="exists($validity)">
            <userDefinedRuntimeAttribute type="string" keyPath="bindValidityKeyPath" value="{$validity}"/>
          </xsl:if>
        </userDefinedRuntimeAttributes>
        <xsl:call-template name="bound">
          <xsl:with-param name="id" select="$id"/>
          <xsl:with-param name="controller" select="$controller"/>
        </xsl:call-template>
      </xsl:if>
    </label>
  </xsl:template>

  <xsl:template name="button">
    <xsl:param name="attributes" as="element()*"/>
    <xsl:variable name="id" select="xfc:uk-id(@key, 'button')"/>
    <button opaque="NO" contentMode="scaleToFill" contentHorizontalAlignment="center"
            contentVerticalAlignment="center" buttonType="system" lineBreakMode="middleTruncation"
            translatesAutoresizingMaskIntoConstraints="NO" id="{$id}">
      <rect key="frame" x="0.0" y="0.0" width="560" height="44"/>
      <!-- at least the hit region (Human Interface Guidelines, Buttons) -->
      <constraints>
        <constraint firstAttribute="height" relation="greaterThanOrEqual" constant="44" id="{$id}-height"/>
      </constraints>
      <fontDescription key="fontDescription" style="UICTFontTextStyleHeadline"/>
      <state key="normal" title="{xfc:uk-label(.)}"/>
      <userDefinedRuntimeAttributes>
        <xsl:sequence select="$attributes"/>
        <!-- a label from the data: the button's title -->
        <xsl:if test="exists(xfc:uk-label-key(.))">
          <userDefinedRuntimeAttribute type="string" keyPath="bindKeyPath" value="{xfc:uk-label-key(.)}"/>
        </xsl:if>
        <xsl:if test="$select eq 'yes'">
          <userDefinedRuntimeAttribute type="string" keyPath="bindLongPressAction" value="select:{xfc:uk-key(@key)}"/>
        </xsl:if>
      </userDefinedRuntimeAttributes>
      <xsl:call-template name="bound">
        <xsl:with-param name="id" select="$id"/>
      </xsl:call-template>
    </button>
  </xsl:template>

  <!-- The outlet that names the form's model (or CONTROLLER) as a view's
       controller. -->
  <xsl:template name="bound">
    <xsl:param name="id" as="xs:string"/>
    <xsl:param name="controller" as="xs:string" select="$model-id"/>
    <connections>
      <outlet property="bindController" destination="{$controller}" id="{$id}-model"/>
    </connections>
  </xsl:template>

</xsl:stylesheet>
