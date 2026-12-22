<?xml version="1.0" encoding="UTF-8"?>
<!-- xforms/emit/appkit.xsl — THE APPKIT .XIB EMITTER, first slice (XI2,
     issue #17, 2026-10-19; the design note's Q8,
     docs/backlog/xforms-compiler.xhtml §3.6 and §3.7).

     INPUT: the compiled-form IR (compiled-form.rnc), and nothing else: the
     IR is the one contract every emitter reads (the note's §4.4).
     OUTPUT, by $output:
       xib       an Interface Builder document (.xib) for the form;
       manifest  the CLASS MANIFEST (appkit-manifest.rnc, beside this file): every class the
                 .xib names — File's Owner's customClass and each
                 controller's objectClassName — with the keys each serves,
                 for the host to register before the nib loads. Both outputs
                 take every name from the functions below, so the names the
                 .xib writes are the classes registered (R17).

     DECISION 3 (decided 2026-10-19, the note's §3.7): each form's classes are
     thin subclasses of one generic adapter ($adapter), registered by Lisp at
     run time; the .xib names the form's own classes. One class per
     CONTROLLER: the owner, the model (an objectController's content), one
     item class per top-level repeat (a tree's levels share it, so every
     child answers the same childrenKeyPath, R1), one choice class per
     select1.

     THE CONFIRMED BINDING SHAPES (the IB oracle's Q1/Q2, the note's §3.6),
     the only ones emitted:
       input, output  objectController, contentObject <- owner self.model;
                      text field value <- selection.KEY
       relevant       hidden <- selection.KEYRelevant through NSNegateBoolean,
                      AND enabled <- selection.KEYRelevant
       readonly       editable <- selection.KEYReadonly through NSNegateBoolean
       repeat         arrayController, contentArray <- owner self.KEYItems;
                      view-based tableView, content <- arrangedObjects then
                      selectionIndexes <- selectionIndexes; a cell's text
                      field value <- its tableCellView's objectValue.KEY
       nested repeat  treeController, childrenKeyPath, contentArray <- owner
                      self.KEYItems; view-based outlineView, content <-
                      arrangedObjects, selectionIndexPaths <- owner
                      KEYSelection
       select1        pop-up, content <- arrangedObjects, contentValues <-
                      arrangedObjects.label, selectedObject <- owner KEYChoice,
                      chained in that order by previousBinding
     and, NOT YET CONFIRMED by the IB oracle (form partial validation,
     intel-fe E1, 2026-10-22; still to be measured under Interface Builder, as R8-R16 are):
       validity       text field textColor <- selection.KEYValidity through
                      the XFormsValidityColor transformer the manifest
                      declares: valid, pending and invalid are three colours,
                      pending never the error colour
       submit         push button, enabled <- owner KEYSubmittable: nothing
                      pending or invalid
       hint           a text field's (or a bound group's label's) toolTip <-
                      selection.KEYHint: its orientation, "still needs: …;
                      assumed: …", worded from the schema's names by the
                      model (form-targets.lisp's ORIENTATION-HINT; intel-fe
                      E2); the field's value binding shows the value as
                      written, kept when invalid
     Every other UI element is NOT emitted, and the manifest says so with its
     reason (<unemitted>): a form is never silently thinned.

     THE EMITTER'S RULES (the IB oracle catalogue's R numbers):
       R1   a treeController always has childrenKeyPath (xfc:ak-child-key)
       R2   nothing in another namespace: the form's metadata is the
            manifest, and the one back-reference the .xib carries is a User
            Defined Runtime Attribute on File's Owner (IB's own vocabulary,
            kept by a re-save, R13)
       R3   toolsVersion and the plug-in version are $tools-version
       R4   a tableHeaderCell has no id
       R5   every tableColumn has a dataCell
       R6   IB's normal form: dependencies with the Cocoa plug-in and the
            Xcode 8 format capability; no customClass="NSObject" on File's
            Owner; selectable="YES" on an editable cell; an autoresizingMask
            on every view (no constraints are written); preferredMaxLayoutWidth
            (width - 4) on a text field; a scroll view's scroll amounts (17,
            10) and its clip view and scrollers inside a 1-point border; a
            header cell's lineBreakMode and borderStyle; scrollers with
            wantsLayer and without hidden; no tableColumn/@width
       R7   a view's bindings in order of their name
       R10  a controller with objectClassName carries its classReference, as
            a re-save would add it
       R17  every name the .xib writes is a manifest class
       R18  the clip view's mask is the editor's, widthSizable heightSizable
     emitter-rules.sch (R1-R5) runs over every emitted .xib with no finding
     (xforms/test/xi2-appkit-emitter.lisp). The runtime rules (R8, R9, R11-
     R16) and IB's verdict on the normal form are still to be measured. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:xfc="urn:cl-xml-vocabularies:xforms-compiler"
    exclude-result-prefixes="#all">

  <!-- xfc:hash, the compiler's own hash (its one owner): the source of
       every IB id. This module is an EMITTER, not one of the compiler's:
       it lives in xforms/emit/, beside the compiler, because an emitter is
       target-specific and the compiler's modules (xforms/xsl/) never are
       (the three-layer rule's guards, xe2-layers.lisp). -->
  <xsl:include href="../xsl/hash.xsl"/>

  <xsl:output method="xml" encoding="UTF-8" indent="yes"/>

  <!-- xib | manifest | conformance (intel-xsw X3) -->
  <xsl:param name="output" as="xs:string" select="'xib'"/>
  <!-- the form's class-name prefix; default from the source hash, so a
       changed form registers new classes (Objective-C classes cannot be
       unregistered) -->
  <xsl:param name="class-prefix" as="xs:string" select="''"/>
  <!-- the generic adapter every form class subclasses (the note's §3.1) -->
  <xsl:param name="adapter" as="xs:string" select="'FormKVCAdapter'"/>
  <!-- the Xcode targeted: 25098 is Xcode 27.1 (R3) -->
  <xsl:param name="tools-version" as="xs:string" select="'25098'"/>

  <xsl:variable name="ir" select="/compiled-form"/>
  <xsl:variable name="prefix" as="xs:string"
      select="if ($class-prefix ne '') then $class-prefix
              else concat('XForm', substring-before(substring-after($ir/@source-hash, ':'), '-'))"/>

  <!-- ===================================================== NAMES (one owner) -->

  <!-- An IR key (an NCName) as an Objective-C identifier: its alphanumeric
       runs, each capitalized, joined; a leading digit gets K. -->
  <xsl:function name="xfc:ak-objc" as="xs:string">
    <xsl:param name="key" as="xs:string"/>
    <xsl:variable name="s" select="string-join(tokenize($key, '[^A-Za-z0-9]+')[. ne '']
                                     ! concat(upper-case(substring(., 1, 1)), substring(., 2)), '')"/>
    <xsl:sequence select="if (matches($s, '^[0-9]')) then concat('K', $s) else $s"/>
  </xsl:function>

  <!-- An IR key as a KVC key: xfc:ak-objc, its first letter lower case. A
       KVC key is an identifier: no XPath and no `.' (a key path's
       separator) can be one (the note's §3.2). -->
  <xsl:function name="xfc:ak-kvc" as="xs:string">
    <xsl:param name="key" as="xs:string"/>
    <xsl:variable name="o" select="xfc:ak-objc($key)"/>
    <xsl:sequence select="concat(lower-case(substring($o, 1, 1)), substring($o, 2))"/>
  </xsl:function>

  <xsl:function name="xfc:ak-owner-class" as="xs:string">
    <xsl:sequence select="concat($prefix, 'Owner')"/>
  </xsl:function>
  <xsl:function name="xfc:ak-model-class" as="xs:string">
    <xsl:sequence select="concat($prefix, 'Model')"/>
  </xsl:function>
  <!-- a top-level repeat's item class (a tree's levels share it) -->
  <xsl:function name="xfc:ak-item-class" as="xs:string">
    <xsl:param name="repeat" as="element(repeat)"/>
    <xsl:sequence select="concat($prefix, xfc:ak-objc($repeat/@key), 'Item')"/>
  </xsl:function>
  <xsl:function name="xfc:ak-choice-class" as="xs:string">
    <xsl:param name="control" as="element(control)"/>
    <xsl:sequence select="concat($prefix, xfc:ak-objc($control/@key), 'Choice')"/>
  </xsl:function>
  <!-- a tree's one child key, the union of its inner repeats (R1; the note's
       §3.2: "ONE child key on every item adapter") -->
  <xsl:function name="xfc:ak-child-key" as="xs:string">
    <xsl:param name="repeat" as="element(repeat)"/>
    <xsl:sequence select="concat(xfc:ak-kvc($repeat/@key), 'Children')"/>
  </xsl:function>
  <!-- File's Owner's keys, one suffix per family so that no two families
       and no fixed key (model, the runtime attribute's) can spell the same
       key: a repeat's items, a tree's selected index paths, a select1's
       selected choice and its choices -->
  <xsl:function name="xfc:ak-items-key" as="xs:string">
    <xsl:param name="repeat" as="element(repeat)"/>
    <xsl:sequence select="concat(xfc:ak-kvc($repeat/@key), 'Items')"/>
  </xsl:function>
  <xsl:function name="xfc:ak-selection-key" as="xs:string">
    <xsl:param name="repeat" as="element(repeat)"/>
    <xsl:sequence select="concat(xfc:ak-kvc($repeat/@key), 'Selection')"/>
  </xsl:function>
  <xsl:function name="xfc:ak-choice-key" as="xs:string">
    <xsl:param name="control" as="element(control)"/>
    <xsl:sequence select="concat(xfc:ak-kvc($control/@key), 'Choice')"/>
  </xsl:function>
  <xsl:function name="xfc:ak-choices-key" as="xs:string">
    <xsl:param name="control" as="element(control)"/>
    <xsl:sequence select="concat(xfc:ak-kvc($control/@key), 'Choices')"/>
  </xsl:function>
  <!-- the key File's Owner's runtime attribute sets: the source form's hash,
       the .xib's back-reference to the form (R2, R13) -->
  <xsl:variable name="form-attribute-key" select="'xformsSourceHash'"/>

  <!-- An Interface Builder id (`abc-de-fgh') from SEED, by xfc:hash: stable
       across regenerations, so a regenerated .xib diffs readably (the
       note's §3.3). Uniqueness is checked over the whole document
       (xfc:ak-checked). -->
  <xsl:function name="xfc:ak-id" as="xs:string">
    <xsl:param name="seed" as="xs:string"/>
    <xsl:variable name="h" select="tokenize(substring-after(xfc:hash($seed), ':'), '-') ! xs:integer(.)"/>
    <xsl:variable name="alphabet" select="'0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz'"/>
    <xsl:variable name="c" select="for $n in ($h[1], $h[1] idiv 62, $h[1] idiv 3844, $h[1] idiv 238328,
                                              $h[2], $h[2] idiv 62, $h[2] idiv 3844, $h[2] idiv 238328)
                                   return substring($alphabet, $n mod 62 + 1, 1)"/>
    <xsl:sequence select="concat($c[1], $c[2], $c[3], '-', $c[4], $c[5], '-', $c[6], $c[7], $c[8])"/>
  </xsl:function>

  <!-- ===================================================== SHAPES (one owner) -->

  <!-- What E becomes: field, popup, cell, table, outline, nested (a repeat
       inside a tree), or '' (not emitted). -->
  <xsl:function name="xfc:ak-shape" as="xs:string">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="
      if ($e/ancestor::switch) then ''
      else if ($e/self::control) then
        (if ($e/ancestor::template) then (if ($e/@kind = ('input', 'output')) then 'cell' else '')
         else if ($e/@kind = ('input', 'output')) then 'field'
         else if ($e/@kind = 'select1') then 'popup'
         else if ($e/@kind = 'submit') then 'button'
         else '')
      else if ($e/self::repeat) then
        (if ($e/ancestor::template) then 'nested'
         else if ($e/template//repeat) then 'outline' else 'table')
      else ''"/>
  </xsl:function>

  <!-- Why E is not emitted, or () when it is. -->
  <xsl:function name="xfc:ak-unemitted" as="xs:string?">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="
      if ($e/self::switch[not(ancestor::switch)]) then
        'switch: not in the first slice; no case of it is emitted'
      else if ($e/ancestor::switch) then ()
      else if ($e/self::control and xfc:ak-shape($e) eq '') then
        (if ($e/ancestor::template)
         then concat($e/@kind, ' in a repeat: the oracle confirmed a cell as a text field only')
         else concat($e/@kind, ': no binding shape the IB oracle confirmed'))
      else ()"/>
  </xsl:function>

  <!-- The UI elements emitted as a row of the form's view, in document
       order: a group's static label, a field, a pop-up, a table, an
       outline. -->
  <xsl:variable name="rows" as="element()*"
      select="$ir/ui//(group[label/@text] | control | repeat)
                [not(ancestor::template)][not(ancestor::switch)]
                [self::group or xfc:ak-shape(.) = ('field', 'popup', 'button', 'table', 'outline')]"/>

  <!-- the controls a table's or a tree's columns show: every cell under it -->
  <xsl:function name="xfc:ak-cells" as="element(control)*">
    <xsl:param name="repeat" as="element(repeat)"/>
    <xsl:sequence select="$repeat/template//control[xfc:ak-shape(.) eq 'cell']"/>
  </xsl:function>

  <!-- The states CONTROL binds, in order of name: relevant (hidden and
       enabled) when a bind decides it, readonly (editable) when a bind
       decides it and the control is editable — the two aspects a confirmed
       binding shows (the note's §3.6) — and validity (textColor) on a text
       field whose validity can move (xfc:ak-validity-p). The manifest's
       state keys and the .xib's state bindings both read this. -->
  <xsl:function name="xfc:ak-states" as="xs:string*">
    <xsl:param name="control" as="element(control)"/>
    <xsl:sequence select="('hint'[xfc:ak-validity-p($control)],
                           'readonly'[$control/state/@aspect = 'readonly'][$control/@kind = 'input'],
                           'relevant'[$control/state/@aspect = 'relevant'],
                           'validity'[xfc:ak-validity-p($control)])"/>
  </xsl:function>

  <!-- Can CONTROL's validity move, so that a text field shows it? When a
       bind decides its node's validity or requiredness (the IR's state
       aspects valid and required), or its model is held to an XML Schema
       (the IR model's @schema): then it is one of three, valid, pending or
       invalid (form partial validation, docs/backlog/form-partial-
       validation.xhtml; intel-fe E1, 2026-10-22). Text fields only: a
       pop-up has no confirmed text colour. -->
  <xsl:function name="xfc:ak-validity-p" as="xs:boolean">
    <xsl:param name="control" as="element(control)"/>
    <xsl:sequence select="$control/@kind = ('input', 'output')
                          and ($control/state/@aspect = ('valid', 'required')
                               or $ir/model[@key = $control/@model]/@schema = 'true')"/>
  </xsl:function>

  <!-- Does GROUP's label show a hint? When it is bound in a model held to
       an XML Schema: its node's completion set ("still needs: postcode") is
       the group's orientation (intel-fe E2, 2026-10-22). -->
  <xsl:function name="xfc:ak-group-hint-p" as="xs:boolean">
    <xsl:param name="group" as="element(group)"/>
    <xsl:sequence select="exists($group/@model) and (exists($group/@ref) or exists($group/@bind))
                          and $ir/model[@key = $group/@model]/@schema = 'true'"/>
  </xsl:function>

  <!-- the transformer a validity binding goes through, and its colours, one
       per state: pending is "still to fill", never the error colour (the
       manifest declares it for the adapter to register) -->
  <xsl:variable name="validity-transformer" select="'XFormsValidityColor'"/>
  <xsl:variable name="validity-colours" as="element(map)+">
    <map validity="valid" colour="controlTextColor"/>
    <map validity="pending" colour="placeholderTextColor"/>
    <map validity="invalid" colour="systemRedColor"/>
  </xsl:variable>

  <!-- a submit control's owner key: KEYSubmittable, true when nothing the
       form holds is pending or invalid -->
  <xsl:function name="xfc:ak-submittable-key" as="xs:string">
    <xsl:param name="control" as="element(control)"/>
    <xsl:sequence select="concat(xfc:ak-kvc($control/@key), 'Submittable')"/>
  </xsl:function>

  <!-- The state key of CONTROL's (or a group's) ASPECT: KEYReadonly,
       KEYRelevant, KEYValidity, KEYHint. -->
  <xsl:function name="xfc:ak-state-key" as="xs:string">
    <xsl:param name="control" as="element()"/>
    <xsl:param name="aspect" as="xs:string"/>
    <xsl:sequence select="concat(xfc:ak-kvc($control/@key), upper-case(substring($aspect, 1, 1)), substring($aspect, 2))"/>
  </xsl:function>

  <!-- ===================================================== GEOMETRY -->

  <xsl:variable name="width" select="480"/>
  <xsl:function name="xfc:ak-row-height" as="xs:integer">
    <xsl:param name="row" as="element()"/>
    <xsl:sequence select="if ($row/self::repeat) then 160 else 30"/>
  </xsl:function>
  <xsl:variable name="height" select="40 + sum($rows ! xfc:ak-row-height(.))"/>
  <!-- the y (from the bottom, AppKit's origin) of the top of ROW's slot -->
  <xsl:function name="xfc:ak-row-top" as="xs:integer">
    <xsl:param name="row" as="element()"/>
    <xsl:variable name="i" select="index-of($rows ! generate-id(.), generate-id($row))"/>
    <xsl:sequence select="$height - 20 - sum(subsequence($rows, 1, $i - 1) ! xfc:ak-row-height(.))"/>
  </xsl:function>

  <!-- ===================================================== ENTRY -->

  <xsl:template match="/">
    <xsl:choose>
      <xsl:when test="$output eq 'manifest'"><xsl:call-template name="manifest"/></xsl:when>
      <xsl:when test="$output eq 'conformance'"><xsl:call-template name="conformance"/></xsl:when>
      <xsl:otherwise>
        <xsl:variable name="xib"><xsl:call-template name="xib"/></xsl:variable>
        <xsl:sequence select="xfc:ak-checked($xib)"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>

  <!-- DOC unchanged, unless two of its elements share an id or two of its
       classes or keys collide once spelled for Objective-C: then the
       emitter halts on xfc:appkit-exception rather than write a document
       Interface Builder would mis-read. -->
  <xsl:function name="xfc:ak-checked" as="document-node()">
    <xsl:param name="doc" as="document-node()"/>
    <xsl:variable name="ids" select="$doc//@id[not(starts-with(., '-'))] ! string(.)"/>
    <xsl:variable name="dup-ids" select="distinct-values($ids[index-of($ids, .)[2]])"/>
    <xsl:if test="exists($dup-ids)">
      <xsl:sequence select="error(QName('urn:cl-xml-vocabularies:xforms-compiler', 'xfc:appkit-exception'),
                                  concat('two elements share the id ', string-join($dup-ids, ', ')))"/>
    </xsl:if>
    <xsl:variable name="manifest"><xsl:call-template name="manifest"/></xsl:variable>
    <xsl:for-each select="$manifest/appkit-manifest/class">
      <xsl:variable name="keys" select="key/@name ! string(.)"/>
      <xsl:variable name="dup-keys" select="distinct-values($keys[index-of($keys, .)[2]])"/>
      <xsl:if test="exists($dup-keys)">
        <xsl:sequence select="error(QName('urn:cl-xml-vocabularies:xforms-compiler', 'xfc:appkit-exception'),
                                    concat('class ', @name, ' serves the key ', string-join($dup-keys, ', '),
                                           ' twice: two IR keys spell the same KVC key'))"/>
      </xsl:if>
    </xsl:for-each>
    <xsl:variable name="classes" select="$manifest/appkit-manifest/class/@name ! string(.)"/>
    <xsl:if test="count($classes) ne count(distinct-values($classes))">
      <xsl:sequence select="error(QName('urn:cl-xml-vocabularies:xforms-compiler', 'xfc:appkit-exception'),
                                  'two IR keys spell the same class name')"/>
    </xsl:if>
    <xsl:sequence select="$doc"/>
  </xsl:function>

  <!-- ===================================================== CONFORMANCE -->

  <!-- What E, emitted, does not do that XForms 1.1 says it should (intel-xsw
       X3, 2026-10-22): each a named limitation in the conformance report. -->
  <xsl:function name="xfc:ak-limitations" as="xs:string*">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="(
      'group: a static label row; the group is not a container view, its controls are rows of the form'[$e/self::group],
      'group in a repeat: its label is not shown, its controls are the item''s cells'[$e/self::group][$e/ancestor::template],
      'submit: enabled bound to KEYSubmittable, a shape the IB oracle has not yet confirmed (not yet measured)'[$e/self::control[xfc:ak-shape(.) eq 'button']],
      'select1: a pop-up of the adapter''s choices, its validity not shown (a pop-up has no confirmed text colour)'[$e/self::control[xfc:ak-shape(.) eq 'popup']])"/>
  </xsl:function>

  <!-- The conformance report (intel-xsw X3): one element per control,
       group, repeat and switch, its status read from xfc:ak-unemitted and
       xfc:ak-limitations, the functions the .xib and the manifest are
       written by. A UI element inside a switch is reported with its
       switch's reason. -->
  <xsl:template name="conformance">
    <conformance target="appkit">
      <xsl:for-each select="$ir/ui//(control | group | repeat | switch)">
        <element key="{@key}" kind="{(@kind, local-name())[1]}"
                 in-repeat="{exists(ancestor::template[parent::repeat])}">
          <xsl:variable name="why" select="(xfc:ak-unemitted(.),
                                            if (ancestor::switch) then xfc:ak-unemitted((ancestor::switch)[1]) else ())[1]"/>
          <xsl:variable name="limits" select="xfc:ak-limitations(.)"/>
          <xsl:attribute name="status" select="if (exists($why)) then 'not-emitted' else if (exists($limits)) then 'limited' else 'emitted'"/>
          <!-- the row style it draws: every field and pop-up already
               beside its label (150 points at the left, the Mac's form
               convention), whatever form-layout.xsl would choose -->
          <xsl:attribute name="row" select="if (xfc:ak-shape(.) = ('field', 'popup')) then 'beside'
                                            else if (xfc:ak-shape(.) eq 'button') then 'button'
                                            else if (self::group) then 'section' else (@kind, local-name())[1]"/>
          <xsl:for-each select="($why, $limits)"><reason text="{.}"/></xsl:for-each>
        </element>
      </xsl:for-each>
      <common text="validity, hint and submit bindings are not yet confirmed by the IB oracle (not yet measured; R8-R16)"/>
    </conformance>
  </xsl:template>

  <!-- ===================================================== THE MANIFEST -->

  <xsl:template name="manifest">
    <appkit-manifest source-hash="{$ir/@source-hash}" compiler-hash="{$ir/@compiler-hash}"
                     adapter="{$adapter}" tools-version="{$tools-version}">
      <class name="{xfc:ak-owner-class()}" role="owner" super="{$adapter}">
        <key name="model" serves="model"/>
        <key name="{$form-attribute-key}" serves="runtime-attribute"/>
        <xsl:for-each select="$rows[self::repeat]">
          <key name="{xfc:ak-items-key(.)}" serves="items" repeat="{@key}"/>
          <xsl:if test="xfc:ak-shape(.) eq 'outline'">
            <key name="{xfc:ak-selection-key(.)}" serves="selection-index-paths" repeat="{@key}"/>
          </xsl:if>
        </xsl:for-each>
        <xsl:for-each select="$rows[self::control][xfc:ak-shape(.) eq 'popup']">
          <key name="{xfc:ak-choice-key(.)}" serves="selected-choice" control="{@key}"/>
          <key name="{xfc:ak-choices-key(.)}" serves="choices" control="{@key}"/>
        </xsl:for-each>
        <xsl:for-each select="$rows[self::control][xfc:ak-shape(.) eq 'button']">
          <key name="{xfc:ak-submittable-key(.)}" serves="submittable" control="{@key}"/>
        </xsl:for-each>
      </class>
      <class name="{xfc:ak-model-class()}" role="model" super="{$adapter}">
        <xsl:for-each select="$rows[self::control or self::group]">
          <xsl:if test="self::group[xfc:ak-group-hint-p(.)]">
            <key name="{xfc:ak-state-key(., 'hint')}" serves="hint" control="{@key}"/>
          </xsl:if>
          <xsl:if test="xfc:ak-shape(.) eq 'field'">
            <key name="{xfc:ak-kvc(@key)}" serves="value" control="{@key}"/>
          </xsl:if>
          <xsl:if test="self::control"><xsl:call-template name="state-keys"/></xsl:if>
        </xsl:for-each>
        <xsl:call-template name="affects">
          <xsl:with-param name="controls" select="$rows[self::control][xfc:ak-shape(.) eq 'field']"/>
        </xsl:call-template>
      </class>
      <xsl:for-each select="$rows[self::repeat]">
        <class name="{xfc:ak-item-class(.)}" role="item" super="{$adapter}" repeat="{@key}">
          <xsl:for-each select="xfc:ak-cells(.)">
            <key name="{xfc:ak-kvc(@key)}" serves="value" control="{@key}"/>
            <xsl:call-template name="state-keys"/>
          </xsl:for-each>
          <xsl:if test="xfc:ak-shape(.) eq 'outline'">
            <key name="{xfc:ak-child-key(.)}" serves="children"
                 repeats="{string-join(template//repeat/@key, ' ')}"/>
          </xsl:if>
          <xsl:call-template name="affects">
            <xsl:with-param name="controls" select="xfc:ak-cells(.)"/>
          </xsl:call-template>
        </class>
      </xsl:for-each>
      <xsl:for-each select="$rows[self::control][xfc:ak-shape(.) eq 'popup']">
        <class name="{xfc:ak-choice-class(.)}" role="choice" super="{$adapter}" control="{@key}">
          <key name="label" serves="label"/>
          <key name="value" serves="value"/>
        </class>
      </xsl:for-each>
      <xsl:if test="$ir/ui//control[xfc:ak-states(.) = 'validity']">
        <transformer name="{$validity-transformer}" serves="validity">
          <xsl:sequence select="$validity-colours"/>
        </transformer>
      </xsl:if>
      <xsl:for-each select="$ir/ui//(control | switch)">
        <xsl:variable name="why" select="xfc:ak-unemitted(.)"/>
        <xsl:if test="exists($why)">
          <unemitted key="{@key}" element="{local-name()}">
            <xsl:if test="@kind"><xsl:attribute name="kind" select="@kind"/></xsl:if>
            <xsl:attribute name="reason" select="$why"/>
          </unemitted>
        </xsl:if>
      </xsl:for-each>
    </appkit-manifest>
  </xsl:template>

  <!-- the context control's state keys (xfc:ak-states) -->
  <xsl:template name="state-keys">
    <xsl:variable name="control" select="."/>
    <xsl:for-each select="xfc:ak-states($control)">
      <key name="{xfc:ak-state-key($control, .)}" serves="{.}" control="{$control/@key}"/>
    </xsl:for-each>
  </xsl:template>

  <!-- A dependent key (R12): KEY's value changes with BY's, where both are
       controls of the same class bound by bind and the IR's static graph
       has the calculate edge between their binds. A cross-check only: the
       change feed is the source of truth (the note's §3.2). -->
  <xsl:template name="affects">
    <xsl:param name="controls" as="element(control)*"/>
    <xsl:for-each select="$controls[@bind]">
      <xsl:variable name="to" select="."/>
      <xsl:for-each select="$controls[@bind = $ir/edge[@aspect = 'calculate'][@to = $to/@bind]/@from]">
        <affects key="{xfc:ak-kvc($to/@key)}" by="{xfc:ak-kvc(@key)}"/>
      </xsl:for-each>
    </xsl:for-each>
  </xsl:template>

  <!-- ===================================================== THE .XIB -->

  <xsl:template name="xib">
    <document type="com.apple.InterfaceBuilder3.Cocoa.XIB" version="3.0"
              toolsVersion="{$tools-version}" targetRuntime="MacOSX.Cocoa"
              propertyAccessControl="none" useAutolayout="YES"
              customObjectInstantitationMethod="direct">
      <dependencies>
        <plugIn identifier="com.apple.InterfaceBuilder.CocoaPlugin" version="{$tools-version}"/>
        <capability name="documents saved in the Xcode 8 format" minToolsVersion="8.0"/>
      </dependencies>
      <objects>
        <customObject id="-2" userLabel="File's Owner" customClass="{xfc:ak-owner-class()}">
          <userDefinedRuntimeAttributes>
            <userDefinedRuntimeAttribute type="string" keyPath="{$form-attribute-key}" value="{$ir/@source-hash}"/>
          </userDefinedRuntimeAttributes>
        </customObject>
        <customObject id="-1" userLabel="First Responder" customClass="FirstResponder"/>
        <customObject id="-3" userLabel="Application" customClass="NSObject"/>
        <customView id="{xfc:ak-id('form/view')}">
          <rect key="frame" x="0.0" y="0.0" width="{$width}" height="{$height}"/>
          <autoresizingMask key="autoresizingMask" flexibleMaxX="YES" flexibleMinY="YES"/>
          <subviews>
            <xsl:apply-templates select="$rows" mode="row"/>
          </subviews>
        </customView>
        <objectController id="{xfc:ak-id('form/controller')}" objectClassName="{xfc:ak-model-class()}">
          <classReference key="objectClass" className="{xfc:ak-model-class()}"/>
          <connections>
            <binding destination="-2" name="contentObject" keyPath="self.model" id="{xfc:ak-id('form/controller/contentObject')}"/>
          </connections>
        </objectController>
        <xsl:apply-templates select="$rows" mode="controller"/>
      </objects>
    </document>
  </xsl:template>

  <!-- a binding element; NAME's options, by transformer -->
  <xsl:template name="binding">
    <xsl:param name="seed" as="xs:string"/>
    <xsl:param name="destination" as="xs:string"/>
    <xsl:param name="name" as="xs:string"/>
    <xsl:param name="key-path" as="xs:string"/>
    <xsl:param name="previous" as="xs:string?" select="()"/>
    <xsl:param name="negate" as="xs:boolean" select="false()"/>
    <xsl:param name="transformer" as="xs:string?" select="if ($negate) then 'NSNegateBoolean' else ()"/>
    <binding destination="{$destination}" name="{$name}" keyPath="{$key-path}">
      <xsl:if test="exists($previous)">
        <xsl:attribute name="previousBinding" select="xfc:ak-id(concat('binding/', $seed, '/', $previous))"/>
      </xsl:if>
      <xsl:attribute name="id" select="xfc:ak-id(concat('binding/', $seed, '/', $name))"/>
      <xsl:if test="exists($transformer)">
        <dictionary key="options">
          <string key="NSValueTransformerName"><xsl:value-of select="$transformer"/></string>
        </dictionary>
      </xsl:if>
    </binding>
  </xsl:template>

  <!-- The state bindings of CONTROL through DESTINATION's PATH (selection.
       or objectValue.), with VALUE, in order of their name (R7): editable,
       enabled, hidden, textColor, toolTip, value. -->
  <xsl:template name="state-bindings">
    <xsl:param name="control" as="element(control)"/>
    <xsl:param name="destination" as="xs:string"/>
    <xsl:param name="path" as="xs:string"/>
    <xsl:param name="value" as="xs:boolean" select="true()"/>
    <xsl:variable name="seed" select="concat('control/', $control/@key)"/>
    <xsl:if test="xfc:ak-states($control) = 'readonly'">
      <xsl:call-template name="binding">
        <xsl:with-param name="seed" select="$seed"/>
        <xsl:with-param name="destination" select="$destination"/>
        <xsl:with-param name="name" select="'editable'"/>
        <xsl:with-param name="key-path" select="concat($path, xfc:ak-state-key($control, 'readonly'))"/>
        <xsl:with-param name="negate" select="true()"/>
      </xsl:call-template>
    </xsl:if>
    <xsl:if test="xfc:ak-states($control) = 'relevant'">
      <xsl:call-template name="binding">
        <xsl:with-param name="seed" select="$seed"/>
        <xsl:with-param name="destination" select="$destination"/>
        <xsl:with-param name="name" select="'enabled'"/>
        <xsl:with-param name="key-path" select="concat($path, xfc:ak-state-key($control, 'relevant'))"/>
      </xsl:call-template>
      <xsl:call-template name="binding">
        <xsl:with-param name="seed" select="$seed"/>
        <xsl:with-param name="destination" select="$destination"/>
        <xsl:with-param name="name" select="'hidden'"/>
        <xsl:with-param name="key-path" select="concat($path, xfc:ak-state-key($control, 'relevant'))"/>
        <xsl:with-param name="negate" select="true()"/>
      </xsl:call-template>
    </xsl:if>
    <xsl:if test="xfc:ak-states($control) = 'validity'">
      <xsl:call-template name="binding">
        <xsl:with-param name="seed" select="$seed"/>
        <xsl:with-param name="destination" select="$destination"/>
        <xsl:with-param name="name" select="'textColor'"/>
        <xsl:with-param name="key-path" select="concat($path, xfc:ak-state-key($control, 'validity'))"/>
        <xsl:with-param name="transformer" select="$validity-transformer"/>
      </xsl:call-template>
    </xsl:if>
    <xsl:if test="xfc:ak-states($control) = 'hint'">
      <xsl:call-template name="binding">
        <xsl:with-param name="seed" select="$seed"/>
        <xsl:with-param name="destination" select="$destination"/>
        <xsl:with-param name="name" select="'toolTip'"/>
        <xsl:with-param name="key-path" select="concat($path, xfc:ak-state-key($control, 'hint'))"/>
      </xsl:call-template>
    </xsl:if>
    <xsl:if test="$value">
      <xsl:call-template name="binding">
        <xsl:with-param name="seed" select="$seed"/>
        <xsl:with-param name="destination" select="$destination"/>
        <xsl:with-param name="name" select="'value'"/>
        <xsl:with-param name="key-path" select="concat($path, xfc:ak-kvc($control/@key))"/>
      </xsl:call-template>
    </xsl:if>
  </xsl:template>

  <!-- A text field: editable for input, a label for output and static text.
       TEXT is a static label's title. -->
  <xsl:template name="text-field">
    <xsl:param name="seed" as="xs:string"/>
    <xsl:param name="x" as="xs:integer"/>
    <xsl:param name="y" as="xs:integer"/>
    <xsl:param name="w" as="xs:integer"/>
    <xsl:param name="editable" as="xs:boolean"/>
    <xsl:param name="text" as="xs:string?" select="()"/>
    <xsl:param name="mask" as="xs:string" select="'flexibleMaxX flexibleMinY'"/>
    <xsl:param name="connections" as="element()*" select="()"/>
    <textField verticalHuggingPriority="750" preferredMaxLayoutWidth="{$w - 4}" id="{xfc:ak-id($seed)}">
      <xsl:if test="not($editable)">
        <xsl:attribute name="horizontalHuggingPriority" select="251"/>
      </xsl:if>
      <rect key="frame" x="{$x}" y="{$y}" width="{$w}" height="21"/>
      <autoresizingMask key="autoresizingMask">
        <xsl:for-each select="tokenize($mask, ' ')">
          <xsl:attribute name="{.}" select="'YES'"/>
        </xsl:for-each>
      </autoresizingMask>
      <textFieldCell key="cell" lineBreakMode="clipping" id="{xfc:ak-id(concat($seed, '/cell'))}">
        <xsl:choose>
          <xsl:when test="$editable">
            <xsl:attribute name="scrollable" select="'YES'"/>
            <xsl:attribute name="selectable" select="'YES'"/>
            <xsl:attribute name="editable" select="'YES'"/>
            <xsl:attribute name="sendsActionOnEndEditing" select="'YES'"/>
            <xsl:attribute name="borderStyle" select="'bezel'"/>
            <xsl:attribute name="drawsBackground" select="'YES'"/>
          </xsl:when>
          <xsl:otherwise>
            <xsl:attribute name="title" select="($text, '')[1]"/>
          </xsl:otherwise>
        </xsl:choose>
        <font key="font" metaFont="system"/>
        <color key="textColor" name="{if ($editable) then 'controlTextColor' else 'labelColor'}" catalog="System" colorSpace="catalog"/>
        <color key="backgroundColor" name="textBackgroundColor" catalog="System" colorSpace="catalog"/>
      </textFieldCell>
      <xsl:if test="exists($connections)">
        <connections><xsl:sequence select="$connections"/></connections>
      </xsl:if>
    </textField>
  </xsl:template>

  <!-- a row's label: the control's static label at the left -->
  <xsl:template name="row-label">
    <xsl:param name="row" as="element()"/>
    <xsl:if test="$row/label/@text">
      <xsl:call-template name="text-field">
        <xsl:with-param name="seed" select="concat('label/', $row/@key)"/>
        <xsl:with-param name="x" select="20"/>
        <xsl:with-param name="y" select="xfc:ak-row-top($row) - 25"/>
        <xsl:with-param name="w" select="150"/>
        <xsl:with-param name="editable" select="false()"/>
        <xsl:with-param name="text" select="string($row/label/@text)"/>
      </xsl:call-template>
    </xsl:if>
  </xsl:template>

  <!-- ROWS: a group's static label -->
  <xsl:template match="group" mode="row">
    <xsl:variable name="hint" as="element()*">
      <xsl:if test="xfc:ak-group-hint-p(.)">
        <xsl:call-template name="binding">
          <xsl:with-param name="seed" select="concat('group/', @key)"/>
          <xsl:with-param name="destination" select="xfc:ak-id('form/controller')"/>
          <xsl:with-param name="name" select="'toolTip'"/>
          <xsl:with-param name="key-path" select="concat('selection.', xfc:ak-state-key(., 'hint'))"/>
        </xsl:call-template>
      </xsl:if>
    </xsl:variable>
    <xsl:call-template name="text-field">
      <xsl:with-param name="seed" select="concat('group/', @key)"/>
      <xsl:with-param name="x" select="20"/>
      <xsl:with-param name="y" select="xfc:ak-row-top(.) - 25"/>
      <xsl:with-param name="w" select="$width - 40"/>
      <xsl:with-param name="editable" select="false()"/>
      <xsl:with-param name="text" select="string(label/@text)"/>
      <xsl:with-param name="connections" select="$hint"/>
    </xsl:call-template>
  </xsl:template>

  <!-- ROWS: input and output, through the model's objectController -->
  <xsl:template match="control[xfc:ak-shape(.) eq 'field']" mode="row">
    <xsl:call-template name="row-label"><xsl:with-param name="row" select="."/></xsl:call-template>
    <xsl:variable name="bindings" as="element()*">
      <xsl:call-template name="state-bindings">
        <xsl:with-param name="control" select="."/>
        <xsl:with-param name="destination" select="xfc:ak-id('form/controller')"/>
        <xsl:with-param name="path" select="'selection.'"/>
      </xsl:call-template>
    </xsl:variable>
    <xsl:call-template name="text-field">
      <xsl:with-param name="seed" select="concat('control/', @key)"/>
      <xsl:with-param name="x" select="180"/>
      <xsl:with-param name="y" select="xfc:ak-row-top(.) - 25"/>
      <xsl:with-param name="w" select="$width - 200"/>
      <xsl:with-param name="editable" select="@kind = 'input'"/>
      <xsl:with-param name="connections" select="$bindings"/>
    </xsl:call-template>
  </xsl:template>

  <!-- ROWS: select1, a pop-up over its choices' arrayController -->
  <xsl:template match="control[xfc:ak-shape(.) eq 'popup']" mode="row">
    <xsl:call-template name="row-label"><xsl:with-param name="row" select="."/></xsl:call-template>
    <xsl:variable name="seed" select="concat('control/', @key)"/>
    <xsl:variable name="choices" select="xfc:ak-id(concat('controller/', @key))"/>
    <popUpButton verticalHuggingPriority="750" id="{xfc:ak-id($seed)}">
      <rect key="frame" x="177" y="{xfc:ak-row-top(.) - 26}" width="{$width - 194}" height="25"/>
      <autoresizingMask key="autoresizingMask" flexibleMaxX="YES" flexibleMinY="YES"/>
      <popUpButtonCell key="cell" type="push" bezelStyle="rounded" alignment="left" lineBreakMode="truncatingTail"
                       borderStyle="borderAndBezel" imageScaling="proportionallyDown" inset="2"
                       id="{xfc:ak-id(concat($seed, '/cell'))}">
        <behavior key="behavior" lightByBackground="YES" lightByGray="YES"/>
        <font key="font" metaFont="menu"/>
        <menu key="menu" id="{xfc:ak-id(concat($seed, '/menu'))}"/>
      </popUpButtonCell>
      <connections>
        <xsl:call-template name="binding">
          <xsl:with-param name="seed" select="$seed"/>
          <xsl:with-param name="destination" select="$choices"/>
          <xsl:with-param name="name" select="'content'"/>
          <xsl:with-param name="key-path" select="'arrangedObjects'"/>
        </xsl:call-template>
        <xsl:call-template name="binding">
          <xsl:with-param name="seed" select="$seed"/>
          <xsl:with-param name="destination" select="$choices"/>
          <xsl:with-param name="name" select="'contentValues'"/>
          <xsl:with-param name="key-path" select="'arrangedObjects.label'"/>
          <xsl:with-param name="previous" select="'content'"/>
        </xsl:call-template>
        <xsl:call-template name="state-bindings">
          <xsl:with-param name="control" select="."/>
          <xsl:with-param name="destination" select="xfc:ak-id('form/controller')"/>
          <xsl:with-param name="path" select="'selection.'"/>
          <xsl:with-param name="value" select="false()"/>
        </xsl:call-template>
        <xsl:call-template name="binding">
          <xsl:with-param name="seed" select="$seed"/>
          <xsl:with-param name="destination" select="'-2'"/>
          <xsl:with-param name="name" select="'selectedObject'"/>
          <xsl:with-param name="key-path" select="xfc:ak-choice-key(.)"/>
          <xsl:with-param name="previous" select="'contentValues'"/>
        </xsl:call-template>
      </connections>
    </popUpButton>
  </xsl:template>

  <!-- ROWS: submit, a push button enabled while nothing the form holds is
       pending or invalid (owner KEYSubmittable; at submission pending counts
       as invalid, afl-fp P5) -->
  <xsl:template match="control[xfc:ak-shape(.) eq 'button']" mode="row">
    <xsl:variable name="seed" select="concat('control/', @key)"/>
    <button verticalHuggingPriority="750" id="{xfc:ak-id($seed)}">
      <rect key="frame" x="174" y="{xfc:ak-row-top(.) - 29}" width="120" height="32"/>
      <autoresizingMask key="autoresizingMask" flexibleMaxX="YES" flexibleMinY="YES"/>
      <buttonCell key="cell" type="push" title="{(label/@text, 'Submit')[1]}" bezelStyle="rounded"
                  alignment="center" borderStyle="border" imageScaling="proportionallyDown" inset="2"
                  id="{xfc:ak-id(concat($seed, '/cell'))}">
        <behavior key="behavior" pushIn="YES" lightByBackground="YES" lightByGray="YES"/>
        <font key="font" metaFont="system"/>
      </buttonCell>
      <connections>
        <xsl:call-template name="binding">
          <xsl:with-param name="seed" select="$seed"/>
          <xsl:with-param name="destination" select="'-2'"/>
          <xsl:with-param name="name" select="'enabled'"/>
          <xsl:with-param name="key-path" select="xfc:ak-submittable-key(.)"/>
        </xsl:call-template>
      </connections>
    </button>
  </xsl:template>

  <!-- ROWS: a repeat, a view-based table or outline in a scroll view -->
  <xsl:template match="repeat" mode="row">
    <xsl:variable name="tree" select="xfc:ak-shape(.) eq 'outline'"/>
    <xsl:variable name="seed" select="concat('repeat/', @key)"/>
    <xsl:variable name="controller" select="xfc:ak-id(concat('controller/', @key))"/>
    <xsl:variable name="w" select="$width - 40"/>
    <xsl:variable name="cells" select="xfc:ak-cells(.)"/>
    <!-- a template with no cell still shows its rows, in one unbound column -->
    <xsl:variable name="columns" select="if (exists($cells)) then $cells ! string(@key) else concat(@key, '-item')"/>
    <scrollView autohidesScrollers="YES" horizontalLineScroll="17" horizontalPageScroll="10"
                verticalLineScroll="17" verticalPageScroll="10" usesPredominantAxisScrolling="NO"
                id="{xfc:ak-id(concat($seed, '/scroll'))}">
      <rect key="frame" x="20" y="{xfc:ak-row-top(.) - 150}" width="{$w}" height="140"/>
      <autoresizingMask key="autoresizingMask" flexibleMaxX="YES" flexibleMinY="YES"/>
      <clipView key="contentView" id="{xfc:ak-id(concat($seed, '/clip'))}">
        <rect key="frame" x="1" y="1" width="{$w - 2}" height="138"/>
        <autoresizingMask key="autoresizingMask" widthSizable="YES" heightSizable="YES"/>
        <subviews>
          <xsl:element name="{if ($tree) then 'outlineView' else 'tableView'}">
            <xsl:attribute name="verticalHuggingPriority" select="750"/>
            <xsl:attribute name="allowsExpansionToolTips" select="'YES'"/>
            <xsl:attribute name="columnAutoresizingStyle" select="'lastColumnOnly'"/>
            <xsl:attribute name="multipleSelection" select="'NO'"/>
            <xsl:attribute name="autosaveColumns" select="'NO'"/>
            <xsl:attribute name="rowSizeStyle" select="'automatic'"/>
            <xsl:attribute name="headerView" select="xfc:ak-id(concat($seed, '/header'))"/>
            <xsl:attribute name="viewBased" select="'YES'"/>
            <xsl:if test="$tree">
              <xsl:attribute name="indentationPerLevel" select="13"/>
              <xsl:attribute name="outlineTableColumn" select="xfc:ak-id(concat('column/', $columns[1]))"/>
            </xsl:if>
            <xsl:attribute name="id" select="xfc:ak-id(concat($seed, '/view'))"/>
            <rect key="frame" x="0.0" y="0.0" width="{$w - 2}" height="110"/>
            <autoresizingMask key="autoresizingMask"/>
            <size key="intercellSpacing" width="17" height="0.0"/>
            <color key="backgroundColor" name="controlBackgroundColor" catalog="System" colorSpace="catalog"/>
            <color key="gridColor" name="gridColor" catalog="System" colorSpace="catalog"/>
            <tableColumns>
              <xsl:for-each select="$columns">
                <xsl:variable name="key" select="."/>
                <xsl:variable name="cell" select="$cells[@key = $key]"/>
                <tableColumn identifier="{$key}" minWidth="40" maxWidth="1000" id="{xfc:ak-id(concat('column/', $key))}">
                  <tableHeaderCell key="headerCell" lineBreakMode="truncatingTail" borderStyle="border"
                                   title="{($cell/label/@text, $key)[1]}">
                    <color key="textColor" name="headerTextColor" catalog="System" colorSpace="catalog"/>
                    <color key="backgroundColor" name="headerColor" catalog="System" colorSpace="catalog"/>
                  </tableHeaderCell>
                  <textFieldCell key="dataCell" lineBreakMode="truncatingTail" selectable="YES" editable="YES"
                                 title="Text Cell" id="{xfc:ak-id(concat('column/', $key, '/data'))}">
                    <font key="font" metaFont="system"/>
                    <color key="textColor" name="controlTextColor" catalog="System" colorSpace="catalog"/>
                    <color key="backgroundColor" name="controlBackgroundColor" catalog="System" colorSpace="catalog"/>
                  </textFieldCell>
                  <tableColumnResizingMask key="resizingMask" resizeWithTable="YES" userResizable="YES"/>
                  <prototypeCellViews>
                    <xsl:variable name="cell-view" select="xfc:ak-id(concat('cell/', $key))"/>
                    <tableCellView id="{$cell-view}">
                      <rect key="frame" x="1" y="1" width="{$w - 20}" height="17"/>
                      <autoresizingMask key="autoresizingMask" flexibleMaxX="YES" flexibleMinY="YES"/>
                      <subviews>
                        <xsl:variable name="bindings" as="element()*">
                          <xsl:if test="$cell">
                            <xsl:call-template name="state-bindings">
                              <xsl:with-param name="control" select="$cell"/>
                              <xsl:with-param name="destination" select="$cell-view"/>
                              <xsl:with-param name="path" select="'objectValue.'"/>
                            </xsl:call-template>
                          </xsl:if>
                        </xsl:variable>
                        <xsl:call-template name="text-field">
                          <xsl:with-param name="seed" select="concat('control/', $key)"/>
                          <xsl:with-param name="x" select="0"/>
                          <xsl:with-param name="y" select="0"/>
                          <xsl:with-param name="w" select="$w - 20"/>
                          <xsl:with-param name="editable" select="$cell/@kind = 'input'"/>
                          <xsl:with-param name="mask" select="'widthSizable flexibleMinY'"/>
                          <xsl:with-param name="connections" select="$bindings"/>
                        </xsl:call-template>
                      </subviews>
                      <connections>
                        <outlet property="textField" destination="{xfc:ak-id(concat('control/', $key))}"
                                id="{xfc:ak-id(concat('outlet/', $key))}"/>
                      </connections>
                    </tableCellView>
                  </prototypeCellViews>
                </tableColumn>
              </xsl:for-each>
            </tableColumns>
            <connections>
              <xsl:call-template name="binding">
                <xsl:with-param name="seed" select="$seed"/>
                <xsl:with-param name="destination" select="$controller"/>
                <xsl:with-param name="name" select="'content'"/>
                <xsl:with-param name="key-path" select="'arrangedObjects'"/>
              </xsl:call-template>
              <xsl:choose>
                <xsl:when test="$tree">
                  <xsl:call-template name="binding">
                    <xsl:with-param name="seed" select="$seed"/>
                    <xsl:with-param name="destination" select="'-2'"/>
                    <xsl:with-param name="name" select="'selectionIndexPaths'"/>
                    <xsl:with-param name="key-path" select="xfc:ak-selection-key(.)"/>
                    <xsl:with-param name="previous" select="'content'"/>
                  </xsl:call-template>
                </xsl:when>
                <xsl:otherwise>
                  <xsl:call-template name="binding">
                    <xsl:with-param name="seed" select="$seed"/>
                    <xsl:with-param name="destination" select="$controller"/>
                    <xsl:with-param name="name" select="'selectionIndexes'"/>
                    <xsl:with-param name="key-path" select="'selectionIndexes'"/>
                    <xsl:with-param name="previous" select="'content'"/>
                  </xsl:call-template>
                </xsl:otherwise>
              </xsl:choose>
            </connections>
          </xsl:element>
        </subviews>
      </clipView>
      <scroller key="horizontalScroller" wantsLayer="YES" verticalHuggingPriority="750" horizontal="YES"
                id="{xfc:ak-id(concat($seed, '/horizontal'))}">
        <rect key="frame" x="1" y="123" width="{$w - 2}" height="16"/>
        <autoresizingMask key="autoresizingMask"/>
      </scroller>
      <scroller key="verticalScroller" wantsLayer="YES" verticalHuggingPriority="750" horizontal="NO"
                id="{xfc:ak-id(concat($seed, '/vertical'))}">
        <rect key="frame" x="{$w - 16}" y="1" width="15" height="138"/>
        <autoresizingMask key="autoresizingMask"/>
      </scroller>
      <tableHeaderView key="headerView" wantsLayer="YES" id="{xfc:ak-id(concat($seed, '/header'))}">
        <rect key="frame" x="0.0" y="0.0" width="{$w - 2}" height="28"/>
        <autoresizingMask key="autoresizingMask"/>
      </tableHeaderView>
    </scrollView>
  </xsl:template>

  <xsl:template match="*" mode="row"/>

  <!-- CONTROLLERS: a repeat's array or tree controller, a select1's choices -->
  <xsl:template match="repeat" mode="controller">
    <xsl:element name="{if (xfc:ak-shape(.) eq 'outline') then 'treeController' else 'arrayController'}">
      <xsl:attribute name="objectClassName" select="xfc:ak-item-class(.)"/>
      <xsl:if test="xfc:ak-shape(.) eq 'outline'">
        <xsl:attribute name="childrenKeyPath" select="xfc:ak-child-key(.)"/>
      </xsl:if>
      <xsl:attribute name="id" select="xfc:ak-id(concat('controller/', @key))"/>
      <classReference key="objectClass" className="{xfc:ak-item-class(.)}"/>
      <connections>
        <xsl:call-template name="binding">
          <xsl:with-param name="seed" select="concat('controller/', @key)"/>
          <xsl:with-param name="destination" select="'-2'"/>
          <xsl:with-param name="name" select="'contentArray'"/>
          <xsl:with-param name="key-path" select="concat('self.', xfc:ak-items-key(.))"/>
        </xsl:call-template>
      </connections>
    </xsl:element>
  </xsl:template>

  <xsl:template match="control[xfc:ak-shape(.) eq 'popup']" mode="controller">
    <arrayController objectClassName="{xfc:ak-choice-class(.)}" id="{xfc:ak-id(concat('controller/', @key))}">
      <classReference key="objectClass" className="{xfc:ak-choice-class(.)}"/>
      <connections>
        <xsl:call-template name="binding">
          <xsl:with-param name="seed" select="concat('controller/', @key)"/>
          <xsl:with-param name="destination" select="'-2'"/>
          <xsl:with-param name="name" select="'contentArray'"/>
          <xsl:with-param name="key-path" select="concat('self.', xfc:ak-choices-key(.))"/>
        </xsl:call-template>
      </connections>
    </arrayController>
  </xsl:template>

  <xsl:template match="*" mode="controller"/>
</xsl:stylesheet>
