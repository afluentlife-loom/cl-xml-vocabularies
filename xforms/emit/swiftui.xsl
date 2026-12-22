<?xml version="1.0" encoding="UTF-8"?>
<!-- xforms/emit/swiftui.xsl — THE SWIFTUI EMITTER (the design note's Q10,
     docs/backlog/xforms-compiler.xhtml §3.4 and §4.5). Its state layer came
     first (form partial validation, intel-fe E1 and E2, 2026-10-22,
     docs/backlog/form-partial-validation.xhtml's "What the emitters would
     need"); every control, bound live, came with intel-xsw X1 (2026-10-22).

     INPUT: the compiled-form IR (compiled-form.rnc), and nothing else.
     OUTPUT, Swift source text, by $part:
       runtime      what every form shares: the Validity enum (valid /
                    pending / violated), MIPState, FormStates (the change
                    feed's entries decoded, one "KEY MIP VALUE" line each),
                    the ValidityStyle view modifier (pending a hint,
                    violated an error), the FormController protocol, the
                    FormStore and the FormView helpers;
       view         the form's own view: every control bound live;
       all          both;
       conformance  not Swift: an XML report, one <element key= kind=
                    status= reason=…/> per control, group, repeat and switch
                    of the form, read from the same shape functions the view
                    is written by (intel-xsw X3's table; never by hand).

     LIVE BINDING (the design note's §2.1 contract, as a protocol): the view
     observes a FormStore, an ObservableObject — not Observation, whose
     macOS 14 floor is decision of 2026-11-06, still open. The store takes the model's
     change feed in (apply(line:), the lines form-targets.lisp's STATE-LINE
     and STRUCTURE-LINE write) and sends the user's actions out to its
     FormController: setValue (a control's value written), activate
     (DOMActivate on a trigger or a submit: the model performs the IR's
     actions, toggle, insert and delete among them) and setIndex (a repeat
     item chosen). A write is applied to the store at once, the overlay of
     §2.2, and the model's next batch confirms it. A control inside a
     repeat is keyed KEY@ITEM, ITEM its items' positions from the outermost
     repeat, joined by ".", as the feed keys it.

     THE FEED'S SPELLING, decoded by FormStates.apply (one owner of it on the
     Lisp side, form-targets.lisp): MIP is relevant, readonly, required,
     valid (true / false: XForms 1.1 §4.3.3's boolean) or validity (valid /
     pending / invalid: afl-fp P5's third state, sent only when validity
     moves to or from pending), or orientation (intel-fe E2): hint (the
     model's wording of the completion set and the recovery, "still needs:
     …; assumed: …") and value (as written, kept when invalid), each text
     with \\ for \ and \n for a newline; or structure (intel-xsw X1): items
     (a repeat's item count), index (its repeat index), case (a switch's
     selected case's key) and choices (an itemset's items, one VALUE TAB
     LABEL per line of the text). Applied in order, a batch's valid entry
     then its validity entry leave the state the model has. The feed says
     "invalid"; the enum says .violated, the engine's word for what no
     insertion can satisfy.

     EACH CONTROL (xfc:sw-shape; XForms 1.1 §8.1):
       input     TextField, its value written on Return or at the next
                 activation unless incremental="true" (§8.1.2)
       secret    SecureField, as input
       textarea  TextEditor
       output    Text of the value
       range     Slider over start...end by step
       select1   Picker of its items and its itemset's
       select    one Toggle per item: the value a space-separated list
       upload    a Button opening fileImporter: the file's URI written
       trigger   Button, activate
       submit    Button, activate, disabled unless nothing is pending or
                 invalid
       group     VStack, its label a headline styled by the group's state
       repeat    ForEach over the items, each tapped to set the index
       switch    a Swift switch over the selected case
     Every control is shown only while relevant; an editable one is
     disabled while readonly. What is not emitted, or emitted with a named
     limitation, is a comment in the view saying so (xfc:sw-unemitted,
     xfc:sw-limitations): a form is never silently thinned. -->
<xsl:stylesheet version="3.0"
    xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
    xmlns:xs="http://www.w3.org/2001/XMLSchema"
    xmlns:xfc="urn:cl-xml-vocabularies:xforms-compiler"
    exclude-result-prefixes="#all">

  <xsl:output method="text" encoding="UTF-8"/>

  <!-- runtime | view | all | conformance -->
  <xsl:param name="part" as="xs:string" select="'all'"/>
  <!-- the view's type-name prefix; default from the source hash, as the
       AppKit emitter's class prefix -->
  <xsl:param name="type-prefix" as="xs:string" select="''"/>

  <xsl:variable name="ir" select="/compiled-form"/>

  <!-- the row style (form-layout.xsl, one owner for every emitter): in a
       Form, a short value stands beside its label as LabeledContent does
       (the label leading, the value trailing, one list row); a long one
       (a TextEditor) under it -->
  <xsl:include href="form-layout.xsl"/>
  <xsl:variable name="prefix" as="xs:string"
      select="if ($type-prefix ne '') then $type-prefix
              else concat('XForm', substring-before(substring-after($ir/@source-hash, ':'), '-'))"/>
  <xsl:variable name="nl" select="'&#10;'"/>

  <!-- TEXT as a Swift string literal -->
  <xsl:function name="xfc:sw-string" as="xs:string">
    <xsl:param name="text" as="xs:string"/>
    <xsl:sequence select="concat('&quot;', replace(replace(replace($text, '\\', '\\\\'), '&quot;', '\\&quot;'), '&#10;', '\\n'), '&quot;')"/>
  </xsl:function>

  <!-- ===================================================== SHAPES (one owner) -->

  <!-- What E becomes in the view: field, secure, editor, text, slider,
       picker, toggles, importer, button, submit, group, repeat, switch, or
       '' (not emitted). -->
  <xsl:function name="xfc:sw-shape" as="xs:string">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="
      if ($e/self::group) then 'group'
      else if ($e/self::repeat) then 'repeat'
      else if ($e/self::switch) then 'switch'
      else if (not($e/self::control)) then ''
      else if ($e/@kind eq 'input') then 'field'
      else if ($e/@kind eq 'secret') then 'secure'
      else if ($e/@kind eq 'textarea') then 'editor'
      else if ($e/@kind eq 'output') then 'text'
      else if ($e/@kind eq 'range') then 'slider'
      else if ($e/@kind eq 'select1') then 'picker'
      else if ($e/@kind eq 'select') then 'toggles'
      else if ($e/@kind eq 'upload') then 'importer'
      else if ($e/@kind eq 'trigger') then 'button'
      else if ($e/@kind eq 'submit') then 'submit'
      else ''"/>
  </xsl:function>

  <!-- Why E is not emitted, or () when it is. -->
  <xsl:function name="xfc:sw-unemitted" as="xs:string?">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="if (xfc:sw-shape($e) eq '')
                          then concat(($e/@kind, local-name($e))[1], ': no SwiftUI shape')
                          else ()"/>
  </xsl:function>

  <!-- What E, emitted, does not do that XForms 1.1 says it should: each a
       named limitation, said in the view beside it and in the conformance
       report. -->
  <xsl:function name="xfc:sw-limitations" as="xs:string*">
    <xsl:param name="e" as="element()"/>
    <xsl:variable name="shape" select="xfc:sw-shape($e)"/>
    <xsl:sequence select="(
      'textarea: written as typed, TextEditor has no commit, so incremental=&quot;false&quot; is not kept'[$shape eq 'editor'],
      'range: no start or end, so the bound type''s bounds (XForms 1.1 §8.1.7) are assumed 0 and 100'[$shape eq 'slider'][not($e/@start castable as xs:double and $e/@end castable as xs:double)],
      'select1: selection=&quot;open&quot;, a free value is not offered'[$shape eq 'picker'][$e/@selection eq 'open'],
      'select: selection=&quot;open&quot;, a free value is not offered'[$shape eq 'toggles'][$e/@selection eq 'open'],
      'upload: the file''s URI is written (anyURI); base64Binary and hexBinary content, filename and mediatype are not'[$shape eq 'importer'])"/>
  </xsl:function>

  <!-- The limitations every emitted control shares, for the conformance
       report's footnote. -->
  <xsl:variable name="common-limitations" as="xs:string*"
      select="('a bound label (label ref or bind) shows the control''s key: label text from instance data is not in the feed',
               'help and alert are not shown; a static hint is the control''s help text')"/>

  <!-- ===================================================== TEXT -->

  <xsl:function name="xfc:sw-pad" as="xs:string">
    <xsl:param name="indent" as="xs:integer"/>
    <xsl:sequence select="string-join((1 to $indent) ! ' ', '')"/>
  </xsl:function>

  <!-- LINES (each without its newline) at INDENT, one string -->
  <xsl:function name="xfc:sw-lines" as="xs:string">
    <xsl:param name="indent" as="xs:integer"/>
    <xsl:param name="lines" as="xs:string*"/>
    <xsl:sequence select="string-join($lines ! concat(xfc:sw-pad($indent), ., $nl), '')"/>
  </xsl:function>

  <!-- ROWS, each one statement's text at INDENT, as one block: a result
       builder takes at most ten statements, so more are grouped by ten in
       Group { }, and the groups again by ten. -->
  <xsl:function name="xfc:sw-block" as="xs:string">
    <xsl:param name="rows" as="xs:string*"/>
    <xsl:param name="indent" as="xs:integer"/>
    <xsl:sequence select="
      if (count($rows) le 10) then string-join($rows, '')
      else xfc:sw-block(
             for $i in 0 to (count($rows) - 1) idiv 10
             return concat(xfc:sw-pad($indent), 'Group {', $nl,
                           string-join(subsequence($rows, $i * 10 + 1, 10) ! replace(., '^(.)', '    $1', 'm'), ''),
                           xfc:sw-pad($indent), '}', $nl),
             $indent)"/>
  </xsl:function>

  <!-- the key arguments of E inside ITEM ('' at top level, else the Swift
       name of the innermost repeat's item) -->
  <xsl:function name="xfc:sw-args" as="xs:string">
    <xsl:param name="key" as="xs:string"/>
    <xsl:param name="item" as="xs:string"/>
    <xsl:sequence select="if ($item eq '') then xfc:sw-string($key) else concat(xfc:sw-string($key), ', ', $item)"/>
  </xsl:function>

  <xsl:function name="xfc:sw-label" as="xs:string">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="xfc:sw-string(string(($e/label/@text, $e/@key)[1]))"/>
  </xsl:function>

  <!-- a number for Swift, or DEFAULT -->
  <xsl:function name="xfc:sw-number" as="xs:string">
    <xsl:param name="text" as="xs:string?"/>
    <xsl:param name="default" as="xs:string"/>
    <xsl:sequence select="if ($text castable as xs:double) then string(number($text)) else $default"/>
  </xsl:function>

  <!-- ===================================================== ENTRY -->

  <xsl:template match="/">
    <xsl:choose>
      <xsl:when test="$part eq 'conformance'"><xsl:call-template name="conformance"/></xsl:when>
      <xsl:otherwise>
        <xsl:value-of select="concat('// Generated by xforms/emit/swiftui.xsl from the compiled form ', $ir/@source-hash,
                                     ' (compiler ', $ir/@compiler-hash, '). Do not edit.', $nl,
                                     'import SwiftUI', $nl, 'import UniformTypeIdentifiers', $nl)"/>
        <xsl:if test="$part = ('runtime', 'all')"><xsl:call-template name="runtime"/></xsl:if>
        <xsl:if test="$part = ('view', 'all')"><xsl:call-template name="view"/></xsl:if>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>

  <!-- ===================================================== CONFORMANCE -->

  <xsl:template name="conformance">
    <xsl:result-document method="xml" indent="yes">
      <conformance target="swiftui">
        <xsl:for-each select="$ir/ui//(control | group | repeat | switch)">
          <element key="{@key}" kind="{(@kind, local-name())[1]}"
                   in-repeat="{exists(ancestor::template[parent::repeat])}">
            <xsl:variable name="why" select="xfc:sw-unemitted(.)"/>
            <xsl:variable name="limits" select="xfc:sw-limitations(.)"/>
            <xsl:attribute name="status" select="if (exists($why)) then 'not-emitted' else if (exists($limits)) then 'limited' else 'emitted'"/>
            <xsl:attribute name="row" select="xfc:fl-row(.)"/>
            <xsl:for-each select="($why, $limits)"><reason text="{.}"/></xsl:for-each>
          </element>
        </xsl:for-each>
        <xsl:for-each select="$common-limitations"><common text="{.}"/></xsl:for-each>
      </conformance>
    </xsl:result-document>
  </xsl:template>

  <!-- ===================================================== RUNTIME -->

  <xsl:template name="runtime">
    <xsl:text>
/// A node's validity of three (form partial validation): valid; pending,
/// which some later insertion can still satisfy (a required field not yet
/// filled); violated, which nothing but changing what was written can.
public enum Validity: String, Equatable {
    case valid, pending, violated

    /// The change feed's spelling of a validity entry.
    public init?(feed: String) {
        switch feed {
        case "valid": self = .valid
        case "pending": self = .pending
        case "invalid": self = .violated
        default: return nil
        }
    }
}

/// A control's model item property state (the design note's MIPState),
/// with its orientation: the hint the model words from the schema's names
/// ("still needs: postcode", "assumed: postcode").
public struct MIPState: Equatable {
    public var relevant = true
    public var readonly = false
    public var required = false
    public var validity: Validity = .valid
    public var hint = ""
    public init() {}
}

/// One item of an itemset: the value it selects and the label it shows.
public struct Choice: Equatable {
    public var value: String
    public var label: String
    public init(value: String, label: String) { self.value = value; self.label = label }
}

/// Every control's state, kept from the change feed's entries.
public struct FormStates {
    public var states: [String: MIPState] = [:]
    /// Each control's value as written: an invalid one is kept, never dropped.
    public var values: [String: String] = [:]
    /// Each repeat's item count and repeat index, each switch's selected
    /// case, each itemset's items: the form's structure.
    public var items: [String: Int] = [:]
    public var indexes: [String: Int] = [:]
    public var cases: [String: String] = [:]
    public var choices: [String: [Choice]] = [:]
    public init() {}

    /// A text entry's VALUE: \\ is \, \n a newline.
    static func unescape(_ text: String) -> String {
        var out = "", escaped = false
        for c in text {
            if escaped { out.append(c == "n" ? "\n" : c); escaped = false }
            else if c == "\\" { escaped = true }
            else { out.append(c) }
        }
        return out
    }

    /// KEY inside the repeat item ITEM ("1", "2.1"), as the feed keys it.
    public static func itemKey(_ key: String, _ item: String) -> String { item.isEmpty ? key : key + "@" + item }

    public subscript(key: String) -> MIPState { states[key] ?? MIPState() }
    public subscript(key: String, item: String) -> MIPState { self[FormStates.itemKey(key, item)] }

    /// One state entry: KEY's MIP is now VALUE.
    public mutating func apply(key: String, mip: String, value: String) {
        switch mip {
        case "items": items[key] = Int(value) ?? 0; return
        case "index": indexes[key] = Int(value) ?? 0; return
        case "case": cases[key] = value; return
        case "choices":
            choices[key] = FormStates.unescape(value).split(separator: "\n").map { line in
                let f = line.split(separator: "\t", maxSplits: 1, omittingEmptySubsequences: false).map(String.init)
                return Choice(value: f[0], label: f.count &gt; 1 ? f[1] : f[0])
            }
            return
        default: break
        }
        var s = self[key]
        switch mip {
        case "relevant": s.relevant = (value == "true")
        case "readonly": s.readonly = (value == "true")
        case "required": s.required = (value == "true")
        case "valid": s.validity = (value == "true") ? .valid : .violated
        case "validity": if let v = Validity(feed: value) { s.validity = v }
        case "hint": s.hint = FormStates.unescape(value)
        case "value": values[key] = FormStates.unescape(value); return
        default: return
        }
        states[key] = s
    }

    /// One entry as the feed writes it, "KEY MIP VALUE".
    public mutating func apply(line: String) {
        let f = line.split(separator: " ", maxSplits: 2, omittingEmptySubsequences: false).map(String.init)
        if f.count == 3 { apply(key: f[0], mip: f[1], value: f[2]) }
    }

    /// Nothing pending or invalid: what a submit control's enabling reads.
    public var submittable: Bool { states.values.allSatisfy { $0.validity == .valid } }
}

/// Pending shows as a hint ("still to fill"), violated as an error.
public struct ValidityStyle: ViewModifier {
    public let state: MIPState
    public func body(content: Content) -> some View {
        VStack(alignment: .leading, spacing: 2) {
            content
                .foregroundColor(state.validity == .violated ? Color.red : nil)
                .opacity(state.validity == .pending ? 0.7 : 1)
            if !state.hint.isEmpty {
                Text(state.hint)
                    .font(.caption)
                    .foregroundColor(state.validity == .violated ? Color.red : Color.secondary)
            }
        }
    }
}

extension View {
    public func xformsValidity(_ state: MIPState) -> some View { modifier(ValidityStyle(state: state)) }
}

/// The protocol-defined controller (the design note's §2.1 write surface):
/// what the user's actions go out to. KEY is a control's key, KEY@ITEM
/// inside a repeat.
public protocol FormController: AnyObject {
    /// The control's value written (XForms 1.1 §8.1.1: the bound node's).
    func setValue(_ value: String, key: String)
    /// DOMActivate on a trigger or a submit: the model performs its actions.
    func activate(key: String)
    /// A repeat item chosen: the repeat's index (XForms 1.1 §9.3.3).
    func setIndex(repeat key: String, index: Int)
}

/// The form's live state: the change feed in, the actions out.
public final class FormStore: ObservableObject {
    @Published public var states = FormStates()
    /// Values written and not yet sent: a control that is not incremental
    /// sends on Return or at the next activation (XForms 1.1 §8.1.2).
    @Published public var unsent: Set&lt;String&gt; = []
    /// The upload whose file is being chosen.
    @Published public var importing: String? = nil
    public weak var controller: FormController?

    public init(controller: FormController? = nil) { self.controller = controller }

    /// The change feed in: one "KEY MIP VALUE" entry.
    public func apply(line: String) { states.apply(line: line) }
    public func apply(lines: [String]) { for line in lines { states.apply(line: line) } }

    /// KEY's value written: shown at once (the overlay), sent now when
    /// INCREMENTAL, else on send(KEY) or the next activation.
    public func write(_ value: String, key: String, incremental: Bool) {
        states.values[key] = value
        if incremental { controller?.setValue(value, key: key) } else { unsent.insert(key) }
    }

    public func send(_ key: String) {
        if unsent.remove(key) != nil { controller?.setValue(states.values[key] ?? "", key: key) }
    }

    public func activate(_ key: String) {
        for k in unsent.sorted() { send(k) }
        controller?.activate(key: key)
    }

    public func setIndex(_ key: String, _ index: Int) { controller?.setIndex(repeat: key, index: index) }
}

/// What a generated view reads its store through.
public protocol FormView {
    var store: FormStore { get }
}

extension FormView {
    public var states: FormStates { store.states }

    public func value(_ key: String, _ item: String = "") -> String {
        store.states.values[FormStates.itemKey(key, item)] ?? ""
    }

    public func field(_ key: String, _ item: String = "", incremental: Bool = false) -> Binding&lt;String&gt; {
        let k = FormStates.itemKey(key, item), store = self.store
        return Binding(get: { store.states.values[k] ?? "" },
                       set: { store.write($0, key: k, incremental: incremental) })
    }

    public func send(_ key: String, _ item: String = "") -> () -> Void {
        let k = FormStates.itemKey(key, item), store = self.store
        return { store.send(k) }
    }

    /// A range's value as a number; written as XPath writes a number.
    public func number(_ key: String, _ item: String = "", from start: Double) -> Binding&lt;Double&gt; {
        let k = FormStates.itemKey(key, item), store = self.store
        return Binding(get: { Double(store.states.values[k] ?? "") ?? start },
                       set: { v in
                           let text = v == v.rounded() ? String(Int(v)) : String(v)
                           store.write(text, key: k, incremental: true) })
    }

    /// Whether a select's value, a space-separated list, holds CHOICE.
    public func member(_ key: String, _ item: String = "", choice: String) -> Binding&lt;Bool&gt; {
        let k = FormStates.itemKey(key, item), store = self.store
        return Binding(get: { (store.states.values[k] ?? "").split(separator: " ").contains { $0 == choice } },
                       set: { on in
                           var list = (store.states.values[k] ?? "").split(separator: " ").map(String.init).filter { $0 != choice }
                           if on { list.append(choice) }
                           store.write(list.joined(separator: " "), key: k, incremental: true) })
    }

    public func choices(_ key: String, _ item: String = "") -> [Choice] {
        store.states.choices[FormStates.itemKey(key, item)] ?? []
    }

    public func activate(_ key: String, _ item: String = "") -> () -> Void {
        let k = FormStates.itemKey(key, item), store = self.store
        return { store.activate(k) }
    }

    /// An upload: its importer shown, and the chosen file's URI written.
    public func choose(_ key: String, _ item: String = "") -> () -> Void {
        let k = FormStates.itemKey(key, item), store = self.store
        return { store.importing = k }
    }

    public func importing(_ key: String, _ item: String = "") -> Binding&lt;Bool&gt; {
        let k = FormStates.itemKey(key, item), store = self.store
        return Binding(get: { store.importing == k }, set: { if !$0 { store.importing = nil } })
    }

    public func imported(_ key: String, _ item: String = "") -> (Result&lt;URL, Error&gt;) -> Void {
        let k = FormStates.itemKey(key, item), store = self.store
        return { result in
            if case .success(let url) = result { store.write(url.absoluteString, key: k, incremental: true) }
        }
    }

    /// A repeat's items inside ITEM: their paths, "1", "2" or "1.1", "1.2".
    public func items(_ key: String, _ item: String = "") -> [String] {
        let n = store.states.items[FormStates.itemKey(key, item)] ?? 0
        return n &gt; 0 ? (1...n).map { item.isEmpty ? String($0) : item + "." + String($0) } : []
    }

    /// Whether ITEM (a path items() gave) is its repeat's index.
    public func isIndex(_ key: String, _ item: String) -> Bool {
        let parts = item.split(separator: ".").map(String.init)
        let parent = parts.dropLast().joined(separator: ".")
        return store.states.indexes[FormStates.itemKey(key, parent)] == Int(parts.last ?? "")
    }

    public func setIndex(_ key: String, _ item: String) -> () -> Void {
        let parts = item.split(separator: ".").map(String.init)
        let k = FormStates.itemKey(key, parts.dropLast().joined(separator: ".")), store = self.store
        return { store.setIndex(k, Int(parts.last ?? "") ?? 0) }
    }

    /// A switch's selected case: the feed's, else the one the form selects.
    public func selectedCase(_ key: String, _ item: String = "", initial: String) -> String {
        store.states.cases[FormStates.itemKey(key, item)] ?? initial
    }
}
</xsl:text>
  </xsl:template>

  <!-- ===================================================== THE VIEW -->

  <xsl:template name="view">
    <xsl:variable name="rows" as="xs:string*">
      <xsl:apply-templates select="$ir/ui/*" mode="row">
        <xsl:with-param name="indent" select="12" tunnel="yes"/>
        <xsl:with-param name="item" select="''" tunnel="yes"/>
      </xsl:apply-templates>
    </xsl:variable>
    <xsl:value-of select="concat($nl, '/// The form''s view: every control bound live to its store.', $nl,
                                 'struct ', $prefix, 'View: View, FormView {', $nl,
                                 '    @ObservedObject var store: FormStore', $nl, $nl,
                                 '    var body: some View {', $nl,
                                 '        Form {', $nl,
                                 xfc:sw-block($rows, 12),
                                 '        }', $nl, '    }', $nl, '}', $nl)"/>
  </xsl:template>

  <!-- the rows of E's children at INDENT -->
  <xsl:function name="xfc:sw-child-rows" as="xs:string*">
    <xsl:param name="children" as="element()*"/>
    <xsl:param name="indent" as="xs:integer"/>
    <xsl:param name="item" as="xs:string"/>
    <xsl:apply-templates select="$children" mode="row">
      <xsl:with-param name="indent" select="$indent" tunnel="yes"/>
      <xsl:with-param name="item" select="$item" tunnel="yes"/>
    </xsl:apply-templates>
  </xsl:function>

  <!-- the comments a row carries: each named limitation -->
  <xsl:function name="xfc:sw-limitation-lines" as="xs:string*">
    <xsl:param name="e" as="element()"/>
    <xsl:sequence select="xfc:sw-limitations($e) ! concat('// limitation: ', ., ' (', $e/@key, ')')"/>
  </xsl:function>

  <!-- A control shown only while relevant: LINES, its own statement's
       lines, inside `if states[K].relevant'. -->
  <xsl:function name="xfc:sw-relevant" as="xs:string">
    <xsl:param name="e" as="element()"/>
    <xsl:param name="indent" as="xs:integer"/>
    <xsl:param name="item" as="xs:string"/>
    <xsl:param name="lines" as="xs:string*"/>
    <xsl:sequence select="concat(xfc:sw-lines($indent, xfc:sw-limitation-lines($e)),
                                 xfc:sw-lines($indent, concat('if states[', xfc:sw-args($e/@key, $item), '].relevant {')),
                                 xfc:sw-lines($indent + 4, $lines),
                                 xfc:sw-lines($indent, '}'))"/>
  </xsl:function>

  <!-- the modifiers an editable control carries: readonly, and its static
       hint as help text -->
  <xsl:function name="xfc:sw-editable" as="xs:string*">
    <xsl:param name="e" as="element()"/>
    <xsl:param name="item" as="xs:string"/>
    <xsl:sequence select="(concat('    .disabled(states[', xfc:sw-args($e/@key, $item), '].readonly)'),
                           $e/hint/@text ! concat('    .help(', xfc:sw-string(.), ')'))"/>
  </xsl:function>

  <xsl:template match="control[xfc:sw-shape(.) = ('field', 'secure')]" mode="row" as="xs:string">
    <xsl:param name="indent" tunnel="yes"/>
    <xsl:param name="item" tunnel="yes"/>
    <xsl:variable name="args" select="xfc:sw-args(@key, $item)"/>
    <xsl:variable name="incremental" select="@incremental eq 'true'"/>
    <xsl:variable name="field" as="xs:string*"
        select="(concat(if (xfc:sw-shape(.) eq 'secure') then 'SecureField(' else 'TextField(', xfc:sw-label(.),
                        ', text: field(', $args, if ($incremental) then ', incremental: true' else '', ')).xformsValidity(states[', $args, '])'),
                 xfc:sw-editable(., $item),
                 concat('    .onSubmit(send(', $args, '))')[not($incremental)])"/>
    <!-- beside: in a LabeledContent, so the label shows beside the field
         (a TextField in a Form shows its title only as a placeholder) -->
    <xsl:sequence select="xfc:sw-relevant(., $indent, $item,
      if (xfc:fl-row(.) eq 'beside')
      then (concat('LabeledContent(', xfc:sw-label(.), ') {'), $field ! concat('    ', .), '}')
      else $field)"/>
  </xsl:template>

  <xsl:template match="control[xfc:sw-shape(.) eq 'editor']" mode="row" as="xs:string">
    <xsl:param name="indent" tunnel="yes"/>
    <xsl:param name="item" tunnel="yes"/>
    <xsl:variable name="args" select="xfc:sw-args(@key, $item)"/>
    <xsl:sequence select="xfc:sw-relevant(., $indent, $item,
      ('VStack(alignment: .leading) {',
       concat('    Text(', xfc:sw-label(.), ')'),
       concat('    TextEditor(text: field(', $args, ', incremental: true)).frame(minHeight: 60).xformsValidity(states[', $args, '])'),
       xfc:sw-editable(., $item) ! concat('    ', .),
       '}'))"/>
  </xsl:template>

  <xsl:template match="control[xfc:sw-shape(.) eq 'text']" mode="row" as="xs:string">
    <xsl:param name="indent" tunnel="yes"/>
    <xsl:param name="item" tunnel="yes"/>
    <xsl:variable name="args" select="xfc:sw-args(@key, $item)"/>
    <xsl:variable name="value" select="concat('Text(value(', $args, ')).xformsValidity(states[', $args, '])')"/>
    <xsl:sequence select="xfc:sw-relevant(., $indent, $item,
      if (label/@text) then (concat('LabeledContent(', xfc:sw-label(.), ') {'), concat('    ', $value), '}')
      else $value)"/>
  </xsl:template>

  <xsl:template match="control[xfc:sw-shape(.) eq 'slider']" mode="row" as="xs:string">
    <xsl:param name="indent" tunnel="yes"/>
    <xsl:param name="item" tunnel="yes"/>
    <xsl:variable name="args" select="xfc:sw-args(@key, $item)"/>
    <xsl:variable name="start" select="xfc:sw-number(@start, '0')"/>
    <xsl:variable name="end" select="xfc:sw-number(@end, '100')"/>
    <xsl:sequence select="xfc:sw-relevant(., $indent, $item,
      (concat('Slider(value: number(', $args, ', from: ', $start, '), in: ', $start, '...', $end,
              if (@step castable as xs:double) then concat(', step: ', xfc:sw-number(@step, '1')) else '',
              ') { Text(', xfc:sw-label(.), ') }.xformsValidity(states[', $args, '])'),
       xfc:sw-editable(., $item)))"/>
  </xsl:template>

  <!-- the static items of a select or select1 (XForms 1.1 §8.1.10: item,
       inside choices too), each (LABEL VALUE) -->
  <xsl:function name="xfc:sw-items" as="element(item)*">
    <xsl:param name="e" as="element(control)"/>
    <xsl:sequence select="$e/(item | choices//item)"/>
  </xsl:function>

  <xsl:template match="control[xfc:sw-shape(.) eq 'picker']" mode="row" as="xs:string">
    <xsl:param name="indent" tunnel="yes"/>
    <xsl:param name="item" tunnel="yes"/>
    <xsl:variable name="args" select="xfc:sw-args(@key, $item)"/>
    <xsl:sequence select="xfc:sw-relevant(., $indent, $item,
      (concat('Picker(', xfc:sw-label(.), ', selection: field(', $args, ', incremental: true)) {'),
       xfc:sw-items(.) ! concat('    Text(', xfc:sw-string(string((label/@text, value/@text)[1])), ').tag(', xfc:sw-string(string(value/@text)), ')'),
       concat('    ForEach(choices(', $args, '), id: \.value) { c in Text(c.label).tag(c.value) }')[current()//itemset],
       concat('}.xformsValidity(states[', $args, '])'),
       xfc:sw-editable(., $item)))"/>
  </xsl:template>

  <xsl:template match="control[xfc:sw-shape(.) eq 'toggles']" mode="row" as="xs:string">
    <xsl:param name="indent" tunnel="yes"/>
    <xsl:param name="item" tunnel="yes"/>
    <xsl:variable name="args" select="xfc:sw-args(@key, $item)"/>
    <xsl:sequence select="xfc:sw-relevant(., $indent, $item,
      ('VStack(alignment: .leading) {',
       concat('    Text(', xfc:sw-label(.), ')'),
       xfc:sw-items(.) ! concat('    Toggle(', xfc:sw-string(string((label/@text, value/@text)[1])), ', isOn: member(', $args, ', choice: ', xfc:sw-string(string(value/@text)), '))'),
       concat('    ForEach(choices(', $args, '), id: \.value) { c in Toggle(c.label, isOn: member(', $args, ', choice: c.value)) }')[current()//itemset],
       concat('}.xformsValidity(states[', $args, '])'),
       xfc:sw-editable(., $item)))"/>
  </xsl:template>

  <xsl:template match="control[xfc:sw-shape(.) eq 'importer']" mode="row" as="xs:string">
    <xsl:param name="indent" tunnel="yes"/>
    <xsl:param name="item" tunnel="yes"/>
    <xsl:variable name="args" select="xfc:sw-args(@key, $item)"/>
    <xsl:sequence select="xfc:sw-relevant(., $indent, $item,
      (concat('Button(', xfc:sw-label(.), ', action: choose(', $args, ')).xformsValidity(states[', $args, '])'),
       xfc:sw-editable(., $item),
       concat('    .fileImporter(isPresented: importing(', $args, '), allowedContentTypes: [.item], onCompletion: imported(', $args, '))')))"/>
  </xsl:template>

  <xsl:template match="control[xfc:sw-shape(.) eq 'button']" mode="row" as="xs:string">
    <xsl:param name="indent" tunnel="yes"/>
    <xsl:param name="item" tunnel="yes"/>
    <xsl:variable name="args" select="xfc:sw-args(@key, $item)"/>
    <xsl:sequence select="xfc:sw-relevant(., $indent, $item,
      (concat('Button(', xfc:sw-label(.), ', action: activate(', $args, '))'),
       hint/@text ! concat('    .help(', xfc:sw-string(.), ')')))"/>
  </xsl:template>

  <xsl:template match="control[xfc:sw-shape(.) eq 'submit']" mode="row" as="xs:string">
    <xsl:param name="indent" tunnel="yes"/>
    <xsl:param name="item" tunnel="yes"/>
    <xsl:sequence select="xfc:sw-relevant(., $indent, $item,
      (concat('Button(', xfc:sw-string(string((label/@text, 'Submit')[1])), ', action: activate(', xfc:sw-args(@key, $item), ')).disabled(!states.submittable)'),
       hint/@text ! concat('    .help(', xfc:sw-string(.), ')')))"/>
  </xsl:template>

  <xsl:template match="group" mode="row" as="xs:string">
    <xsl:param name="indent" tunnel="yes"/>
    <xsl:param name="item" tunnel="yes"/>
    <xsl:variable name="args" select="xfc:sw-args(@key, $item)"/>
    <xsl:variable name="children" select="xfc:sw-child-rows(*, $indent + 8, $item)"/>
    <xsl:sequence select="concat(
      xfc:sw-lines($indent, concat('if states[', $args, '].relevant {')),
      xfc:sw-lines($indent + 4, 'VStack(alignment: .leading) {'),
      xfc:sw-lines($indent + 8, concat('Text(', xfc:sw-string(string(label/@text)), ').font(.headline).xformsValidity(states[', $args, '])')[current()/label/@text]),
      xfc:sw-block($children, $indent + 8),
      xfc:sw-lines($indent + 4, '}'),
      xfc:sw-lines($indent, '}'))"/>
  </xsl:template>

  <!-- a repeat: its items' Swift name is item1, item2 … by nesting depth -->
  <xsl:template match="repeat" mode="row" as="xs:string">
    <xsl:param name="indent" tunnel="yes"/>
    <xsl:param name="item" tunnel="yes"/>
    <xsl:variable name="var" select="concat('item', count(ancestor-or-self::repeat))"/>
    <xsl:variable name="args" select="xfc:sw-args(@key, $item)"/>
    <xsl:variable name="children" select="xfc:sw-child-rows(template/*, $indent + 8, $var)"/>
    <xsl:sequence select="concat(
      xfc:sw-lines($indent, concat('ForEach(items(', $args, '), id: \.self) { ', $var, ' in')),
      xfc:sw-lines($indent + 4, 'VStack(alignment: .leading) {'),
      if (exists($children)) then xfc:sw-block($children, $indent + 8) else xfc:sw-lines($indent + 8, 'EmptyView()'),
      xfc:sw-lines($indent + 4, '}'),
      xfc:sw-lines($indent + 4, concat('.background(isIndex(', xfc:sw-string(@key), ', ', $var, ') ? Color.accentColor.opacity(0.15) : Color.clear)')),
      xfc:sw-lines($indent + 4, concat('.onTapGesture(perform: setIndex(', xfc:sw-string(@key), ', ', $var, '))')),
      xfc:sw-lines($indent, '}'))"/>
  </xsl:template>

  <xsl:template match="switch" mode="row" as="xs:string">
    <xsl:param name="indent" tunnel="yes"/>
    <xsl:param name="item" tunnel="yes"/>
    <xsl:variable name="args" select="xfc:sw-args(@key, $item)"/>
    <xsl:variable name="initial" select="(case[@selected eq 'true'], case)[1]/@key"/>
    <xsl:sequence select="concat(
      xfc:sw-lines($indent, concat('switch selectedCase(', $args, ', initial: ', xfc:sw-string(string($initial)), ') {')),
      string-join(for $c in case return
        let $rows := xfc:sw-child-rows($c/*, $indent + 8, $item)
        return concat(xfc:sw-lines($indent, concat('case ', xfc:sw-string($c/@key), ':')),
                      xfc:sw-lines($indent + 4, 'VStack(alignment: .leading) {'),
                      if (exists($rows)) then xfc:sw-block($rows, $indent + 8) else xfc:sw-lines($indent + 8, 'EmptyView()'),
                      xfc:sw-lines($indent + 4, '}')), ''),
      xfc:sw-lines($indent, 'default:'),
      xfc:sw-lines($indent + 4, 'EmptyView()'),
      xfc:sw-lines($indent, '}'))"/>
  </xsl:template>

  <!-- not emitted: said, never silently thinned -->
  <xsl:template match="control" mode="row" as="xs:string">
    <xsl:param name="indent" tunnel="yes"/>
    <xsl:sequence select="xfc:sw-lines($indent, concat('// not emitted: ', @key, ' (', xfc:sw-unemitted(.), ')'))"/>
  </xsl:template>

  <!-- an action, a label or any support element is not a row -->
  <xsl:template match="*" mode="row" as="xs:string*"/>
</xsl:stylesheet>
