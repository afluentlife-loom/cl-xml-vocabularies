;;;; xforms/test/x4a-controls.lisp — X4a (2026-10-16): Q4 continued, the
;;;; form controls. The core form controls, their support elements and the
;;;; selection controls' items read into the compiled-form IR's <ui>: each
;;;; element's binding (XForms 1.1 §7.2's in-scope evaluation context, by the
;;;; one owner xforms/xsl/binding.xsl), the binds deciding each control's
;;;; state, and XForms 1.1 §3.2.3's static check, the binding exception.
;;;;
;;;; The forms are XForms 1.1's own examples — §7.4.5, §8.1.2 – §8.1.11,
;;;; §8.3.3, §9.3.6, and §6.1.2 – §6.1.6's binds with a control on their node
;;;; — and the IR expected is written by hand from the sections named, never
;;;; from the compiler.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +xc-my+ "urn:intel-xc-my"
  "The namespace the X4 pins bind to the prefix my:.")

(defparameter +xc-ui-attributes+
  '("kind" "key" "id" "model" "ref" "bind" "context" "dynamic" "incremental" "selection"
    "mediatype" "submission" "start" "end" "step" "selected" "startindex" "number" "for"
    "text" "attribute" "expr" "inherited"
    ;; X4c: listeners, actions, writes and dirties
    "event" "observer" "observer-element" "observer-host" "observer-id" "target" "handler" "phase" "propagate"
    "default-action" "position" "level" "show" "resource" "name" "targetid" "delay" "bubbles"
    "cancelable" "case" "control" "repeat" "flags" "update-first" "p" "index" "structure" "aspect"
    ;; XD1: presentation hints; XE2: their layer
    "layer" "property" "value")
  "The order X4-RENDER-UI writes an IR element's attributes in; any other is
   written after them, prefixed +, so an attribute the pins do not expect
   still shows.")

(defun xc-xpath-strings (expr node)
  "EXPR evaluated with NODE as the context item, as a list of strings."
  (let ((r (xeval:evaluate-xpath expr :environment (xeval:make-environment :context-item node))))
    (if (listp r) r (list r))))

(defun x4-render-ui (ir)
  "The actions in the models (X4c) and the <ui> of the compiled-form IR
   document IR as lines, one per element in document order: `>' per level
   below the model or the ui, the element's name, its
   attributes as NAME=VALUE in +XC-UI-ATTRIBUTES+'s order, then ` | ' and
   its paths, ` | ' and its states ASPECT:BIND (`^' inherited), ` | ' and
   its references (as XL4-RENDER writes a mip's)."
  (xc-xpath-strings
   (format nil "for $e in (//model/action/descendant-or-self::* | //ui//*)[not(self::path or self::state or self::read or self::dynamic or self::index)]
                return concat(string-join(for $a in $e/ancestor::*[ancestor::ui or ancestor::model] return '>', ''), local-name($e),
                  string-join((for $n in (~{'~a'~^, ~}) return $e/@*[name() eq $n] ! concat(' ', name(), '=', string()),
                               $e/@*[not(name() = (~:*~{'~a'~^, ~}))] ! concat(' +', name(), '=', string())), ''),
                  if ($e/path) then concat(' | ', string-join($e/path/@p, ' ')) else '',
                  if ($e/state) then concat(' | ', string-join($e/state/concat(@aspect, ':', @bind, if (@inherited) then '^' else ''), ' ')) else '',
                  if ($e/(read | dynamic | index)) then concat(' | ', string-join(($e/dynamic/concat('?', @why), $e/read/concat(if (@self) then '.' else '', @p), $e/index/concat('index:', @repeat)), ' ')) else '')"
           +xc-ui-attributes+)
   ir))

(defun x4-compiled-ui (model body)
  "MODEL and BODY compiled, the UI rendered (X4-RENDER-UI), or (:ERROR MESSAGE)."
  (handler-case (x4-render-ui (xf:compile-form (xl4-form model :ns +xc-my+ :body body)))
    (error (e) (list :error (princ-to-string e)))))

(defun x4-ir-valid (model body)
  "Is MODEL and BODY's IR valid against compiled-form.rnc? T, NIL, or (:ERROR MESSAGE)."
  (handler-case (xl4-ir-valid-p (xf:compile-form-to-string (xl4-form model :ns +xc-my+ :body body)))
    (error (e) (list :error (princ-to-string e)))))

(defun x4-check-cells (tag cells)
  "Check CELLS, each (LABEL MODEL BODY EXPECTED): EXPECTED the UI's lines
   (paths short, XL4-EXPAND in +XC-MY+), or (:ERROR SUBSTRING) for a compile
   that must raise; a compiled cell's IR must also be valid."
  (loop for (label model body expected) in cells
        for got = (x4-compiled-ui model body)
        do (if (eq (first expected) :error)
               (check (format nil "~a ~a raises ~a" tag label (second expected)) t
                      (and (eq (first got) :error) (search (second expected) (second got)) t))
               (progn
                 (check (format nil "~a ~a: the UI" tag label)
                        (mapcar (lambda (l) (xl4-expand l +xc-my+)) expected) got :test #'equal)
                 (check (format nil "~a ~a: the IR is valid against compiled-form.rnc" tag label)
                        t (x4-ir-valid model body))))))

(defparameter +x4a-cells+
  '(;; XForms 1.1 §7.4.5 Binding Examples: "three ways of binding user
    ;; interface control xforms:input to instance element firstName" — one
    ;; node, by ref, by bind, and by ref with the model named
    ("XForms 1.1 §7.4.5 three ways of binding an input"
     "<xf:model id='orders'><xf:instance xmlns=''><orderForm><shipTo><firstName>John</firstName></shipTo></orderForm></xf:instance><xf:bind nodeset='/orderForm/shipTo/firstName' id='fn'/></xf:model>"
     "<xf:input ref='/orderForm/shipTo/firstName'/><xf:input bind='fn'/><xf:input model='orders' ref='/orderForm/shipTo/firstName'/>"
     ("control kind=input key=firstName model=orders ref=/orderForm/shipTo/firstName incremental=false | instance-1#/orderForm/shipTo/firstName"
      "control kind=input key=fn model=orders bind=fn incremental=false | instance-1#/orderForm/shipTo/firstName"
      "control kind=input key=firstName-2 model=orders ref=/orderForm/shipTo/firstName incremental=false | instance-1#/orderForm/shipTo/firstName"))
    ;; XForms 1.1 §8.1.2 The input Element, "Simple Free-Form Data Entry" and
    ;; "Datatype-sensitive Data Entry" (the ship date bound to xsd:date, as
    ;; the section's "an input bound to an instance data node of type
    ;; xsd:date"): label and hint as inline text; the type decides validity
    ("XForms 1.1 §8.1.2 input with label and hint"
     "<xf:model><xf:instance><purchase><order><shipTo><street/></shipTo><shipDate/></order></purchase></xf:instance><xf:bind nodeset='order/shipDate' type='xsd:date'/></xf:model>"
     "<xf:input ref='order/shipTo/street' class='streetAddress'><xf:label>Street</xf:label><xf:hint>Please enter the number and street name</xf:hint></xf:input><xf:input ref='order/shipDate'><xf:label>Ship By</xf:label><xf:hint>Please specify the ship date for this order.</xf:hint></xf:input>"
     ("control kind=input key=street model=model-1 ref=order/shipTo/street incremental=false | instance-1#/purchase/order/shipTo/street"
      ">label text=Street"
      ">hint text=Please enter the number and street name"
      "control kind=input key=shipDate model=model-1 ref=order/shipDate incremental=false | instance-1#/purchase/order/shipDate | valid:shipDate"
      ">label text=Ship By"
      ">hint text=Please specify the ship date for this order."))
    ;; XForms 1.1 §8.1.2 "Data Entry with Activation Behavior": an input and
    ;; a submit naming its submission (XForms 1.1 §8.1.9), unbound
    ("XForms 1.1 §8.1.2 input and submit"
     "<xf:model><xf:instance><search><expr/></search></xf:instance><xf:submission id='doSearch' resource='http://example.org/search'/></xf:model>"
     "<xf:input ref='/search/expr'><xf:label>Search term(s):</xf:label></xf:input><xf:submit submission='doSearch'><xf:label>Search</xf:label></xf:submit>"
     ("control kind=input key=expr model=model-1 ref=/search/expr incremental=false | instance-1#/search/expr"
      ">label text=Search term(s):"
      "control kind=submit key=submit submission=doSearch"
      ">label text=Search"))
    ;; XForms 1.1 §8.1.3 The secret Element, "Password Entry"
    ("XForms 1.1 §8.1.3 secret"
     "<xf:model><xf:instance><login><password/></login></xf:instance></xf:model>"
     "<xf:secret ref='/login/password'><xf:label>Password</xf:label><xf:hint>The password you enter will not be displayed.</xf:hint></xf:secret>"
     ("control kind=secret key=password model=model-1 ref=/login/password incremental=false | instance-1#/login/password"
      ">label text=Password"
      ">hint text=The password you enter will not be displayed."))
    ;; XForms 1.1 §8.1.4 The textarea Element, "Email Message Body"
    ("XForms 1.1 §8.1.4 textarea"
     "<xf:model><xf:instance><email><message><body/></message></email></xf:instance></xf:model>"
     "<xf:textarea ref='message/body' class='messageBody'><xf:label>Message Body</xf:label><xf:hint>Enter the text of your message here</xf:hint></xf:textarea>"
     ("control kind=textarea key=body model=model-1 ref=message/body incremental=false | instance-1#/email/message/body"
      ">label text=Message Body"
      ">hint text=Enter the text of your message here"))
    ;; XForms 1.1 §8.1.5 The output Element, "Displaying an image uploaded
    ;; to instance data": upload and output on one node of type
    ;; xsd:base64Binary, keys unique among the UI elements
    ("XForms 1.1 §8.1.5 upload and output of an image"
     "<xf:model><xf:instance xmlns=''><data/></xf:instance><xf:bind nodeset='/data' type='xsd:base64Binary'/></xf:model>"
     "<xf:upload ref='/data' mediatype='image/*'><xf:label>Press me to attach a picture</xf:label></xf:upload><xf:output ref='/data' mediatype='image/*'><xf:hint>This is the image you attached to the form.</xf:hint></xf:output>"
     ("control kind=upload key=data model=model-1 ref=/data incremental=false mediatype=image/* | instance-1#/data | valid:data"
      ">label text=Press me to attach a picture"
      "control kind=output key=data-2 model=model-1 ref=/data mediatype=image/* | instance-1#/data | valid:data"
      ">hint text=This is the image you attached to the form."))
    ;; XForms 1.1 §8.1.5 "Output of node bound to xsd:date": three outputs of
    ;; one node (appearance is a presentation hint: hints.xsl, XD1,
    ;; 2026-10-17; before it the attribute was dropped)
    ("XForms 1.1 §8.1.5 three outputs of a date"
     "<xf:model><xf:instance><person><birthdate>1998-01-19</birthdate></person></xf:instance><xf:bind nodeset='birthdate' type='xsd:date'/></xf:model>"
     "<xf:output ref='birthdate'><xf:label>Lexical: </xf:label></xf:output><xf:output ref='birthdate' appearance='full'><xf:label>Full: </xf:label></xf:output><xf:output ref='birthdate' appearance='minimal'><xf:label>Minimal: </xf:label></xf:output>"
     ("control kind=output key=birthdate model=model-1 ref=birthdate | instance-1#/person/birthdate | valid:birthdate"
      ">label text=Lexical:"
      "control kind=output key=birthdate-2 model=model-1 ref=birthdate | instance-1#/person/birthdate | valid:birthdate"
      ">presentation layer=effects property=appearance value=full"
      ">label text=Full:"
      "control kind=output key=birthdate-3 model=model-1 ref=birthdate | instance-1#/person/birthdate | valid:birthdate"
      ">presentation layer=effects property=appearance value=minimal"
      ">label text=Minimal:"))
    ;; XForms 1.1 §8.1.5: output's value, unbound — "The evaluation context is
    ;; the same as would be applied to the evaluation of the single node
    ;; binding" — and, bound, "this attribute has no effect"
    ("XForms 1.1 §8.1.5 output by value, and value ignored when bound"
     "<xf:model><xf:instance><my:order><my:item><my:amount/></my:item></my:order></xf:instance></xf:model>"
     "<xf:output value='my:item/my:amount * 2'/><xf:output ref='my:item/my:amount' value='42'/>"
     ("control kind=output key=output"
      ">expression attribute=value expr=my:item/my:amount * 2 | instance-1#/my:order/my:item instance-1#/my:order/my:item/my:amount"
      "control kind=output key=amount model=model-1 ref=my:item/my:amount | instance-1#/my:order/my:item/my:amount"))
    ;; XForms 1.1 §8.1.6 The upload Element, "Uploading An Image": filename
    ;; and mediatype in the upload's context (XForms 1.1 §8.1.6.1, §8.1.6.2)
    ("XForms 1.1 §8.1.6 upload with filename and mediatype"
     "<xf:model><xf:instance><message><mail><attachment filename='' mediatype=''/></mail></message></xf:instance></xf:model>"
     "<xf:upload ref='mail/attachment' mediatype='image/*'><xf:label>Select image:</xf:label><xf:filename ref='@filename'/><xf:mediatype ref='@mediatype'/></xf:upload>"
     ("control kind=upload key=attachment model=model-1 ref=mail/attachment incremental=false mediatype=image/* | instance-1#/message/mail/attachment"
      ">label text=Select image:"
      ">filename model=model-1 ref=@filename context=attachment | instance-1#/message/mail/attachment/@filename"
      ">mediatype model=model-1 ref=@mediatype context=attachment | instance-1#/message/mail/attachment/@mediatype"))
    ;; XForms 1.1 §8.1.7 The range Element, "Picking From A Range"
    ("XForms 1.1 §8.1.7 range"
     "<xf:model><xf:instance><stats><balance/></stats></xf:instance></xf:model>"
     "<xf:range ref='/stats/balance' start='-2.0' end='2.0' step='0.5'><xf:label>Balance</xf:label></xf:range>"
     ("control kind=range key=balance model=model-1 ref=/stats/balance incremental=false start=-2.0 end=2.0 step=0.5 | instance-1#/stats/balance"
      ">label text=Balance"))
    ;; XForms 1.1 §8.1.8 The trigger Element, "Simple Trigger" (no binding)
    ;; and XForms 1.1 §8.1.9 The submit Element, "Submit"
    ("XForms 1.1 §8.1.8 trigger and §8.1.9 submit"
     "<xf:model><xf:instance><r/></xf:instance><xf:submission id='timecard' resource='http://example.org/t'/></xf:model>"
     "<xf:trigger><xf:label>Click here</xf:label></xf:trigger><xf:submit submission='timecard'><xf:label>Submit Timecard</xf:label></xf:submit>"
     ("control kind=trigger key=trigger"
      ">label text=Click here"
      "control kind=submit key=submit submission=timecard"
      ">label text=Submit Timecard"))
    ;; XForms 1.1 §8.1.10 The select Element, "Selecting Ice Cream Flavor":
    ;; choices and items; incremental's default for select is true
    ("XForms 1.1 §8.1.10 select with choices"
     "<xf:model><xf:instance><my:icecream><my:flavors/></my:icecream></xf:instance></xf:model>"
     "<xf:select ref='my:flavors'><xf:label>Flavors</xf:label><xf:choices><xf:item><xf:label>Vanilla</xf:label><xf:value>v</xf:value></xf:item><xf:item><xf:label>Strawberry</xf:label><xf:value>s</xf:value></xf:item><xf:item><xf:label>Chocolate</xf:label><xf:value>c</xf:value></xf:item></xf:choices></xf:select>"
     ("control kind=select key=flavors model=model-1 ref=my:flavors incremental=true selection=closed | instance-1#/my:icecream/my:flavors"
      ">label text=Flavors"
      ">choices"
      ">>item" ">>>label text=Vanilla" ">>>value text=v"
      ">>item" ">>>label text=Strawberry" ">>>value text=s"
      ">>item" ">>>label text=Chocolate" ">>>value text=c"))
    ;; XForms 1.1 §8.1.11 The select1 Element, "Pick A Flavor": items without
    ;; choices
    ("XForms 1.1 §8.1.11 select1"
     "<xf:model><xf:instance><my:icecream><my:flavor/></my:icecream></xf:instance></xf:model>"
     "<xf:select1 ref='my:flavor'><xf:label>Flavor</xf:label><xf:item><xf:label>Vanilla</xf:label><xf:value>v</xf:value></xf:item><xf:item><xf:label>Strawberry</xf:label><xf:value>s</xf:value></xf:item><xf:item><xf:label>Chocolate</xf:label><xf:value>c</xf:value></xf:item></xf:select1>"
     ("control kind=select1 key=flavor model=model-1 ref=my:flavor incremental=true selection=closed | instance-1#/my:icecream/my:flavor"
      ">label text=Flavor"
      ">item" ">>label text=Vanilla" ">>value text=v"
      ">item" ">>label text=Strawberry" ">>value text=s"
      ">item" ">>label text=Chocolate" ">>value text=c"))
    ;; XForms 1.1 §8.3.3 The value Element: "the value of a node indicated by
    ;; a single node binding expression, if specified; the result of
    ;; evaluating an XPath expression appearing in attribute value, if
    ;; specified; the inline content" — the first two in the selection
    ;; control's context; an open selection
    ("XForms 1.1 §8.3.3 value by binding, by expression, by content"
     "<xf:model><xf:instance><my:r><my:x/><my:code>k</my:code></my:r></xf:instance></xf:model>"
     "<xf:select1 ref='my:x' selection='open'><xf:item><xf:label>bound</xf:label><xf:value ref='../my:code'/></xf:item><xf:item><xf:label>computed</xf:label><xf:value value=\"concat(../my:code, '!')\"/></xf:item><xf:item><xf:label>inline</xf:label><xf:value>v</xf:value></xf:item></xf:select1>"
     ("control kind=select1 key=x model=model-1 ref=my:x incremental=true selection=open | instance-1#/my:r/my:x"
      ">item" ">>label text=bound" ">>value model=model-1 ref=../my:code context=x | instance-1#/my:r/my:code"
      ">item" ">>label text=computed" ">>value" ">>>expression attribute=value expr=concat(../my:code, '!') | instance-1#/my:r instance-1#/my:r/my:code"
      ">item" ">>label text=inline" ">>value text=v"))
    ;; XForms 1.1 §8.2.1 The label Element: "If more than one source of label
    ;; is specified in this element, the order of precedence is: single node
    ;; binding attributes, inline text"
    ("XForms 1.1 §8.2.1 a label's binding over its inline text"
     "<xf:model><xf:instance><r><x/><l>from the instance</l></r></xf:instance></xf:model>"
     "<xf:input ref='x'><xf:label ref='../l'>inline</xf:label></xf:input>"
     ("control kind=input key=x model=model-1 ref=x incremental=false | instance-1#/r/x"
      ">label model=model-1 ref=../l context=x | instance-1#/r/l"))
    ;; XForms 1.1 §9.3.6 The itemset Element, "Dynamic Choice Of Ice Cream
    ;; Flavors": two models; the itemset's model attribute moves its context
    ;; to the flavors instance (XForms 1.1 §7.2), and its label and copy are
    ;; in the context of each flavor
    ("XForms 1.1 §9.3.6 itemset over another model"
     "<xf:model id='cone'><xf:instance><my:icecream><my:order/></my:icecream></xf:instance></xf:model><xf:model id='flavors'><xf:instance><my:flavors><my:flavor type='v'><my:description>Vanilla</my:description></my:flavor><my:flavor type='s'><my:description>Strawberry</my:description></my:flavor></my:flavors></xf:instance></xf:model>"
     "<xf:select model='cone' ref='my:order'><xf:label>Flavors</xf:label><xf:itemset model='flavors' nodeset='/my:flavors/my:flavor'><xf:label ref='my:description'/><xf:copy ref='my:description'/></xf:itemset></xf:select>"
     ("control kind=select key=order model=cone ref=my:order incremental=true selection=closed | instance-1#/my:icecream/my:order"
      ">label text=Flavors"
      ">itemset key=flavor model=flavors ref=/my:flavors/my:flavor | instance-1#/my:flavors/my:flavor"
      ;; X4b: the itemset's content is its template (XForms 1.1 §9.3.6)
      ">>template for=flavor"
      ">>>label model=flavors ref=my:description context=flavor | instance-1#/my:flavors/my:flavor/my:description"
      ">>>copy model=flavors ref=my:description context=flavor | instance-1#/my:flavors/my:flavor/my:description"))
    ;; THE STATE, by reference to the binds (XForms 1.1 §8.1.1).
    ;; XForms 1.1 §6.1.4's bind with an output on its node: relevant and
    ;; readonly decided by that bind
    ("XForms 1.1 §6.1.4 relevant and readonly on the bound node"
     "<xf:model><xf:instance><my:order><my:item><my:amount/><my:discount>100</my:discount></my:item></my:order></xf:instance><xf:bind nodeset='my:item/my:discount' readonly='true()' relevant='../my:amount &gt; 1000'/></xf:model>"
     "<xf:output ref='my:item/my:discount'/><xf:input ref='my:item/my:amount'/>"
     ("control kind=output key=discount model=model-1 ref=my:item/my:discount | instance-1#/my:order/my:item/my:discount | relevant:discount readonly:discount"
      "control kind=input key=amount model=model-1 ref=my:item/my:amount incremental=false | instance-1#/my:order/my:item/my:amount"))
    ;; XForms 1.1 §6.1.4's inheritance: "If any ancestor node evaluates to
    ;; XPath false, this value is treated as false" — a bind on the item
    ;; decides its amount's relevance; and XForms 1.1 §6.1.2's: "If any
    ;; ancestor node evaluates to true, this value is treated as true"
    ("XForms 1.1 §6.1.4 and §6.1.2 inherited through an ancestor"
     "<xf:model><xf:instance><my:order><my:item><my:amount/></my:item><my:open/></my:order></xf:instance><xf:bind nodeset='my:item' relevant='../my:open = 1' readonly='false()'/><xf:bind nodeset='my:item/my:amount' required='true()'/></xf:model>"
     "<xf:input ref='my:item/my:amount'/>"
     ("control kind=input key=amount model=model-1 ref=my:item/my:amount incremental=false | instance-1#/my:order/my:item/my:amount | relevant:item^ readonly:item^ required:amount valid:amount"))
    ;; XForms 1.1 §6.1.2's "Setting a default value" with its own input, and
    ;; a calculate alone: readonly's "Default Value: false(), unless a
    ;; calculate is specified for the value property, then true()"
    ("XForms 1.1 §6.1.2 readonly decided by a calculate"
     "<xf:model><xf:instance><my:data><my:n/></my:data></xf:instance><xf:bind nodeset='/my:data' readonly='false()' calculate=\"choose(.='', 'default', .)\"/><xf:bind nodeset='my:n' calculate='1 + 1'/></xf:model>"
     "<xf:input ref='/my:data'/><xf:output ref='my:n'/>"
     ("control kind=input key=data model=model-1 ref=/my:data incremental=false | instance-1#/my:data | readonly:data"
      "control kind=output key=n model=model-1 ref=my:n | instance-1#/my:data/my:n | readonly:data^ readonly:n"))
    ;; XForms 1.1 §6.1.3 required and XForms 1.1 §6.1.6 constraint: both decide
    ;; validity (XForms 1.1 §13's valid node); neither inherits
    ("XForms 1.1 §6.1.3 required and §6.1.6 constraint decide validity"
     "<xf:model><xf:instance><my:root><my:person-name><my:first-name>Roland</my:first-name><my:last-name/></my:person-name><my:range><my:from/><my:to/></my:range></my:root></xf:instance><xf:bind nodeset='my:person-name/my:last-name' required='true()'/><xf:bind nodeset='my:range/my:to' constraint='. &gt; ../my:from'/></xf:model>"
     "<xf:input ref='my:person-name/my:last-name'/><xf:input ref='my:range/my:to'/><xf:input ref='my:range/my:from'/>"
     ("control kind=input key=last-name model=model-1 ref=my:person-name/my:last-name incremental=false | instance-1#/my:root/my:person-name/my:last-name | required:last-name valid:last-name"
      "control kind=input key=to model=model-1 ref=my:range/my:to incremental=false | instance-1#/my:root/my:range/my:to | valid:to"
      "control kind=input key=from model=model-1 ref=my:range/my:from incremental=false | instance-1#/my:root/my:range/my:from"))
    ;; XForms 1.1 §3.3.1's "Handler for xforms-version-exception": a model
    ;; with no instance (measured 2026-10-16: the IR grammar had required
    ;; one); an outermost control in it has no context node
    ("XForms 1.1 §3.3.1 a model with no instance"
     "<xf:model><xf:message level='modal' ev:event='xforms-version-exception'><xf:output value=\"event('errorinformation')\"/></xf:message></xf:model>"
     "<xf:input ref='x'/>"
     (;; X4c: the model's message is read, its output in the message
      "action kind=message level=modal"
      ">listen event=xforms-version-exception observer=model-1 phase=default propagate=continue default-action=perform"
      ">control kind=output key=output"
      ">>expression attribute=value expr=event('errorinformation')"
      "control kind=input key=x model=model-1 ref=x incremental=false"))
    ;; an XForms element the compiler does not read is skipped with its
    ;; content: an output in it is not the trigger's (measured 2026-10-16 on
    ;; the test suite's 10.16.c, whose message X4c now reads; here XForms 1.1
    ;; §3.4.1's extension, which no slice reads)
    ("an unread XForms element is skipped with its content"
     "<xf:model><xf:instance><mail><message>hi</message></mail></xf:instance></xf:model>"
     "<xf:trigger><xf:label>See Message</xf:label><xf:extension><xf:output value='message'/></xf:extension></xf:trigger>"
     ("control kind=trigger key=trigger" ">label text=See Message"))
    ;; a support element under the host's markup labels no control (XForms
    ;; 1.1 §8.2.1: "a descriptive label for the containing form control"):
    ;; skipped, while a control in the host's markup is read
    ("a label outside any control is skipped"
     "<xf:model><xf:instance><r><x/></r></xf:instance></xf:model>"
     "<h:p><xf:label>orphan</xf:label><xf:input ref='x'/></h:p>"
     ("control kind=input key=x model=model-1 ref=x incremental=false | instance-1#/r/x"))
    ;; an unresolved binding may select any node: every bind of an aspect
    ;; decides it (the ladder's floor, the design note's section 4.3)
    ("an unresolved binding is decided by every bind"
     "<xf:model><xf:instance><r><x/></r></xf:instance><xf:bind nodeset='x' required='true()'/></xf:model>"
     "<xf:input ref=\"id('k')\"/>"
     ("control kind=input key=input model=model-1 ref=id('k') dynamic=true incremental=false | required:x valid:x"))
    ;; XForms 1.1 §3.2.3: "It is an exception (4.5.1 The
    ;; xforms-binding-exception Event) if the XForms Processor encounters a
    ;; model attribute IDREF value that refers to an ID not on a model
    ;; element, or a bind attribute IDREF value that refers to an ID not on a
    ;; bind element" — on a control, and on a nested support element
    ("XForms 1.1 §3.2.3 a bind naming no element"
     "<xf:model><xf:instance><r/></xf:instance></xf:model>" "<xf:input bind='nosuch'/>"
     (:error "xforms-binding-exception"))
    ("XForms 1.1 §3.2.3 a bind naming a model, not a bind"
     "<xf:model id='m'><xf:instance><r><x/></r></xf:instance><xf:bind nodeset='x'/></xf:model>" "<xf:input bind='m'/>"
     (:error "xforms-binding-exception"))
    ("XForms 1.1 §3.2.3 a model naming no model"
     "<xf:model><xf:instance><r/></xf:instance></xf:model>" "<xf:input model='nosuch' ref='.'/>"
     (:error "xforms-binding-exception"))
    ("XForms 1.1 §3.2.3 a nested label's bind naming no element"
     "<xf:model><xf:instance><r><x/></r></xf:instance></xf:model>" "<xf:input ref='x'><xf:label bind='nosuch'/></xf:input>"
     (:error "xforms-binding-exception"))
    ("XForms 1.1 §3.2.3 a top-level label's twin: the same bind, resolved"
     "<xf:model><xf:instance><r><x/></r></xf:instance><xf:bind id='lb' nodeset='x'/></xf:model>" "<xf:input ref='x'><xf:label bind='lb'/></xf:input>"
     ("control kind=input key=x model=model-1 ref=x incremental=false | instance-1#/r/x"
      ">label model=model-1 bind=lb | instance-1#/r/x")))
  "X4a (2026-10-16): (LABEL MODEL BODY EXPECTED) — a form, and the <ui> its
   IR must hold, as X4-RENDER-UI renders it (paths short, XL4-EXPAND), or
   (:ERROR SUBSTRING); written by hand from the XForms 1.1 sections named.")

(defun test-xquery-reader-x4a-controls ()
  "X4a (2026-10-16): the core form controls, their support elements and the
   selection controls' items in the compiled-form IR — bindings by XForms
   1.1 §7.2's in-scope evaluation context, state by reference to the binds,
   the binding exception — on XForms 1.1's own examples; and the XL4 forms,
   which have no UI, still compile to no <ui>."
  (format t "~%--- X4a: the form controls ---~%")
  (x4-check-cells "x4a" +x4a-cells+)
  (check "x4a a form with no UI has no <ui> in its IR" nil
         (handler-case (xc-xpath-strings "//ui ! 'ui'"
                                         (xf:compile-form (xl4-form (second (first +xl4-cells+)))))
           (error (e) (list :error (princ-to-string e))))
         :test #'equal))
