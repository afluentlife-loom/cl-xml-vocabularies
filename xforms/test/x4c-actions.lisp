;;;; xforms/test/x4c-actions.lisp — X4c (2026-10-16): Q4 continued, actions
;;;; and events. Every XForms 1.1 §10 action in the compiled-form IR as data:
;;;; its XML Events listener (XML Events 1.0 §3.1 – §3.3, defaults filled in),
;;;; its binding and expressions in the contexts XForms 1.1 §10 gives them,
;;;; the IDREFs it names, what it writes in the instance, and which binds
;;;; those writes can dirty (XForms 1.1 Appendix C.2's pertinent subgraph, at
;;;; compile time).
;;;;
;;;; The forms are XForms 1.1's own examples — §10, §10.1 – §10.4, §10.16 –
;;;; §10.18, §9.2.1's toggles — and a few written to reach a rule no example
;;;; shows (setindex, dispatch, load, send, the XML Events attributes); the
;;;; IR expected is written by hand from the sections named.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +x4c-listen+ "phase=default propagate=continue default-action=perform"
  "XML Events 1.0 §3.1's defaults as a listen line ends: \"The default
   behavior is phase=\"default\"\", \"The default behavior is
   propagate=\"continue\"\", \"The default value is defaultAction=\"perform\"\".")

(defun x4c-expand-listen (lines)
  "LINES with each `…listen event=E observer=O' that ends there given
   +X4C-LISTEN+'s defaults, so the cells write only what the form says."
  (mapcar (lambda (l)
            (if (and (search "listen event=" l) (not (search "phase=" l)))
                (format nil "~a ~a" l +x4c-listen+)
                l))
          lines))

(defparameter +x4c-po-model+
  "<xf:model><xf:instance><purchaseOrder xmlns=''><subtotal/><tax/><total/></purchaseOrder></xf:instance><xf:instance id='prototypes'><prototypes xmlns=''><item><product/><quantity/><unitcost/><price/></item></prototypes></xf:instance><xf:bind nodeset='subtotal' calculate='sum(../item/price)'/></xf:model>"
  "XForms 1.1 §10.3's purchase order and its prototypes instance (the
   section's `…' left out), with a subtotal calculated over the items so a
   write to them has a bind to dirty.")

(defparameter +x4c-po-repeat+
  '("repeat key=R id=R model=model-1 ref=/purchaseOrder/item startindex=1 | instance-1#/purchaseOrder/item"
    ">template for=R"
    ">>control kind=output key=product model=model-1 ref=product context=R | instance-1#/purchaseOrder/item/product"))

(defparameter +x4c-cells+
  `(;; XForms 1.1 §10's "Action Syntax": a reset, its observer the trigger
    ;; it is in (XML Events 1.0 §3.3: "If the observer attribute is also
    ;; omitted, then the parent of the handler element is the observer
    ;; element")
    ("XForms 1.1 §10 action syntax: reset in a trigger"
     "<xf:model id='thismodel'><xf:instance><r/></xf:instance></xf:model>"
     "<xf:trigger><xf:label>Reset</xf:label><xf:reset ev:event='DOMActivate' model='thismodel'/></xf:trigger>"
     ("control kind=trigger key=trigger"
      ">label text=Reset"
      ">action kind=reset model=thismodel"
      ">>listen event=DOMActivate observer=trigger"))
    ;; ... and its top-level twin: the same listener, the observer named by
    ;; ev:observer (XML Events 1.0 §3.1)
    ("XForms 1.1 §10 action syntax: the reset's top-level twin"
     "<xf:model id='thismodel'><xf:instance><r/></xf:instance></xf:model>"
     "<xf:trigger id='t'><xf:label>Reset</xf:label></xf:trigger><xf:reset ev:event='DOMActivate' ev:observer='t' model='thismodel'/>"
     ("control kind=trigger key=t id=t"
      ">label text=Reset"
      "action kind=reset model=thismodel"
      ">listen event=DOMActivate observer=t"))
    ;; XForms 1.1 §10.1 The action Element, "Grouping Actions": the
    ;; listener on the action, its children in order; setvalue with neither
    ;; value nor content sets "" (XForms 1.1 §10.2)
    ("XForms 1.1 §10.1 grouping actions"
     "<xf:model id='thismodel'><xf:instance><r/></xf:instance></xf:model>"
     "<xf:trigger><xf:label>Click me</xf:label><xf:action ev:event='DOMActivate'><xf:reset model='thismodel'/><xf:setvalue ref='.'/></xf:action></xf:trigger>"
     ("control kind=trigger key=trigger"
      ">label text=Click me"
      ">action kind=action"
      ">>listen event=DOMActivate observer=trigger"
      ">>action kind=reset model=thismodel"
      ">>action kind=setvalue model=thismodel ref=. text= flags=recalculate revalidate refresh | instance-1#/r"
      ">>>write p=instance-1#/r"))
    ;; XForms 1.1 §10.2 The setvalue Element, "setvalue with Expression" and
    ;; "setvalue with Literal". "The evaluation context for this XPath
    ;; expression is the result from the Single Node Binding": a/b/c is read
    ;; from the bound node (the example's prose, "the string value at a/b/c
    ;; in the instance data", is read by that sentence). The write dirties
    ;; the bound bind's node and every calculate reading it.
    ("XForms 1.1 §10.2 setvalue by expression and by literal"
     "<xf:model><xf:instance><r><target><a><b><c>v</c></b></a></target><echo/></r></xf:instance><xf:bind id='put-here' nodeset='target'/><xf:bind nodeset='echo' calculate='../target'/></xf:model>"
     "<xf:trigger><xf:setvalue ev:event='DOMActivate' bind='put-here' value='a/b/c'/></xf:trigger><xf:trigger><xf:setvalue ev:event='DOMActivate' bind='put-here'>literal string</xf:setvalue></xf:trigger>"
     ("control kind=trigger key=trigger"
      ">action kind=setvalue model=model-1 bind=put-here flags=recalculate revalidate refresh | instance-1#/r/target"
      ">>listen event=DOMActivate observer=trigger"
      ">>expression attribute=value expr=a/b/c | instance-1#/r/target/a instance-1#/r/target/a/b instance-1#/r/target/a/b/c"
      ">>write p=instance-1#/r/target"
      ">>dirty bind=put-here aspect=value"
      ">>dirty bind=echo aspect=calculate"
      "control kind=trigger key=trigger-2"
      ">action kind=setvalue model=model-1 bind=put-here text=literal string flags=recalculate revalidate refresh | instance-1#/r/target"
      ">>listen event=DOMActivate observer=trigger-2"
      ">>write p=instance-1#/r/target"
      ">>dirty bind=put-here aspect=value"
      ">>dirty bind=echo aspect=calculate"))
    ;; XForms 1.1 Appendix C.1: "Vertex v is excluded from its own depList to
    ;; allow self-references": a write to a self-referring calculate's node
    ;; dirties it as a value, not through its read of itself
    ("XForms 1.1 Appendix C.1 a write to a self-referring calculate's node"
     "<xf:model><xf:instance><r><x/></r></xf:instance><xf:bind nodeset='x' calculate='. + 1'/></xf:model>"
     "<xf:trigger><xf:setvalue ev:event='DOMActivate' ref='x' value='0'/></xf:trigger>"
     ("control kind=trigger key=trigger"
      ">action kind=setvalue model=model-1 ref=x flags=recalculate revalidate refresh | instance-1#/r/x"
      ">>listen event=DOMActivate observer=trigger"
      ">>expression attribute=value expr=0"
      ">>write p=instance-1#/r/x"
      ">>dirty bind=x aspect=value"))
    ;; XForms 1.1 §10.3 The insert Element, "Inserting into a repeat, whether
    ;; or not it is empty": context amends the in-scope context (nodeset and
    ;; origin evaluated in it), at in the Node Set Binding's; the write is
    ;; structural and dirties the subtotal's calculate over the items
    ("XForms 1.1 §10.3 inserting into a repeat"
     ,+x4c-po-model+
     "<xf:repeat nodeset='/purchaseOrder/item' id='R'><xf:output ref='product'/></xf:repeat><xf:trigger><xf:label>Add to purchase order</xf:label><xf:action ev:event='DOMActivate'><xf:insert context='/purchaseOrder' nodeset='item' at=\"index('R')\" origin=\"instance('prototypes')/item\"/><xf:setfocus control='R'/></xf:action></xf:trigger>"
     (,@+x4c-po-repeat+
      "control kind=trigger key=trigger"
      ">label text=Add to purchase order"
      ">action kind=action"
      ">>listen event=DOMActivate observer=trigger"
      ">>action kind=insert model=model-1 ref=item position=after flags=rebuild recalculate revalidate refresh | instance-1#/purchaseOrder/item"
      ">>>expression attribute=context expr=/purchaseOrder | instance-1#/purchaseOrder"
      ">>>expression attribute=origin expr=instance('prototypes')/item | prototypes#/prototypes prototypes#/prototypes/item"
      ">>>expression attribute=at expr=index('R') | index:R"
      ">>>write p=instance-1#/purchaseOrder/item structure=true"
      ">>>dirty bind=subtotal aspect=calculate"
      ">>action kind=setfocus control=R update-first=true"
      ">>>idref key=R id=R attribute=control"))
    ;; XForms 1.1 §10.4 The delete Element, "Using delete and insert to
    ;; Maintain a Non-empty repeat": the insert's if is evaluated after its
    ;; context ("In actions insert and delete, the attribute context is
    ;; evaluated before the if attribute", XForms 1.1 §10.17)
    ("XForms 1.1 §10.4 delete and insert keep a repeat non-empty"
     ,+x4c-po-model+
     "<xf:repeat nodeset='/purchaseOrder/item' id='R'><xf:output ref='product'/></xf:repeat><xf:trigger><xf:label>Delete from purchase order</xf:label><xf:action ev:event='DOMActivate'><xf:delete context='/purchaseOrder' nodeset='item' at=\"index('R')\"/><xf:insert context='/purchaseOrder' if='not(item)' nodeset='item' origin=\"instance('prototypes')/item\"/><xf:setfocus control='R'/></xf:action></xf:trigger>"
     (,@+x4c-po-repeat+
      "control kind=trigger key=trigger"
      ">label text=Delete from purchase order"
      ">action kind=action"
      ">>listen event=DOMActivate observer=trigger"
      ">>action kind=delete model=model-1 ref=item flags=rebuild recalculate revalidate refresh | instance-1#/purchaseOrder/item"
      ">>>expression attribute=context expr=/purchaseOrder | instance-1#/purchaseOrder"
      ">>>expression attribute=at expr=index('R') | index:R"
      ">>>write p=instance-1#/purchaseOrder/item structure=true"
      ">>>dirty bind=subtotal aspect=calculate"
      ">>action kind=insert model=model-1 ref=item position=after flags=rebuild recalculate revalidate refresh | instance-1#/purchaseOrder/item"
      ">>>expression attribute=context expr=/purchaseOrder | instance-1#/purchaseOrder"
      ">>>expression attribute=if expr=not(item) | instance-1#/purchaseOrder/item"
      ">>>expression attribute=origin expr=instance('prototypes')/item | prototypes#/prototypes prototypes#/prototypes/item"
      ">>>write p=instance-1#/purchaseOrder/item structure=true"
      ">>>dirty bind=subtotal aspect=calculate"
      ">>action kind=setfocus control=R update-first=true"
      ">>>idref key=R id=R attribute=control"))
    ;; XForms 1.1 §10.3 "Insert and Read-Only Content": actions in the model
    ;; (its default instance their context, XForms 1.1 §7.2), its observer
    ;; the model; I2's write may create street nodes, so the street bind's
    ;; node set is rebuilt (the example's bind on "/my:data/my:name/" is
    ;; written without its trailing slash, which no XPath reads; its `…'
    ;; left out)
    ("XForms 1.1 §10.3 insert in the model, by readonly content"
     "<xf:model><xf:instance><my:data><my:name><my:first-name>John</my:first-name><my:last-name>Doe</my:last-name></my:name><my:address><my:street>123 Main St.</my:street><my:city>Smallville</my:city></my:address></my:data></xf:instance><xf:bind nodeset='/my:data/my:name' readonly='true()'/><xf:bind nodeset='/my:data/my:address/my:street' readonly='true()'/><xf:action ev:event='xforms-model-construct-done'><xf:insert id='I1' nodeset='my:name/*'/><xf:insert id='I2' nodeset='my:address/my:street' at='1'/></xf:action></xf:model>"
     ""
     ("action kind=action"
      ">listen event=xforms-model-construct-done observer=model-1"
      ">action kind=insert id=I1 model=model-1 ref=my:name/* position=after flags=rebuild recalculate revalidate refresh | instance-1#/my:data/my:name/*"
      ">>write p=instance-1#/my:data/my:name/* structure=true"
      ">action kind=insert id=I2 model=model-1 ref=my:address/my:street position=after flags=rebuild recalculate revalidate refresh | instance-1#/my:data/my:address/my:street"
      ">>expression attribute=at expr=1"
      ">>write p=instance-1#/my:data/my:address/my:street structure=true"
      ">>dirty bind=street aspect=nodeset"))
    ;; insert with only a context writes the context node's content, delete
    ;; with only a context deletes the context node (XForms 1.1 §10.3: "If
    ;; the Node Set Binding node-set is not specified or empty, the insert
    ;; location node is the insert context node"; XForms 1.1 §10.4:
    ;; "Otherwise, the Node Set Binding is not expressed, so the Node Set
    ;; Binding node-set is set equal to the delete context node"); nodes
    ;; below a structural write are rebuilt, reads below it dirtied
    ("XForms 1.1 §10.3 / §10.4 insert and delete by context alone"
     "<xf:model><xf:instance><r><list><e/></list><n/></r></xf:instance><xf:bind nodeset='list/e' required='true()'/><xf:bind nodeset='n' calculate='count(../list/e)'/></xf:model>"
     "<xf:trigger><xf:insert ev:event='DOMActivate' context='list' origin='e'/><xf:delete ev:event='DOMActivate' context='list'/></xf:trigger>"
     ("control kind=trigger key=trigger"
      ">action kind=insert position=after flags=rebuild recalculate revalidate refresh"
      ">>listen event=DOMActivate observer=trigger"
      ">>expression attribute=context expr=list | instance-1#/r/list"
      ">>expression attribute=origin expr=e | instance-1#/r/list/e"
      ">>write p=instance-1#/r/list/** structure=true"
      ">>dirty bind=e aspect=nodeset"
      ">>dirty bind=n aspect=calculate"
      ">action kind=delete flags=rebuild recalculate revalidate refresh"
      ">>listen event=DOMActivate observer=trigger"
      ">>expression attribute=context expr=list | instance-1#/r/list"
      ">>write p=instance-1#/r/list structure=true"
      ">>dirty bind=e aspect=nodeset"
      ">>dirty bind=n aspect=calculate"))
    ;; XForms 1.1 §10.3's three contexts, where they differ: if after
    ;; context (the list), the node set in it, at in the node set's ("The
    ;; evaluation context node is the first node in document order from the
    ;; Node Set Binding node-set")
    ("XForms 1.1 §10.3 context, if and at, each in its own context"
     "<xf:model><xf:instance><r><list><e/></list><e/></r></xf:instance></xf:model>"
     "<xf:trigger><xf:insert ev:event='DOMActivate' context='list' if='e' nodeset='e' at='count(../e)'/></xf:trigger>"
     ("control kind=trigger key=trigger"
      ">action kind=insert model=model-1 ref=e position=after flags=rebuild recalculate revalidate refresh | instance-1#/r/list/e"
      ">>listen event=DOMActivate observer=trigger"
      ">>expression attribute=context expr=list | instance-1#/r/list"
      ">>expression attribute=if expr=e | instance-1#/r/list/e"
      ">>expression attribute=at expr=count(../e) | instance-1#/r/list instance-1#/r/list/e"
      ">>write p=instance-1#/r/list/e structure=true"))
    ;; XForms 1.1 §10.5 The setindex Element: index "determined in the same
    ;; manner as the evaluation context for a Single-Node Binding"; it writes
    ;; the repeat index node, which a bind reading index('R') depends on
    ;; (XForms 1.1 §7.3), and sets "the deferred update flags for
    ;; recalculate, revalidate and refresh"
    ("XForms 1.1 §10.5 setindex dirties what reads the index"
     "<xf:model><xf:instance><r><x/></r></xf:instance><xf:bind nodeset='x' relevant=\"index('R') &gt; 1\"/></xf:model>"
     "<xf:repeat id='R' nodeset='x'/><xf:trigger><xf:setindex ev:event='DOMActivate' repeat='R' index=\"index('R') + 1\"/></xf:trigger>"
     ("repeat key=R id=R model=model-1 ref=x startindex=1 | instance-1#/r/x | relevant:x"
      ">template for=R"
      "control kind=trigger key=trigger"
      ">action kind=setindex repeat=R flags=recalculate revalidate refresh update-first=true"
      ">>listen event=DOMActivate observer=trigger"
      ">>expression attribute=index expr=index('R') + 1 | index:R"
      ">>idref key=R id=R attribute=repeat"
      ">>write index=R"
      ">>dirty bind=x aspect=relevant"))
    ;; XForms 1.1 §9.2.1's switch with its toggles (XForms 1.1 §10.6): each
    ;; observed by the control it is in, each naming its case
    ("XForms 1.1 §9.2.1 switch with its toggles"
     "<xf:model><xf:instance><r><yourname/></r></xf:instance></xf:model>"
     "<xf:switch><xf:case id='in' selected='true'><xf:input ref='yourname'><xf:label>Please tell me your name</xf:label><xf:toggle ev:event='DOMActivate' case='out'/></xf:input></xf:case><xf:case id='out' selected='false'><h:p>Hello <xf:output ref='yourname'/><xf:trigger id='editButton'><xf:label>Edit</xf:label><xf:toggle ev:event='DOMActivate' case='in'/></xf:trigger></h:p></xf:case></xf:switch>"
     ("switch key=switch"
      ">case key=in id=in selected=true"
      ">>control kind=input key=yourname model=model-1 ref=yourname incremental=false | instance-1#/r/yourname"
      ">>>label text=Please tell me your name"
      ">>>action kind=toggle case=out update-first=true"
      ">>>>listen event=DOMActivate observer=yourname"
      ">>>>idref key=out id=out attribute=case"
      ">case key=out id=out selected=false"
      ">>control kind=output key=yourname-2 model=model-1 ref=yourname | instance-1#/r/yourname"
      ">>control kind=trigger key=editButton id=editButton"
      ">>>label text=Edit"
      ">>>action kind=toggle case=in update-first=true"
      ">>>>listen event=DOMActivate observer=editButton"
      ">>>>idref key=in id=in attribute=case"))
    ;; XForms 1.1 §10.6.1's toggle by a case element's value, in the
    ;; in-scope context (a group's node): an argument, not a case — the
    ;; unnamed case written after it is still `case'
    ("XForms 1.1 §10.6.1 toggle by a computed case"
     "<xf:model><xf:instance><r><addressBlockType>us</addressBlockType><x/></r></xf:instance></xf:model>"
     "<xf:group ref='x'><xf:trigger><xf:toggle ev:event='DOMActivate'><xf:case value=\"concat('case_', ../addressBlockType)\"/></xf:toggle></xf:trigger></xf:group><xf:switch><xf:case/></xf:switch>"
     ("group key=x model=model-1 ref=x | instance-1#/r/x"
      ">control kind=trigger key=trigger"
      ">>action kind=toggle update-first=true"
      ">>>listen event=DOMActivate observer=trigger"
      ">>>argument name=case"
      ">>>>expression attribute=value expr=concat('case_', ../addressBlockType) | instance-1#/r instance-1#/r/addressBlockType"
      "switch key=switch"
      ">case key=case selected=true"))
    ;; XForms 1.1 §10.17 "Automatic Focus Advancement": if in the input's
    ;; context; an IDREF naming no element resolves to nothing (XForms 1.1
    ;; §4.7: the action "is terminated with no effect")
    ("XForms 1.1 §10.17 automatic focus advancement"
     "<xf:model><xf:instance><r><areaCode/><exchange/><local/></r></xf:instance></xf:model>"
     "<xf:input ref='areaCode' id='AreaCodeControl' incremental='true'><xf:label>Area Code</xf:label><xf:setfocus ev:event='xforms-value-changed' control='ExchangeControl' if='string-length(.)=3 and . &gt; 0'/></xf:input><xf:input ref='exchange' id='ExchangeControl' incremental='true'><xf:label>Exchange</xf:label><xf:setfocus ev:event='xforms-value-changed' control='LocalControl' if='string-length(.)=3 and . &gt; 0'/></xf:input><xf:input ref='local' id='LocalControl' incremental='true'><xf:label>Local</xf:label><xf:setfocus ev:event='xforms-value-changed' control='ExtensionControl' if='string-length(.)=4 and . &gt; 0'/></xf:input>"
     ("control kind=input key=AreaCodeControl id=AreaCodeControl model=model-1 ref=areaCode incremental=true | instance-1#/r/areaCode"
      ">label text=Area Code"
      ">action kind=setfocus control=ExchangeControl update-first=true"
      ">>listen event=xforms-value-changed observer=AreaCodeControl"
      ">>expression attribute=if expr=string-length(.)=3 and . > 0 | .instance-1#/r/areaCode"
      ">>idref key=ExchangeControl id=ExchangeControl attribute=control"
      "control kind=input key=ExchangeControl id=ExchangeControl model=model-1 ref=exchange incremental=true | instance-1#/r/exchange"
      ">label text=Exchange"
      ">action kind=setfocus control=LocalControl update-first=true"
      ">>listen event=xforms-value-changed observer=ExchangeControl"
      ">>expression attribute=if expr=string-length(.)=3 and . > 0 | .instance-1#/r/exchange"
      ">>idref key=LocalControl id=LocalControl attribute=control"
      "control kind=input key=LocalControl id=LocalControl model=model-1 ref=local incremental=true | instance-1#/r/local"
      ">label text=Local"
      ">action kind=setfocus control=ExtensionControl update-first=true"
      ">>listen event=xforms-value-changed observer=LocalControl"
      ">>expression attribute=if expr=string-length(.)=4 and . > 0 | .instance-1#/r/local"
      ">>idref id=ExtensionControl attribute=control"))
    ;; XForms 1.1 §10.18 "Summing Selected Results": while on an action,
    ;; setvalue's value in its bound node's context, instance() reads (the
    ;; example's instance('default')/some/nodes is read as written: instance()
    ;; returns the document element, so its some is a child of some)
    ("XForms 1.1 §10.18 summing selected results"
     "<xf:model><xf:instance id='default'><some><nodes selected='true'>3</nodes><nodes selected='false'>4</nodes></some></xf:instance><xf:instance id='temps'><temps><counter/><accumulator/></temps></xf:instance></xf:model>"
     "<xf:trigger><xf:label>Get Sum</xf:label><xf:action ev:event='DOMActivate'><xf:setvalue ref=\"instance('temps')/counter\" value='1'/><xf:setvalue ref=\"instance('temps')/accumulator\" value='0'/><xf:action while=\"instance('temps')/counter &lt;= count(/some/nodes)\"><xf:setvalue ref=\"instance('temps')/accumulator\" value=\". + instance('default')/some/nodes[number(instance('temps')/counter)]\" if=\"boolean-from-string(/some/nodes[number(instance('temps')/counter)]/@selected)\"/><xf:setvalue ref=\"instance('temps')/counter\" value='. + 1'/></xf:action></xf:action></xf:trigger>"
     ("control kind=trigger key=trigger"
      ">label text=Get Sum"
      ">action kind=action"
      ">>listen event=DOMActivate observer=trigger"
      ">>action kind=setvalue model=model-1 ref=instance('temps')/counter flags=recalculate revalidate refresh | temps#/temps/counter"
      ">>>expression attribute=value expr=1"
      ">>>write p=temps#/temps/counter"
      ">>action kind=setvalue model=model-1 ref=instance('temps')/accumulator flags=recalculate revalidate refresh | temps#/temps/accumulator"
      ">>>expression attribute=value expr=0"
      ">>>write p=temps#/temps/accumulator"
      ">>action kind=action"
      ">>>expression attribute=while expr=instance('temps')/counter <= count(/some/nodes) | default#/some default#/some/nodes temps#/temps temps#/temps/counter"
      ">>>action kind=setvalue model=model-1 ref=instance('temps')/accumulator flags=recalculate revalidate refresh | temps#/temps/accumulator"
      ">>>>expression attribute=if expr=boolean-from-string(/some/nodes[number(instance('temps')/counter)]/@selected) | default#/some default#/some/nodes default#/some/nodes/@selected temps#/temps temps#/temps/counter"
      ;; `. + instance(…)' is valid XPath (XPath 3.1 A.2: keywords are not
      ;; reserved; A.3 does not list instance), read since XD2 (2026-10-17):
      ;; until then parse-xpath took `instance' after `+' for the `instance
      ;; of' keyword (XPST0003), so the expression was unparsed and depended
      ;; on everything. Its reads: instance('default') is the root `some',
      ;; whose some/nodes are its child's (as above), the self read, and
      ;; the counter
      ">>>>expression attribute=value expr=. + instance('default')/some/nodes[number(instance('temps')/counter)] | default#/some default#/some/some default#/some/some/nodes temps#/temps .temps#/temps/accumulator temps#/temps/counter"
      ">>>>write p=temps#/temps/accumulator"
      ">>>action kind=setvalue model=model-1 ref=instance('temps')/counter flags=recalculate revalidate refresh | temps#/temps/counter"
      ">>>>expression attribute=value expr=. + 1 | .temps#/temps/counter"
      ">>>>write p=temps#/temps/counter"))
    ;; XForms 1.1 §10.16 The message Element: in the model on xforms-ready,
    ;; "Hello, world!" — its output read in the message, by the model's
    ;; default instance (the inline text, its output's place not kept)
    ("XForms 1.1 §10.16 a message at xforms-ready"
     "<xf:model><xf:instance><data xmlns=''><name>John</name></data></xf:instance><xf:action ev:event='xforms-ready'><xf:setvalue ref='name'>world</xf:setvalue><xf:message level='modal'>Hello, <xf:output ref='name'/>!</xf:message></xf:action></xf:model>"
     ""
     ("action kind=action"
      ">listen event=xforms-ready observer=model-1"
      ">action kind=setvalue model=model-1 ref=name text=world flags=recalculate revalidate refresh | instance-1#/data/name"
      ">>write p=instance-1#/data/name"
      ">action kind=message text=Hello, ! level=modal"
      ">>control kind=output key=name model=model-1 ref=name | instance-1#/data/name"))
    ;; ... and XForms 1.1 §10.16's message on xforms-invalid, in an input:
    ;; its output in the input's context
    ("XForms 1.1 §10.16 a message on xforms-invalid"
     "<xf:model><xf:instance><r><birthday/></r></xf:instance><xf:bind nodeset='birthday' type='xsd:date'/></xf:model>"
     "<xf:input ref='birthday'><xf:label>Enter birthday:</xf:label><xf:message ev:event='xforms-invalid'><xf:output ref='.'/> isn't a valid birthday</xf:message></xf:input>"
     ("control kind=input key=birthday model=model-1 ref=birthday incremental=false | instance-1#/r/birthday | valid:birthday"
      ">label text=Enter birthday:"
      ">action kind=message text=isn't a valid birthday level=modal"
      ">>listen event=xforms-invalid observer=birthday"
      ">>control kind=output key=output model=model-1 ref=. context=birthday | instance-1#/r/birthday | valid:birthday"))
    ;; XForms 1.1 §10.8 The dispatch Element, by attributes and by child
    ;; elements ("If both are given, the element takes precedence"); a
    ;; listener with every XML Events attribute written (XML Events 1.0
    ;; §3.1), observing a model
    ("XForms 1.1 §10.8 dispatch, and a listener's every attribute"
     "<xf:model id='m'><xf:instance><r><n>my-event</n></r></xf:instance><xf:message ev:event='my-event' ev:observer='m' ev:phase='capture' ev:propagate='stop' ev:defaultAction='cancel'>got it</xf:message></xf:model>"
     "<xf:trigger id='t'><xf:dispatch ev:event='DOMActivate' name='my-event' targetid='m' delay='100'/><xf:dispatch ev:event='DOMActivate' ev:target='t'><xf:name value='n'/><xf:targetid>m</xf:targetid></xf:dispatch></xf:trigger>"
     ("action kind=message text=got it level=modal"
      ">listen event=my-event observer=m phase=capture propagate=stop default-action=cancel"
      "control kind=trigger key=t id=t"
      ">action kind=dispatch name=my-event targetid=m delay=100"
      ">>listen event=DOMActivate observer=t"
      ">>idref key=m id=m attribute=targetid"
      ">action kind=dispatch"
      ">>listen event=DOMActivate observer=t target=t"
      ">>argument name=name"
      ">>>expression attribute=value expr=n | instance-1#/r/n"
      ">>argument text=m name=targetid"))
    ;; XML Events 1.0 §3.2: "If the observer attribute is omitted (but not
    ;; the handler attribute), then the element that the other attributes are
    ;; attached to is the observer element" — on an input; §3.3's parent
    ;; observer when it is the host's markup; an observer naming nothing
    ("XML Events 1.0 §3.2 / §3.3 observers"
     "<xf:model><xf:instance><r><x/></r></xf:instance></xf:model>"
     "<xf:input ref='x' ev:event='DOMFocusIn' ev:handler='#h'/><xf:message id='h'>focus</xf:message><h:div><xf:message ev:event='DOMActivate'>y</xf:message></h:div><xf:message ev:event='DOMActivate' ev:observer='nosuch'>x</xf:message>"
     ("control kind=input key=x model=model-1 ref=x incremental=false | instance-1#/r/x"
      ">listen event=DOMFocusIn observer=x handler=#h"
      "action kind=message id=h text=focus level=modal"
      "action kind=message text=y level=modal"
      ">listen event=DOMActivate observer-host=h:div"
      "action kind=message text=x level=modal"
      ">listen event=DOMActivate observer-id=nosuch"))
    ;; XForms 1.1 §4.1's table: xforms-select's target is "item or case" —
    ;; a message in an item, observed by the item, which has no key and is
    ;; the IR element the listener is in (measured 2026-10-16 on the test
    ;; suite's 4.4.15.a, whose IR the grammar refused)
    ("XForms 1.1 §4.1 a listener on a select1's item"
     "<xf:model><xf:instance><r><car/></r></xf:instance></xf:model>"
     "<xf:select1 ref='car'><xf:item><xf:label>Subaru</xf:label><xf:value>sub</xf:value><xf:message ev:event='xforms-select'>selected</xf:message></xf:item></xf:select1>"
     ("control kind=select1 key=car model=model-1 ref=car incremental=true selection=closed | instance-1#/r/car"
      ">item"
      ">>label text=Subaru"
      ">>value text=sub"
      ">>action kind=message text=selected level=modal"
      ">>>listen event=xforms-select observer-element=item"))
    ;; XForms 1.1 §10.14 The load Element (show "a default value of
    ;; "replace" is assumed"; resource by attribute and by a child's value)
    ;; and XForms 1.1 §10.15 The send Element
    ("XForms 1.1 §10.14 load and §10.15 send"
     "<xf:model><xf:instance><r><u/></r></xf:instance><xf:submission id='s' resource='http://example.org/s'/></xf:model>"
     "<xf:trigger><xf:load ev:event='DOMActivate' resource='http://example.org/'/><xf:load ev:event='DOMActivate' show='new'><xf:resource value=\"concat('http://example.org/', u)\"/></xf:load><xf:send ev:event='DOMActivate' submission='s'/></xf:trigger>"
     ("control kind=trigger key=trigger"
      ">action kind=load show=replace resource=http://example.org/"
      ">>listen event=DOMActivate observer=trigger"
      ">action kind=load show=new"
      ">>listen event=DOMActivate observer=trigger"
      ">>argument name=resource"
      ">>>expression attribute=value expr=concat('http://example.org/', u) | instance-1#/r/u"
      ">action kind=send submission=s"
      ">>listen event=DOMActivate observer=trigger"))
    ;; an unresolved write may write any node: it dirties every bind (the
    ;; ladder's floor, the design note's section 4.3)
    ("an unresolved write dirties every bind"
     "<xf:model><xf:instance><r><x/><y/></r></xf:instance><xf:bind nodeset='x' calculate='1'/><xf:bind nodeset='y' relevant='true()'/></xf:model>"
     "<xf:trigger><xf:setvalue ev:event='DOMActivate' ref=\"id('k')\">v</xf:setvalue></xf:trigger>"
     ("control kind=trigger key=trigger"
      ">action kind=setvalue model=model-1 ref=id('k') dynamic=true text=v flags=recalculate revalidate refresh"
      ">>listen event=DOMActivate observer=trigger"
      ">>write dynamic=true"
      ">>dirty bind=x aspect=value"
      ">>dirty bind=x aspect=calculate"
      ">>dirty bind=y aspect=value"
      ">>dirty bind=y aspect=relevant"))
    ;; XForms 1.1 §10.9 – §10.13: model "as defined in 3.2.3 Single-Node
    ;; Binding Attributes", so one naming no model is the binding exception
    ;; (XForms 1.1 §3.2.3); a setvalue's bind naming nothing, nested in an
    ;; action and at the top level
    ("XForms 1.1 §10.9 a rebuild's model naming no model"
     "<xf:model><xf:instance><r/></xf:instance></xf:model>"
     "<xf:trigger><xf:rebuild ev:event='DOMActivate' model='nosuch'/></xf:trigger>"
     (:error "xforms-binding-exception"))
    ("XForms 1.1 §10.2 a nested setvalue's bind naming no bind"
     "<xf:model><xf:instance><r/></xf:instance></xf:model>"
     "<xf:trigger><xf:action ev:event='DOMActivate'><xf:setvalue bind='nosuch'/></xf:action></xf:trigger>"
     (:error "xforms-binding-exception"))
    ("XForms 1.1 §10.2 a top-level setvalue's bind naming no bind"
     "<xf:model><xf:instance><r/></xf:instance></xf:model>"
     "<xf:setvalue bind='nosuch'/>"
     (:error "xforms-binding-exception")))
  "X4c (2026-10-16): (LABEL MODEL BODY EXPECTED), as +X4A-CELLS+, a listen
   line written without the defaults it takes (X4C-EXPAND-LISTEN) — the
   actions and events, written by hand from the sections named.")

(defun test-xquery-reader-x4c-actions ()
  "X4c (2026-10-16): XForms 1.1 §10's actions in the compiled-form IR with
   their XML Events listeners, contexts, writes and the binds those can
   dirty, on XForms 1.1's own examples."
  (format t "~%--- X4c: actions and events ---~%")
  (x4-check-cells "x4c" (mapcar (lambda (cell)
                                  (destructuring-bind (label model body expected) cell
                                    (list label model body
                                          (if (eq (first expected) :error) expected (x4c-expand-listen expected)))))
                                +x4c-cells+)))
