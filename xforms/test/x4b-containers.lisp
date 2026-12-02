;;;; xforms/test/x4b-containers.lisp — X4b (2026-10-16): Q4 continued, the
;;;; containers. group, switch and case, repeat (with nested repeat) and
;;;; itemset's template in the compiled-form IR's <ui>: each container's
;;;; binding and the context it sets for its content (XForms 1.1 §7.2), a
;;;; switch's initially selected case (XForms 1.1 §9.2.2), a repeat's
;;;; content as a template generated per node of its collection (XForms 1.1
;;;; §9.3.3), nesting as the form nests.
;;;;
;;;; The forms are XForms 1.1's own examples — §7.2, §9.1.1, §9.2.1, §9.3.1,
;;;; Appendix H.2 — and the IR expected is written by hand from the sections
;;;; named. Rendered and checked as X4a's are (X4-CHECK-CELLS).

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +x4b-cells+
  '(;; XForms 1.1 §7.2's example: "the group has a binding expression of
    ;; level2/level3 … The select1 form control then inherits a context node
    ;; from the parent group"
    ("XForms 1.1 §7.2 a select1 in a group's context"
     "<xf:model><xf:instance><level1><level2><level3 attr='xyz'/></level2></level1></xf:instance></xf:model>"
     "<xf:group ref='level2/level3'><xf:select1 ref='@attr'><xf:label>...</xf:label></xf:select1></xf:group>"
     ("group key=level3 model=model-1 ref=level2/level3 | instance-1#/level1/level2/level3"
      ">control kind=select1 key=attr model=model-1 ref=@attr context=level3 incremental=true selection=closed | instance-1#/level1/level2/level3/@attr"
      ">>label text=..."))
    ;; ... and its top-level twin: the same node, written from the outermost
    ;; context
    ("XForms 1.1 §7.2 the select1's top-level twin"
     "<xf:model><xf:instance><level1><level2><level3 attr='xyz'/></level2></level1></xf:instance></xf:model>"
     "<xf:select1 ref='level2/level3/@attr'><xf:label>...</xf:label></xf:select1>"
     ("control kind=select1 key=attr model=model-1 ref=level2/level3/@attr incremental=true selection=closed | instance-1#/level1/level2/level3/@attr"
      ">label text=..."))
    ;; XForms 1.1 §9.1.1 The group Element, "Grouping Related Controls": the
    ;; group's label, its controls in the address's context; a bind deciding
    ;; the group's relevance (XForms 1.1 §9.1.1: "the Single Node Binding is
    ;; expressed and resolves to a non-relevant instance node")
    ("XForms 1.1 §9.1.1 grouping related controls"
     "<xf:model><xf:instance><order><address><line_1/><line_2/><postcode/></address><ship/></order></xf:instance><xf:bind nodeset='address' relevant='../ship = 1'/></xf:model>"
     "<xf:group ref='address'><xf:label>Shipping Address</xf:label><xf:input ref='line_1'><xf:label>Address line 1</xf:label></xf:input><xf:input ref='line_2'><xf:label>Address line 2</xf:label></xf:input><xf:input ref='postcode'><xf:label>Postcode</xf:label></xf:input></xf:group>"
     ("group key=address model=model-1 ref=address | instance-1#/order/address | relevant:address"
      ">label text=Shipping Address"
      ">control kind=input key=line_1 model=model-1 ref=line_1 context=address incremental=false | instance-1#/order/address/line_1 | relevant:address^"
      ">>label text=Address line 1"
      ">control kind=input key=line_2 model=model-1 ref=line_2 context=address incremental=false | instance-1#/order/address/line_2 | relevant:address^"
      ">>label text=Address line 2"
      ">control kind=input key=postcode model=model-1 ref=postcode context=address incremental=false | instance-1#/order/address/postcode | relevant:address^"
      ">>label text=Postcode"))
    ;; XForms 1.1 §7.2: "If the nearest ancestor binding element is not a
    ;; bound element, then the in-scope evaluation context of the
    ;; non-outermost binding element is equivalent to the in-scope evaluation
    ;; context of the nearest ancestor binding element" — an unbound group
    ;; passes its own context through; one with a model attribute moves it
    ("XForms 1.1 §7.2 an unbound group, and one naming another model"
     "<xf:model><xf:instance><r><x/></r></xf:instance></xf:model><xf:model id='m2'><xf:instance><s><x/></s></xf:instance></xf:model>"
     "<xf:group><xf:input ref='x'/></xf:group><xf:group model='m2'><xf:input ref='x'/></xf:group>"
     ("group key=group"
      ">control kind=input key=x model=model-1 ref=x incremental=false | instance-1#/r/x"
      "group key=group-2"
      ">control kind=input key=x-2 model=m2 ref=x incremental=false | instance-1#/s/x"))
    ;; XForms 1.1 §9.2.1 The switch Element, its example: the selected case
    ;; holds the input, the other the output and the Edit trigger inside the
    ;; host's paragraph (the toggles are actions, X4c's)
    ("XForms 1.1 §9.2.1 switch"
     "<xf:model><xf:instance><r><yourname/></r></xf:instance></xf:model>"
     "<xf:switch><xf:case id='in' selected='true'><xf:input ref='yourname'><xf:label>Please tell me your name</xf:label></xf:input></xf:case><xf:case id='out' selected='false'><h:p>Hello <xf:output ref='yourname'/><xf:trigger id='editButton'><xf:label>Edit</xf:label></xf:trigger></h:p></xf:case></xf:switch>"
     ("switch key=switch"
      ">case key=in id=in selected=true"
      ">>control kind=input key=yourname model=model-1 ref=yourname incremental=false | instance-1#/r/yourname"
      ">>>label text=Please tell me your name"
      ">case key=out id=out selected=false"
      ">>control kind=output key=yourname-2 model=model-1 ref=yourname | instance-1#/r/yourname"
      ">>control kind=trigger key=editButton id=editButton"
      ">>>label text=Edit"))
    ;; XForms 1.1 §9.2.2 The case Element: "If multiple cases within a switch
    ;; are marked as selected="true", the first selected case remains and all
    ;; others are deselected. If none are selected, the first becomes
    ;; selected."
    ("XForms 1.1 §9.2.2 the initially selected case"
     "<xf:model><xf:instance><r/></xf:instance></xf:model>"
     "<xf:switch><xf:case id='a'/><xf:case id='b'/></xf:switch><xf:switch><xf:case id='c' selected='true'/><xf:case id='d' selected='true'/></xf:switch><xf:switch><xf:case id='e'/><xf:case id='f' selected='true'/></xf:switch>"
     ("switch key=switch" ">case key=a id=a selected=true" ">case key=b id=b selected=false"
      "switch key=switch-2" ">case key=c id=c selected=true" ">case key=d id=d selected=false"
      "switch key=switch-3" ">case key=e id=e selected=false" ">case key=f id=f selected=true"))
    ;; XForms 1.1 §9.3.1 The repeat Element, "Shopping Cart": the template,
    ;; its input bound to each item by `.'
    ("XForms 1.1 §9.3.1 shopping cart"
     "<xf:model><xf:instance><cart><items><item/><item/></items></cart></xf:instance></xf:model>"
     "<xf:repeat nodeset='/cart/items/item'><xf:input ref='.'><xf:label>...</xf:label></xf:input><h:br/></xf:repeat>"
     ("repeat key=item model=model-1 ref=/cart/items/item startindex=1 | instance-1#/cart/items/item"
      ">template for=item"
      ">>control kind=input key=input model=model-1 ref=. context=item incremental=false | instance-1#/cart/items/item"
      ">>>label text=..."))
    ;; XForms 1.1 §9.3.1 "Repeat Collection": the lineset's template
    ("XForms 1.1 §9.3.1 a repeat collection"
     "<xf:model><xf:instance><my:lines><my:line name='a'><my:price>3.00</my:price></my:line><my:line name='b'><my:price>32.25</my:price></my:line></my:lines></xf:instance></xf:model>"
     "<xf:repeat id='lineset' nodeset='/my:lines/my:line'><xf:input ref='my:price'><xf:label>Line Item</xf:label></xf:input><xf:input ref='@name'><xf:label>Name</xf:label></xf:input></xf:repeat>"
     ("repeat key=lineset id=lineset model=model-1 ref=/my:lines/my:line startindex=1 | instance-1#/my:lines/my:line"
      ">template for=lineset"
      ">>control kind=input key=price model=model-1 ref=my:price context=lineset incremental=false | instance-1#/my:lines/my:line/my:price"
      ">>>label text=Line Item"
      ">>control kind=input key=name model=model-1 ref=@name context=lineset incremental=false | instance-1#/my:lines/my:line/@name"
      ">>>label text=Name"))
    ;; XForms 1.1 §9.3.1: startindex "The default value is 1", number a hint;
    ;; "If an element of the collection is non-relevant, then the rendering
    ;; approach used to signify non-relevance is applied": the collection's
    ;; state
    ("XForms 1.1 §9.3.1 startindex, number, and the collection's state"
     "<xf:model><xf:instance><cart><items><item qty='1'/></items></cart></xf:instance><xf:bind nodeset='items/item' relevant='@qty &gt; 0'/></xf:model>"
     "<xf:repeat nodeset='items/item' startindex='2' number='5'><xf:output ref='@qty'/></xf:repeat>"
     ("repeat key=item model=model-1 ref=items/item startindex=2 number=5 | instance-1#/cart/items/item | relevant:item"
      ">template for=item"
      ">>control kind=output key=qty model=model-1 ref=@qty context=item | instance-1#/cart/items/item/@qty | relevant:item^"))
    ;; XForms 1.1 Appendix H.2 "Editing Hierarchical Bookmarks Using XForms"
    ;; (the nested repeat of XForms 1.1 §9.3.2; the instance file
    ;; bookmarks.xml written inline): the inner repeat's context is each
    ;; section; the triggers' insert / delete are actions, X4c's
    ("XForms 1.1 Appendix H.2 nested repeats"
     "<xf:model id='bookmarks' version='1.1'><xf:instance><bookmarks><section name='main'><bookmark href='http://www.example.com/xforms.xml' name='Main page'/></section><section name='demos'><bookmark href='http://www.example.com/demo/images.fo' name='images'/></section></bookmarks></xf:instance><xf:submission id='s01' method='post' action='http://examples.com/'/></xf:model>"
     "<xf:repeat nodeset='section' id='repeatSections'><xf:input ref='@name' class='editField'><xf:label class='sectionLabel'>Section</xf:label></xf:input><xf:repeat nodeset='bookmark' id='repeatBookmarks'><xf:input ref='@name'><xf:label>Bookmark name</xf:label></xf:input><xf:input ref='@href'><xf:label>URL</xf:label></xf:input></xf:repeat></xf:repeat><h:p><xf:trigger id='insertbutton'><xf:label>Insert bookmark</xf:label><xf:insert nodeset=\"section[index('repeatSections')]/bookmark\" at=\"index('repeatBookmarks')\" position='after' ev:event='DOMActivate'/></xf:trigger><xf:trigger id='delete'><xf:label>Delete bookmark</xf:label><xf:delete nodeset=\"section[index('repeatSections')]/bookmark\" at=\"index('repeatBookmarks')\" ev:event='DOMActivate'/></xf:trigger></h:p><xf:submit submission='s01'><xf:label>Save</xf:label><xf:hint>Click to submit</xf:hint></xf:submit>"
     ("repeat key=repeatSections id=repeatSections model=bookmarks ref=section startindex=1 | instance-1#/bookmarks/section"
      ">template for=repeatSections"
      ">>control kind=input key=name model=bookmarks ref=@name context=repeatSections incremental=false | instance-1#/bookmarks/section/@name"
      ">>>label text=Section"
      ">>repeat key=repeatBookmarks id=repeatBookmarks model=bookmarks ref=bookmark context=repeatSections startindex=1 | instance-1#/bookmarks/section/bookmark"
      ">>>template for=repeatBookmarks"
      ">>>>control kind=input key=name-2 model=bookmarks ref=@name context=repeatBookmarks incremental=false | instance-1#/bookmarks/section/bookmark/@name"
      ">>>>>label text=Bookmark name"
      ">>>>control kind=input key=href model=bookmarks ref=@href context=repeatBookmarks incremental=false | instance-1#/bookmarks/section/bookmark/@href"
      ">>>>>label text=URL"
      "control kind=trigger key=insertbutton id=insertbutton"
      ">label text=Insert bookmark"
      ;; X4c: the triggers' insert and delete, read
      ">action kind=insert model=bookmarks ref=section[index('repeatSections')]/bookmark position=after flags=rebuild recalculate revalidate refresh | instance-1#/bookmarks/section/bookmark"
      ">>listen event=DOMActivate observer=insertbutton phase=default propagate=continue default-action=perform"
      ">>expression attribute=at expr=index('repeatBookmarks') | index:repeatBookmarks"
      ">>write p=instance-1#/bookmarks/section/bookmark structure=true"
      "control kind=trigger key=delete id=delete"
      ">label text=Delete bookmark"
      ">action kind=delete model=bookmarks ref=section[index('repeatSections')]/bookmark flags=rebuild recalculate revalidate refresh | instance-1#/bookmarks/section/bookmark"
      ">>listen event=DOMActivate observer=delete phase=default propagate=continue default-action=perform"
      ">>expression attribute=at expr=index('repeatBookmarks') | index:repeatBookmarks"
      ">>write p=instance-1#/bookmarks/section/bookmark structure=true"
      "control kind=submit key=submit submission=s01"
      ">label text=Save"
      ">hint text=Click to submit"))
    ;; ... and the inner repeat's top-level twin: the same collection from
    ;; the outermost context
    ("XForms 1.1 Appendix H.2 the inner repeat's top-level twin"
     "<xf:model id='bookmarks'><xf:instance><bookmarks><section name='main'><bookmark href='h' name='n'/></section></bookmarks></xf:instance></xf:model>"
     "<xf:repeat nodeset='section/bookmark' id='repeatBookmarks'><xf:input ref='@href'><xf:label>URL</xf:label></xf:input></xf:repeat>"
     ("repeat key=repeatBookmarks id=repeatBookmarks model=bookmarks ref=section/bookmark startindex=1 | instance-1#/bookmarks/section/bookmark"
      ">template for=repeatBookmarks"
      ">>control kind=input key=href model=bookmarks ref=@href context=repeatBookmarks incremental=false | instance-1#/bookmarks/section/bookmark/@href"
      ">>>label text=URL"))
    ;; XForms 1.1 §8.1's content sets: a label's XForms content is "UI
    ;; Content (output)*" — an output in a label is read in the label's
    ;; context (the control's node), with its top-level twin; a group in a
    ;; label is no UI Content and is skipped with its content (measured
    ;; 2026-10-16 on the test suite's 7.8.4.d)
    ("XForms 1.1 §8.1 an output inside a label"
     "<xf:model><xf:instance><r><x/><t>3</t></r></xf:instance></xf:model>"
     "<xf:input ref='x'><xf:label>Total: <xf:output ref='../t'/></xf:label></xf:input>"
     ("control kind=input key=x model=model-1 ref=x incremental=false | instance-1#/r/x"
      ">label text=Total:"
      ">>control kind=output key=t model=model-1 ref=../t context=x | instance-1#/r/t"))
    ("XForms 1.1 §8.1 the label's output's top-level twin"
     "<xf:model><xf:instance><r><x/><t>3</t></r></xf:instance></xf:model>"
     "<xf:output ref='t'/>"
     ("control kind=output key=t model=model-1 ref=t | instance-1#/r/t"))
    ("XForms 1.1 §8.1 a group inside a label is skipped"
     "<xf:model><xf:instance><r><x/></r></xf:instance></xf:model>"
     "<xf:group><xf:label>title<xf:group><xf:input ref='x'/></xf:group></xf:label></xf:group>"
     ("group key=group" ">label text=title"))
    ;; a container's binding is checked by the same owner (XForms 1.1
    ;; §3.2.3), a repeat's nested in a group as at the top
    ("XForms 1.1 §3.2.3 a repeat's bind naming no element, nested"
     "<xf:model><xf:instance><r><x/></r></xf:instance></xf:model>" "<xf:group ref='.'><xf:repeat bind='nosuch'/></xf:group>"
     (:error "xforms-binding-exception"))
    ("XForms 1.1 §3.2.3 a group's model naming no model"
     "<xf:model><xf:instance><r><x/></r></xf:instance></xf:model>" "<xf:group model='nosuch'/>"
     (:error "xforms-binding-exception")))
  "X4b (2026-10-16): (LABEL MODEL BODY EXPECTED), as +X4A-CELLS+ — the
   containers, written by hand from the XForms 1.1 sections named.")

(defun test-xquery-reader-x4b-containers ()
  "X4b (2026-10-16): group, switch / case, repeat (nested) and itemset's
   template in the compiled-form IR, on XForms 1.1's own examples."
  (format t "~%--- X4b: groups, switch / case, repeat ---~%")
  (x4-check-cells "x4b" +x4b-cells+))
