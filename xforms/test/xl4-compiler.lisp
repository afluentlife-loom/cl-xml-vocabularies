;;;; xforms/test/xl4-compiler.lisp — XL4 (2026-10-16): Q4's first slice, the
;;;; compiler passes read / normalize / depend / graph (xforms/xsl/), the
;;;; compiled-form IR's grammar, and the version door with its guard.
;;;;
;;;; The forms are XForms 1.1's own examples — §6.1.1 to §6.1.6, §4.3.2's
;;;; self-reference and circular dependency, §7.3's reference example —
;;;; each in a model of its own, and the reads, edges and warnings expected
;;;; are written by hand from the sections named, never from the compiler.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +xl4-my+ "urn:intel-xl-my"
  "The namespace the pins bind to the prefix my: — the spec's examples use
   my: without declaring it.")

(defun xl4-form (model &key (ns +xl4-my+) (body ""))
  "An XForms document holding MODEL (a model's markup) in its head and BODY
   (the user interface's markup, X4a) in its body, the prefix my: bound to
   NS; ev: is XML Events'."
  (nav:parse-xml
   (coerce (format nil "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms' xmlns:ev='http://www.w3.org/2001/xml-events' xmlns:my='~a' xmlns:xsd='http://www.w3.org/2001/XMLSchema'><h:head>~a</h:head><h:body>~a</h:body></h:html>"
                   ns model body)
           '(simple-array character (*)))))

(defun xl4-expand (text &optional (ns +xl4-my+))
  "TEXT with every path written short expanded: in INSTANCE#/STEP/…, a step
   my:x is Q{NS}x, a bare x is Q{}x, @x the attribute, * and ** as
   they are — so the expected IR is written as a reader of the spec writes
   paths."
  (cl-ppcre:regex-replace-all
   "[A-Za-z0-9-]+#(/[^ |]*)?" text
   (lambda (match &rest regs)
     (declare (ignore regs))
     (let* ((hash (position #\# match))
            (steps (remove "" (uiop:split-string (subseq match (1+ hash)) :separator "/") :test #'string=)))
       (format nil "~a~{/~a~}" (subseq match 0 (1+ hash))
               (mapcar (lambda (s)
                         (let* ((attr (and (plusp (length s)) (char= (char s 0) #\@)))
                                (name (if attr (subseq s 1) s)))
                           (if (member name '("*" "**") :test #'string=)
                               s
                               (let ((colon (position #\: name)))
                                 (format nil "~:[~;@~]Q{~a}~a" attr
                                         (if colon ns "")
                                         (if colon (subseq name (1+ colon)) name))))))
                       steps))))
   :simple-calls t))

(defun xl4-render (ir)
  "The compiled-form IR document IR, rendered as three lists of strings:
   each bind (KEY[<CONTEXT][ type=T] | PATHS | ASPECT[!]=READS …, a self
   read prefixed `.', an unresolved part `?WHY'), each edge FROM>TO:ASPECT,
   each warning cycle:KEY."
  (flet ((q (x) (let ((r (xeval:evaluate-xpath x :environment (xeval:make-environment :context-item ir))))
                  (if (listp r) r (list r)))))
    (list (q "for $b in //bind return string-join((concat($b/@key, if ($b/@context) then concat('<', $b/@context) else '', if ($b/@type) then concat(' type=', $b/@type) else ''), string-join($b/path/@p, ' '), for $m in $b/mip return concat($m/@aspect, if ($m/@dynamic) then '!' else '', '=', string-join(($m/dynamic/concat('?', @why), $m/read/concat(if (@self) then '.' else '', @p), $m/index/concat('index:', @repeat)), ' '))), ' | ')")
          (q "//edge ! concat(@from, '>', @to, ':', @aspect)")
          (q "//warning ! concat(@kind, ':', @bind)"))))

(defun xl4-compiled (model)
  "MODEL compiled and rendered (XL4-RENDER), or (:ERROR MESSAGE)."
  (handler-case (xl4-render (xf:compile-form (xl4-form model)))
    (error (e) (list :error (princ-to-string e)))))

(defparameter +xl4-cells+
  '(;; XForms 1.1 §6.1.2 The readonly Property, its first example
    ("XForms 1.1 §6.1.2 readonly"
     "<xf:model><xf:instance><my:person-name><my:first-name>Roland</my:first-name><my:last-name/></my:person-name></xf:instance><xf:bind nodeset='/my:person-name/my:first-name' readonly='true()'/></xf:model>"
     ("first-name | instance-1#/my:person-name/my:first-name | readonly=") () ())
    ;; XForms 1.1 §6.1.2, its second: a calculate referring to its own node
    ;; is a self-reference, no circular dependency (XForms 1.1 §4.3.2;
    ;; XForms 1.1 Appendix C.1 excludes v from its own depList)
    ("XForms 1.1 §6.1.2 a default value by a self-referring calculate"
     "<xf:model><xf:instance><my:data/></xf:instance><xf:bind nodeset='/my:data' readonly='false()' calculate=\"choose(.='', 'default', .)\"/></xf:model>"
     ("data | instance-1#/my:data | calculate=.instance-1#/my:data | readonly=") () ())
    ;; XForms 1.1 §6.1.3 The required Property
    ("XForms 1.1 §6.1.3 required"
     "<xf:model><xf:instance><my:person-name><my:first-name>Roland</my:first-name><my:last-name/></my:person-name></xf:instance><xf:bind nodeset='/my:person-name/my:last-name' required='true()'/></xf:model>"
     ("last-name | instance-1#/my:person-name/my:last-name | required=") () ())
    ;; XForms 1.1 §6.1.4 The relevant Property: `..' references the item
    ;; (XForms 1.1 §7.3: a node matched by the node() test is referenced)
    ("XForms 1.1 §6.1.4 relevant"
     "<xf:model><xf:instance><my:order><my:item><my:amount/><my:discount>100</my:discount></my:item></my:order></xf:instance><xf:bind nodeset='my:item/my:discount' readonly='true()' relevant='../my:amount &gt; 1000'/></xf:model>"
     ("discount | instance-1#/my:order/my:item/my:discount | relevant=instance-1#/my:order/my:item instance-1#/my:order/my:item/my:amount | readonly=")
     () ())
    ;; XForms 1.1 §6.1.5 The calculate Property: top level ...
    ("XForms 1.1 §6.1.5 calculate, top level"
     "<xf:model><xf:instance><my:order><my:item><my:amount/><my:discount/></my:item></my:order></xf:instance><xf:bind nodeset='my:item/my:discount' calculate='../my:amount * 0.1' relevant='../my:amount &gt; 1000'/></xf:model>"
     ("discount | instance-1#/my:order/my:item/my:discount | calculate=instance-1#/my:order/my:item instance-1#/my:order/my:item/my:amount | relevant=instance-1#/my:order/my:item instance-1#/my:order/my:item/my:amount")
     () ())
    ;; ... and its nested twin: XForms 1.1 §7.2, a nested bind's nodeset is
    ;; evaluated in the context of its parent's nodes; the read of the item
    ;; is now a read of a bind's nodes, an edge
    ("XForms 1.1 §6.1.5 calculate, nested in a bind on the item"
     "<xf:model><xf:instance><my:order><my:item><my:amount/><my:discount/></my:item></my:order></xf:instance><xf:bind nodeset='my:item'><xf:bind nodeset='my:discount' calculate='../my:amount * 0.1' relevant='../my:amount &gt; 1000'/></xf:bind></xf:model>"
     ("item | instance-1#/my:order/my:item"
      "discount<item | instance-1#/my:order/my:item/my:discount | calculate=instance-1#/my:order/my:item instance-1#/my:order/my:item/my:amount | relevant=instance-1#/my:order/my:item instance-1#/my:order/my:item/my:amount")
     ("item>discount:calculate" "item>discount:relevant") ())
    ;; XForms 1.1 §6.1.5 with the amount bound as well: the edges the
    ;; recalculation orders by
    ("XForms 1.1 §6.1.5 calculate, the amount bound"
     "<xf:model><xf:instance><my:order><my:item><my:amount/><my:discount/></my:item></my:order></xf:instance><xf:bind nodeset='my:item/my:amount' type='xsd:decimal'/><xf:bind nodeset='my:item/my:discount' calculate='../my:amount * 0.1' relevant='../my:amount &gt; 1000'/></xf:model>"
     ("amount type=Q{http://www.w3.org/2001/XMLSchema}decimal | instance-1#/my:order/my:item/my:amount"
      "discount | instance-1#/my:order/my:item/my:discount | calculate=instance-1#/my:order/my:item instance-1#/my:order/my:item/my:amount | relevant=instance-1#/my:order/my:item instance-1#/my:order/my:item/my:amount")
     ("amount>discount:calculate" "amount>discount:relevant") ())
    ;; XForms 1.1 §6.1.6 The constraint Property: `.' is the node itself
    ("XForms 1.1 §6.1.6 constraint"
     "<xf:model><xf:instance><my:range><my:from/><my:to/></my:range></xf:instance><xf:bind nodeset='my:to' constraint='. &gt; ../my:from'/></xf:model>"
     ("to | instance-1#/my:range/my:to | constraint=instance-1#/my:range instance-1#/my:range/my:from .instance-1#/my:range/my:to")
     () ())
    ;; XForms 1.1 §6.1.1 The type Property: keys minted from the last step,
    ;; a second price suffixed; a predicate is no part of a path
    ("XForms 1.1 §6.1.1 type: keys and paths"
     "<xf:model><xf:instance><my:data><my:aString>Hello, world!</my:aString><my:simpleType><my:price>100.00</my:price></my:simpleType><my:complexType><my:price>100.00</my:price></my:complexType></my:data></xf:instance><xf:bind nodeset='my:aString' type='xsd:string'/><xf:bind nodeset='my:simpleType/my:price' type='xsd:double'/><xf:bind nodeset='my:complexType/my:price' type='my:Price'/><xf:bind nodeset='my:complexType/my:price[3]/@currency' type='my:Currency'/><xf:bind nodeset='/my:data' type='xsd:string'/></xf:model>"
     ("aString type=Q{http://www.w3.org/2001/XMLSchema}string | instance-1#/my:data/my:aString"
      "price type=Q{http://www.w3.org/2001/XMLSchema}double | instance-1#/my:data/my:simpleType/my:price"
      "price-2 type=Q{urn:intel-xl-my}Price | instance-1#/my:data/my:complexType/my:price"
      "currency type=Q{urn:intel-xl-my}Currency | instance-1#/my:data/my:complexType/my:price/@currency"
      "data type=Q{http://www.w3.org/2001/XMLSchema}string | instance-1#/my:data")
     () ())
    ;; XForms 1.1 §4.3.2: "An example of a circular dependency is <bind
    ;; nodeset="A|B" calculate="../A + ../B"/>"
    ("XForms 1.1 §4.3.2 the circular dependency"
     "<xf:model><xf:instance><r><A/><B/></r></xf:instance><xf:bind nodeset='A|B' calculate='../A + ../B'/></xf:model>"
     ("bind | instance-1#/r/A instance-1#/r/B | calculate=instance-1#/r instance-1#/r/A instance-1#/r/B")
     ("bind>bind:calculate") ("cycle:bind"))
    ;; XForms 1.1 §4.3.2: <bind nodeset="x" calculate=".+1"/> refers to its
    ;; own node: a self-reference, no cycle
    ("XForms 1.1 §4.3.2 a self-reference"
     "<xf:model><xf:instance><r><x/></r></xf:instance><xf:bind nodeset='x' calculate='.+1'/></xf:model>"
     ("x | instance-1#/r/x | calculate=.instance-1#/r/x") () ())
    ;; a chain and a two-bind cycle (XForms 1.1 Appendix C.1's depList)
    ("a chain of calculates, and a cycle of two"
     "<xf:model><xf:instance><r><a/><b/><c/><e/><f/></r></xf:instance><xf:bind nodeset='b' calculate='../a * 2'/><xf:bind nodeset='c' calculate='../b + 1'/><xf:bind nodeset='e' calculate='../f'/><xf:bind nodeset='f' calculate='../e'/></xf:model>"
     ("b | instance-1#/r/b | calculate=instance-1#/r instance-1#/r/a"
      "c | instance-1#/r/c | calculate=instance-1#/r instance-1#/r/b"
      "e | instance-1#/r/e | calculate=instance-1#/r instance-1#/r/f"
      "f | instance-1#/r/f | calculate=instance-1#/r instance-1#/r/e")
     ("b>c:calculate" "f>e:calculate" "e>f:calculate") ("cycle:e" "cycle:f"))
    ;; XForms 1.1 §7.3's example of references: every node a NodeTest
    ;; matches — both a, each a's attr, b and its attr — and, statically, c
    ("XForms 1.1 §7.3 references through predicates"
     "<xf:model><xf:instance><data><a attr='X'><b attr='Y'><c/></b><d/></a></data></xf:instance><xf:bind nodeset='a/d' calculate=\"../../a[@attr='X']/b[@attr='X']/c\"/></xf:model>"
     ("d | instance-1#/data/a/d | calculate=instance-1#/data instance-1#/data/a instance-1#/data/a/@attr instance-1#/data/a/b instance-1#/data/a/b/@attr instance-1#/data/a/b/c")
     () ())
    ;; instance('meta'): another instance's root (XForms 1.1 §7.11.1)
    ("another instance by instance()"
     "<xf:model><xf:instance><my:order><my:total/></my:order></xf:instance><xf:instance id='meta'><meta><version/></meta></xf:instance><xf:bind nodeset='my:total' calculate=\"instance('meta')/version\"/></xf:model>"
     ("total | instance-1#/my:order/my:total | calculate=meta#/meta meta#/meta/version")
     () ())
    ;; a for expression's variable carries its paths
    ("a for expression's variable"
     "<xf:model><xf:instance><my:order><my:item><my:price/><my:qty/></my:item><my:total/></my:order></xf:instance><xf:bind nodeset='my:total' calculate='sum(for $i in ../my:item return $i/my:price * $i/my:qty)'/></xf:model>"
     ("total | instance-1#/my:order/my:total | calculate=instance-1#/my:order instance-1#/my:order/my:item instance-1#/my:order/my:item/my:price instance-1#/my:order/my:item/my:qty")
     () ())
    ;; `//' references every node node() matches — the bind's own others
    ;; too, so the calculate is on a cycle: XForms 1.1 §7.3's note, "the
    ;; excess references created by the definition may cause some
    ;; recalculation constructs to cease operation due to circular references"
    ("a descendant step references everything below it"
     "<xf:model><xf:instance><my:order><my:item/><my:total/></my:order></xf:instance><xf:bind nodeset='my:item'/><xf:bind nodeset='my:total' calculate='count(//my:item)'/></xf:model>"
     ("item | instance-1#/my:order/my:item"
      "total | instance-1#/my:order/my:total | calculate=instance-1#/** instance-1#/**/my:item")
     ("item>total:calculate" "total>total:calculate") ("cycle:total"))
    ;; ... and a bind's nodeset with a descendant step selects at any depth:
    ;; a sibling's read of the item is a read of its nodes
    ("a bind on //my:item, read by a sibling"
     "<xf:model><xf:instance><my:order><my:item/><my:total/></my:order></xf:instance><xf:bind nodeset='//my:item'/><xf:bind nodeset='my:total' calculate='../my:item'/></xf:model>"
     ("item | instance-1#/**/my:item"
      "total | instance-1#/my:order/my:total | calculate=instance-1#/my:order instance-1#/my:order/my:item")
     ("item>total:calculate") ())
    ;; what the slice cannot resolve depends on everything (the ladder's
    ;; floor): id() resolves at run time; XForms 1.1 §7.8.1's if() is no
    ;; XPath 2+ syntax, so neither front end reads it
    ("id() depends on everything"
     "<xf:model><xf:instance><r><t/></r></xf:instance><xf:bind nodeset='t' calculate=\"id('k')\"/></xf:model>"
     ("t | instance-1#/r/t | calculate!=?id()") ("*>t:calculate") ())
    ("XForms 1.1 §7.8.1 if() is unparsed, and depends on everything"
     "<xf:model><xf:instance><r><t/></r></xf:instance><xf:bind nodeset='t' calculate=\"if(../a, 1, 2)\"/></xf:model>"
     ("t | instance-1#/r/t | calculate!=?unparsed") ("*>t:calculate") ())
    ;; index(): the repeat-index node (XForms 1.1 §7.3)
    ("index() references the repeat index"
     "<xf:model><xf:instance><r><t/></r></xf:instance><xf:bind nodeset='t' relevant=\"index('rows') &gt; 1\"/></xf:model>"
     ("t | instance-1#/r/t | relevant=index:rows") () ()))
  "XL4 (2026-10-16): (LABEL MODEL BINDS EDGES WARNINGS) — a model, and the
   compiled-form IR it must compile to, as XL4-RENDER renders it, written by
   hand from the XForms 1.1 sections named (paths short, XL4-EXPAND).")

(defparameter +xl4-version-cells+
  '(("" "1.1") ("1.1" "1.1") ("1.0 1.1" "1.1") ("1.0" "1.1")
    ("2.0" (:error "xforms-version-exception")) ("1.2" (:error "xforms-version-exception")))
  "XL4: (VERSION EXPECTED) — the default model's version list and the
   profile the version door chooses. XForms 1.1 §3.3.1: an empty list lets
   the processor choose; otherwise it must support one listed version or
   terminate after xforms-version-exception (XForms 1.1 §4.5.3).")

(defun xl4-profile (version)
  (handler-case
      (let ((ir (xf:compile-form
                 (xl4-form (format nil "<xf:model~@[ version='~a'~]><xf:instance><r/></xf:instance></xf:model>"
                                   (and (plusp (length version)) version))))))
        (xeval:evaluate-xpath "string(/compiled-form/@profile)"
                              :environment (xeval:make-environment :context-item ir)))
    (error (e) (list :error (princ-to-string e)))))

(defun xl4-version-readers (stylesheet-text)
  "Every attribute or text of the stylesheet STYLESHEET-TEXT that reads
   @version outside xfc:profile — the version door's guard."
  (let* ((doc (nav:parse-xml (coerce stylesheet-text '(simple-array character (*)))))
         (r (xeval:evaluate-xpath
             "//(@* | text())[contains(., '@version')][not(ancestor::Q{http://www.w3.org/1999/XSL/Transform}function[@name = 'xfc:profile'])] ! string(.)"
             :environment (xeval:make-environment :context-item doc))))
    (if (listp r) r (list r))))

(defun xl4-ir-valid-p (ir-text)
  "Is IR-TEXT valid against xforms/xsl/compiled-form.rnc?"
  (let ((grammar (cl-xml-vocabularies/relaxng::compile-compact
                  (uiop:read-file-string (xf:compiled-form-grammar-path)))))
    (and (cl-xml-vocabularies/relaxng:validate
          grammar (nav:document-element (nav:parse-xml (coerce ir-text '(simple-array character (*))))))
         t)))

(defun xl4-sidecar-rung (model)
  "MODEL compiled twice — with xfc:xqueryx, and in a processor without it
   reading a sidecar of the model's expressions (XFC-SIDECAR-TEXT) — as two
   texts, or (:ERROR MESSAGE)."
  (handler-case
      (let* ((form (xl4-form model))
             (exprs (let ((r (xeval:evaluate-xpath
                              "distinct-values(//Q{http://www.w3.org/2002/xforms}bind/(@nodeset, @calculate, @relevant, @readonly, @required, @constraint) ! string())"
                              :environment (xeval:make-environment :context-item form))))
                      (if (listp r) r (list r)))))
        (uiop:with-temporary-file (:pathname path :type "xml" :stream out :direction :output
                                   :element-type 'character :external-format :utf-8)
          (write-string (xf:xfc-sidecar-text exprs :namespaces (list (cons "my" +xl4-my+))) out)
          (close out)
          (list (xf:compile-form-to-string form)
                (xf3-without-xfc
                 (lambda () (xf:compile-form-to-string form :sidecar (cl-xml-vocabularies/fn::path-to-file-uri path)))))))
    (error (e) (list :error (princ-to-string e)))))

(defun test-xquery-reader-xl4-compiler-passes ()
  "XL4 (2026-10-16): the XForms compiler's first slice on XForms 1.1's own
   examples — each cell's binds, edges and warnings — the IR valid against
   its grammar, the version door and its guard, and the sidecar rung giving
   the IR the extension function gives."
  (format t "~%--- XL4: the compiler passes read / normalize / depend / graph ---~%")
  (loop for (label model binds edges warnings) in +xl4-cells+
        for got = (xl4-compiled model)
        do (if (eq (first got) :error)
               (check (format nil "xl4 ~a compiles" label) nil got)
               (progn
                 (check (format nil "xl4 ~a: binds" label)
                        (mapcar #'xl4-expand binds) (first got) :test #'equal)
                 (check (format nil "xl4 ~a: edges" label)
                        (sort (copy-list edges) #'string<) (sort (copy-list (second got)) #'string<) :test #'equal)
                 (check (format nil "xl4 ~a: warnings" label) warnings (third got) :test #'equal)
                 (check (format nil "xl4 ~a: the IR is valid against compiled-form.rnc" label) t
                        (handler-case (xl4-ir-valid-p (xf:compile-form-to-string (xl4-form model)))
                          (error (e) (list :error (princ-to-string e))))))))
  (loop for (version expected) in +xl4-version-cells+
        do (check (format nil "xl4 version door: version=~s" version) t
                  (pf1-error-or-value-matches-p expected (xl4-profile version))))
  (dolist (file (directory (merge-pathnames "*.xsl" (make-pathname :name nil :type nil
                                                                     :defaults (xf:compiler-stylesheet-path)))))
    (check (format nil "xl4 the version door's guard: ~a reads @version only in xfc:profile" (file-namestring file))
           nil (handler-case (xl4-version-readers (uiop:read-file-string file))
                 (error (e) (list :error (princ-to-string e))))
           :test #'equal))
  (dolist (label '("XForms 1.1 §6.1.5 calculate, the amount bound" "another instance by instance()"))
    (let ((two (xl4-sidecar-rung (second (assoc label +xl4-cells+ :test #'string=)))))
      (check (format nil "xl4 the sidecar rung compiles ~a as xfc:xqueryx does" label) t
             (and (not (eq (first two) :error)) (string= (first two) (second two)))))))
