;;;; xforms/test/xi2-appkit-emitter.lisp — XI2 (issue #17, 2026-10-19): the
;;;; AppKit .xib emitter's first slice (xforms/emit/appkit.xsl), the design
;;;; note's Q8 (docs/backlog/xforms-compiler.xhtml, sections 3.6 and 3.7).
;;;;
;;;; Four claims, each pinned on inline forms shaped as the Q5 catalogue's
;;;; are (a readonly and a non-relevant bind, a repeat named `model' as
;;;; 10.b's, a nested repeat as 10.3.h's, a select1 with static items as
;;;; 4.6.3.a's, a key with a hyphen as 7.10.4.a's), each with a twin nested in
;;;; a group:
;;;;   1. THE CONFIRMED BINDING SHAPES — every binding the .xib writes, its
;;;;      destination, key path, transformer and chain, written by hand from
;;;;      the IB oracle's Q1/Q2 table (the note's section 3.6), never from the
;;;;      emitter;
;;;;   2. THE RULES — R1-R5 by the catalogue's emitter-rules.sch, shown live
;;;;      on .xibs broken one rule at a time; R3, R6, R7, R10, R18 by the
;;;;      document's own shape; R12 by the manifest's dependent keys;
;;;;   3. THE CLASS MANIFEST — every class the .xib names, and no other, with
;;;;      its keys (decision of 2026-11-18: thin subclasses of one generic adapter); and
;;;;      what is not emitted, with why;
;;;;   4. emitter-rules.sch over EVERY .xib emitted here, and over the whole
;;;;      Q5 catalogue's when the optional corpus is cached: 0 findings.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +xi2-ns+ "urn:intel-x8-appkit"
  "The namespace the XI2 forms bind to the prefix d:.")

(defparameter +xi2-prefix+ "Ix8"
  "The class-name prefix the XI2 cells emit with, so the expected names are
   literal.")

(defun xi2-form (model body)
  "An XForms document: MODEL in its head, BODY in its body; d: is +XI2-NS+."
  (nav:parse-xml
   (coerce (format nil "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms' xmlns:ev='http://www.w3.org/2001/xml-events' xmlns:d='~a'><h:head>~a</h:head><h:body>~a</h:body></h:html>"
                   +xi2-ns+ model body)
           '(simple-array character (*)))))

(defun xi2-parse (text)
  (nav:parse-xml (coerce text '(simple-array character (*)))))

(defun xi2-emit (model body &key (prefix +xi2-prefix+))
  "MODEL and BODY compiled and emitted: (values XIB-TEXT MANIFEST-TEXT IR)."
  (let ((ir (xf:compile-form (xi2-form model body))))
    (values (xf:emit-appkit ir :class-prefix prefix)
            (xf:emit-appkit ir :output :manifest :class-prefix prefix)
            ir)))

(defun xi2-strings (expr node)
  (let ((r (xeval:evaluate-xpath expr :environment (xeval:make-environment :context-item node))))
    (if (listp r) r (list r))))

(defun xi2-bindings (xib)
  "Every binding of the .xib document XIB, in document order, as
   `ELEMENT NAME <- DESTINATION KEYPATH [TRANSFORMER] [after PREVIOUS]',
   DESTINATION the bound object's element name, or owner for File's Owner."
  (xi2-strings
   "for $b in //binding
    return concat(local-name($b/../..), ' ', $b/@name, ' <- ',
                  if ($b/@destination = '-2') then 'owner' else local-name(root($b)//*[@id = $b/@destination]),
                  ' ', $b/@keyPath,
                  string-join($b/dictionary/string[@key = 'NSValueTransformerName'] ! concat(' ', .), ''),
                  string-join(root($b)//binding[@id = $b/@previousBinding] ! concat(' after ', @name), ''))"
   xib))

(defun xi2-classes (manifest)
  "The manifest's classes: `ROLE NAME: KEY=SERVES …'."
  (xi2-strings
   "for $c in /appkit-manifest/class
    return concat($c/@role, ' ', $c/@name,
                  if ($c/key) then concat(': ', string-join($c/key/concat(@name, '=', @serves), ' ')) else '')"
   manifest))

(defun xi2-unemitted (manifest)
  (xi2-strings "//unemitted/string-join((@element, @key, @kind), ' ')" manifest))

(defun xi2-xib-names (xib)
  "The class names the .xib writes: File's Owner's customClass and every
   objectClassName, sorted."
  (sort (copy-list (xi2-strings "distinct-values((//customObject[@id = '-2']/@customClass, //@objectClassName) ! string())" xib))
        #'string<))

(defvar *xi2-rules* nil
  "xforms/data/emitter-rules.sch compiled, once.")

(defun xi2-findings (xib)
  "The ids of every failed assert and successful report of
   xforms/data/emitter-rules.sch over the .xib document XIB."
  (unless *xi2-rules*
    (setf *xi2-rules* (cl-xml-vocabularies/schematron:compile-schematron
                       (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "data/emitter-rules.sch"))))
  (xi2-strings "//(*:failed-assert | *:successful-report)/string(@id)"
               (cl-xml-vocabularies/schematron:validate *xi2-rules* xib)))

(defun xi2-manifest-valid-p (manifest)
  (let ((grammar (cl-xml-vocabularies/relaxng::compile-compact
                  (uiop:read-file-string
                   (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "emit/appkit-manifest.rnc")))))
    (and (cl-xml-vocabularies/relaxng:validate grammar (nav:document-element manifest)) t)))

(defun xi2-check (name expected thunk &key (test #'equal))
  "One cell: CHECK NAME's EXPECTED against THUNK's value, a cell that raises
   counted as that cell's failure, never the run's."
  (handler-case (check name expected (funcall thunk) :test test)
    (error (e) (check (format nil "~a (raised: ~a)" name e) t nil))))

(defun host-check (absent name expected thunk &key (test #'equal))
  "One cell that needs a host facility: XI2-CHECK of NAME, or — ABSENT naming
   the facility this host lacks — a skip under the same NAME, THUNK never
   called. The cell is in the population either way, so a suite's totals
   compare across hosts (intel-gh H1, 2026-10-22: the xforms suites ran
   1777 cells on the x86-64 Intel Mac MBP and 1730 on the x86-64 Linux machine, both skip 0)."
  (if absent
      (skip-check name absent)
      (xi2-check name expected thunk :test test)))

;;; ── the forms ────────────────────────────────────────────────────────

(defparameter +xi2-car-model+
  "<xf:model id='m'><xf:instance><d:car><d:make>Acura</d:make><d:year>2001</d:year></d:car></xf:instance><xf:bind id='make' nodeset='d:make' readonly='true()'/><xf:bind id='year' nodeset='d:year' relevant='false()'/></xf:model>"
  "A readonly bind and a non-relevant one (the Q5 catalogue's 4.4.6.a and
   4.3.6.b).")

(defparameter +xi2-cars-model+
  "<xf:model id='m'><xf:instance><d:cars><d:car><d:model>a</d:model></d:car><d:car><d:model>b</d:model></d:car></d:cars></xf:instance></xf:model>")

(defparameter +xi2-lists-model+
  "<xf:model id='m'><xf:instance><d:lists><d:list><d:name>l1</d:name><d:n>1</d:n><d:n>2</d:n></d:list></d:lists></xf:instance></xf:model>")

(defparameter +xi2-choice-model+
  "<xf:model id='m'><xf:instance><d:r><d:car>hon</d:car></d:r></xf:instance><xf:bind nodeset='d:car' relevant='true()'/></xf:model>")

(defparameter +xi2-misc-model+
  "<xf:model id='m'><xf:instance><d:r><d:a/><d:p/><d:items><d:i>x</d:i></d:items><d:price>2</d:price><d:total/></d:r></xf:instance><xf:bind id='price' nodeset='d:price'/><xf:bind id='total' nodeset='d:total' calculate='../d:price * 2'/></xf:model>")

(defun xi2-group (body)
  "BODY nested in a group with a label: the nested twin of a cell."
  (format nil "<xf:group><xf:label>Nested</xf:label>~a</xf:group>" body))

(defparameter +xi2-cells+
  ;; (LABEL MODEL BODY BINDINGS CLASSES UNEMITTED)
  `(("input and output, readonly and relevant: objectController, selection.KEY; editable through NSNegateBoolean; hidden negated AND enabled; bindings by name (R7)"
     ,+xi2-car-model+
     "<xf:input id='carMake' bind='make'><xf:label>Make</xf:label></xf:input><xf:input id='carYear' bind='year'><xf:label>Year</xf:label></xf:input><xf:output id='shown' ref='d:make'><xf:label>Shown</xf:label></xf:output>"
     ("textField editable <- objectController selection.carMakeReadonly NSNegateBoolean"
      "textField value <- objectController selection.carMake"
      "textField enabled <- objectController selection.carYearRelevant"
      "textField hidden <- objectController selection.carYearRelevant NSNegateBoolean"
      "textField value <- objectController selection.carYear"
      "textField value <- objectController selection.shown"
      "objectController contentObject <- owner self.model")
     ("owner Ix8Owner: model=model xformsSourceHash=runtime-attribute"
      "model Ix8Model: carMake=value carMakeReadonly=readonly carYear=value carYearRelevant=relevant shown=value")
     ())
    ("a repeat named `model' (10.b): arrayController, contentArray <- owner self.KEYItems; view-based table, content then selectionIndexes; a cell's objectValue.KEY"
     ,+xi2-cars-model+
     "<xf:repeat id='model' nodeset='d:car'><xf:input id='carModel' ref='d:model'><xf:label>Model</xf:label></xf:input></xf:repeat>"
     ("textField value <- tableCellView objectValue.carModel"
      "tableView content <- arrayController arrangedObjects"
      "tableView selectionIndexes <- arrayController selectionIndexes after content"
      "objectController contentObject <- owner self.model"
      "arrayController contentArray <- owner self.modelItems")
     ("owner Ix8Owner: model=model xformsSourceHash=runtime-attribute modelItems=items"
      "model Ix8Model"
      "item Ix8ModelItem: carModel=value")
     ())
    ("a nested repeat (10.3.h): treeController with childrenKeyPath, view-based outline, selectionIndexPaths <- owner; one item class for the tree's levels"
     ,+xi2-lists-model+
     "<xf:repeat id='outer' nodeset='d:list'><xf:input id='name' ref='d:name'/><xf:repeat id='inner' nodeset='d:n'><xf:output id='leaf' ref='.'/></xf:repeat></xf:repeat>"
     ("textField value <- tableCellView objectValue.name"
      "textField value <- tableCellView objectValue.leaf"
      "outlineView content <- treeController arrangedObjects"
      "outlineView selectionIndexPaths <- owner outerSelection after content"
      "objectController contentObject <- owner self.model"
      "treeController contentArray <- owner self.outerItems")
     ("owner Ix8Owner: model=model xformsSourceHash=runtime-attribute outerItems=items outerSelection=selection-index-paths"
      "model Ix8Model"
      "item Ix8OuterItem: name=value leaf=value outerChildren=children")
     ())
    ("select1 with static items (4.6.3.a): pop-up content, contentValues <- arrangedObjects.label, selectedObject <- owner, chained by previousBinding"
     ,+xi2-choice-model+
     "<xf:select1 id='car' ref='d:car'><xf:label>Car</xf:label><xf:item><xf:label>Acura</xf:label><xf:value>acu</xf:value></xf:item><xf:item><xf:label>Honda</xf:label><xf:value>hon</xf:value></xf:item></xf:select1>"
     ("popUpButton content <- arrayController arrangedObjects"
      "popUpButton contentValues <- arrayController arrangedObjects.label after content"
      "popUpButton enabled <- objectController selection.carRelevant"
      "popUpButton hidden <- objectController selection.carRelevant NSNegateBoolean"
      "popUpButton selectedObject <- owner carChoice after contentValues"
      "objectController contentObject <- owner self.model"
      "arrayController contentArray <- owner self.carChoices")
     ("owner Ix8Owner: model=model xformsSourceHash=runtime-attribute carChoice=selected-choice carChoices=choices"
      "model Ix8Model: carRelevant=relevant"
      "choice Ix8CarChoice: label=label value=value")
     ())
    ("what has no confirmed shape is not emitted, and the manifest says so: trigger, secret, textarea, a switch and its cases, a select1 in a repeat"
     ,+xi2-misc-model+
     "<xf:trigger id='go'><xf:label>Go</xf:label></xf:trigger><xf:secret id='pw' ref='d:p'/><xf:textarea id='note' ref='d:a'/><xf:switch id='sw'><xf:case id='one'><xf:input id='inCase' ref='d:a'/></xf:case></xf:switch><xf:repeat id='rows' nodeset='d:items/d:i'><xf:select1 id='pick' ref='.'><xf:item><xf:label>x</xf:label><xf:value>x</xf:value></xf:item></xf:select1></xf:repeat>"
     ("tableView content <- arrayController arrangedObjects"
      "tableView selectionIndexes <- arrayController selectionIndexes after content"
      "objectController contentObject <- owner self.model"
      "arrayController contentArray <- owner self.rowsItems")
     ("owner Ix8Owner: model=model xformsSourceHash=runtime-attribute rowsItems=items"
      "model Ix8Model"
      "item Ix8RowsItem")
     ("control go trigger" "control pw secret" "control note textarea" "switch sw" "control pick select1"))
    ("a key with a hyphen (7.10.4.a's fruits-repeat): Objective-C class and KVC key by its alphanumeric runs"
     ,+xi2-misc-model+
     "<xf:repeat id='fruits-repeat' nodeset='d:items/d:i'><xf:output id='fruit-name' ref='.'/></xf:repeat>"
     ("textField value <- tableCellView objectValue.fruitName"
      "tableView content <- arrayController arrangedObjects"
      "tableView selectionIndexes <- arrayController selectionIndexes after content"
      "objectController contentObject <- owner self.model"
      "arrayController contentArray <- owner self.fruitsRepeatItems")
     ("owner Ix8Owner: model=model xformsSourceHash=runtime-attribute fruitsRepeatItems=items"
      "model Ix8Model"
      "item Ix8FruitsRepeatItem: fruitName=value")
     ()))
  "XI2's cells, each run as written and nested in a group (XI2-GROUP).")

;;; ── the suite ────────────────────────────────────────────────────────

(defun xi2-run-cell (tag label model body bindings classes unemitted)
  (multiple-value-bind (xib-text manifest-text)
      (handler-case (xi2-emit model body) (error (e) (values nil (princ-to-string e))))
    (if (null xib-text)
        (check (format nil "xi2 ~a ~a: emitted (raised: ~a)" tag label manifest-text) t nil)
        (let ((xib (xi2-parse xib-text)) (manifest (xi2-parse manifest-text)))
          (xi2-check (format nil "xi2 ~a ~a: the bindings" tag label) bindings
                     (lambda () (xi2-bindings xib)))
          (xi2-check (format nil "xi2 ~a ~a: the manifest's classes" tag label) classes
                     (lambda () (xi2-classes manifest)))
          (xi2-check (format nil "xi2 ~a ~a: not emitted" tag label) unemitted
                     (lambda () (xi2-unemitted manifest)))
          (xi2-check (format nil "xi2 ~a ~a: the .xib's names are the manifest's classes (R17)" tag label)
                     (sort (copy-list (xi2-strings "/appkit-manifest/class/@name ! string()" manifest)) #'string<)
                     (lambda () (xi2-xib-names xib)))
          (xi2-check (format nil "xi2 ~a ~a: the manifest is valid against appkit-manifest.rnc" tag label) t
                     (lambda () (xi2-manifest-valid-p manifest)))
          (xi2-check (format nil "xi2 ~a ~a: emitter-rules.sch finds nothing" tag label) nil
                     (lambda () (xi2-findings xib)))))))

(defun xi2-mutated-findings (model body from to)
  "The emitter-rules.sch findings over MODEL and BODY's .xib with the regex
   FROM replaced by TO: the check is live only if a .xib broken one rule at
   a time is found."
  (xi2-findings (xi2-parse (cl-ppcre:regex-replace-all from (xi2-emit model body) to))))

(defun xi2-catalogue-sweep ()
  "Over every form of the Q5 catalogue that compiles: (EMITTED BAD), BAD the
   (CASE-ID WHY) of each whose .xib has a finding, whose names are not its
   manifest's classes, whose manifest is invalid, or that did not emit."
  (xf5-runner)
  (let ((emitted 0) (bad '()))
    (dolist (chapter (uiop:symbol-call :xforms11-runner :named (uiop:symbol-call :xforms11-runner :read-catalogue) "chapter"))
      (dolist (case (uiop:symbol-call :xforms11-runner :named chapter "case"))
        (let* ((id (uiop:symbol-call :xforms11-runner :attr case "id"))
               (ir (ignore-errors
                    (xf:compile-form (uiop:symbol-call :xforms11-runner :parse-file
                                                       (merge-pathnames (uiop:symbol-call :xforms11-runner :attr case "path")
                                                                        (uiop:symbol-call :xforms11-runner :suite-root)))))))
          (when ir
            (handler-case
                (let* ((xib (xi2-parse (xf:emit-appkit ir)))
                       (manifest (xi2-parse (xf:emit-appkit ir :output :manifest)))
                       (findings (xi2-findings xib)))
                  (incf emitted)
                  (cond (findings (push (list id findings) bad))
                        ((not (equal (xi2-xib-names xib)
                                     (sort (copy-list (xi2-strings "/appkit-manifest/class/@name ! string()" manifest)) #'string<)))
                         (push (list id :names) bad))
                        ((not (xi2-manifest-valid-p manifest)) (push (list id :manifest-invalid) bad))))
              (error (e) (push (list id (princ-to-string e)) bad)))))))
    (list emitted (nreverse bad))))

(defun test-xquery-reader-xi2-appkit-emitter ()
  "XI2 (issue #17, 2026-10-19): the AppKit .xib emitter's first slice."
  (format t "~%--- XI2: the AppKit .xib emitter (issue #17) ---~%")
  ;; 1, 3, 4: each cell as written and nested in a group
  (loop for (label model body bindings classes unemitted) in +xi2-cells+
        do (xi2-run-cell "top-level" label model body bindings classes unemitted)
           (xi2-run-cell "nested" label model (xi2-group body) bindings classes unemitted))
  ;; 2: R1, the tree controller's child key
  (xi2-check "xi2 R1: the treeController's childrenKeyPath is the tree's one child key" '("outerChildren")
             (lambda () (xi2-strings "//treeController/string(@childrenKeyPath)"
                                     (xi2-parse (xi2-emit +xi2-lists-model+ (third (nth 2 +xi2-cells+)))))))
  ;; 2: R3, R6, R10, R18 by the document's shape
  (let ((xib (ignore-errors (xi2-parse (xi2-emit +xi2-cars-model+ (third (nth 1 +xi2-cells+)))))))
    (loop for (label expr) in
          '(("R3: toolsVersion and the plug-in's version are Xcode 27.1's, 25098"
             "/document/@toolsVersion = '25098' and //dependencies/plugIn[@identifier = 'com.apple.InterfaceBuilder.CocoaPlugin']/@version = '25098'")
            ("R6: dependencies carry the Xcode 8 format capability a view needs"
             "exists(//dependencies/capability[@name = 'documents saved in the Xcode 8 format'])")
            ("R6: File's Owner is the form's class, never NSObject"
             "//customObject[@id = '-2']/@customClass = 'Ix8Owner'")
            ("R6: every view has an autoresizingMask (no constraints are written)"
             "every $v in //(textField | popUpButton | scrollView | customView | tableCellView) satisfies exists($v/autoresizingMask)")
            ("R6: an editable cell is selectable; a text field's preferredMaxLayoutWidth is its width - 4"
             "every $c in //textFieldCell[@key = 'cell'][@editable = 'YES'] satisfies $c/@selectable = 'YES' and (every $t in //textField satisfies number($t/@preferredMaxLayoutWidth) = number($t/rect/@width) - 4)")
            ("R6: the scroll view's scroll amounts 17 and 10; its clip view inside a 1-point border"
             "every $s in //scrollView satisfies $s/@horizontalLineScroll = '17' and $s/@verticalPageScroll = '10' and $s/clipView/rect/@x = '1' and $s/clipView/rect/@y = '1'")
            ("R6: header cells truncatingTail and border; scrollers wantsLayer without hidden; no tableColumn width"
             "every $h in //tableHeaderCell satisfies ($h/@lineBreakMode = 'truncatingTail' and $h/@borderStyle = 'border') and (every $s in //scroller satisfies $s/@wantsLayer = 'YES' and not($s/@hidden)) and empty(//tableColumn/@width)")
            ("R10: a controller with objectClassName carries its classReference"
             "every $c in //*[@objectClassName] satisfies $c/classReference[@key = 'objectClass']/@className = $c/@objectClassName")
            ("R18: the clip view's mask is the editor's, widthSizable heightSizable"
             "every $c in //clipView satisfies $c/autoresizingMask/@widthSizable = 'YES' and $c/autoresizingMask/@heightSizable = 'YES'")
            ("R2, R13: the back-reference to the form is File's Owner's runtime attribute, the IR's source hash"
             "//customObject[@id = '-2']/userDefinedRuntimeAttributes/userDefinedRuntimeAttribute[@keyPath = 'xformsSourceHash']/starts-with(@value, 'xfc-poly31x2:')")
            ("ids: every IB id is unique and in IB's form"
             "let $ids := //@id[not(starts-with(., '-'))] return count($ids) = count(distinct-values($ids)) and (every $i in $ids satisfies matches($i, '^[0-9A-Za-z]{3}-[0-9A-Za-z]{2}-[0-9A-Za-z]{3}$'))"))
          do (let ((expr expr))
               (xi2-check (format nil "xi2 ~a" label) "true"
                          (lambda () (princ-to-string (first (xi2-strings (format nil "if (~a) then 'true' else 'false'" expr) xib))))))))
  ;; 2: R12, a dependent key from the static graph
  (xi2-check "xi2 R12: a calculate edge between two controls' binds is the manifest's dependent key" '("totalOut by priceIn")
             (lambda () (xi2-strings "//affects/concat(@key, ' by ', @by)"
                                     (xi2-parse (nth-value 1 (xi2-emit +xi2-misc-model+ "<xf:input id='priceIn' bind='price'/><xf:output id='totalOut' bind='total'/>"))))))
  ;; 2: the check is live — each rule found on a .xib broken one rule at a time
  (loop for (label model body from to expected) in
        `(("R1: a treeController without childrenKeyPath" ,+xi2-lists-model+ ,(third (nth 2 +xi2-cells+))
           " childrenKeyPath=\"[^\"]*\"" "" ("R1-children-key-path"))
          ("R2: an attribute in another namespace" ,+xi2-car-model+ ,(third (nth 0 +xi2-cells+))
           "<objectController " "<objectController xmlns:x=\"urn:intel-x8-foreign\" x:lens=\"xml-text\" " ("R2-foreign-attribute"))
          ("R3: another toolsVersion" ,+xi2-car-model+ ,(third (nth 0 +xi2-cells+))
           "toolsVersion=\"25098\"" "toolsVersion=\"1\"" ("R3-tools-version"))
          ("R4: a tableHeaderCell with an id" ,+xi2-cars-model+ ,(third (nth 1 +xi2-cells+))
           "<tableHeaderCell " "<tableHeaderCell id=\"hdr-00-001\" " ("R4-header-cell-id"))
          ("R5: a tableColumn without a dataCell" ,+xi2-cars-model+ ,(third (nth 1 +xi2-cells+))
           "(?s)<textFieldCell key=\"dataCell\".*?</textFieldCell>" "" ("R5-data-cell")))
        do (let ((model model) (body body) (from from) (to to))
             (xi2-check (format nil "xi2 emitter-rules.sch is live: ~a is found" label) expected
                        (lambda () (xi2-mutated-findings model body from to)))))
  ;; the names' one owner refuses a collision rather than write it
  (xi2-check "xi2 two IR keys that spell one KVC key halt on xfc:appkit-exception" t
             (lambda () (handler-case (progn (xi2-emit +xi2-misc-model+ "<xf:input id='a-b' ref='d:a'/><xf:input id='a_b' ref='d:p'/>") nil)
                          (error (e) (and (search "appkit-exception" (princ-to-string e))
                                          (search "serves the key aB twice" (princ-to-string e)) t)))))
  ;; the default prefix: from the source hash, so a changed form registers new classes
  (xi2-check "xi2 the default class prefix is XForm and the source hash's first number" '(t t)
             (lambda () (multiple-value-bind (xib manifest ir) (xi2-emit +xi2-car-model+ (third (nth 0 +xi2-cells+)) :prefix nil)
                          (declare (ignore manifest))
                          (let ((h (first (xi2-strings "substring-before(substring-after(/compiled-form/@source-hash, ':'), '-')" ir))))
                            (list (string= (first (xi2-strings "//customObject[@id = '-2']/string(@customClass)" (xi2-parse xib)))
                                           (format nil "XForm~aOwner" h))
                                  (and (= (length h) 10) (every #'digit-char-p h) t))))))
  ;; 4: the whole Q5 catalogue, when its optional corpus is cached
  (xf5-runner)
  ;; skipped, named and counted, where it is not cached (intel-gh H1, 2026-10-22)
  (let* ((absent (unless (xf2-corpus-p) +xf2-corpus-facility+))
         (sweep (unless absent
                  (handler-case (xi2-catalogue-sweep) (error (e) (list 0 (list (list :sweep (princ-to-string e)))))))))
    (host-check absent "xi2 the Q5 catalogue: every form that compiles emits, with no finding, its names its manifest's, its manifest valid"
                nil (lambda () (second sweep)))
    (host-check absent "xi2 the Q5 catalogue: the sweep emitted the 205 forms that compile (measured 2026-10-19)" 205
                (lambda () (first sweep)))))
