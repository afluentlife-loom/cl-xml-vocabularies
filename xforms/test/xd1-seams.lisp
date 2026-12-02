;;;; xforms/test/xd1-seams.lisp — XD1 (2026-10-17): the two seams X4e's
;;;; decisions go into. xfc:lens (xforms/xsl/lens.xsl) names every bind's
;;;; ValueLens, xml-text until the choice is decided; xfc:hints
;;;; (xforms/xsl/hints.xsl) writes a UI element's presentation hints from
;;;; XForms 1.1's own appearance and inputmode only, with no layer. Pins:
;;;; each seam's output on forms written inline from XForms 1.1 §8.1.5,
;;;; §8.1.8 – §8.1.10, §9 and Appendix E.5; each seam the only door (no other
;;;; module writes @lens or a presentation hint, or reads the attributes);
;;;; the grammar's values; and the seams honoured by the IR when they change
;;;; (a compiler copy whose xfc:lens answers otherwise).

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +xd1-lens-cells+
  '(("XForms 1.1 §6.1.2 a bind with a MIP"
     "<xf:model><xf:instance><my:person-name><my:first-name>Roland</my:first-name><my:last-name/></my:person-name></xf:instance><xf:bind nodeset='/my:person-name/my:first-name' readonly='true()'/></xf:model>"
     ("first-name xml-text"))
    ("a bind with a type and one with a calculate"
     "<xf:model><xf:instance><my:r><my:x>1</my:x><my:y/></my:r></xf:instance><xf:bind nodeset='my:x' type='xsd:integer'/><xf:bind nodeset='my:y' calculate='../my:x + 1'/></xf:model>"
     ("x xml-text" "y xml-text"))
    ;; the nested twin: XForms 1.1 §7.2, a nested bind's context its parent's
    ("nested binds, and a bind with an id"
     "<xf:model><xf:instance><my:r><my:a><my:b/></my:a></my:r></xf:instance><xf:bind nodeset='my:a' id='outer'><xf:bind nodeset='my:b'/></xf:bind></xf:model>"
     ("outer xml-text" "b xml-text"))
    ("two models, a bind in each"
     "<xf:model id='m1'><xf:instance><my:r><my:p/></my:r></xf:instance><xf:bind nodeset='my:p'/></xf:model><xf:model id='m2'><xf:instance><my:s><my:q/></my:s></xf:instance><xf:bind nodeset='my:q' required='true()'/></xf:model>"
     ("p xml-text" "q xml-text")))
  "XD1: (LABEL MODELS EXPECTED) — each bind's KEY and lens. Until the choice
   is made (the design note's §5.3: \"chosen per bind by the compiler\", from
   what it does not say), every bind's lens is xml-text.")

(defun xd1-lenses (models &key (compile #'xf:compile-form))
  "MODELS compiled by COMPILE: each bind's \"KEY LENS\", or (:ERROR …)."
  (handler-case
      (xc-xpath-strings "//bind ! concat(@key, ' ', (@lens, '(none)')[1])"
                        (funcall compile (xl4-form models :ns +xc-my+)))
    (error (e) (list :error (princ-to-string e)))))

(defparameter +xd1-model+
  "<xf:model><xf:instance><my:d><my:name/><my:nameKana/><my:given/><my:givenKana/><my:email/><my:phone/><my:comments/><my:flavors/><my:x/><my:items><my:i/></my:items></my:d></xf:instance></xf:model>"
  "XD1's model: the nodes the hint cells bind to.")

(defparameter +xd1-hint-cells+
  `(;; XForms 1.1 §8.1.10 The select Element: "A graphical browser might
    ;; render form control select as any of the following: appearance="full"
    ;; appearance="compact" appearance="minimal""
    ("XForms 1.1 §8.1.10 select, its three appearances" ,+xd1-model+
     "<xf:select ref='my:flavors' appearance='full'><xf:label>Flavors</xf:label><xf:item><xf:label>Vanilla</xf:label><xf:value>v</xf:value></xf:item></xf:select><xf:select ref='my:flavors' appearance='compact'><xf:label>Flavors</xf:label><xf:item><xf:label>Vanilla</xf:label><xf:value>v</xf:value></xf:item></xf:select><xf:select ref='my:flavors' appearance='minimal'><xf:label>Flavors</xf:label><xf:item><xf:label>Vanilla</xf:label><xf:value>v</xf:value></xf:item></xf:select>"
     ,(loop for v in '("full" "compact" "minimal") for k in '("flavors" "flavors-2" "flavors-3")
            append (list (format nil "control kind=select key=~a model=model-1 ref=my:flavors incremental=true selection=closed | instance-1#/my:d/my:flavors" k)
                         (format nil ">presentation layer=effects property=appearance value=~a" v)
                         ">label text=Flavors" ">item" ">>label text=Vanilla" ">>value text=v")))
    ;; XForms 1.1 Appendix E.5 Examples, "a form for user input in Japanese":
    ;; the inputmode as written, white space normalized; the submit has none
    ("XForms 1.1 Appendix E.5 inputmode, a form in Japanese" ,+xd1-model+
     "<xf:input ref='my:name' inputmode='kanji'><xf:label>Family name:</xf:label></xf:input><xf:input ref='my:nameKana' inputmode='katakana'><xf:label>Family name in kana:</xf:label></xf:input><xf:input ref='my:given' inputmode='kanji'><xf:label>Given name:</xf:label></xf:input><xf:input ref='my:givenKana' inputmode='katakana'><xf:label>Given name in kana:</xf:label></xf:input><xf:input ref='my:email' inputmode='latin lowerCase'><xf:label>Email:</xf:label></xf:input><xf:input ref='my:phone' inputmode='latin digits'><xf:label>Telephone:</xf:label></xf:input><xf:textarea ref='my:comments' inputmode='user predictOn'><xf:label>Comments:</xf:label></xf:textarea><xf:submit submission='sendit'><xf:label>Send It</xf:label></xf:submit>"
     ,(append
       (loop for (k mode label) in '(("name" "kanji" "Family name:") ("nameKana" "katakana" "Family name in kana:")
                                     ("given" "kanji" "Given name:") ("givenKana" "katakana" "Given name in kana:")
                                     ("email" "latin lowerCase" "Email:") ("phone" "latin digits" "Telephone:"))
             append (list (format nil "control kind=input key=~a model=model-1 ref=my:~a incremental=false | instance-1#/my:d/my:~a" k k k)
                          (format nil ">presentation layer=effects property=input-mode value=~a" mode)
                          (format nil ">label text=~a" label)))
       '("control kind=textarea key=comments model=model-1 ref=my:comments incremental=false | instance-1#/my:d/my:comments"
         ">presentation layer=effects property=input-mode value=user predictOn"
         ">label text=Comments:"
         "control kind=submit key=submit submission=sendit"
         ">label text=Send It")))
    ;; XForms 1.1 Appendix E.1: "a white space separated list of tokens";
    ;; inputmode is defined on input, secret and textarea only (XForms 1.1
    ;; §8.1.2 – §8.1.4), so a select1's is no hint; an empty one is none
    ("XForms 1.1 Appendix E.1 inputmode: white space, carriers, empty" ,+xd1-model+
     "<xf:secret ref='my:x' inputmode='  latin
       digits '/><xf:select1 ref='my:x' inputmode='latin'><xf:item><xf:label>a</xf:label><xf:value>a</xf:value></xf:item></xf:select1><xf:input ref='my:x' inputmode='  '/>"
     ("control kind=secret key=x model=model-1 ref=my:x incremental=false | instance-1#/my:d/my:x"
      ">presentation layer=effects property=input-mode value=latin digits"
      "control kind=select1 key=x-2 model=model-1 ref=my:x incremental=true selection=closed | instance-1#/my:d/my:x"
      ">item" ">>label text=a" ">>value text=a"
      "control kind=input key=x-3 model=model-1 ref=my:x incremental=false | instance-1#/my:d/my:x"))
    ;; XForms 1.1 §8.1.8 / §8.1.9: trigger's and submit's "Suggested
    ;; renditions for the pre-defined values"; and both hints on one input
    ("XForms 1.1 §8.1.8 trigger and §8.1.9 submit appearance; both hints on one input" ,+xd1-model+
     "<xf:trigger appearance='minimal'><xf:label>Go</xf:label></xf:trigger><xf:submit submission='s' appearance=' compact '><xf:label>Send</xf:label></xf:submit><xf:input ref='my:x' appearance='full' inputmode='digits'/>"
     ("control kind=trigger key=trigger"
      ">presentation layer=effects property=appearance value=minimal"
      ">label text=Go"
      "control kind=submit key=submit submission=s"
      ">presentation layer=effects property=appearance value=compact"
      ">label text=Send"
      "control kind=input key=x model=model-1 ref=my:x incremental=false | instance-1#/my:d/my:x"
      ">presentation layer=effects property=appearance value=full"
      ">presentation layer=effects property=input-mode value=digits"))
    ;; XForms 1.1 §8.1 UI Common: appearance ("full"|"compact"|"minimal" |
    ;; QNameButNotNCName); a QName by the element's in-scope namespaces, as
    ;; an EQName; an undeclared prefix or another NCName is no appearance
    ("XForms 1.1 §8.1 appearance QNameButNotNCName, and values that are none" ,+xd1-model+
     "<xf:range ref='my:x' xmlns:ext='urn:intel-xd-appearance' appearance='ext:dial'/><xf:range ref='my:x' appearance='nope:dial'/><xf:range ref='my:x' appearance='large'/>"
     ("control kind=range key=x model=model-1 ref=my:x incremental=false | instance-1#/my:d/my:x"
      ">presentation layer=effects property=appearance value=Q{urn:intel-xd-appearance}dial"
      "control kind=range key=x-2 model=model-1 ref=my:x incremental=false | instance-1#/my:d/my:x"
      "control kind=range key=x-3 model=model-1 ref=my:x incremental=false | instance-1#/my:d/my:x"))
    ;; XForms 1.1 §9.1.1, §9.2.1, §9.3.1: group, switch and repeat carry UI
    ;; Common; case (Common only, XForms 1.1 §9.2.2) and itemset (XForms 1.1
    ;; §9.3.6) do not. Top level here, nested below.
    ("XForms 1.1 §9 containers' appearance, top level" ,+xd1-model+
     "<xf:group appearance='full'/><xf:switch appearance='compact'><xf:case id='c' appearance='full'/></xf:switch><xf:repeat nodeset='my:items/my:i' appearance='minimal'/><xf:select1 ref='my:x'><xf:itemset nodeset='../my:items/my:i' appearance='full'><xf:label ref='.'/><xf:value ref='.'/></xf:itemset></xf:select1>"
     ("group key=group"
      ">presentation layer=effects property=appearance value=full"
      "switch key=switch"
      ">presentation layer=effects property=appearance value=compact"
      ">case key=c id=c selected=true"
      "repeat key=i model=model-1 ref=my:items/my:i startindex=1 | instance-1#/my:d/my:items/my:i"
      ">presentation layer=effects property=appearance value=minimal"
      ">template for=i"
      "control kind=select1 key=x model=model-1 ref=my:x incremental=true selection=closed | instance-1#/my:d/my:x"
      ">itemset key=i-2 model=model-1 ref=../my:items/my:i context=x | instance-1#/my:d/my:items/my:i"
      ">>template for=i-2"
      ">>>label model=model-1 ref=. context=i-2 | instance-1#/my:d/my:items/my:i"
      ">>>value model=model-1 ref=. context=i-2 | instance-1#/my:d/my:items/my:i"))
    ;; the nested twins: the same elements one and two levels down
    ("XForms 1.1 §9 containers' and controls' appearance, nested" ,+xd1-model+
     "<xf:group><xf:group appearance='full'><xf:input ref='my:x' appearance='minimal' inputmode='latin'/></xf:group><xf:repeat nodeset='my:items/my:i' appearance='compact'><xf:output ref='.' appearance='full'/></xf:repeat></xf:group>"
     ("group key=group"
      ">group key=group-2"
      ">>presentation layer=effects property=appearance value=full"
      ">>control kind=input key=x model=model-1 ref=my:x incremental=false | instance-1#/my:d/my:x"
      ">>>presentation layer=effects property=appearance value=minimal"
      ">>>presentation layer=effects property=input-mode value=latin"
      ">repeat key=i model=model-1 ref=my:items/my:i startindex=1 | instance-1#/my:d/my:items/my:i"
      ">>presentation layer=effects property=appearance value=compact"
      ">>template for=i"
      ">>>control kind=output key=output model=model-1 ref=. context=i | instance-1#/my:d/my:items/my:i"
      ">>>>presentation layer=effects property=appearance value=full")))
  "XD1: (LABEL MODEL BODY EXPECTED) for X4-CHECK-CELLS — the UI with its
   presentation hints, written by hand from the XForms 1.1 sections named;
   each hint's layer is declared effects (XE2, 2026-10-17).")

(defun xd1-stylesheet (file)
  "The compiler module FILE (a name in xforms/xsl/), parsed."
  (nav:parse-xml (coerce (uiop:read-file-string (merge-pathnames file (xf:compiler-stylesheet-path)))
                         '(simple-array character (*)))))

(defun xd1-door-writes (doc)
  "The seams' guard over one stylesheet DOC: (LENS-WRITERS HINT-WRITERS
   READERS) — every literal @lens or xsl:attribute named lens, as
   ELEMENT=VALUE; every presentation element written outside xfc:hints; every
   attribute or text naming @appearance or @inputmode outside hints.xsl's
   functions."
  (flet ((q (x) (handler-case (xc-xpath-strings x doc) (error (e) (list :error (princ-to-string e))))))
    (list (q "(//*[namespace-uri() ne 'http://www.w3.org/1999/XSL/Transform']/@lens ! concat(local-name(..), '=', .),
               //Q{http://www.w3.org/1999/XSL/Transform}attribute[@name = 'lens'] ! 'xsl:attribute=lens')")
          (q "//(*[local-name() eq 'presentation' and namespace-uri() eq ''] | Q{http://www.w3.org/1999/XSL/Transform}element[@name = 'presentation'])
                [not(ancestor::Q{http://www.w3.org/1999/XSL/Transform}function[@name = 'xfc:hints'])] ! name()")
          (q "//(@* | text())[contains(., '@appearance') or contains(., '@inputmode')]
                [not(ancestor::Q{http://www.w3.org/1999/XSL/Transform}function[@name = ('xfc:hints', 'xfc:appearance-value')])] ! string()"))))

(defparameter +xd1-grammar-cells+
  '(("lens=cl-string" "lens=\"xml-text\"" "lens=\"cl-string\"" t)
    ("lens=cl-symbol" "lens=\"xml-text\"" "lens=\"cl-symbol\"" t)
    ("lens=json, not one of the three" "lens=\"xml-text\"" "lens=\"json\"" nil)
    ("a bind with no lens" " lens=\"xml-text\"" "" nil)
    ("an appearance EQName" "value=\"full\"" "value=\"Q{urn:intel-xd-appearance}dial\"" t)
    ("an appearance that is none of the four shapes" "value=\"full\"" "value=\"large\"" nil)
    ("a property other than the two" "property=\"appearance\"" "property=\"color\"" nil)
    ;; XE2 (2026-10-17): the rule is defined, every hint carries
    ;; layer="effects"; a layer other than that is what stays invalid
    ("a layer other than effects" "layer=\"effects\" property=\"appearance\"" "layer=\"truth\" property=\"appearance\"" nil)
    ("an input-mode of white space only" "value=\"latin digits\"" "value=\" \"" nil))
  "XD1: (LABEL OLD NEW VALID-P) — compiled-form.rnc on XD1's grammar form's IR
   with OLD replaced by NEW once: the grammar's lens values, and the
   presentation element's two properties and their values.")

(defparameter +xd1-grammar-form+
  '("<xf:model><xf:instance><my:r><my:x/></my:r></xf:instance><xf:bind nodeset='my:x' readonly='true()'/></xf:model>"
    "<xf:input ref='my:x' appearance='full' inputmode='latin digits'/>")
  "XD1: (MODEL BODY) — a bind, and a control with both hints.")

(defun xd1-grammar-cell (old new)
  "Is XD1's grammar form's IR, OLD replaced by NEW (which must occur once),
   valid? T, NIL or (:ERROR …)."
  (handler-case
      (let* ((text (xf:compile-form-to-string (xl4-form (first +xd1-grammar-form+) :ns +xc-my+
                                                        :body (second +xd1-grammar-form+))))
             (at (search old text)))
        (if (or (null at) (search old text :start2 (1+ at)))
            (list :error (format nil "~s does not occur exactly once" old))
            (xl4-ir-valid-p (concatenate 'string (subseq text 0 at) new (subseq text (+ at (length old)))))))
    (error (e) (list :error (princ-to-string e)))))

(defun test-xquery-reader-xd1-seams ()
  "XD1 (2026-10-17): xfc:lens and xfc:hints, the seams X4e's two decisions
   go into — their outputs, each the only door, the grammar's values, and
   the IR following a changed seam."
  (format t "~%--- XD1: the lens and presentation-hints seams ---~%")
  ;; the lens seam
  (loop for (label models expected) in +xd1-lens-cells+
        do (check (format nil "xd1 lens: ~a" label) expected (xd1-lenses models) :test #'equal))
  ;; the hints seam
  (x4-check-cells "xd1 hints:" +xd1-hint-cells+)
  ;; each the only door
  (dolist (file (directory (merge-pathnames "*.xsl" (make-pathname :name nil :type nil
                                                                     :defaults (xf:compiler-stylesheet-path)))))
    (let* ((name (file-namestring file))
           (got (handler-case (xd1-door-writes (xd1-stylesheet name))
                  (error (e) (list :error (princ-to-string e))))))
      (check (format nil "xd1 the lens door's guard: ~a writes @lens ~a" name
                     (if (string= name "normalize.xsl") "only as xfc:lens's answer" "nowhere"))
             (if (string= name "normalize.xsl") '("bind={xfc:lens(.)}") nil)
             (first got) :test #'equal)
      (check (format nil "xd1 the hints door's guard: ~a writes presentation only in xfc:hints" name)
             nil (second got) :test #'equal)
      (check (format nil "xd1 the hints door's guard: ~a reads appearance / inputmode only in hints.xsl" name)
             nil (third got) :test #'equal)))
  (check "xd1 the hints door: xfc:hints writes the presentation hints (hints.xsl)" t
         (handler-case
             (plusp (length (xc-xpath-strings
                             "//Q{http://www.w3.org/1999/XSL/Transform}function[@name = 'xfc:hints']//*[local-name() eq 'presentation'] ! name()"
                             (xd1-stylesheet "hints.xsl"))))
           (error (e) (list :error (princ-to-string e)))))
  ;; the grammar
  (loop for (label old new valid) in +xd1-grammar-cells+
        do (check (format nil "xd1 grammar: ~a is ~:[invalid~;valid~]" label valid)
                  valid (xd1-grammar-cell old new) :test #'equal))
  ;; the IR follows the seam: a compiler whose xfc:lens answers cl-symbol
  (check "xd1 a changed xfc:lens is every bind's lens" '("x cl-symbol" "y cl-symbol")
         (handler-case
             (x4d-with-compiler-copy
              (lambda (name text)
                (if (string= name "lens.xsl")
                    (cl-ppcre:regex-replace "select=\"'xml-text'\"" text "select=\"'cl-symbol'\"")
                    text))
              (lambda ()
                (xd1-lenses (second (second +xd1-lens-cells+)))))
           (error (e) (list :error (princ-to-string e))))
         :test #'equal))
