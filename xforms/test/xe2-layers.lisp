;;;; xforms/test/xe2-layers.lisp — XE2 (2026-10-17): the three-layer rule.
;;;; David's decision of 2026-10-17: truth (the model), declared effects
;;;; (target-neutral presentation structure: the IR's hints, and only they),
;;;; substrate (a target's look and feel, per target, never in the IR) —
;;;; "preserving the inner core would preserve business decisions that have
;;;; become relied on while being able to update your presentation layers".
;;;; Pins: every IR hint carries layer="effects" (xfc:hint-layer, hints.xsl)
;;;; and the grammar admits no other; no target-specific property, attribute
;;;; or value reaches the IR, and no compiler module writes or reads one; the
;;;; substrate seam — xforms/xsl/substrate.rnc, the html example and its
;;;; override valid, every key they name a key of the example's IR, every
;;;; effect they name one it declares, a substrate that would carry truth or
;;;; a declared effect invalid, and the compiler never reading a substrate;
;;;; and the overrides per layer — a declared effect changed in the form
;;;; moves no truth, a substrate changed moves no IR.

(in-package #:cl-xml-vocabularies-xforms/test)

(defun xe2-ir (models body)
  "MODELS and BODY (my: bound to +XE-MY+) compiled: the IR document, or (:ERROR …)."
  (handler-case (xf:compile-form (xe1-form models :body body))
    (error (e) (list :error (princ-to-string e)))))

(defun xe2-layers (model body)
  "The XD1-shaped cell MODEL / BODY compiled: (HINTS LAYERS), the number of
   presentation hints and their distinct layers, or (:ERROR …)."
  (handler-case
      (let ((ir (xf:compile-form (xl4-form model :ns +xc-my+ :body body))))
        (list (parse-integer (first (xc-xpath-strings "string(count(//presentation))" ir)))
              (xc-xpath-strings "distinct-values(//presentation/string(@layer))" ir)))
    (error (e) (list :error (princ-to-string e)))))

(defparameter +xe2-target-specific-names+
  '("class" "style" "x" "y" "width" "height" "left" "top" "frame" "geometry" "color" "colour"
    "background" "font" "font-family" "font-size" "font-weight" "css" "selector" "theme")
  "XE2: attribute names that would be a target's look and feel — geometry,
   colour, font, a CSS hook — none of which the IR may carry.")

(defparameter +xe2-target-specific-value+
  "\\d(px|pt|em|rem|vh|vw)([^a-z]|$)|#[0-9a-fA-F]{3}|rgba?\\(|[a-z-]+\\s*:\\s*[^/:;]+;"
  "XE2: an XPath regex for a value that is a length, a colour or a CSS
   declaration.")

(defun xe2-target-specific (ir)
  "Every attribute of the IR document IR whose name or value is
   target-specific, as NAME=VALUE."
  (handler-case
      (xc-xpath-strings
       (format nil "//@*[local-name() = (~{'~a'~^, ~}) or matches(., '~a')] ! concat(local-name(), '=', .)"
               +xe2-target-specific-names+ +xe2-target-specific-value+)
       ir)
    (error (e) (list :error (princ-to-string e)))))

(defparameter +xe2-substrate-hooks-cells+
  `(("class and style on a control, its label and a host element (XForms 1.1 §3.2.1's class), top level"
     "<xf:model><xf:instance><my:r><my:x/></my:r></xf:instance></xf:model>"
     "<h:div class='panel' style='width:20em'><xf:input ref='my:x' class='big wide' style='color:red; font-size:12pt' appearance='full'><xf:label class='l'>X</xf:label></xf:input></h:div>")
    ("class and style on a group, a repeat, a select1's item and an output, nested"
     "<xf:model><xf:instance><my:r><my:x/><my:i/><my:i/></my:r></xf:instance></xf:model>"
     "<xf:group class='g' style='margin:1em;'><xf:group><xf:repeat nodeset='my:i' class='rows' style='height:40px;'><xf:output ref='.' class='cell' style='background:#fff;'/></xf:repeat><xf:select1 ref='my:x' appearance='minimal' style='font-family:serif;'><xf:item class='opt'><xf:label>a</xf:label><xf:value>a</xf:value></xf:item></xf:select1></xf:group></xf:group>"))
  "XE2: (LABEL MODEL BODY) — a host language's styling hooks on XForms and
   host elements: substrate, so none reaches the IR, and truth does not move
   for them.")

(defparameter +xe2-grammar-cells+
  '(("layer=truth" "layer=\"effects\" property=\"input-mode\"" "layer=\"truth\" property=\"input-mode\"" nil)
    ("layer=substrate" "layer=\"effects\" property=\"input-mode\"" "layer=\"substrate\" property=\"input-mode\"" nil)
    ("a hint with no layer" "layer=\"effects\" property=\"input-mode\"" "property=\"input-mode\"" nil)
    ("property=color" "property=\"appearance\"" "property=\"color\"" nil)
    ("property=font-size" "property=\"appearance\"" "property=\"font-size\"" nil)
    ("property=width" "property=\"appearance\"" "property=\"width\"" nil)
    ("a style attribute on a control" "<control key=\"x\"" "<control style=\"color:red\" key=\"x\"" nil)
    ("a class attribute on a control" "<control key=\"x\"" "<control class=\"big\" key=\"x\"" nil))
  "XE2: (LABEL OLD NEW VALID-P) on XD1's grammar form (XD1-GRAMMAR-CELL): the
   IR's only layer, and no target-specific property or attribute.")

(defun xe2-xsl-target-specific (doc)
  "The stylesheet DOC's writes and reads of a target-specific attribute: every
   literal result attribute or xsl:attribute so named, and every text or
   attribute naming @class or @style."
  (handler-case
      (xc-xpath-strings
       (format nil "(//*[namespace-uri() ne 'http://www.w3.org/1999/XSL/Transform']/@*[local-name() = (~{'~a'~^, ~})] ! concat(local-name(..), '/@', local-name()),
                     //Q{http://www.w3.org/1999/XSL/Transform}attribute[@name = (~:*~{'~a'~^, ~})] ! concat('xsl:attribute=', @name),
                     //(@* | text())[matches(., '@(class|style)([^\\w-]|$)')] ! string())"
               +xe2-target-specific-names+)
       doc)
    (error (e) (list :error (princ-to-string e)))))

;;; the substrate seam

(defun xe2-substrate-path (name)
  "The substrate example NAME, in xforms/substrate/."
  (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" (format nil "substrate/~a" name)))

(defun xe2-substrate-grammar-path ()
  "The substrate document's grammar, xforms/xsl/substrate.rnc, beside the IR's."
  (merge-pathnames "substrate.rnc" (xf:compiled-form-grammar-path)))

(defun xe2-parse (text)
  "TEXT parsed."
  (nav:parse-xml (coerce text '(simple-array character (*)))))

(defun xe2-substrate-valid-p (text)
  "Is TEXT valid against substrate.rnc? T, NIL, or (:ERROR …)."
  (handler-case
      (let ((grammar (cl-xml-vocabularies/relaxng::compile-compact
                      (uiop:read-file-string (xe2-substrate-grammar-path)))))
        (and (cl-xml-vocabularies/relaxng:validate grammar (nav:document-element (xe2-parse text))) t))
    (error (e) (list :error (princ-to-string e)))))

(defun xe2-example-ir ()
  "The substrate example's form, html-form.xhtml, compiled."
  (xf:compile-form (xe2-parse (uiop:read-file-string (xe2-substrate-path "html-form.xhtml")))))

(defun xe2-unresolved (substrate ir)
  "SUBSTRATE's references the IR does not answer: (KEYS EFFECTS) — every
   rule/@key that is no IR element's key, every property=value no IR hint
   declares."
  (handler-case
      (let ((keys (xc-xpath-strings "//@key ! string()" ir))
            (effects (xc-xpath-strings "//presentation ! concat(@property, '=', @value)" ir)))
        (list (set-difference (xc-xpath-strings "//rule/@key ! string()" substrate) keys :test #'string=)
              (set-difference (xc-xpath-strings "//rule[@property] ! concat(@property, '=', @value)" substrate)
                              effects :test #'string=)))
    (error (e) (list :error (princ-to-string e)))))

(defparameter +xe2-substrate-cells+
  '(("the html example's skeleton" "<substrate target=\"html\"><rule key=\"name\"><declare name=\"width\" value=\"20em\"/></rule></substrate>" t)
    ("a theme alone" "<substrate target=\"appkit\"><theme href=\"forms.car\"/></substrate>" t)
    ("kind, effect and state together" "<substrate target=\"swiftui\"><rule kind=\"select1\" property=\"appearance\" value=\"full\" state=\"invalid\"><declare name=\"tint\" value=\"red\"/></rule></substrate>" t)
    ("an override extending a base" "<substrate target=\"html\" extends=\"html.xml\"><rule state=\"required\"><declare name=\"font-weight\" value=\"normal\"/></rule></substrate>" t)
    ;; truth: a substrate cannot bind, compute, constrain or write
    ("a rule binding a node (ref)" "<substrate target=\"html\"><rule key=\"name\" ref=\"name\"><declare name=\"width\" value=\"1em\"/></rule></substrate>" nil)
    ("a rule carrying a MIP (readonly)" "<substrate target=\"html\"><rule key=\"name\" readonly=\"true()\"><declare name=\"width\" value=\"1em\"/></rule></substrate>" nil)
    ("a rule carrying a calculate" "<substrate target=\"html\"><rule key=\"name\" calculate=\"1\"><declare name=\"width\" value=\"1em\"/></rule></substrate>" nil)
    ("a bind in a substrate" "<substrate target=\"html\"><bind nodeset=\"name\" required=\"false()\"/></substrate>" nil)
    ("an action in a rule" "<substrate target=\"html\"><rule key=\"name\"><declare name=\"width\" value=\"1em\"/><setvalue ref=\"name\">x</setvalue></rule></substrate>" nil)
    ;; declared effects: a substrate names them, it cannot declare or change one
    ("a presentation hint in a substrate" "<substrate target=\"html\"><presentation layer=\"effects\" property=\"appearance\" value=\"full\"/></substrate>" nil)
    ("a rule setting a layer" "<substrate target=\"html\"><rule property=\"appearance\" value=\"full\" layer=\"effects\"><declare name=\"gap\" value=\"1em\"/></rule></substrate>" nil)
    ;; the selector and the declarations
    ("a rule naming nothing" "<substrate target=\"html\"><rule><declare name=\"width\" value=\"1em\"/></rule></substrate>" nil)
    ("a rule declaring nothing" "<substrate target=\"html\"><rule key=\"name\"/></substrate>" nil)
    ("a key and a kind together" "<substrate target=\"html\"><rule key=\"name\" kind=\"input\"><declare name=\"width\" value=\"1em\"/></rule></substrate>" nil)
    ("a state the model does not decide" "<substrate target=\"html\"><rule state=\"hover\"><declare name=\"width\" value=\"1em\"/></rule></substrate>" nil)
    ("a target that is not one" "<substrate target=\"css\"><theme href=\"a.css\"/></substrate>" nil))
  "XE2: (LABEL SUBSTRATE VALID-P) — substrate.rnc's shape, written from its
   rule: it names the IR and styles it, never carrying truth or a declared
   effect.")

(defun xe2-ir-text-without (text &rest patterns)
  "TEXT, an IR's, with every match of each regex in PATTERNS removed."
  (reduce (lambda (s p) (cl-ppcre:regex-replace-all p s "")) patterns :initial-value text))

(defun xe2-truth-unmoved (form-a form-b)
  "FORM-A and FORM-B compiled: (SAME-WITHOUT-EFFECTS-P EFFECTS-A EFFECTS-B) —
   the two IR texts equal once the source hash and every presentation hint are
   removed, and each one's hints as PROPERTY=VALUE; or (:ERROR …)."
  (handler-case
      (let ((a (xf:compile-form-to-string form-a))
            (b (xf:compile-form-to-string form-b))
            (strip '(" source-hash=\"[^\"]*\"" "<presentation [^>]*/>")))
        (list (string= (apply #'xe2-ir-text-without a strip) (apply #'xe2-ir-text-without b strip))
              (xc-xpath-strings "//presentation ! concat(@property, '=', @value)" (xe2-parse a))
              (xc-xpath-strings "//presentation ! concat(@property, '=', @value)" (xe2-parse b))))
    (error (e) (list :error (princ-to-string e)))))

(defun xe2-example-text (edit)
  "html-form.xhtml's text, with EDIT (a function of the text) applied, parsed."
  (xe2-parse (funcall edit (uiop:read-file-string (xe2-substrate-path "html-form.xhtml")))))

(defun test-xquery-reader-xe2-layers ()
  "XE2 (2026-10-17): the three-layer rule — hints in declared effects alone, no
   substrate in the IR, the substrate seam, and an override per layer."
  (format t "~%--- XE2: the three layers — truth, declared effects, substrate ---~%")
  ;; every IR hint is a declared effect: XD1's hint cells, top level and nested
  (loop for (label model body) in +xd1-hint-cells+
        for got = (xe2-layers model body)
        do (check (format nil "xe2 layer: ~a — every hint layer=effects" label) t
                  (and (integerp (first got)) (plusp (first got)) (equal (second got) '("effects")))))
  (loop for (label old new valid) in +xe2-grammar-cells+
        do (check (format nil "xe2 grammar: ~a is ~:[invalid~;valid~]" label valid)
                  valid (xd1-grammar-cell old new) :test #'equal))
  ;; no substrate in the IR: the hooks dropped, truth unmoved by them
  (loop for (label model body) in +xe2-substrate-hooks-cells+
        for ir = (xe2-ir model body)
        do (check (format nil "xe2 no substrate in the IR: ~a" label) nil
                  (if (consp ir) ir (xe2-target-specific ir)) :test #'equal)
           (check (format nil "xe2 truth unmoved by substrate hooks: ~a" label) t
                  (let ((r (xe2-truth-unmoved
                            (xe1-form model :body body)
                            (xe1-form model :body (cl-ppcre:regex-replace-all " (class|style)='[^']*'" body "")))))
                    (and (eq (first r) t) (equal (second r) (third r))))))
  (dolist (file (directory (merge-pathnames "*.xsl" (make-pathname :name nil :type nil
                                                                     :defaults (xf:compiler-stylesheet-path)))))
    (let ((name (file-namestring file)))
      (check (format nil "xe2 no compiler module writes or reads a target-specific attribute: ~a" name)
             nil (xe2-xsl-target-specific (xd1-stylesheet name)) :test #'equal)
      (check (format nil "xe2 no compiler module names a substrate: ~a" name) nil
             (handler-case (xc-xpath-strings "//(@* | text())[contains(lower-case(.), 'substrate')] ! string()"
                                             (xd1-stylesheet name))
               (error (e) (list :error (princ-to-string e))))
             :test #'equal)))
  (check "xe2 the layer seam: xfc:hint-layer decides every hint's layer (hints.xsl)" '("xfc:hint-layer('appearance')" "xfc:hint-layer('input-mode')")
         (handler-case (xc-xpath-strings "//*[local-name() eq 'presentation']/@layer ! replace(., '^\\{|\\}$', '')"
                                         (xd1-stylesheet "hints.xsl"))
           (error (e) (list :error (princ-to-string e))))
         :test #'equal)
  ;; the substrate seam: its grammar's shape
  (loop for (label text valid) in +xe2-substrate-cells+
        do (check (format nil "xe2 substrate.rnc: ~a is ~:[invalid~;valid~]" label valid)
                  valid (xe2-substrate-valid-p text) :test #'equal))
  ;; the html example and its override: valid, every reference answered by the IR
  (let ((ir (handler-case (xe2-example-ir) (error (e) (list :error (princ-to-string e))))))
    (check "xe2 the example form compiles, its IR valid" t
           (handler-case (xl4-ir-valid-p (xf:compile-form-to-string
                                          (xe2-parse (uiop:read-file-string (xe2-substrate-path "html-form.xhtml")))))
             (error (e) (list :error (princ-to-string e)))))
    (dolist (name '("html.xml" "html-override.xml"))
      (let ((text (handler-case (uiop:read-file-string (xe2-substrate-path name)) (error () ""))))
        (check (format nil "xe2 substrate example ~a is valid against substrate.rnc" name) t
               (xe2-substrate-valid-p text) :test #'equal)
        (check (format nil "xe2 substrate example ~a names only keys and effects of its form's IR" name) '(nil nil)
               (if (consp ir) ir (xe2-unresolved (xe2-parse text) ir)) :test #'equal))))
  (check "xe2 the override extends the html example, for the same target" '("html.xml" "html")
         (handler-case (xc-xpath-strings "/substrate ! (string(@extends), string(@target))"
                                         (xe2-parse (uiop:read-file-string (xe2-substrate-path "html-override.xml"))))
           (error (e) (list :error (princ-to-string e))))
         :test #'equal)
  (check "xe2 a dangling key or effect is found (the resolver itself)" '(("nowhere") ("appearance=compact"))
         (handler-case
             (xe2-unresolved (xe2-parse "<substrate target=\"html\"><rule key=\"name\"><declare name=\"a\" value=\"b\"/></rule><rule key=\"nowhere\"><declare name=\"a\" value=\"b\"/></rule><rule property=\"appearance\" value=\"compact\"><declare name=\"a\" value=\"b\"/></rule></substrate>")
                             (xe2-example-ir))
           (error (e) (list :error (princ-to-string e))))
         :test #'equal)
  ;; OVERRIDES, one per layer. Declared effects: the author edits the form's
  ;; appearance — the hint changes, truth does not
  (check "xe2 override, declared effects (in the form): appearance full → compact moves only the hint"
         '(t ("appearance=full" "appearance=minimal") ("appearance=compact" "appearance=minimal"))
         (xe2-truth-unmoved (xe2-example-text #'identity)
                            (xe2-example-text (lambda (s) (cl-ppcre:regex-replace "appearance=\"full\"" s "appearance=\"compact\""))))
         :test #'equal)
  ;; the same on an input's two hints, top level and nested (a select1 is
  ;; incremental whatever its appearance, so these catch an effect leaking
  ;; into a control's behaviour)
  (loop for (label wrap) in '(("top level" "~a") ("nested" "<xf:group><xf:group>~a</xf:group></xf:group>"))
        for model = "<xf:model><xf:instance><my:r><my:a/></my:r></xf:instance></xf:model>"
        do (check (format nil "xe2 override, declared effects (in the form): an input's appearance and inputmode, ~a" label)
                  '(t ("appearance=full" "input-mode=latin") ("appearance=compact" "input-mode=digits"))
                  (xe2-truth-unmoved (xe1-form model :body (format nil wrap "<xf:input ref='my:a' appearance='full' inputmode='latin'/>"))
                                     (xe1-form model :body (format nil wrap "<xf:input ref='my:a' appearance='compact' inputmode='digits'/>")))
                  :test #'equal))
  ;; substrate: the integrator swaps the substrate document — the compiler
  ;; has no input for one (its global parameters are the sidecar and the
  ;; compiler hash), so the IR is the same whichever is supplied
  (check "xe2 override, substrate (in the substrate document): the compiler takes no substrate input"
         '("compiler-hash" "sidecar")
         (handler-case
             (sort (loop for file in (directory (merge-pathnames "*.xsl" (make-pathname :name nil :type nil
                                                                                       :defaults (xf:compiler-stylesheet-path))))
                         append (xc-xpath-strings "/*/Q{http://www.w3.org/1999/XSL/Transform}param/@name ! string()"
                                                  (xd1-stylesheet (file-namestring file))))
                   #'string<)
           (error (e) (list :error (princ-to-string e))))
         :test #'equal))
