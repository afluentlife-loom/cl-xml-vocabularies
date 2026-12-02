;;;; xforms/test/xe1-lens.lisp — XE1 (2026-10-17): the lens, declared. David's
;;;; decision of 2026-10-17 ("what about an existing mechanism like
;;;; processing-instruction? If not go b"): the author declares a bind's
;;;; ValueLens as a foreign attribute in the compiler's namespace,
;;;; xfc:lens="xml-text|cl-string|cl-symbol" (XForms 1.1 §3.2.1 "Foreign
;;;; attributes are allowed on all XForms elements"); absent, xml-text. Read
;;;; by xfc:lens (xforms/xsl/lens.xsl) alone. Pins: each value, absent, white
;;;; space, an unknown value (xfc:lens-exception), the attribute where no bind
;;;; reads it (the same exception) and where it is not the compiler's
;;;; (ignored), nested binds and a second model, top level and nested; the IR
;;;; valid and carrying no compiler-namespace attribute; the one reader; and
;;;; the IR following a changed seam.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +xe-my+ "urn:intel-xe-my"
  "The namespace the XE pins bind to the prefix my:.")

(defparameter +xe-xfc+ "xmlns:xfc='urn:cl-xml-vocabularies:xforms-compiler'"
  "The compiler's namespace declaration, as the XE1 models write it.")

(defparameter +xe1-lens-cells+
  `(;; the three values, and absent
    ("each of the three values, and absent"
     ,(format nil "<xf:model ~a><xf:instance><my:r><my:a/><my:b/><my:c/><my:d/></my:r></xf:instance><xf:bind nodeset='my:a' xfc:lens='xml-text'/><xf:bind nodeset='my:b' xfc:lens='cl-string'/><xf:bind nodeset='my:c' xfc:lens='cl-symbol'/><xf:bind nodeset='my:d'/></xf:model>" +xe-xfc+)
     ("a xml-text" "b cl-string" "c cl-symbol" "d xml-text"))
    ("white space around the value is not part of it"
     ,(format nil "<xf:model ~a><xf:instance><my:r><my:a/></my:r></xf:instance><xf:bind nodeset='my:a' xfc:lens='  cl-symbol
 '/></xf:model>" +xe-xfc+)
     ("a cl-symbol"))
    ;; a lens attribute that is not the compiler's is not a lens: unprefixed
    ;; (no namespace) or in another namespace, it is ignored
    ("lens in no namespace, and in another namespace, is not xfc:lens"
     "<xf:model xmlns:o='urn:intel-xe-other'><xf:instance><my:r><my:a/><my:b/></my:r></xf:instance><xf:bind nodeset='my:a' lens='cl-string'/><xf:bind nodeset='my:b' o:lens='cl-symbol'/></xf:model>"
     ("a xml-text" "b xml-text"))
    ;; instance data is data (XForms 1.1 §3.3.2): an xfc:lens in it is no
    ;; declaration, and does not halt the compile
    ("xfc:lens inside an instance's data is data"
     ,(format nil "<xf:model ~a><xf:instance><my:r xfc:lens='json'><my:a xfc:lens='cl-string'/></my:r></xf:instance><xf:bind nodeset='my:a'/></xf:model>" +xe-xfc+)
     ("a xml-text"))
    ;; each bind's lens is its own; the nested binds (XForms 1.1 §7.2) and
    ;; their top-level twins
    ("a nested bind does not inherit its parent's lens"
     ,(format nil "<xf:model ~a><xf:instance><my:r><my:a><my:b><my:c/></my:b></my:a></my:r></xf:instance><xf:bind nodeset='my:a' id='outer' xfc:lens='cl-string'><xf:bind nodeset='my:b' id='middle'><xf:bind nodeset='my:c' xfc:lens='cl-symbol'/></xf:bind></xf:bind></xf:model>" +xe-xfc+)
     ("outer cl-string" "middle xml-text" "c cl-symbol"))
    ("the nested binds' top-level twins"
     ,(format nil "<xf:model ~a><xf:instance><my:r><my:a><my:b><my:c/></my:b></my:a></my:r></xf:instance><xf:bind nodeset='my:a' id='outer' xfc:lens='cl-string'/><xf:bind nodeset='my:a/my:b' id='middle'/><xf:bind nodeset='my:a/my:b/my:c' xfc:lens='cl-symbol'/></xf:model>" +xe-xfc+)
     ("outer cl-string" "middle xml-text" "c cl-symbol"))
    ("a bind in a second model, the namespace declared on the form's model only"
     ,(format nil "<xf:model id='m1' ~a><xf:instance><my:r><my:p/></my:r></xf:instance><xf:bind nodeset='my:p' xfc:lens='cl-string'/></xf:model><xf:model id='m2' xmlns:k='urn:cl-xml-vocabularies:xforms-compiler'><xf:instance><my:s><my:q/></my:s></xf:instance><xf:bind nodeset='my:q'><xf:bind nodeset='.' id='self' k:lens='cl-symbol'/></xf:bind></xf:model>" +xe-xfc+)
     ("p cl-string" "q xml-text" "self cl-symbol"))
    ;; an unknown value halts the compile: the grammar admits three lenses
    ("an unknown value" ,(format nil "<xf:model ~a><xf:instance><my:r><my:a/></my:r></xf:instance><xf:bind nodeset='my:a' xfc:lens='json'/></xf:model>" +xe-xfc+)
     (:error "lens-exception"))
    ("an empty value" ,(format nil "<xf:model ~a><xf:instance><my:r><my:a/></my:r></xf:instance><xf:bind nodeset='my:a' xfc:lens=''/></xf:model>" +xe-xfc+)
     (:error "lens-exception"))
    ("a value in another case" ,(format nil "<xf:model ~a><xf:instance><my:r><my:a/></my:r></xf:instance><xf:bind nodeset='my:a' xfc:lens='CL-String'/></xf:model>" +xe-xfc+)
     (:error "lens-exception"))
    ("an unknown value on a nested bind" ,(format nil "<xf:model ~a><xf:instance><my:r><my:a><my:b/></my:a></my:r></xf:instance><xf:bind nodeset='my:a' xfc:lens='cl-string'><xf:bind nodeset='my:b' xfc:lens='cl-keyword'/></xf:bind></xf:model>" +xe-xfc+)
     (:error "lens-exception"))
    ;; xfc:lens where no bind reads it halts the compile, even with a valid value
    ("xfc:lens on a model" ,(format nil "<xf:model ~a xfc:lens='cl-string'><xf:instance><my:r><my:a/></my:r></xf:instance><xf:bind nodeset='my:a'/></xf:model>" +xe-xfc+)
     (:error "lens-exception"))
    ("xfc:lens on an instance" ,(format nil "<xf:model ~a><xf:instance xfc:lens='cl-string'><my:r><my:a/></my:r></xf:instance><xf:bind nodeset='my:a'/></xf:model>" +xe-xfc+)
     (:error "lens-exception"))
    ("xfc:lens on a host element" ,(format nil "<h:div ~a xfc:lens='cl-string'><xf:model><xf:instance><my:r><my:a/></my:r></xf:instance><xf:bind nodeset='my:a'/></xf:model></h:div>" +xe-xfc+)
     (:error "lens-exception")))
  "XE1: (LABEL MODELS EXPECTED) — each bind's KEY and lens, or (:ERROR
   SUBSTRING) for a compile that must halt.")

(defparameter +xe1-control-cells+
  `(("xfc:lens on a control" "<xf:input ref='my:a' xfc:lens='cl-string'/>")
    ("xfc:lens on a control, nested" "<xf:group><xf:group><xf:input ref='my:a' xfc:lens='cl-string'/></xf:group></xf:group>"))
  "XE1: (LABEL BODY) — xfc:lens on a UI element, top level and nested: each
   halts the compile on xfc:lens-exception.")

(defun xe1-form (models &key (body ""))
  "An XForms document holding MODELS, my: bound to +XE-MY+, xfc: on the
   html element."
  (nav:parse-xml
   (coerce (format nil "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms' xmlns:my='~a' ~a><h:head>~a</h:head><h:body>~a</h:body></h:html>"
                   +xe-my+ +xe-xfc+ models body)
           '(simple-array character (*)))))

(defun xe1-lenses (models &key (body "") (compile #'xf:compile-form))
  "MODELS compiled by COMPILE: each bind's \"KEY LENS\", or (:ERROR …)."
  (handler-case
      (xc-xpath-strings "//bind ! concat(@key, ' ', (@lens, '(none)')[1])"
                        (funcall compile (xe1-form models :body body)))
    (error (e) (list :error (princ-to-string e)))))

(defun xe1-check-lenses (label expected got)
  "One lens cell: EXPECTED's lenses, or the compile halting on (:ERROR SUBSTRING)."
  (if (eq (first expected) :error)
      (check (format nil "xe1 lens: ~a raises ~a" label (second expected)) t
             (and (eq (first got) :error) (search (second expected) (second got)) t))
      (check (format nil "xe1 lens: ~a" label) expected got :test #'equal)))

(defun xe1-ir-facts (models)
  "MODELS compiled: (VALID-P COMPILER-NAMESPACE-ATTRIBUTES), or (:ERROR …)."
  (handler-case
      (let ((text (xf:compile-form-to-string (xe1-form models))))
        (list (xl4-ir-valid-p text)
              (xc-xpath-strings "//@*[namespace-uri() eq 'urn:cl-xml-vocabularies:xforms-compiler'] ! name()"
                                (nav:parse-xml (coerce text '(simple-array character (*)))))))
    (error (e) (list :error (princ-to-string e)))))

(defun xe1-lens-readers (doc)
  "Every attribute or text in the stylesheet DOC naming the attribute
   xfc:lens (@xfc:lens, attribute(xfc:lens), or its EQName) outside
   lens.xsl's xfc:lens and xfc:lens-placement, as its text."
  (handler-case
      (xc-xpath-strings "//(@* | text())[matches(., '@xfc:lens|attribute\\(xfc:lens|xforms-compiler\\}lens')]
                           [not(ancestor::Q{http://www.w3.org/1999/XSL/Transform}function[@name = ('xfc:lens', 'xfc:lens-placement')])] ! string()"
                        doc)
    (error (e) (list :error (princ-to-string e)))))

(defun test-xquery-reader-xe1-lens ()
  "XE1 (2026-10-17): the author's xfc:lens on a bind, read by xfc:lens alone —
   its values, its default, its exception, where it is read and where not,
   the IR, the one reader, and the IR following a changed seam."
  (format t "~%--- XE1: the lens, declared by a foreign attribute on bind ---~%")
  (loop for (label models expected) in +xe1-lens-cells+
        do (xe1-check-lenses label expected (xe1-lenses models)))
  (loop for (label body) in +xe1-control-cells+
        do (xe1-check-lenses label '(:error "lens-exception")
                             (xe1-lenses "<xf:model><xf:instance><my:r><my:a/></my:r></xf:instance></xf:model>" :body body)))
  ;; the IR: valid, and no attribute of the compiler's namespace reaches it
  (loop for (label models expected) in +xe1-lens-cells+
        unless (eq (first expected) :error)
          do (check (format nil "xe1 IR: ~a — valid, no xfc: attribute" label)
                    '(t nil) (xe1-ir-facts models) :test #'equal))
  ;; the one reader
  (dolist (file (directory (merge-pathnames "*.xsl" (make-pathname :name nil :type nil
                                                                     :defaults (xf:compiler-stylesheet-path)))))
    (check (format nil "xe1 the lens door's guard: ~a reads @xfc:lens only in xfc:lens / xfc:lens-placement"
                   (file-namestring file))
           nil (xe1-lens-readers (xd1-stylesheet (file-namestring file))) :test #'equal))
  (check "xe1 the lens door: xfc:lens does read @xfc:lens (lens.xsl)" t
         (handler-case
             (plusp (length (xc-xpath-strings
                             "//Q{http://www.w3.org/1999/XSL/Transform}function[@name = 'xfc:lens']//@select[contains(., '@xfc:lens')] ! string()"
                             (xd1-stylesheet "lens.xsl"))))
           (error (e) (list :error (princ-to-string e)))))
  ;; the IR follows the seam: a compiler whose xfc:lens reads no attribute
  ;; gives every bind the default, the declarations notwithstanding
  (check "xe1 a changed xfc:lens decides every bind's lens alone" '("a xml-text" "b xml-text" "c xml-text" "d xml-text")
         (handler-case
             (x4d-with-compiler-copy
              (lambda (name text)
                (if (string= name "lens.xsl")
                    (cl-ppcre:regex-replace "select=\"\\$bind/@xfc:lens ! normalize-space\\(\\.\\)\"" text "select=\"()\"")
                    text))
              (lambda () (xe1-lenses (second (first +xe1-lens-cells+)))))
           (error (e) (list :error (princ-to-string e))))
         :test #'equal))
