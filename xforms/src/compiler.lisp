;;;; xforms/src/compiler.lisp — running the XForms compiler (xforms/xsl/) on
;;;; this engine (Q4's first slice; XL4, 2026-10-16).
;;;;
;;;; The compiler is XSLT 3.0 and runs on any processor that has the core and
;;;; either xfc:xqueryx or a sidecar (the design note's section 4.3,
;;;; docs/backlog/xforms-compiler.xhtml). This is the engine's door onto it: the stylesheet read from
;;;; beside this system, its includes resolved against its own location.

(in-package #:cl-xml-vocabularies-xforms)

(defun compiler-stylesheet-path ()
  "The compiler's top stylesheet, xforms/xsl/xfc-compile.xsl."
  (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "xsl/xfc-compile.xsl"))

(defun compiled-form-grammar-path ()
  "The compiled-form IR's grammar, xforms/xsl/compiled-form.rnc."
  (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "xsl/compiled-form.rnc"))

(defvar *compiler-hashes* (make-hash-table :test 'equal)
  "The compiler hash (xforms/xsl/hash.xsl's xfc:compiler-hash) by the text of
   the compiler's modules (COMPILER-MODULES-TEXT): computing it is most of a
   small form's compile (measured 2026-10-16, X4d: 0.6 s of 0.7) and it
   changes only when a module does, so it is computed by the first compile
   and passed in, as $compiler-hash, to the next — hash.xsl's door for a host
   that has it already.")

(defun compiler-modules-text (path)
  "The name and text of every stylesheet beside PATH, the compiler's top
   module, in name order: the key *COMPILER-HASHES* is read by, so an edited
   or substituted compiler (another directory) is hashed afresh."
  (format nil "~a~%~{~a~%~}" (namestring path)
          (mapcar (lambda (f) (format nil "~a~%~a" (file-namestring f) (uiop:read-file-string f)))
                  (sort (directory (merge-pathnames "*.xsl" path)) #'string< :key #'namestring))))

(defun ir-compiler-hash (text)
  "The compiler-hash attribute of the compiled-form IR TEXT, or NIL."
  (let* ((tag "compiler-hash=\"")
         (at (search tag text))
         (start (and at (+ at (length tag))))
         (end (and start (position #\" text :start start))))
    (and end (subseq text start end))))

(defun compile-form-to-string (form &key sidecar language-version)
  "FORM — an XForms document, parsed — compiled to the compiled-form IR's
   text. SIDECAR, a URI, is the sidecar the compiler reads where xfc:xqueryx
   is unavailable (a processor without this system's provider). The compiler
   hash is passed in once known for these modules (*COMPILER-HASHES*).
   LANGUAGE-VERSION, :3.1 or :4.0, is the generation the form's expressions
   are read under for the depend pass (*XFC-LANGUAGE-VERSION*; internal record of 2026-11-17,
   decision of 2026-11-17) — MAKE-FORM-MODEL passes its profile's; NIL, the default,
   reads them as the compiler always has, under XPath 3.1, so a 4.0 text
   depends on everything there."
  (let* ((*xfc-language-version* language-version)
         (path (compiler-stylesheet-path))
         (key (compiler-modules-text path))
         (known (gethash key *compiler-hashes*))
         (text (cl-xml-vocabularies/xslt:transform-to-string
                (dom:parse-xml (coerce (uiop:read-file-string path) '(simple-array character (*))))
                form
                ;; a plain path: the engine resolves xsl:include against it as a
                ;; filesystem directory (a file: URI was XTSE0165, measured 2026-10-16)
                :base-uri (namestring path)
                :parameters (append (and sidecar (list (cons "sidecar" sidecar)))
                                    (and known (list (cons "compiler-hash" known)))))))
    (unless known
      (let ((hash (ir-compiler-hash text)))
        (when hash (setf (gethash key *compiler-hashes*) hash))))
    text))

(defun compile-form (form &key sidecar language-version)
  "FORM compiled: the compiled-form IR as a document (COMPILE-FORM-TO-STRING,
   its expressions read under LANGUAGE-VERSION)."
  (dom:parse-xml (coerce (compile-form-to-string form :sidecar sidecar :language-version language-version)
                         '(simple-array character (*)))))

(defun scene-substrate-to-string (form)
  "FORM — an SVG-hosted XForms document, parsed — split's other half: its
   default scene substrate (xforms/substrate/scene-substrate.xsl; internal record of 2026-11-14),
   the static SVG keyed by IR key, as text. It lives beside the substrate
   documents, not among the compiler's modules: XE2's guard keeps the
   compiler's directory free of any substrate, and the compiler hash
   unchanged by this pass. The compiler never reads a substrate."
  (let ((path (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "substrate/scene-substrate.xsl")))
    (cl-xml-vocabularies/xslt:transform-to-string
     (dom:parse-xml (coerce (uiop:read-file-string path) '(simple-array character (*))))
     form
     :base-uri (namestring path))))

(defun appkit-stylesheet-path ()
  "The AppKit emitter, xforms/emit/appkit.xsl (XI2, issue #17, 2026-10-19):
   an emitter, so beside the compiler's modules (xforms/xsl/), not among
   them — an emitter is target-specific and they never are."
  (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "emit/appkit.xsl"))

(defun emit-appkit (ir &key (output :xib) class-prefix)
  "IR — the compiled-form IR, a document (COMPILE-FORM) — emitted for AppKit
   by xforms/emit/appkit.xsl, as text: OUTPUT :XIB the Interface Builder
   document, :MANIFEST the class manifest (emit/appkit-manifest.rnc) naming
   every class the .xib names, for the host to register before the nib
   loads. CLASS-PREFIX, an Objective-C identifier, prefixes the form's class
   names; by default the stylesheet derives it from the IR's source hash.
   Both outputs come from one stylesheet's naming functions, so the .xib's
   names are the manifest's classes (the IB oracle's R17)."
  (emit-with (appkit-stylesheet-path) ir
             (append (list (cons "output" (string-downcase (symbol-name output))))
                     (and class-prefix (list (cons "class-prefix" class-prefix))))))

(defun emit-with (path ir parameters)
  "IR transformed by the emitter stylesheet at PATH with PARAMETERS ((NAME .
   VALUE) …), as text: the one door every emitter goes through. A plain
   path as base, as COMPILE-FORM-TO-STRING's, so an xsl:include resolves."
  (cl-xml-vocabularies/xslt:transform-to-string
   (dom:parse-xml (coerce (uiop:read-file-string path) '(simple-array character (*))))
   ir
   :base-uri (namestring path)
   :parameters parameters))

(defun swiftui-stylesheet-path ()
  "The SwiftUI emitter's state layer, xforms/emit/swiftui.xsl (intel-fe E1,
   2026-10-22)."
  (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "emit/swiftui.xsl"))

(defun emit-swiftui (ir &key (part :all) type-prefix)
  "IR emitted for SwiftUI by xforms/emit/swiftui.xsl, as Swift source text:
   PART :RUNTIME what every form shares (the Validity enum — valid, pending,
   violated — MIPState, FormStates decoding the change feed's state entries,
   the ValidityStyle modifier, the FormController protocol and the
   FormStore; intel-xsw X1), :VIEW the form's own view, :ALL both,
   :CONFORMANCE the emitter's report of each control's status (X3).
   TYPE-PREFIX names the view's type; by default from the source hash."
  (emit-with (swiftui-stylesheet-path) ir
             (append (list (cons "part" (string-downcase (symbol-name part))))
                     (and type-prefix (list (cons "type-prefix" type-prefix))))))

(defun html-stylesheet-path ()
  "The HTML emitter's state layer, xforms/emit/html.xsl (intel-fe E1,
   2026-10-22)."
  (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "emit/html.xsl"))

(defun emit-html (ir &key states (part :form))
  "IR emitted for HTML by xforms/emit/html.xsl, as text the XHTML method
   writes, so that the same bytes are XML and HTML5: each control a div with
   data-xf-key and its feed client. STATES, a control-states document
   (CONTROL-STATES-DOCUMENT), renders the page with the model's state: one
   of xforms-valid / xforms-pending / xforms-invalid, aria-invalid for
   invalid only, aria-required for pending. PART :FORM the form element,
   :PAGE an HTML5 document holding it, :CONFORMANCE the emitter's report of
   each control's status (intel-xsw X2, X3)."
  (emit-with (html-stylesheet-path) ir
             (append (list (cons "part" (string-downcase (symbol-name part))))
                     (and states (list (cons "states" states))))))

(defun uikit-stylesheet-path ()
  "The UIKit storyboard emitter, xforms/emit/uikit.xsl (2026-10-22): a
   storyboard bound by SelvedgeRemote's runtime attributes to a FormModel that
   selvedge-remote serves."
  (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "emit/uikit.xsl"))

(defun emit-uikit (ir &key (output :storyboard) remote-name title marker version inspect select)
  "IR emitted for UIKit by xforms/emit/uikit.xsl, as text: OUTPUT :STORYBOARD
   an iOS storyboard whose one scene shows the form, every view bound to the
   FormModel served as REMOTE-NAME (\"form\" by default) and every class
   SelvedgeRemote's, so a client loads it without an app build;
   :CONFORMANCE the emitter's report on itself. TITLE, when given, is shown
   above the form. MARKER, when given, names a controller (\"ui@MARKER\")
   that every client watches as the scene appears, telling the server which
   storyboard it shows. VERSION, when given, is written under the form, so
   the scene says which it is. INSPECT true shows, below the form, its
   document and its instance as the served form gives them. SELECT true
   makes a long press on a control select it (the form's action select:KEY)
   and shows the selected control's settings under the form, bound to the
   client's own \"selection\" object."
  (emit-with (uikit-stylesheet-path) ir
             (append (list (cons "output" (string-downcase (symbol-name output))))
                     (and remote-name (list (cons "remote-name" remote-name)))
                     (and title (list (cons "title" title)))
                     (and marker (list (cons "marker" marker)))
                     (and version (list (cons "version" version)))
                     (and inspect (list (cons "inspect" "yes")))
                     (and select (list (cons "select" "yes"))))))

(defun compose-stylesheet-path ()
  "The Jetpack Compose emitter, xforms/emit/compose.xsl (internal record of 2026-10-26 C2,
   2026-10-26): Android, rendering the UIKit emitter's constructs."
  (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "emit/compose.xsl"))

(defun emit-compose (ir &key (part :view) package view-name remote-name title)
  "IR emitted for Jetpack Compose by xforms/emit/compose.xsl, as Kotlin
   source text: PART :RUNTIME what every form shares (the FormStore of the
   served keys, the RemoteSession speaking selvedge-remote's WebSocket
   contract, the rendering-hint hook, a composable per shape), :VIEW the
   form's own composable and the name it is served under, :CONFORMANCE the
   emitter's report on itself. PACKAGE is the Kotlin package of both parts
   (\"xforms.generated\" by default); VIEW-NAME the view's function name, by
   default from the source hash; REMOTE-NAME the name the FormModel is
   served under (\"form\" by default, as EMIT-UIKIT's); TITLE the screen's
   title. The app reaches the model through selvedge-remote's contract, as
   the UIKit app does (the design note docs/backlog/xforms-compose.xhtml,
   its section 2): it evaluates no XPath."
  (emit-with (compose-stylesheet-path) ir
             (append (list (cons "part" (string-downcase (symbol-name part))))
                     (and package (list (cons "package" package)))
                     (and view-name (list (cons "view-name" view-name)))
                     (and remote-name (list (cons "remote-name" remote-name)))
                     (and title (list (cons "title" title))))))
