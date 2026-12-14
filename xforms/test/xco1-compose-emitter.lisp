;;;; xforms/test/xco1-compose-emitter.lisp — the Jetpack Compose emitter
;;;; (xforms/emit/compose.xsl, internal record of 2026-10-26 C2, 2026-10-26), Android beside the
;;;; UIKit storyboard emitter.
;;;;
;;;; On one inline form holding every construct the UIKit emitter renders —
;;;; a top-level switch of three cases (the second with a back trigger, the
;;;; third without), an input whose DOMActivate toggles, a trigger whose
;;;; label is from the data, a select1 of two fixed items, rendering hints,
;;;; an alert — and the kinds Compose shapes beside them (secret, textarea,
;;;; range, a bound group, submit) and three it does not (select, upload,
;;;; repeat):
;;;;   1. THE STATEMENTS — each construct's Kotlin statement, written by hand
;;;;      from compose.xsl's header (THE SHAPES), in order;
;;;;   2. NAVIGATION — the selected case from the feed, the back map, the
;;;;      controls around the switch outside the cases;
;;;;   3. NEVER SILENTLY THINNED — a comment for each element not emitted;
;;;;   4. THE REPORT — the conformance output, each element's status;
;;;;   5. THE CONTRACT — selvedge-remote's, as the UIKit app speaks it: the
;;;;      runtime spells each served key and message, goes back by setting
;;;;      the navigator's stack one shorter, and the view names the form's
;;;;      served name;
;;;;   6. THE WORKED EXAMPLE — xforms/data/address.xhtml (a verbatim copy of
;;;;      Vintage iPad's selvedge-remote/forms/address.xhtml at selvedge
;;;;      2a5e971) emitted whole: five cases, four back triggers, nothing
;;;;      left out.
;;;; The Gradle build and the emulator are internal record of 2026-10-26 C3 and C4, not here: a
;;;; build fetches from the network and takes minutes.

(in-package #:cl-xml-vocabularies-xforms/test)

(defun xco1-form ()
  "The XCO1 form: every construct the UIKit emitter renders, and more."
  (nav:parse-xml
   (coerce "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms' xmlns:ev='http://www.w3.org/2001/xml-events' xmlns:sr='urn:selvedge:rendering' xmlns:d='urn:afl-compose-xco1'><h:head><xf:model><xf:instance><d:b><d:q/><d:k>s</d:k><d:n>2</d:n><d:pw/><d:note/><d:i><d:v/></d:i></d:b></xf:instance><xf:submission id='s'/></xf:model></h:head><h:body>
<xf:output id='top' ref='d:q'><xf:label>Top</xf:label></xf:output>
<xf:switch id='steps'>
<xf:case id='one' selected='true'><xf:input id='q' ref='d:q'><xf:label>Q</xf:label><xf:alert>Say \"what\" for $5</xf:alert><xf:toggle ev:event='DOMActivate' case='two'/></xf:input><xf:trigger id='go'><xf:label ref='d:q'/><xf:toggle ev:event='DOMActivate' case='two'/></xf:trigger><xf:select1 id='kind' ref='d:k' appearance='full'><xf:label>Kind</xf:label><xf:item><xf:label>Street</xf:label><xf:value>s</xf:value></xf:item><xf:item><xf:label>Rural</xf:label><xf:value>r</xf:value></xf:item></xf:select1></xf:case>
<xf:case id='two'><xf:trigger id='back' appearance='sr:back'><xf:label>Back</xf:label><xf:toggle ev:event='DOMActivate' case='one'/></xf:trigger><xf:secret id='pw' ref='d:pw'><xf:label>Password</xf:label></xf:secret><xf:textarea id='note' ref='d:note'><xf:label>Note</xf:label></xf:textarea><xf:range id='n' ref='d:n' start='0' end='10' step='1'><xf:label>N</xf:label></xf:range><xf:group id='g' ref='.'><xf:label>G</xf:label><xf:output id='o' ref='d:q'><xf:label>O</xf:label></xf:output></xf:group><xf:submit id='send' submission='s'><xf:label>Send</xf:label></xf:submit></xf:case>
<xf:case id='three'><xf:input id='road-name' ref='d:q' appearance='sr:map-street'><xf:label>Road</xf:label></xf:input><xf:trigger id='map' appearance='sr:map'><xf:label>Find on a map</xf:label></xf:trigger><xf:select id='many' ref='d:k'><xf:label>Many</xf:label><xf:item><xf:label>A</xf:label><xf:value>a</xf:value></xf:item></xf:select><xf:upload id='file' ref='d:note'><xf:label>File</xf:label></xf:upload><xf:repeat id='r' nodeset='d:i'><xf:input ref='d:v'><xf:label>V</xf:label></xf:input></xf:repeat></xf:case>
</xf:switch>
</h:body></h:html>"
           '(simple-array character (*)))))

(defparameter +xco1-statements+
  '((:return-activates
     "XInput(store, \"q\", label = \"Q\", alert = \"Say \\\"what\\\" for \\$5\", activates = true)")
    (:label-from-data
     "XTrigger(store, \"go\", label = store.label(\"go\", \"\"))")
    (:segmented
     "XSegmented(store, \"kind\", label = \"Kind\", items = listOf(\"s\" to \"Street\", \"r\" to \"Rural\"))")
    (:back-trigger
     "// back: the back button (appearance sr:back)")
    (:shapes
     "XInput(store, \"pw\", label = \"Password\", secret = true)"
     "XInput(store, \"note\", label = \"Note\", multiline = true)"
     "XRange(store, \"n\", label = \"N\", start = 0f, end = 10f, step = 1f)"
     "XGroup(store, \"g\", label = \"G\", bound = true) {"
     "XOutput(store, \"o\", label = \"O\")"
     "XSubmit(store, \"send\", label = \"Send\")")
    (:hints
     "Hinted(\"map-street\", \"roadName\") { XInput(store, \"roadName\", label = \"Road\") }"
     "Hinted(\"map\", \"map\") { XTrigger(store, \"map\", label = \"Find on a map\") }"))
  "Each construct's statements in the view, in document order, written by
   hand from compose.xsl's THE SHAPES: each control named by its served key
   (road-name is roadName, as selvedge-remote serves it); an input whose
   DOMActivate the form handles gets activates (its IME action Go, XForms
   1.1 §4.4.12); a label from the data is KEYLabel (XForms 1.1 §8.2.1); a
   select1 of two fixed items a segmented row; a back trigger is not drawn;
   a hint wraps its control. The alert's quote and dollar are escaped for a
   Kotlin string literal.")

(defparameter +xco1-navigation+
  '("val case = store.case(initial = \"one\")"
    "val back: String? = when (case) {"
    "\"two\" -> \"back\""
    "else -> null"
    "XNavigation(store, title, case, initial = \"one\", back = back) {"
    "XOutput(store, \"top\", label = \"Top\")"
    "XCases(case) { c ->"
    "\"one\" -> {" "\"two\" -> {" "\"three\" -> {")
  "The navigation's lines, in order: the case the navigator's stack shows (its
   initial the case selected=\"true\"), the back map holding the second
   case only (the third has no back trigger), the control around the switch
   outside the cases, a branch per case.")

(defparameter +xco1-conformance+
  '(("steps" "emitted") ("q" "emitted") ("go" "emitted") ("kind" "emitted") ("back" "emitted")
    ("pw" "emitted") ("note" "emitted") ("n" "emitted") ("g" "emitted") ("o" "emitted")
    ("send" "emitted") ("road-name" "emitted") ("map" "emitted") ("many" "not-emitted")
    ("file" "not-emitted") ("r" "not-emitted"))
  "(KEY STATUS) for the elements with ids, from compose.xsl's shapes, in
   document order (the switch before its cases' controls).")

(defparameter +xco1-contract+
  '("\"${key}Relevant\"" "\"${key}Readonly\"" "\"${key}Validity\"" "\"${key}Hint\""
    "\"${key}Label\"" "\"${key}Index\"" "\"${key}Activate\"" "\"submittable\""
    "\"$name.navigator\"" "\"stack\"" "removePrefix(\"Form-\")"
    "put(\"type\", \"hello\")" "put(\"type\", \"watch\")" "put(\"type\", \"set\")"
    "put(\"type\", \"invoke\")" "\"values\" ->" "\"changed\" ->")
  "The selvedge-remote contract as the runtime must spell it, written by
   hand from Vintage iPad's description of it (2026-10-26, for internal record of 2026-10-26):
   the served keys' suffixes, submittable, the navigator watched as
   NAME.navigator with its stack of Form-CASE scenes, the four messages out
   and the two in.")

(defun xco1-lines (text)
  "TEXT's lines, each trimmed of spaces."
  (mapcar (lambda (l) (string-trim " " l)) (uiop:split-string text :separator (string #\Newline))))

(defun xco1-in-order (lines wanted)
  "The members of LINES that are members of WANTED, in LINES' order."
  (remove-if-not (lambda (l) (member l wanted :test #'string=)) lines))

(defun xco1-view (&key (form (xco1-form)))
  (xf:emit-compose (xf:compile-form form) :view-name "Xco1Form" :remote-name "xco1" :title "XCO1"))

(defun xco1-runtime ()
  (xf:emit-compose (xf:compile-form (xco1-form)) :part :runtime))

(defun test-xquery-reader-xco1-compose-emitter (&key (view (xco1-view)) (runtime (xco1-runtime)))
  "The Jetpack Compose emitter (internal record of 2026-10-26 C2): each construct's statement,
   the navigation, what it leaves out and says so, its report, the
   selvedge-remote contract its runtime speaks, and the worked example. VIEW and RUNTIME
   are the texts judged (a mutated emitter's, to falsify the pins)."
  (format t "~%--- XCO1: the Jetpack Compose emitter ---~%")
  (let ((lines (xco1-lines view)))
    (dolist (entry +xco1-statements+)
      (destructuring-bind (construct &rest wanted) entry
        (xi2-check (format nil "xco1 ~(~a~): its statements, written by hand from compose.xsl's shapes" construct)
                   wanted (lambda () (xco1-in-order lines wanted)))))
    (xi2-check "xco1 back trigger: never drawn as a button"
               nil (lambda () (remove-if-not (lambda (l) (eql 0 (search "XTrigger(store, \"back\"" l))) lines)))
    (xi2-check "xco1 navigation: the navigator's case, the back map, the control around the switch outside the cases, a branch per case"
               +xco1-navigation+ (lambda () (xco1-in-order lines +xco1-navigation+)))
    (xi2-check "xco1 never silently thinned: a comment names each element not emitted"
               '("select many" "upload file" "repeat r")
               (lambda ()
                 (loop for l in lines
                       for at = (search "// not emitted: " l)
                       when at collect (let ((rest (subseq l (+ at 16))))
                                         (subseq rest 0 (position #\: rest)))))))
  (xi2-check "xco1 the report: each element's status"
             +xco1-conformance+
             (lambda ()
               (let ((report (nav:parse-xml (coerce (xf:emit-compose (xf:compile-form (xco1-form)) :part :conformance)
                                                    '(simple-array character (*))))))
                 (loop for e in (xuk1-elements report)
                       for key = (xuk1-attribute e "key")
                       when (and (string= (nav:local-name e) "element")
                                 (assoc key +xco1-conformance+ :test #'string=))
                         collect (list key (xuk1-attribute e "status"))))))
  (xi2-check "xco1 the contract: the runtime spells each of selvedge-remote's keys and messages"
             +xco1-contract+
             (lambda () (remove-if-not (lambda (text) (search text runtime)) +xco1-contract+)))
  (xi2-check "xco1 the contract: going back is the navigator's stack one shorter, not the back trigger invoked"
             '(t nil)
             (lambda () (list (and (search "session?.set(\"$name.navigator\", \"stack\", shorter)" runtime) t)
                              (and (search "store.activate(back)" runtime) t))))
  (xi2-check "xco1 text input: Return invokes KEYActivate, then ends editing (the porting spec's Text Input: the keyboard put away)"
             '(t t)
             (lambda () (let ((at (search "store.activate(\"${key}Activate\")" runtime)))
                          (list (and at t)
                                (and at (search "focus.clearFocus()" runtime :start2 at) t)))))
  (xi2-check "xco1 text input: capitalization and correction only when the inputmode asks, none by default (XForms 1.1 Appendix E.3.2)"
             '((("plain" nil nil) ("name" "words" nil) ("code" "characters" nil) ("prose" "sentences" t)
                ("quiet" nil nil) ("pw" nil nil))
               t t)
             (lambda ()
               (list (loop for l in (xco1-lines (xco1-view :form (xuk1-text-traits-form)))
                           for key = (nth-value 1 (cl-ppcre:scan-to-strings "XInput\\(store, \"([^\"]+)\"" l))
                           when key
                             collect (list (aref key 0)
                                           (let ((c (nth-value 1 (cl-ppcre:scan-to-strings "capitalization = \"([a-z]+)\"" l))))
                                             (and c (aref c 0)))
                                           (and (search "predict = true" l) t)))
                     (and (search "capitalization: String = \"none\", predict: Boolean = false" runtime) t)
                     (and (search "autoCorrectEnabled = predict" runtime) t))))
  (xi2-check "xco1 a trigger: hidden while not relevant, never disabled by readonly (XForms 1.1 §8.1.8)"
             '(t nil)
             (lambda () (let* ((at (search "fun XTrigger(" runtime))
                               (end (and at (search "fun XSubmit(" runtime :start2 at)))
                               (body (and end (subseq runtime at end))))
                          (list (and body (search "if (!store.relevant(key)) return" body) t)
                                (and body (search "readonly" body :test #'char-equal) t)))))
  (xi2-check "xco1 the served name: the view says what the form is served as"
             '("const val Xco1FormRemoteName = \"xco1\"")
             (lambda () (xco1-in-order (xco1-lines view) '("const val Xco1FormRemoteName = \"xco1\""))))
  (xi2-check "xco1 the worked example: Vintage iPad's address form, five cases, four back triggers, nothing left out"
             '(("\"ask-country\" -> {" "\"address-AU\" -> {" "\"address-US\" -> {" "\"address-GB\" -> {" "\"address-JP\" -> {")
               ("\"address-AU\" -> \"backAU\"" "\"address-US\" -> \"backUS\"" "\"address-GB\" -> \"backGB\"" "\"address-JP\" -> \"backJP\"")
               0)
             (lambda ()
               (let ((lines (xco1-lines
                             (xco1-view :form (nav:parse-xml
                                               (coerce (uiop:read-file-string
                                                        (asdf:system-relative-pathname "cl-xml-vocabularies-xforms"
                                                                                       "data/address.xhtml"))
                                                       '(simple-array character (*))))))))
                 (list (xco1-in-order lines '("\"ask-country\" -> {" "\"address-AU\" -> {" "\"address-US\" -> {" "\"address-GB\" -> {" "\"address-JP\" -> {"))
                       (xco1-in-order lines '("\"address-AU\" -> \"backAU\"" "\"address-US\" -> \"backUS\"" "\"address-GB\" -> \"backGB\"" "\"address-JP\" -> \"backJP\""))
                       (count-if (lambda (l) (search "// not emitted:" l)) lines))))))
