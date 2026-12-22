;;;; xforms/test/xsw1-swiftui-emitter.lisp — intel-xsw X1 (2026-10-22): the
;;;; SwiftUI emitter (xforms/emit/swiftui.xsl), the design note's Q10
;;;; (docs/backlog/xforms-compiler.xhtml, sections 3.4 and 4.5).
;;;;
;;;; Three claims, each on inline forms (namespace urn:intel-xsw-swiftui):
;;;;   1. EACH CONTROL'S SOURCE — every control the queue names (input,
;;;;      secret, textarea, output, range, select1, select, upload, trigger,
;;;;      submit, group, repeat and a repeat in a repeat, switch/case), its
;;;;      view's lines written by hand from the SwiftUI shape the emitter's
;;;;      header gives it, top level and nested in a group (its twin);
;;;;   2. IT BUILDS — the runtime and every one of those views, with a
;;;;      driver, built by the Swift package toolchain on this host: `swift
;;;;      build' on a package, or, where SwiftPM cannot read a manifest
;;;;      (this Intel host's command-line tools ship no PackageDescription
;;;;      module, measured 2026-10-22), swiftc on the same sources; niced,
;;;;      and capped at 300 s;
;;;;   3. IT IS LIVE — the model's feed in, actions out: one form with
;;;;      every kind, its in-process model's snapshot (CONTROL-STATE-LINES
;;;;      and FORM-STRUCTURE-LINES) decoded by the built FormStore, the
;;;;      user's actions taken through the view's own helpers, the
;;;;      controller's calls they make written by hand, those calls
;;;;      performed on the model (FORM-CONTROLLER-ACTION), and its new
;;;;      snapshot decoded again: a value written, an item inserted and the
;;;;      index moved, a case toggled, a select's choice, a range, a field
;;;;      inside a repeat item.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +xsw1-model+
  "<xf:model id='m'><xf:instance><d:o><d:name>Ann</d:name><d:age/><d:pw/><d:note/><d:n>3</d:n><d:c>x</d:c><d:cs>a</d:cs><d:f/><d:items><d:i><d:v>1</d:v></d:i><d:i><d:v>2</d:v></d:i></d:items><d:lists><d:list><d:k>p</d:k><d:k>q</d:k></d:list></d:lists><d:opts><d:opt>a</d:opt><d:opt>b</d:opt></d:opts></d:o></xf:instance><xf:bind id='ageB' nodeset='d:age' required='true()'/><xf:submission id='s'/></xf:model>"
  "One model every X1 form binds to: d: is urn:intel-xsw-swiftui.")

(defun xsw1-form (body)
  "+XSW1-MODEL+ with BODY, d: bound to urn:intel-xsw-swiftui."
  (nav:parse-xml
   (coerce (format nil "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms' xmlns:ev='http://www.w3.org/2001/xml-events' xmlns:d='urn:intel-xsw-swiftui'><h:head>~a</h:head><h:body>~a</h:body></h:html>"
                   +xsw1-model+ body)
           '(simple-array character (*)))))

(defparameter +xsw1-input+ "<xf:input ref='d:name'><xf:label>Name</xf:label></xf:input>")

(defparameter +xsw1-input-lines+
  '("if states[\"name\"].relevant {"
    "LabeledContent(\"Name\") {"
    "TextField(\"Name\", text: field(\"name\")).xformsValidity(states[\"name\"])"
    ".disabled(states[\"name\"].readonly)"
    ".onSubmit(send(\"name\"))"
    "}"
    "}"))

(defparameter +xsw1-output+ "<xf:output ref='d:name'><xf:label>Echo</xf:label></xf:output>")

(defparameter +xsw1-output-lines+
  '("if states[\"name\"].relevant {" "LabeledContent(\"Echo\") {"
    "Text(value(\"name\")).xformsValidity(states[\"name\"])" "}" "}"))

(defparameter +xsw1-cells+
  `(("input" ,+xsw1-input+ ,+xsw1-input-lines+)
    ("secret" "<xf:secret ref='d:pw'><xf:label>Password</xf:label></xf:secret>"
     ("if states[\"pw\"].relevant {" "LabeledContent(\"Password\") {"
      "SecureField(\"Password\", text: field(\"pw\")).xformsValidity(states[\"pw\"])"
      ".disabled(states[\"pw\"].readonly)"
      ".onSubmit(send(\"pw\"))"
      "}" "}"))
    ("textarea" "<xf:textarea ref='d:note'><xf:label>Note</xf:label></xf:textarea>"
     ("// limitation: textarea: written as typed, TextEditor has no commit, so incremental=\"false\" is not kept (note)"
      "if states[\"note\"].relevant {" "VStack(alignment: .leading) {" "Text(\"Note\")"
      "TextEditor(text: field(\"note\", incremental: true)).frame(minHeight: 60).xformsValidity(states[\"note\"])"
      ".disabled(states[\"note\"].readonly)" "}" "}"))
    ("output" ,+xsw1-output+ ,+xsw1-output-lines+)
    ("range" "<xf:range ref='d:n' start='0' end='10' step='1'><xf:label>N</xf:label></xf:range>"
     ("if states[\"n\"].relevant {"
      "Slider(value: number(\"n\", from: 0), in: 0...10, step: 1) { Text(\"N\") }.xformsValidity(states[\"n\"])"
      ".disabled(states[\"n\"].readonly)" "}"))
    ("select1" "<xf:select1 ref='d:c'><xf:label>C</xf:label><xf:item><xf:label>X</xf:label><xf:value>x</xf:value></xf:item><xf:item><xf:label>Y</xf:label><xf:value>y</xf:value></xf:item></xf:select1>"
     ("if states[\"c\"].relevant {" "Picker(\"C\", selection: field(\"c\", incremental: true)) {"
      "Text(\"X\").tag(\"x\")" "Text(\"Y\").tag(\"y\")" "}.xformsValidity(states[\"c\"])"
      ".disabled(states[\"c\"].readonly)" "}"))
    ("select" "<xf:select ref='d:cs'><xf:label>Cs</xf:label><xf:itemset nodeset='../d:opts/d:opt'><xf:label ref='.'/><xf:value ref='.'/></xf:itemset></xf:select>"
     ("if states[\"cs\"].relevant {" "VStack(alignment: .leading) {" "Text(\"Cs\")"
      "ForEach(choices(\"cs\"), id: \\.value) { c in Toggle(c.label, isOn: member(\"cs\", choice: c.value)) }"
      "}.xformsValidity(states[\"cs\"])" ".disabled(states[\"cs\"].readonly)" "}"))
    ("upload" "<xf:upload ref='d:f'><xf:label>File</xf:label></xf:upload>"
     ("// limitation: upload: the file's URI is written (anyURI); base64Binary and hexBinary content, filename and mediatype are not (f)"
      "if states[\"f\"].relevant {" "Button(\"File\", action: choose(\"f\")).xformsValidity(states[\"f\"])"
      ".disabled(states[\"f\"].readonly)"
      ".fileImporter(isPresented: importing(\"f\"), allowedContentTypes: [.item], onCompletion: imported(\"f\"))" "}"))
    ("trigger" "<xf:trigger id='go'><xf:label>Go</xf:label></xf:trigger>"
     ("if states[\"go\"].relevant {" "Button(\"Go\", action: activate(\"go\"))" "}"))
    ("submit" "<xf:submit id='send' submission='s'><xf:label>Send</xf:label></xf:submit>"
     ("if states[\"send\"].relevant {" "Button(\"Send\", action: activate(\"send\")).disabled(!states.submittable)" "}"))
    ("group" ,(format nil "<xf:group id='g'><xf:label>G</xf:label>~a</xf:group>" +xsw1-input+)
     ("if states[\"g\"].relevant {" "VStack(alignment: .leading) {"
      "Text(\"G\").font(.headline).xformsValidity(states[\"g\"])" ,@+xsw1-input-lines+ "}" "}"))
    ("repeat" "<xf:repeat id='r' nodeset='d:items/d:i'><xf:input ref='d:v'><xf:label>V</xf:label></xf:input></xf:repeat>"
     ("ForEach(items(\"r\"), id: \\.self) { item1 in" "VStack(alignment: .leading) {"
      "if states[\"v\", item1].relevant {" "LabeledContent(\"V\") {"
      "TextField(\"V\", text: field(\"v\", item1)).xformsValidity(states[\"v\", item1])"
      ".disabled(states[\"v\", item1].readonly)" ".onSubmit(send(\"v\", item1))" "}" "}" "}"
      ".background(isIndex(\"r\", item1) ? Color.accentColor.opacity(0.15) : Color.clear)"
      ".onTapGesture(perform: setIndex(\"r\", item1))" "}"))
    ("repeat in a repeat" "<xf:repeat id='r' nodeset='d:lists/d:list'><xf:repeat id='r2' nodeset='d:k'><xf:output ref='.'/></xf:repeat></xf:repeat>"
     ("ForEach(items(\"r\"), id: \\.self) { item1 in" "VStack(alignment: .leading) {"
      "ForEach(items(\"r2\", item1), id: \\.self) { item2 in" "VStack(alignment: .leading) {"
      "if states[\"output\", item2].relevant {"
      "Text(value(\"output\", item2)).xformsValidity(states[\"output\", item2])" "}" "}"
      ".background(isIndex(\"r2\", item2) ? Color.accentColor.opacity(0.15) : Color.clear)"
      ".onTapGesture(perform: setIndex(\"r2\", item2))" "}" "}"
      ".background(isIndex(\"r\", item1) ? Color.accentColor.opacity(0.15) : Color.clear)"
      ".onTapGesture(perform: setIndex(\"r\", item1))" "}"))
    ("switch" ,(format nil "<xf:switch id='sw'><xf:case id='a'>~a</xf:case><xf:case id='b'>~a</xf:case></xf:switch>" +xsw1-input+ +xsw1-output+)
     ("switch selectedCase(\"sw\", initial: \"a\") {" "case \"a\":" "VStack(alignment: .leading) {"
      ,@+xsw1-input-lines+ "}" "case \"b\":" "VStack(alignment: .leading) {"
      ;; the second control bound to name: the compiler's unique key
      ,@(mapcar (lambda (l) (cl-ppcre:regex-replace-all "\"name\"" l "\"name-2\"")) +xsw1-output-lines+) "}"
      "default:" "EmptyView()" "}")))
  "(KIND BODY EXPECTED-LINES): each control's view, written by hand from the
   shape swiftui.xsl's header gives it — every line of the view's Form
   body, trimmed.")

(defparameter +xsw1-nest-open+ '("if states[\"outer\"].relevant {" "VStack(alignment: .leading) {" "Text(\"Outer\").font(.headline).xformsValidity(states[\"outer\"])"))
(defparameter +xsw1-nest-close+ '("}" "}"))

(defun xsw1-body (body nested)
  (if nested (format nil "<xf:group id='outer'><xf:label>Outer</xf:label>~a</xf:group>" body) body))

(defun xsw1-type-name (kind nested)
  (format nil "Xsw~:[~;Nested~]~a" nested (remove #\Space (string-capitalize kind))))

(defun xsw1-view (kind body nested)
  (xf:emit-swiftui (xf:compile-form (xsw1-form (xsw1-body body nested))) :part :view
                   :type-prefix (xsw1-type-name kind nested)))

(defun xsw1-form-lines (swift)
  "The trimmed, non-empty lines of SWIFT's Form body."
  (let* ((lines (mapcar (lambda (l) (string-trim " " l)) (cl-ppcre:split "\\n" swift)))
         (start (position "Form {" lines :test #'string=)))
    (remove "" (subseq lines (1+ start) (- (length lines) 3)) :test #'string=)))

;;; ── building Swift ───────────────────────────────────────────────────

(defun xsw1-run (argv dir &key input)
  "ARGV run in DIR, niced and capped at 300 s (perl's alarm: macOS has no
   timeout(1)): (values OUTPUT STATUS)."
  (multiple-value-bind (out err status)
      (uiop:run-program (append (list "nice" "-n" "10" "perl" "-e" "alarm shift; exec @ARGV" "300") argv)
                        :directory dir :output :string :error-output :string :ignore-error-status t
                        :input (and input (make-string-input-stream input)))
    (values (concatenate 'string out err) status)))

(defvar *xsw1-route* nil "How the last Swift build was made: \"swift build\" or \"swiftc\".")

(defun xsw1-swift-build (sources)
  "SOURCES ((NAME . TEXT) …, one main.swift among them) built into an
   executable by the Swift package toolchain: `swift build' on a package
   whose one executable target holds them, else — SwiftPM unable to read
   its manifest — swiftc on the same files. The executable's path and the
   directory to delete, or NIL with no swiftc here; sets *XSW1-ROUTE*."
  (when (fe1-tool "swiftc")
    (let* ((dir (uiop:ensure-directory-pathname
                 (merge-pathnames (format nil "intel-xsw-swift-~d-~d/" (get-universal-time) (random 1000000))
                                  (uiop:temporary-directory))))
           (src (merge-pathnames "Sources/xsw/" dir)))
      (ensure-directories-exist src)
      (with-open-file (o (merge-pathnames "Package.swift" dir) :direction :output :if-exists :supersede)
        (write-string "// swift-tools-version:5.7
import PackageDescription
let package = Package(name: \"xsw\", platforms: [.macOS(.v12)],
                      targets: [.executableTarget(name: \"xsw\", path: \"Sources/xsw\")])
" o))
      (loop for (name . text) in sources
            do (with-open-file (o (merge-pathnames name src) :direction :output :if-exists :supersede)
                 (write-string text o)))
      (multiple-value-bind (out status) (xsw1-run (list "swift" "build") (namestring dir))
        (if (zerop status)
            (progn (setf *xsw1-route* "swift build")
                   (values (namestring (merge-pathnames ".build/debug/xsw" dir)) dir))
            (progn
              (format t "~&  NOTE xsw1: swift build refused (~a); swiftc builds the same sources~%"
                      (string-trim '(#\Newline #\Space)
                                   (subseq out 0 (or (position #\Newline out :start (min (length out) 1)) (length out)))))
              (setf *xsw1-route* "swiftc")
              (let ((exe (merge-pathnames "xsw" dir)))
                (multiple-value-bind (out status)
                    (xsw1-run (append (list "swiftc" "-o" (namestring exe))
                                      (mapcar (lambda (s) (namestring (merge-pathnames (car s) src))) sources))
                              (namestring dir))
                  (if (zerop status)
                      (values (namestring exe) dir)
                      (progn (format t "~&  swiftc: ~a~%" out) (values nil dir)))))))))))

(defparameter +xsw1-driver+
  "import SwiftUI
final class Recorder: FormController {
    func setValue(_ value: String, key: String) { print(\"out setValue \\(key) \\(value)\") }
    func activate(key: String) { print(\"out activate \\(key)\") }
    func setIndex(repeat key: String, index: Int) { print(\"out setIndex \\(key) \\(index)\") }
}
let recorder = Recorder()
let store = FormStore(controller: recorder)
let view = XswLiveView(store: store)
func it(_ s: String) -> String { s == \"-\" ? \"\" : s }
while let line = readLine() {
    let f = line.split(separator: \" \", maxSplits: 3, omittingEmptySubsequences: false).map(String.init)
    switch f[0] {
    case \"!write\": view.field(f[1], it(f[2])).wrappedValue = f.count > 3 ? f[3] : \"\"
    case \"!return\": view.send(f[1], it(f[2]))()
    case \"!activate\": view.activate(f[1], it(f[2]))()
    case \"!tap\": view.setIndex(f[1], f[2])()
    case \"!check\": view.member(f[1], it(f[2]), choice: f[3]).wrappedValue.toggle()
    case \"!slide\": view.number(f[1], it(f[2]), from: 0).wrappedValue = Double(f[3]) ?? 0
    case \"?state\": print(\"state \\(f[1]) \\(f[2]) \\(view.states[f[1], it(f[2])].validity.rawValue)\")
    case \"?value\": print(\"value \\(f[1]) \\(f[2]) \\(view.value(f[1], it(f[2])))\")
    case \"?items\": print(\"items \\(f[1]) \\(f[2]) \\(view.items(f[1], it(f[2])).map { $0 + (view.isIndex(f[1], $0) ? \"*\" : \"\") }.joined(separator: \",\"))\")
    case \"?case\": print(\"case \\(f[1]) \\(f[2]) \\(view.selectedCase(f[1], it(f[2]), initial: f[3]))\")
    case \"?choices\": print(\"choices \\(f[1]) \\(f[2]) \\(view.choices(f[1], it(f[2])).map { $0.value + \"=\" + $0.label }.joined(separator: \",\"))\")
    case \"?submittable\": print(\"submittable \\(view.states.submittable)\")
    case \"?body\": _ = view.body; print(\"body ok\")
    default: store.apply(line: line)
    }
}
"
  "The live driver: feed lines in; !VERB the user's actions through the
   view's own helpers (each prints the controller call it makes); ?QUERY
   what the view reads. ITEM - is top level.")

;;; ── the live form ────────────────────────────────────────────────────

(defparameter +xsw1-live-body+
  "<xf:input ref='d:name'><xf:label>Name</xf:label></xf:input>
   <xf:input ref='d:age'><xf:label>Age</xf:label></xf:input>
   <xf:select1 ref='d:c'><xf:label>C</xf:label><xf:item><xf:label>X</xf:label><xf:value>x</xf:value></xf:item><xf:item><xf:label>Y</xf:label><xf:value>y</xf:value></xf:item></xf:select1>
   <xf:select ref='d:cs'><xf:label>Cs</xf:label><xf:itemset nodeset='../d:opts/d:opt'><xf:label ref='.'/><xf:value ref='.'/></xf:itemset></xf:select>
   <xf:range ref='d:n' start='0' end='10' step='1'><xf:label>N</xf:label></xf:range>
   <xf:output id='count' value='count(d:items/d:i)'><xf:label>Count</xf:label></xf:output>
   <xf:repeat id='r' nodeset='d:items/d:i'><xf:input ref='d:v'><xf:label>V</xf:label></xf:input></xf:repeat>
   <xf:trigger id='add'><xf:label>Add</xf:label><xf:insert ev:event='DOMActivate' nodeset='d:items/d:i' at='last()' position='after'/></xf:trigger>
   <xf:switch id='sw'><xf:case id='one'><xf:trigger id='next'><xf:label>Next</xf:label><xf:toggle ev:event='DOMActivate' case='two'/></xf:trigger></xf:case><xf:case id='two'><xf:output ref='d:name'/></xf:case></xf:switch>
   <xf:submit id='send' submission='s'><xf:label>Send</xf:label></xf:submit>"
  "One form with every kind the live claim moves.")

(defparameter +xsw1-live-actions+
  "!write age - 30
!activate add -
!tap r 2
!activate next -
!check cs - b
!slide n - 7
!write v 1 9
!return v 1
"
  "The user's actions, through the view's helpers.")

(defparameter +xsw1-live-calls+
  '("out setValue age 30" "out activate add" "out setIndex r 2" "out activate next"
    "out setValue cs a b" "out setValue n 7" "out setValue v@1 9")
  "The controller calls those actions make, written by hand: age is not
   incremental, so it is sent at the next activation, before it; a select
   writes its list; a field in item 1 of r is keyed v@1.")

(defparameter +xsw1-live-queries+
  "?state age -
?value count -
?items r -
?case sw - one
?choices cs -
?value cs -
?value n -
?value v 1
?submittable
?body
")

(defparameter +xsw1-live-before+
  '("state age - violated" "value count - 2" "items r - 1*,2" "case sw - one"
    "choices cs - a=a,b=b" "value cs - a" "value n - 3" "value v 1 1" "submittable false" "body ok")
  "What the view reads from the model's first snapshot: age required and
   empty in a model held to no schema is invalid (pending is a schema's
   judgement, afl-fp P5), so not submittable; r's index starts at 1
   (XForms 1.1 §9.3.3).")

(defparameter +xsw1-live-after+
  '("state age - valid" "value count - 3" "items r - 1,2*,3" "case sw - two"
    "choices cs - a=a,b=b" "value cs - a b" "value n - 7" "value v 1 9" "submittable true" "body ok")
  "What it reads from the snapshot after the calls were performed: the
   insert made a third item (XForms 1.1 §10.3) and setIndex moved the
   index to 2; the toggle selected case two (XForms 1.1 §10.6).")

(defun xsw1-snapshot (fm)
  (format nil "~{~a~%~}" (append (xf:control-state-lines fm) (xf:form-structure-lines fm))))

(defun xsw1-perform (fm call)
  "One controller CALL line (\"out VERB KEY [VALUE]\") performed on FM."
  (let* ((f (cl-ppcre:split " " call :limit 4)))
    (cond ((string= (second f) "setValue") (xf:form-controller-action fm :set-value (third f) (or (fourth f) "")))
          ((string= (second f) "activate") (xf:form-controller-action fm :activate (third f)))
          ((string= (second f) "setIndex") (xf:form-controller-action fm :set-index (third f) (parse-integer (fourth f)))))))

(defun xsw1-live-cells (exe nested &optional absent)
  "The live cells, run by EXE; or ABSENT, the facility this host lacks
   (intel-gh H1, 2026-10-22), each skipped by its name."
  (let* ((where (if nested "nested: " ""))
         (fm (handler-case (xf:make-form-model (xsw1-form (xsw1-body +xsw1-live-body+ nested)))
               (error (e) (check (format nil "xsw1 ~alive: the model (raised: ~a)" where e) t nil) nil))))
    (when fm
      (flet ((run (input) (cl-ppcre:split "\\n" (xsw1-run (list exe) (namestring (uiop:temporary-directory)) :input input))))
        (let ((before (unless absent
                        (handler-case (run (concatenate 'string (xsw1-snapshot fm) +xsw1-live-queries+ +xsw1-live-actions+))
                          (error (e) (list (format nil "raised: ~a" e)))))))
          (host-check absent (format nil "xsw1 ~alive: the view reads the model's first snapshot" where)
                      +xsw1-live-before+ (lambda () (remove-if (lambda (l) (eql 0 (search "out " l))) before)))
          (host-check absent (format nil "xsw1 ~alive: the user's actions go out as the controller's calls" where)
                      +xsw1-live-calls+ (lambda () (remove-if-not (lambda (l) (eql 0 (search "out " l))) before)))
          (host-check absent (format nil "xsw1 ~alive: each call performed on the model by FORM-CONTROLLER-ACTION" where)
                      '(t t t t t t t)
                      (lambda () (mapcar (lambda (c) (and (xsw1-perform fm c) t)) +xsw1-live-calls+)))
          (host-check absent (format nil "xsw1 ~alive: the model holds what was written" where)
                      '("30" "a b" "7" "9" "3")
                      (lambda () (list (xf:form-model-string fm "d:age") (xf:form-model-string fm "d:cs")
                                       (xf:form-model-string fm "d:n") (xf:form-model-string fm "d:items/d:i[1]/d:v")
                                       (xf:form-model-string fm "count(d:items/d:i)"))))
          (host-check absent (format nil "xsw1 ~alive: the view reads the model's next snapshot" where)
                     +xsw1-live-after+
                     (lambda () (run (concatenate 'string (xsw1-snapshot fm) +xsw1-live-queries+)))))))))

(defun xsw1-structure-cells ()
  "The feed's structure lines, written by hand from the live form as
   loaded: one owner of their spelling, STATE-LINE."
  (xi2-check "xsw1 the structure lines: choices, an output's value, items and index, an item's field, a case"
             (list (format nil "cs choices a~ca\\nb~cb" #\Tab #\Tab)
                   "count value 2" "r items 2" "r index 1"
                   "v@1 relevant true" "v@1 readonly false" "v@1 required false" "v@1 valid true"
                   "v@1 validity valid" "v@1 hint " "v@1 value 1"
                   "v@2 relevant true" "v@2 readonly false" "v@2 required false" "v@2 valid true"
                   "v@2 validity valid" "v@2 hint " "v@2 value 2"
                   "sw case one")
             (lambda () (xf:form-structure-lines (xf:make-form-model (xsw1-form +xsw1-live-body+))))))

(defun test-xquery-reader-xsw1-swiftui-emitter ()
  "intel-xsw X1 (2026-10-22): the SwiftUI emitter — every control, bound
   live to the protocol-defined controller, built by this host's Swift
   toolchain."
  (format t "~%--- XSW1: the SwiftUI emitter (every control, live) ---~%")
  (dolist (nested '(nil t))
    (loop for (kind body expected) in +xsw1-cells+
          do (let ((kind kind) (body body) (nested nested)
                   (expected (if nested (append +xsw1-nest-open+ expected +xsw1-nest-close+) expected)))
               (xi2-check (format nil "xsw1 ~a~a: its view's lines" (if nested "nested: " "") kind)
                          expected (lambda () (xsw1-form-lines (xsw1-view kind body nested)))))))
  (xsw1-structure-cells)
  (let ((sources (handler-case
                     (append (list (cons "Runtime.swift" (xf:emit-swiftui (xf:compile-form (xsw1-form +xsw1-input+)) :part :runtime))
                                   (cons "Live.swift" (xf:emit-swiftui (xf:compile-form (xsw1-form +xsw1-live-body+)) :part :view :type-prefix "XswLive"))
                                   (cons "main.swift" +xsw1-driver+))
                             (loop for nested in '(nil t)
                                   append (loop for (kind body) in +xsw1-cells+
                                                collect (cons (format nil "~a.swift" (xsw1-type-name kind nested))
                                                              (xsw1-view kind body nested)))))
                   (error (e) (check (format nil "xsw1 the sources (raised: ~a)" e) t nil) nil))))
    (when sources
      (multiple-value-bind (exe dir) (handler-case (xsw1-swift-build sources) (error (e) (format t "~&  build raised: ~a~%" e) nil))
        (unwind-protect
             ;; with no swiftc each cell below is a skip by name (intel-gh H1, 2026-10-22)
             (let ((absent (and (null exe) (null dir) "swiftc")))
               (host-check absent (format nil "xsw1 the runtime, the live view and all ~d control views build"
                                          (* 2 (length +xsw1-cells+)))
                           t (lambda () (format t "~&  xsw1 built by ~a~%" *xsw1-route*) (and exe (probe-file exe) t)))
               (when (or exe absent)
                 (dolist (nested '(nil t)) (xsw1-live-cells exe nested absent))))
          (when dir (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore)))))))
