;;;; xforms/test/fe1-compiler-targets.lisp — intel-fe E1 (2026-10-22): the
;;;; compiler targets carry pending as distinct from invalid
;;;; (docs/backlog/form-partial-validation.xhtml, "What the emitters would
;;;; need"; afl-fp P5's per-node :VALIDITY and its change feed).
;;;;
;;;; One schema form (urn:intel-fe-person: a person's name, then an integer
;;;; age), judged with its age empty (pending: only filling it in would make
;;;; it valid), "x" (invalid: no insertion makes "x" an integer) and "30"
;;;; (valid); each cell run as written and nested in a group. Per target and
;;;; per state:
;;;;   AppKit   the adapter's KVC values the manifest names (KEYValidity:
;;;;            valid / pending / invalid; KEYSubmittable), the .xib's
;;;;            textColor binding through XFormsValidityColor and the submit
;;;;            button's enabled binding, written by hand;
;;;;   SwiftUI  the emitted FormStates decoding the model's own state lines
;;;;            and change feed, compiled and run by swiftc where it exists
;;;;            (.valid / .pending / .violated);
;;;;   HTML     the page rendered with the model's state: one of
;;;;            xforms-valid / -pending / -invalid, aria-invalid for invalid
;;;;            only, aria-required for pending; and its feed client's
;;;;            decoder, run by JXA (osascript) where it exists.
;;;; The expected values are written from the backlog's three verdicts and
;;;; WAI-ARIA 1.2's aria-invalid ("the value entered by the user has failed
;;;; validation"), never read from an emitter. emitter-validity-rules.sch
;;;; runs over every artefact, and is shown live on artefacts broken one
;;;; rule at a time.

;; HARNESS-OS (internal record of 2026-12-15): the harness's operating-system needs, in Lisp
(eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "../../tools/load-without-reload.lisp" #.(cl:or cl:*compile-file-truename* cl:*load-truename*)))
  (cl:funcall (cl:find-symbol "LOAD-WITHOUT-RELOAD" "LOAD-WITHOUT-RELOAD") "cl-xml-vocabularies/harness-os"))

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +fe1-schema+
  "<xs:schema xmlns:xs='http://www.w3.org/2001/XMLSchema' targetNamespace='urn:intel-fe-person' elementFormDefault='qualified'>
     <xs:element name='person'><xs:complexType><xs:sequence>
       <xs:element name='name' type='xs:string'/>
       <xs:element name='age' type='xs:integer'/>
     </xs:sequence></xs:complexType></xs:element>
   </xs:schema>"
  "E1's schema, inline in the model.")

(defun fe1-form (age &key nested (schema t))
  "The person form, its age AGE, its controls top level or NESTED in a
   group: a required name, an age, a submit."
  (let ((body "<xf:input id='nameIn' bind='name'><xf:label>Name</xf:label></xf:input><xf:input id='ageIn' bind='age'><xf:label>Age</xf:label></xf:input><xf:submit id='send' submission='s'><xf:label>Send</xf:label></xf:submit>"))
    (xi2-parse
     (format nil "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms' xmlns:p='urn:intel-fe-person'><h:head><xf:model>~a<xf:instance><p:person><p:name>Ann</p:name><p:age>~a</p:age></p:person></xf:instance><xf:bind id='name' nodeset='p:name' required='true()'/><xf:bind id='age' nodeset='p:age'/><xf:submission id='s'/></xf:model></h:head><h:body>~a</h:body></h:html>"
             (if schema +fe1-schema+ "") age
             (if nested (format nil "<xf:group><xf:label>Person</xf:label>~a</xf:group>" body) body)))))

(defparameter +fe1-states+
  ;; (STATE AGE SUBMITTABLE)
  '(("pending" "" nil)
    ("invalid" "x" nil)
    ("valid" "30" t))
  "The three states of the age, the value that makes each, and whether the
   form may be submitted.")

(defvar *fe1-validity-rules* nil "emitter-validity-rules.sch compiled, once.")

(defun fe1-validity-findings (doc)
  "The ids of every failed assert of xforms/data/emitter-validity-rules.sch
   over DOC."
  (unless *fe1-validity-rules*
    (setf *fe1-validity-rules* (cl-xml-vocabularies/schematron:compile-schematron
                                (asdf:system-relative-pathname "cl-xml-vocabularies-xforms"
                                                               "data/emitter-validity-rules.sch"))))
  (xi2-strings "//(*:failed-assert | *:successful-report)/string(@id)"
               (cl-xml-vocabularies/schematron:validate *fe1-validity-rules* doc)))

(defun fe1-html-control (html key)
  "KEY's control on the page HTML: (VALIDITY-CLASS ARIA-REQUIRED
   ARIA-INVALID), each \"\" when absent."
  (xi2-strings (format nil "let $d := //*:div[@data-xf-key = '~a'] return
                            (string-join(tokenize($d/@class, '\\s+')[starts-with(., 'xforms-')][. = ('xforms-valid', 'xforms-pending', 'xforms-invalid')], ' '),
                             string($d//@aria-required), string($d//@aria-invalid))" key)
               html))

(defun fe1-html-submit (html)
  (first (xi2-strings "string(//*:button[@type = 'submit']/@disabled)" html)))

;;; ── the decoders, run by the target's own toolchain ─────────────────

(defvar *fe1-hidden-tools* '()
  "Tool names FE1-TOOL answers NIL for, though they are on this host: how the
   GH1 population pin runs a suite as a host without swiftc or osascript
   would (intel-gh H1, 2026-10-22).")

(defun fe1-tool (name)
  "The path of the tool NAME on this host, or NIL — NIL too when NAME is in
   *FE1-HIDDEN-TOOLS*, as on a host without it (intel-gh H1, 2026-10-22).
   Found on PATH in Lisp (HARNESS-OS:FIND-PROGRAM, internal record of 2026-12-15), not by which(1)."
  (let ((p (and (not (member name *fe1-hidden-tools* :test #'string=))
                (harness-os:find-program name))))
    (and p (uiop:native-namestring p))))

(defun fe1-absent (name)
  "NIL when the tool NAME is on this host, else NAME: the facility HOST-CHECK
   skips a cell that needs it for (intel-gh H1, 2026-10-22)."
  (unless (fe1-tool name) name))

(defparameter +fe1-swift-driver+
  "var s = FormStates()
var label = \"\"
func flush() {
    if label.isEmpty { return }
    for k in s.states.keys.sorted() { print(\"\\(label) \\(k) \\(s[k].validity.rawValue)\") }
    print(\"\\(label) submittable \\(s.submittable)\")
}
while let line = readLine() {
    if line.hasPrefix(\"#\") { flush(); label = String(line.dropFirst()); s = FormStates() }
    else { s.apply(line: line) }
}
flush()
"
  "A main.swift that decodes cases of state lines, each after a #LABEL line,
   and prints each control's validity and the form's submittability.")

(defun fe1-swift-decode (swift cases &key (driver +fe1-swift-driver+))
  "Compile SWIFT (the emitted runtime and views) with DRIVER, a main.swift, and
   decode CASES ((LABEL LINE …) …): the printed lines, or NIL when no
   swiftc is here."
  (when (fe1-tool "swiftc")
    (let ((dir (uiop:ensure-directory-pathname
                (merge-pathnames (format nil "intel-fe-swift-~d-~d/" (get-universal-time) (random 1000000))
                                 (uiop:temporary-directory)))))
      (ensure-directories-exist dir)
      (unwind-protect
           (let ((form (merge-pathnames "form.swift" dir)) (main (merge-pathnames "main.swift" dir))
                 (exe (merge-pathnames "fe" dir)))
             (with-open-file (o form :direction :output :if-exists :supersede) (write-string swift o))
             (with-open-file (o main :direction :output :if-exists :supersede) (write-string driver o))
             (uiop:run-program (list "swiftc" "-o" (namestring exe) (namestring form) (namestring main))
                               :output :string :error-output :string)
             (cl-ppcre:split "\\n"
                             (uiop:run-program (list (namestring exe)) :output :string
                                               :input (make-string-input-stream
                                                       (format nil "~{#~a~%~{~a~%~}~}" (loop for (l . lines) in cases collect l collect lines))))))
        (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore)))))

(defun fe1-js-string (s)
  (format nil "\"~a\"" (cl-ppcre:regex-replace-all "([\"\\\\])" s "\\\\\\1")))

(defun fe1-js-decode (html key lines)
  "The page HTML's feed client's xformsValidity run by JXA over LINES for
   KEY's control, from valid: its validity after them, or NIL when no
   osascript is here."
  (when (fe1-tool "osascript")
    (let ((script (first (xi2-strings "string(//*:script)" html))))
      (string-trim '(#\Newline #\Space)
                   (uiop:run-program
                    (list "osascript" "-l" "JavaScript" "-e"
                          (format nil "~a~%var v = \"valid\"; [~{~a~^, ~}].forEach(function (l) { var f = l.split(\" \"); if (f[0] === ~a) v = xformsValidity(v, f[1], f.slice(2).join(\" \")); }); v"
                                  script (mapcar #'fe1-js-string lines) (fe1-js-string key)))
                    :output :string)))))

;;; ── the suite ────────────────────────────────────────────────────────

(defparameter +fe1-bindings+
  '("textField textColor <- objectController selection.nameInValidity XFormsValidityColor"
    "textField toolTip <- objectController selection.nameInHint"
    "textField value <- objectController selection.nameIn"
    "textField textColor <- objectController selection.ageInValidity XFormsValidityColor"
    "textField toolTip <- objectController selection.ageInHint"
    "textField value <- objectController selection.ageIn"
    "button enabled <- owner sendSubmittable"
    "objectController contentObject <- owner self.model")
  "The person form's .xib bindings, written by hand: a text field's validity
   through the validity transformer (a schema-held model's every field; a
   required bind's), and its hint as its toolTip (E2), the submit's enabling
   from File's Owner.")

(defparameter +fe1-classes+
  '("owner FeOwner: model=model xformsSourceHash=runtime-attribute sendSubmittable=submittable"
    "model FeModel: nameIn=value nameInHint=hint nameInValidity=validity ageIn=value ageInHint=hint ageInValidity=validity"))

(defun fe1-ir (age nested &key (schema t))
  (xf:compile-form (fe1-form age :nested nested :schema schema)))

(defun fe1-model (age nested)
  (xf:make-form-model (fe1-form age :nested nested)))

(defun fe1-static-cells (where nested)
  (let* ((ir (fe1-ir "" nested))
         (xib (xi2-parse (xf:emit-appkit ir :class-prefix "Fe")))
         (manifest (xi2-parse (xf:emit-appkit ir :output :manifest :class-prefix "Fe"))))
    (xi2-check (format nil "fe1 ~aAppKit: the .xib binds each field's validity through XFormsValidityColor and the submit's enabled to KEYSubmittable" where)
               +fe1-bindings+ (lambda () (xi2-bindings xib)))
    (xi2-check (format nil "fe1 ~aAppKit: the manifest's state keys, validity and submittable" where)
               +fe1-classes+ (lambda () (xi2-classes manifest)))
    (xi2-check (format nil "fe1 ~aAppKit: the transformer gives valid, pending and invalid three colours" where)
               '("valid controlTextColor" "pending placeholderTextColor" "invalid systemRedColor")
               (lambda () (xi2-strings "//transformer[@name = 'XFormsValidityColor']/map/concat(@validity, ' ', @colour)" manifest)))
    (xi2-check (format nil "fe1 ~aAppKit: the manifest is valid against appkit-manifest.rnc" where) t
               (lambda () (xi2-manifest-valid-p manifest)))
    (xi2-check (format nil "fe1 ~aAppKit: emitter-rules.sch finds nothing" where) nil
               (lambda () (xi2-findings xib)))
    (xi2-check (format nil "fe1 ~aAppKit: emitter-validity-rules.sch finds nothing in the .xib or the manifest" where) '(nil nil)
               (lambda () (list (fe1-validity-findings xib) (fe1-validity-findings manifest))))
    (xi2-check (format nil "fe1 ~aAppKit: no schema and no bind deciding validity: no validity key" where) nil
               (lambda () (xi2-strings "//key[@serves = 'validity']/string(@name)"
                                       (xi2-parse (xf:emit-appkit (xf:compile-form
                                                                   (xi2-form +xi2-car-model+ (third (nth 0 +xi2-cells+))))
                                                                  :output :manifest)))))
    (xi2-check (format nil "fe1 ~aAppKit: no schema, a required bind: that field's validity alone" where) '("nameInValidity")
               (lambda () (xi2-strings "//key[@serves = 'validity']/string(@name)"
                                       (xi2-parse (xf:emit-appkit (fe1-ir "" nested :schema nil) :output :manifest :class-prefix "Fe")))))
    (xi2-check (format nil "fe1 ~aSwiftUI: Validity's three cases, decoded from the feed's spelling" where)
               '("case valid, pending, violated" "case \"valid\": self = .valid" "case \"pending\": self = .pending" "case \"invalid\": self = .violated")
               (lambda () (let ((swift (xf:emit-swiftui ir :type-prefix "Fe")))
                            (remove-if-not (lambda (s) (search s swift))
                                           '("case valid, pending, violated" "case \"valid\": self = .valid" "case \"pending\": self = .pending" "case \"invalid\": self = .violated")))))
    (xi2-check (format nil "fe1 ~aSwiftUI: each field styled by its state, the submit disabled unless submittable" where)
               '("TextField(\"Name\", text: field(\"nameIn\")).xformsValidity(states[\"nameIn\"])"
                 "TextField(\"Age\", text: field(\"ageIn\")).xformsValidity(states[\"ageIn\"])"
                 ;; the submit activates through the controller (intel-xsw X1, 2026-10-22)
                 "Button(\"Send\", action: activate(\"send\")).disabled(!states.submittable)")
               (lambda () (mapcar (lambda (l) (string-trim " " l))
                                  (remove-if-not (lambda (l) (or (search "TextField(" l) (search "Button(" l)))
                                                 (cl-ppcre:split "\\n" (xf:emit-swiftui ir :part :view :type-prefix "Fe"))))))))

(defun fe1-state-cells (where nested)
  (loop for (state age submittable) in +fe1-states+
        do (let ((state state) (age age) (submittable submittable))
             (xi2-check (format nil "fe1 ~aAppKit ~a: the adapter's KVC values" where state)
                        `(("sendSubmittable" . ,submittable) ("nameInValidity" . "valid") ("ageInValidity" . ,state))
                        (lambda ()
                          (let ((fm (fe1-model age nested)))
                            ;; the validity and submittable keys: the hints and
                            ;; values are E2's (fe2-orientation.lisp)
                            (remove-if-not (lambda (kv) (or (search "Validity" (car kv)) (search "Submittable" (car kv))))
                                           (xf:appkit-state-values fm (xi2-parse (xf:emit-appkit (fe1-ir age nested) :output :manifest :class-prefix "Fe")))))))
             (let ((html (ignore-errors (let ((fm (fe1-model age nested)))
                                          (xi2-parse (xf:emit-html (fe1-ir age nested) :states (xf:control-states-document fm))))))
                   (expected (cond ((string= state "pending") '("xforms-pending" "true" ""))
                                   ((string= state "invalid") '("xforms-invalid" "" "true"))
                                   (t '("xforms-valid" "" "")))))
               (xi2-check (format nil "fe1 ~aHTML ~a: the age's class, aria-required, aria-invalid" where state) expected
                          (lambda () (fe1-html-control html "ageIn")))
               (xi2-check (format nil "fe1 ~aHTML ~a: the required name is valid and aria-required" where state)
                          '("xforms-valid" "true" "") (lambda () (fe1-html-control html "nameIn")))
               (xi2-check (format nil "fe1 ~aHTML ~a: the submit is ~:[disabled~;enabled~]" where state submittable)
                          (if submittable "" "disabled") (lambda () (fe1-html-submit html)))
               (xi2-check (format nil "fe1 ~aHTML ~a: emitter-validity-rules.sch finds nothing" where state) nil
                          (lambda () (fe1-validity-findings html)))))))

(defun fe1-feed-cases (nested)
  "The age edited \"\" (as loaded) → \"x\" → \"30\" → \"\": after each step,
   (LABEL LINES EXPECTED-VALIDITY): the snapshot's lines and each batch's,
   and the validity a fresh judgement of the same instance gives."
  (let* ((fm (fe1-model "" nested))
         (lines (xf:control-state-lines fm))
         (cases (list (list "loaded" lines (xf:validity-name (getf (find "ageIn" (xf:control-states fm) :key (lambda (s) (getf s :key)) :test #'equal) :validity))))))
    (dolist (v '("x" "30" ""))
      (xf:form-model-set-value fm v "age")
      (setf lines (append lines (xf:feed-batch-lines fm (car (last (xf:form-model-changes fm))))))
      (push (list (format nil "after-~a" (if (string= v "") "empty" v)) lines
                  (xf:validity-name (getf (find "ageIn" (xf:control-states (fe1-model v nested)) :key (lambda (s) (getf s :key)) :test #'equal) :validity)))
            cases))
    (reverse cases)))

(defun fe1-feed-cells (where nested)
  (let ((cases (handler-case (fe1-feed-cases nested) (error (e) (list (list :error (princ-to-string e)))))))
    (xi2-check (format nil "fe1 ~athe edits' fresh judgements: pending, invalid, valid, pending" where)
               '("pending" "invalid" "valid" "pending") (lambda () (mapcar #'third cases)))
    ;; SwiftUI: the emitted FormStates decodes the same lines to the fresh judgement
    ;; each skipped by name where this host has no swiftc (intel-gh H1, 2026-10-22)
    (let* ((absent (fe1-absent "swiftc"))
           (out (unless absent
                  (handler-case (fe1-swift-decode (xf:emit-swiftui (fe1-ir "" nested) :type-prefix "Fe")
                                                  (mapcar (lambda (c) (cons (first c) (second c))) cases))
                    (error (e) (list (format nil "raised: ~a" e)))))))
      (dolist (c cases)
        (let ((c c))
          (host-check absent (format nil "fe1 ~aSwiftUI decodes the feed ~a: the age is .~a, as a fresh judgement" where (first c) (third c))
                      (list (format nil "~a ageIn ~a" (first c) (if (string= (third c) "invalid") "violated" (third c)))
                            (format nil "~a submittable ~:[false~;true~]" (first c) (string= (third c) "valid")))
                      (lambda () (remove-if-not (lambda (l) (and (eql 0 (search (format nil "~a " (first c)) l))
                                                                 (or (search " ageIn " l) (search " submittable " l))))
                                                out))))))
    ;; HTML: the feed client's decoder, by JXA
    (let ((html (xi2-parse (xf:emit-html (fe1-ir "" nested))))
          (absent (fe1-absent "osascript")))
      (dolist (c cases)
        (let ((c c))
          (host-check absent (format nil "fe1 ~aHTML's feed client decodes the feed ~a: the age is ~a, as a fresh judgement" where (first c) (third c))
                      (third c) (lambda () (fe1-js-decode html "ageIn" (second c)))))))))

(defun fe1-live-rule-cells ()
  "emitter-validity-rules.sch is live: each rule found on an artefact broken
   one rule at a time — pending collapsed into invalid."
  (let* ((ir (fe1-ir "" nil))
         (xib (xf:emit-appkit ir :class-prefix "Fe"))
         (manifest (xf:emit-appkit ir :output :manifest :class-prefix "Fe"))
         (html (xf:emit-html ir :states (xf:control-states-document (fe1-model "" nil)))))
    (loop for (label text from to expected) in
          `(("V1: a validity binding without its transformer" ,xib
             "(?s)(keyPath=\"selection.ageInValidity\"[^>]*>)\\s*<dictionary.*?</dictionary>" "\\1" ("V1-validity-transformer"))
            ("V2: pending given invalid's colour" ,manifest
             "colour=\"placeholderTextColor\"" "colour=\"systemRedColor\"" ("V2-pending-colour"))
            ("V3: a pending field announced aria-invalid" ,html
             "(id=\"ageIn\"[^>]*aria-required=\"true\") ?/>" "\\1 aria-invalid=\"true\"/>" ("V3-pending-not-invalid"))
            ("V4: a substrate styling invalid and not pending"
             "<substrate target=\"html\"><rule state=\"invalid\"><declare name=\"outline\" value=\"red\"/></rule></substrate>"
             "^$" "" ("V4-pending-style")))
          do (let ((text text) (from from) (to to))
               (xi2-check (format nil "fe1 emitter-validity-rules.sch is live: ~a is found" label) expected
                          (lambda () (fe1-validity-findings (xi2-parse (cl-ppcre:regex-replace-all from text to))))))))
  (dolist (name '("html.xml" "html-override.xml"))
    (let ((name name))
      (xi2-check (format nil "fe1 the substrate ~a declares a pending style wherever an invalid one (V4)" name) nil
                 (lambda () (fe1-validity-findings
                             (xi2-parse (uiop:read-file-string
                                         (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" (format nil "substrate/~a" name))))))))))

(defun test-xquery-reader-fe1-compiler-targets ()
  "intel-fe E1 (2026-10-22): the AppKit, SwiftUI and HTML targets carry
   pending as distinct from invalid, from the model's per-node state and its
   change feed."
  (format t "~%--- FE1: the compiler targets carry pending (form partial validation) ---~%")
  (dolist (nested '(nil t))
    (let ((where (if nested "nested: " "")))
      (fe1-static-cells where nested)
      (fe1-state-cells where nested)
      (fe1-feed-cells where nested)))
  (fe1-live-rule-cells)
  ;; a skip, not a pass, where there is no swiftc (intel-gh H1, 2026-10-22)
  (host-check (fe1-absent "swiftc") "fe1 SwiftUI: the emitted runtime and both forms' views typecheck (swiftc)" t
              (lambda ()
                (let ((out (fe1-swift-decode (format nil "~a~%~a" (xf:emit-swiftui (fe1-ir "" nil) :type-prefix "Fe")
                                                     (xf:emit-swiftui (fe1-ir "" t) :part :view :type-prefix "FeNested"))
                                             '(("typecheck")))))
                  (and (member "typecheck submittable true" out :test #'string=) t)))))
