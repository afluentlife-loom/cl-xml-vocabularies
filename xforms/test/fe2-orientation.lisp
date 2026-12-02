;;;; xforms/test/fe2-orientation.lisp — intel-fe E2 (2026-10-22): orientation
;;;; in the UI. The completion set and the recovery record reach each target
;;;; as a per-control hint, and the user's value is shown as written, kept
;;;; when invalid (docs/backlog/form-partial-validation.xhtml,
;;;; "Orientation": what is expected, what was assumed; "An invalid value
;;;; stays in place as written"; David: "even for an invalid entry you'd
;;;; want to preserve state for orientation").
;;;;
;;;; One address form, its schema urn:intel-fe-addr: street (xs:string),
;;;; postcode (xs:integer), city (xs:string) in sequence, and a required
;;;; country attribute; a required bind on street; a group bound to the
;;;; address. Each case is an instance, and the expected (KEY VALIDITY HINT
;;;; VALUE) is written from that schema and the backlog's verdicts. Each hint
;;;; is the schema's own names in the two frames "still needs: …" and
;;;; "assumed: …", never invented text:
;;;;   street only        the group still needs postcode, city (the shortest
;;;;                      completion of the sequence)
;;;;   city, no postcode  the content model admits city once postcode is
;;;;                      inserted: the group still needs @country and
;;;;                      assumed postcode, and the city says it was admitted
;;;;                      assuming postcode
;;;;   postcode "x"       invalid; no hint (nothing insertable completes it);
;;;;                      shown as written, "x"
;;;;   postcode empty     pending; still needs an integer (its type's name)
;;;;   street empty       pending only on its required bind; still needs
;;;;                      street (its own name)
;;;; Each case per target: AppKit's adapter values (KEYHint, the value key),
;;;; HTML's hint span and input value, SwiftUI's decoded MIPState.hint and
;;;; value (swiftc, where it exists); each run as written and nested in a
;;;; group.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +fe2-schema+
  "<xs:schema xmlns:xs='http://www.w3.org/2001/XMLSchema' targetNamespace='urn:intel-fe-addr' elementFormDefault='qualified'>
     <xs:element name='address'><xs:complexType>
       <xs:sequence>
         <xs:element name='street' type='xs:string'/>
         <xs:element name='postcode' type='xs:integer'/>
         <xs:element name='city' type='xs:string'/>
       </xs:sequence>
       <xs:attribute name='country' type='xs:string' use='required'/>
     </xs:complexType></xs:element>
   </xs:schema>"
  "E2's schema, inline in the model.")

(defun fe2-form (instance &key nested)
  "The address form over INSTANCE (text, in a:): a group bound to the
   address, an input per child, a required bind on street; NESTED in an
   outer group."
  (let ((body "<xf:group id='addr' ref='.'><xf:label>Address</xf:label><xf:input id='streetIn' ref='a:street'><xf:label>Street</xf:label></xf:input><xf:input id='postcodeIn' ref='a:postcode'><xf:label>Postcode</xf:label></xf:input><xf:input id='cityIn' ref='a:city'><xf:label>City</xf:label></xf:input></xf:group>"))
    (xi2-parse
     (format nil "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms' xmlns:a='urn:intel-fe-addr'><h:head><xf:model>~a<xf:instance>~a</xf:instance><xf:bind nodeset='a:street' required='true()'/></xf:model></h:head><h:body>~a</h:body></h:html>"
             +fe2-schema+ instance
             (if nested (format nil "<xf:group><xf:label>Form</xf:label>~a</xf:group>" body) body)))))

(defparameter +fe2-cases+
  ;; (LABEL INSTANCE ((KEY VALIDITY HINT [VALUE]) …))
  `(("street only: the group still needs postcode, city"
     "<a:address country='AU'><a:street>1 Main</a:street></a:address>"
     (("addr" "pending" "still needs: postcode, city")
      ("streetIn" "valid" "" "1 Main")))
    ("city with no postcode or country: the group still needs @country, assumed postcode; the city admitted assuming postcode"
     "<a:address><a:street>1 Main</a:street><a:city>Hobart</a:city></a:address>"
     (("addr" "pending" "still needs: @country; assumed: postcode")
      ("cityIn" "valid" "assumed: postcode" "Hobart")))
    ("postcode x: invalid, no hint, shown as written"
     "<a:address country='AU'><a:street>1 Main</a:street><a:postcode>x</a:postcode><a:city>Hobart</a:city></a:address>"
     (("postcodeIn" "invalid" "" "x")
      ("addr" "valid" "")))
    ("postcode empty: pending, still needs integer"
     "<a:address country='AU'><a:street>1 Main</a:street><a:postcode/><a:city>Hobart</a:city></a:address>"
     (("postcodeIn" "pending" "still needs: integer" "")))
    ("street empty and required: pending, still needs street"
     "<a:address country='AU'><a:street/><a:postcode>7000</a:postcode><a:city>Hobart</a:city></a:address>"
     (("streetIn" "pending" "still needs: street" "")))
    ("a value with a newline and a backslash: shown as written"
     "<a:address country='AU'><a:street>1&#10;Main\\St</a:street><a:postcode>7000</a:postcode><a:city>Hobart</a:city></a:address>"
     (("streetIn" "valid" "" ,(format nil "1~%Main\\St")))))
  "E2's cases: an instance each, and what each named control shows.")

(defparameter +fe2-swift-driver+
  "var s = FormStates()
var label = \"\"
func shown(_ t: String) -> String { t.replacingOccurrences(of: \"\\n\", with: \"<NL>\") }
func flush() {
    if label.isEmpty { return }
    for k in s.states.keys.sorted() {
        print(\"\\(label)|\\(k)|\\(s[k].validity.rawValue)|\\(shown(s[k].hint))|\\(shown(s.values[k] ?? \"\"))\")
    }
}
while let line = readLine() {
    if line.hasPrefix(\"#\") { flush(); label = String(line.dropFirst()); s = FormStates() }
    else { s.apply(line: line) }
}
flush()
"
  "A main.swift printing each control's decoded LABEL|KEY|VALIDITY|HINT|VALUE,
   a newline shown as <NL>.")

(defun fe2-swift-validity (v) (if (string= v "invalid") "violated" v))

(defun fe2-shown (text) (cl-ppcre:regex-replace-all "\\n" text "<NL>"))

(defun fe2-case-cells (where nested)
  (let ((swift-cases '()) (swift-expected '()))
    (loop for (label instance expected) in +fe2-cases+
          for i from 1
          do (let* ((label label)
                    (fm (handler-case (xf:make-form-model (fe2-form instance :nested nested)) (error () nil)))
                    (ir (handler-case (xf:compile-form (fe2-form instance :nested nested)) (error () nil)))
                    (manifest (and ir (ignore-errors (xi2-parse (xf:emit-appkit ir :output :manifest :class-prefix "Fa")))))
                    (html (and ir fm (ignore-errors (xi2-parse (xf:emit-html ir :states (xf:control-states-document fm)))))))
               (when fm
                 (push (cons (format nil "c~d" i) (xf:control-state-lines fm)) swift-cases))
               (dolist (e expected)
                 (destructuring-bind (key validity hint &optional (value nil value-p)) e
                   (xi2-check (format nil "fe2 ~a~a: ~a's validity and hint, the model's" where label key)
                              (list validity hint)
                              (lambda () (let ((s (find key (xf:control-states fm) :key (lambda (s) (getf s :key)) :test #'equal)))
                                           (list (xf:validity-name (getf s :validity)) (getf s :hint)))))
                   (xi2-check (format nil "fe2 ~aAppKit ~a: ~aHint~:[~; and the value key~]" where label key value-p)
                              (append (list (cons (format nil "~aHint" key) hint))
                                      (and value-p (list (cons key value))))
                              (lambda () (let ((values (xf:appkit-state-values fm manifest)))
                                           (append (list (assoc (format nil "~aHint" key) values :test #'equal))
                                                   (and value-p (list (assoc key values :test #'equal))))))
                              :test #'equal)
                   (xi2-check (format nil "fe2 ~aHTML ~a: ~a's hint span~:[~; and its value as written~]" where label key value-p)
                              (append (list hint) (and value-p (list value)))
                              (lambda () (append (xi2-strings (format nil "string(//*[@data-xf-key = '~a']/*:span[@class = 'xforms-hint'])" key) html)
                                                 (and value-p (xi2-strings (format nil "string(//*:input[@id = '~a']/@value)" key) html)))))
                   (push (format nil "c~d|~a|~a|~a|~a" i key (fe2-swift-validity validity) (fe2-shown hint) (fe2-shown (or value "")))
                         swift-expected)
                   (push (list (format nil "fe2 ~aSwiftUI ~a: ~a decoded" where label key) (format nil "c~d|~a|" i key))
                         swift-expected)))))
    ;; SwiftUI: the emitted FormStates decodes each case's snapshot lines
    ;; each skipped by name where this host has no swiftc (intel-gh H1, 2026-10-22)
    (let* ((absent (fe1-absent "swiftc"))
           (ir (xf:compile-form (fe2-form (second (first +fe2-cases+)) :nested nested)))
           (out (unless absent
                  (handler-case (fe1-swift-decode (xf:emit-swiftui ir :type-prefix "Fa") (reverse swift-cases) :driver +fe2-swift-driver+)
                    (error (e) (list (format nil "raised: ~a" e)))))))
      ;; SWIFT-EXPECTED, reversed: each expected line, then its (NAME PREFIX)
      (loop for (cell named) on (reverse swift-expected) by #'cddr
            do (destructuring-bind (name prefix) named
                 (let ((cell cell) (prefix prefix))
                   (host-check absent name cell
                               (lambda () (find-if (lambda (l) (eql 0 (search prefix l))) out)))))))))

(defun fe2-static-cells (where nested)
  (let* ((ir (xf:compile-form (fe2-form (second (first +fe2-cases+)) :nested nested)))
         (xib (xi2-parse (xf:emit-appkit ir :class-prefix "Fa")))
         (manifest (xi2-parse (xf:emit-appkit ir :output :manifest :class-prefix "Fa"))))
    (xi2-check (format nil "fe2 ~aAppKit: the bound group's label and each field show the hint as toolTip" where)
               '("textField toolTip <- objectController selection.addrHint"
                 "textField textColor <- objectController selection.streetInValidity XFormsValidityColor"
                 "textField toolTip <- objectController selection.streetInHint"
                 "textField value <- objectController selection.streetIn"
                 "textField textColor <- objectController selection.postcodeInValidity XFormsValidityColor"
                 "textField toolTip <- objectController selection.postcodeInHint"
                 "textField value <- objectController selection.postcodeIn"
                 "textField textColor <- objectController selection.cityInValidity XFormsValidityColor"
                 "textField toolTip <- objectController selection.cityInHint"
                 "textField value <- objectController selection.cityIn"
                 "objectController contentObject <- owner self.model")
               (lambda () (xi2-bindings xib)))
    (xi2-check (format nil "fe2 ~aAppKit: the manifest's hint keys" where)
               '("addrHint" "streetInHint" "postcodeInHint" "cityInHint")
               (lambda () (xi2-strings "//key[@serves = 'hint']/string(@name)" manifest)))
    (xi2-check (format nil "fe2 ~aAppKit: the manifest is valid; emitter-rules.sch and emitter-validity-rules.sch find nothing" where)
               '(t nil nil)
               (lambda () (list (xi2-manifest-valid-p manifest) (xi2-findings xib) (fe1-validity-findings xib))))
    (xi2-check (format nil "fe2 ~aSwiftUI: the group's label is styled by its state, so its hint shows" where)
               (append (and nested '("Text(\"Form\").font(.headline).xformsValidity(states[\"group\"])"))
                       '("Text(\"Address\").font(.headline).xformsValidity(states[\"addr\"])"))
               (lambda () (mapcar (lambda (l) (string-trim " " l))
                                  (remove-if-not (lambda (l) (search "font(.headline)" l))
                                                 (cl-ppcre:split "\\n" (xf:emit-swiftui ir :part :view :type-prefix "Fa"))))))))

(defun fe2-unit-cells ()
  "The wording's one owner, on items written from the backlog's completion
   items: the schema's names only."
  (loop for (label item words) in
        '(("an element: its local name" (:element "urn:intel-fe-addr" "postcode") "postcode")
          ("an attribute: @ and its name" (:attribute "" "country") "@country")
          ("an empty value its type needs filled: the type's name" (:value "http://www.w3.org/2001/XMLSchema" "integer") "integer")
          ("a wildcard: *" (:any :any) "*"))
        do (let ((item item))
             (xi2-check (format nil "fe2 completion words: ~a" label) words
                        (lambda () (xf:completion-item-words item)))))
  (xi2-check "fe2 the hint's two frames, joined by ; and nothing else"
             '("still needs: postcode, city" "assumed: postcode" "still needs: @country; assumed: postcode" "")
             (lambda () (mapcar #'xf:orientation-hint
                                '((:needs ("postcode" "city")) (:assumed ("postcode"))
                                  (:needs ("@country") :assumed ("postcode")) ()))))
  (xi2-check "fe2 a hint or value line escapes \\ and newline so one entry is one line"
             (format nil "k value 1\\nMain\\\\St")
             (lambda () (xf:state-line "k" :value (format nil "1~%Main\\St"))))
  ;; a skip by name where this host has no osascript (intel-gh H1, 2026-10-22)
  (host-check (fe1-absent "osascript") "fe2 HTML's feed client unescapes the value line to the value as written (JXA)"
              (format nil "1<NL>Main\\St")
              (lambda ()
                (let ((script (first (xi2-strings "string(//*:script)" (xi2-parse (xf:emit-html (xf:compile-form (fe2-form (second (first +fe2-cases+))))))))))
                  (string-trim '(#\Newline #\Space)
                               (uiop:run-program (list "osascript" "-l" "JavaScript" "-e"
                                                       (format nil "~a~%xformsUnescape(~a).replace(/\\n/g, \"<NL>\")"
                                                               script (fe1-js-string "1\\nMain\\\\St")))
                                                 :output :string))))))

(defun test-xquery-reader-fe2-orientation ()
  "intel-fe E2 (2026-10-22): the completion set and the recovery reach each
   target as a per-control hint worded from the schema's names; the value is
   shown as written, kept when invalid."
  (format t "~%--- FE2: orientation in the UI (form partial validation) ---~%")
  (fe2-unit-cells)
  (dolist (nested '(nil t))
    (let ((where (if nested "nested: " "")))
      (fe2-static-cells where nested)
      (fe2-case-cells where nested))))
