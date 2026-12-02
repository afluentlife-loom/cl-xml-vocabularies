;;;; xforms/test/xf5-model-catalogue.lisp — XF Q5: the XForms 1.1 model-level
;;;; catalogue (xforms/data/) and its runner stub (xforms/tools/).
;;;;
;;;; Written 2026-10-15 in a session that stopped before committing
;;;; (worktree intel-xfq, appended to test/xqueryx-tests.lisp there); carried
;;;; into xforms/ 2026-10-16 (XL3), every cell kept. Inline forms only: the
;;;; suite's files are the runner's, not the pins', and the suite is an
;;;; OPTIONAL corpus a gate host may not hold.

(in-package #:cl-xml-vocabularies-xforms/test)

(defun xf5-runner ()
  "XF Q5 (2026-10-15): load the runner stub once — a tool, not a system
   (xforms/tools/xforms11-runner.lisp), found beside this system."
  (unless (find-package "XFORMS11-RUNNER")
    (load (asdf:system-relative-pathname "cl-xml-vocabularies-xforms" "tools/xforms11-runner.lisp"))))

(defun xf5-form (model &key (instance "<r><a><b>x</b></a><c/><n>3</n><w> 1 </w></r>") extra)
  "XF Q5: an inline XForms 1.1 form — one model holding INSTANCE then MODEL
   (binds, actions), then EXTRA (more models): the shape of the suite's
   forms. Test prefix ex: is urn:intel-xfq-ex."
  (format nil "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms' xmlns:ev='http://www.w3.org/2001/xml-events' xmlns:xsd='http://www.w3.org/2001/XMLSchema' xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance' xmlns:ex='urn:intel-xfq-ex'><h:head><xf:model><xf:instance>~a</xf:instance>~a</xf:model>~a</h:head><h:body/></h:html>"
          instance model (or extra "")))

(defun xf5-outcomes (form scenario)
  "XF Q5: each check of SCENARIO (catalogue <scenario> content) on FORM, as
   the runner stub judges it: :PASS, :FAIL or (:WAITS REASON); (:ERROR
   MESSAGE) when the stub itself raised."
  (handler-case
      (mapcar (lambda (c)
                (destructuring-bind (outcome &optional detail) (second c)
                  (if (eq outcome :not-run) (list :not-run detail) outcome)))
              (rest (uiop:symbol-call
                     :xforms11-runner :check-inline form
                     (format nil "<case id='t' path='t' section='6' title='t'><criterion>t</criterion><scenario>~a</scenario></case>"
                             scenario))))
    (error (e) (list :error (princ-to-string e)))))

(defparameter +xf5-cells+
  '(;; XForms 1.1 §6.1.2 readonly: "If any ancestor node evaluates to true,
    ;; this value is treated as true. Otherwise, the local value is used."
    ("readonly inherited over a local false()"
     "<xf:bind nodeset='/r/a' readonly='true()'/><xf:bind nodeset='/r/a/b' readonly='false()'/>"
     "<node ref='/r/a/b' readonly='true'/><node ref='/r/c' readonly='false'/><node ref='/r/a/b' readonly='false'/>"
     (:pass :pass :fail))
    ;; the local value alone: readonly='false()' is false (the engine's
    ;; xs:boolean is :FALSE, a true Lisp value — read as one, it was true)
    ("readonly='false()' is false"
     "<xf:bind nodeset='/r/c' readonly='false()'/>"
     "<node ref='/r/c' readonly='false'/><node ref='/r/c' readonly='true'/>"
     (:pass :fail))
    ;; XForms 1.1 §6.1.4 relevant: "If any ancestor node evaluates to XPath
    ;; false, this value is treated as false."
    ("relevant inherited"
     "<xf:bind nodeset='/r/a' relevant='false()'/>"
     "<node ref='/r/a/b' relevant='false'/><node ref='/r/c' relevant='true'/><node ref='/r/a/b' relevant='true'/>"
     (:pass :pass :fail))
    ;; XForms 1.1 §7.2: a nested bind's nodeset is evaluated with each node
    ;; of its parent bind's as context
    ("nested bind in its parent's context"
     "<xf:bind nodeset='/r/a'><xf:bind nodeset='b' readonly='true()'/></xf:bind>"
     "<node ref='/r/a/b' readonly='true'/><node ref='/r/a' readonly='false'/>"
     (:pass :pass))
    ;; XForms 1.1 §13: valid iff "the constraint model item property is true,
    ;; the value is non-empty if the required model item property is true, and
    ;; the node satisfies all applicable XML Schema definitions"
    ("required and empty is invalid"
     "<xf:bind nodeset='/r/c' required='true()'/>"
     "<node ref='/r/c' required='true' valid='false'/><node ref='/r/n' required='false' valid='true'/>"
     (:pass :pass))
    ("constraint false is invalid"
     "<xf:bind nodeset='/r/n' constraint='. &gt; 5'/>"
     "<node ref='/r/n' valid='false'/><node ref='/r/n' valid='true'/>"
     (:pass :fail))
    ("a built-in type by bind"
     "<xf:bind nodeset='/r/n' type='xsd:integer'/><xf:bind nodeset='/r/a/b' type='xsd:integer'/>"
     "<node ref='/r/n' valid='true'/><node ref='/r/a/b' valid='false'/>"
     (:pass :pass))
    ("a built-in type by xsi:type"
     "" "<node ref='/r/m' valid='true'/><node ref='/r/y' valid='false'/>"
     (:pass :pass)
     "<r><m xsi:type='xsd:gMonth'>--04</m><y xsi:type='xsd:gYear'>x</y></r>")
    ;; XForms 1.1 §5.2's datatypes admit the empty string (XF2, 2026-10-18:
    ;; the FormModel judges them; the stub waited)
    ("an XForms datatype: email admits the empty string"
     "<xf:bind nodeset='/r/c' type='xf:email'/>"
     "<node ref='/r/c' valid='true'/><node ref='/r/c' valid='false'/>"
     (:pass :fail))
    ;; a node's value, whitespace-collapsed as a control shows it
    ("value, collapsed"
     "" "<node ref='/r/w' value='1'/><node ref='/r/a/b' value='y'/>"
     (:pass :fail))
    ;; XForms 1.1 §8.1.5 output value=: string(EXPR) — and under XPath 1.0
    ;; compatibility '5' * 2 is 10 (XPath 1.0 §3.5)
    ("output value, top level and in a context"
     "" "<value expr=\"'5' * 2\">10</value><value expr='count(b)' context='/r/a'>1</value><value expr='count(a/b)'>1</value><value expr='count(a/b)'>2</value>"
     (:pass :pass :pass :fail))
    ("count of a nodeset, top level and in a context"
     "" "<count nodeset='a/b'>1</count><count nodeset='b' context='/r/a'>1</count><count nodeset='a/b'>0</count>"
     (:pass :pass :fail))
    ("absent and not-value"
     "" "<node ref='/r/zz' absent='true'/><node ref='/r/a/b' not-value='y'/><node ref='/r/a/b' not-value='x'/><node ref='/r/zz' not-value='x'/>"
     (:pass :pass :fail :pass))
    ;; the default instance is the model's first, the default model the
    ;; form's first (XForms 1.1 §7.2); a check names another by instance= or
    ;; model=
    ("another instance, another model"
     "<xf:instance id='second'><s><v>2</v></s></xf:instance>"
     "<node ref='v' instance='second' value='2'/><node ref='v' model='m2' value='9'/><node ref='/r/a/b' value='x'/>"
     (:pass :pass :pass)
     nil "<xf:model id='m2'><xf:instance><t><v>9</v></t></xf:instance></xf:model>")
    ;; what waited on Q4 runs on the FormModel (XF2, 2026-10-18): XForms 1.1
    ;; §6.1.5 calculate, XForms 1.1 §4.2 an action at xforms-ready
    ("calculate"
     "<xf:bind nodeset='/r/c' calculate='/r/n * 2'/>"
     "<node ref='/r/c' value='6'/><node ref='/r/c' value='3'/>"
     (:pass :fail))
    ("an initialization action"
     "<xf:setvalue ev:event='xforms-ready' ref='/r/c'>v</xf:setvalue>"
     "<node ref='/r/c' value='v'/><node ref='/r/c' value=''/>"
     (:pass :fail))
    ;; a step that names no control fails its scenario
    ("a step naming no trigger"
     "" "<activate trigger='T'/><node ref='/r/c' value=''/>"
     (:fail))
    ;; initialization shows no message and halts on nothing
    ("messages and exceptions, with no steps"
     "" "<message>m</message><no-message/><exception event='xforms-compute-exception'/>"
     (:fail :pass :fail))
    ;; XF Q2's list, on the FormModel's library: an XForms function the engine
    ;; does not have, and one whose fn: namesake differs (XForms 1.1 §7.7.1
    ;; avg: NaN; fn:avg, FORG0001)
    ("XForms functions"
     "" "<value expr=\"boolean-from-string('true')\">true</value><value expr='avg(a)'>NaN</value><value expr='avg(a)'>0</value>"
     (:pass :pass :fail))
    ;; XForms 1.1 §7.10.3 id() over an element xsi:type makes an xsd:ID
    ("id() over xsi:type"
     "" "<count nodeset=\"id('k')\">1</count><count nodeset=\"id('x')\">1</count>"
     (:pass :fail)
     "<r><e xsi:type='xsd:ID'>k</e></r>"))
  "XF Q5 (2026-10-15): (LABEL MODEL-BODY CHECKS EXPECTED [INSTANCE]
   [EXTRA-MODELS]) — an inline form and the catalogue checks run on it by
   the runner stub, EXPECTED each check's outcome written from the XForms 1.1
   rule named above it. Each group carries a check that must FAIL: the stub
   judges, it does not agree with whatever it is given.")

(defun test-xquery-reader-xf5-model-catalogue ()
  "XF Q5 (2026-10-15): the catalogue of the XForms 1.1 model-level test
   cases is valid against its grammar and covers chapters 4, 6, 7 and 10
   (67 + 11 + 62 + 70 cases), and the runner checks instances and model
   item properties as XForms 1.1 §6.1 and XForms 1.1 §7.2 say — on the
   in-process FormModel since XF2 (2026-10-18), which runs what the stub
   left waiting on Q4. Inline forms only: the suite's files are the
   runner's, not the pins'."
  (format t "~%--- XF Q5: the XForms 1.1 model-level catalogue and its runner stub ---~%")
  (check "xf5 the runner stub loads" t
         (handler-case (progn (xf5-runner) t) (error (e) (list :error (princ-to-string e)))))
  (let ((catalogue (handler-case (uiop:symbol-call :xforms11-runner :read-catalogue)
                     (error (e) (list :error (princ-to-string e))))))
    (check "xf5 the catalogue is valid against xforms/data/xforms11-model-cases.rnc" t
           (and (nav:node-p catalogue) t))
    (check "xf5 chapters and case counts: 4 67, 6 11, 7 62, 10 70"
           '(("4" 67) ("6" 11) ("7" 62) ("10" 70))
           (handler-case
               (flet ((named (node local)
                        (remove-if-not (lambda (e) (and (eq (nav:node-type e) :element)
                                                        (string= (nav:local-name e) local)))
                                       (nav:child-nodes node))))
                 (mapcar (lambda (ch)
                           (list (nav:string-value (find "number" (nav:attributes ch)
                                                         :key #'nav:local-name :test #'string=))
                                 (length (named ch "case"))))
                         (named catalogue "chapter")))
             (error (e) (list :error (princ-to-string e))))
           :test #'equal))
  (loop for (label model checks expected instance extra) in +xf5-cells+
        do (check (format nil "xf5 ~a" label) expected
                  (xf5-outcomes (if instance
                                    (xf5-form model :instance instance :extra extra)
                                    (xf5-form model :extra extra))
                                checks)
                  :test #'equal)))

(defparameter +xl3-fidelity-cells+
  '(;; (LABEL FORM-BODY CASE ROW EXPECTED) — EXPECTED the kinds of problem
    ;; FIDELITY-CASE must name, by the word each problem starts with
    ("the case is the suite's text"
     "<xf:group><xf:label>You must see 1.</xf:label></xf:group><xf:trigger><xf:label>Go</xf:label></xf:trigger>"
     "<case id='9.1.a' path='C/9.1.a.xhtml' section='9.1' title='A  title'><criterion>You must see 1.</criterion><scenario><activate trigger='Go'/><node ref='a' value='1'/></scenario></case>"
     ("9.1.a" "9.1" "A title" "C/9.1.a.xhtml")
     ())
    ("two instruction labels joined in document order"
     "<xf:group><xf:label>You must see 1.</xf:label></xf:group><xf:group><xf:label>You must not see 2.</xf:label></xf:group>"
     "<case id='9.1.a' path='p' section='9.1' title='t'><criterion>You must see 1. You must not see 2.</criterion><scenario><node ref='a' value='1'/></scenario></case>"
     ("9.1.a" "9.1" "t" "p")
     ())
    ("a criterion one word off"
     "<xf:group><xf:label>You must see 1.</xf:label></xf:group>"
     "<case id='9.1.a' path='p' section='9.1' title='t'><criterion>You must see 2.</criterion><scenario><node ref='a' value='2'/></scenario></case>"
     ("9.1.a" "9.1" "t" "p")
     ("criterion"))
    ("a form with no instruction label: the criterion is one element's whole text"
     "<h:p>You may see a message.</h:p>"
     "<case id='9.1.a' path='p' section='9.1' title='t'><criterion>You may see a message.</criterion><not-checkable reason='no-criterion'>x</not-checkable></case>"
     ("9.1.a" "9.1" "t" "p")
     ())
    ("... and part of one element's text is not the criterion"
     "<h:p>You may see a message. Then more.</h:p>"
     "<case id='9.1.a' path='p' section='9.1' title='t'><criterion>You may see a message.</criterion><not-checkable reason='no-criterion'>x</not-checkable></case>"
     ("9.1.a" "9.1" "t" "p")
     ("criterion"))
    ("the driver page's title, section and path"
     "<xf:group><xf:label>You must see 1.</xf:label></xf:group>"
     "<case id='9.1.a' path='q' section='9.2' title='other'><criterion>You must see 1.</criterion><scenario><node ref='a' value='1'/></scenario></case>"
     ("9.1.a" "9.1" "t" "p")
     ("section" "title" "path"))
    ("a trigger named by a submit's label"
     "<xf:group><xf:label>You must see 1.</xf:label></xf:group><xf:submit submission='s'><xf:label>Submit Now</xf:label></xf:submit>"
     "<case id='9.1.a' path='p' section='9.1' title='t'><criterion>You must see 1.</criterion><scenario><activate trigger='Submit  Now'/><node ref='a' value='1'/></scenario></case>"
     ("9.1.a" "9.1" "t" "p")
     ())
    ("an activate naming no trigger"
     "<xf:group><xf:label>You must see 1.</xf:label></xf:group><xf:trigger><xf:label>Go</xf:label></xf:trigger>"
     "<case id='9.1.a' path='p' section='9.1' title='t'><criterion>You must see 1.</criterion><scenario><activate trigger='Stop'/><node ref='a' value='1'/></scenario></case>"
     ("9.1.a" "9.1" "t" "p")
     ("activate")))
  "XL3 (2026-10-16): FIDELITY-CASE — the re-check that the catalogue is the
   suite's own text — on inline cases, each a form, a catalogue <case> and its
   driver-page row. Each that must hold has a twin that must not.")

(defun xl3-fidelity-kinds (form-body case-text row)
  "The first word of each problem FIDELITY-CASE names for CASE-TEXT on a form
   whose body is FORM-BODY, or (:ERROR MESSAGE)."
  (handler-case
      (flet ((parse (s) (nav:parse-xml (coerce s '(simple-array character (*))))))
        (mapcar (lambda (p) (subseq p 0 (position-if (lambda (c) (member c '(#\: #\Space))) p)))
                (uiop:symbol-call :xforms11-runner :fidelity-case
                                  (nav:document-element (parse case-text))
                                  (parse (format nil "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms'><h:head><xf:model><xf:instance><a>1</a></xf:instance></xf:model></h:head><h:body>~a</h:body></h:html>"
                                                 form-body))
                                  row)))
    (error (e) (list :error (princ-to-string e)))))

(defun test-xquery-reader-xl3-catalogue-fidelity ()
  "XL3 (2026-10-16): the runner's FIDELITY-CASE judges a catalogue case
   against the suite's own text, on inline forms (the suite is an optional
   corpus; its full run is the report's, not a pin's)."
  (format t "~%--- XL3: the catalogue is the suite's own text ---~%")
  (xf5-runner)
  (loop for (label form case row expected) in +xl3-fidelity-cells+
        do (check (format nil "xl3 fidelity: ~a" label) expected
                  (xl3-fidelity-kinds form case row) :test #'equal)))
