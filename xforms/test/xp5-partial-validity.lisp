;;;; xforms/test/xp5-partial-validity.lisp — afl-fp P5 (2026-10-21): the
;;;; FormModel's validity of three, pending as distinct from invalid, with
;;;; the model's XML Schema consulted through the engine's partial
;;;; validation (xsd:partial-validate, xsd:rejudge;
;;;; docs/backlog/form-partial-validation.xhtml). Each cell is an inline form
;;;; and a host's steps; the expected state is written from XForms 1.1
;;;; §4.3.3 (validity unchanged where no schema applies) and the partial
;;;; verdicts (an empty value its type refuses, a required element not yet
;;;; inserted: pending; a value its type refuses, a child no insertion
;;;; admits: invalid). A nested case has a top-level twin: each schema form
;;;; is judged with its PERSON as the instance's root and nested in a
;;;; FORMS root.
;;;;
;;;; These pins are the xforms suite's, not run-xqueryx-tests': the engine's
;;;; test system may depend on nothing under xforms/ (the separation rule,
;;;; xforms/README.md, guarded by separation.lisp).

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +xp5-schema+
  "<xs:schema targetNamespace='urn:afl-fp-x' xmlns:p='urn:afl-fp-x' elementFormDefault='qualified'>
     <xs:element name='person'><xs:complexType><xs:sequence>
       <xs:element name='name' type='xs:string'/>
       <xs:element name='age' type='xs:integer'/>
     </xs:sequence></xs:complexType></xs:element>
     <xs:element name='forms'><xs:complexType><xs:sequence>
       <xs:element ref='p:person' maxOccurs='unbounded'/>
     </xs:sequence></xs:complexType></xs:element>
   </xs:schema>"
  "P5's schema (urn:afl-fp-x), inline in the model.")

(defun xp5-form (person &key (schema t) (binds ""))
  "A form whose one model holds +XP5-SCHEMA+ (unless SCHEMA is NIL) and an
   instance of PERSON (text, in p:) — top level, or nested in p:forms when
   PERSON is a list (PERSON-TEXT :NESTED)."
  (let ((nested (consp person)) (text (if (consp person) (first person) person)))
    (format nil "<xf:model xmlns:p='urn:afl-fp-x'>~a<xf:instance>~a</xf:instance>~a</xf:model>"
            (if schema +xp5-schema+ "")
            (if nested (format nil "<p:forms>~a</p:forms>" text) text)
            binds)))

(defun xp5-node (fm expr) (first (xf:form-model-eval fm expr)))

(defun xp5-validity (fm expr)
  "(VALID VALIDITY) of the node EXPR selects: XForms 1.1 §4.3.3's boolean,
   and the validity of three."
  (let ((state (xf:node-state fm (xp5-node fm expr))))
    (list (and (getf state :valid) t) (getf state :validity))))

(defparameter +xp5-cells+
  ;; (LABEL PERSON EXPR EXPECTED &key SCHEMA BINDS)
  '(("the schema's empty integer: pending, not valid" "<p:person><p:name>Ann</p:name><p:age/></p:person>"
     "//p:age" (nil :pending))
    ("a value its type refuses: invalid" "<p:person><p:name>Ann</p:name><p:age>x</p:age></p:person>"
     "//p:age" (nil :invalid))
    ("a valid value: valid" "<p:person><p:name>Ann</p:name><p:age>30</p:age></p:person>"
     "//p:age" (t :valid))
    ("a required element not yet inserted: its parent pending" "<p:person><p:name>Ann</p:name></p:person>"
     "//p:person" (nil :pending))
    ("a child no insertion admits: its parent invalid" "<p:person><p:name>A</p:name><p:age>1</p:age><p:zz/></p:person>"
     "//p:person" (nil :invalid))
    ("a required bind's empty value, the schema satisfied: pending" "<p:person><p:name/><p:age>1</p:age></p:person>"
     "//p:name" (nil :pending) :binds "<xf:bind nodeset='//p:name' required='true()'/>")
    ("a constraint false: invalid though empty" "<p:person><p:name/><p:age>1</p:age></p:person>"
     "//p:name" (nil :invalid) :binds "<xf:bind nodeset='//p:name' constraint='false()'/>")
    ;; no schema: XForms 1.1 §4.3.3 as before, never pending
    ("no schema: the required bind's empty value is invalid, as XForms 1.1 §4.3.3 has it"
     "<p:person><p:name/><p:age/></p:person>" "//p:name" (nil :invalid)
     :schema nil :binds "<xf:bind nodeset='//p:name' required='true()'/>")
    ("no schema: an untyped empty value is valid" "<p:person><p:name>A</p:name><p:age/></p:person>"
     "//p:age" (t :valid) :schema nil)
    ("no schema: an xs:integer type MIP refuses the empty value: invalid"
     "<p:person><p:name>A</p:name><p:age/></p:person>" "//p:age" (nil :invalid)
     :schema nil :binds "<xf:bind nodeset='//p:age' type='xs:integer'/>"))
  "P5's cells.")

(defun xp5-run (person fn &rest keys)
  (handler-case (funcall fn (xf:make-form-model (xf1-form (apply #'xp5-form person keys))))
    (error (e) (list :error (princ-to-string e)))))

(defun xp5-feed (person steps)
  "PERSON's form, with a bind 'age' on p:age, after each value of STEPS set
   on it: each batch's state entries for p:age, as (MIP NEW)."
  (xp5-run person
           (lambda (fm)
             (loop for v in steps
                   do (xf:form-model-set-value fm v "age")
                   collect (let ((batch (car (last (xf:form-model-changes fm)))))
                             (loop for (nil node mip new) in (getf batch :states)
                                   when (equal (nav:local-name node) "age") collect (list mip (and new (if (keywordp new) new t)))))))
           :binds "<xf:bind id='age' nodeset='//p:age'/>"))

(defun test-xquery-reader-fp-xforms ()
  "P5 (afl-fp, 2026-10-21): pending as distinct from invalid in the
   FormModel's per-node state, the schema consulted; XForms 1.1 §4.3.3
   unchanged where no schema applies; the change feed's state changes; the
   submission check counting pending as invalid; and value edits told to
   the judgement (XSD:REJUDGE), not judged afresh."
  (format t "~&--- P5: the FormModel's pending validity ---~%")
  (loop for (label person expr expected . keys) in +xp5-cells+
        do (dolist (nested '(nil t))
             (check (format nil "P5 ~:[~;nested: ~]~a" nested label) expected
                    (apply #'xp5-run (if nested (list person :nested) person)
                           (lambda (fm) (xp5-validity fm expr)) keys)
                    :test #'equal)))
  (dolist (nested '(nil t))
    (let ((person (if nested (list "<p:person><p:name>Ann</p:name><p:age/></p:person>" :nested)
                      "<p:person><p:name>Ann</p:name><p:age/></p:person>"))
          (where (if nested "nested: " "")))
      ;; the feed: pending -> invalid moves no boolean but is told as
      ;; :VALIDITY; invalid -> valid is :VALID's; valid -> empty again
      ;; pending is both
      (check (format nil "P5 ~athe feed tells pending -> invalid, which :VALID cannot" where)
             '(((:validity :invalid)) ((:valid t)) ((:valid nil) (:validity :pending)))
             (xp5-feed person '("x" "30" "")) :test #'equal)
      ;; the submission check: a pending node is among validate()'s
      (check (format nil "P5 ~athe submission check counts pending as invalid" where)
             '(:pending)
             (xp5-run person (lambda (fm)
                               (loop for d in (xf:validate fm)
                                     when (equal (nav:local-name (getf d :node)) "age") collect (getf d :validity))))
             :test #'equal)
      ;; a value edit is told to the same judgement, and judged right
      (check (format nil "P5 ~aa value edit rejudges the judgement it has" where)
             '(t (t :valid))
             (xp5-run person
                      (lambda (fm)
                        (let* ((model (first (xf::form-model-models fm)))
                               (before (cdr (first (xf::fm-model-judgements model)))))
                          (xf:form-model-set-value fm "41" "age")
                          (list (eq before (cdr (first (xf::fm-model-judgements model))))
                                (xp5-validity fm "//p:age"))))
                      :binds "<xf:bind id='age' nodeset='//p:age'/>")
             :test #'equal))))
