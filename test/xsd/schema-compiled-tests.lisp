;;;; schema-compiled-tests.lisp — the schema-compiled validation pass (internal record of 2026-11-30; the default since
;;;; internal record of 2026-12-01) held to the frames, and the engine gaps internal record of 2026-11-30 found, repaired by internal record of 2026-12-01.
;;;;
;;;; XSD::SCHEMA-COMPILED-VALIDATE answers only for a document it judges valid, annotating exactly what
;;;; the frames annotate; anything else falls back, by a named cause, to the frames. The pins:
;;;;   1. a valid document: :VALID, the annotation column and every typed value the frames' own, and
;;;;      part (c)'s values kept (NAV:KEPT-TYPED-VALUE) — with every part on, and with each part off;
;;;;   2. invalid documents (part b's automaton refusing a child, an end too early, a value, an
;;;;      attribute): the :VIOLATION fallback, and VALIDATE-INSTANCE with the pass on gives the frames'
;;;;      violations word for word;
;;;;   3. each fallback cause the pass names, one cell each;
;;;;   4. internal record of 2026-12-01: the typed-value parser's white space (F-boolean) and strictness (F-lenient), an
;;;;      element reference's {abstract} and {disallowed substitutions} (F-ref), and the general
;;;;      validator's substitution-group probe asked once per match.

(in-package #:cl-xml-vocabularies/xsd-test)

(defparameter *schema-compiled-schema*
  "<xs:schema xmlns:xs='http://www.w3.org/2001/XMLSchema'>
<xs:element name='order'><xs:complexType><xs:sequence>
  <xs:element name='id' type='xs:integer'/>
  <xs:element name='item' maxOccurs='unbounded'><xs:complexType><xs:sequence>
    <xs:element name='sku' type='xs:token'/>
    <xs:element name='qty' type='xs:integer'/>
    <xs:element name='note' type='xs:string' minOccurs='0'/>
  </xs:sequence><xs:attribute name='price' type='xs:decimal' use='required'/></xs:complexType></xs:element>
  <xs:element name='flag' type='xs:boolean' minOccurs='0' maxOccurs='2'/>
  <xs:element name='when' type='xs:date' minOccurs='0'/>
  <xs:element name='code' minOccurs='0'><xs:complexType><xs:simpleContent><xs:extension base='xs:integer'>
    <xs:attribute name='unit' type='xs:NCName'/></xs:extension></xs:simpleContent></xs:complexType></xs:element>
  <xs:element name='empty' minOccurs='0'><xs:complexType/></xs:element>
</xs:sequence><xs:attribute name='date' type='xs:date'/></xs:complexType></xs:element>
<xs:element name='mixed'><xs:complexType mixed='true'><xs:sequence><xs:element name='b' type='xs:string' minOccurs='0'/></xs:sequence></xs:complexType></xs:element>
<xs:element name='any'><xs:complexType><xs:sequence><xs:any processContents='lax' minOccurs='0'/></xs:sequence></xs:complexType></xs:element>
<xs:element name='all'><xs:complexType><xs:all><xs:element name='x' type='xs:string'/><xs:element name='y' type='xs:string'/></xs:all></xs:complexType></xs:element>
<xs:element name='head' type='xs:string'/>
<xs:element name='member' type='xs:string' substitutionGroup='head'/>
<xs:element name='holder'><xs:complexType><xs:sequence><xs:element ref='head' maxOccurs='unbounded'/></xs:sequence></xs:complexType></xs:element>
<xs:element name='keyed'><xs:complexType><xs:sequence><xs:element name='k' type='xs:string' maxOccurs='unbounded'/></xs:sequence></xs:complexType>
  <xs:unique name='u'><xs:selector xpath='k'/><xs:field xpath='.'/></xs:unique></xs:element>
<xs:element name='wild'><xs:complexType><xs:anyAttribute processContents='lax'/></xs:complexType></xs:element>
<xs:element name='abs' abstract='true' type='xs:string'/>
<xs:element name='absholder'><xs:complexType><xs:sequence><xs:element name='inner' type='xs:string'/><xs:element ref='abs' minOccurs='0'/></xs:sequence></xs:complexType></xs:element>
<xs:element name='dflt' type='xs:string' default='d'/>
<xs:element name='ided'><xs:complexType><xs:attribute name='i' type='xs:ID'/></xs:complexType></xs:element>
<xs:element name='nillable' type='xs:string' nillable='true'/>
<xs:element name='anyt'/>
<xs:element name='upa'><xs:complexType><xs:sequence><xs:element name='x' type='xs:string' minOccurs='0'/><xs:element name='x' type='xs:string'/></xs:sequence></xs:complexType></xs:element>
<xs:element name='attrdflt'><xs:complexType><xs:attribute name='a' type='xs:string' default='z'/></xs:complexType></xs:element>
</xs:schema>"
  "One schema for every cell: ORDER the closed part (a sequence, a repetition with a bound, an
   optional, simple content, empty content, typed attributes and values); each other declaration one
   fallback cause.")

(defun schema-compiled-vocabularies ()
  "*SCHEMA-COMPILED-SCHEMA* walked and finalised, as the one-element list a validation takes."
  (let ((vocab (xsd:walk-xsd-tree
                (cl-xml-vocabularies/dom:document-element
                 (octet-settle-parse *schema-compiled-schema*)))))
    (xsd::finalise-vocabulary vocab)
    (list vocab)))

(defun schema-compiled-column (doc)
  "DOC's annotation column, record by record: the (URI . LOCAL) type name, a mark's raw id, or NIL."
  (let* ((sd (cl-xml-vocabularies/dom:sn-document doc))
         (ids (cl-xml-vocabularies/dom::sd-type-ids sd))
         (names (cl-xml-vocabularies/dom::sd-type-names sd)))
    (loop for i below (length (cl-xml-vocabularies/dom::sd-kinds sd))
          collect (let ((id (if ids (aref ids i) 0)))
                    (cond ((zerop id) nil)
                          ((< 0 id (length names)) (aref names id))
                          (t id))))))

(defun schema-compiled-typed (doc)
  "Per annotated record of DOC, NAV:ANNOTATION-TYPED-VALUE's answer, or :REFUSED."
  (let ((sd (cl-xml-vocabularies/dom:sn-document doc)))
    (loop for name in (schema-compiled-column doc) for i from 0
          when (consp name)
            collect (handler-case (cl-xml-vocabularies/dom:annotation-typed-value
                                   (cl-xml-vocabularies/dom::scaffold-node sd i))
                      (error () :refused)))))

(defun schema-compiled-judge (xml vocabularies &key (switch nil) (fused nil))
  "XML parsed and judged: by VALIDATE-INSTANCE with *SCHEMA-COMPILED-VALIDATION* bound to SWITCH, or —
   FUSED, a part list or T — by XSD::SCHEMA-COMPILED-VALIDATE alone. The engine's annotate and mark
   hooks either way. (values DOC VIOLATIONS-OR-OUTCOME CAUSE)."
  (let ((doc (octet-settle-parse xml))
        (annotate (lambda (n u l) (cl-xml-vocabularies/dom:annotate-slice-node n u l)))
        (mark (lambda (n) (cl-xml-vocabularies/dom:mark-slice-node-insignificant n))))
    (if fused
        (let ((xsd::*schema-compiled-validation* fused))
          (multiple-value-bind (outcome cause)
              (xsd::schema-compiled-validate doc (xsd::vocabulary-import-closure vocabularies)
                                             :annotate annotate :mark mark)
            (values doc outcome cause)))
        (let ((xsd::*schema-compiled-validation* switch))
          (values doc (multiple-value-list
                       (xsd:validate-instance doc vocabularies :annotate annotate
                                                               :mark-insignificant-whitespace mark)))))))

(defparameter *schema-compiled-valid*
  "<order date='2026-11-30'>
  <id> 42 </id>
  <item price='9.50'><sku> A  B </sku><qty>3</qty></item>
  <item price='1'><sku>c</sku><qty>+7</qty><note>n</note></item>
  <flag>
    true
  </flag>
  <flag>0</flag>
  <when>2026-01-02</when>
  <code unit='kg'>12</code>
  <empty/>
</order>"
  "A valid ORDER exercising every closed-part construct, its white space marked insignificant.")

(defun test-schema-compiled-valid ()
  "A valid document: :VALID with every part on and with each part off, the column and typed values the
   frames' own; part (c)'s values kept; VALIDATE-INSTANCE with the pass on as with it off."
  (let* ((vocabularies (schema-compiled-vocabularies))
         (general (schema-compiled-judge *schema-compiled-valid* vocabularies))
         (column (schema-compiled-column general))
         (typed (schema-compiled-typed general)))
    ;; (:none): the pass with both parts done the general way inside it
    (dolist (parts '(t (:automata) (:typed-values) (:none)))
      (multiple-value-bind (doc outcome cause)
          (schema-compiled-judge *schema-compiled-valid* vocabularies :fused parts)
        (check (format nil "valid order, parts ~s: answered :VALID (~a)" parts cause) outcome :valid)
        (check (format nil "valid order, parts ~s: the frames' annotation column" parts)
               (schema-compiled-column doc) column)
        (check (format nil "valid order, parts ~s: the frames' typed values" parts)
               (equalp (schema-compiled-typed doc) typed) t)
        (check (format nil "valid order, parts ~s: part (c)'s values ~:[not ~;~]kept" parts
                       (or (eq parts t) (member :typed-values parts)))
               (and (cl-xml-vocabularies/dom::kept-typed-value
                     (cl-xml-vocabularies/dom::scaffold-node (cl-xml-vocabularies/dom:sn-document doc)
                                                             (position '("http://www.w3.org/2001/XMLSchema" . "integer")
                                                                       (schema-compiled-column doc) :test #'equal)))
                    t)
               (and (or (eq parts t) (member :typed-values parts)) t))))
    (multiple-value-bind (doc values) (schema-compiled-judge *schema-compiled-valid* vocabularies :switch t)
      (check "valid order through VALIDATE-INSTANCE, the pass on: valid" values '(nil t nil nil))
      (check "valid order through VALIDATE-INSTANCE, the pass on: the frames' column"
             (schema-compiled-column doc) column))
    (check "valid order: the typed values include 42 and 7"
           (and (member 42 typed) (member 7 typed) t) t)
    ;; F-boolean (internal record of 2026-11-30, repaired by internal record of 2026-12-01): a valid xs:boolean
    ;; written with white space around it is :TRUE — the value parser now
    ;; collapses it first (XSD 1.1 Part 2 §4.3.6 whiteSpace, collapse);
    ;; until then it read :FALSE, and the pass kept the same wrong answer
    (check "valid order: <flag> true </flag> reads :TRUE, <flag>0</flag> :FALSE (F-boolean repaired)"
           (list (count :true typed) (count :false typed)) '(1 1))))

(defparameter *schema-compiled-cells*
  '(("<order><id>1</id><item price='1'><sku>a</sku></item></order>" :violation "part (b): the item ends before qty")
    ("<order><id>1</id><item price='1'><sku>a</sku><qty>1</qty></item><flag>1</flag><flag>1</flag><flag>1</flag></order>"
     :violation "part (b): a third flag past maxOccurs 2")
    ("<order><id>1</id><item price='1'><qty>1</qty><sku>a</sku></item></order>" :violation "part (b): qty before sku")
    ("<order><id>1</id><zzz/></order>" :violation "a name the schema never declares")
    ("<order><id>x</id><item price='1'><sku>a</sku><qty>1</qty></item></order>" :violation "an id that is no integer")
    ;; *ANNOTATION-VALUE-PARSER* read these leniently (:FALSE, 1000) until
    ;; internal record of 2026-12-01 F-lenient: part (c)'s readers are the check, not it (internal record of 2026-11-30 S2)
    ("<order><id>1</id><item price='1'><sku>a</sku><qty>1</qty></item><flag>TRUE</flag></order>"
     :violation "an xs:boolean TRUE")
    ("<order><id>1</id><item price='1e3'><sku>a</sku><qty>1</qty></item></order>" :violation "an xs:decimal 1e3")
    ("<order><id>1</id><item price='1.2.3'><sku>a</sku><qty>1</qty></item></order>" :violation "an xs:decimal with two points")
    ("<order><id>1</id><item price=' -.5 '><sku>a</sku><qty>1</qty></item></order>" :valid "an xs:decimal -.5, white space around")
    ("<order><id>1</id><item price='1'><sku>a</sku><qty>1</qty></item><when>2026-02-30</when></order>"
     :violation "an xs:date February 30")
    ("<order><id>1</id><item price='1'><sku>a</sku><qty>1</qty></item><when>2024-02-29Z</when></order>"
     :valid "an xs:date February 29 of a leap year, Z")
    ("<order><id>1</id><item price='1'><sku>a</sku><qty>1</qty></item><when>2026-01-02+14:30</when></order>"
     :violation "an xs:date with a timezone past 14:00")
    ("<order><id>1</id><item><sku>a</sku><qty>1</qty></item></order>" :violation "the required price missing")
    ("<order zz='1'><id>1</id><item price='1'><sku>a</sku><qty>1</qty></item></order>" :violation "an undeclared attribute")
    ("<order><id>1</id>oops<item price='1'><sku>a</sku><qty>1</qty></item></order>" :violation "text in element-only content")
    ("<order><id><b/></id><item price='1'><sku>a</sku><qty>1</qty></item></order>" :violation "an element in a simple type")
    ("<order><id>1</id><item price='1'><sku>a</sku><qty>1</qty></item><empty>x</empty></order>" :violation "text in empty content")
    ("<order><id>1</id><item price='1'><sku>a</sku><qty>1</qty></item><code unit='k g'>1</code></order>" :violation "an attribute of simple content refused")
    ("<undeclared/>" :violation "no top-level declaration")
    ("<mixed>t<b>x</b></mixed>" :mixed "mixed content")
    ("<any><foo/></any>" :element-wildcard "xs:any")
    ("<all><y>1</y><x>2</x></all>" :all-group "xs:all")
    ("<holder><member>m</member></holder>" :substitution-group "a substitution-group head in the model")
    ("<keyed><k>a</k></keyed>" :identity-constraints "xs:unique")
    ("<wild z='1'/>" :attribute-wildcard "xs:anyAttribute admitting z")
    ("<abs>a</abs>" :abstract "an abstract declaration met")
    ;; a ref's particle held a COPY of the global declaration without its
    ;; {abstract}, so the frames and the pass accepted this (internal record of 2026-11-30
    ;; F-ref); since internal record of 2026-12-01 the copy carries it (XSD 1.1 Part 1 §3.3.4.3
    ;; cvc-elt clause 2) and the pass falls back for it
    ("<absholder><inner>i</inner><abs>a</abs></absholder>" :abstract "an abstract declaration through a ref")
    ("<dflt>v</dflt>" :element-value-constraint "an element default")
    ("<ided i='a'/>" :id-type "an xs:ID attribute")
    ("<nillable xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance' xsi:nil='true'/>" :xsi-nil "xsi:nil")
    ("<nillable xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance' xmlns:xs='http://www.w3.org/2001/XMLSchema' xsi:type='xs:string'>v</nillable>"
     :xsi-type "xsi:type")
    ;; xsdtests addD004a: an attribute BEFORE the xsi:type that governs it
    ("<nillable xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance' xmlns:xs='http://www.w3.org/2001/XMLSchema' zz='1' xsi:type='xs:string'>v</nillable>"
     :xsi-type "xsi:type read before an attribute that precedes it")
    ("<anyt><q/></anyt>" :lax-any-type "xs:anyType content")
    ("<upa><x>1</x></upa>" :nondeterministic "a model Unique Particle Attribution forbids")
    ("<attrdflt/>" :attribute-value-constraint "an attribute default")
    ("<wild/>" :valid "xs:anyAttribute admitting nothing here: valid"))
  "(XML EXPECTED WHY): the outcome the schema-compiled pass must give each document — :VALID, or the
   fallback cause (:VIOLATION for an invalid one).")

(defun test-schema-compiled-cells ()
  "Each cell's outcome from the pass alone, and VALIDATE-INSTANCE with the pass on giving the frames'
   four values and annotation column; a lax validation and a TYPE validation left to the frames."
  (let ((vocabularies (schema-compiled-vocabularies)))
    (dolist (cell *schema-compiled-cells*)
      (destructuring-bind (xml expected why) cell
        (multiple-value-bind (doc outcome cause) (schema-compiled-judge xml vocabularies :fused t)
          (declare (ignore doc))
          (check (format nil "~a: ~(~a~)" why expected) (if (eq outcome :valid) :valid cause) expected))
        (multiple-value-bind (off off-values) (schema-compiled-judge xml vocabularies)
          (multiple-value-bind (on on-values) (schema-compiled-judge xml vocabularies :switch t)
            (check (format nil "~a: VALIDATE-INSTANCE's values the same with the pass on" why)
                   on-values off-values)
            (check (format nil "~a: the same annotation column with the pass on" why)
                   (schema-compiled-column on) (schema-compiled-column off))))))
    (let ((counts (make-hash-table)))
      (let ((xsd::*schema-compiled-fallbacks* counts) (xsd::*schema-compiled-validation* t))
        (xsd:validate-instance (octet-settle-parse *schema-compiled-valid*) vocabularies :mode :lax)
        (xsd:validate-instance (octet-settle-parse *schema-compiled-valid*) vocabularies
                               :type (xsd:find-type xsd::*builtin-registry* (xsd::xs-qname "anyType"))))
      (check "a lax validation and a TYPE validation are not the pass's: counted, left to the frames"
             (list (gethash :lax-mode counts) (gethash :asked-type-or-partial counts) (gethash :valid counts))
             '(1 1 nil)))))

(defun annotation-parse (string local)
  "DOM:*ANNOTATION-VALUE-PARSER*'s answer for STRING annotated with the built-in xs:LOCAL."
  (funcall cl-xml-vocabularies/dom:*annotation-value-parser* string
           "http://www.w3.org/2001/XMLSchema" local))

(defun test-typed-value-white-space ()
  "internal record of 2026-12-01 F-boolean: the typed-value parser applies the type's whiteSpace facet before it converts
   (XSD 1.1 Part 2 §4.3.6: collapse for every atomic built-in but the string family, replace for
   xs:normalizedString, preserve for xs:string). Until then a valid \"\\n true\\n\" read :FALSE, a padded
   xs:date or xs:duration declined, and xs:token kept its runs of spaces."
  (check "F-boolean: xs:boolean \"\\n true\\n\" is :TRUE"
         (annotation-parse (format nil "~% true~%") "boolean") :true)
  (check "F-boolean: xs:boolean \" 1 \" is :TRUE" (annotation-parse " 1 " "boolean") :true)
  (check "F-boolean: xs:boolean \" false \" is :FALSE" (annotation-parse " false " "boolean") :false)
  (check "F-boolean: a padded xs:date is the date"
         (equalp (annotation-parse " 2004-10-13 " "date") (annotation-parse "2004-10-13" "date")) t)
  (check "F-boolean: a padded xs:duration is the duration"
         (let ((a (annotation-parse " P1Y " "duration")) (b (annotation-parse "P1Y" "duration")))
           ;; a duration is a class instance: the same value slot by slot
           (and a (eq (class-of a) (class-of b))
                (every (lambda (s) (let ((n (sb-mop:slot-definition-name s)))
                                     (equalp (slot-value a n) (slot-value b n))))
                       (sb-mop:class-slots (class-of a)))))
         t)
  (check "F-boolean: xs:token collapses \" a  b \" to \"a b\""
         (cl-xml-vocabularies/types:unwrap (annotation-parse " a  b " "token")) "a b")
  (check "F-boolean: xs:normalizedString replaces a tab"
         (cl-xml-vocabularies/types:unwrap (annotation-parse (format nil "a~cb" #\Tab) "normalizedString")) "a b")
  (check "F-boolean: xs:string preserves \" a \""
         (cl-xml-vocabularies/types:unwrap (annotation-parse " a " "string")) " a "))

(defun test-typed-value-strict ()
  "internal record of 2026-12-01 F-lenient: the typed-value parser declines (NIL) a form the type's lexical space refuses
   (XSD 1.1 Part 2 §2.3), as the cast does, instead of converting it leniently — until then xs:integer
   \"x\" read :NAN, \"1.5\" 1, xs:boolean \"TRUE\" and \"yes\" :FALSE, xs:decimal \"1e3\" 1000. A form in
   the lexical space still converts."
  (loop for (string local) in '(("x" "integer") ("1.5" "integer") ("TRUE" "boolean") ("yes" "boolean")
                                ("1e3" "decimal") ("1,5" "double") ("300" "byte") ("-1" "nonNegativeInteger"))
        do (check (format nil "F-lenient: xs:~a ~s declines" local string) (annotation-parse string local) nil))
  (check "F-lenient: xs:decimal \" -.5 \" converts"
         (cl-xml-vocabularies/types:unwrap (annotation-parse " -.5 " "decimal"))
         (cl-xml-vocabularies/types:unwrap (annotation-parse "-0.5" "decimal")))
  (check "F-lenient: xs:double \" 1e3 \" converts" (annotation-parse " 1e3 " "double") 1000.0d0)
  (check "F-lenient: xs:integer \"+7\" converts" (annotation-parse "+7" "integer") 7))

(defparameter *element-ref-schema*
  "<xs:schema xmlns:xs='http://www.w3.org/2001/XMLSchema'>
<xs:element name='abs' abstract='true' type='xs:string'/>
<xs:element name='member' type='xs:string' substitutionGroup='abs'/>
<xs:element name='holder'><xs:complexType><xs:sequence><xs:element ref='abs' maxOccurs='unbounded'/></xs:sequence></xs:complexType></xs:element>
<xs:complexType name='T'><xs:sequence><xs:element name='a' type='xs:string'/></xs:sequence></xs:complexType>
<xs:complexType name='U'><xs:complexContent><xs:extension base='T'><xs:sequence><xs:element name='b' type='xs:string'/></xs:sequence></xs:extension></xs:complexContent></xs:complexType>
<xs:element name='blk' type='T' block='extension'/>
<xs:element name='blkholder'><xs:complexType><xs:sequence><xs:element ref='blk'/></xs:sequence></xs:complexType></xs:element>
</xs:schema>"
  "internal record of 2026-12-01 F-ref: an abstract head with a member, referenced; a declaration blocking extension,
   referenced.")

(defun test-element-ref-properties ()
  "internal record of 2026-12-01 F-ref: an element reference's particle carries the global declaration's {abstract} and
   {disallowed substitutions} (XSD 1.1 Part 1 §3.3.4.3 cvc-elt clauses 2 and 4.3). Until then an
   abstract element, and an xsi:type its block= forbids, validated through a ref while refused direct."
  (let* ((vocab (xsd:walk-xsd-tree (cl-xml-vocabularies/dom:document-element
                                    (octet-settle-parse *element-ref-schema*))))
         (xsi "xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance'"))
    (xsd::finalise-vocabulary vocab)
    (flet ((valid-p (xml) (null (xsd:validate-instance (octet-settle-parse xml) (list vocab)))))
      (check "F-ref: an abstract element direct is invalid" (valid-p "<abs>a</abs>") nil)
      (check "F-ref: an abstract element through a ref is invalid" (valid-p "<holder><abs>a</abs></holder>") nil)
      (check "F-ref: its substitution-group member through the ref is valid"
             (valid-p "<holder><member>m</member></holder>") t)
      (check "F-ref: a blocked xsi:type direct is invalid"
             (valid-p (format nil "<blk ~a xsi:type='U'><a/><b/></blk>" xsi)) nil)
      (check "F-ref: a blocked xsi:type through a ref is invalid"
             (valid-p (format nil "<blkholder ~a><blk xsi:type='U'><a/><b/></blk></blkholder>" xsi)) nil)
      (check "F-ref: the declared type through the ref is valid"
             (valid-p "<blkholder><blk><a/></blk></blkholder>") t))))

(defun test-substitution-group-probe ()
  "internal record of 2026-12-01 step 2: the general validator asks a list's substitution-group index once per content-model
   match, not once per missed alternative of a choice (internal record of 2026-11-30 F2: with the keys FORMAT made, two-thirds
   of iTunes's validation). A choice of four element references, twenty children of the last: the
   index asked at most twice (it was asked for each of the 60 misses), and the verdict unchanged."
  (let* ((vocab (xsd:walk-xsd-tree
                 (cl-xml-vocabularies/dom:document-element
                  (octet-settle-parse
                   "<xs:schema xmlns:xs='http://www.w3.org/2001/XMLSchema'>
<xs:element name='a' type='xs:string'/><xs:element name='b' type='xs:string'/>
<xs:element name='c' type='xs:string'/><xs:element name='d' type='xs:string'/>
<xs:element name='list'><xs:complexType><xs:choice maxOccurs='unbounded'>
  <xs:element ref='a'/><xs:element ref='b'/><xs:element ref='c'/><xs:element ref='d'/>
</xs:choice></xs:complexType></xs:element></xs:schema>"))))
         (xml (format nil "<list>~{<d>~d</d>~}</list>" (loop for i below 20 collect i)))
         (asked 0))
    (xsd::finalise-vocabulary vocab)
    (sb-int:encapsulate 'xsd:subst-group-index 'probe-count
                        (lambda (f vocabularies) (incf asked) (funcall f vocabularies)))
    (unwind-protect
         (let ((xsd::*schema-compiled-validation* nil))
           (check "probe: twenty <d> through a choice of four refs is valid"
                  (xsd:validate-instance (octet-settle-parse xml) (list vocab)) nil))
      (sb-int:unencapsulate 'xsd:subst-group-index 'probe-count))
    (check (format nil "probe: the substitution-group index asked ~d time~:p, at most twice" asked)
           (<= asked 2) t)))

(defun schema-compiled-piece-judge (xml vocabularies switch &key late)
  "XML parsed, copied into a fresh piece document (the structural blit xsl:copy-of makes) and validated
   by VALIDATE-INSTANCE with *SCHEMA-COMPILED-VALIDATION* bound to SWITCH and the piece hooks. LATE: an
   attribute added to the copied root after its children (a late attribute). (values PIECE-DOC VALUES
   COLUMN), COLUMN the piece document's type ids, record by record."
  (let ((builder (cl-xml-vocabularies/dom::make-piece-builder)))
    (cl-xml-vocabularies/dom::pb-append-copy builder (octet-settle-parse xml))
    (let* ((root (cl-xml-vocabularies/dom::piece-builder-root builder))
           (doc (cl-xml-vocabularies/dom::pn-document root)))
      (when late
        ;; the builder's stack is the document again: reopen nothing, write the side table the
        ;; builder writes for an attribute after children
        (setf (gethash 1 (cl-xml-vocabularies/dom::pd-ensure-late-attributes doc)) (list)))
      (let* ((xsd::*schema-compiled-validation* switch)
             (values (multiple-value-list
                      (xsd:validate-instance
                       root vocabularies
                       :annotate (lambda (n u l) (cl-xml-vocabularies/dom:annotate-piece-node n u l))
                       :mark-insignificant-whitespace
                       (lambda (n) (cl-xml-vocabularies/dom:mark-piece-node-insignificant n))))))
        (values root values
                (let ((ids (cl-xml-vocabularies/dom::pd-type-ids doc)))
                  (and ids (coerce (subseq ids 0 (min (length ids)
                                                      (cl-xml-vocabularies/dom::pd-record-count doc)))
                                   'list))))))))

(defun test-schema-compiled-piece ()
  "internal record of 2026-12-01 step 4: a constructed result — a piece document — is validated by the pass over its
   columns: the valid order answered (:VALID counted) with the frames' values and type-id column; an
   invalid one the frames' violations word for word; a piece document holding a late attribute, and
   one with part :PIECES off, left to the frames by name."
  (let ((vocabularies (schema-compiled-vocabularies)))
    (multiple-value-bind (r0 frames column0) (schema-compiled-piece-judge *schema-compiled-valid* vocabularies nil)
      (declare (ignore r0))
      (let ((counts (make-hash-table)))
        (multiple-value-bind (r1 pass column1)
            (let ((xsd::*schema-compiled-fallbacks* counts))
              (schema-compiled-piece-judge *schema-compiled-valid* vocabularies t))
          (declare (ignore r1))
          (check "piece: the valid order answered by the pass" (gethash :valid counts) 1)
          (check "piece: the valid order's values the frames'" pass frames)
          (check "piece: the valid order's type-id column the frames'" (equal column1 column0) t))))
    (let ((bad "<order><id>1</id><item price='1'><sku>a</sku></item></order>"))
      (check "piece: an item ending before qty, the frames' violations with the pass on"
             (nth-value 1 (schema-compiled-piece-judge bad vocabularies t))
             (nth-value 1 (schema-compiled-piece-judge bad vocabularies nil))))
    (let ((counts (make-hash-table)))
      (let ((xsd::*schema-compiled-fallbacks* counts))
        (schema-compiled-piece-judge *schema-compiled-valid* vocabularies t :late t)
        (schema-compiled-piece-judge *schema-compiled-valid* vocabularies '(:automata :typed-values)))
      (check "piece: a late attribute and part :PIECES off are left to the frames, by name"
             (list (gethash :edited-piece counts) (gethash :not-scaffold counts) (gethash :valid counts))
             '(1 1 nil)))))

(defun test-schema-compiled ()
  (format t "~%=== the schema-compiled validation pass (internal record of 2026-11-30) ===~%")
  (test-schema-compiled-valid)
  (test-schema-compiled-cells)
  (test-typed-value-white-space)
  (test-typed-value-strict)
  (test-element-ref-properties)
  (test-substitution-group-probe)
  (test-schema-compiled-piece))
