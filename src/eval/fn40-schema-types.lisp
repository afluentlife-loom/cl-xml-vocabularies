;;;; fn40-schema-types.lisp — fn:schema-type (spec:fn-40#func-schema-type “fn:schema-type”),
;;;; fn:atomic-type-annotation (spec:fn-40#func-atomic-type-annotation “fn:atomic-type-annotation”) and
;;;; fn:node-type-annotation (spec:fn-40#func-node-type-annotation “fn:node-type-annotation”), with the record they all
;;;; answer, fn:schema-type-record (spec:fn-40#schema-type-record “Record fn:schema-type-record”).
;;;;
;;;; WHICH DRAFT. specs/functions-and-operators-40.xml, the QT4 CG Editor's
;;;; Draft of 15 September 2026. Here in src/eval because the record's
;;;; `matches' and `constructor' fields are this module's instance-of and
;;;; cast doors, and the annotation of a node is read through NAV.
;;;;
;;;; ONE BUILDER. %SCHEMA-TYPE-RECORD makes every record from an XSD-TYPE
;;;; object of src/xsd/model.lisp. xs:numeric, xs:untyped and xs:error are
;;;; in XSD:*BUILTIN-REGISTRY* since 2026-10-14 (src/xsd/builtins.lisp);
;;;; until then this file stood in for the first two with keywords. Each
;;;; field reads one component property from one owner:
;;;;
;;;;   name                 {name}, {target namespace}   XSD:XSD-TYPE-QNAME;
;;;;                        anonymous by XSD::ANONYMOUS-SYNTHETIC-NAME-P
;;;;   is-simple            the component's kind          class XSD:XSD-SIMPLE-TYPE
;;;;   base-type            {base type definition}        XSD:XSD-TYPE-BASE
;;;;   primitive-type       {primitive type definition}   XSD:XSD-ATOMIC-TYPE-PRIMITIVE
;;;;   variety              {variety}; for a complex type {content type}.{variety}
;;;;                        classes XSD-ATOMIC-/-LIST-/-UNION-TYPE;
;;;;                        XSD:XSD-COMPLEX-TYPE-CONTENT-TYPE
;;;;   members              {member type definitions}     XSD:XSD-UNION-TYPE-MEMBER-TYPES
;;;;                        {item type definition}        XSD:XSD-LIST-TYPE-ITEM-TYPE
;;;;   simple-content-type  {content type}.{simple type definition}
;;;;                        XSD:XSD-SIMPLE-CONTENT-TYPE
;;;;   matches              SCHEMA-TYPE-INSTANCE-OF-P (eval.lisp)
;;;;   constructor          CAST-VALUE / CAST-TO-SCHEMA-TYPE (eval.lisp)

(in-package #:cl-xml-vocabularies/eval)

(defparameter +complex-variety-names+
  '((:empty . "empty") (:simple . "simple")
    (:element-only . "element-only") (:mixed . "mixed"))
  "A complex type's content-type keyword (XSD:XSD-COMPLEX-TYPE-CONTENT-TYPE)
   as the record's `variety' spells it (spec:fn-40#schema-type-record “Record fn:schema-type-record”).")

(defun %st-builtin (local)
  (cl-xml-vocabularies/xsd:find-type cl-xml-vocabularies/xsd:*builtin-registry*
                                     (cl-xml-vocabularies/xsd:xs-qname local)))

(defun %st-resolved (type)
  "TYPE as a descriptor: a type object as it is, a qname through the
   annotation resolver, NIL as NIL."
  (if (consp type)
      (%xsd-type-of-annotation (cl-xml-vocabularies/xsd:qname-namespace type)
                               (cl-xml-vocabularies/xsd:qname-local type))
      type))

(defun %st-xs-local (type)
  "TYPE's local name when it is a built-in — its name is one
   XSD:*BUILTIN-REGISTRY* holds — else NIL. By name, not by the object: a
   reload repopulates the registry with new objects while a schema assembled
   earlier keeps its base types (the i52 gate, where a type's name lost its
   xs: prefix), and no schema can define a type in the xs: namespace."
  (let ((q (and (typep type 'cl-xml-vocabularies/xsd:xsd-type)
                (cl-xml-vocabularies/xsd:xsd-type-qname type))))
    (and q
         (cl-xml-vocabularies/xsd:find-type cl-xml-vocabularies/xsd:*builtin-registry* q)
         (cl-xml-vocabularies/xsd:qname-local q))))

(defun %st-is-p (type local)
  "Is TYPE the built-in xs:LOCAL itself? By name (%ST-XS-LOCAL)."
  (equal (%st-xs-local type) local))

(defun %st-name (type)
  "`The name of the type. Empty in the case of an anonymous type.'"
  (let* ((q (cl-xml-vocabularies/xsd:xsd-type-qname type))
         (uri (and q (cl-xml-vocabularies/xsd:qname-namespace q)))
         (local (and q (cl-xml-vocabularies/xsd:qname-local q))))
    (cond ((or (null local) (cl-xml-vocabularies/xsd::anonymous-synthetic-name-p local)) nil)
          ((%st-xs-local type)
           (fn-ns:|QName| uri (concatenate 'string "xs:" local)))
          (t (fn-ns:|QName| (or uri "") local)))))

(defun %st-simple-p (type)
  (typep type 'cl-xml-vocabularies/xsd:xsd-simple-type))

(defun %st-base (type)
  "`the type from which this type is derived by restriction or extension';
   `the empty sequence in the case of the type xs:anyType'."
  (%st-resolved (cl-xml-vocabularies/xsd:xsd-type-base type)))

(defun %st-variety (type)
  "The {variety} of a simple type, the {content type}.{variety} of a
   complex one; NIL where `the {variety} in the XSD component model is
   absent, for example for the type xs:anySimpleType'. xs:anyType and
   xs:untyped are mixed (XSD 1.1 Part 1 §3.4.7). xs:anyAtomicType answers
   \"atomic\": the draft does not say, and the QT4 corpus (c459fa05,
   schema-type-006) was followed."
  (typecase type
    (cl-xml-vocabularies/xsd:xsd-union-type "union")
    (cl-xml-vocabularies/xsd:xsd-list-type "list")
    (cl-xml-vocabularies/xsd:xsd-atomic-type "atomic")
    (cl-xml-vocabularies/xsd:xsd-simple-type nil)
    (cl-xml-vocabularies/xsd:xsd-complex-type
     (cdr (assoc (cl-xml-vocabularies/xsd:xsd-complex-type-content-type type)
                 +complex-variety-names+)))
    (t "mixed")))

(defun %st-primitive (type)
  "The primitive type an atomic TYPE `is ultimately derived' from; NIL —
   the field is `Absent if the type is non atomic, or if it is the simple
   type xs:anyAtomicType'. A type the model records no primitive for
   (xs:untypedAtomic) is answered by its base chain: the type whose base
   is xs:anyAtomicType — so xs:untypedAtomic is its own primitive type,
   where the draft does not say and the QT4 corpus (c459fa05,
   node-type-annotation-002) was followed."
  (when (and (typep type 'cl-xml-vocabularies/xsd:xsd-atomic-type)
             (not (%st-is-p type "anyAtomicType")))
    (or (%st-resolved (cl-xml-vocabularies/xsd:xsd-atomic-type-primitive type))
        (find-if (lambda (candidate)
                   (%st-is-p (%st-resolved (cl-xml-vocabularies/xsd:xsd-type-base candidate))
                             "anyAtomicType"))
                 (cl-xml-vocabularies/xsd:xsd-base-chain type)))))

(defun %st-members (type)
  "A union's member types `in order', a list's item type as a list of
   one; :ABSENT `In all other cases'."
  (typecase type
    (cl-xml-vocabularies/xsd:xsd-union-type
     (mapcar #'%st-resolved (cl-xml-vocabularies/xsd:xsd-union-type-member-types type)))
    (cl-xml-vocabularies/xsd:xsd-list-type
     (list (%st-resolved (cl-xml-vocabularies/xsd:xsd-list-type-item-type type))))
    (t :absent)))

(defun %st-simple-content (type)
  "`For a complex type with variety \"simple\"', its {content type}.{simple
   type definition}; NIL otherwise."
  (and (typep type 'cl-xml-vocabularies/xsd:xsd-complex-type)
       (eq (cl-xml-vocabularies/xsd:xsd-complex-type-content-type type) :simple)
       (cl-xml-vocabularies/xsd:xsd-simple-content-type type)))

(defun %st-generalized-atomic-p (type)
  "Is TYPE `a generalized atomic type'? xs:anySimpleType is a simple type
   of no variety, and is not."
  (cond ((not (typep type 'cl-xml-vocabularies/xsd:xsd-simple-type)) nil)
        ((%st-is-p type "anySimpleType") nil)
        (t (%generalized-atomic-schema-type-p type))))

(defun %st-atom (value function)
  "VALUE, one item, atomized to its one atomic item."
  (let ((atom (%fn40-single (atomize (%fn40-single value function)) function)))
    (when (null atom)
      (coded-error "err:XPTY0004 — ~a: an atomic item is required, not the empty sequence" function))
    atom))

(defun %st-matches-p (type atom)
  "Is ATOM `an instance of this type'? An atomic xs: type by the atomic
   hierarchy; a union — xs:numeric and xs:error among them — and a
   schema's type by SCHEMA-TYPE-INSTANCE-OF-P, which asks a union's
   members."
  (cond ((%st-is-p type "anyAtomicType") t)
        ((typep type 'cl-xml-vocabularies/xsd:xsd-union-type) (schema-type-instance-of-p atom type))
        ((%st-xs-local type) (%atom-derives-from-p atom (%st-xs-local type)))
        (t (schema-type-instance-of-p atom type))))

(defun %st-constructible-p (type)
  "Has TYPE a constructor? `The field is absent for complex types and for
   the abstract types xs:anyAtomicType, xs:anySimpleType, and xs:NOTATION.
   It is also absent for all namespace-sensitive types.'"
  (cond ((not (typep type 'cl-xml-vocabularies/xsd:xsd-simple-type)) nil)
        ((or (%st-is-p type "anyAtomicType") (%st-is-p type "anySimpleType")) nil)
        (t (not (namespace-sensitive-schema-type-p type)))))

(defun %st-construct (type value)
  "VALUE as an instance of TYPE, by the constructor function of
   spec:fn-40#constructor-functions-for-xsd-types “Constructor functions for XML Schema built-in atomic types” for an xs: type and of spec:fn-40#constructor-functions-for-user-defined-types “Constructor functions for user-defined atomic and union types” for a schema's; the empty sequence
   for the empty sequence. A constructor call is a cast, so an xs: type
   goes through CAST-VALUE, the one cast pipeline (a list type's items
   and all)."
  (let ((atom (%fn40-single (atomize value) "a schema type's constructor")))
    (cond ((null atom) nil)
          ((%st-xs-local type) (cast-value atom (%st-xs-local type)))
          (t (cast-to-schema-type atom type)))))

(defun %st-function (arity body)
  (cl-xml-vocabularies/fn:make-xpath-function-item
   :arity arity :param-types nil :return-type nil :body body))

(defun %st-as-records (records)
  "RECORDS, maps %SCHEMA-TYPE-RECORD built (one, a list, or NIL), coerced
   to fn:schema-type-record* — the type each of the record's function
   fields declares it returns — so each is LABELLED as that record, as
   BUILTIN-RESULT-DOOR coerces fn:schema-type's own result.
   spec:xpath-40#id-labeled-record-types “Labeled Record Types”: `An item
   matches a labeled record type T only if it is a record that is
   explicitly labeled as being an instance of T'. Until internal record of 2026-11-16
   (decision of 2026-11-16) the records base-type, primitive-type, members and
   simple-content-type returned were unlabelled maps, so
   `schema-type(xs:QName(\"xs:integer\"))?base-type() instance of
   fn:schema-type-record' was false while every field held its declared
   type (internal record of 2026-11-16 R2)."
  (let ((ck:*language-version* :4.0))
    (convert-fn-value records (fn-seq-type-ir "fn:schema-type-record*") nil nil)))

(defun %st-thunk (type)
  "The zero-arity function item answering TYPE's record (TYPE a
   descriptor, a list of them, or NIL for the empty sequence), built when
   called: a base chain is walked only as far as it is asked. Each record
   it answers is labelled fn:schema-type-record (%ST-AS-RECORDS)."
  (%st-function 0 (lambda ()
                    (%st-as-records (if (listp type)
                                        (mapcar #'%schema-type-record type)
                                        (%schema-type-record type))))))

(defun %schema-type-record (type)
  "The fn:schema-type-record (spec:fn-40#schema-type-record “Record fn:schema-type-record”) of the descriptor TYPE: an
   ordinary map of values and function items, a field `absent' being a key
   the map does not hold."
  (let ((variety (%st-variety type))
        (primitive (%st-primitive type))
        (members (%st-members type))
        (content (%st-simple-content type)))
    (xm:map-from-pairs
     (append
      (list (cons "name" (%st-name type))
            (cons "is-simple" (xt:xpath-bool (%st-simple-p type)))
            (cons "base-type" (%st-thunk (%st-base type))))
      (and primitive (list (cons "primitive-type" (%st-thunk primitive))))
      (and variety (list (cons "variety" variety)))
      (and (listp members) (list (cons "members" (%st-thunk members))))
      (and content (list (cons "simple-content-type" (%st-thunk content))))
      (and (%st-generalized-atomic-p type)
           (list (cons "matches"
                       ;; $v converted to the field's type first, at every
                       ;; *SAFETY* (CONVERT-RECORD-FIELD-ARGUMENTS, internal record of 2026-11-08)
                       (%st-function 1 (lambda (value)
                                         (let ((value (first (convert-record-field-arguments
                                                              "schema-type-record" "matches" (list value)))))
                                           (xt:xpath-bool
                                            (%st-matches-p type (%st-atom value "matches")))))))))
      (and (%st-constructible-p type)
           (list (cons "constructor"
                       (%st-function 1 (lambda (value)
                                         (%st-construct type (first (convert-record-field-arguments
                                                                     "schema-type-record" "constructor"
                                                                     (list value)))))))))))))

(defun fn-ns:|schema-type| (name)
  "fn:schema-type($name as xs:QName) as fn:schema-type-record?
   (spec:fn-40#func-schema-type “fn:schema-type”)

   `If the static context (specifically, the in-scope schema types)
   includes a schema type whose name matches $name, the function returns
   a schema-type-record containing information about that schema
   component. Otherwise, the function returns the empty sequence.'"
  (let ((qname (%fn40-single name "fn:schema-type")))
    (unless (cl-xml-vocabularies/fn::xpath-qname-p qname)
      (coded-error "err:XPTY0004 — fn:schema-type: an xs:QName is required, not ~s" name))
    (let* ((uri (or (cl-xml-vocabularies/fn::xpath-qname-namespace qname) ""))
           (local (cl-xml-vocabularies/fn::xpath-qname-local-name qname))
           (type (or (cl-xml-vocabularies/xsd:find-type
                      cl-xml-vocabularies/xsd:*builtin-registry*
                      (cl-xml-vocabularies/xsd:make-qname uri local))
                     (find-in-scope-schema-type uri local))))
      (and type (%schema-type-record type)))))

(defun %st-type-of-atom (atom)
  "The schema type ATOM is an instance of: the user-defined type it was
   made as (XT:TV-SCHEMA-TYPE), else the built-in its type keyword names."
  (or (and (xt:typed-value-p atom) (xt:tv-schema-type atom))
      (%st-builtin (xt:xpath-type-name (xt:xpath-type-of atom)))))

(defun %st-type-of-node (node)
  "The schema type NODE is annotated with. A node no schema validated:
   `For an unvalidated element node, it returns a record representing the
   schema type xs:untyped. For an unvalidated attribute node, it returns a
   record representing the schema type xs:untypedAtomic.'"
  (let ((annotation (nav:type-annotation node)))
    (or (and (consp annotation)
             (%xsd-type-of-annotation (car annotation) (cdr annotation)))
        (%st-builtin (if (eq (nav:node-type node) :element) "untyped" "untypedAtomic")))))

(defun fn-ns:|atomic-type-annotation| (value)
  "fn:atomic-type-annotation($value as xs:anyAtomicType)
   as fn:schema-type-record  (spec:fn-40#func-atomic-type-annotation “fn:atomic-type-annotation”)

   `The fn:atomic-type-annotation function returns a record containing
   information about the type annotation of an atomic item.' A node is
   atomized by the coercion rules, and the atomic item a validated node
   atomizes to already says which schema type it is of
   (%ST-TYPE-OF-ATOM), an anonymous one included."
  (%schema-type-record
   (%st-type-of-atom
    (%st-atom (%fn40-single value "fn:atomic-type-annotation") "fn:atomic-type-annotation"))))

(defun fn-ns:|node-type-annotation| (node)
  "fn:node-type-annotation($node as (element() | attribute()))
   as fn:schema-type-record  (spec:fn-40#func-node-type-annotation “fn:node-type-annotation”)

   `The fn:node-type-annotation function returns a record containing
   information about the type annotation of an element or attribute
   node.'"
  (let ((item (%fn40-single node "fn:node-type-annotation")))
    (unless (and item (nav:node-p item)
                 (member (nav:node-type item) '(:element :attribute)))
      (coded-error "err:XPTY0004 — fn:node-type-annotation: an element or attribute node is required, not ~s"
             node))
    (%schema-type-record (%st-type-of-node item))))
