;;;; subtype-table.lisp — XPath 3.1 appendix §2.5.6.2 (item-type
;;;; subtyping), as data.
;;;;
;;;; THE REQUISITE VARIETY OF THE ITEMTYPE SUBTYPE JUDGMENT. §2.5.3's
;;;; type-hierarchy diagram partitions every ItemType into a coarse
;;;; KIND (node()/element()/attribute()/.../function()/map()/array()/
;;;; the atomic-type family), and §2.5.6.2 gives one rule per pair of
;;;; kinds: either an ancestor edge in the diagram, or "unrelated". A
;;;; PARAMETERIZED ItemType of a given kind (element(name,type),
;;;; map(K,V), array(ST), document-node(inner), function(P...) as R)
;;;; then narrows via a REFINEMENT rule specific to that kind — the
;;;; kind edge says whether the families are related at all; the
;;;; refinement rule says whether these two members of the family are.
;;;;
;;;; Declared-domain-tables item 5 (docs/typing-rung-scope.md §29),
;;;; the subtype-judgment build (2026-08-25). Scoped as the FIRST of
;;;; item 5's three judgments (matches / subtype / coerce) — highest
;;;; rule-to-cell leverage, since §2.5.6.2 is a literal enumeration
;;;; rather than something needing oracle arbitration the way B.2's
;;;; comparison operators did.
;;;;
;;;; What this table does NOT re-litigate: the ATOMIC-TYPE leaf
;;;; lattice already has its own declared table
;;;; (atomic-types.lisp's *builtin-spine*, consulted via
;;;; XPATH-SUBTYPE-P) — an earlier draft of item 5's scope claimed
;;;; this lattice was undeclared; it was not, having been ported from
;;;; /xsd's builtin registry before this table existed. The KIND
;;;; lattice below treats :atomic-type as ONE node and delegates
;;;; entirely to that existing spine for what happens inside it.

(in-package #:cl-xml-vocabularies/types)

(defparameter +item-kind-supertype+
  '(;; XPath 4.0's xnode() (2026-10-15, J2b): the XNode kinds are its
    ;; children, and it is node()'s — spec:xpath-40#id-generalized-node-types “Generalized Node Types” Generalized Node
    ;; Types: `The type node() is equivalent to the choice type jnode() |
    ;; xnode()'. A 3.1 type never holds :XNODE (PARSER:XNODE-TYPE is
    ;; 4.0-only), so every 3.1 kind pair answers as it did.
    (:document-node        . :xnode)
    (:element               . :xnode)
    (:attribute             . :xnode)
    (:text                  . :xnode)
    (:comment               . :xnode)
    (:processing-instruction . :xnode)
    (:namespace-node        . :xnode)
    ;; schema-element(name) / schema-attribute(name) are their OWN
    ;; kinds, not refinements of :element / :attribute — this engine
    ;; models no schema-validated element/attribute derivation (no
    ;; PSVI), so a schema-element(x) instance-of relation to
    ;; element(x) is a claim about validated-content compatibility
    ;; the engine has nothing to check. Declaring the edge anyway
    ;; would assert an unimplemented guarantee; keeping them siblings
    ;; under :node states the honest boundary instead.
    (:schema-element        . :xnode)
    (:schema-attribute      . :xnode)
    (:xnode                 . :node)
    ;; …and XPath 4.0's jnode() (2026-10-15, J2c): spec:xpath-40#id-item-subtype-jnodes “Subtyping JNodes”
    ;; Subtyping JNodes, `A is jnode() (or equivalently, jnode(*)) and B is
    ;; node()'; refined inside the kind by EVAL::JNODE-TYPE-SUBTYPE-P
    (:jnode                 . :node)
    (:node                  . :item)
    ;; Maps and arrays ARE function items (XPath 3.1 §2.5.5.7 Function
    ;; Test / XPath 3.1 §2.5.5.8 Map Test, XPath 3.1 §2.5.5.9 Array Test) —
    ;; confirmed live 2026-08-25: `map{} instance of function(*)`
    ;; and `[1] instance of function(*)` both answer TRUE.
    (:map                   . :function)
    (:array                 . :function)
    (:function              . :item)
    (:atomic-type           . :item))
  "XDM §2.7.4's type-hierarchy diagram, ItemType KINDS only (the
   value-carrying leaves — item(), the 9 node-shaped kinds, the
   function family, and :atomic-type as one node standing for the
   whole atomic lattice below it) — 14 declared edges, 16 with xnode()
   and jnode() (2026-10-15). Read as a
   parent-pointer forest: KIND-SUBTYPE-P below is its reflexive-
   transitive closure. empty-sequence() is deliberately ABSENT: XDM
   treats it as a SEQUENCE-type special case (a sequence of zero
   items satisfies '?'/'*' occurrence, never a raw ItemType an
   individual ITEM can BE), and the existing dispatch
   (SEQUENCE-TYPE-SUBTYPE-P in src/eval/eval.lisp) already handles it
   at that level — folding it into this item-kind lattice would force
   an ItemType shape onto something that structurally isn't one.")

(defun item-type-kind (item-type)
  "The coarse KIND of ITEM-TYPE's parsed IR, or NIL if unrecognised.
   `(:kind-test :node)`/`(:kind-test :element ...)`/etc. all reduce to
   their kind keyword directly; the four grammar-distinguished
   non-kind-test shapes (atomic EQName, function/map/array tests) get
   their own kind label.

   A CHOICE item type `(:choice-type T1 T2 …)' (spec:xpath-40#id-choice-item-types “Choice Item Types” Choice
   Item Types, 2026-10-12) answers :CHOICE, which like :EMPTY-SEQUENCE is
   deliberately OUTSIDE +ITEM-KIND-SUPERTYPE+: its alternatives may be of
   any kinds, so it has no place in a forest of kinds, and the subtype
   judgment settles a choice by its alternatives before it asks for a kind
   (EVAL::ITEM-TYPE-SUBTYPE-P, with +ABSTRACT-KIND-ALTERNATIVES+ below).

   An ENUMERATION type `(:enum-type V1 V2 …)' (spec:xpath-40#id-enumeration-types “Enumeration Types”
   Enumeration Types, 2026-10-12) is of the :ATOMIC-TYPE kind when it has
   one value — `A singleton enumeration type whose enumerated value is E
   is a subtype of xs:string', a refinement inside the atomic kind, with
   no edge of its own — and a :CHOICE when it has several: `An enumeration
   type with multiple enumerated values is a union of singleton
   enumeration types'.

   A RECORD type `(:record-type …)' (spec:xpath-40#id-record-test “Record Types”,
   2026-10-14) is of the :MAP kind — `Record types are added as a new kind
   of ItemType, constraining the value space of maps' — refined inside it
   by its fields (EVAL::RECORD-TYPE-SUBTYPE-P), with no edge of its own.

   A JNODE type `(:jnode-type KEY TYPE)' (spec:xpath-40#id-jnode-types
   (implements), 2026-10-15) is of the :JNODE kind, under :NODE, refined by its key and
   jvalue type (EVAL::JNODE-TYPE-SUBTYPE-P)."
  (cond
    ((and (consp item-type) (eq (car item-type) :kind-test))
     (case (second item-type)
       (:item :item)
       (:empty-sequence :empty-sequence)
       (t (second item-type))))
    ((and (consp item-type) (eq (car item-type) :atomic-type)) :atomic-type)
    ((and (consp item-type) (eq (car item-type) :function-test)) :function)
    ;; :RECORD-REF, a recursive named record type by name (2026-10-19)
    ((and (consp item-type) (member (car item-type) '(:map-test :record-type :record-ref))) :map)
    ((and (consp item-type) (eq (car item-type) :array-test)) :array)
    ((and (consp item-type) (eq (car item-type) :jnode-type)) :jnode)
    ((and (consp item-type) (eq (car item-type) :choice-type)) :choice)
    ((and (consp item-type) (eq (car item-type) :enum-type))
     (if (cddr item-type) :choice :atomic-type))
    (t nil)))

(defparameter +item-kind-lattice+
  (cl-xml-vocabularies/typing-kernel:make-forest-lattice +item-kind-supertype+ :top :item)
  "+ITEM-KIND-SUPERTYPE+ as the typing kernel's forest lattice — the
   same 14 edges, now with join (least common ancestor), meet, and a
   law checker. Built at load, so a table that is not an order (a
   cycle, a kind with two parents) refuses to load rather than
   answering wrongly.")

(defun kind-subtype-p (kind-a kind-b)
  "T iff KIND-A ⊑ KIND-B per +ITEM-KIND-SUPERTYPE+'s reflexive-
   transitive closure — the KIND-LEVEL half of the subtype judgment.
   Does not decide same-kind REFINEMENT (element(x) vs element(y)):
   that is the dispatch's job once it knows the kinds are equal or
   :item, the one kind every other kind climbs to."
  ;; Since 2026-09-07 the walk is the typing kernel's: the table above
  ;; is reified once as +ITEM-KIND-LATTICE+ and this is LATTICE-LEQ on
  ;; it. tools/typing-kernel-check.lisp checks that the lattice IS a
  ;; partial order and that this function answers exactly what the
  ;; parent walk did, on every pair.
  (or (eq kind-a kind-b)
      (eq kind-b :item)
      (cl-xml-vocabularies/typing-kernel:lattice-leq +item-kind-lattice+ kind-a kind-b)))

(defparameter +abstract-kind-alternatives+
  '((:node :xnode :jnode)
    (:xnode :document-node :element :attribute :text :comment
     :processing-instruction :namespace-node)
    (:item :node :atomic-type :function))
  "The ABSTRACT kinds, each with the kinds it is a choice of — the row the
   subtype judgment needs once an item type can be a CHOICE (2026-10-12).
   spec:xpath-40#id-item-subtype-choice “Subtyping of Choice Item Types”: `if one of the
   operands is not a choice item type, then: If it is an abstract item
   type that cannot be extended with new immediate subtypes, then it is
   treated as being equivalent to a choice of its concrete subtypes.
   Specifically: … xnode() is treated as (document-node() | element() |
   attribute() | text() | comment() | processing-instruction() |
   namespace-node()); node() is treated as (xnode() | jnode()) … item() is
   treated as (node() | xs:anyAtomicType | function(*))'. Until 2026-10-15
   (J2b) this engine had no JNodes and no xnode(), so node() was written as
   the seven XNode kinds; xnode() is its own row now, and jnode() the
   other alternative of node()'s (J2c). The third abstract type the
   sentence names, xs:anyAtomicType (`a choice of the 19 XSD primitive
   atomic types … plus xs:untypedAtomic'), lies inside the :ATOMIC-TYPE
   kind and is read from the atomic spine by the judgment itself
   (EVAL::ABSTRACT-ITEM-TYPE-ALTERNATIVES).

   NOT the lattice's children: schema-element() and schema-attribute()
   are kinds of their own under :NODE in +ITEM-KIND-SUPERTYPE+ (the note
   there says why) and the draft's list does not hold them, so each row is
   WRITTEN, and tools/typing-kernel-check.lisp checks that every
   alternative is a kind whose parent in the lattice is the row's kind.")

(defun abstract-kind-alternatives (kind)
  "The kinds the abstract KIND is a choice of (+ABSTRACT-KIND-ALTERNATIVES+),
   or NIL for a kind that is not abstract."
  (cdr (assoc kind +abstract-kind-alternatives+)))

(defun all-item-kinds ()
  "Every KIND named in +ITEM-KIND-SUPERTYPE+, plus :item and
   :empty-sequence (the two kinds with no outgoing edge — :item is
   the root, :empty-sequence is deliberately outside this lattice).
   For test/subtype-matrix.lisp's cell generation — enumerated from
   the table rather than hand-listed a second time, so a kind added
   to the table is a kind the matrix covers automatically."
  (let ((kinds (list :item :empty-sequence)))
    (dolist (edge +item-kind-supertype+)
      (pushnew (car edge) kinds)
      (pushnew (cdr edge) kinds))
    (sort kinds #'string< :key #'symbol-name)))
