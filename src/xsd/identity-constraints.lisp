;;;; identity-constraints.lisp — xs:unique, xs:key and xs:keyref:
;;;; XSD 1.1 Part 1 §3.11.4 Validation Rule: Identity-constraint Satisfied
;;;; (specs/xmlschema11-1-rec.xml).
;;;;
;;;; THE ONE OWNER of identity-constraint checking, for every host that
;;;; validates: XQuery's validate expression, fn:xsd-validator and XSLT's
;;;; validation all assess through XSD:VALIDATE-INSTANCE, which calls
;;;; CHECK-IDENTITY-CONSTRAINTS here once an element's subtree is assessed.
;;;; Until 2026-10-14 these were local functions of VALIDATE-INSTANCE, and
;;;; xs:keyref was on its `NOT YET' list.
;;;;
;;;; THE PATHS. A constraint's {selector} and {fields} arrive parsed by the
;;;; walker (PARSE-IDENTITY-CONSTRAINT, symbol-walker.lisp) into step lists
;;;; — an optional (:descendant) for a leading `.//', then (:child URI
;;;; LOCAL) and a field's final (:attr URI LOCAL), URI or LOCAL :any for a
;;;; wildcard — the whole restricted XPath of XSD 1.1 Part 1 §3.11.6 since
;;;; 2026-10-19 (SV0a). A constraint outside it is left out by the walker
;;;; and reported (XSD:UNREAD-IDENTITY-CONSTRAINT), never checked by guess.
;;;;
;;;; VALUES are compared as the rule says, `equal or identical … as defined
;;;; by Equality and Identity in [XML Schema: Datatypes]', over each field's
;;;; [schema actual value] (IC-FIELD-KEY, since 2026-10-15): `01' and `1'
;;;; typed xs:integer are one key value. Until then they were compared as
;;;; string values, and were two.

(in-package #:cl-xml-vocabularies/xsd)

(defvar *ic-node-types* nil
  "NIL, or the EQ table VALIDATE-INSTANCE binds for one validation: every
   node it assessed against a type, to that type (recorded where it
   annotates, whether or not the host keeps annotations). A field's key
   value is its node's [schema actual value] under that type
   (IC-FIELD-KEY). 2026-10-15 (afl-lz L10).")

(defun ic-node-types-table (decl)
  "The *IC-NODE-TYPES* an element declared by DECL is validated under: a
   table when DECL carries an identity constraint (its fields lie in the
   subtree about to be assessed) and none is open yet, else the one in
   force — so a validation with no identity constraint makes no table and
   records nothing (a table per validation cost the XSLT validation set
   2 MB, measured 2026-10-15)."
  (or *ic-node-types*
      (and decl (element-decl-identity-constraints decl)
           (make-hash-table :test 'eq))))

(defun ic-step-matches-p (step node)
  "Does NODE (an element for :CHILD, an attribute for :ATTR) pass STEP's
   NameTest — XSD 1.1 Part 1 §3.11.6 [4] NameTest ::= QName | '*' | NCName
   ':*', :ANY standing for the wildcard part?"
  (destructuring-bind (kind uri local) step
    (declare (ignore kind))
    (if (and (stringp uri) (stringp local))
        ;; a whole name: EQ on NODE's stored NAME, the one name matcher's
        ;; comparison (internal record of 2026-11-19)
        (eq (nav:node-name-symbol node) (nav:slice-name-test-symbol uri local))
        ;; a wildcard part: the other part alone
        (and (or (eq local :any) (equal (nav:local-name node) local))
             (or (eq uri :any) (equal (or (nav:namespace-uri node) "") uri))))))

(defun ic-elements-or-self (element)
  "ELEMENT and its descendant elements, in document order: the start a
   leading `.//' gives a path (descendant-or-self)."
  (let ((out '()))
    (labels ((walk (e)
               (push e out)
               (dolist (c (nav:child-nodes e))
                 (when (eq (nav:node-type c) :element) (walk c)))))
      (walk element))
    (nreverse out)))

(defun ic-path-nodes (context steps)
  "The nodes the step list STEPS (PARSE-IC-STEPS) selects from CONTEXT,
   in document order: a leading (:DESCENDANT) starts from CONTEXT's
   elements-or-self, each (:CHILD …) takes the matching child elements of
   the nodes so far, a final (:ATTR …) their matching attributes."
  (let ((nodes (if (equal (first steps) '(:descendant))
                   (progn (setf steps (rest steps)) (ic-elements-or-self context))
                   (list context))))
    (dolist (step steps nodes)
      (setf nodes
            (loop for n in nodes
                  nconc (if (eq (first step) :attr)
                            (remove-if-not (lambda (a) (ic-step-matches-p step a)) (nav:attributes n))
                            (loop for c in (nav:child-nodes n)
                                  when (and (eq (nav:node-type c) :element) (ic-step-matches-p step c))
                                    collect c)))))))

(defun ic-select (element alternatives)
  "The target node set ALTERNATIVES (a selector's or a field's
   |-alternatives) selects from ELEMENT: XSD 1.1 Part 1 §3.11.4 clause 1,
   `The target node set is the set of nodes in that sequence' — a SET, so
   a node two alternatives both select is in it once — in document order."
  (let ((nodes (loop for steps in alternatives append (ic-path-nodes element steps))))
    (if (rest alternatives)
        (nav:sort-into-document-order (remove-duplicates nodes :test #'eq))
        nodes)))

(defun ic-field-node (node field)
  "The one node FIELD (a field's |-alternatives) selects at NODE, :ABSENT
   when it selects none, or :MANY when it selects more than one. XSD 1.1
   Part 1 §3.11.4 clause 3: `F evaluates … to a sequence of nodes S. S
   contains zero or more ·skipped· nodes, at most one node whose
   ·governing· type definition is either a simple type definition or a
   complex type definition with {variety} simple, and no other nodes.'
   Until 2026-10-19 the first match won (the child-and-attribute subset's
   paths are singular in practice; `.//' and wildcards are not, SV0a)."
  (let ((nodes (ic-select node field)))
    (cond ((null nodes) :absent)
          ((rest nodes) :many)
          (t (first nodes)))))

(defun ic-canonical-value (value)
  "VALUE, one [schema actual value], as an EQUAL-comparable datum that is
   EQUAL for two values of one primitive exactly when they are equal or
   identical by XSD 1.1 Part 2 §2.2.1 Identity and §2.2.2 Equality: a decimal
   carrier or an integer its rational (1, 01 and 1.0 one value); a float
   or double its rational, NaN one value (identical to itself), INF and
   -INF their own, 0 and -0 one value (equal); a duration its (months
   seconds), so P1Y is P12M; a date/time value its instant on the timeline
   and whether it has a timezone — 12:00Z and 13:00+01:00 one value, a
   value without a timezone never one with; a list its items'; anything
   else (a string, a boolean, a binary's canonical form) itself."
  (cond
    ((cl-xml-vocabularies/xnum:xpath-decimal-p value)
     (cl-xml-vocabularies/xnum:xpath-decimal-value value))
    ((floatp value)
     (cond ((host:float-nan-p value) :nan)
           ((host:float-infinity-p value) (if (plusp value) :inf :-inf))
           (t (rational value))))
    ((typep value 'cl-xml-vocabularies/datetime:xpath-duration)
     (list :duration
           (cl-xml-vocabularies/datetime:duration-total-months value)
           (cl-xml-vocabularies/datetime:duration-total-seconds value)))
    ((typep value 'structure-object)
     (handler-case
         (list (and (cl-xml-vocabularies/datetime:dt-timezone value) t)
               (cl-xml-vocabularies/datetime:any-datetime-to-seconds value))
       (error () value)))
    (t value)))

(defun ic-typed-key (text type)
  "THE ONE OWNER of a key value from a field's string TEXT and the TYPE its
   node was assessed against (NIL when none governs it): (:UNTYPED TEXT)
   with no type, else the [schema actual value] keyed with its primitive
   (IC-FIELD-KEY's rule). Out of IC-FIELD-KEY 2026-10-20 (W2a), for the
   stream, whose field element's string is gathered from events while the
   tree reads it from the node."
  (if (null type)
      (list :untyped text)
      (multiple-value-bind (value primitive) (schema-actual-value text type)
        (labels ((key (value primitive)
                   (cond ((null primitive) (list :untyped text))
                         ((eq primitive :list)
                          (if (and value (null (cdr value)))
                              (apply #'key (first value))
                              (cons :list (mapcar (lambda (item) (apply #'key item)) value))))
                         (t (list primitive (ic-canonical-value value))))))
          (key value primitive)))))

(defun ic-field-key (node)
  "THE ONE OWNER of a field's key value: NODE's [schema actual value] —
   XSD 1.1 Part 1 §3.11.4 clause 3, `Call that one node's [schema actual
   value] V(N,F)' — as the datum key-sequences are compared by, EQUAL
   exactly when the values are `equal or identical, as defined by Equality
   and Identity in [XML Schema: Datatypes]' (clauses 4.1, 4.2.2, 4.3). The
   value is read under the type this validation assessed NODE against
   (*IC-NODE-TYPES*, XSD:SCHEMA-ACTUAL-VALUE) and keyed with its primitive,
   since XSD 1.1 Part 2 §2.2.2 Equality: `values from different primitive
   data spaces are made artificially unequal'. A list of one item is that item (XSD 1.1 Part 1 §3.11.4:
   `single atomic values are not distinguished from lists with single
   items'). A node no type governs — skipped, or a lax assessment — keys
   by its string value, as every field did until 2026-10-15, when `01' and
   `1' typed xs:integer were two key values (the x86-64 Linux machine's H report). The key is
   IC-TYPED-KEY's, which the stream's step K validator calls too."
  (ic-typed-key (nav:string-value node)
                (and *ic-node-types* (gethash node *ic-node-types*))))

(defun ic-key-sequences (element constraint path complain)
  "The key-sequences of CONSTRAINT's qualified node set at ELEMENT, in
   document order, each as (KEYS . STRINGS): KEYS the members' key values
   (IC-FIELD-KEY), which two key-sequences are compared by, STRINGS their
   string values, which a complaint names. A target node whose
   key-sequence is shorter than {fields} — a field ABSENT — is not in the
   qualified node set (XSD 1.1 Part 1 §3.11.4 clause 4); for a key it is a
   violation, `The target node set and the qualified node set are equal'
   (clause 4.2.1)."
  (destructuring-bind (kind name selectors fields &optional refer namespace status) constraint
    (declare (ignore refer namespace status))
    (loop for node in (ic-select element selectors)
          for nodes = (loop for f in fields
                            for n = (ic-field-node node f)
                            when (eq n :many)
                              ;; clause 3: at most one node a field selects
                              do (funcall complain "~(~a: ~a~) ~a: a field selects more than one node"
                                          path kind name)
                                 (return :skip)
                            when (eq n :absent)
                              do (when (eq kind :key)
                                   (funcall complain "~a: key ~a: a selected element lacks a field"
                                            path name))
                                 (return :skip)
                            collect n)
          unless (eq nodes :skip)
            collect (cons (mapcar #'ic-field-key nodes)
                          (mapcar #'nav:string-value nodes)))))

(defun ic-subtree-p (node ancestor)
  "Is NODE ANCESTOR or one of its descendants? Asked of the navigator's
   ancestor-or-self axis, the walk's one owner."
  (and (member ancestor (nav:axis-ancestor-or-self node) :test #'eq) t))

(defun ic-qname (constraint)
  "CONSTRAINT's QName as (NAMESPACE . NAME): its {target namespace}, the
   sixth of the walker's entry (PARSE-IDENTITY-CONSTRAINT), \"\" for an
   entry that carries none, and its {name}. What a keyref's refer, (URI .
   LOCAL), is matched against since internal record of 2026-11-12 (decision of 2026-11-12)."
  (cons (or (sixth constraint) "") (second constraint)))

(defun ic-node-table (tables refer element)
  "The node table of the key or unique REFER — its (URI . LOCAL), matched
   to the constraint's IC-QNAME — at ELEMENT: every key-sequence TABLES
   recorded for that constraint on ELEMENT or an element in its subtree.
   `node tables are assembled strictly recursively from the node tables of
   descendants, only element information items within the sub-tree rooted
   at the element information item being validated can be referenced
   successfully' (XSD 1.1 Part 1 §3.11.4's note to clause 4.3). Until
   internal record of 2026-11-12 (decision of 2026-11-12) REFER was its local name alone, and a key of
   that name in any namespace answered."
  (loop for (qname holder sequences) in tables
        when (and (equal qname refer) (ic-subtree-p holder element))
          append sequences))

(defun ic-checked-constraints (decl)
  "The identity constraints DECL carries that are checked: every one but a
   keyref whose refer is not judged to name a key or unique of its schema
   document set — :PENDING, or :LEFT-OUT and said (the walker's seventh
   element; JUDGE-PENDING-KEYREFS, internal record of 2026-11-13, decision of 2026-11-09). Until
   internal record of 2026-11-13 such a keyref was never in DECL's list: the walker dropped it
   as it parsed it, before a key walked later was known."
  (remove-if (lambda (c) (and (eq (first c) :keyref) (member (seventh c) '(:pending :left-out))))
             (element-decl-identity-constraints decl)))

(defun check-identity-constraints (element decl path complain tables)
  "XSD 1.1 Part 1 §3.11.4 for every identity constraint DECL carries, at
   ELEMENT, whose subtree is already assessed. COMPLAIN takes a format
   string and arguments; TABLES is a cons whose car accumulates (QNAME
   ELEMENT KEY-SEQUENCES), QNAME the constraint's IC-QNAME, for each unique and key checked so far in this
   validation, which is what a keyref is resolved against.
   - unique and key, clause 4.1 / 4.2.2: `no two members of the qualified
     node set have key-sequences whose members are pairwise equal';
   - keyref, clause 4.3: for each member `there is an entry in that table
     whose key-sequence is equal or identical to the keyref member's'.
   Keyrefs are judged after the element's own keys are recorded, a keyref
   to a key on the same element being one to its node table too."
  (let ((constraints (ic-checked-constraints decl)))
    (dolist (ic (remove :keyref constraints :key #'first))
      (destructuring-bind (kind name &rest more) ic
        (declare (ignore more))
        (let ((seen (make-hash-table :test 'equal))
              (sequences (ic-key-sequences element ic path complain)))
          ;; compared by their KEYS (IC-FIELD-KEY: equal or identical
          ;; values), named by their strings
          (loop for (keys . strings) in sequences
                do (if (gethash keys seen)
                       (funcall complain "~a: ~(~a~) constraint ~a: duplicate value ~{~s~^, ~}"
                                path kind name strings)
                       (setf (gethash keys seen) t)))
          (push (list (ic-qname ic) element (mapcar #'car sequences)) (car tables)))))
    (dolist (ic (remove :keyref constraints :key #'first :test-not #'eq))
      (destructuring-bind (kind name selectors fields refer &optional namespace status) ic
        (declare (ignore kind selectors fields namespace status))
        (let ((table (ic-node-table (car tables) refer element)))
          (loop for (keys . strings) in (ic-key-sequences element ic path complain)
                unless (member keys table :test #'equal)
                  do (funcall complain "~a: keyref ~a: ~{~s~^, ~} is no value of the key ~a"
                              path name strings (cdr refer))))))))
