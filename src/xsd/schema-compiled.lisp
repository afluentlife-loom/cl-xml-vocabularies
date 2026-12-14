;;;; schema-compiled.lisp — the schema-compiled validation pass over a parsed scaffold: the DEFAULT
;;;; validation of a scaffold document (internal record of 2026-11-30's prototype, adopted by internal record of 2026-12-01, decision of 2026-11-30)
;;;;
;;;; Decision of 2026-11-30 (David 2026-11-30): a schema gives a mostly CLOSED vocabulary known before a document
;;;; is read. The published idea is schema-specific integrated parsing — IBM's XML Screamer (c. 2006)
;;;; and EXI's schema-informed grammars (W3C Efficient XML Interchange 1.0): the parser's tables
;;;; are generated from the schema. This file runs that idea AFTER CL's general scan, over the
;;;; scaffold's columns and source octets. internal record of 2026-11-30 measured three parts; internal record of 2026-12-01 adopted two:
;;;;
;;;;   NAMES: the scan's own name ids (interned once per document) mapped once per distinct pair to the
;;;;       program's numbered names. internal record of 2026-11-30's part (a), a perfect hash generated from the schema over
;;;;       the local names' octets, cost MORE than this (its F3) and was not adopted;
;;;;   (b) CONTENT MODELS: each complex type's content model compiled to a DETERMINISTIC automaton over
;;;;       name ids (Glushkov's position automaton; XSD 1.1 Part 1 §3.8.6.4 Unique Particle
;;;;       Attribution is what makes it deterministic, and a model that is not is refused here), each
;;;;       transition naming the element declaration the child takes;
;;;;   (c) TYPED VALUES: xs:integer, xs:boolean, xs:decimal and xs:date read STRICTLY from the record's
;;;;       octets, the one reading the check and the conversion's input, and every built-in value of the
;;;;       lifted family made once, at validation, kept beside its record for NAV:ANNOTATION-TYPED-VALUE.
;;;;
;;;; THE CONTRACT. The pass answers only for a document it judges VALID, and then annotates exactly the
;;;; nodes, with exactly the types, that the frames would, marks the same insignificant white space, and
;;;; keeps the typed values *ANNOTATION-VALUE-PARSER* would give. Anything else — a violation (whose
;;;; complaint is the frames' to word), or a construct outside its closed part — is a FALLBACK: it
;;;; annotates nothing and the frames run as they always have. Each fallback is named
;;;; (+SC-FALLBACK-CAUSES+) and counted; tools/schema-compiled-differential.lisp holds the pass to the
;;;; frames over every corpus pair (the gate's schema-compiled-differential).
;;;;
;;;; THE TABLES ARE PLAIN DATA (decision of 2026-11-29: a port may load them or delegate validation to CL). Per
;;;; vocabulary list (SC-PROGRAM): the names, an EQUAL table (URI . LOCAL) -> fixnum id. Per complex
;;;; type (SC-TYPE): ALPHABET, a fixnum vector name id -> column (-1: never taken); TRANSITIONS, a fixnum
;;;; vector state * WIDTH + column -> next state (-1: refused), state 0 the start; ACCEPTING, a bit
;;;; vector over states; POSITIONS, a vector state -> the element declaration a child entering it takes;
;;;; ATTRIBUTES, a vector of (NAME-ID USE TYPE). The strict readers are named by built-in local name
;;;; (+SC-CONVERSION-VALIDATES+), the kept types listed (+SC-KEPT-VALUE-TYPES+).
;;;;
;;;; ON unless *SCHEMA-COMPILED-VALIDATION* is NIL (VALIDATE-INSTANCE asks it; NIL is the frames alone,
;;;; the differential's other side).

(in-package #:cl-xml-vocabularies/xsd)

(defvar *schema-compiled-fallbacks* (host:make-hash-table* :test 'eq :synchronized t)
  "Cause keyword -> how many documents the schema-compiled pass sent to the general path for it, and
   :VALID -> how many it answered. Read by the plan's census; cleared by whoever reads it.")

(defparameter +sc-fallback-causes+
  '((:violation . "the document is invalid: the general path words every complaint")
    (:not-scaffold . "not a scaffold or piece document or element (another backend, a stream; a piece
      one when part :PIECES is off)")
    (:edited-piece . "a piece document edited or holding a late attribute: its columns are not its tree")
    (:asked-type-or-partial . "a TYPE (xsl:*/@type) or PARTIAL validation")
    (:lax-mode . "lax validation by declaration lookup")
    (:safety-3 . "*SAFETY* 3: the reference walk runs beside the frames")
    (:side-tables . "identity-constraint or assertion node-type tables bound by the caller")
    (:xsi-type . "an xsi:type attribute")
    (:xsi-nil . "an xsi:nil attribute")
    (:abstract . "an abstract element declaration met")
    (:element-value-constraint . "an element declaration with a default or fixed value")
    (:type-alternatives . "an XSD 1.1 conditional type assignment")
    (:identity-constraints . "xs:unique, xs:key or xs:keyref on a declaration")
    (:lax-any-type . "xs:anyType content: lax descent")
    (:mixed . "mixed content")
    (:all-group . "an xs:all group")
    (:element-wildcard . "xs:any (strict, lax or skip) or open content")
    (:attribute-wildcard . "xs:anyAttribute admitting an undeclared attribute")
    (:substitution-group . "a declaration that heads a substitution group")
    (:nondeterministic . "a content model with no deterministic automaton (UPA broken)")
    (:large-counter . "occurrence bounds too large to unroll")
    (:assertions . "XSD 1.1 assertions on a type")
    (:id-type . "an xs:ID, xs:IDREF(S) or xs:ENTITY value (the document's ID table)")
    (:attribute-value-constraint . "an attribute use or declaration with a default or fixed value")
    (:no-type . "a declaration with no resolvable type")
    (:stale-program . "a declaration the program does not number (its vocabulary changed under it)"))
  "Every cause the schema-compiled pass falls back for, with what it means: the census's rows.")

(defun %sc-part-p (part)
  "Is PART done the schema-compiled way in this run? :AUTOMATA and :TYPED-VALUES inside the pass (the
   general way otherwise); :PIECES, whether a piece document (a constructed result) is offered to the
   pass at all (internal record of 2026-12-01 step 4)."
  (let ((v *schema-compiled-validation*))
    (or (eq v t) (and (listp v) (member part v) t))))

;;; ------------------------------------------------------------------
;;; The program: what is generated from the compiled schema, once per vocabulary list
;;; ------------------------------------------------------------------

(defclass sc-program ()
  ((vocabularies :initarg :vocabularies :reader sc-program-vocabularies)
   (name-count :initarg :name-count :reader sc-program-name-count)
   (name-keys :initarg :name-keys :reader sc-program-name-keys
              :documentation "EQUAL table (uri . local) -> name id: every name the schema can give a node.")
   (heads :initarg :heads :reader sc-program-heads
          :documentation "EQUAL table of \"uri|local\" keys heading a substitution group.")
   (types :initform (make-hash-table :test 'eq) :reader sc-program-types
          :documentation "Type -> its SC-TYPE, compiled on first use.")
   (decls :initform (make-hash-table :test 'eq) :reader sc-program-decls
          :documentation "Element declaration -> the cause it falls back for, or :OK.")
   (kept :initform (make-hash-table :test 'eq) :reader sc-program-kept
         :documentation "Type -> the built-in local name part (c) keeps a value of it by, or :NONE."))
  (:documentation "A schema's generated tables: the names numbered and, type by type, the automata
   (part b) and value kinds (part c)."))

(defclass sc-type ()
  ((type :initarg :type :reader sc-type-type)
   (kind :initarg :kind :initform nil :accessor sc-type-kind
         :documentation ":ELEMENT-ONLY :EMPTY :SIMPLE (a complex type's) or :SIMPLE-TYPE.")
   (cause :initarg :cause :initform nil :accessor sc-type-cause
          :documentation "The fallback cause this type sends a document to the general path for, or NIL.")
   (attributes :initform #() :accessor sc-type-attributes
               :documentation "Simple vector of (NAME-ID USE ATTRIBUTE-TYPE), the effective uses.")
   (required :initform 0 :accessor sc-type-required
             :documentation "How many of the uses are required.")
   (attribute-wildcard :initform nil :accessor sc-type-attribute-wildcard)
   (content-type :initform nil :accessor sc-type-content-type
                 :documentation ":SIMPLE: the simple type the content is judged against.")
   (alphabet :initform nil :accessor sc-type-alphabet
             :documentation "(simple-array fixnum (*)): name id -> column, -1 for a name the model never takes.")
   (width :initform 0 :accessor sc-type-width)
   (transitions :initform nil :accessor sc-type-transitions
                :documentation "(simple-array fixnum (*)): state * width + column -> next state, -1 none.")
   (accepting :initform nil :accessor sc-type-accepting
              :documentation "Simple bit vector: the states the model may end in.")
   (positions :initform #() :accessor sc-type-positions
              :documentation "Simple vector: state -> the element declaration a child entering it takes."))
  (:documentation "One type's generated tables (parts b and c), or the cause it falls back for."))

(defun %sc-collect-names (vocabularies)
  "Every expanded name, (URI . LOCAL), a declaration of VOCABULARIES can give an element or an
   attribute: the global element declarations, and through every type they or the registries reach,
   the local declarations and the attribute uses. Distinct."
  (let ((names (make-hash-table :test 'equal)) (seen (make-hash-table :test 'eq)))
    (labels ((name (q) (setf (gethash (cons (or (qname-namespace q) "") (qname-local q)) names) t))
             (walk-type (type)
               (when (and (typep type 'xsd-complex-type) (not (gethash type seen)))
                 (setf (gethash type seen) t)
                 (dolist (u (effective-attribute-uses type))
                   (name (attribute-decl-qname (attribute-use-decl u))))
                 (let ((m (effective-content-model type)))
                   (when m (walk-particle m)))))
             (walk-particle (p)
               (let ((term (particle-term p)))
                 (typecase term
                   (xsd-element-decl (walk-decl term))
                   (xsd-model-group (mapc #'walk-particle (model-group-particles term))))))
             (walk-decl (d)
               (unless (gethash d seen)
                 (setf (gethash d seen) t)
                 (name (element-decl-qname d))
                 (walk-type (element-decl-type d)))))
      (dolist (v vocabularies)
        (let ((registry (xsd-vocabulary-registry v)))
          (when registry
            (maphash (lambda (k d) (declare (ignore k)) (walk-decl d)) (registry-elements registry))
            (maphash (lambda (k ty) (declare (ignore k)) (walk-type ty)) (registry-types registry))))))
    (loop for k being the hash-keys of names collect k)))

(defun %sc-build-program (vocabularies)
  "VOCABULARIES' program: every name numbered, and the substitution-group heads."
  (let ((name-keys (make-hash-table :test 'equal))
        (heads (make-hash-table :test 'equal))
        (count 0))
    (dolist (name (%sc-collect-names vocabularies))
      (setf (gethash name name-keys) count)
      (incf count))
    (maphash (lambda (member member-heads)
               (declare (ignore member))
               (dolist (h member-heads) (setf (gethash h heads) t)))
             (subst-group-index vocabularies))
    (make-instance 'sc-program :vocabularies vocabularies
                               :name-count count :name-keys name-keys :heads heads)))

(defun %sc-stamp (vocabularies)
  "What a program built from VOCABULARIES depends on that can change under the same objects: each
   vocabulary's registry and how many element declarations and types it holds — a schema walked again
   into a vocabulary already registered for its namespace adds to it (a test's second schema in no
   namespace), and a program built before would not know the new names."
  (mapcar (lambda (v)
            (let ((r (xsd-vocabulary-registry v)))
              (and r (list r (hash-table-count (registry-elements r)) (hash-table-count (registry-types r))))))
          vocabularies))

(defun schema-program (vocabularies)
  "VOCABULARIES' SC-PROGRAM, built once per list: by the list's identity first, then by its CONTENT (the
   same vocabularies, EQ one by one, under the same vocabulary scope), keyed weakly by its first
   vocabulary — and either way only while the vocabularies' stamp (%SC-STAMP) is the one it was built
   under. By content because a caller may make the list afresh at every call — XSLT result validation
   appends the stylesheet's schemas each time (VALIDATE-RESULT-OR-FAIL), and the program rebuilt for
   each of the 6,562 catalog results behind the labels, only to fall back for the schema's assertions,
   nearly doubled that door's cost (internal record of 2026-12-01 step 4)."
  (let ((by-list (load-time-value (host:make-hash-table* :test 'eq :weakness :key :synchronized t)))
        (by-content (load-time-value (host:make-hash-table* :test 'eq :weakness :key :synchronized t)))
        (stamp (%sc-stamp vocabularies)))
    (let ((known (gethash vocabularies by-list)))
      (if (and known (equal (car known) stamp))
          (cdr known)
          (cdr (setf (gethash vocabularies by-list)
                     (cons stamp
                           (let* ((head (first vocabularies))
                                  (hit (find-if (lambda (entry)
                                                  (and (eq (first entry) *vocabulary-scope*)
                                                       (equal (second entry) vocabularies)
                                                       (equal (third entry) stamp)))
                                                (gethash head by-content))))
                             (if hit
                                 (fourth hit)
                                 (let ((program (%sc-build-program vocabularies)))
                                   (push (list *vocabulary-scope* (copy-list vocabularies) stamp program)
                                         (gethash head by-content))
                                   program))))))))))

(defun %sc-qname-id (program qname)
  "QNAME's name id in PROGRAM, or NIL."
  (values (gethash (cons (or (qname-namespace qname) "") (qname-local qname)) (sc-program-name-keys program))))

(defun %sc-term-expr (program term positions)
  "TERM as a regular expression over POSITIONS (an adjustable vector the element declarations are
   pushed on, each push one position): (:SYM P), (:SEQ E...), (:ALT E...). Throws SC-CAUSE for what the
   automata do not take: a wildcard, an xs:all group, a substitution-group head, too many positions."
  (typecase term
    (xsd-element-decl
     (let ((q (element-decl-qname term)))
       ;; the general matcher asks substitution groups of a GLOBAL declaration only
       ;; (CM-NAME-MATCHES-DECLARATION; XSD 1.1 Part 1 §3.3.2.2)
       (when (and (eq (element-decl-scope term) :global)
                  (gethash (%sg-qkey (qname-namespace q) (qname-local q)) (sc-program-heads program)))
         (throw 'sc-cause :substitution-group))
       (when (>= (fill-pointer positions) 4096) (throw 'sc-cause :large-counter))
       (vector-push-extend term positions)
       (list :sym (1- (fill-pointer positions)))))
    (xsd-model-group
     (case (model-group-compositor term)
       (:sequence (cons :seq (mapcar (lambda (p) (%sc-particle-expr program p positions))
                                     (model-group-particles term))))
       (:choice (cons :alt (mapcar (lambda (p) (%sc-particle-expr program p positions))
                                   (model-group-particles term))))
       (t (throw 'sc-cause :all-group))))
    (t (throw 'sc-cause :element-wildcard))))

(defun %sc-particle-expr (program particle positions)
  "PARTICLE's occurrence bounds unrolled over fresh copies of its term: MIN copies, then a star
   (unbounded) or MAX - MIN nested optional copies."
  (let ((min (particle-min-occurs particle)) (max (particle-max-occurs particle))
        (term (particle-term particle)))
    (flet ((copy () (%sc-term-expr program term positions)))
      (if (eql max 0)
          (list :seq)
          (let ((required (loop repeat min collect (copy)))
                (tail (if (eq max :unbounded)
                          (list :star (copy))
                          (let ((inner nil))
                            (loop repeat (- max min)
                                  do (let ((c (copy)))
                                       (setf inner (list :opt (if inner (list :seq c inner) c)))))
                            inner))))
            (cons :seq (if tail (append required (list tail)) required)))))))

(defun %sc-glushkov (expr follow)
  "Glushkov's construction over EXPR: (values NULLABLE FIRST LAST), each position's FOLLOW set (a
   simple vector of lists) extended in place."
  (ecase (first expr)
    (:sym (let ((p (second expr))) (values nil (list p) (list p))))
    (:seq (let ((nullable t) (first '()) (last '()))
            (dolist (e (rest expr))
              (multiple-value-bind (n2 f2 l2) (%sc-glushkov e follow)
                (dolist (x last) (setf (svref follow x) (union (svref follow x) f2)))
                (when nullable (setf first (union first f2)))
                (setf last (if n2 (union last l2) l2)
                      nullable (and nullable n2))))
            (values nullable first last)))
    (:alt (let ((nullable nil) (first '()) (last '()))
            (dolist (e (rest expr))
              (multiple-value-bind (n2 f2 l2) (%sc-glushkov e follow)
                (setf nullable (or nullable n2) first (union first f2) last (union last l2))))
            (values nullable first last)))
    (:star (multiple-value-bind (n f l) (%sc-glushkov (second expr) follow)
             (declare (ignore n))
             (dolist (x l) (setf (svref follow x) (union (svref follow x) f)))
             (values t f l)))
    (:opt (multiple-value-bind (n f l) (%sc-glushkov (second expr) follow)
            (declare (ignore n))
            (values t f l)))))

(defun %sc-compile-automaton (program st particle)
  "PARTICLE's deterministic automaton into ST: state 0 the start, state P (P >= 1) the position P was
   last matched, a transition per (state, name) taking the declaration at its target. Two positions of
   one name in one follow set is a model with no deterministic automaton (:NONDETERMINISTIC)."
  (let ((positions (make-array 16 :adjustable t :fill-pointer 1 :initial-element nil)))
    (let* ((expr (%sc-particle-expr program particle positions))
           (n (fill-pointer positions))
           (follow (make-array n :initial-element '()))
           (names (make-array n :element-type 'fixnum :initial-element -1))
           (alphabet (make-array (sc-program-name-count program) :element-type 'fixnum :initial-element -1))
           (width 0))
      (multiple-value-bind (nullable first last) (%sc-glushkov expr follow)
        (loop for p from 1 below n
              for id = (%sc-qname-id program (element-decl-qname (aref positions p)))
              ;; a declaration the program does not number: its vocabulary changed under it in a way
              ;; the stamp did not see — the frames, not an error
              do (unless id (throw 'sc-cause :stale-program))
                 (setf (aref names p) id)
                 (when (= -1 (aref alphabet id))
                   (setf (aref alphabet id) width)
                   (incf width)))
        (let ((transitions (make-array (max 1 (* n width)) :element-type 'fixnum :initial-element -1))
              (accepting (make-array n :element-type 'bit :initial-element 0)))
          (dotimes (s n)
            (dolist (q (if (zerop s) first (svref follow s)))
              (let ((cell (+ (* s width) (aref alphabet (aref names q)))))
                (cond ((= -1 (aref transitions cell)) (setf (aref transitions cell) q))
                      ((/= q (aref transitions cell)) (throw 'sc-cause :nondeterministic))))))
          (when nullable (setf (sbit accepting 0) 1))
          (dolist (q last) (setf (sbit accepting q) 1))
          (setf (sc-type-alphabet st) alphabet (sc-type-width st) width
                (sc-type-transitions st) transitions (sc-type-accepting st) accepting
                (sc-type-positions st) (coerce positions 'simple-vector)))))))

(defun %sc-compile-complex (program type st)
  "A complex TYPE's tables into ST, or a throw of the cause it falls back for: its attribute uses by
   name id, its content kind, and for element-only content its automaton."
  (when (xsd-effective-assertions type) (throw 'sc-cause :assertions))
  (let ((uses '()) (required 0))
    (dolist (u (effective-attribute-uses type))
      (let* ((decl (attribute-use-decl u)) (a-type (attribute-decl-type decl)))
        (when (or (attribute-use-default u) (attribute-use-fixed u) (attribute-decl-fixed decl))
          (throw 'sc-cause :attribute-value-constraint))
        (when (and a-type (id-table-type-p a-type)) (throw 'sc-cause :id-type))
        (when (attribute-use-required-p u) (incf required))
        (push (list (%sc-qname-id program (attribute-decl-qname decl)) u a-type) uses)))
    (setf (sc-type-attributes st) (coerce (nreverse uses) 'simple-vector)
          (sc-type-required st) required
          (sc-type-attribute-wildcard st) (and (effective-attribute-wildcard type) t)))
  (let ((content (xsd-complex-type-content-type type)))
    (setf (sc-type-kind st) content)
    (case content
      (:mixed (throw 'sc-cause :mixed))
      (:element-only
       (let ((model (effective-content-model type)))
         (if model
             (%sc-compile-automaton program st model)
             ;; element-only with no particle: nothing but the empty sequence
             (setf (sc-type-alphabet st)
                   (make-array (sc-program-name-count program) :element-type 'fixnum :initial-element -1)
                   (sc-type-width st) 0
                   (sc-type-transitions st) (make-array 1 :element-type 'fixnum :initial-element -1)
                   (sc-type-accepting st) (make-array 1 :element-type 'bit :initial-element 1)
                   (sc-type-positions st) (vector nil)))))
      (:simple
       (let ((content-type (simple-content-validation-type type)))
         (when (id-table-type-p content-type) (throw 'sc-cause :id-type))
         (setf (sc-type-content-type st) content-type))))))

(defun sc-type-program (program type)
  "TYPE's SC-TYPE in PROGRAM, compiled on first use: its tables, or the cause it falls back for."
  (or (gethash type (sc-program-types program))
      (setf (gethash type (sc-program-types program))
            (let ((st (make-instance 'sc-type :type type)))
              (setf (sc-type-cause st)
                    (catch 'sc-cause
                      (cond ((null type) (throw 'sc-cause :no-type))
                            ;; xs:anyType: the general path's lax descent (%FRAME-BEGIN-CONTENT)
                            ((%anytype-p type) (throw 'sc-cause :lax-any-type))
                            ((typep type 'xsd-complex-type) (%sc-compile-complex program type st))
                            (t (when (id-table-type-p type) (throw 'sc-cause :id-type))
                               (setf (sc-type-kind st) :simple-type)))
                      nil))
              st))))

(defun sc-declaration-cause (program decl)
  "The cause an element DECLARATION sends its document to the general path for — what the general
   path asks at the start tag before the type (cvc-elt 2, 5, XSD 1.1 conditional types, identity
   constraints) — or NIL."
  (let ((cause (or (gethash decl (sc-program-decls program))
                   (setf (gethash decl (sc-program-decls program))
                         (cond ((element-decl-abstract decl) :abstract)
                               ((or (element-decl-default decl) (element-decl-fixed decl))
                                :element-value-constraint)
                               ((element-decl-type-alternatives decl) :type-alternatives)
                               ((element-decl-identity-constraints decl) :identity-constraints)
                               (t :ok))))))
    (if (eq cause :ok) nil cause)))

(defparameter +sc-kept-value-types+
  '("integer" "boolean" "decimal" "float" "double" "long" "int" "short" "byte"
    "nonNegativeInteger" "positiveInteger" "negativeInteger" "nonPositiveInteger"
    "unsignedLong" "unsignedInt" "unsignedShort" "unsignedByte"
    "date" "dateTime" "time" "duration" "dayTimeDuration" "yearMonthDuration"
    "gYear" "gYearMonth" "gMonth" "gMonthDay" "gDay"
    "string" "normalizedString" "token" "language" "Name" "NCName" "NMTOKEN" "anyURI"
    "hexBinary" "base64Binary")
  "The built-in types whose typed value part (c) keeps: NAV:ANNOTATION-TYPED-VALUE's lifted family
   less the qualified names (their value reads the node's namespaces), the list types (a fresh
   sequence each time) and the ID family (never validated here). Only a built-in type is kept: a
   user-defined type's value is cast through the in-scope schemas when it is read, which a value
   kept from the validation's scope could disagree with.")

(defparameter +sc-conversion-validates+
  ;; xs:boolean's value is the reader's since internal record of 2026-12-01 repaired the
  ;; parser's white space (F-boolean: a valid "\n true\n" read :FALSE;
  ;; xsdtests typeDef00101m1_p): the two now agree on every form
  '(("integer" %sc-octets-integer t) ("boolean" %sc-octets-boolean t)
    ("decimal" %sc-octets-decimal-p nil) ("date" %sc-octets-date-p nil))
  "(LOCAL READER VALUE-P): the built-in types part (c) judges STRICTLY from the octets, so that one
   reading is the check and one conversion the typed value (XSD 1.1 Part 2 §3.4.13.1 integer,
   XSD 1.1 Part 2 §3.3.2.2 boolean, XSD 1.1 Part 2 §3.3.3 decimal, XSD 1.1 Part 2 §3.3.9.2 date; white
   space collapsed, XSD 1.1 Part 2 §4.3.6). READER answers only for a
   form in the type's lexical space — the value itself (VALUE-P), or T, the value then made by the
   parser from a form already known valid — and NIL for anything it does not vouch for, which the
   general path then decides. Not *ANNOTATION-VALUE-PARSER*: it was lenient until internal record of 2026-12-01 made it
   decline a form outside the lexical space (an xs:integer \"x\" read :NAN, an xs:boolean \"TRUE\"
   :FALSE, an xs:decimal \"1e3\" 1000; internal record of 2026-11-30 S2), and a strict parse of a string is still a string
   made first — the octets are read once, here.")

(defun %sc-octets-integer (node)
  "NODE's content octets read as an xs:integer lexical form (XSD 1.1 Part 2 §3.4.13.1:
   optional sign, digits; white space collapsed around it), or NIL when they are not one, or not kept."
  (multiple-value-bind (octets start end) (nav:node-content-octets node)
    (when octets
      (let ((i start) (sign 1) (value 0) (digits 0))
        (declare (type fixnum i digits sign))
        (flet ((ws-p (b) (member b '(9 10 13 32))))
          (loop while (and (< i end) (ws-p (aref octets i))) do (incf i))
          (when (and (< i end) (member (aref octets i) '(43 45)))
            (when (= (aref octets i) 45) (setf sign -1))
            (incf i))
          (loop while (and (< i end) (<= 48 (aref octets i) 57))
                do (setf value (+ (* value 10) (- (aref octets i) 48))) (incf i) (incf digits))
          (loop while (and (< i end) (ws-p (aref octets i))) do (incf i))
          (and (= i end) (plusp digits) (* sign value)))))))

(defun %sc-octets-boolean (node)
  "NODE's content octets read as an xs:boolean lexical form (XSD 1.1 Part 2 §3.3.2.2: true,
   false, 1, 0; white space collapsed around it), :TRUE or :FALSE, or NIL when they are not one, or not
   kept."
  (multiple-value-bind (octets start end) (nav:node-content-octets node)
    (when octets
      (flet ((ws-p (b) (member b '(9 10 13 32))))
        (let ((s start) (e end))
          (loop while (and (< s e) (ws-p (aref octets s))) do (incf s))
          (loop while (and (< s e) (ws-p (aref octets (1- e)))) do (decf e))
          (flet ((is (word) (and (= (- e s) (length word))
                                 (loop for i from s below e for c across word
                                       always (= (aref octets i) (char-code c))))))
            (cond ((or (is "true") (is "1")) :true)
                  ((or (is "false") (is "0")) :false))))))))

(defun %sc-octets-trimmed (node)
  "NODE's content octets with the white space around them dropped (the collapse every non-string
   built-in applies): (values OCTETS START END), or NIL when not kept, or holding white space inside."
  (multiple-value-bind (octets start end) (nav:node-content-octets node)
    (when octets
      (flet ((ws-p (b) (member b '(9 10 13 32))))
        (let ((s start) (e end))
          (loop while (and (< s e) (ws-p (aref octets s))) do (incf s))
          (loop while (and (< s e) (ws-p (aref octets (1- e)))) do (decf e))
          (unless (loop for i from s below e thereis (ws-p (aref octets i)))
            (values octets s e)))))))

(defun %sc-octets-decimal-p (node)
  "Are NODE's octets an xs:decimal lexical form (XSD 1.1 Part 2 §3.3.3: an optional sign,
   then digits with at most one point and at least one digit)? Every such form is a valid xs:decimal."
  (multiple-value-bind (octets s e) (%sc-octets-trimmed node)
    (when octets
      (let ((i s) (digits 0) (points 0))
        (when (and (< i e) (member (aref octets i) '(43 45))) (incf i))
        (loop while (< i e)
              do (let ((b (aref octets i)))
                   (cond ((<= 48 b 57) (incf digits))
                         ((= b 46) (incf points))
                         (t (return-from %sc-octets-decimal-p nil))))
                 (incf i))
        (and (plusp digits) (<= points 1))))))

(defun %sc-digits (o start count)
  "The COUNT ASCII digits of O from START as a number, or NIL when any is not a digit."
  (loop with v = 0
        for i from start below (+ start count)
        for b = (aref o i)
        unless (<= 48 b 57) return nil
        do (setf v (+ (* v 10) (- b 48)))
        finally (return v)))

(defun %sc-date-fields (o s)
  "(values YEAR MONTH DAY) of the YYYY-MM-DD at O[S], or NIL when it is not that shape."
  (let ((y (%sc-digits o s 4)) (m (%sc-digits o (+ s 5) 2)) (d (%sc-digits o (+ s 8) 2)))
    (when (and y m d (= (aref o (+ s 4)) 45) (= (aref o (+ s 7)) 45))
      (values y m d))))

(defun %sc-days-in-month (year month)
  "The days MONTH has in YEAR, proleptic Gregorian."
  (if (= month 2)
      (if (and (zerop (mod year 4)) (or (plusp (mod year 100)) (zerop (mod year 400)))) 29 28)
      (nth (1- month) '(31 28 31 30 31 30 31 31 30 31 30 31))))

(defun %sc-date-timezone-p (o start end)
  "Is O[START, END) nothing, Z, or +hh:mm / -hh:mm within 14:00 (XSD 1.1 Part 2 §3.3.9.2)?"
  (case (- end start)
    (0 t)
    (1 (= (aref o start) 90))
    (6 (let ((hh (%sc-digits o (+ start 1) 2)) (mm (%sc-digits o (+ start 4) 2)))
         (and (member (aref o start) '(43 45)) (= (aref o (+ start 3)) 58) hh mm
              (<= mm 59) (or (< hh 14) (and (= hh 14) (zerop mm))))))))

(defun %sc-octets-date-p (node)
  "Are NODE's octets an xs:date lexical form this reader can vouch for (XSD 1.1 Part 2 §3.3.9.2):
   YYYY-MM-DD with a year 0001 to 9999, a month 01 to 12, a day that month has in that year (proleptic
   Gregorian leap years), and an optional Z or +hh:mm / -hh:mm within 14:00? NIL — the general path to
   decide — for anything else, a valid form included (a negative or five-digit year, year 0000, which
   XSD 1.0 and XSD 1.1 judge differently)."
  (multiple-value-bind (o s e) (%sc-octets-trimmed node)
    (and o (member (- e s) '(10 11 16))
         (multiple-value-bind (y m d) (%sc-date-fields o s)
           (and y (<= 1 y 9999) (<= 1 m 12) (<= 1 d (%sc-days-in-month y m))
                (%sc-date-timezone-p o (+ s 10) e))))))

(defun %sc-kept-local (program type)
  "The built-in local name part (c) keeps TYPE's values by (one of +SC-KEPT-VALUE-TYPES+, TYPE itself
   the built-in), or :NONE — asked once per type in PROGRAM."
  (or (gethash type (sc-program-kept program))
      (setf (gethash type (sc-program-kept program))
            (let ((q (xsd-type-qname type)))
              (or (and q (equal (qname-namespace q) "http://www.w3.org/2001/XMLSchema")
                       (find (qname-local q) +sc-kept-value-types+ :test #'string=))
                  :none)))))

(defun %sc-typed-value (program type node-fn text-fn)
  "The typed value NAV:ANNOTATION-TYPED-VALUE would give the (valid) node NODE-FN makes, annotated with
   TYPE, made now, or NIL when TYPE is not one part (c) keeps (%SC-KEPT-LOCAL) or the parser declines.
   xs:integer is read from the octets; every other kept type through *ANNOTATION-VALUE-PARSER* over
   the string TEXT-FN gives, as the reader would."
  (let ((local (%sc-kept-local program type)))
    (unless (eq local :none)
      (let ((node (funcall node-fn)))
        (or (and (string= local "integer") (%sc-octets-integer node))
            (and nav:*annotation-value-parser*
                 (funcall nav:*annotation-value-parser* (funcall text-fn)
                          "http://www.w3.org/2001/XMLSchema" local node)))))))

(defun %sc-value-valid-p (node element-fn text-fn type)
  "The general path's verdict on NODE's value against the simple TYPE, by its own steps in its own
   order — for an element (NODE the element ELEMENT-FN makes) %FRAME-FINISH-SIMPLE then
   %VALIDATE-SIMPLE, for an attribute NOTE-ATTRIBUTE-VALUE-VERDICT: the octets first, where they settle
   it, then the string TEXT-FN makes, a qualified name resolved in the element's namespaces — so a
   value is valid here exactly when it is there."
  (or (if (eq (nav:node-type node) :attribute) (octets-settle-type-p node type) (element-octets-settle-type-p node type))
      (let ((text (funcall text-fn)))
        (multiple-value-bind (ok kind) (validate-value-against-type text type)
          (cond ((and (type-derived-from-qname-or-notation-p type)
                      (qname-literal-complaint text (funcall element-fn) type))
                 nil)
                ((and (not ok) (eq kind :no-lexical-parser)) t)
                (t ok))))))

(defclass sc-run ()
  ((program :initarg :program :reader sc-run-program)
   (doc :initarg :doc :reader sc-run-doc)
   (backend :initarg :backend :reader sc-run-backend
            :documentation ":SCAFFOLD (a parsed document's columns and source octets) or :PIECE (a
             constructed result's piece-table columns, internal record of 2026-12-01 step 4).")
   (vocabularies :initarg :vocabularies :reader sc-run-vocabularies)
   (automata-p :initarg :automata-p :reader sc-run-automata-p)
   (typed-p :initarg :typed-p :reader sc-run-typed-p)
   (columns :initarg :columns :reader sc-run-columns
            :documentation "Plist of the document's columns as simple vectors. A scaffold's: :PARENTS
             :RECORDS (its record count, a fixnum) :NEXT-SIBLINGS :ATTR-COUNTS :CONTENT-OFFS
             :CONTENT-LENS :KINDS :FLAGS :URI-IDS :LOCAL-IDS — no :FIRST-CHILDREN, which it derives
             (%SC-FIRST-CHILD, internal record of 2026-12-08). A piece document's: :FIRST-CHILDREN :NEXT-SIBLINGS
             :ATTR-COUNTS :KINDS :NAME-IDS.")
   (name-map :initarg :name-map :reader sc-run-name-map
             :documentation "Simple vector: the document's local-name id -> ((URI-ID . NAME-ID) ...), the
              program's name id of each pair asked (-1: no such name); a piece document's name id ->
              ((0 . NAME-ID)). Why not a perfect hash of the schema's names, measured:
              spec:doc-validation#perfect-hash (cites) “Not adopted: a perfect hash of the schema's names”.")
   (annotations :initform '() :accessor sc-run-annotations
                :documentation "(RECORD . TYPE), newest first: the annotations to write if the document is valid.")
   (marks :initform '() :accessor sc-run-marks
          :documentation "Records of insignificant white space, newest first.")
   (typed :initform '() :accessor sc-run-typed
          :documentation "(RECORD . VALUE), the typed values part (c) made."))
  (:documentation "One schema-compiled pass over one scaffold or piece document."))

(defun %sc-data (vector)
  "VECTOR's simple data vector (a scaffold column: adjustable, never displaced)."
  (host:with-array-data ((data vector) (start) (end))
    (declare (ignore end))
    (assert (zerop start))
    data))

(defun %sc-make-run (program doc vocabularies)
  "A pass of PROGRAM over DOC — a scaffold document, or a piece document (a constructed result: its
   columns have the scaffold's shape, names interned once into its QNAMES; internal record of 2026-12-01 step 4) — the
   parts as *SCHEMA-COMPILED-VALIDATION* turns them on. A piece document's typed values are not kept
   (NAV:KEEP-TYPED-VALUES is the scaffold's); its values are judged the general way."
  (if (typep doc 'nav::piece-document)
      (make-instance 'sc-run
                     :program program :doc doc :vocabularies vocabularies :backend :piece
                     :automata-p (%sc-part-p :automata) :typed-p nil
                     :columns (list :first-children (%sc-data (nav::pd-first-children doc))
                                    :next-siblings (%sc-data (nav::pd-next-siblings doc))
                                    :attr-counts (%sc-data (nav::pd-attr-counts doc))
                                    :kinds (%sc-data (nav::pd-kinds doc))
                                    :name-ids (%sc-data (nav::pd-name-ids doc)))
                     :name-map (make-array (length (nav::pd-qnames doc)) :initial-element '()))
      (make-instance 'sc-run
                     :program program :doc doc :vocabularies vocabularies :backend :scaffold
                     :automata-p (%sc-part-p :automata) :typed-p (%sc-part-p :typed-values)
                     ;; no :FIRST-CHILDREN: a scaffold derives it (%SC-FIRST-CHILD, internal record of 2026-12-08)
                     :columns (list :parents (%sc-data (nav::sd-parents doc))
                                    :records (fill-pointer (nav::sd-kinds doc))
                                    :next-siblings (%sc-data (nav::sd-next-siblings doc))
                                    :attr-counts (%sc-data (nav::sd-attr-counts doc))
                                    :content-offs (%sc-data (nav::sd-content-offs doc))
                                    :content-lens (%sc-data (nav::sd-content-lens doc))
                                    :kinds (%sc-data (nav::sd-kinds doc))
                                    :flags (%sc-data (nav::sd-flagbits doc))
                                    :uri-ids (nav::sd-uri-ids doc)
                                    :local-ids (nav::sd-local-ids doc))
                     :name-map (make-array (length (nav::sd-name-strings doc)) :initial-element '()))))

(defun %sc-node (run record)
  "RECORD of RUN's document as a navigator node, made only where a node is needed."
  (if (eq (sc-run-backend run) :piece)
      (nav::piece-node-at (sc-run-doc run) record)
      (nav::scaffold-node (sc-run-doc run) record)))

(defun %sc-name-parts (run record)
  "RECORD's expanded name in RUN's document: (values URI LOCAL), URI \"\" for no namespace."
  (let ((columns (sc-run-columns run)) (doc (sc-run-doc run)))
    (if (eq (sc-run-backend run) :piece)
        (destructuring-bind (prefix local uri)
            (aref (nav::pd-qnames doc) (aref (getf columns :name-ids) record))
          (declare (ignore prefix))
          (values (or uri "") local))
        (let ((strings (nav::sd-name-strings doc)))
          (values (svref strings (aref (getf columns :uri-ids) record))
                  (svref strings (aref (getf columns :local-ids) record)))))))

(defun %sc-stop (outcome detail)
  "End the pass: OUTCOME :VIOLATION (DETAIL what was refused) or :FALLBACK (DETAIL the cause)."
  (throw 'sc-outcome (values outcome detail)))

(defun %sc-name-id (run record)
  "RECORD's name id in RUN's program, -1 when the program has no such name: the document's own name ids
   — a scaffold's URI id and local-name id, interned once per document by the scan; a piece document's
   name id, interned once per distinct name by its builder — mapped to the program's, once per distinct
   name (SC-RUN-NAME-MAP). Not internal record of 2026-11-30's part (a), a perfect hash over the local name's octets, which
   cost 2% MORE than this string way (internal record of 2026-11-30 F3; decision of 2026-11-30)."
  (let* ((columns (sc-run-columns run))
         (piece (eq (sc-run-backend run) :piece))
         (slot (aref (the (simple-array (signed-byte 32) (*))
                          (getf columns (if piece :name-ids :local-ids)))
                     record))
         (sub (if piece 0 (aref (the (simple-array (signed-byte 32) (*)) (getf columns :uri-ids)) record)))
         (map (sc-run-name-map run))
         (entry (assoc sub (svref map slot))))
    (if entry
        (cdr entry)
        (let ((id (multiple-value-bind (uri local) (%sc-name-parts run record)
                    (or (gethash (cons uri local) (sc-program-name-keys (sc-run-program run))) -1))))
          (push (cons sub id) (svref map slot))
          id))))

(defun %sc-whitespace-p (run record)
  "Is the text RECORD white space only (XML 1.0 §2.3 S)? A scaffold's read from its source octets, a
   record whose content the scan decoded — and a piece document's — asked of the general predicate."
  (let ((columns (sc-run-columns run)))
    (if (or (eq (sc-run-backend run) :piece) (logbitp 0 (aref (getf columns :flags) record)))
        (nav:node-whitespace-only-p (%sc-node run record))
        (let* ((source (nav::sd-source (sc-run-doc run)))
               (start (aref (getf columns :content-offs) record))
               (end (+ start (aref (getf columns :content-lens) record))))
          (loop for i from start below end
                always (member (aref source i) '(9 10 13 32)))))))

(defun %sc-first-child (run record)
  "RECORD's first child in RUN's document, -1 for none: a piece document's stored column; a scaffold's
   DERIVED from its attribute counts and parents (NAV::RD-FIRST-CHILD; internal record of 2026-12-08, decision of 2026-12-08: a
   parsed scaffold stores no first child)."
  (let ((columns (sc-run-columns run)))
    (if (eq (sc-run-backend run) :piece)
        (aref (the nav::record-index-simple (getf columns :first-children)) record)
        (nav::rd-first-child (getf columns :attr-counts) (getf columns :parents)
                             (getf columns :records) record))))

(defun %sc-next-sibling (run record)
  "RECORD's next sibling in RUN's document, -1 for none: a piece document's stored column, a scaffold's
   through NAV::RD-NEXT-SIBLING (internal record of 2026-12-08)."
  (let ((columns (sc-run-columns run)))
    (if (eq (sc-run-backend run) :piece)
        (aref (the nav::record-index-simple (getf columns :next-siblings)) record)
        (nav::rd-next-sibling (getf columns :next-siblings) record))))

(defun %sc-attr-count (run record)
  "How many attribute records follow RECORD in RUN's document: a piece document's stored column, a
   scaffold's through NAV::RD-ATTR-COUNT (internal record of 2026-12-08)."
  (let ((columns (sc-run-columns run)))
    (if (eq (sc-run-backend run) :piece)
        (aref (the nav::record-index-simple (getf columns :attr-counts)) record)
        (nav::rd-attr-count (getf columns :attr-counts) record))))

(defmacro %sc-do-children ((var run record) &body body)
  "BODY with VAR each child record of RECORD in RUN's document, in document order (the scaffold's
   first-child / next-sibling chain; attributes are not on it)."
  (let ((r (gensym "RUN")))
    `(let ((,r ,run))
       (loop for ,var = (%sc-first-child ,r ,record) then (%sc-next-sibling ,r ,var)
             while (/= ,var -1)
             do (progn ,@body)))))

(defun %sc-simple-text (run record)
  "The text an element RECORD of simple content is judged by — VALIDATION-ELEMENT-TEXT's: none is the
   empty string, one text child its own string, several joined. An element child is a violation
   (element content in a simple type or simple content)."
  (let ((kinds (getf (sc-run-columns run) :kinds)) (texts 0) (last -1))
    (%sc-do-children (c run record)
      (case (aref kinds c)
        (#.nav::+kind-element+ (%sc-stop :violation "element content in simple content"))
        (#.nav::+kind-text+ (incf texts) (setf last c))))
    (case texts
      (0 "")
      (1 (if (eq (sc-run-backend run) :piece)
             (nav:string-value (%sc-node run last))
             (nav::sd-content-at (sc-run-doc run) last)))
      (t (validation-element-text (%sc-node run record))))))

(defun %sc-keep (run record type text-fn)
  "RECORD annotated with TYPE if the document proves valid, and with part (c) its typed value made now
   (its slice node made only then)."
  (push (cons record type) (sc-run-annotations run))
  (when (sc-run-typed-p run)
    (let ((v (%sc-typed-value (sc-run-program run) type
                              (lambda () (%sc-node run record)) text-fn)))
      (when v (push (cons record v) (sc-run-typed run))))))

(defun %sc-strict-value (program type node)
  "(values VALID-P VALUE): whether NODE's octets are vouched valid for TYPE by a strict reader
   (+SC-CONVERSION-VALIDATES+, TYPE itself the built-in), and the value the reader made, NIL when it
   leaves the conversion to the parser. (values NIL NIL): not vouched for — the general path decides."
  (let ((entry (assoc (%sc-kept-local program type) +sc-conversion-validates+ :test #'equal)))
    (when entry
      (let ((r (funcall (second entry) node)))
        (if (third entry) (values (and r t) r) (values r nil))))))

(defun %sc-settle-value (run record node element-fn text-fn type)
  "The value of RECORD (NODE, of ELEMENT-FN's element) against the simple TYPE, kept with its
   annotation. Part (c): a strict reader (+SC-CONVERSION-VALIDATES+) vouching for the octets is the
   check, and its value — or the parser's, over a form now known valid — the typed value; anything it
   does not vouch for, and everything with part (c) off, the general path's steps decide
   (%SC-VALUE-VALID-P), part (c) then converting the valid value (%SC-TYPED-VALUE). An invalid value
   is a violation."
  (let ((program (sc-run-program run)) (typed-p (sc-run-typed-p run)))
    (multiple-value-bind (vouched value) (and typed-p (%sc-strict-value program type node))
      (unless vouched
        (unless (%sc-value-valid-p node element-fn text-fn type)
          (%sc-stop :violation "a value its type refuses")))
      (when (and typed-p (null value))
        (setf value (%sc-typed-value program type (lambda () node) text-fn)))
      (push (cons record type) (sc-run-annotations run))
      (when value (push (cons record value) (sc-run-typed run))))))

(defun %sc-exempt-attribute-p (run attribute)
  "Is the ATTRIBUTE record one no attribute use governs — xsi:*, a namespace declaration
   (%EXEMPT-ATTRIBUTE-P)? xsi:type and xsi:nil end the pass: their fallbacks."
  (multiple-value-bind (uri local) (%sc-name-parts run attribute)
    (cond ((string= uri +xsi-uri+)
           (cond ((string= local "type") (%sc-stop :fallback :xsi-type))
                 ((string= local "nil") (%sc-stop :fallback :xsi-nil))
                 (t t)))
          (t (%exempt-attribute-p uri local)))))

(defun %sc-attributes (run record st element-fn)
  "The attributes of the element RECORD (its node ELEMENT-FN's, made only to resolve a qualified name)
   against the complex type ST: each declared and
   valid, every required one present (%VALIDATE-ATTRIBUTES), each annotated with its type. An
   undeclared one is a violation, or a fallback when the type has an attribute wildcard."
  (let ((uses (sc-type-attributes st)) (required 0))
    (loop for a from (1+ record) to (+ record (%sc-attr-count run record))
          unless (%sc-exempt-attribute-p run a)
            do (let ((entry (find (%sc-name-id run a) uses :key #'first)))
                 (cond
                   (entry
                    (when (attribute-use-required-p (second entry)) (incf required))
                    (let ((a-type (third entry)))
                      (when a-type
                        (let ((node (%sc-node run a)))
                          (%sc-settle-value run a node element-fn (lambda () (nav:string-value node))
                                            a-type)))))
                   ((sc-type-attribute-wildcard st) (%sc-stop :fallback :attribute-wildcard))
                   (t (%sc-stop :violation "attribute is not declared")))))
    (when (< required (sc-type-required st))
      (%sc-stop :violation "required attribute missing"))))

(defun %sc-no-attributes (run record)
  "An element of a simple type carries none but exempt attributes (NOTE-SIMPLE-TYPE-ATTRIBUTES)."
  (loop for a from (1+ record) to (+ record (%sc-attr-count run record))
        unless (%sc-exempt-attribute-p run a)
          do (%sc-stop :violation "an element of a simple type cannot carry attributes")))

(defun %sc-automaton-content (run record st)
  "Part (b): the element-only content of RECORD stepped through ST's automaton on name ids, each child
   element validated by the declaration its transition names; white space marked insignificant, other
   text a violation; the content a violation unless the automaton ends accepting."
  (let ((kinds (getf (sc-run-columns run) :kinds))
        (alphabet (sc-type-alphabet st)) (width (sc-type-width st))
        (transitions (sc-type-transitions st)) (state 0))
    (declare (type (simple-array fixnum (*)) alphabet transitions) (type fixnum width state))
    (%sc-do-children (c run record)
      (case (aref kinds c)
        (#.nav::+kind-element+
         (let* ((id (%sc-name-id run c))
                (column (if (< id 0) -1 (aref alphabet id)))
                (next (if (< column 0) -1 (aref transitions (+ (* state width) column)))))
           (declare (type fixnum id column next))
           (when (< next 0) (%sc-stop :violation "element not permitted by the content model"))
           (setf state next)
           (let ((decl (svref (sc-type-positions st) next)))
             (%sc-element run c decl (element-decl-type decl)))))
        (#.nav::+kind-text+
         (if (%sc-whitespace-p run c)
             (push c (sc-run-marks run))
             (%sc-stop :violation "text content in an element-only type")))))
    (unless (= 1 (sbit (sc-type-accepting st) state))
      (%sc-stop :violation "the content model is not satisfied"))))

(defun %sc-general-content (run record type)
  "Part (b) OFF: the element-only content of RECORD stepped through the general matcher (CM-START,
   CM-STEP, CM-FINISH) by name strings, as the frames step it."
  (let* ((kinds (getf (sc-run-columns run) :kinds))
         (cm (cm-start type :vocabularies (sc-run-vocabularies run))))
    (%sc-do-children (c run record)
      (case (aref kinds c)
        (#.nav::+kind-element+
         (unless cm (%sc-stop :violation "element not permitted by the content model"))
         (multiple-value-bind (outcome term child-type child-decl)
             (multiple-value-call #'cm-step cm (%sc-name-parts run c))
           (unless (eq outcome :consumed) (%sc-stop :violation "element not permitted by the content model"))
           (when (typep term 'xsd-wildcard) (%sc-stop :fallback :element-wildcard))
           (%sc-element run c child-decl child-type)))
        (#.nav::+kind-text+
         (if (%sc-whitespace-p run c)
             (push c (sc-run-marks run))
             (%sc-stop :violation "text content in an element-only type")))))
    (when (and cm (not (cm-finish cm)))
      (%sc-stop :violation "the content model is not satisfied"))))

(defun %sc-xsi-overrides (run record)
  "xsi:type or xsi:nil on the element RECORD ends the pass (their fallbacks) BEFORE anything of the
   element is judged: the frames read both at its start tag first (%VFRAME-OPEN), and either changes
   what its attributes and content are judged against — judged against the declared type, an
   attribute only the xsi:type'd type declares read as a violation (xsdtests addD004a)."
  (loop for a from (1+ record) to (+ record (%sc-attr-count run record))
        do (%sc-exempt-attribute-p run a)))

(defun %sc-any-type-leaf (run record type)
  "An element RECORD of xs:anyType with no attribute and no element child — a plist's <true/> — is what
   the frames' lax descent makes of it: annotated xs:anyType at its start tag, its text unjudged
   (%FRAME-BEGIN-CONTENT, %FRAME-BEGIN-LAX). Any other xs:anyType content falls back (:LAX-ANY-TYPE)."
  (let ((kinds (getf (sc-run-columns run) :kinds)))
    (unless (zerop (%sc-attr-count run record))
      (%sc-stop :fallback :lax-any-type))
    (%sc-do-children (c run record)
      (when (= (aref kinds c) nav::+kind-element+) (%sc-stop :fallback :lax-any-type)))
    (push (cons record type) (sc-run-annotations run))))

(defun %sc-element (run record decl type)
  "The element RECORD under DECL and its TYPE: xsi:type and xsi:nil first, the declaration's and the
   type's fallbacks, then by the type's kind its attributes, content and value — each annotation kept
   in the order the general frames write it (attributes, children, then the element; simple content's
   content type before its complex type). Its slice node is made only where a value is judged."
  (%sc-xsi-overrides run record)
  (let ((cause (sc-declaration-cause (sc-run-program run) decl)))
    (when cause (%sc-stop :fallback cause)))
  (when (%anytype-p type)
    (%sc-any-type-leaf run record type)
    (return-from %sc-element))
  (let* ((st (sc-type-program (sc-run-program run) type))
         (element-fn (lambda () (%sc-node run record))))
    (when (sc-type-cause st) (%sc-stop :fallback (sc-type-cause st)))
    (ecase (sc-type-kind st)
      (:simple-type
       (%sc-no-attributes run record)
       (let ((text (%sc-simple-text run record)))
         (%sc-settle-value run record (funcall element-fn) element-fn (lambda () text) type)))
      (:simple
       (%sc-attributes run record st element-fn)
       (let* ((element (funcall element-fn)) (content-type (sc-type-content-type st))
              (text (%sc-simple-text run record)) (text-fn (lambda () text)))
         (unless (%sc-value-valid-p element element-fn text-fn content-type)
           (%sc-stop :violation "element value"))
         (push (cons record content-type) (sc-run-annotations run))
         (%sc-keep run record type text-fn)))
      (:empty
       (%sc-attributes run record st element-fn)
       (let ((kinds (getf (sc-run-columns run) :kinds)))
         (%sc-do-children (c run record)
           (when (or (= (aref kinds c) nav::+kind-element+)
                     (and (= (aref kinds c) nav::+kind-text+) (not (%sc-whitespace-p run c))))
             (%sc-stop :violation "content in an empty type"))))
       (%sc-keep run record type (lambda () "")))
      (:element-only
       (%sc-attributes run record st element-fn)
       (if (sc-run-automata-p run)
           (%sc-automaton-content run record st)
           (%sc-general-content run record type))
       (%sc-keep run record type (lambda () (nav:string-value (funcall element-fn))))))))

(defun %sc-commit (run annotate mark normalize &optional normalize-elements)
  "A valid document's results written: every annotation through ANNOTATE (node uri local), as
   %ANNOTATE-WITH-TYPE hands them, in the general frames' order; every insignificant white-space
   record through MARK; each attribute's normalized value through NORMALIZE, as the frames hand it
   (%HAND-NORMALIZED-VALUE), and each element's of simple content — its entry the one whose type is
   simple — through NORMALIZE-ELEMENTS (%HAND-ELEMENT-NORMALIZED-VALUE; internal record of 2026-12-05); then part (c)'s
   typed values kept against the annotation column so written."
  (let ((doc (sc-run-doc run)) (annotations (reverse (sc-run-annotations run))))
    (when annotate
      (dolist (entry annotations)
        (let ((name (xsd-type-qname (cdr entry))))
          (when name
            (funcall annotate (%sc-node run (car entry)) (qname-namespace name) (qname-local name))))))
    (when mark
      (dolist (record (reverse (sc-run-marks run)))
        (funcall mark (%sc-node run record))))
    (when (or normalize normalize-elements)
      ;; the kinds column asked first: a node is made only for an entry that is handed
      (let ((kinds (getf (sc-run-columns run) :kinds)))
        (dolist (entry annotations)
          (let ((kind (aref kinds (car entry))))
            (cond ((= kind nav::+kind-element+)
                   (when (and normalize-elements (not (typep (cdr entry) 'xsd-complex-type)))
                     (let ((node (%sc-node run (car entry))))
                       (%hand-element-normalized-value normalize-elements node (cdr entry)
                                                       (lambda () (validation-element-text node))))))
                  (normalize
                   (%hand-normalized-value normalize (%sc-node run (car entry)) (cdr entry))))))))
    (when (sc-run-typed run)
      (let ((values (make-array (length (nav::sd-kinds doc)) :initial-element :no-typed-value)))
        (dolist (entry (sc-run-typed run))
          (setf (svref values (car entry)) (cdr entry)))
        (nav::keep-typed-values doc values)))))

(defun sc-note-outcome (outcome cause)
  "One document's outcome counted in *SCHEMA-COMPILED-FALLBACKS* (:VALID, or the fallback CAUSE);
   (values OUTCOME CAUSE)."
  (incf (gethash (if (eq outcome :valid) :valid cause) *schema-compiled-fallbacks* 0))
  (values outcome cause))

(defun %sc-piece-edited-p (doc)
  "Is the piece document DOC one whose columns are not its tree as built — an edit taken (a card, a
   tombstone), or an attribute that arrived after its element's children (a late attribute, off the
   contiguous run)? Such a document goes to the frames (:EDITED-PIECE)."
  (or (plusp (nav::pd-edits doc)) (plusp (nav::pd-tombstones doc))
      (plusp (hash-table-count (nav::pd-late-attributes doc)))))

(defun schema-compiled-validate (node vocabularies &key annotate mark normalize normalize-elements)
  "The schema-compiled pass over NODE, a scaffold document or element, or — part :PIECES, internal record of 2026-12-01
   step 4 — a piece document or element (a constructed result), by declaration lookup in VOCABULARIES
   (an import closure, as VALIDATE-INSTANCE's frames take it), strict. (values :VALID NIL) when NODE is
   valid — and then ANNOTATE (node uri local), MARK (node), NORMALIZE (attribute string) and
   NORMALIZE-ELEMENTS (element string; internal record of 2026-12-05) have been
   called exactly as the general frames call them, and a scaffold's part (c) typed values kept; else (values :FALLBACK CAUSE), CAUSE
   one of +SC-FALLBACK-CAUSES+ (:VIOLATION for an invalid document), nothing written. Counted.
   The technique, its prior art and its measurement:
   spec:doc-validation#schema-compiled (implements) “A simple schema is checked over the parsed columns”."
  (let ((piece (and (nav:piece-node-p node) (%sc-part-p :pieces))))
    (cond
      ((not (and (or (nav:slice-node-p node) piece)
                 (member (nav:node-type node) '(:document :element))))
       (sc-note-outcome :fallback :not-scaffold))
      ((or *ic-node-types* *assertion-node-types*) (sc-note-outcome :fallback :side-tables))
      ((and piece (%sc-piece-edited-p (nav::pn-document node)))
       (sc-note-outcome :fallback :edited-piece))
      (t
       (let* ((root (if (eq (nav:node-type node) :element)
                        node
                        (find :element (nav:child-nodes node) :key #'nav:node-type)))
              (decl (and root (cm-find-declaration (or (nav:namespace-uri root) "") (nav:local-name root)
                                                   vocabularies))))
         (cond
           ((null decl)
            (sc-note-outcome :fallback (if (and root (%xsi-attr root "type")) :xsi-type :violation)))
           (t
            (let ((run (%sc-make-run (schema-program vocabularies)
                                     (if piece (nav::pn-document root) (nav:sn-document root))
                                     vocabularies)))
              (multiple-value-bind (outcome detail)
                  (catch 'sc-outcome
                    (%sc-element run (if piece (nav::pn-index root) (nav:sn-index root))
                                 decl (element-decl-type decl))
                    (values :valid nil))
                (case outcome
                  (:valid (%sc-commit run annotate mark normalize normalize-elements) (sc-note-outcome :valid nil))
                  (:violation (sc-note-outcome :fallback :violation))
                  (t (sc-note-outcome :fallback detail))))))))))))

(defun schema-compiled-door (node vocabularies mode type partial cross-check annotate mark &optional normalize normalize-elements)
  "VALIDATE-INSTANCE's question, its switch on: may the schema-compiled pass answer for NODE, and did
   it find NODE valid? True only then (every annotation written). A TYPE or PARTIAL validation, a lax
   one and one at *SAFETY* 3 are not offered (counted by cause); a scaffold's kept typed values are
   dropped first either way, since a validation is about to annotate it afresh."
  (when (nav:slice-node-p node) (nav::forget-typed-values (nav:sn-document node)))
  (cond ((or type partial) (sc-note-outcome :fallback :asked-type-or-partial) nil)
        ((not (eq mode :strict)) (sc-note-outcome :fallback :lax-mode) nil)
        (cross-check (sc-note-outcome :fallback :safety-3) nil)
        (t (eq :valid (schema-compiled-validate node vocabularies :annotate annotate :mark mark
                                                                         :normalize normalize
                                                                         :normalize-elements normalize-elements)))))
