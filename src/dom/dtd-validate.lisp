;;;; dtd-validate.lisp — a document judged against its DTD
;;;;
;;;; THE POST-SCAN WALK (docs/backlog/dtd-validation.xhtml, option 3):
;;;; a finished scaffold and the DTD-MODEL its parse kept
;;;; (PARSE-WITH-DTD-MODEL), judged against XML 1.0's validity
;;;; constraints. DTD-VALIDATE returns the violations, in document order;
;;;; it refuses nothing itself — what a violation costs is the caller's
;;;; to say (the dtd-validation option's FODC0007 is the wiring's, V4).
;;;;
;;;; CONTENT MODELS AS AUTOMATA. A children content model is a regular
;;;; expression over element names (XML 1.0 §3.2.1), compiled here by
;;;; Glushkov's construction — positions, first, last and follow sets —
;;;; the "standard algorithms" Appendix E (non-normative) names: "a
;;;; follow set is constructed for each position in the regular
;;;; expression ... if any position has a follow set in which more than
;;;; one following position is labeled with the same element type name,
;;;; then the content model is in error". §3.2.1 makes that an error:
;;;; "For compatibility, it is an error if the content model allows an
;;;; element to match more than one occurrence of an element type in the
;;;; content model." A non-deterministic model is REPORTED (kind :ERROR,
;;;; not :VALIDITY), and the matcher still runs it as the automaton of
;;;; position SETS it is, so its instances are judged all the same.

(in-package #:cl-xml-vocabularies/dom)

(defstruct (dtd-violation (:conc-name dv-))
  "One finding. CONSTRAINT is the REC's anchor for the rule (`elementvalid',
   `EDUnique', …); KIND :VALIDITY for a validity constraint, :ERROR for
   §3.2.1's compatibility error; NODE the element it is about, or NIL for
   a finding about the DTD itself. LOCATION is the element's path
   (`/r[1]/a[2]', each step numbered among its same-named siblings) when
   the finding was made by a streamed validator (dtd-stream.lisp), which
   keeps no node. STAND-IN, from the streamed validator only, is (ATTRIBUTE
   . VALUE) when a declared default can stand in for the attribute value
   the finding is about — USE-VALUE's value (step W1, 2026-10-20)."
  constraint kind message node location stand-in)

;;; ── The automaton ─────────────────────────────────────────────────

(defstruct (content-automaton (:conc-name ca-))
  "A children content model's Glushkov automaton: NAMES[p] the element type
   at position p (each `Name' leaf of the model is one position), FIRST the
   positions a match may begin at, LAST those it may end at, FOLLOW[p] the
   positions that may come after p, NULLABLE whether the empty sequence
   matches. AMBIGUOUS is NIL, or the element type name that makes the model
   non-deterministic (two positions of that name in FIRST or in one
   FOLLOW set)."
  names first last follow nullable ambiguous)

(defun %glushkov-walk (p names follow)
  "(values NULLABLE FIRST LAST) of particle P, its positions appended to
   NAMES (each `Name' leaf one position) and FOLLOW grown to match and
   filled: XML 1.0 §3.2.1's cp ::= (Name | choice | seq) ('?' | '*' |
   '+')?, by the standard construction Appendix E names."
  (flet ((add-follow (positions more)
           (dolist (q positions)
             (setf (aref follow q) (union (aref follow q) more))))
         (repeat (occurs nullable first last)
           ;; `*' and `+' let a match go round again: every last position
           ;; may be followed by every first one
           (when (member occurs '(:star :plus))
             (dolist (q last) (setf (aref follow q) (union (aref follow q) first))))
           (values (or nullable (member occurs '(:opt :star)) nil) first last)))
    (ecase (first p)
      (:name
       (let ((pos (vector-push-extend (second p) names)))
         (vector-push-extend '() follow)
         (repeat (third p) nil (list pos) (list pos))))
      (:seq
       (let ((nullable t) (first '()) (last '()))
         (dolist (child (cddr p))
           (multiple-value-bind (n f l) (%glushkov-walk child names follow)
             (add-follow last f)
             (when nullable (setf first (union first f)))
             (setf last (if n (union last l) l)
                   nullable (and nullable n))))
         (repeat (second p) nullable first last)))
      (:choice
       (let ((nullable nil) (first '()) (last '()))
         (dolist (child (cddr p))
           (multiple-value-bind (n f l) (%glushkov-walk child names follow)
             (setf nullable (or nullable n) first (union first f) last (union last l))))
         (repeat (second p) nullable first last))))))

(defun %glushkov-clash (positions names)
  "The element type name two of POSITIONS share, or NIL. Appendix E: \"if
   any position has a follow set in which more than one following
   position is labeled with the same element type name, then the content
   model is in error\" — asked of FIRST too, the start's follow set."
  (loop for (p . more) on positions
        for name = (aref names p)
        when (find name more :key (lambda (q) (aref names q)) :test #'string=)
          return name))

(defun compile-content-model (particle)
  "PARTICLE (a DED-CONTENT children particle, dtd-model.lisp) as a
   CONTENT-AUTOMATON: Glushkov's construction (%GLUSHKOV-WALK), then
   Appendix E's determinism test over FIRST and every FOLLOW set
   (%GLUSHKOV-CLASH)."
  (let ((names (make-array 8 :adjustable t :fill-pointer 0))
        (follow (make-array 8 :adjustable t :fill-pointer 0)))
    (multiple-value-bind (nullable first last) (%glushkov-walk particle names follow)
      (let ((names (coerce names 'simple-vector)) (follow (coerce follow 'simple-vector)))
        (make-content-automaton
         :names names :first first :last last :follow follow :nullable (and nullable t)
         :ambiguous (or (%glushkov-clash first names)
                        (loop for p below (length follow) thereis (%glushkov-clash (aref follow p) names))))))))

(defun ca-start-state (ca)
  "CA's state before any child: the position set holding only the start,
   whose follow set is FIRST. A state is a list of positions, :START among
   them; NIL is the dead state, from which no sequence matches."
  (declare (ignore ca))
  (list :start))

(defun ca-step (ca state name)
  "The state after child element NAME (a string) in STATE, or NIL when no
   match can take it — the positions labelled NAME that may follow some
   position of STATE. Run over position SETS, so a non-deterministic model
   is judged too."
  (loop for q in state
        nconc (loop for p in (if (eq q :start) (ca-first ca) (aref (ca-follow ca) q))
                    when (string= (aref (ca-names ca) p) name) collect p)))

(defun ca-accepting-p (ca state)
  "May the content end in STATE — does it hold the start of a nullable
   model, or a position the model may end at (LAST)?"
  (and (some (lambda (q) (if (eq q :start) (ca-nullable ca) (member q (ca-last ca)))) state)
       t))

(defun content-automaton-match (ca element-names)
  "Does the sequence ELEMENT-NAMES (strings) belong to CA's language?
   Returns T, or (values NIL INDEX) — INDEX the first name no match can
   take (its length when the sequence ended too soon). A fold of CA-STEP
   over the names from CA-START-STATE, judged by CA-ACCEPTING-P: the
   matcher a streamed validator runs one start-element at a time
   (streamed validation step D1, 2026-10-19)."
  (let ((state (ca-start-state ca)))
    (loop for name in element-names
          for k from 0
          do (setf state (ca-step ca state name))
             (unless state (return-from content-automaton-match (values nil k))))
    (if (ca-accepting-p ca state)
        t
        (values nil (length element-names)))))

;;; ── The walk ──────────────────────────────────────────────────────

(defun %dtd-whitespace-p (s)
  "Is S all white space — XML 1.0 §2.3 [3] S ::= (#x20 | #x9 | #xD | #xA)+?"
  (every (lambda (c) (member c '(#\Space #\Tab #\Return #\Newline))) s))

(defun %dtd-declared-elements (model violations)
  "MODEL's element declarations by name — the FIRST of each, as §3.2
   reads one — with each later one a violation of Unique Element Type
   Declaration (§3.2, VC: Unique Element Type Declaration: \"An element
   type MUST NOT be declared more than once.\"), and each mixed-content
   declaration naming a type twice one of No Duplicate Types (§3.2.2: \"The
   same name MUST NOT appear more than once in a single mixed-content
   declaration.\"). Returns (values TABLE VIOLATIONS)."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (d (dm-elements model))
      (let ((name (ded-name d)) (content (ded-content d)))
        (if (gethash name table)
            (push (make-dtd-violation :constraint "EDUnique" :kind :validity
                                      :message (format nil "element type ~a is declared more than once" name))
                  violations)
            (setf (gethash name table)
                  (cons content (and (consp content) (not (eq (first content) :mixed))
                                     (compile-content-model content)))))
        (when (and (consp content) (eq (first content) :mixed))
          (loop for (n . more) on (rest content)
                when (member n more :test #'string=)
                  do (push (make-dtd-violation
                            :constraint "vc-MixedChildrenUnique" :kind :validity
                            :message (format nil "~a appears more than once in the mixed content of ~a" n name))
                           violations)))
        (let ((ca (cdr (gethash name table))))
          (when (and ca (eq (car (gethash name table)) content) (ca-ambiguous ca))
            (push (make-dtd-violation
                   :constraint "sec-element-content" :kind :error
                   :message (format nil "the content model of ~a is not deterministic: ~a can match more than one occurrence of it (XML 1.0 §3.2.1, Appendix E)"
                                    name (ca-ambiguous ca)))
                  violations)))))
    (values table violations)))

(defun dtd-content-mismatch (element content names at)
  "The Element Valid violation of ELEMENT, whose children content model
   CONTENT does not take the child element names NAMES: AT is the index of
   the first name no match can take, or NAMES' length when the content ends
   too soon. The one owner of the two messages, for %DTD-ELEMENT-VALID and
   a partial validation's matcher (dtd-partial.lisp; afl-fp, 2026-10-21)."
  (let ((name (qualified-name element)))
    (make-dtd-violation
     :constraint "elementvalid" :kind :validity :node element
     :message (if (< at (length names))
                  (format nil "~a does not match the content model of ~a, ~a, where it occurs"
                          (nth at names) name (dtd-content-text content))
                  (format nil "the content of ~a ends before its content model ~a is satisfied"
                          name (dtd-content-text content))))))

(defun %dtd-element-valid (element entry marks)
  "The violation of Element Valid (XML 1.0 §3) ELEMENT commits under its
   declaration ENTRY — (CONTENT . AUTOMATON) — or NIL. MARKS is what the
   scanner noted of its content that the tree does not show
   (%DTD-MODEL-MARK)."
  (let* ((content (car entry))
         (kids (child-nodes element))
         (name (qualified-name element)))
    (flet ((bad (fmt &rest args)
             (make-dtd-violation :constraint "elementvalid" :kind :validity :node element
                                 :message (apply #'format nil fmt args))))
      (cond
        ;; "The declaration matches EMPTY and the element has no content
        ;; (not even entity references, comments, PIs or white space)."
        ((eq content :empty)
         (and (or kids marks) (bad "~a is declared EMPTY and has content" name)))
        ;; "The declaration matches ANY, and the content … consists of
        ;; character data, CDATA sections, comments, PIs and child elements
        ;; whose types have been declared" — each child's own declaration
        ;; is its own check.
        ((eq content :any) nil)
        ;; "The declaration matches Mixed, and the content … consists of
        ;; character data …, comments, PIs and child elements whose types
        ;; match names in the content model."
        ((eq (first content) :mixed)
         (let ((stray (find-if (lambda (k) (and (eq (node-type k) :element)
                                                 (not (member (qualified-name k) (rest content) :test #'string=))))
                               kids)))
           (and stray (bad "~a is not allowed in the mixed content of ~a" (qualified-name stray) name))))
        ;; "The declaration matches children and the sequence of child
        ;; elements belongs to the language generated by the regular
        ;; expression in the content model, with optional white space,
        ;; comments and PIs … between".
        (t
         (let ((text (find-if (lambda (k) (and (eq (node-type k) :text)
                                                (not (%dtd-whitespace-p (string-value k)))))
                              kids)))
           (cond
             (text (bad "~a has element content and holds character data" name))
             ;; "a CDATA section containing only white space or a reference
             ;; to an entity whose replacement text is character references
             ;; expanding to white space do not match the nonterminal S"
             ((intersection marks '(:cdata :reference))
              (bad "~a has element content and holds ~:[a character reference~;a CDATA section~], which is not white space (S)"
                   name (member :cdata marks)))
             (t
               (let ((names (loop for k in kids when (eq (node-type k) :element) collect (qualified-name k))))
                 (multiple-value-bind (ok at) (content-automaton-match (cdr entry) names)
                   (unless ok
                     (dtd-content-mismatch element content names at))))))))))))

(defun %dtd-tokens (value)
  "VALUE, a normalised tokenized attribute value, split at each space —
   XML 1.0 §3.3.3: a non-CDATA value has its spaces collapsed, so its
   tokens are separated by single spaces (#x20) and nothing else (§2.3
   [6] Names ::= Name (#x20 Name)*)."
  (loop with start = 0
        for sp = (position #\Space value :start start)
        collect (subseq value start sp)
        while sp do (setf start (1+ sp))))

(defun %dtd-value-mismatch (type value)
  "NIL when the normalised VALUE meets attribute TYPE's lexical constraint,
   else what it must be. XML 1.0 §3.3.1: ID, IDREF and ENTITY values
   \"MUST match the Name production\"; IDREFS and ENTITIES \"Names\"; NMTOKEN
   \"Nmtoken\", NMTOKENS \"Nmtokens\"; an enumerated value MUST \"match one
   of\" its tokens (Enumeration, Notation Attributes)."
  (flet ((name-p (s) (cl-xml-vocabularies/xml-names:name-p s))
         (nmtoken-p (s) (and (plusp (length s)) (every #'cl-xml-vocabularies/xml-names:name-char-p s))))
    (cond ((eq type :cdata) nil)
          ((member type '(:id :idref :entity)) (unless (name-p value) "a Name"))
          ((member type '(:idrefs :entities)) (unless (every #'name-p (%dtd-tokens value)) "Names"))
          ((eq type :nmtoken) (unless (nmtoken-p value) "a Nmtoken"))
          ((eq type :nmtokens) (unless (every #'nmtoken-p (%dtd-tokens value)) "Nmtokens"))
          (t (unless (member value (rest type) :test #'string=)
               (format nil "one of ~{~a~^, ~}" (rest type)))))))

(defun %dtd-normalize-default (raw tokenized model)
  "RAW, an attribute default's literal as written, normalised as XML 1.0
   §3.3.3 normalises an attribute value: a character reference appends
   its character, an entity reference its replacement text processed the
   same way, each white space character (#x20, #xD, #xA, #x9) a space —
   and, TOKENIZED (not CDATA), leading and trailing spaces dropped and
   each run of spaces made one. The entities are MODEL's internal ones,
   the first declaration of each binding (§4.2)."
  (let ((out (make-string-output-stream)))
    (labels ((entity (name)
               (let ((pre (cdr (assoc name '(("lt" . "<") ("gt" . ">") ("amp" . "&") ("apos" . "'") ("quot" . "\""))
                                      :test #'string=))))
                 (cond (pre (write-string pre out))
                       (t (let ((d (find name (dm-entities model) :key #'dee-name :test #'string=)))
                            (when (and d (dee-value d)) (walk (dee-value d))))))))
             (walk (s)
               (let ((k 0) (n (length s)))
                 (loop while (< k n)
                       do (let ((c (char s k)))
                            (cond ((and (char= c #\&) (< (1+ k) n) (char= (char s (1+ k)) #\#))
                                   (let* ((semi (position #\; s :start k))
                                          (hex (char-equal (char s (+ k 2)) #\x))
                                          (code (parse-integer s :start (+ k (if hex 3 2)) :end semi
                                                                 :radix (if hex 16 10) :junk-allowed t)))
                                     (when code (write-char (code-char code) out))
                                     (setf k (1+ (or semi (1- n))))))
                                  ((char= c #\&)
                                   (let ((semi (or (position #\; s :start k) n)))
                                     (entity (subseq s (1+ k) semi))
                                     (setf k (1+ semi))))
                                  (t (write-char (if (member c '(#\Space #\Tab #\Return #\Newline)) #\Space c) out)
                                     (incf k))))))))
      (walk raw))
    (let ((v (get-output-stream-string out)))
      (if tokenized
          (format nil "~{~a~^ ~}" (remove "" (%dtd-tokens v) :test #'string=))
          v))))

(defun %dtd-declared-attributes (model declared violations)
  "MODEL's attribute definitions by element type — the BINDING one of each
   attribute (XML 1.0 §3.3: \"When more than one definition is provided for
   the same attribute of a given element type, the first declaration is
   binding and later declarations are ignored\") — with the DTD's own
   attribute violations pushed onto VIOLATIONS: One ID per Element Type,
   ID Attribute Default, Notation Attributes' declared names, One Notation
   Per Element Type, No Notation on Empty Element, No Duplicate Tokens,
   and Attribute Default Value Syntactically Correct. DECLARED is
   %DTD-DECLARED-ELEMENTS' table. Returns (values TABLE VIOLATIONS)."
  (let ((table (make-hash-table :test 'equal))
        (notations (mapcar #'dnd-name (dm-notations model))))
    (flet ((bad (constraint fmt &rest args)
             (push (make-dtd-violation :constraint constraint :kind :validity
                                       :message (apply #'format nil fmt args))
                   violations)))
      (dolist (a (dm-attdefs model))
        (let ((type (dad-type a)) (el (dad-element a)) (name (dad-name a)))
          (unless (find name (gethash el table) :key #'dad-name :test #'string=)
            (setf (gethash el table) (append (gethash el table) (list a))))
          (when (consp type)
            (loop for (tok . more) on (rest type)
                  when (member tok more :test #'string=)
                    do (bad "NoDuplicateTokens" "~a appears twice in the type of attribute ~a of ~a" tok name el)))
          (when (and (consp type) (eq (first type) :notation))
            (dolist (n (rest type))
              (unless (member n notations :test #'string=)
                (bad "notatn" "notation ~a, named by attribute ~a of ~a, is not declared" n name el)))
            (when (eq (car (gethash el declared)) :empty)
              (bad "NoNotationEmpty" "attribute ~a of type NOTATION is declared on ~a, which is declared EMPTY" name el)))
          (when (and (eq type :id) (member (dad-default a) '(:fixed :value)))
            (bad "id-default" "ID attribute ~a of ~a has a declared default; it must be #IMPLIED or #REQUIRED" name el))
          (when (and (dad-value a) (not (eq type :id)))
            (let ((why (%dtd-value-mismatch type (%dtd-normalize-default (dad-value a) (not (eq type :cdata)) model))))
              (when why
                (bad "defattrvalid" "the default of attribute ~a of ~a is not ~a" name el why))))))
      (maphash (lambda (el defs)
                 (when (> (count :id defs :key #'dad-type) 1)
                   (bad "one-id-per-el" "element type ~a has more than one ID attribute" el))
                 (when (> (count-if (lambda (d) (and (consp (dad-type d)) (eq (first (dad-type d)) :notation))) defs) 1)
                   (bad "OneNotationPer" "element type ~a has more than one NOTATION attribute" el)))
               table))
    (values table violations)))

(defun %dtd-attribute-values (element)
  "ELEMENT's attributes as XML 1.0 counts them, ((QNAME . VALUE) ...): the
   tree's attributes and its own namespace declarations, which the data
   model makes namespace nodes and validity still counts — W3C hst-bh-006,
   \"xmlns:foo is an attribute as far as validation is concerned and must
   be declared\". A scaffold element's own declarations are its document's
   SD-NS-DECLARATIONS at its record, (PREFIX . URI), PREFIX \"\" for xmlns."
  (append
   (and (slice-node-p element)
        (loop for (prefix . uri) in (gethash (sn-index element) (sd-ns-declarations (sn-document element)))
              collect (cons (if (zerop (length prefix)) "xmlns" (concatenate 'string "xmlns:" prefix)) uri)))
   (loop for att in (axis-attribute element) collect (cons (qualified-name att) (string-value att)))))

(defun %dtd-attribute-findings (aname value def model ids idrefs bad)
  "Judge one attribute AName=VALUE of an element against DEF, its binding
   definition, reporting through BAD (CONSTRAINT FORMAT &rest ARGS):
   Attribute Value Type's \"the value MUST be of the type declared for
   it\", ID's uniqueness (IDS), Entity Name, the namespace-validity of
   Namespaces in XML §7 (\"It follows that in a namespace-valid document:
   No attributes with a declared type of ID, IDREF(S), ENTITY(IES), or
   NOTATION contain any colons\" — this reader is namespace-aware, so
   validity is namespace-validity), and Fixed Attribute Default. Returns
   IDREFS with VALUE's IDREF tokens added."
  (let* ((type (dad-type def)) (why (%dtd-value-mismatch type value)))
    (cond
      (why (funcall bad "ValueType" "attribute ~a is ~s, not ~a" aname value why))
      ((eq type :id)
       (if (gethash value ids)
           (funcall bad "id" "ID ~a appears more than once" value)
           (setf (gethash value ids) t)))
      ((member type '(:idref :idrefs))
       (dolist (tok (%dtd-tokens value)) (push tok idrefs)))
      ((member type '(:entity :entities))
       (dolist (tok (%dtd-tokens value))
         (unless (find-if (lambda (d) (and (dee-notation d) (string= (dee-name d) tok)))
                          (dm-entities model))
           (funcall bad "entname" "~a, the value of attribute ~a, is not an unparsed entity" tok aname)))))
    (when (and (or (member type '(:id :idref :idrefs :entity :entities))
                   (and (consp type) (eq (first type) :notation)))
               (find #\: value))
      (funcall bad "ns-valid" "attribute ~a is of type ~a and its value ~s holds a colon"
               aname (if (consp type) "NOTATION" (symbol-name type)) value))
    (when (and (eq (dad-default def) :fixed)
               (string/= value (%dtd-normalize-default (dad-value def) (not (eq type :cdata)) model)))
      (funcall bad "FixedAttr" "attribute ~a is ~s; it is declared #FIXED ~s" aname value (dad-value def)))
    idrefs))

(defun %dtd-element-attributes (element defs model ids idrefs &optional on-finding)
  "The attribute violations ELEMENT commits under DEFS, its element type's
   binding attribute definitions: Attribute Value Type (XML 1.0 §3.1: \"The
   attribute MUST have been declared; the value MUST be of the type
   declared for it\"), each declared one judged by %DTD-ATTRIBUTE-FINDINGS,
   and Required Attribute. Each IDREF token is pushed onto IDREFS as
   (token . element), resolved when the document ends. The attributes are
   XML 1.0's, namespace declarations included (%DTD-ATTRIBUTE-VALUES).
   ON-FINDING, when given, is called with each violation and the name of
   the attribute it is about (NIL for a required one that is absent): a
   partial validation's units (dtd-partial.lisp; afl-fp, 2026-10-21).
   Returns (values VIOLATIONS IDREFS)."
  (let ((violations '()) (name (qualified-name element)) (atts (%dtd-attribute-values element))
        (current nil))
    (flet ((bad (constraint fmt &rest args)
             (let ((v (make-dtd-violation :constraint constraint :kind :validity :node element
                                          :message (format nil "~a: ~?" name fmt args))))
               (when on-finding (funcall on-finding v current))
               (push v violations))))
      (loop for (aname . value) in atts
            for def = (find aname defs :key #'dad-name :test #'string=)
            do (setf current aname)
               (if def
                   (dolist (tok (%dtd-attribute-findings aname value def model ids '() #'bad))
                     (push (cons tok element) idrefs))
                   (bad "ValueType" "attribute ~a is not declared" aname)))
      (setf current nil)
      (dolist (def defs)
        (when (and (eq (dad-default def) :required) (not (assoc (dad-name def) atts :test #'string=)))
          (bad "RequiredAttr" "no attribute ~a, which is #REQUIRED" (dad-name def)))))
    (values (nreverse violations) idrefs)))

(defun %dtd-element-findings (e declared attributes model ids idrefs
                              &optional (content #'%dtd-element-valid) on-finding)
  "ELEMENT E's own violations — Element Valid against its declaration in
   DECLARED, then its attributes against ATTRIBUTES (%DTD-ELEMENT-ATTRIBUTES)
   — and IDREFS with its IDREF tokens added: (values VIOLATIONS IDREFS).
   CONTENT judges Element Valid, (E ENTRY MARKS) → a violation, a list of
   them, or NIL; ON-FINDING goes to %DTD-ELEMENT-ATTRIBUTES. Both are a
   partial validation's (dtd-partial.lisp; afl-fp, 2026-10-21)."
  (let* ((entry (gethash (qualified-name e) declared))
         (own (if entry
                  (funcall content e entry (and (dm-content-marks model) (slice-node-p e)
                                                (gethash (sn-index e) (dm-content-marks model))))
                  ;; "An element is valid if there is a declaration matching
                  ;; elementdecl where the Name matches the element type"
                  (make-dtd-violation :constraint "elementvalid" :kind :validity :node e
                                      :message (format nil "element type ~a is not declared" (qualified-name e))))))
    (multiple-value-bind (att-violations idrefs)
        (%dtd-element-attributes e (gethash (qualified-name e) attributes) model ids idrefs on-finding)
      (values (append (if (listp own) own (list own)) att-violations) idrefs))))

(defun %dtd-declaration-findings (model violations)
  "VIOLATIONS with MODEL's notation and entity violations pushed on, and the
   parameter-entity nesting the DTD rewrite noted (DM-NESTING):
   - XML 1.0 §4.7 VC: Unique Notation Name: \"A given Name MUST NOT be
     declared in more than one notation declaration.\"
   - XML 1.0 §4.2.2 VC: Notation Declared: an NDataDecl's \"Name MUST match
     the declared name of a notation.\""
  (let ((notations (mapcar #'dnd-name (dm-notations model))))
    (flet ((bad (constraint fmt &rest args)
             (push (make-dtd-violation :constraint constraint :kind :validity
                                       :message (apply #'format nil fmt args))
                   violations)))
      (loop for (n . more) on notations
            when (member n more :test #'string=)
              do (bad "UniqueNotationName" "notation ~a is declared more than once" n))
      (dolist (d (dm-entities model))
        (when (and (dee-notation d) (not (member (dee-notation d) notations :test #'string=)))
          (bad "not-declared" "unparsed entity ~a names notation ~a, which is not declared"
               (dee-name d) (dee-notation d))))
      (dolist (n (dm-nesting model))
        (bad (first n) "~a" (second n)))
      ;; XML 1.0 §4.1 VC: Entity Declared — the references the scanner let
      ;; pass as validity errors (%UNEXPANDED-ENTITY-REPLACEMENT)
      (dolist (name (reverse (dm-undeclared model)))
        (bad "vc-entdeclared" "entity ~a is referenced and declared nowhere (XML 1.0 §4.1, VC: Entity Declared)" name)))
    violations))

(defun %dtd-shape (n)
  "What a reader reports of node N and its subtree, for the standalone
   comparison: kind, name as written, attributes (namespace declarations
   too, %DTD-ATTRIBUTE-VALUES) sorted, character content, children."
  (list (node-type n) (qualified-name n)
        (when (eq (node-type n) :element)
          (sort (copy-list (%dtd-attribute-values n)) #'string< :key #'car))
        (when (member (node-type n) '(:text :comment :processing-instruction)) (string-value n))
        (mapcar #'%dtd-shape (child-nodes n))))

(defun %dtd-standalone-findings (doc model)
  "XML 1.0 §2.9 VC: Standalone Document Declaration: the standalone
   document declaration \"MUST have the value\" `no' \"if any external markup
   declarations contain declarations of\" defaulted attributes the document
   leaves unspecified, entities it references, tokenized attributes whose
   normalisation they change, or element types with element content holding
   white space. Each clause is a way the external markup declarations
   change what a reader reports. So DOC, if it says standalone='yes' and
   has any, is read again under its INTERNAL declarations alone — the
   model's own printed (DTD-MODEL-DECLARATIONS) — and the two readings are
   compared (%DTD-SHAPE). A difference is the violation, and so is a
   refusal (an entity only an external declaration declares). Returns a
   list of at most one violation."
  (let* ((source (and (slice-node-p doc) (sd-source (sn-document doc))))
         (external (lambda (o) (not (eq o :internal)))))
    (when (and source (%declared-standalone-p source)
               (or (some external (mapcar #'ded-origin (dm-elements model)))
                   (some external (mapcar #'dad-origin (dm-attdefs model)))
                   (some external (mapcar #'dee-origin (dm-entities model)))))
      (multiple-value-bind (start end) (%prolog-doctype-span source)
        (when start
          (let* ((internal (make-dtd-model
                            :elements (remove-if-not (lambda (d) (eq (ded-origin d) :internal)) (dm-elements model))
                            :attdefs (remove-if-not (lambda (d) (eq (dad-origin d) :internal)) (dm-attdefs model))
                            :notations (remove-if-not (lambda (d) (eq (dnd-origin d) :internal)) (dm-notations model))
                            :entities (remove-if-not (lambda (d) (eq (dee-origin d) :internal)) (dm-entities model))))
                 (head (sb-ext:string-to-octets
                        (format nil "<!DOCTYPE ~a [~{~a~}]>" (dm-root model) (dtd-model-declarations internal))
                        :external-format :utf-8))
                 (bytes (concatenate '(simple-array (unsigned-byte 8) (*))
                                     (subseq source 0 start) head (subseq source end)))
                 (why (handler-case
                          (unless (equal (%dtd-shape doc) (%dtd-shape (scaffold-parse bytes)))
                            "the document reads differently without them")
                        (error (e) (format nil "without them it cannot be read: ~a" e)))))
            (when why
              (list (make-dtd-violation
                     :constraint "vc-check-rmd" :kind :validity
                     :message (format nil "standalone='yes', but the external markup declarations matter: ~a" why))))))))))

(defun dtd-unresolved-idref (token element)
  "The IDREF violation of ELEMENT, one of whose IDREF tokens, TOKEN, names
   no ID in the document. The one owner of it, for DTD-VALIDATE's walk and
   a partial judgement's rejudge (dtd-partial.lisp; afl-fp, 2026-10-21)."
  (make-dtd-violation :constraint "idref" :kind :validity :node element
                      :message (format nil "IDREF ~a matches no ID in the document" token)))

(defun %dtd-validate-with (doc model element-findings &optional (root (and doc (document-element doc))))
  "DTD-VALIDATE's walk, each element judged by ELEMENT-FINDINGS, a function
   of (E DECLARED ATTRIBUTES MODEL IDS IDREFS) → (values VIOLATIONS IDREFS)
   as %DTD-ELEMENT-FINDINGS is. The whole-document validator passes that
   function itself, and a partial validation passes its own recovering one
   (dtd-partial.lisp; afl-fp, 2026-10-21). ROOT, given with DOC NIL, is a
   fragment judged on its own: it is not held to the document type
   declaration's name, nor read for the standalone declaration."
  (cond ((null (dm-root model))
         (return-from %dtd-validate-with
           (list (make-dtd-violation :constraint "no-doctype" :kind :validity
                                     :message "the document has no document type declaration to validate against"))))
        ((dm-unread model)
         (return-from %dtd-validate-with
           (list (make-dtd-violation :constraint "unread" :kind :validity
                                     :message "part of the document's DTD could not be read, so it cannot be validated")))))
  (multiple-value-bind (declared violations) (%dtd-declared-elements model '())
    (multiple-value-bind (attributes violations) (%dtd-declared-attributes model declared violations)
      (let ((ids (make-hash-table :test 'equal)) (idrefs '()))
        (setf violations (%dtd-declaration-findings model violations))
        ;; §2.8, VC: Root Element Type: "The Name in the document type
        ;; declaration MUST match the element type of the root element."
        (when (and doc root (not (equal (dm-root model) (qualified-name root))))
          (push (make-dtd-violation :constraint "vc-roottype" :kind :validity :node root
                                    :message (format nil "the document type declaration names ~a; the root element is ~a"
                                                     (dm-root model) (qualified-name root)))
                violations))
        (labels ((walk (e)
                   (multiple-value-bind (found refs) (funcall element-findings e declared attributes model ids idrefs)
                     (setf idrefs refs)
                     (dolist (v found) (push v violations)))
                   (dolist (k (child-nodes e))
                     (when (eq (node-type k) :element) (walk k)))))
          (when root (walk root)))
        (dolist (ref (reverse idrefs))
          (unless (gethash (car ref) ids)
            (push (dtd-unresolved-idref (car ref) (cdr ref)) violations)))
        (when doc
          (dolist (v (%dtd-standalone-findings doc model)) (push v violations)))
        (nreverse violations)))))

(defun dtd-validate (doc model)
  "The violations of DOC (a document node) against MODEL (its DTD-MODEL),
   in document order — those of the DTD itself first, the IDREFs that
   resolve to no ID last. NIL when DOC is valid.
   V1 (2026-10-18): Element Valid, Unique Element Type Declaration, No
   Duplicate Types, Root Element Type, and §3.2.1's determinism error.
   V2 (2026-10-18): the attribute constraints of XML 1.0 §3.1, §3.3.1 and
   §3.3.2 (%DTD-DECLARED-ATTRIBUTES, %DTD-ELEMENT-ATTRIBUTES), and IDREF:
   \"each Name MUST match the value of an ID attribute on some element in
   the XML document\" — known only when the document has ended.
   V3 (2026-10-18): Unique Notation Name, NDATA's Notation Declared, the
   rewrite's parameter-entity nesting notes (%DTD-DECLARATION-FINDINGS),
   and the Standalone Document Declaration (%DTD-STANDALONE-FINDINGS).

   Nothing to judge against is one finding, not a judgement: no document
   type declaration (`no-doctype'), or a DTD part of which could not be
   read (`unread', DM-UNREAD) — a validator may not take half a DTD for
   the whole. The walk is %DTD-VALIDATE-WITH's, each element judged by
   %DTD-ELEMENT-FINDINGS."
  (%dtd-validate-with doc model
                      (lambda (e declared attributes model ids idrefs)
                        (%dtd-element-findings e declared attributes model ids idrefs))))

(defun dtd-findings-invalidity (findings)
  "NIL when FINDINGS (DTD-VIOLATIONs, a validator's) is empty, else why the
   document is invalid: the first finding's message, and how many there
   are — DTD-INVALIDITY's answer, from whichever validator made them. An
   `unread' finding is said in general terms, since its reason (DM-UNREAD)
   quotes the subset's resolved path."
  (when findings
    (format nil "~a~[~:;~:* (and ~d more)~]"
            (if (member (dv-constraint (first findings)) '("unread") :test #'string=)
                "part of the document's DTD could not be read, so it cannot be validated"
                (dv-message (first findings)))
            (1- (length findings)))))

(defun dtd-invalidity (source &key location)
  "NIL when the document SOURCE (what DOM:PARSE-XML reads, LOCATION as it
   takes it) is valid against its DTD, else why not: the first finding's
   message, and how many there are. A document that is not well-formed
   signals as DOM:PARSE-XML does. The question F&O 4.0's dtd-validation
   option asks — `A dynamic error is raised [err:FODC0007] if DTD
   validation is carried out and the supplied content is not valid against
   the relevant DTD' — which includes having no DTD at all (fn:parse-xml:
   `if DTD validation is requested and the supplied string has no DTD or is
   not valid against the DTD'). An `unread' finding is said in general
   terms, since its reason (DM-UNREAD) quotes the subset's resolved path
   (V4, 2026-10-18)."
  (multiple-value-bind (doc model) (parse-with-dtd-model source :location location)
    (dtd-findings-invalidity (dtd-validate doc model))))
