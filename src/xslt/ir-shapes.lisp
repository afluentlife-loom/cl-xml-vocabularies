;;;; ir-shapes.lisp — the OPERAND SHAPE of every XSLT IR head, and of
;;;; the operand forms that carry XPath IR inside instructions.
;;;;
;;;; The XSLT half of src/eval/ir-shape.lisp; read that header first.
;;;; Rows are (HEAD MIN MAX STRICT); a strict position holds XPath IR
;;;; (a select= compiled) — or NIL when written (N :OPTIONAL). Bodies,
;;;; sort lists, with-param lists, AVTs, attribute lists and catches are
;;;; deep-walked, and the OPERAND FORMS below are how the walk finds
;;;; the XPath inside them: (:xpath ir) and (:expr ir) hand their
;;;; operand to the XPath context, (:rtf body …) and (:body …) keep
;;;; the XSLT one, (:sort key-ir …) and (:when test-ir …) hold XPath at
;;;; position 1.
;;;;
;;;; Written 2026-09-17 from the constructors in src/xslt/compiler.lisp
;;;; and held true by the corpus: every stylesheet the XSLT30 driver
;;;; compiles is validated (VALIDATE-STYLESHEET-IR) and the gate's
;;;; `ir-shape-conformance` suite reads the recording. Three keywords
;;;; are heads in both vocabularies — :sequence, :if, :variable — with
;;;; different shapes; the walk's CONTEXT keeps them apart.

(in-package #:cl-xml-vocabularies/xslt)

(defparameter +xslt-ir-shapes+
  '(;; --- Text and values ---------------------------------------------
    (:text          1 1 ())
    (:tvt           0 :rest ())
    (:value-of      2 2 ((1 :optional)))
    (:value-of-body 1 2 ())
    (:disable-escaping 1 1 ())
    ;; (:cdata AVT-or-NIL INSTR), XSLT 4.0 only
    (:cdata         2 2 ())
    ;; (:schema-role SCHEMA-ROLE-SCOPE INSTR), spec:xslt-40#multiple-schemas “Multiple Schemas” (internal record of 2026-10-29)
    (:schema-role   2 2 ())
    (:xsl-sequence  1 1 (1))
    ;; (:xsl-sequence-as AS BODY), XSLT 4.0 only
    (:xsl-sequence-as 2 2 ())
    (:sequence      0 :rest ())
    (:fork          0 :rest ())
    ;; --- Template dispatch -------------------------------------------
    (:apply-templates 4 4 ((1 :optional)))
    ;; the 2nd, written only for an XSLT 4.0 instruction: :pass-params
    ;; (COMPILE-TEMPLATE-STEP; X2b, 2026-10-14)
    (:apply-imports   1 2 ())
    (:next-match      1 2 ())
    (:call-template   2 2 ())
    ;; (:template-param name source required as-type tunnel-p [as-plan]):
    ;; the sixth, the as= plan the binding door reads (internal record of 2026-12-16)
    (:template-param  5 6 ())
    ;; --- Copying and construction ------------------------------------
    (:copy                   3 :rest ((3 :optional)))
    (:copy-of                1 :rest (1))
    (:literal-result-element 5 :rest ())
    (:xsl-element            2 :rest ())
    (:xsl-attribute          0 :rest ())
    (:xsl-comment            0 :rest ())
    (:xsl-pi                 0 :rest ())
    (:xsl-namespace          0 :rest ())
    (:document               1 :rest ())
    ;; the 2nd, written only for an XSLT 4.0 xsl:map: its duplicates
    ;; attribute, XPath (COMPILE-XSL-MAP; X2d, 2026-10-14)
    (:map                    1 2 (2))
    (:map-entry              0 :rest ())
    ;; (:array FOR-EACH-IR SELECT-IR BODY), (:array-member SELECT-IR BODY)
    ;; — spec:xslt-40#array-construction “Array Construction” (X40b, 2026-10-17)
    (:array                  3 3 ((1 :optional) (2 :optional)))
    (:array-member           2 2 ((1 :optional)))
    ;; --- Control -----------------------------------------------------
    (:if             2 2 (1))
    (:choose         0 :rest ())
    ;; (:switch SELECT-IR COLLATION BRANCH …) — spec:xslt-40#xsl-switch “Conditional Processing with xsl:switch”
    (:switch         2 :rest (1))
    (:for-each       3 3 (1))
    (:for-each-group 5 :rest (1))
    (:perform-sort   3 3 ((1 :optional)))
    ;; (:merge SOURCES ACTION STREAMABLE) — the XPath lives in each
    ;; source's plist, not at a top-level position
    (:merge          3 3 ())
    (:iterate        4 4 (1))
    (:break          0 1 ())
    (:next-iteration 1 1 ())
    (:try            3 3 ())
    (:where-populated 1 1 ())
    (:conditional-content 0 :rest ())
    (:on-empty       2 2 ((1 :optional)))
    (:on-non-empty   2 2 ((1 :optional)))
    ;; --- Variables and evaluation ------------------------------------
    (:variable  2 :rest ())
    (:evaluate  0 :rest ())
    ;; --- Output and diagnostics --------------------------------------
    (:xsl-number      5 :rest ((1 :optional) (2 :optional)))
    ;; the 6th, written only for an XSLT 4.0 instruction: its regex's
    ;; language version, :4.0 (COMPILE-ANALYZE-STRING; RX1, 2026-10-13)
    (:analyze-string  5 6 (1))
    ;; the 4th: error-code — NIL, an XPATH-QNAME, or (:DYNAMIC AVT BINDINGS)
    (:xsl-message     4 4 ((1 :optional)))
    ;; the 3rd: error-code, as xsl:message's 4th
    (:xsl-assert      4 4 (1 (2 :optional)))
    (:result-document 4 :rest ())
    (:source-document 2 :rest ())
    ;; --- Extension seam ----------------------------------------------
    (:extension-instruction-unavailable 0 :rest ()))
  "(HEAD MIN MAX STRICT) for every head of +XSLT-IR-HEADS+.
   tools/ir-manifest-conformance.lisp holds this total over the
   manifest; the corpus holds it true. Rows whose constructor was
   not read in full carry MIN 0 MAX :REST and no strict position — the
   walk still validates every IR node inside them; their arity is what
   a later pass tightens.")

(defparameter +xslt-operand-forms+
  '((:xpath      1 1 (1))       ; a binding source: (:xpath ir)
    (:expr       1 1 (1))       ; an AVT / TVT segment: (:expr ir)
    (:rtf        1 2 ())        ; a binding source: (:rtf body base-uri)
    (:body       0 :rest ())    ; a binding source or break body: (:body . instructions)
    ;; (:sort key data-type order …): the key is XPath IR when xsl:sort
    ;; has select=, or (:sort-body body) when it has content — so the
    ;; position is deep-walked, not strict (the corpus, 2026-09-17).
    (:sort       1 :rest ())
    (:sort-body  0 :rest ())
    (:when       2 2 (1))       ; a choose branch: (:when test-ir body)
    (:otherwise  1 1 ())        ; (:otherwise body)
    (:catch      2 3 ())        ; (:catch error-patterns body [:xslt-40]) — internal record of 2026-12-07
    (:attribute-constant 3 3 ())  ; (:attribute-constant ns local value)
    ;; (:attribute-avt ns local template [flag]) — the corpus showed a
    ;; fourth operand on 2026-09-17 (67 sites in two sets); max 4.
    (:attribute-avt      3 4 ()))
  "The operand FORMS instructions carry — not instructions themselves,
   never dispatched by %EXECUTE-INSTRUCTION, but the shapes through
   which XPath IR sits inside an instruction. Declared so the walk can
   find that IR and so an emitter knows where to look.")

(defun validate-xslt-ir (form)
  "Violations in one instruction or instruction list; see
   XEVAL:VALIDATE-IR-TREE."
  (xeval::validate-ir-tree form :context :xslt
                                :xslt-shapes +xslt-ir-shapes+
                                :xslt-operand-forms +xslt-operand-forms+))

(defun %ir-instance-p (object)
  "Is OBJECT an instance the IR walk may descend: a structure or a class
   instance (internal record of 2026-11-21; %IR-CARRYING-SLOTS decides by the class's
   package)?"
  (typep object '(or structure-object standard-object)))

(defun %ir-carrying-slots (object)
  "The slot values of a struct or a class instance defined in this
   package or in eval, the two packages that hold compiled IR — a class
   since internal record of 2026-11-21 (XSLT-OUTPUT-SPEC and XSLT-MODE-POLICY: an IR type
   whose slots still churn is a class, internal record docs/rules.md `New types start as
   defclass'), an unbound slot skipped. Other instances (navigator nodes,
   documents, hash tables' contents) are not descended: the IR lives in
   the compiled stylesheet's own structures. Nor is an AS-PLAN, which a
   declaration holds since internal record of 2026-12-16: it carries a SequenceType's parse,
   not instructions or XPath IR."
  (when (and (%ir-instance-p object) (not (typep object 'as-plan)))
    (let* ((class (class-of object))
           (pkg (symbol-package (class-name class))))
      (when (and pkg (member (package-name pkg)
                             '("CL-XML-VOCABULARIES/XSLT" "CL-XML-VOCABULARIES/EVAL")
                             :test #'string=))
        (loop for slot in (host:class-slots class)
              for name = (host:slot-definition-name slot)
              when (slot-boundp object name)
                collect (slot-value object name))))))

(defun %validate-slot-list (x)
  "Validate one list found in a compiled stylesheet's slot. A slot may
   hold an instruction list, a raw XPath IR (a key's use=, a sort
   key, a global's select) or a LIST of XPath IRs (a pattern's
   predicates, a call's arguments), and the three heads both
   vocabularies share (:sequence :if :variable) make the head alone an
   unreliable guide (the corpus, 2026-09-17: `(:variable x)` from a
   key use= and `((:instance-of …) (:variable n))` from a predicate
   list both read as the instruction). So: the XSLT reading first;
   when it reports anything, the XPath reading too; the one with
   fewer violations is kept. A list that is clean under either
   reading is clean. Returns (values VIOLATIONS HEADS LEGACY-CALLS)."
  (multiple-value-bind (v1 h1 l1) (validate-xslt-ir x)
    (if (null v1)
        (values v1 h1 l1)
        (multiple-value-bind (v2 h2 l2) (xeval::validate-ir-tree x :context :xpath)
          (if (< (length v2) (length v1)) (values v2 h2 l2) (values v1 h1 l1))))))

(defun validate-stylesheet-ir (stylesheet)
  "Every violation in every IR the compiled STYLESHEET holds: walks the
   struct's slots, any struct they hold (templates, functions,
   accumulators, attribute sets, keys …), lists and hash-table values,
   with a visited set, and validates every list it meets (see
   %VALIDATE-SLOT-LIST for the context choice). Returns (values
   VIOLATIONS VALIDATED HEADS-SEEN LEGACY-CALLS): the violation list,
   the number of top-level lists validated, the heads the walk met,
   and the count of calls in the pre-:call spelling (the migration's
   ratchet, 2026-09-17)."
  (let ((seen (make-hash-table :test 'eq))
        (violations '())
        (heads '())
        (legacy 0)
        (validated 0))
    (labels ((visit (x)
               (cond
                 ((or (null x) (numberp x) (stringp x) (symbolp x) (characterp x)) nil)
                 ((gethash x seen) nil)
                 (t
                  (setf (gethash x seen) t)
                  (cond
                    ((consp x)
                     (incf validated)
                     (multiple-value-bind (v h l) (%validate-slot-list x)
                       (setf violations (nconc v violations)
                             heads (nconc h heads))
                       (incf legacy (or l 0)))
                     ;; The IR walk treats structs as atoms; a LIST of
                     ;; templates or functions holds the IR one level
                     ;; down, so visit every non-cons element found
                     ;; anywhere in the list structure.
                     (labels ((elements (c)
                                (loop while (consp c)
                                      do (let ((e (car c)))
                                           (cond ((consp e) (elements e))
                                                 ((or (%ir-instance-p e) (hash-table-p e)
                                                      (and (vectorp e) (not (stringp e))))
                                                  (visit e))))
                                         (setf c (cdr c)))))
                       (elements x)))
                    ((hash-table-p x)
                     (maphash (lambda (k v) (declare (ignore k)) (visit v)) x))
                    ((%ir-instance-p x)
                     (mapc #'visit (%ir-carrying-slots x)))
                    ((vectorp x) (map nil #'visit x))
                    (t nil))))))
      (visit stylesheet))
    (values violations validated (remove-duplicates heads) legacy)))
