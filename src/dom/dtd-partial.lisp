;;;; dtd-partial.lisp — partial validation: its records, and its DTD half
;;;; (docs/backlog/form-partial-validation.xhtml; afl-fp, 2026-10-21).
;;;;
;;;; A form is edited in any order, so a validator that only says valid or
;;;; invalid cannot tell a required field still to be filled from a wrong
;;;; one. Partial validation gives each UNIT (an element or an attribute) one
;;;; of three verdicts. VALID means no finding. PENDING means every finding
;;;; can still be discharged by insertion alone: adding children, attributes
;;;; or text where there are none. VIOLATED means some finding can only be
;;;; discharged by changing or deleting what was written. Each unit also
;;;; keeps its place: where it is, what would complete it (the completion
;;;; set), what is wrong, and what was assumed to carry on (recoveries,
;;;; added by P3).
;;;;
;;;; THE RECORDS are this file's, one owner for both halves. A FINDING is
;;;; step O's VIOLATION (obligations.lisp) with a DISPOSITION and a SUBJECT.
;;;; The XSD half is src/xsd/partial-validation.lisp, which drives the tree
;;;; validator's own frames. THE DTD HALF is DTD-VALIDATE's own walk
;;;; (%DTD-VALIDATE-WITH) with two seams filled: the children content model
;;;; is judged by %DTD-PARTIAL-CHILDREN over the Glushkov automaton, and
;;;; each attribute finding is told which attribute it is about. So a
;;;; complete document's first finding is DTD-VALIDATE's first finding, and
;;;; the differential holds it to that.
;;;;
;;;; CO-REACHABILITY, ONCE PER AUTOMATON. CA-PATHS runs one breadth-first
;;;; search over the follow relation from the start and from each position,
;;;; and keeps two things: the shortest name sequence to acceptance, and for
;;;; each element name the shortest insertion that reaches a position of
;;;; that name. A partial judgement then only looks these up. In a Glushkov
;;;; automaton every position lies on some accepted word, so a live state can
;;;; always be completed; a child is admissible after insertions exactly when
;;;; a position of its name is reachable.

(in-package #:cl-xml-vocabularies/dom)

;;; ── The records ──────────────────────────────────────────────────────

(defstruct (finding (:include violation) (:constructor make-finding))
  "A partial validation's finding. It is step O's VIOLATION: CODE (the
   constraint, or the code the whole-document validator raises), MESSAGE,
   PATH, NODE and UNIT, (KIND PATH). DISPOSITION is :PENDING when
   insertion alone would discharge it and :VIOLATED otherwise. SUBJECT is
   the child a content-model finding is about, when the child itself is
   not admissible; NODE stays what the whole-document validator names, the
   parent whose content fails."
  (disposition :violated) subject)

(defstruct (unit-state (:conc-name unit-) (:constructor make-unit-state))
  "One unit's state, kept for orientation. NODE, PATH and PARENT (the
   enclosing unit's state) say where it is. COMPLETION is what would
   complete it, a list of (:ELEMENT URI LOCAL), (:ANY CONSTRAINT),
   (:ATTRIBUTE URI LOCAL) and (:VALUE TYPE-URI TYPE-LOCAL). FINDINGS is
   what is wrong, RECOVERIES what was assumed to carry on. VALUE is the
   value as written, never discarded; TYPED-VALUE is its typed value, NIL
   whenever the value is not valid."
  node path parent (findings '()) (recoveries '()) (completion '()) value typed-value)

(defstruct (judgement (:constructor make-judgement))
  "A partial validation's result (PARTIAL-VALIDATE): KIND :XSD or :DTD,
   the SCHEMA, the NODE judged, MODE and TYPE as asked, the RECOVERY seam,
   UNITS (node → UNIT-STATE), FINDINGS in the order the whole-document
   validator would report them, and DATA, the half's own (what REJUDGE
   needs)."
  kind schema node mode type recovery
  (units (make-hash-table :test 'eq))
  (findings '())
  data)

(defun findings-verdict (findings)
  ":VIOLATED when some finding of FINDINGS is, else :PENDING when some is,
   else :VALID."
  (let ((verdict :valid))
    (dolist (f findings verdict)
      (case (finding-disposition f)
        (:violated (return :violated))
        (:pending (setf verdict :pending))))))

(defun judgement-verdict (judgement)
  "The whole judgement's verdict: the worst over every finding."
  (findings-verdict (judgement-findings judgement)))

(defun unit-state (judgement node)
  "NODE's UNIT-STATE in JUDGEMENT, or NIL when no judgement reached it (a
   node inside a child that was skipped, or not assessed)."
  (values (gethash node (judgement-units judgement))))

(defun unit-verdict (judgement node)
  "NODE's own verdict, the worst disposition among its unit's findings, or
   NIL when it has no unit."
  (let ((unit (unit-state judgement node)))
    (and unit (findings-verdict (unit-findings unit)))))

(defun subtree-verdict (judgement node)
  "The worst verdict over NODE's unit and every unit below it (elements
   and their attributes): the state of a group in a form."
  (let ((worst :valid))
    (labels ((note (n)
               (case (unit-verdict judgement n)
                 (:violated (return-from subtree-verdict :violated))
                 (:pending (setf worst :pending))))
             (walk (n)
               (note n)
               (when (eq (node-type n) :element)
                 (dolist (a (attributes n)) (note a)))
               (dolist (k (child-nodes n))
                 (when (eq (node-type k) :element) (walk k)))))
      (walk node))
    worst))

(defun judgement-unit (judgement node parent path)
  "NODE's UNIT-STATE in JUDGEMENT, made (with PARENT and PATH) when it has
   none yet."
  (or (unit-state judgement node)
      (setf (gethash node (judgement-units judgement))
            (make-unit-state :node node :parent parent :path path))))

(defstruct (recovery (:constructor make-recovery))
  "What a partial validation assumed to go on past a content-model
   violation (P3): READING, :SKIP, :INSERT or :RESYNCHRONISE; CHILD, the
   offending child; ASSUMED, the particles the reading took to be present,
   as completion items; FINDING, the finding it recovered from. Kept in the
   unit whose content model failed (UNIT-RECOVERIES)."
  reading child (assumed '()) finding)

(defstruct (recovery-choice (:constructor make-recovery-choice))
  "What the RECOVERY seam is asked (P3): CHILD, the child its content model
   rejects; UNIT, the UNIT-STATE of the element whose model it is; READINGS,
   an alist READING → SCORE over the applicable readings, SCORE being how
   many later siblings the content model consumes under the reading before
   its next violation."
  child unit (readings '()))

(defun recovery-keeping-most-siblings (choice)
  "The default RECOVERY: the applicable reading of CHOICE with the highest
   score, so the most later siblings stay judgeable. A tie goes insert,
   then skip, then resynchronise: the reading that assumes least about what
   the user meant first."
  (let ((best nil) (best-score -1))
    (dolist (reading '(:insert :skip :resynchronise) best)
      (let ((score (cdr (assoc reading (recovery-choice-readings choice)))))
        (when (and score (> score best-score))
          (setf best reading best-score score))))))

(defun choose-recovery (judgement child unit readings)
  "The reading JUDGEMENT's RECOVERY seam takes for CHILD of UNIT, among
   READINGS (an alist READING → SCORE), or NIL: stop at the violation, as
   the tree validator does. The one place the seam is called, for both
   halves; a RECOVERY of NIL is RECOVERY-KEEPING-MOST-SIBLINGS, and a
   reading the seam names that is not applicable is NIL."
  (let* ((seam (or (judgement-recovery judgement) #'recovery-keeping-most-siblings))
         (reading (funcall seam (make-recovery-choice :child child :unit unit :readings readings))))
    (and (assoc reading readings) reading)))

(defun note-recovery (unit reading child assumed finding)
  "A RECOVERY made and kept in UNIT, last. FINDING is the complaint's
   message until JUDGEMENT-ATTACH makes it the finding."
  (setf (unit-recoveries unit)
        (append (unit-recoveries unit)
                (list (make-recovery :reading reading :child child :assumed assumed :finding finding)))))

(defun judgement-attach (judgement findings)
  "FINDINGS, in report order, made JUDGEMENT's: each listed in its NODE's
   unit and, when it names one, its SUBJECT's. A RECOVERY's FINDING is
   held, until now, as the message of the complaint it recovered from (the
   very string, EQ); it is made that complaint's finding here."
  (setf (judgement-findings judgement) findings)
  (dolist (f findings)
    (dolist (n (remove-duplicates (remove nil (list (violation-node f) (finding-subject f)))))
      (let ((unit (unit-state judgement n)))
        (when unit (setf (unit-findings unit) (append (unit-findings unit) (list f)))))))
  (maphash (lambda (node unit)
             (declare (ignore node))
             (dolist (r (unit-recoveries unit))
               (when (stringp (recovery-finding r))
                 (setf (recovery-finding r)
                       (find (recovery-finding r) findings :key #'violation-message :test #'eq)))))
           (judgement-units judgement))
  judgement)

;;; ── The Glushkov automaton's paths, once per automaton ─────────────────

(defstruct (ca-paths (:constructor %make-ca-paths))
  "Co-reachability of one CONTENT-AUTOMATON, from :START and each
   position: ACCEPT, source → the shortest name list to acceptance (NIL when
   the source accepts already); INSERTS, source → an alist NAME → (INSERTED
   . POSITION), the shortest insertion after which a position labelled NAME
   comes next."
  (accept (make-hash-table :test 'eql))
  (inserts (make-hash-table :test 'eql)))

(defun %ca-successors (ca source)
  (if (eq source :start) (ca-first ca) (aref (ca-follow ca) source)))

(defun %ca-path-names (ca parents position)
  "The names on the path PARENTS records to POSITION, POSITION's included."
  (loop for p = position then (gethash p parents)
        until (eq p :source)
        collect (aref (ca-names ca) p) into reversed
        finally (return (nreverse reversed))))

(defun %ca-search (ca source paths)
  "One breadth-first search from SOURCE over CA's follow relation, recorded
   in PATHS: the first accepting position reached, and the first position
   of each name."
  (let ((parents (make-hash-table :test 'eql)) (queue '()) (inserts '())
        (accept (if (ca-accepting-p ca (list source)) '() :none)))
    (dolist (p (%ca-successors ca source))
      (unless (gethash p parents) (setf (gethash p parents) :source) (push p queue)))
    (setf queue (nreverse queue))
    (loop while queue
          do (let* ((p (pop queue)) (name (aref (ca-names ca) p)))
               (unless (assoc name inserts :test #'string=)
                 (push (cons name (cons (butlast (%ca-path-names ca parents p)) p)) inserts))
               (when (and (eq accept :none) (member p (ca-last ca)))
                 (setf accept (%ca-path-names ca parents p)))
               (dolist (q (%ca-successors ca p))
                 (unless (gethash q parents)
                   (setf (gethash q parents) p)
                   (setf queue (append queue (list q)))))))
    (setf (gethash source (ca-paths-accept paths)) accept
          (gethash source (ca-paths-inserts paths)) (nreverse inserts))))

(defun ca-paths (ca)
  "CA's CA-PATHS, computed once (weakly cached by the automaton)."
  (let ((cache (load-time-value (host:make-hash-table* :test 'eq :weakness :key :synchronized t))))
    (or (gethash ca cache)
        (setf (gethash ca cache)
              (let ((paths (%make-ca-paths)))
                (%ca-search ca :start paths)
                (dotimes (p (length (ca-names ca))) (%ca-search ca p paths))
                paths)))))

(defun %ca-shortest (candidates)
  "The shortest list among CANDIDATES, the first such; :NONE when none."
  (let ((best :none))
    (dolist (c candidates best)
      (when (or (eq best :none) (< (length c) (length best))) (setf best c)))))

(defun ca-completion (ca state)
  "The shortest name list whose insertion at the end of the content takes
   STATE to acceptance; NIL when STATE accepts."
  (let ((paths (ca-paths ca)))
    (%ca-shortest (loop for q in state
                        for word = (gethash q (ca-paths-accept paths))
                        unless (eq word :none) collect word))))

(defun ca-insertion (ca state name)
  "The shortest insertion from STATE after which an element NAME is
   admitted: (values INSERTED-NAMES NEW-STATE), or NIL when no insertion
   admits it."
  (let ((paths (ca-paths ca)) (best nil))
    (dolist (q state)
      (let ((hit (cdr (assoc name (gethash q (ca-paths-inserts paths)) :test #'string=))))
        (when (and hit (or (null best) (< (length (car hit)) (length (car best)))))
          (setf best hit))))
    (and best (values (car best) (list (cdr best))))))

;;; ── The DTD half ─────────────────────────────────────────────────────

(defun %dtd-names-items (names)
  (mapcar (lambda (n) (list :element "" n)) names))

(defstruct (%dtd-run (:constructor %make-dtd-run))
  "A DTD partial run's bookkeeping, kept for DTD-REJUDGE: NOTES, a
   DTD-VIOLATION → (DISPOSITION SUBJECT ATTRIBUTE-NAME) table; the
   JUDGEMENT; the walk's DECLARED, ATTRIBUTES and MODEL; JUDGED, each
   violation an element's judge made → that element; KIDS, element → its
   child units' nodes. ELEMENT-FINDINGS, element → the findings its judge
   made, but for ID uniqueness; ID-FINDINGS, node → its duplicate-ID and
   unresolved-IDREF findings; CARRIERS, ID value → the (ELEMENT . NAME)
   attributes carrying it, and CARRIED, element → the ID values it
   carries; TOKENS, element → its IDREF tokens in order;
   REFERRERS, token → the elements naming it."
  (notes (make-hash-table :test 'eq)) judgement declared attributes model
  (judged (make-hash-table :test 'eq))
  (kids (make-hash-table :test 'eq))
  (element-findings (make-hash-table :test 'eq))
  (id-findings (make-hash-table :test 'eq))
  (carriers (make-hash-table :test 'equal))
  (carried (make-hash-table :test 'eq))
  (tokens (make-hash-table :test 'eq))
  (referrers (make-hash-table :test 'equal))
  ;; node → the findings about it no element's judge made (the root type):
  ;; no edit changes them
  (static (make-hash-table :test 'eq)))

(defun %dtd-note (run violation disposition &key subject attribute)
  (setf (gethash violation (%dtd-run-notes run)) (list disposition subject attribute))
  violation)

(defun %ca-readings (ca state name later)
  "The recovery readings for a child NAME the automaton CA rejects in
   STATE, LATER the names of the siblings after it: an alist READING →
   (SCORE NEW-STATE ASSUMED-NAMES), SCORE the number of LATER the state
   consumes, in order, before its next violation. Insert is applicable when
   an insertion admits NAME (CA-INSERTION); skip always, the state unmoved;
   resynchronise when a fresh match admits it, with insertions before it
   if it needs them."
  (labels ((score (s)
           (let ((n 0))
             (dolist (later-name later n)
               (setf s (ca-step ca s later-name))
               (unless s (return n))
               (incf n))))
         (reading (key inserted new) (list key (score new) new inserted)))
    (let ((readings '()))
      (multiple-value-bind (inserted new) (ca-insertion ca state name)
        (when new (push (reading :insert inserted new) readings)))
      (push (reading :skip '() state) readings)
      (multiple-value-bind (inserted new) (ca-insertion ca (ca-start-state ca) name)
        (when new (push (reading :resynchronise inserted new) readings)))
      (nreverse readings))))

(defun %dtd-partial-children (run element entry first)
  "ELEMENT's children content judged by the automaton (ENTRY: (CONTENT .
   AUTOMATON)). At each violation the finding is pending when an insertion
   admits the child (CA-INSERTION) and violated otherwise. The RECOVERY seam
   (CHOOSE-RECOVERY) then picks a reading from %CA-READINGS, which is
   recorded, and the later siblings are judged on under it; NIL stops
   there. Under skip, the child is its finding's SUBJECT. (A DTD judges each
   element by its own declaration wherever it stands, so a skipped child's
   subtree is still judged.) FIRST is DTD-VALIDATE's own finding for the
   element (%DTD-ELEMENT-VALID); when that is not the automaton's (text in
   element content), it leads. Returns the findings, and records the unit's
   completion set."
  (let* ((ca (cdr entry)) (content (car entry))
         (j (%dtd-run-judgement run)) (unit (unit-state j element))
         (kids (remove :element (child-nodes element) :key #'node-type :test-not #'eq))
         (names (mapcar #'qualified-name kids))
         (state (ca-start-state ca)) (found '()))
    (loop for kid in kids for (name . later) on names for k from 0
          do (let ((next (ca-step ca state name)))
               (if next
                   (setf state next)
                   (let* ((readings (%ca-readings ca state name later))
                          (pending (and (assoc :insert readings) t))
                          (reading (choose-recovery j kid unit (mapcar (lambda (r) (cons (first r) (second r))) readings)))
                          (taken (cdr (assoc reading readings)))
                          (v (dtd-content-mismatch element content names k)))
                     (push (%dtd-note run v (if pending :pending :violated)
                                      :subject (and (or (not pending) (eq reading :skip)) kid))
                           found)
                     (if taken
                         (progn (note-recovery unit reading kid (%dtd-names-items (third taken)) (dv-message v))
                                (setf state (second taken)))
                         (progn (setf state nil) (loop-finish)))))))
    (when state
      (setf (unit-completion unit) (%dtd-names-items (ca-completion ca state)))
      (unless (ca-accepting-p ca state)
        (push (%dtd-note run (dtd-content-mismatch element content names (length names)) :pending)
              found)))
    (setf found (nreverse found))
    (if (and found (string= (dv-message first) (dv-message (first found))))
        found
        (cons (%dtd-note run first :violated) found))))

(defun %dtd-partial-content (run element entry marks)
  "Element Valid for a partial run: DTD-VALIDATE's own judgement
   (%DTD-ELEMENT-VALID), with children content judged on by
   %DTD-PARTIAL-CHILDREN. Every other finding (EMPTY with content, a mixed
   content's stray element, text in element content) is violated."
  (let ((first (%dtd-element-valid element entry marks)) (content (car entry)))
    (cond ((and first (consp content) (not (eq (first content) :mixed)) (cdr entry))
           (%dtd-partial-children run element entry first))
          (first (%dtd-note run first :violated))
          (t nil))))

(defun %dtd-attribute-disposition (violation attribute-name defs element)
  "A DTD attribute finding's disposition: a required attribute absent, or
   a declared one whose value is empty, is pending; anything else is
   violated."
  (let ((def (and attribute-name (find attribute-name defs :key #'dad-name :test #'string=))))
    (cond ((string= (dv-constraint violation) "RequiredAttr") :pending)
          ((and def (string= (dv-constraint violation) "ValueType")
                (let ((a (find attribute-name (attributes element) :key #'qualified-name :test #'string=)))
                  (and a (%dtd-whitespace-p (string-value a)))))
           :pending)
          (t :violated))))

(defun %dtd-unit (run node parent path)
  "NODE's unit in RUN's judgement, made with PARENT and PATH when it has
   none, and then noted as one of PARENT's KIDS."
  (let ((j (%dtd-run-judgement run)))
    (or (unit-state j node)
        (progn (when parent (push node (gethash (unit-node parent) (%dtd-run-kids run))))
               (judgement-unit j node parent path)))))

(defun %dtd-open-units (run element attributes)
  "ELEMENT's unit and its attributes' in RUN's judgement, each with its
   value as written; the element's completion begins with its required
   attributes that are absent. A new unit is noted as one of its parent's
   KIDS."
  (let* ((j (%dtd-run-judgement run))
         (parent (let ((p (parent-node element))) (and p (unit-state j p))))
         (unit (%dtd-unit run element parent (dtd-node-path element)))
         (defs (gethash (qualified-name element) attributes)))
    (setf (unit-completion unit) '())
    (dolist (a (attributes element))
      (setf (unit-value (%dtd-unit run a unit (format nil "~a/@~a" (unit-path unit) (qualified-name a))))
            (string-value a)))
    (dolist (def defs)
      (when (and (eq (dad-default def) :required)
                 (not (find (dad-name def) (attributes element) :key #'qualified-name :test #'string=)))
        (push (list :attribute "" (dad-name def)) (unit-completion unit))))
    unit))

(defun %dtd-judge-element (run e declared attributes model ids idrefs)
  "E judged for a partial run, as %DTD-ELEMENT-FINDINGS judges it, with
   the content judged by %DTD-PARTIAL-CONTENT and each attribute finding
   told its attribute: (values VIOLATIONS IDREFS). What a rejudge needs is
   kept: each violation's element (JUDGED), E's ID attributes (CARRIERS)
   and its IDREF tokens (TOKENS, REFERRERS)."
  (let* ((unit (%dtd-open-units run e attributes))
         (defs (gethash (qualified-name e) attributes))
         (required (unit-completion unit)))
    (multiple-value-bind (violations new-idrefs)
        (%dtd-element-findings
         e declared attributes model ids idrefs
         (lambda (element entry marks) (%dtd-partial-content run element entry marks))
         (lambda (violation attribute-name)
           (%dtd-note run violation (%dtd-attribute-disposition violation attribute-name defs e)
                      :attribute attribute-name)))
      ;; the content's completion is set by the content judge; the
      ;; required attributes go first
      (setf (unit-completion unit)
            (append (remove-if-not (lambda (i) (eq (first i) :attribute)) required)
                    (remove-if (lambda (i) (eq (first i) :attribute)) (unit-completion unit))))
      (dolist (v violations) (setf (gethash v (%dtd-run-judged run)) e))
      (dolist (def defs)
        (when (eq (dad-type def) :id)
          (let ((a (find (dad-name def) (attributes e) :key #'qualified-name :test #'string=)))
            (when a
              (push (cons e (dad-name def)) (gethash (string-value a) (%dtd-run-carriers run)))
              (push (string-value a) (gethash e (%dtd-run-carried run)))))))
      (let ((tokens (mapcar #'car (reverse (ldiff new-idrefs idrefs)))))
        (setf (gethash e (%dtd-run-tokens run)) tokens)
        (dolist (tok tokens) (push e (gethash tok (%dtd-run-referrers run)))))
      (values violations new-idrefs))))

(defun %dtd-partial-element (run)
  "The element judge a partial run hands %DTD-VALIDATE-WITH
   (%DTD-JUDGE-ELEMENT), which also keeps the walk's tables for a rejudge."
  (lambda (e declared attributes model ids idrefs)
    (setf (%dtd-run-declared run) declared (%dtd-run-attributes run) attributes
          (%dtd-run-model run) model)
    (%dtd-judge-element run e declared attributes model ids idrefs)))

(defun %dtd-finding (run violation)
  "VIOLATION (a DTD-VIOLATION) as the FINDING a partial judgement reports."
  (destructuring-bind (&optional disposition subject attribute-name)
      (gethash violation (%dtd-run-notes run))
    (let* ((node (dv-node violation))
           (attribute (and node attribute-name
                           (find attribute-name (attributes node) :key #'qualified-name :test #'string=)))
           (unit-node (or attribute node))
           (path (and unit-node (unit-state (%dtd-run-judgement run) unit-node)
                      (unit-path (unit-state (%dtd-run-judgement run) unit-node)))))
      (make-finding :code (dv-constraint violation) :message (dv-message violation)
                    :path path :node unit-node
                    :unit (list (cond (subject :content) (attribute :attribute) (node :element) (t :document))
                                path)
                    :disposition (or disposition
                                     (if (string= (dv-constraint violation) "idref") :pending :violated))
                    :subject subject))))

(defun %dtd-store (run violation finding)
  "FINDING, VIOLATION's, kept where DTD-REJUDGE can replace it: an ID
   uniqueness or unresolved IDREF finding under its node (ID-FINDINGS:
   (DUPLICATES . UNRESOLVED)); one an element's judge made under that
   element (ELEMENT-FINDINGS), in order. The DTD's own findings and the
   document's (the root type, the standalone declaration) are in the
   judgement's list alone: no edit of an element changes them."
  (let ((constraint (dv-constraint violation)) (node (finding-node finding)))
    (cond ((member constraint '("id" "idref") :test #'string=)
           (let ((cell (or (gethash node (%dtd-run-id-findings run))
                           (setf (gethash node (%dtd-run-id-findings run)) (cons '() '())))))
             (if (string= constraint "id")
                 (setf (car cell) (append (car cell) (list finding)))
                 (setf (cdr cell) (append (cdr cell) (list finding))))))
          ((gethash violation (%dtd-run-judged run))
           (let ((e (gethash violation (%dtd-run-judged run))))
             (setf (gethash e (%dtd-run-element-findings run))
                   (append (gethash e (%dtd-run-element-findings run)) (list finding)))))
          (node (push finding (gethash node (%dtd-run-static run)))))))

(defun dtd-partial-validate (node model &key recovery)
  "NODE (a document, or an element judged on its own) partially validated
   against MODEL, its DTD-MODEL: a JUDGEMENT (the XSD half's
   PARTIAL-VALIDATE is the public entry). The findings are DTD-VALIDATE's
   walk's, in its order, each with a disposition; each is also stored by
   the element whose judge made it (%DTD-STORE), for DTD-REJUDGE."
  (let* ((j (make-judgement :kind :dtd :schema model :node node :recovery recovery))
         (run (%make-dtd-run :judgement j))
         (document-p (eq (node-type node) :document))
         (violations (%dtd-validate-with (and document-p node) model (%dtd-partial-element run)
                                         (if document-p (document-element node) node))))
    (setf (judgement-data j) run)
    (let ((findings (mapcar (lambda (v) (%dtd-finding run v)) violations)))
      (loop for v in violations for f in findings do (%dtd-store run v f))
      (judgement-attach j findings))))

(defstruct (%dtd-rejudge (:constructor %make-dtd-rejudge))
  "One DTD rejudge's bookkeeping: TOUCHED, the units to read their
   findings again, and REMOVED, the findings replaced (sets); VALUES, the
   ID values and IDREF tokens to re-read; MADE, the findings made again;
   RERUN, the elements judged again."
  (touched (make-hash-table :test 'eq))
  (removed (make-hash-table :test 'eq))
  (values '()) (made '()) (rerun '()))

(defun %dtd-rejudge-clear (run rj e)
  "E's findings, and its ID and IDREF contributions, taken out of RUN."
  (flet ((forget (fs) (dolist (f fs) (setf (gethash f (%dtd-rejudge-removed rj)) t))))
    (forget (gethash e (%dtd-run-element-findings run)))
    (remhash e (%dtd-run-element-findings run))
    (dolist (n (cons e (attributes e)))
      (let ((cell (gethash n (%dtd-run-id-findings run))))
        (when cell (forget (car cell)) (forget (cdr cell)))
        (remhash n (%dtd-run-id-findings run))))
    (dolist (v (gethash e (%dtd-run-carried run)))
      (setf (gethash v (%dtd-run-carriers run)) (remove e (gethash v (%dtd-run-carriers run)) :key #'car))
      (push v (%dtd-rejudge-values rj)))
    (remhash e (%dtd-run-carried run))
    (dolist (tok (gethash e (%dtd-run-tokens run)))
      (setf (gethash tok (%dtd-run-referrers run)) (remove e (gethash tok (%dtd-run-referrers run))))
      (push tok (%dtd-rejudge-values rj)))
    (remhash e (%dtd-run-tokens run))))

(defun %dtd-rejudge-drop (run rj node)
  "NODE's unit and every unit under it gone, with what RUN kept for them."
  (let* ((j (%dtd-run-judgement run)) (unit (unit-state j node)) (parent (and unit (unit-parent unit))))
    (dolist (kid (gethash node (%dtd-run-kids run))) (%dtd-rejudge-drop run rj kid))
    (remhash node (%dtd-run-kids run))
    (when (eq (node-type node) :element) (%dtd-rejudge-clear run rj node))
    (when parent
      (setf (gethash (unit-node parent) (%dtd-run-kids run))
            (remove node (gethash (unit-node parent) (%dtd-run-kids run)))))
    (remhash node (%dtd-rejudge-touched rj))
    (remhash node (judgement-units j))))

(defun %dtd-rejudge-element (run rj e)
  "E judged again by %DTD-JUDGE-ELEMENT, its ID uniqueness left to
   %DTD-REJUDGE-IDS (a fresh ID table here sees no other element), its
   findings stored."
  (let ((j (%dtd-run-judgement run)))
    (%dtd-rejudge-clear run rj e)
    (let ((unit (unit-state j e)))
      (when unit (setf (unit-recoveries unit) '() (unit-findings unit) '())))
    (multiple-value-bind (violations idrefs)
        (%dtd-judge-element run e (%dtd-run-declared run) (%dtd-run-attributes run) (%dtd-run-model run)
                            (make-hash-table :test 'equal) '())
      (declare (ignore idrefs))
      (dolist (v violations)
        (unless (string= (dv-constraint v) "id")
          (let ((f (%dtd-finding run v))) (%dtd-store run v f) (push f (%dtd-rejudge-made rj))))))
    (push e (%dtd-rejudge-rerun rj))
    (setf (%dtd-rejudge-values rj) (append (gethash e (%dtd-run-carried run)) (gethash e (%dtd-run-tokens run))
                                           (%dtd-rejudge-values rj)))
    (dolist (n (cons e (attributes e))) (setf (gethash n (%dtd-rejudge-touched rj)) t))
    (dolist (k (child-nodes e))
      (when (and (eq (node-type k) :element) (unit-state j k)) (setf (gethash k (%dtd-rejudge-touched rj)) t)))))

(defun %dtd-rejudge-duplicates (run rj v)
  "The ID value V's uniqueness judged again: its carriers in document
   order, each after the first a duplicate, the finding
   %DTD-ELEMENT-ATTRIBUTES makes when V is already in its ID table."
  (let ((carriers (stable-sort (copy-list (gethash v (%dtd-run-carriers run)))
                               #'document-order-lessp :key #'car)))
    (flet ((attribute-of (carrier)
             (find (cdr carrier) (attributes (car carrier)) :key #'qualified-name :test #'string=)))
      (dolist (c carriers)
        (let* ((a (attribute-of c)) (cell (and a (gethash a (%dtd-run-id-findings run)))))
          (when cell
            (dolist (f (car cell)) (setf (gethash f (%dtd-rejudge-removed rj)) t))
            (setf (car cell) '()))
          (when a (setf (gethash a (%dtd-rejudge-touched rj)) t))))
      (dolist (c (rest carriers))
        (destructuring-bind (e . name) c
          (let ((ids (make-hash-table :test 'equal)) (defs (gethash (qualified-name e) (%dtd-run-attributes run))))
            (setf (gethash v ids) t)
            (%dtd-element-attributes
             e defs (%dtd-run-model run) ids '()
             (lambda (violation attribute-name)
               (when (and (string= (dv-constraint violation) "id") (equal attribute-name name))
                 (%dtd-note run violation (%dtd-attribute-disposition violation attribute-name defs e)
                            :attribute attribute-name)
                 (let ((f (%dtd-finding run violation)))
                   (%dtd-store run violation f) (push f (%dtd-rejudge-made rj))))))))))))

(defun %dtd-rejudge-unresolved (run rj e)
  "E's unresolved IDREF findings made again, token by token in order
   (DTD-UNRESOLVED-IDREF), against the ID values carried now."
  (let ((cell (gethash e (%dtd-run-id-findings run))))
    (when cell
      (dolist (f (cdr cell)) (setf (gethash f (%dtd-rejudge-removed rj)) t))
      (setf (cdr cell) '())))
  (setf (gethash e (%dtd-rejudge-touched rj)) t)
  (dolist (tok (gethash e (%dtd-run-tokens run)))
    (unless (gethash tok (%dtd-run-carriers run))
      (let* ((v (dtd-unresolved-idref tok e)) (f (%dtd-finding run v)))
        (%dtd-store run v f) (push f (%dtd-rejudge-made rj))))))

(defun %dtd-unit-findings (run node)
  "NODE's findings read off the stores: for an element, the content
   findings its parent's judge made about it (their SUBJECT), its own
   judge's about it, then its ID and IDREF ones; for an attribute, its
   element's judge's about it, then its duplicate-ID one."
  (let* ((j (%dtd-run-judgement run)) (unit (unit-state j node))
         (attribute-p (eq (node-type node) :attribute))
         (owner (if attribute-p (parent-node node) node))
         (parent (and (not attribute-p) unit (unit-parent unit) (unit-node (unit-parent unit))))
         (ids (gethash node (%dtd-run-id-findings run))))
    (append (and parent (remove-if-not (lambda (f) (eq (finding-subject f) node))
                                       (gethash parent (%dtd-run-element-findings run))))
            (remove-if-not (lambda (f) (eq (finding-node f) node))
                           (gethash owner (%dtd-run-element-findings run)))
            (reverse (gethash node (%dtd-run-static run)))
            (car ids) (cdr ids))))

(defun %dtd-rejudge-targets (run edit)
  "(values ELEMENTS DROPPED) for EDIT: the elements to judge again, in
   document order, and the node whose units go; ELEMENTS :AFRESH when only
   a fresh judgement will do (an edit of the document node's children)."
  (let ((j (%dtd-run-judgement run)))
    (flet ((judged (e) (and e (eq (node-type e) :element) (unit-state j e) (list e))))
      (ecase (first edit)
        (:value (let ((n (second edit)))
                  (values (judged (if (eq (node-type n) :attribute) (parent-node n) n)) nil)))
        (:inserted (let* ((c (second edit)) (p (parent-node c)))
                     (cond ((not (and p (eq (node-type p) :element))) (values :afresh nil))
                           ((not (unit-state j p)) (values '() nil))
                           (t (values (cons p (labels ((walk (e) (cons e (loop for k in (child-nodes e)
                                                                                 when (eq (node-type k) :element)
                                                                                   append (walk k)))))
                                                (walk c)))
                                      nil)))))
        (:removed (destructuring-bind (p c) (rest edit)
                    (if (eq (node-type p) :element) (values (judged p) c) (values :afresh c))))))))

(defun dtd-rejudge (j edit)
  "The DTD half of REJUDGE: (values J REJUDGED). A DTD judges each element
   by its own declaration, so what an edit can change is the edited
   element's judgement (a value: its attributes or its content; an
   insertion or removal: its parent's content), an inserted element's
   subtree, and the document-wide ID/IDREF obligation for the values those
   elements carried or named, before or after. Only those are judged
   again; the result is PARTIAL-VALIDATE's afresh, unit by unit. (A unit's
   PATH, the positional path DTD-NODE-PATH gives, is not renumbered for
   the later siblings of an inserted or removed element.)"
  (let ((run (judgement-data j)) (rj (%make-dtd-rejudge)))
    (multiple-value-bind (elements dropped) (%dtd-rejudge-targets run edit)
      (when (eq elements :afresh)
        (let ((fresh (dtd-partial-validate (judgement-node j) (judgement-schema j)
                                           :recovery (judgement-recovery j))))
          (setf (judgement-units j) (judgement-units fresh) (judgement-findings j) (judgement-findings fresh)
                (judgement-data j) (judgement-data fresh) (%dtd-run-judgement (judgement-data j)) j)
          (return-from dtd-rejudge
            (values j (loop for n being the hash-keys of (judgement-units j) collect n)))))
      (when dropped (%dtd-rejudge-drop run rj dropped))
      (dolist (e elements) (%dtd-rejudge-element run rj e))
      (let ((values (remove-duplicates (%dtd-rejudge-values rj) :test #'equal))
            (referring (make-hash-table :test 'eq)))
        (dolist (v values)
          (%dtd-rejudge-duplicates run rj v)
          (dolist (e (gethash v (%dtd-run-referrers run))) (setf (gethash e referring) t)))
        (dolist (e elements) (setf (gethash e referring) t))
        (maphash (lambda (e flag) (declare (ignore flag))
                   (when (unit-state j e) (%dtd-rejudge-unresolved run rj e)))
                 referring))
      (let ((touched (loop for n being the hash-keys of (%dtd-rejudge-touched rj)
                           when (unit-state j n) collect n)))
        (dolist (n touched)
          (let ((unit (unit-state j n)))
            (setf (unit-findings unit) (%dtd-unit-findings run n))
            (dolist (r (unit-recoveries unit))
              (when (stringp (recovery-finding r))
                (setf (recovery-finding r)
                      (find (recovery-finding r) (gethash n (%dtd-run-element-findings run))
                            :key #'violation-message :test #'eq))))))
        (setf (judgement-findings j)
              (append (remove-if (lambda (f) (gethash f (%dtd-rejudge-removed rj))) (judgement-findings j))
                      (reverse (%dtd-rejudge-made rj))))
        (values j touched)))))
