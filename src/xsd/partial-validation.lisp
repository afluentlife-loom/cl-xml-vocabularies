;;;; partial-validation.lisp — partial validation's XSD half, and its entry
;;;; (docs/backlog/form-partial-validation.xhtml; afl-fp, 2026-10-21).
;;;;
;;;; PARTIAL-VALIDATE gives each unit (element or attribute) of an instance
;;;; one of three verdicts: valid, pending (insertion alone would complete
;;;; it) or violated. It keeps the unit's place: where it is, what would
;;;; complete it, what is wrong, what was assumed. The records, and the DTD
;;;; half, are src/dom/dtd-partial.lisp's.
;;;;
;;;; NOT A SECOND VALIDATOR. The XSD half drives VALIDATE-INSTANCE's own
;;;; frames (%VFRAME-OPEN / -TEXT / -CHILD / -CLOSE) with a twin of the tree
;;;; driver, %PARTIAL-DRIVE. The frames tell it what they know through the
;;;; context's partial-run slots: which unit each complaint falls under
;;;; (VCTX-UNIT), which complaints insertion alone discharges (VCTX-PENDING),
;;;; and where a child fails its parent's content model (ON-CONTENT-FAIL). So
;;;; each complaint is the tree validator's own, word for word and in the
;;;; same order, and every value, attribute, identity and ID check is the
;;;; one the tree validator makes.
;;;;
;;;; CO-REACHABILITY, ONCE PER CONTENT MODEL. The automaton is step X's
;;;; counted particle program (content-automaton.lisp). CM-REACH-TABLES
;;;; holds, for each program and computed once: each term's MINIMAL WORD (the
;;;; shortest term sequence one occurrence of it matches), or :NONE when no
;;;; word matches it (it cannot be satisfied); and the program's terminal
;;;; terms, each with a name it admits. The completion set of a state
;;;; (CM-COMPLETION) is read off these. Ask the automaton where it would
;;;; fail; the innermost open frame then names the obligation, and its
;;;; minimal word goes in. That repeats until the state accepts, at most once
;;;; per open obligation. A content model that cannot end yet is pending
;;;; exactly when every obligation met on the way has a word.
;;;;
;;;; A REJECTED CHILD. Whether the child could stand where it is once
;;;; missing particles are inserted before it is CM-INSERTION: a
;;;; breadth-first search over the program's terminal terms, run on copies of
;;;; the state, with states merged by signature and the search bounded
;;;; (+CM-INSERTION-BOUND+). The counters make the state space larger than a
;;;; table can hold. Found: the finding is pending, and the search's terms
;;;; are what an insert reading assumes. Not found, or the bound reached: it
;;;; is violated.
;;;;
;;;; RECOVERY (P3). Past a content-model violation the run does not stop:
;;;; %CM-READINGS scores each applicable reading (insert, skip,
;;;; resynchronise) by the later siblings the model then consumes, the
;;;; RECOVERY seam picks one (CHOOSE-RECOVERY, dtd-partial.lisp), and the
;;;; frames go on under it, the reading recorded in the parent's unit. Up to
;;;; the first violation nothing differs from the tree validator, so a
;;;; complete instance's verdict and first complaint are its.

(in-package #:cl-xml-vocabularies/xsd)

;;; ------------------------------------------------------------------
;;; Co-reachability tables, once per compiled program
;;; ------------------------------------------------------------------

(defconstant +cm-insertion-bound+ 512
  "The most distinct automaton states CM-INSERTION visits before it gives
   up and answers that no insertion admits the child.")

(defconstant +cm-completion-rounds+ 256
  "The most obligations CM-COMPLETION fills before it gives up: a guard,
   since each round discharges at least one open frame.")

(defstruct (cm-reach (:constructor %make-cm-reach))
  "A program's co-reachability tables: WORDS, term → its minimal word (a
   list of element declarations and wildcards) or :NONE; TERMINALS, the
   program's element declarations and wildcards, each as (TERM URI .
   LOCAL), the name CM-STEP is fed to try that term."
  (words (make-hash-table :test 'eq))
  (terminals '()))

(defun %cm-wildcard-representative (w target-ns)
  "A name the wildcard W admits, and that no element declaration has (its
   local name `*' is no NCName): (URI . LOCAL)."
  (let* ((constraint (wildcard-namespace w))
         (uri (cond ((equal constraint "##any") target-ns)
                    ((equal constraint "##other")
                     (if (equal target-ns "urn:afl-fp-assumed") "urn:afl-fp-assumed-other" "urn:afl-fp-assumed"))
                    ((equal constraint "##targetNamespace") target-ns)
                    ((equal constraint "##local") "")
                    (t (let ((token (first (split-whitespace constraint))))
                         (cond ((equal token "##targetNamespace") target-ns)
                               ((equal token "##local") "")
                               (t (or token ""))))))))
    (cons uri "*")))

(defun %cm-term-representative (term target-ns)
  (if (typep term 'xsd-wildcard)
      (%cm-wildcard-representative term target-ns)
      (let ((q (element-decl-qname term)))
        (cons (or (qname-namespace q) "") (qname-local q)))))

(defun %cm-shortest-word (words)
  "The shortest of WORDS that is not :NONE, the first such; :NONE if all are."
  (let ((best :none))
    (dolist (w words best)
      (unless (eq w :none)
        (when (or (eq best :none) (< (length w) (length best))) (setf best w))))))

(defun %cm-particle-word (reach p)
  "The minimal word of particle P: its term's, minOccurs times."
  (let ((min (particle-min-occurs p)))
    (if (zerop min)
        '()
        (let ((w (%cm-term-word reach (particle-term p))))
          (if (eq w :none) :none (loop repeat min append w))))))

(defun %cm-term-word (reach term)
  "TERM's minimal word, tabulated: the term itself for a declaration or a
   wildcard; the members' words joined for a sequence or an xs:all; the
   shortest branch's for a choice; :NONE for a term no sequence matches (an
   empty choice, a term of no known kind)."
  (multiple-value-bind (w found) (gethash term (cm-reach-words reach))
    (if found
        w
        (setf (gethash term (cm-reach-words reach))
              (typecase term
                ((or xsd-element-decl xsd-wildcard) (list term))
                (xsd-model-group
                 (let ((words (mapcar (lambda (p) (%cm-particle-word reach p))
                                      (model-group-particles term))))
                   (ecase (model-group-compositor term)
                     ((:sequence :all) (if (member :none words) :none (apply #'append words)))
                     (:choice (%cm-shortest-word words)))))
                (t :none))))))

(defun %cm-collect-terminals (reach p target-ns seen)
  (let ((term (particle-term p)))
    (typecase term
      ((or xsd-element-decl xsd-wildcard)
       (unless (gethash term seen)
         (setf (gethash term seen) t)
         (push (cons term (%cm-term-representative term target-ns)) (cm-reach-terminals reach))))
      (xsd-model-group
       (dolist (q (model-group-particles term)) (%cm-collect-terminals reach q target-ns seen))))))

(defun cm-reach-tables (program)
  "PROGRAM's CM-REACH, computed once (weakly cached by the program): every
   term's minimal word, and the terminal terms in particle order."
  (let ((cache (load-time-value (host:make-hash-table* :test 'eq :weakness :key :synchronized t))))
    (or (gethash program cache)
        (setf (gethash program cache)
              (let ((reach (%make-cm-reach)) (model (cm-program-model program)))
                (when model
                  (%cm-particle-word reach model)
                  (%cm-collect-terminals reach model (cm-program-target-ns program)
                                         (make-hash-table :test 'eq))
                  (setf (cm-reach-terminals reach) (nreverse (cm-reach-terminals reach))))
                reach)))))

(defun cm-term-item (term)
  "TERM as a completion item: (:ELEMENT URI LOCAL) or (:ANY CONSTRAINT)."
  (if (typep term 'xsd-wildcard)
      (list :any (wildcard-namespace term))
      (let ((q (element-decl-qname term)))
        (list :element (or (qname-namespace q) "") (qname-local q)))))

;;; ------------------------------------------------------------------
;;; The completion set, and the insertion that admits a child
;;; ------------------------------------------------------------------

(defun %cm-missing-word (reach probe)
  "The word that discharges the obligation PROBE failed at, which is its
   innermost open frame (a failing CM-FINISH leaves it there): the
   occurrences a particle or an xs:all member still lacks, or a choice's
   shortest branch. :NONE when it cannot be discharged."
  (let ((frame (svref (cm-state-frames probe) (1- (cm-state-depth probe)))))
    (flet ((missing (p count)
             (let ((w (%cm-term-word reach (particle-term p))))
               (if (eq w :none) :none (loop repeat (- (particle-min-occurs p) count) append w)))))
      (case (cm-frame-kind frame)
        (:particle (missing (cm-frame-node frame) (cm-frame-count frame)))
        (:all (let ((words (loop for q across (gethash (cm-frame-node frame)
                                                       (cm-program-all-members (cm-state-program probe)))
                                 for k from 0
                                 when (< (svref (cm-frame-counts frame) k) (particle-min-occurs q))
                                   collect (missing q (svref (cm-frame-counts frame) k)))))
                (if (member :none words) :none (apply #'append words))))
        (:choice (%cm-term-word reach (cm-frame-node frame)))
        (t :none)))))

(defun cm-completion (state)
  "What completes STATE's content: (values ITEMS COMPLETABLE-P). ITEMS is
   the shortest particle sequence whose insertion at the end of the content
   lets the model reach acceptance, as completion items (CM-TERM-ITEM);
   COMPLETABLE-P is NIL when no continuation can (an obligation with no
   word). STATE is unmoved. Rounds over the obligations CM-FINISH fails
   at, each filled with its minimal word (CM-REACH-TABLES)."
  (let* ((reach (cm-reach-tables (cm-state-program state)))
         (target-ns (cm-program-target-ns (cm-state-program state)))
         (s (copy-cm-state state)) (items '()))
    (loop repeat +cm-completion-rounds+
          do (let ((probe (copy-cm-state s)))
               (when (cm-finish probe) (return-from cm-completion (values (nreverse items) t)))
               (let ((word (%cm-missing-word reach probe)))
                 (when (or (eq word :none) (null word))
                   (return-from cm-completion (values (nreverse items) nil)))
                 (dolist (term word)
                   (push (cm-term-item term) items)
                   (let ((name (%cm-term-representative term target-ns)))
                     (unless (eq (cm-step s (car name) (cdr name)) :consumed)
                       (return-from cm-completion (values (nreverse items) nil))))))))
    (values (nreverse items) nil)))

(defun %cm-signature (state)
  "STATE as an EQUAL key, the insertion search's merge: the frames' kinds,
   nodes, positions and counts. A count past minOccurs on an unbounded
   particle is the same state as minOccurs, since no later step can tell
   them apart."
  (list* (cm-state-signal state) (cm-state-status state)
         (loop for k below (cm-state-depth state)
               for f = (svref (cm-state-frames state) k)
               collect (list (cm-frame-kind f) (cm-frame-node f)
                             (let ((n (cm-frame-node f)) (count (cm-frame-count f)))
                               (if (and (eq (cm-frame-kind f) :particle)
                                        (eq (particle-max-occurs n) :unbounded))
                                   (min count (particle-min-occurs n))
                                   count))
                             (- (cm-state-consumed state) (cm-frame-before f))
                             (cm-frame-index f)
                             (and (cm-frame-counts f) (coerce (cm-frame-counts f) 'list))
                             (cm-frame-current f)))))

(defun cm-insertion (state uri local &key (bound +cm-insertion-bound+))
  "The shortest insertion of terms after which STATE admits the child
   Q{URI}LOCAL: (values NEW-STATE TERM TYPE DECL ASSUMED), NEW-STATE having
   consumed the child (TERM TYPE DECL as CM-STEP's) and ASSUMED the
   inserted terms as completion items. NIL when none is found within BOUND
   distinct states; then the second value is :BOUND if the bound was what
   stopped it. STATE is unmoved. A breadth-first search over the program's
   terminal terms (CM-REACH-TABLES)."
  (let* ((reach (cm-reach-tables (cm-state-program state)))
         (seen (make-hash-table :test 'equal))
         (queue (list (cons state '()))) (visited 1))
    (setf (gethash (%cm-signature state) seen) t)
    (loop while queue
          do (destructuring-bind (s . path) (pop queue)
               (let ((try (copy-cm-state s)))
                 (multiple-value-bind (outcome term type decl) (cm-step try uri local)
                   (when (eq outcome :consumed)
                     (return-from cm-insertion
                       (values try term type decl (mapcar #'cm-term-item (reverse path)))))))
               (dolist (terminal (cm-reach-terminals reach))
                 (let ((next (copy-cm-state s)))
                   (when (eq (cm-step next (cadr terminal) (cddr terminal)) :consumed)
                     (let ((sig (%cm-signature next)))
                       (unless (gethash sig seen)
                         (setf (gethash sig seen) t)
                         (when (> (incf visited) bound)
                           (return-from cm-insertion (values nil :bound)))
                         (setf queue (nconc queue (list (cons next (cons (car terminal) path))))))))))))
    nil))

;;; ------------------------------------------------------------------
;;; The run: the frames, driven, with the units named
;;; ------------------------------------------------------------------

(defstruct (%xsd-run (:constructor %make-xsd-run))
  "An XSD partial run's bookkeeping, kept with the judgement so that
   REJUDGE can re-open any part of it (partial-rejudge.lisp).
   NOTES maps each complaint (by EQ) to (UNIT-NODE PENDING SUBJECT
   DOCUMENT-P). PATHS maps each frame's path object to its element, to
   place the IDREF records. SUBJECT is the child the next content
   complaint is about. JUDGEMENT and CTX are the run's; ROOT-FOUND its
   VCTX-ROOT-FOUND-P, IC-TABLES its key tables (VCTX-IC-TABLES), IDS-P
   whether it kept an ID table.
   FRAMES: element → (OPENED PATH OWN-IC DECL KIND), how its frame was
   opened (VFRAME-OPENED) and what it held. KIDS: element → its child
   units' nodes (attributes and elements). FRAME-FINDINGS and IC-FINDINGS:
   element → the findings its own frame made, and those its identity
   constraints made, in order. ID-FINDINGS: unit node → (DUPLICATES .
   UNRESOLVED), the document-level findings. CONTRIBUTIONS: element → the
   ID and IDREF values it and its attributes noted, each (NODE VALUE TYPE
   PATH LABEL UNIT); CARRIERS and REFERRERS: ID value → those records
   carrying, or naming, it. INCOMING: the records noted by the frames now
   running, newest first. SKIPPED: the children skip readings gave a unit
   in the frames now running."
  (notes (make-hash-table :test 'eq))
  (paths (make-hash-table :test 'eq))
  subject judgement ctx root-found ic-tables ids-p
  (frames (make-hash-table :test 'eq))
  (kids (make-hash-table :test 'eq))
  (frame-findings (make-hash-table :test 'eq))
  (ic-findings (make-hash-table :test 'eq))
  (id-findings (make-hash-table :test 'eq))
  (contributions (make-hash-table :test 'eq))
  (carriers (make-hash-table :test 'equal))
  (referrers (make-hash-table :test 'equal))
  (incoming '())
  (skipped '())
  ;; a rejudge's: the reused-child candidate whose start-tag complaints
  ;; are held, and those complaints
  candidate (held '()))

(defun %xsd-run-note (run complaint document-p)
  "The ON-VIOLATION a partial run gives the frames: COMPLAINT recorded under
   the unit the frames say it falls under. While a rejudge holds a
   CANDIDATE child, a complaint about it or one of its attributes is held
   too (HELD): if the child is reused, its earlier findings stand instead."
  (let* ((ctx (%xsd-run-ctx run)) (unit (vctx-unit ctx)) (candidate (%xsd-run-candidate run)))
    (setf (gethash complaint (%xsd-run-notes run))
          (list unit (eq complaint (first (vctx-pending ctx))) (%xsd-run-subject run) document-p)
          (%xsd-run-subject run) nil)
    (when (and candidate unit
               (or (eq unit candidate)
                   (and (eq (nav:node-type unit) :attribute) (eq (nav:parent-node unit) candidate))))
      (push complaint (%xsd-run-held run)))))

(defun %cm-readings (frame child before)
  "The recovery readings for CHILD, which FRAME's content automaton rejects
   in the state BEFORE: an alist READING → (SCORE STATE TERM TYPE DECL
   ASSUMED), STATE the automaton's state under the reading (TERM TYPE DECL
   as CM-STEP's for the child, NIL under skip) and SCORE how many of the
   element siblings after CHILD it consumes, in order, before its next
   violation. Insert is applicable when an insertion admits CHILD
   (CM-INSERTION); skip always, the state as before CHILD; resynchronise
   when a fresh match of the model (CM-START) admits it, with insertions
   before it if it needs them."
  (let* ((uri (or (nav:namespace-uri child) "")) (local (nav:local-name child))
         (later (loop for c in (rest (member child (nav:child-nodes (vframe-element frame))))
                      when (eq (nav:node-type c) :element)
                        collect (cons (or (nav:namespace-uri c) "") (nav:local-name c))))
         (readings '()))
    (labels ((score (state)
             (let ((s (copy-cm-state state)) (n 0))
               (dolist (name later n)
                 (unless (eq (cm-step s (car name) (cdr name)) :consumed) (return n))
                 (incf n))))
           (insertion (key state)
             (multiple-value-bind (new term type decl assumed) (cm-insertion state uri local)
               (when new (push (list key (score new) new term type decl assumed) readings)))))
      (insertion :insert before)
      (push (list :skip (score before) (copy-cm-state before) nil nil nil '()) readings)
      (let ((fresh (cm-start (vframe-type frame) :vocabularies (cm-state-vocabularies before)
                                                 :partial (cm-state-partial before))))
        (when fresh (insertion :resynchronise fresh)))
      (nreverse readings))))

(defun %xsd-content-failed (run)
  "The ON-CONTENT-FAIL a partial run gives the frames. The complaint is
   pending when an insertion admits the child (CM-INSERTION), else
   violated. The RECOVERY seam (CHOOSE-RECOVERY) picks a reading from
   %CM-READINGS: it is recorded in the parent's unit, the automaton takes
   the reading's state, and the later siblings are judged on. Under insert
   or resynchronise the child is admitted, and assessed, by the term the
   reading matched it with. Under skip it is not assessed: it gets a unit
   holding the finding as its SUBJECT. No reading (the seam answers NIL)
   is the frames' own stop."
  (lambda (ctx frame child before violation)
    (if (null violation)
        (progn (setf (vframe-cm-done frame) t) :fail)
        (let* ((j (%xsd-run-judgement run))
               (unit (unit-state j (vframe-element frame)))
               (readings (%cm-readings frame child before))
               (pending (and (assoc :insert readings) t))
               (reading (choose-recovery j child unit (mapcar (lambda (r) (cons (first r) (second r))) readings)))
               (taken (cdr (assoc reading readings))))
          (when (or (not pending) (eq reading :skip)) (setf (%xsd-run-subject run) child))
          (%complain-content ctx frame violation pending)
          (cond ((null taken) (setf (vframe-cm-done frame) t) :fail)
                (t (destructuring-bind (score state term type decl assumed) taken
                     (declare (ignore score))
                     (note-recovery unit reading child assumed (first (vctx-violations ctx)))
                     (setf (vframe-cm frame) state)
                     (if (eq reading :skip)
                         (progn (%partial-unit run child unit (child-path (vframe-path frame) (nav:local-name child)))
                                (push child (%xsd-run-skipped run))
                                :skip)
                         (values :consumed term type decl)))))))))

(defun %attribute-typed-value (attribute type)
  "ATTRIBUTE's typed value under the attribute use TYPE (a complex type)
   gives it, or NIL when it has none or its value is not valid."
  (let ((use (and (typep type 'xsd-complex-type)
                  (%attribute-use-for (effective-attribute-uses type)
                                      (or (nav:namespace-uri attribute) "") (nav:local-name attribute)))))
    (and use (%typed-value (nav:string-value attribute) (attribute-decl-type (attribute-use-decl use))))))

(defun %typed-value (text type)
  "TEXT's schema actual value under the simple TYPE, or NIL when TEXT is
   not valid against it: the value as written is kept, the typed one is
   only ever a valid value's."
  (and type
       (handler-case (and (validate-value-against-type text type) (schema-actual-value text type))
         (error () nil))))

(defun %partial-note-kid (run element kid)
  "KID, whose unit is new, is one of ELEMENT's child units (KIDS)."
  (when element (push kid (gethash element (%xsd-run-kids run)))))

(defun %partial-unit (run node parent path)
  "NODE's unit in RUN's judgement, made with PARENT (a unit) and PATH when
   it has none, and then noted as one of PARENT's KIDS."
  (let ((j (%xsd-run-judgement run)))
    (or (unit-state j node)
        (progn (%partial-note-kid run (and parent (unit-node parent)) node)
               (judgement-unit j node parent path)))))

(defun %partial-open-unit (run frame parent)
  "FRAME's element's unit, and its attributes', each with its value as
   written and, when valid, typed; how the frame was opened is kept
   (FRAMES), for a rejudge to open it again."
  (let* ((element (vframe-element frame))
         (unit (%partial-unit run element parent (vframe-path frame))))
    (setf (gethash (vframe-path frame) (%xsd-run-paths run)) element
          (gethash element (%xsd-run-frames run))
          (list (vframe-opened frame) (vframe-path frame) (vframe-ic frame) (vframe-decl frame)
                (vframe-kind frame)))
    (dolist (a (nav:attributes element))
      (unless (%exempt-attribute-p (or (nav:namespace-uri a) "") (nav:local-name a))
        (let ((au (%partial-unit run a unit (format nil "~a/@~a" (vframe-path frame) (nav:local-name a)))))
          (setf (unit-value au) (nav:string-value a)
                (unit-typed-value au) (%attribute-typed-value a (vframe-type frame))))))
    unit))

(defun %partial-required-attributes (frame)
  "The completion items for FRAME's required attributes that are absent."
  (let ((type (vframe-type frame)) (element (vframe-element frame)))
    (when (and (eq (vframe-kind frame) :validate) (typep type 'xsd-complex-type))
      (loop for use in (effective-attribute-uses type)
            for q = (attribute-decl-qname (attribute-use-decl use))
            when (and (attribute-use-required-p use)
                      (not (find-if (lambda (a) (and (equal (nav:local-name a) (qname-local q))
                                                     (equal (or (nav:namespace-uri a) "") (or (qname-namespace q) ""))))
                                    (nav:attributes element))))
              collect (list :attribute (or (qname-namespace q) "") (qname-local q))))))

(defun %partial-simple-type (frame)
  "The simple type FRAME's element's text is judged against, or NIL."
  (and (eq (vframe-kind frame) :validate)
       (case (vframe-content frame)
         (:simple (simple-content-validation-type (vframe-type frame)))
         (:simple-type (vframe-type frame)))))

(defun %partial-close (ctx frame unit)
  "Before FRAME's close: its content automaton finished by the run, the
   complaint pending when the model can still be completed (CM-COMPLETION);
   the unit's completion set, its value and typed value."
  (let ((vtype (%partial-simple-type frame)) (element (vframe-element frame)))
    (setf (unit-completion unit) (%partial-required-attributes frame))
    (when (and (vframe-cm frame) (not (vframe-cm-done frame)))
      (multiple-value-bind (items completable) (cm-completion (vframe-cm frame))
        (setf (unit-completion unit) (append (unit-completion unit) items))
        (%frame-finish-automaton ctx frame completable)))
    (when vtype
      (let ((text (nav:string-value element)))
        (setf (unit-value unit) text
              (unit-typed-value unit) (%typed-value text vtype))
        (when (and (%whitespace-string-p text) (null (unit-typed-value unit))
                   (not (validate-value-against-type text vtype)))
          (let ((q (xsd-type-qname vtype)))
            (setf (unit-completion unit)
                  (append (unit-completion unit)
                          (list (list :value (or (and q (qname-namespace q)) "") (and q (qname-local q))))))))))))

(defun %partial-drive (run frame parent)
  "The partial run's tree driver, %DRIVE-TREE's twin: FRAME's element's
   children in document order through the same four frame calls, with the
   unit named before each (VCTX-UNIT) and the unit's state kept."
  (let* ((ctx (%xsd-run-ctx run)) (element (vframe-element frame))
         (unit (%partial-open-unit run frame parent)))
    (unless (eq (vframe-kind frame) :dead)
      (dolist (c (nav:child-nodes element))
        (setf (vctx-unit ctx) element)
        (case (nav:node-type c)
          (:text (%vframe-text ctx frame c))
          (:element (let ((child (%vframe-child ctx frame c)))
                      (when child (%partial-drive run child unit)))))))
    (setf (vctx-unit ctx) element)
    (%partial-close ctx frame unit)
    (%vframe-close ctx frame)
    (%vframe-release ctx frame)))

(defun %idref-record-unit (run record)
  "The unit an IDREF RECORD, (VALUE PATH LABEL) as NOTE-ID-CONSTRAINTS
   keeps it, was noted under: the attribute LABEL names (`@a'), or the
   element at PATH."
  (destructuring-bind (v path label) record
    (declare (ignore v))
    (let ((element (gethash path (%xsd-run-paths run))))
      (if (and element (plusp (length label)) (char= (char label 0) #\@))
          (or (find (subseq label 1) (nav:attributes element) :key #'nav:local-name :test #'equal)
              element)
          element))))

(defun %partial-idrefs (run)
  "Every IDREF the walk recorded, judged as %COMPLAIN-UNRESOLVED-IDREFS
   judges them (%COMPLAIN-UNRESOLVED-IDREF, the one owner of the
   complaint), each under its own unit and pending: the ID it names can
   still be added."
  (let* ((ctx (%xsd-run-ctx run)) (ids (vctx-ids ctx)))
    (when ids
      (dolist (r (reverse (gethash :idrefs ids)))
        (setf (vctx-unit ctx) (%idref-record-unit run r))
        (%complain-unresolved-idref ids r (lambda (control &rest args)
                                            (%vctx-note ctx (apply #'format nil control args) t t)))))))

(defun %ic-complaint-pending-p (complaint)
  "Is COMPLAINT, made by CHECK-IDENTITY-CONSTRAINTS, one that insertion
   discharges: a key's selected element lacking a field, or a keyref no key
   matches yet? Read off the messages IC-KEY-SEQUENCES and
   CHECK-IDENTITY-CONSTRAINTS make. A duplicate, or a field selecting more
   than one node, needs a change and is violated."
  (or (search ": a selected element lacks a field" complaint)
      (search " is no value of the key " complaint)))

(defun %ic-complaint-p (complaint)
  "Was COMPLAINT made by CHECK-IDENTITY-CONSTRAINTS? Read off the four
   messages it and IC-KEY-SEQUENCES make, as %IC-COMPLAINT-PENDING-P reads
   them: REJUDGE re-checks an ancestor's identity constraints without
   re-opening its frame, so it replaces these findings alone."
  (or (search ": a selected element lacks a field" complaint)
      (search ": a field selects more than one node" complaint)
      (and (search " constraint " complaint) (search ": duplicate value " complaint))
      (search " is no value of the key " complaint)))

(defun %xsd-make-finding (run complaint unit-node pending subject document-p)
  "COMPLAINT, about UNIT-NODE, as the FINDING the judgement reports: the
   one owner of a finding's code, unit and disposition, for a run's
   complaints (%XSD-FINDING) and a rejudge's ID findings."
  (let* ((unit (and unit-node (unit-state (%xsd-run-judgement run) unit-node)))
         (path (and unit (princ-to-string (unit-path unit)))))
    (make-finding
     :code (cond (document-p "XTTE1555")
                 ((and (not (%xsd-run-root-found run)) (search ": no top-level declaration for " complaint))
                  "XTTE1512")
                 (t "XTTE1510"))
     :message complaint :path path :node unit-node
     :unit (list (cond (document-p :document) (subject :content)
                       ((and unit-node (eq (nav:node-type unit-node) :attribute)) :attribute)
                       (t :element))
                 path)
     :disposition (if (or pending (%ic-complaint-pending-p complaint)) :pending :violated)
     :subject subject)))

(defun %xsd-finding (run complaint)
  "COMPLAINT, noted by the frames (NOTES), as the FINDING the judgement reports."
  (destructuring-bind (&optional unit-node pending subject document-p)
      (gethash complaint (%xsd-run-notes run))
    (%xsd-make-finding run complaint unit-node pending subject document-p)))

(defun %xsd-store (run finding)
  "FINDING kept where a rejudge can replace it: a document-level one
   (XTTE1555: an ID or IDREF's) under its unit in ID-FINDINGS; else under
   the element whose frame made it, its unit or an attribute's owner, in
   IC-FINDINGS when an identity constraint made it and FRAME-FINDINGS
   otherwise. Kept in the order stored."
  (let ((node (finding-node finding)) (message (finding-message finding)))
    (cond ((equal (finding-code finding) "XTTE1555")
           (let ((cell (or (gethash node (%xsd-run-id-findings run))
                           (setf (gethash node (%xsd-run-id-findings run)) (cons '() '())))))
             (if (id-binding-complaint-p message)
                 (setf (car cell) (append (car cell) (list finding)))
                 (setf (cdr cell) (append (cdr cell) (list finding))))))
          (node
           (let ((owner (if (eq (nav:node-type node) :attribute) (nav:parent-node node) node))
                 (table (if (%ic-complaint-p message) (%xsd-run-ic-findings run) (%xsd-run-frame-findings run))))
             (push finding (gethash owner table)))))))

(defun %xsd-unit-findings (run node)
  "NODE's unit's findings, read off the stores (%XSD-STORE): for an element,
   the content findings its parent's frame made about it (it is their
   SUBJECT), then its own frame's, its identity constraints', and its
   document-level ones; for an attribute, its owner's frame's about it,
   then its document-level ones. Each store's own order is the frames'."
  (let* ((j (%xsd-run-judgement run)) (unit (unit-state j node))
         (attribute-p (eq (nav:node-type node) :attribute))
         (owner (if attribute-p (nav:parent-node node) node))
         (parent (and (not attribute-p) unit (unit-parent unit) (unit-node (unit-parent unit))))
         (ids (gethash node (%xsd-run-id-findings run))))
    (append (and parent
                 (remove-if-not (lambda (f) (eq (finding-subject f) node))
                                (reverse (gethash parent (%xsd-run-frame-findings run)))))
            (remove-if-not (lambda (f) (eq (finding-node f) node))
                           (reverse (gethash owner (%xsd-run-frame-findings run))))
            (and (not attribute-p) (reverse (gethash node (%xsd-run-ic-findings run))))
            (car ids) (cdr ids))))

(defun %xsd-derive (run nodes)
  "Each of NODES that has a unit given its findings (%XSD-UNIT-FINDINGS),
   and each of its recoveries the finding it recovered from (held, until
   now, as that complaint's message: the very string)."
  (let ((j (%xsd-run-judgement run)))
    (dolist (node nodes)
      (let ((unit (unit-state j node)))
        (when unit
          (setf (unit-findings unit) (%xsd-unit-findings run node))
          (dolist (r (unit-recoveries unit))
            (when (stringp (recovery-finding r))
              (setf (recovery-finding r)
                    (find (recovery-finding r) (gethash node (%xsd-run-frame-findings run))
                          :key #'finding-message :test #'eq)))))))))

(defun %xsd-id-table (run)
  "A fresh ID table for RUN's frames, telling RUN of each ID and IDREF noted
   (NOTE-ID-CONSTRAINTS's :ON-NOTE): (NODE VALUE TYPE PATH LABEL UNIT),
   UNIT the one the frames name then, onto INCOMING."
  (let ((ids (make-hash-table :test 'equal)))
    (setf (gethash :on-note ids)
          (lambda (node value type path label)
            ;; what the value puts in the table, not its type's base chain
            ;; (ID-TABLE-VALUES; internal record of 2026-11-23)
            (when (multiple-value-bind (id-values idref-values) (id-table-values value type)
                    (or id-values idref-values))
              (push (list node value type path label (vctx-unit (%xsd-run-ctx run)))
                    (%xsd-run-incoming run)))))
    ids))

(defun %contribution-owner (record)
  (let ((node (first record)))
    (if (eq (nav:node-type node) :attribute) (nav:parent-node node) node)))

(defun %contribution-values (record)
  "(values ID-VALUES REFERENCED-VALUES) of a contribution RECORD: the xs:ID
   values it carries, collapsed as NOTE-ID-CONSTRAINTS compares them, and
   the xs:IDREF values it names — ID-TABLE-VALUES of its value, each by its
   validating type, so a list of ID carries every item (internal record of 2026-11-23; one ID
   value per record until then)."
  (destructuring-bind (node value type &rest more) record
    (declare (ignore node more))
    (id-table-values value type)))

(defun %xsd-commit-contributions (run keep-p)
  "INCOMING's records whose owner element satisfies KEEP-P made RUN's
   (CONTRIBUTIONS, CARRIERS, REFERRERS), in the order noted; INCOMING
   emptied. Returns the ID values they carry or name."
  (let ((touched '()))
    (dolist (record (reverse (%xsd-run-incoming run)))
      (let ((owner (%contribution-owner record)))
        ;; a node noted twice is one contribution (NOTE-ID-CONSTRAINTS: "a
        ;; repeat of the SAME node is not a second id")
        (when (and (funcall keep-p owner)
                   (not (find (first record) (gethash owner (%xsd-run-contributions run)) :key #'first)))
          (setf (gethash owner (%xsd-run-contributions run))
                (append (gethash owner (%xsd-run-contributions run)) (list record)))
          (multiple-value-bind (ids names) (%contribution-values record)
            (dolist (id ids) (push record (gethash id (%xsd-run-carriers run))) (push id touched))
            (dolist (v names) (push record (gethash v (%xsd-run-referrers run))) (push v touched))))))
    (setf (%xsd-run-incoming run) '())
    touched))

(defun %xsd-retract-contributions (run owner)
  "OWNER's contributions taken out of RUN's tables: returns the ID values
   they carried or named."
  (let ((touched '()))
    (dolist (record (gethash owner (%xsd-run-contributions run)))
      (multiple-value-bind (ids names) (%contribution-values record)
        (dolist (id ids)
          (setf (gethash id (%xsd-run-carriers run)) (remove record (gethash id (%xsd-run-carriers run))))
          (push id touched))
        (dolist (v names)
          (setf (gethash v (%xsd-run-referrers run)) (remove record (gethash v (%xsd-run-referrers run))))
          (push v touched))))
    (remhash owner (%xsd-run-contributions run))
    touched))

(defun %xsd-partial-validate (node vocabularies mode type recovery)
  "The XSD half of PARTIAL-VALIDATE: the frames over NODE, driven by
   %PARTIAL-DRIVE through %VALIDATE-NODE (the one owner of the roots), the
   IDREFs judged per record, then the complaints made findings in the
   whole-document validator's order (violations, then document
   violations). Each finding is also stored by the element that made it
   (%XSD-STORE) and each unit's findings read off those stores
   (%XSD-DERIVE), as a rejudge reads them."
  (let* (;; handed over: a keyref still pending is judged now (internal record of 2026-11-14)
         (vocabularies (judge-handed-over-keyrefs (vocabulary-import-closure vocabularies)))
         (j (make-judgement :kind :xsd :schema vocabularies :node node :mode mode :type type
                            :recovery recovery))
         (run (%make-xsd-run :judgement j))
         (ids (and (assessment-id-table node) (%xsd-id-table run)))
         (ctx (%make-validation-context vocabularies mode nil nil nil ids (nav:current-safety))))
    (setf (%xsd-run-ctx run) ctx (%xsd-run-ids-p run) (and ids t)
          (vctx-partial-run ctx) run
          (vctx-on-violation ctx) (lambda (complaint document-p) (%xsd-run-note run complaint document-p))
          (vctx-on-content-fail ctx) (%xsd-content-failed run)
          (judgement-data j) run)
    (%validate-node ctx node type (lambda (ctx frame) (declare (ignore ctx)) (%partial-drive run frame nil)))
    (%partial-idrefs run)
    (setf (%xsd-run-root-found run) (vctx-root-found-p ctx)
          (%xsd-run-ic-tables run) (vctx-ic-tables ctx)
          (%xsd-run-skipped run) '())
    (%xsd-commit-contributions run (constantly t))
    (let ((findings (mapcar (lambda (c) (%xsd-finding run c))
                            (append (reverse (vctx-violations ctx))
                                    (reverse (vctx-document-violations ctx))))))
      (dolist (f findings) (%xsd-store run f))
      (setf (judgement-findings j) findings)
      (%xsd-derive run (loop for n being the hash-keys of (judgement-units j) collect n))
      j)))

;;; ------------------------------------------------------------------
;;; The entry
;;; ------------------------------------------------------------------

(defun partial-validate (node schema &key (mode :strict) type recovery)
  "NODE (a document, or an element: a fragment checked \"valid so far\")
   partially validated against SCHEMA, a list of XSD-VOCABULARY or a
   DOM:DTD-MODEL: a JUDGEMENT. Each unit has a verdict, :VALID, :PENDING
   (insertion alone would complete it) or :VIOLATED (UNIT-VERDICT,
   SUBTREE-VERDICT, JUDGEMENT-VERDICT), and a UNIT-STATE holding its place:
   where it is, its completion set, its findings and the recoveries taken.
   MODE and TYPE are VALIDATE-INSTANCE's. RECOVERY is the seam that chooses
   how to go on past a content-model violation (P3): a function of a
   RECOVERY-CHOICE returning :SKIP, :INSERT, :RESYNCHRONISE, or NIL to stop
   there as the tree validator does; NIL (the default) is
   RECOVERY-KEEPING-MOST-SIBLINGS (CHOOSE-RECOVERY). The API is
   docs/backlog/form-partial-validation.xhtml's."
  (if (typep schema 'nav:dtd-model)
      (nav:dtd-partial-validate node schema :recovery recovery)
      (%xsd-partial-validate node schema mode type recovery)))

(defun judgement-ids (judgement)
  "Each node that carries xs:ID values in an XSD JUDGEMENT of a document, as
   (NODE VALUE …): the validator's own reading of the types, through a
   derived type, a list or a union too (ID-TABLE-VALUES). An editor that must
   keep the values unique asks here (XForms 1.1 §10.3)."
  (loop for records being the hash-values of (%xsd-run-contributions (judgement-data judgement))
        append (loop for record in records
                     for ids = (%contribution-values record)
                     when ids collect (cons (first record) ids))))
