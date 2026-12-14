;;;; content-automaton.lisp — the XSD content model as an explicit automaton
;;;; (streamed validation step X, SVX1; Cloud2, 2026-10-19).
;;;;
;;;; WHAT IT REPLACES. Until step X, VALIDATE-INSTANCE matched an element's
;;;; children by recursive descent over the particle tree: a closed-over
;;;; child index and the Lisp call stack were the matcher's state, the
;;;; first-sets were recomputed on every lookahead, xs:all counted in a
;;;; per-call hash table, and a child was validated INSIDE its parent's
;;;; match. Nothing about that could be suspended between two children, so
;;;; no event-driven (streamed) validator could use it
;;;; (docs/backlog/streamed-validation.xhtml section 2 Layer V, section 5 step X).
;;;;
;;;; WHAT IT IS. Each complex type's content model is compiled ONCE
;;;; (CM-PROGRAM, cached per type): every particle's nullability and its
;;;; first-set — the element declarations and wildcards a child must match
;;;; to start it — are tables, never recomputed. A match is a CM-STATE: the
;;;; stack of open particles with their occurrence COUNTERS (a particle's
;;;; minOccurs/maxOccurs are counted, never unrolled), each sequence's
;;;; position, each xs:all's counts vector. It is data, so it suspends
;;;; between children and resumes on the next one:
;;;;
;;;;   (cm-start TYPE ...)          → STATE
;;;;   (cm-step STATE URI LOCAL)    → :CONSUMED and the term the child matched
;;;;                                   (an element declaration, possibly a
;;;;                                   substitution-group member, or a
;;;;                                   wildcard), or :FAIL and the violation
;;;;   (cm-finish STATE)            → T, or NIL and the violation
;;;;   (cm-accepting-p STATE)       → CM-FINISH asked of a copy
;;;;
;;;; THE DECISIONS ARE THE OLD MATCHER'S. The state machine takes exactly the
;;;; decisions the recursive matcher took, in the same order — first-set
;;;; dispatch on the next child (XSD's Unique Particle Attribution makes it
;;;; deterministic), innermost repetition first, the same nullable-group
;;;; rule for minOccurs, the same :PARTIAL openness — and fails with the same
;;;; message at the same child. That is what keeps VALIDATE-INSTANCE's
;;;; results unchanged; VALIDATE-INSTANCE-REFERENCE, the old walk kept
;;;; verbatim, is the oracle that checks it. It is a counted PARTICLE
;;;; automaton rather than a position (Glushkov) one: the positions' follow
;;;; relation is read off the particle stack instead of being tabulated per
;;;; position — the design note records why (the note's section 2, Layer V).
;;;;
;;;; ELEMENT DECLARATIONS CONSISTENT (cos-element-consistent) is a property
;;;; of the schema, not of an instance; the old matcher never asked it.
;;;; Compilation records the conflicts it finds (CM-PROGRAM-EDC-CONFLICTS)
;;;; and changes no verdict.

(in-package #:cl-xml-vocabularies/xsd)

;;; ------------------------------------------------------------------
;;; Name tests: the element-declaration and wildcard terms
;;; ------------------------------------------------------------------

(defun cm-find-declaration (uri local vocabularies)
  "The top-level element declaration Q{URI}LOCAL among VOCABULARIES, and
   the vocabulary holding it — the validator's declaration lookup."
  (loop for vocab in vocabularies
        when (equal (xsd-vocabulary-uri vocab) (or uri ""))
          do (let ((decl (find-element (xsd-vocabulary-registry vocab)
                                       (make-qname (or uri "") local))))
               (when decl (return (values decl vocab))))))

(defun cm-name-matches-declaration (child-uri child-local decl vocabularies &optional index)
  "Does the child Q{CHILD-URI}CHILD-LOCAL satisfy DECL's slot — directly,
   or as a member of the substitution group a TOP-LEVEL DECL heads (XSD 1.1
   Part 1 §3.3.2.2: a local declaration has no {substitution group
   affiliations})? (values match-p effective-type effective-decl): a member
   is validated against its OWN declaration. INDEX: VOCABULARIES'
   substitution-group index when the caller has it (%CM-SUBST-INDEX)."
  (let ((q (element-decl-qname decl)))
    (cond
      ((and (equal (qname-local q) child-local)
            (equal (or (qname-namespace q) "") child-uri))
       (values t (element-decl-type decl) decl))
      ((and (eq (element-decl-scope decl) :global)
            (element-in-substitution-group-p vocabularies child-uri child-local
                                             (qname-namespace q) (qname-local q) index))
       (let ((member (cm-find-declaration child-uri child-local vocabularies)))
         (if member
             (values t (element-decl-type member) member)
             (values nil nil nil))))
      (t (values nil nil nil)))))

(defun cm-wildcard-admits-p (w child-uri target-ns)
  "XSD's Wildcard allows Namespace Name, over the {namespace constraint}
   as this schema model spells it (##any, ##other, ##targetNamespace,
   ##local, or a list)."
  (let ((constraint (wildcard-namespace w)))
    (cond
      ((equal constraint "##any") t)
      ((equal constraint "##other")
       (and (plusp (length child-uri)) (not (equal child-uri target-ns))))
      ((equal constraint "##targetNamespace") (equal child-uri target-ns))
      ((equal constraint "##local") (equal child-uri ""))
      (t (loop for token in (split-whitespace constraint)
               thereis (cond ((equal token "##targetNamespace") (equal child-uri target-ns))
                             ((equal token "##local") (equal child-uri ""))
                             (t (equal token child-uri))))))))

;;; ------------------------------------------------------------------
;;; Compilation: nullability and first-sets, once per type
;;; ------------------------------------------------------------------

(defstruct (cm-program (:constructor %make-cm-program))
  "A complex type's compiled content model. The technique, its prior art
   and its measurement: spec:doc-validation#particle-automaton (implements) “A content model is an automaton that can stop and go on”."
  (model nil)
  (target-ns "" :type string)
  ;; particle → T/NIL, and particle → its first-set (a list of element
  ;; declarations and wildcards, in particle order)
  (nullable (make-hash-table :test 'eq) :type hash-table)
  (first (make-hash-table :test 'eq) :type hash-table)
  ;; xs:all group → its particles as a vector (the counts are indexed by it)
  (all-members (make-hash-table :test 'eq) :type hash-table)
  ;; (qname type-a type-b) for each element name the model gives two types
  (edc-conflicts '() :type list))

(defun %cm-nullable-term-p (program term)
  (typecase term
    (xsd-model-group
     (ecase (model-group-compositor term)
       ((:sequence :all)
        (every (lambda (p) (cm-nullable-particle-p program p)) (model-group-particles term)))
       (:choice
        (some (lambda (p) (cm-nullable-particle-p program p)) (model-group-particles term)))))
    (t nil)))

(defun cm-nullable-particle-p (program p)
  "XSD 1.1 Part 1 §3.9.6.3, Particle Emptiable: minOccurs 0, or a term that
   matches the empty sequence — tabulated per particle."
  (multiple-value-bind (v found) (gethash p (cm-program-nullable program))
    (if found
        v
        (setf (gethash p (cm-program-nullable program))
              (or (zerop (particle-min-occurs p))
                  (%cm-nullable-term-p program (particle-term p)))))))

(defun %cm-first-of-term (program term)
  (typecase term
    ((or xsd-element-decl xsd-wildcard) (list term))
    (xsd-model-group
     (ecase (model-group-compositor term)
       ;; a sequence starts with its first particle, or with a later one
       ;; when every particle before it is emptiable
       (:sequence
        (loop for q in (model-group-particles term)
              append (cm-first program q)
              while (cm-nullable-particle-p program q)))
       ((:choice :all)
        (loop for q in (model-group-particles term) append (cm-first program q)))))
    (t '())))

(defun cm-first (program p)
  "The terms a child must match to start particle P, in particle order."
  (multiple-value-bind (v found) (gethash p (cm-program-first program))
    (if found
        v
        (setf (gethash p (cm-program-first program))
              (%cm-first-of-term program (particle-term p))))))

(defun %cm-compile-walk (program p seen)
  "Tabulate P's subtree, and note ELEMENT DECLARATIONS CONSISTENT conflicts
   (SEEN: element qname key → its type) — XSD 1.1 Part 1 §3.8.6.3, PARTLY
   (2026-10-19, SX6): two declarations of one expanded name reached through
   these particles, directly or indirectly, whose type objects are not EQ.
   Not the implicit case (a substitution-group member's type), nor type
   tables, nor the wildcard clause; read by nothing — the constraint is a
   schema's, to be refused when the schema loads (the design note, Layer V)."
  (cm-nullable-particle-p program p)
  (cm-first program p)
  (let ((term (particle-term p)))
    (typecase term
      (xsd-model-group
       (when (eq (model-group-compositor term) :all)
         (setf (gethash term (cm-program-all-members program))
               (coerce (model-group-particles term) 'simple-vector)))
       (dolist (q (model-group-particles term)) (%cm-compile-walk program q seen)))
      (xsd-element-decl
       (let* ((q (element-decl-qname term))
              (key (cons (or (qname-namespace q) "") (qname-local q)))
              (prior (gethash key seen)))
         (cond ((null prior) (setf (gethash key seen) (element-decl-type term)))
               ((not (eq prior (element-decl-type term)))
                (push (list q prior (element-decl-type term))
                      (cm-program-edc-conflicts program)))))))))

(defun compile-content-model (type)
  "TYPE's CM-PROGRAM, compiled once and cached per type: a type's
   EFFECTIVE-CONTENT-MODEL is fixed when its schema is, so the table is
   keyed by the type object (weakly — a recompiled schema's types are new
   objects)."
  (let ((cache (load-time-value (host:make-hash-table* :test 'eq :weakness :key :synchronized t))))
    (or (gethash type cache)
        (setf (gethash type cache)
              (let* ((model (effective-content-model type))
                     (program (%make-cm-program
                               :model model
                               :target-ns (or (qname-namespace (xsd-type-qname type)) ""))))
                (when model (%cm-compile-walk program model (make-hash-table :test 'equal)))
                program)))))

;;; ------------------------------------------------------------------
;;; The state: open particles, their counters, and where each group is
;;; ------------------------------------------------------------------

;;; A frame of the particle stack. KIND is one of
;;;   :PARTICLE  a particle being repeated: COUNT occurrences so far;
;;;              BEFORE, the children consumed when the current one began
;;;   :SEQUENCE  a sequence group at particle INDEX
;;;   :CHOICE    a choice group (its chosen branch is the frame above it)
;;;   :ALL       an xs:all group: COUNTS per member, CURRENT the member open
;;;   :FAIL      a term of no known kind, which matches nothing
;;; An element declaration or wildcard takes no frame: it is consumed where
;;; the particle or xs:all that reaches it decides to.
(defstruct (cm-frame (:copier %copy-cm-frame))
  (kind :particle :type keyword)
  (node nil)
  (count 0 :type fixnum)
  (before 0 :type fixnum)
  (index 0 :type fixnum)
  (counts nil :type (or null simple-vector))
  (current 0 :type fixnum))

(defstruct (cm-state (:constructor %make-cm-state) (:copier nil))
  "A content-model match in progress (CM-START)."
  (program nil :type cm-program)
  (vocabularies '() :type list)
  (partial nil)
  ;; the stack, its frames reused depth by depth: FRAMES[0..DEPTH) are open,
  ;; the innermost last. SIGNAL is what the innermost is resumed with —
  ;; :ENTER, or :CHILD-OK when what it opened has ended
  (frames (make-array 8 :initial-element nil) :type simple-vector)
  (depth 0 :type fixnum)
  (signal :enter :type keyword)
  (consumed 0 :type fixnum)
  ;; the child being decided on: NEXT-LOCAL NIL past the last child
  (next-uri "" :type string)
  (next-local nil)
  ;; :MATCHING, :DONE (the top particle ended) or :FAILED
  (status :matching :type keyword)
  ;; the substitution-group index of VOCABULARIES, asked once per match
  ;; and kept while the list and the vocabulary scope it was asked under
  ;; are the same (%CM-SUBST-INDEX; internal record of 2026-12-01)
  (subst-index nil)
  (subst-vocabularies :unasked)
  (subst-scope nil))

(defun %cm-push (state kind node)
  "Open a frame of KIND for NODE, reusing the frame object at that depth."
  (let ((depth (cm-state-depth state)) (frames (cm-state-frames state)))
    (when (= depth (length frames))
      (setf frames (replace (make-array (* 2 depth) :initial-element nil) frames)
            (cm-state-frames state) frames))
    (let ((f (or (svref frames depth) (setf (svref frames depth) (make-cm-frame)))))
      (setf (cm-frame-kind f) kind (cm-frame-node f) node (cm-frame-count f) 0
            (cm-frame-before f) 0 (cm-frame-index f) 0 (cm-frame-counts f) nil
            (cm-frame-current f) 0))
    (setf (cm-state-depth state) (1+ depth)
          (cm-state-signal state) :enter)))

(defun cm-start (type &key vocabularies partial reuse)
  "A fresh match of TYPE's content model, or NIL when TYPE has none.
   PARTIAL: the children may stop short (VALIDATE-INSTANCE's :PARTIAL).
   REUSE: a finished CM-STATE to reset and return instead of a new one."
  (let ((program (compile-content-model type)))
    (when (cm-program-model program)
      (let ((state (or reuse (%make-cm-state :program program))))
        (setf (cm-state-program state) program (cm-state-vocabularies state) vocabularies
              (cm-state-partial state) partial (cm-state-depth state) 0
              (cm-state-consumed state) 0 (cm-state-status state) :matching
              (cm-state-next-uri state) "" (cm-state-next-local state) nil)
        (%cm-push state :particle (cm-program-model program))
        state))))

(defun copy-cm-state (state)
  "An independent copy of STATE, to ask a question of without moving it."
  (let ((copy (copy-structure state))
        (frames (make-array (length (cm-state-frames state)) :initial-element nil)))
    (dotimes (k (cm-state-depth state))
      (let ((g (%copy-cm-frame (svref (cm-state-frames state) k))))
        (when (cm-frame-counts g) (setf (cm-frame-counts g) (copy-seq (cm-frame-counts g))))
        (setf (svref frames k) g)))
    (setf (cm-state-frames copy) frames)
    copy))

(defun %cm-subst-index (state)
  "STATE's vocabularies' substitution-group index (SUBST-GROUP-INDEX), asked
   once and kept on STATE while its list and the vocabulary scope are those it
   was asked under — not once per missed alternative of a choice, each time
   through the index cache's weak table and its lock (internal record of 2026-12-01; internal record of 2026-11-30 F2:
   with the keys FORMAT made, two-thirds of iTunes's validation)."
  (let ((vocabularies (cm-state-vocabularies state)))
    (if (and (eq (cm-state-subst-vocabularies state) vocabularies)
             (eq (cm-state-subst-scope state) *vocabulary-scope*))
        (cm-state-subst-index state)
        (setf (cm-state-subst-vocabularies state) vocabularies
              (cm-state-subst-scope state) *vocabulary-scope*
              (cm-state-subst-index state) (subst-group-index vocabularies)))))

;;; ------------------------------------------------------------------
;;; Running the machine up to the next consumption
;;; ------------------------------------------------------------------

(defun %cm-term-admits (state term)
  "Does the next child match the element declaration or wildcard TERM?
   (values match-p type decl)."
  (let ((local (cm-state-next-local state)) (uri (cm-state-next-uri state)))
    (cond ((null local) (values nil nil nil))
          ((typep term 'xsd-wildcard)
           (values (cm-wildcard-admits-p term uri (cm-program-target-ns (cm-state-program state))) nil nil))
          (t (cm-name-matches-declaration uri local term (cm-state-vocabularies state)
                                          (%cm-subst-index state))))))

(defun %cm-starts-p (state p)
  "Can the next child start particle P — match a term of its first-set?"
  (and (cm-state-next-local state)
       (loop for term in (cm-first (cm-state-program state) p)
             thereis (values (%cm-term-admits state term)))))

(defun %cm-open-ended-p (state)
  "CONTENT-OPEN-ENDED-P: a PARTIAL match whose children have run out."
  (and (cm-state-partial state) (null (cm-state-next-local state))))

(defun %cm-terminal-p (term) (typep term '(or xsd-element-decl xsd-wildcard)))

(defun %cm-describe-term (term)
  (typecase term
    (xsd-element-decl (qname-local (element-decl-qname term)))
    (xsd-model-group (format nil "~(~a~) group" (model-group-compositor term)))
    (xsd-wildcard "xs:any")
    (t "content")))

(defun %cm-push-group (state term)
  "Open TERM, a particle's group (or unknown) term, for matching."
  (if (typep term 'xsd-model-group)
      (%cm-push state (ecase (model-group-compositor term)
                        (:sequence :sequence) (:choice :choice) (:all :all))
                term)
      ;; an unknown term matches nothing: the old matcher's MATCH-TERM NIL
      (%cm-push state :fail term)))

(defun %cm-consume (state term type decl)
  "The next child is consumed by TERM: the innermost frame is resumed with
   :CHILD-OK at the next step."
  (incf (cm-state-consumed state))
  (setf (cm-state-signal state) :child-ok)
  (values :consumed term type decl))

(defun %cm-pop (state)
  "The innermost frame ended, satisfied: resume its parent."
  (decf (cm-state-depth state))
  (setf (cm-state-signal state) :child-ok))

(defun %cm-fail (state control &rest args)
  "The match fails; CONTROL NIL is a failure the old matcher stopped at
   without a message (a term of no known kind)."
  (setf (cm-state-status state) :failed)
  (values :fail (and control (cons control args))))

(defun %cm-particle-end (state frame)
  "A particle can take no more occurrences: enough of them, or a violation.
   XSD 1.1 Part 1 §3.9.4.3 case 3 — an EMPTY sub-sequence is valid for an
   emptiable group, so a nullable term satisfies any minOccurs."
  (let ((p (cm-frame-node frame)))
    (if (and (< (cm-frame-count frame) (particle-min-occurs p))
             (not (%cm-nullable-term-p (cm-state-program state) (particle-term p)))
             (not (%cm-open-ended-p state)))
        (%cm-fail state "expected at least ~a occurrence~:p of ~a, got ~a"
                  (particle-min-occurs p) (%cm-describe-term (particle-term p))
                  (cm-frame-count frame))
        (progn (%cm-pop state) nil))))

(defun %cm-run-particle (state frame)
  (let* ((p (cm-frame-node frame)) (max (particle-max-occurs p)) (term (particle-term p)))
    (when (eq (cm-state-signal state) :child-ok)
      (incf (cm-frame-count frame))
      ;; an occurrence that consumed nothing cannot repeat (the old
      ;; matcher's guard against an unbounded empty loop)
      (when (= (cm-frame-before frame) (cm-state-consumed state))
        (return-from %cm-run-particle (%cm-particle-end state frame))))
    (setf (cm-state-signal state) :enter)
    (if (or (eq max :unbounded) (< (cm-frame-count frame) max))
        (if (%cm-terminal-p term)
            ;; its first-set is the term itself: one name test decides
            (multiple-value-bind (ok type decl) (%cm-term-admits state term)
              (if ok
                  (progn (setf (cm-frame-before frame) (cm-state-consumed state))
                         (%cm-consume state term type decl))
                  (%cm-particle-end state frame)))
            (if (%cm-starts-p state p)
                (progn (setf (cm-frame-before frame) (cm-state-consumed state))
                       (%cm-push-group state term)
                       nil)
                (%cm-particle-end state frame)))
        (%cm-particle-end state frame))))

(defun %cm-run-sequence (state frame)
  (when (eq (cm-state-signal state) :child-ok) (incf (cm-frame-index frame)))
  (let ((particles (model-group-particles (cm-frame-node frame))))
    (if (< (cm-frame-index frame) (length particles))
        (%cm-push state :particle (nth (cm-frame-index frame) particles))
        (%cm-pop state))
    nil))

(defun %cm-run-choice (state frame)
  "The first branch the next child can start; else an emptiable branch (or
   a PARTIAL match's end) satisfies the choice; else a violation."
  (when (eq (cm-state-signal state) :child-ok)
    ;; the chosen branch ended: so did the choice
    (return-from %cm-run-choice (progn (%cm-pop state) nil)))
  (let* ((group (cm-frame-node frame))
         (branch (loop for q in (model-group-particles group)
                       when (%cm-starts-p state q) return q)))
    (cond
      (branch (%cm-push state :particle branch) nil)
      ((or (%cm-open-ended-p state)
           (loop for q in (model-group-particles group)
                 thereis (cm-nullable-particle-p (cm-state-program state) q)))
       (%cm-pop state) nil)
      (t (%cm-fail state "element ~a does not match any branch of the choice"
                   (cm-state-next-local state))))))

(defun %cm-all-end (state frame members)
  "xs:all can take no more members: each one's minOccurs, or a violation."
  (loop for q across members for k from 0
        when (and (< (svref (cm-frame-counts frame) k) (particle-min-occurs q))
                  (not (cm-nullable-particle-p (cm-state-program state) q))
                  (not (%cm-open-ended-p state)))
          do (return-from %cm-all-end
               (%cm-fail state "expected at least ~a occurrence~:p of ~a, got ~a"
                         (particle-min-occurs q) (%cm-describe-term (particle-term q))
                         (svref (cm-frame-counts frame) k))))
  (%cm-pop state)
  nil)

(defun %cm-run-all (state frame)
  "xs:all, order-free: the first member with room the next child can start
   — its TERM matched directly, as the old matcher did (not its particle)."
  (let ((members (gethash (cm-frame-node frame) (cm-program-all-members (cm-state-program state)))))
    (unless (cm-frame-counts frame)
      (setf (cm-frame-counts frame) (make-array (length members) :initial-element 0)))
    (when (eq (cm-state-signal state) :child-ok)
      (incf (svref (cm-frame-counts frame) (cm-frame-current frame))))
    (setf (cm-state-signal state) :enter)
    (let ((k (loop for q across members for k from 0
                   when (let ((max (particle-max-occurs q)))
                          (and (or (eq max :unbounded) (< (svref (cm-frame-counts frame) k) max))
                               (%cm-starts-p state q)))
                     return k)))
      (cond ((null k) (%cm-all-end state frame members))
            (t (setf (cm-frame-current frame) k)
               (let ((term (particle-term (svref members k))))
                 (if (%cm-terminal-p term)
                     (multiple-value-bind (ok type decl) (%cm-term-admits state term)
                       (declare (ignore ok))
                       (%cm-consume state term type decl))
                     (progn (%cm-push-group state term) nil))))))))

(defun %cm-run (state)
  "Run STATE on its next child (NEXT-LOCAL NIL: past the last) until it
   consumes it, fails, or its top particle ends. NIL when the top ended,
   else the values of the consumption or the failure."
  (loop
    (when (zerop (cm-state-depth state))
      (setf (cm-state-status state) :done)
      (return nil))
    (let ((frame (svref (cm-state-frames state) (1- (cm-state-depth state)))))
      (multiple-value-bind (outcome detail type decl)
          (ecase (cm-frame-kind frame)
            (:particle (%cm-run-particle state frame))
            (:sequence (%cm-run-sequence state frame))
            (:choice (%cm-run-choice state frame))
            (:all (%cm-run-all state frame))
            (:fail (%cm-fail state nil)))
        (when outcome (return (values outcome detail type decl)))))))

(defun cm-step (state uri local)
  "Feed the next child Q{URI}LOCAL to STATE. (values :CONSUMED TERM TYPE
   DECL) — TERM the element declaration or wildcard it matched, TYPE and
   DECL its governing type and declaration when TERM is a declaration (a
   substitution-group member's own) — or (values :FAIL VIOLATION), the
   violation (CONTROL . ARGS) without its path: the child is not admitted,
   either where the model stands or after it is complete."
  (setf (cm-state-next-uri state) uri (cm-state-next-local state) local)
  (multiple-value-bind (outcome detail type decl) (%cm-run state)
    (if outcome
        (values outcome detail type decl)
        ;; the model is complete and a child remains
        (%cm-fail state "element ~a is not permitted by the content model" local))))

(defun cm-finish (state)
  "No child follows: T when the model is satisfied, else (values NIL
   VIOLATION)."
  (setf (cm-state-next-uri state) "" (cm-state-next-local state) nil)
  (multiple-value-bind (outcome detail) (%cm-run state)
    (if (eq outcome :fail) (values nil detail) t)))

(defun cm-accepting-p (state)
  "Would the content end validly here? Asked of a copy: STATE is unmoved."
  (values (cm-finish (copy-cm-state state))))
