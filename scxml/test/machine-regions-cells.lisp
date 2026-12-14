;;;; scxml/test/machine-regions-cells.lisp — internal record of 2026-12-02: the handover's §9 Q3
;;;; (David's "Reference-Driven State Machines for Loom", 2026-11-28),
;;;; decision of 2026-11-29. One object with lifecycle, review and ownership, built two
;;;; ways on internal record of 2026-11-29's machine layer and driven through one script:
;;;;
;;;;   (A) ONE machine, `application', a <parallel> of three regions;
;;;;   (B) THREE machines, `lifecycle', `review' and `ownership', on one object.
;;;;
;;;; THE FIXTURE. An application form (name, email, reviewer, decision, owner)
;;;; on the XForms-instance data model. The three charts hold the same states
;;;; in both shapes: lifecycle (open holding editing and ready; submitted; the
;;;; final closed; withdrawn), review (unassigned, reviewing, the final
;;;; approved, rejected) and ownership (unowned, owned, the final released).
;;;; In A, PUT's write and GET sit on the parallel; in B GET sits on each
;;;; machine's root state and PUT's write in lifecycle alone, review and
;;;; ownership learning of a write through the form's own
;;;; xforms-value-changed (form-instance.lisp). REGIONS-RUN drives a runtime
;;;; of either shape through the same script, its steps named alike, so a
;;;; cell reads the two shapes at the same step and never at a number
;;;; written here.
;;;;
;;;; THE EXPORT: for each shape, every log prefix and every machine instance
;;;; then existing, one row of a fresh fold, with the joint error beside the
;;;; per-reference one and the deployment gate's verdicts on four
;;;; candidates (both readings of internal record of 2026-11-29 F3 for one of them).

(in-package #:cl-xml-vocabularies-scxml/test)

(defparameter +regions-form+
  "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms'><h:head><xf:model id='m'><xf:instance><application><name/><email/><reviewer/><decision/><owner/></application></xf:instance></xf:model></h:head><h:body/></h:html>"
  "The application form of internal record of 2026-12-02: every field empty.")

(defun regions-chart (shape machine &key (reviewing "reviewing") (approve t) withdraw-after-submit)
  "The SCXML definition of MACHINE in SHAPE: for :A the one machine
   `application' (MACHINE ignored), a <parallel> of the three regions; for
   :B the chart of MACHINE alone, its root state the region's. REVIEWING
   names review's middle state (\"assessing\" in review's version 2),
   APPROVE NIL leaves out its route to approved, WITHDRAW-AFTER-SUBMIT adds
   a DELETE from submitted (the lifecycle-only candidate)."
  (let* ((write "<transition event='PUT'><assign location=\"*[local-name() = string($_event/data/data[@id = 'field'])]\" expr=\"string($_event/data/data[@id = 'value'])\"/></transition>")
         (lifecycle (concatenate
                     'string
                     "<state id='open' initial='editing'><transition event='DELETE' target='withdrawn'/>"
                     "<state id='editing'><transition cond=\"normalize-space(name) != '' and normalize-space(email) != ''\" target='ready'/></state>"
                     "<state id='ready'><transition cond=\"normalize-space(name) = '' or normalize-space(email) = ''\" target='editing'/><transition event='POST' target='submitted'/></state></state>"
                     "<state id='submitted'>"
                     (if withdraw-after-submit "<transition event='DELETE' target='withdrawn'/>" "")
                     "<transition cond=\"decision = 'approve'\" target='closed'/></state>"
                     "<final id='closed'/><state id='withdrawn'/>"))
         (review (concatenate
                  'string
                  "<state id='unassigned'><transition cond=\"normalize-space(reviewer) != ''\" target='" reviewing "'/></state>"
                  "<state id='" reviewing "'>"
                  (if approve "<transition cond=\"decision = 'approve'\" target='approved'/>" "")
                  "<transition cond=\"decision = 'reject'\" target='rejected'/></state>"
                  "<final id='approved'/><state id='rejected'/>"))
         (ownership "<state id='unowned'><transition cond=\"normalize-space(owner) != ''\" target='owned'/></state><state id='owned'><transition event='MOVE' target='released'/></state><final id='released'/>")
         (head "<scxml xmlns='http://www.w3.org/2005/07/scxml' version='1.0' datamodel='xforms-instance' initial='"))
    (if (eq shape :a)
        (concatenate 'string head "application'><parallel id='application'><transition event='GET'/>" write
                     "<state id='lifecycle' initial='open'>" lifecycle "</state>"
                     "<state id='review' initial='unassigned'>" review "</state>"
                     "<state id='ownership' initial='unowned'>" ownership "</state></parallel></scxml>")
        (concatenate 'string head machine "'><state id='" machine "' initial='"
                     (cond ((string= machine "lifecycle") "open")
                           ((string= machine "review") "unassigned")
                           (t "unowned"))
                     "'><transition event='GET'/>"
                     (cond ((string= machine "lifecycle") (concatenate 'string write lifecycle))
                           ((string= machine "review") review)
                           (t ownership))
                     "</state></scxml>"))))

(defun regions-contract (machine version)
  "MACHINE's contract at VERSION: the configurations a parent may set (in A
   every region's, in B the machine's own) and an exposes of the atomic
   states and the errors."
  (format nil "<m:contract xmlns:m='urn:loom:machine' machine='~a' version='~d'><m:definition href='/definitions/~a.v~d.scxml'/><m:accepts>~{<m:config id='~a'/>~}</m:accepts><m:exposes select=\"map{'stage': $c?active, 'error': $e}\"/></m:contract>"
          machine version machine version
          (cond ((string= machine "application") '("submitted" "closed" "approved" "owned" "released"))
                ((string= machine "lifecycle") '("submitted" "closed"))
                ((string= machine "review") '("approved"))
                (t '("owned" "released")))))

(defun regions-machines (shape)
  "SHAPE's machines, in the order they are deployed and posted on an object."
  (if (eq shape :a) '("application") '("lifecycle" "review" "ownership")))

(defun regions-machine-of (shape region)
  "The machine that holds REGION in SHAPE."
  (if (eq shape :a) "application" region))

(defun regions-run (shape)
  "Drive one machine runtime of SHAPE (:A or :B) through internal record of 2026-12-02's script.
   (values RUNTIME STEPS), STEPS ((NAME STATUS DETAIL LENGTH) …) as
   FIXTURE-RUN's, named alike in both shapes; a step that takes several
   entries in B (a deployment of every machine, an object with three
   machines) answers its first refusal, else its last acceptance."
  (let ((runtime (make-machine-runtime))
        (steps '()))
    (labels ((run-step (name thunk)
               (push (handler-case (multiple-value-bind (status detail) (funcall thunk)
                                     (list name status detail (log-length (runtime-log runtime))))
                       (error (e) (list name :error (princ-to-string e) nil)))
                     steps))
             (all (thunks)
               (lambda ()
                 (let ((last '()))
                   (dolist (thunk thunks (values-list last))
                     (let ((answer (multiple-value-list (funcall thunk))))
                       (unless (eq (first answer) :accepted)
                         (return (values-list answer)))
                       (setf last answer))))))
             (submit (name text) (run-step name (lambda () (submit-entry runtime text))))
             (deploy (name machines version mappings &rest keys)
               (run-step name (all (mapcar (lambda (machine)
                                             (lambda ()
                                               (deploy-definition runtime (regions-contract machine version)
                                                                  (apply #'regions-chart shape machine keys)
                                                                  :mappings mappings)))
                                           machines))))
             (post-object (name object)
               (run-step name (all (loop for machine in (regions-machines shape)
                                         for first = t then nil
                                         collect (let ((text (loom-entry "POST" (format nil "/forms/~a" object)
                                                                         (format nil "<m:instance xmlns:m='urn:loom:machine' machine='~a'>~a</m:instance>"
                                                                                 machine (if first +regions-form+ "")))))
                                                   (lambda () (submit-entry runtime text)))))))
             (reference (name object setter to region &optional (verb "POST"))
               (submit name (loom-entry verb (format nil "/forms/~a" object)
                                        (format nil "<m:reference xmlns:m='urn:loom:machine' setter='~a'~@[ to='~a'~]~@[ contract='~a'~]/>"
                                                setter to (and (eq shape :b) region)))))
             (field (name object field value)
               (submit name (loom-entry "PUT" (format nil "/forms/~a/~a" object field) value))))
      (let ((review (list (regions-machine-of shape "review"))))
        (deploy :deploy-v1 (regions-machines shape) 1 nil)
        (post-object :f1 "f1")
        (reference :f1-applicant "f1" "applicant" "closed" "lifecycle")
        (reference :f1-registry "f1" "registry" "approved" "review")
        (reference :f1-office "f1" "office" "released" "ownership")
        (reference :f1-portal "f1" "portal" "submitted" "lifecycle")
        (reference :f1-portal-withdraws "f1" "portal" nil "lifecycle" "DELETE")
        (submit :f1-post-while-editing (loom-entry "POST" "/forms/f1"))
        (submit :f1-move-while-unowned (loom-entry "MOVE" "/forms/f1"))
        (field :f1-name "f1" "name" "Ada")
        (field :f1-email "f1" "email" "ada@example.org")
        (field :f1-reviewer "f1" "reviewer" "Di")
        (field :f1-owner "f1" "owner" "Cy")
        (deploy :deploy-review-unmapped review 2 nil :reviewing "assessing")
        (deploy :deploy-review-no-approve review 2 '(("reviewing" . "assessing")) :reviewing "assessing" :approve nil)
        (deploy :deploy-review-v2 review 2 '(("reviewing" . "assessing")) :reviewing "assessing")
        (submit :f1-post (loom-entry "POST" "/forms/f1"))
        (field :f1-decision "f1" "decision" "approve")
        (submit :f1-move (loom-entry "MOVE" "/forms/f1"))
        (post-object :f2 "f2")
        (reference :f2-applicant "f2" "applicant" "closed" "lifecycle")
        (field :f2-reviewer "f2" "reviewer" "Eve")
        (field :f2-decision "f2" "decision" "reject")))
    (values runtime (reverse steps))))

(defun regions-instances (runtime k object)
  "The machine instances on OBJECT (\"f1\") in a FRESH fold of RUNTIME's log
   to its first K entries, in the order they were posted."
  (let ((id (format nil "/forms/~a" object)))
    (remove-if-not (lambda (instance) (string= (instance-id instance) id))
                   (projection-instances (fold-log (runtime-log runtime) :end k)))))

(defun object-configuration (snapshots)
  "One object's configuration from its machines' SNAPSHOTS: every active
   id of every machine, `application' (A's parallel) left out, sorted, so
   the two shapes compare."
  (sort (remove "application" (remove-duplicates (loop for s in snapshots append (copy-list (getf s :c)))
                                                 :test #'string=)
                :test #'string=)
        #'string<))

(defun object-legal-verbs (snapshots)
  "The verbs legal on one object, from its machines' SNAPSHOTS: those legal
   in at least one of them, in +LOOM-VERBS+' order."
  (remove-if-not (lambda (verb) (some (lambda (s) (member verb (getf s :legal) :test #'string=)) snapshots))
                 +loom-verbs+))

(defun graph-cost (shape)
  "The configuration graph of SHAPE's version-1 charts from their initial
   configurations: (STATES CONFIGURATIONS EDGES), summed over B's three
   machines. STATES the chart's states (the root aside), CONFIGURATIONS the
   reachable ones, EDGES CONFIGURATION-SUCCESSORS' over all of them."
  (let ((states 0) (configurations 0) (edges 0))
    (dolist (machine (regions-machines shape) (list states configurations edges))
      (let* ((chart (read-scxml (regions-chart shape machine)))
             (order (nth-value 1 (configuration-search chart (initial-configuration chart)))))
        (incf states (count-if-not #'root-state-p (chart-all-states chart)))
        (incf configurations (length order))
        (incf edges (loop for ids in order sum (length (configuration-successors chart ids))))))))

(defun regions-candidates (shape projection)
  "The definitions the deployment gate is asked about at PROJECTION, in
   SHAPE: ((NAME MACHINE CONTRACT-TEXT DEFINITION-TEXT MAPPINGS READING) …),
   each one version newer than its machine's in force. A review change
   (reviewing renamed assessing, mapped), the same without its approve
   route, and a lifecycle-only change (a DELETE from submitted) under both
   of internal record of 2026-11-29 F3's readings. In A every one is a version of the one
   machine; in B of review's or lifecycle's alone."
  (flet ((next (machine)
           (let ((contract (projection-contract projection machine)))
             (1+ (if contract (contract-version contract) 0)))))
    (let* ((review (regions-machine-of shape "review"))
           (lifecycle (regions-machine-of shape "lifecycle"))
           (in-force (projection-contract projection review))
           (reviewing (if (and in-force (find-chart-state (contract-chart in-force) "assessing")) "assessing" "reviewing"))
           (renamed '(("reviewing" . "assessing"))))
      (list (list "review-assessing" review (regions-contract review (next review))
                  (regions-chart shape review :reviewing "assessing") renamed :becomes)
            (list "review-no-approve" review (regions-contract review (next review))
                  (regions-chart shape review :reviewing "assessing" :approve nil) renamed :becomes)
            (list "lifecycle-withdraw" lifecycle (regions-contract lifecycle (next lifecycle))
                  (regions-chart shape lifecycle :reviewing reviewing :withdraw-after-submit t) '() :becomes)
            (list "lifecycle-withdraw-literal" lifecycle (regions-contract lifecycle (next lifecycle))
                  (regions-chart shape lifecycle :reviewing reviewing :withdraw-after-submit t) '() :literal)))))

(defun candidate-verdict (shape projection name)
  "The deployment gate's verdict at PROJECTION on SHAPE's candidate NAME
   (REGIONS-CANDIDATES), a keyword."
  (destructuring-bind (machine contract definition mappings reading)
      (rest (assoc name (regions-candidates shape projection) :test #'string=))
    (declare (ignore machine))
    (values (deployment-verdict projection contract definition :mappings mappings :reading reading))))

(defparameter +regions-export-columns+
  '("shape" "k" "prefix-sha256" "instance" "machine" "version" "status" "c" "r" "e" "joint-e" "o"
    "unviable-p" "legal" "conflicts" "unviable-entries" "p" "deployment")
  "The regions export's columns: internal record of 2026-11-29's, with the shape first and the
   joint error (INSTANCE-JOINT-ERROR) beside the per-reference one.")

(defun regions-export-rows (shape runtime)
  "SHAPE's rows for RUNTIME's log, each a list of strings in
   +REGIONS-EXPORT-COLUMNS+' order: for every prefix k a fresh fold to k,
   one row per machine instance then existing (one row of - when none
   does), the deployment gate asked about every candidate of
   REGIONS-CANDIDATES at that prefix."
  (let* ((log (runtime-log runtime))
         (texts (loop for i below (log-length log) collect (entry-text (log-entry log i))))
         (tag (string-downcase (symbol-name shape))))
    (loop for k from 0 to (log-length log)
          for projection = (fold-log log :end k)
          for prefix = (sha256-hex (format nil "~{~a~%~}" (subseq texts 0 k)))
          for deployment = (format nil "~{~a~^ ~}"
                                   (loop for (name) in (regions-candidates shape projection)
                                         collect (format nil "~a=~(~a~)" name (candidate-verdict shape projection name))))
          for instances = (projection-instances projection)
          append (if instances
                     (loop for instance in instances
                           for s = (instance-snapshot instance)
                           collect (list tag (princ-to-string k) prefix
                                         (export-field (getf s :id)) (export-field (getf s :machine))
                                         (export-field (getf s :version)) (export-field (getf s :status))
                                         (export-field (getf s :c)) (export-field (getf s :r))
                                         (export-field (getf s :e)) (export-field (instance-joint-error instance))
                                         (export-field (getf s :o))
                                         (if (getf s :unviable) "true" "false")
                                         (export-field (getf s :legal)) (export-field (getf s :conflicts))
                                         (export-field (getf s :unviable-entries)) (export-field (getf s :p))
                                         deployment))
                     (list (append (list tag (princ-to-string k) prefix)
                                   (make-list 14 :initial-element "-")
                                   (list deployment)))))))

(defun regions-export-text (&optional (a (regions-run :a)) (b (regions-run :b)))
  "The regions export as tab-separated text: the header, then A's rows
   (runtime A), then B's (runtime B); where the layer cannot answer, the
   header and one line per shape saying why, so the file exists from the
   first code commit."
  (with-output-to-string (out)
    (format out "~a~%" (tab-line +regions-export-columns+))
    (loop for (shape runtime) in (list (list :a a) (list :b b))
          do (handler-case (let ((rows (regions-export-rows shape runtime)))
                             (dolist (row rows)
                               (format out "~a~%" (tab-line row))))
               (error (e)
                 (format out "# ~(~a~) not built: ~a~%" shape (remove #\Newline (princ-to-string e))))))))

(defparameter +regions-rows-sha256+
  "d7108decaef19aac5c8fa7c0bd32758b25c4c40df860e7034baff5c903909e56"
  "The SHA-256 of REGIONS-EXPORT-TEXT as internal record of 2026-12-02 S2 wrote it (130 rows:
   30 of shape A over its log of 24 entries, 100 of shape B over its 32;
   table s2-regions-rows of the record, kept by tools/table-store.sh): the
   rows of both shapes a port is ratcheted against. A change that moves a
   byte reddens the pin; the table is then rewritten and re-declared in the
   commit that says why.")

(defun test-machine-regions ()
  "internal record of 2026-12-02's cells: shape A's (one machine, three regions), shape B's
   (three machines on one object) and the comparison (C), each shape run
   once through REGIONS-RUN."
  (format t "~&  -- regions or machines on one object (internal record of 2026-12-02) --~%")
  (multiple-value-bind (ra sa) (regions-run :a)
    (multiple-value-bind (rb sb) (regions-run :b)
      (labels ((len (steps name) (fourth (assoc name steps)))
               (status (steps name) (second (assoc name steps)))
               (snaps (runtime steps name object)
                 (mapcar #'instance-snapshot (regions-instances runtime (len steps name) object)))
               (a (name object key) (getf (first (snaps ra sa name object)) key))
               (b-all (name object key) (mapcar (lambda (s) (getf s key)) (snaps rb sb name object)))
               (entry (runtime index) (log-entry (runtime-log runtime) index))
               (setters (runtime index)
                 (loop for child in (nav:child-nodes (entry-payload (entry runtime index)))
                       when (eq (nav:node-type child) :element)
                         collect (loop for at in (nav:attributes child)
                                       when (string= (nav:local-name at) "setter") return (nav:string-value at))))
               (never-unviable (runtime object)
                 (loop for k from 0 to (log-length (runtime-log runtime))
                       when (some (lambda (s) (getf s :unviable))
                                  (mapcar #'instance-snapshot (regions-instances runtime k object)))
                         collect k))
               (replay (runtime)
                 (loop for k from 0 to (log-length (runtime-log runtime))
                       unless (equal (aref (runtime-snapshots runtime) k)
                                     (projection-snapshot (fold-log (runtime-log runtime) :end k)))
                         collect k)))
        ;; A: one machine, three regions
        (machine-cell "regions A1a: three references on three regions write no m:conflict" 0
          (count-if (lambda (i) (< i (len sa :f1-office))) (payload-indices ra "conflict")))
        (machine-cell "regions A1b: portal's reference on lifecycle is the one m:conflict, right after it" (list (1- (len sa :f1-portal)))
          (payload-indices ra "conflict"))
        (machine-cell "regions A1c: that conflict holds applicant against portal" '("applicant" "portal")
          (setters ra (first (payload-indices ra "conflict"))))
        (machine-cell "regions A2a: e per reference at f1's start: applicant 3, registry 2, office 2" '(3 2 2)
          (a :f1-office "f1" :e))
        (machine-cell "regions A2b: the joint e at f1's start is 7" 7
          (instance-joint-error (first (regions-instances ra (len sa :f1-office) "f1"))))
        (machine-cell "regions A2c: o with three orthogonal references: the joint plan's first transition" "editing[]->ready"
          (a :f1-office "f1" :o))
        (machine-cell "regions A2d: o with portal's reference live (a conflict in one region): none for the whole machine" nil
          (a :f1-portal "f1" :o))
        (machine-cell "regions A3a: f2 with review rejected is unviable" t (a :f2-decision "f2" :unviable))
        (machine-cell "regions A3b: exactly one m:unviable, right after f2's decision" (list (1- (len sa :f2-decision)))
          (payload-indices ra "unviable"))
        (machine-cell "regions A3c: it names f2, applicant's closed and the atomic states, no machine of the object" '("/forms/f2" "closed" "editing rejected unowned" nil)
          (let ((e (entry ra (first (payload-indices ra "unviable")))))
            (mapcar (lambda (n) (payload-attribute e n)) '("machine" "reference" "from" "contract"))))
        (machine-cell "regions A3d: f1 is never unviable" '() (never-unviable ra "f1"))
        (machine-cell "regions A4a: the review change writes one MOVE carrying every active id of the object" '("/forms/f1" "application lifecycle open ready review reviewing ownership owned" "application lifecycle open ready review assessing ownership owned")
          (let ((e (entry ra (first (payload-indices ra "migrate")))))
            (mapcar (lambda (n) (payload-attribute e n)) '("machine" "from" "to"))))
        (machine-cell "regions A4b: between the contract and the MOVE the object is unmigrated, no verb legal" '((:unmigrated) ())
          (let ((snapshots (mapcar #'instance-snapshot (regions-instances ra (1- (len sa :deploy-review-v2)) "f1"))))
            (list (mapcar (lambda (s) (getf s :status)) snapshots) (object-legal-verbs snapshots))))
        (machine-cell "regions A5: f1 at the end: every region final, e 0 each, the machine complete" '(("application" "lifecycle" "closed" "review" "approved" "ownership" "released") (0 0 0) t)
          (let ((instance (first (regions-instances ra (len sa :f1-move) "f1"))))
            (list (instance-configuration instance) (instance-error instance)
                  (configuration-complete-p (read-scxml (regions-chart :a nil :reviewing "assessing"))
                                            (instance-configuration instance)))))
        ;; B: three machines on one object
        (machine-cell "regions B1: three machine instances on f1, one form between them" '(("lifecycle" "review" "ownership") 1)
          (let ((instances (regions-instances rb (len sb :f1) "f1")))
            (list (mapcar #'instance-machine instances)
                  (length (remove-duplicates (mapcar #'cl-xml-vocabularies-scxml::instance-form instances))))))
        (machine-cell "regions B2a: e per machine at f1's start: lifecycle 3, review 2, ownership 2" '((3) (2) (2))
          (b-all :f1-office "f1" :e))
        (machine-cell "regions B2b: o per machine at f1's start" '("editing[]->ready" "unassigned[]->reviewing" "unowned[]->owned")
          (b-all :f1-office "f1" :o))
        (machine-cell "regions B2c: with portal's reference live, lifecycle has no o; review and ownership keep theirs" '(nil "unassigned[]->reviewing" "unowned[]->owned")
          (b-all :f1-portal "f1" :o))
        (machine-cell "regions B3: portal's reference is the one m:conflict, right after it, on lifecycle, applicant against portal" (list (list (1- (len sb :f1-portal))) "lifecycle" '("applicant" "portal"))
          (let ((indices (payload-indices rb "conflict")))
            (list indices (payload-attribute (entry rb (first indices)) "contract") (setters rb (first indices)))))
        (machine-cell "regions B4a: f2's review alone is unviable" '(nil t nil) (b-all :f2-decision "f2" :unviable))
        (machine-cell "regions B4b: exactly one m:unviable, right after f2's decision: f2, review, no reference, from rejected" (list (list (1- (len sb :f2-decision))) "/forms/f2" "review" nil "rejected")
          (let ((indices (payload-indices rb "unviable")))
            (cons indices (mapcar (lambda (n) (payload-attribute (entry rb (first indices)) n))
                                  '("machine" "contract" "reference" "from")))))
        (machine-cell "regions B4c: no machine of f1 is ever unviable" '() (never-unviable rb "f1"))
        (machine-cell "regions B5a: the review change writes one MOVE carrying review's configuration alone" '("/forms/f1" "review" "review reviewing" "review assessing")
          (let ((e (entry rb (first (payload-indices rb "migrate")))))
            (mapcar (lambda (n) (payload-attribute e n)) '("machine" "contract" "from" "to"))))
        (machine-cell "regions B5b: between the contract and the MOVE review alone is unmigrated; lifecycle's and ownership's verbs stay legal" '((:live :unmigrated :live) ("POST" "PUT" "DELETE" "MOVE" "GET"))
          (let ((snapshots (mapcar #'instance-snapshot (regions-instances rb (1- (len sb :deploy-review-v2)) "f1"))))
            (list (mapcar (lambda (s) (getf s :status)) snapshots) (object-legal-verbs snapshots))))
        (machine-cell "regions B6: f1 at the end: each machine complete, e 0 each" '((t t t) ((0) (0) (0)))
          (let ((instances (regions-instances rb (len sb :f1-move) "f1")))
            (list (mapcar (lambda (instance)
                            (configuration-complete-p (read-scxml (regions-chart :b (instance-machine instance) :reviewing "assessing"))
                                                      (instance-configuration instance)))
                          instances)
                  (mapcar #'instance-error instances))))
        ;; C: the two shapes side by side, step by step
        (machine-cell "regions C1: every step's door answers alike in both shapes" '()
          (loop for (name) in sa
                unless (eq (status sa name) (status sb name)) collect (list name (status sa name) (status sb name))))
        (machine-cell "regions C2: at every step each object's configuration in A is B's three together" '()
          (loop for (name) in sa
                append (loop for object in '("f1" "f2")
                             unless (equal (object-configuration (snaps ra sa name object))
                                           (object-configuration (snaps rb sb name object)))
                               collect (list name object))))
        (machine-cell "regions C3: at every step each object's legal verbs are the same in both shapes" '()
          (loop for (name) in sa
                append (loop for object in '("f1" "f2")
                             unless (equal (object-legal-verbs (snaps ra sa name object))
                                           (object-legal-verbs (snaps rb sb name object)))
                               collect (list name object))))
        (machine-cell "regions C4: POST in editing and MOVE in unowned refused in both; MOVE legal once owned" '((:refused :refused) (:refused :refused) (t t))
          (list (list (status sa :f1-post-while-editing) (status sb :f1-post-while-editing))
                (list (status sa :f1-move-while-unowned) (status sb :f1-move-while-unowned))
                (list (and (member "MOVE" (object-legal-verbs (snaps ra sa :f1-owner "f1")) :test #'string=) t)
                      (and (member "MOVE" (object-legal-verbs (snaps rb sb :f1-owner "f1")) :test #'string=) t))))
        (machine-cell "regions C5: the review change: unmapped rejected, without approve rejected, mapped accepted, in both" '((:rejected :rejected :accepted) (:rejected :rejected :accepted))
          (loop for steps in (list sa sb)
                collect (mapcar (lambda (name) (status steps name))
                                '(:deploy-review-unmapped :deploy-review-no-approve :deploy-review-v2))))
        (machine-cell "regions C6: at the script's end the lifecycle-only change: accepted reading `becomes', rejected reading the handover's §5.5 literally, in both" '((:accepted :rejected) (:accepted :rejected))
          (loop for (shape runtime) in (list (list :a ra) (list :b rb))
                collect (let ((projection (fold-log (runtime-log runtime))))
                          (list (candidate-verdict shape projection "lifecycle-withdraw")
                                (candidate-verdict shape projection "lifecycle-withdraw-literal")))))
        (machine-cell "regions C7: the graph from the initial configuration (states, configurations, edges): A 17 60 157, B 16 12 11" '((17 60 157) (16 12 11))
          (list (graph-cost :a) (graph-cost :b)))
        (machine-cell "regions C8: replay: the live snapshot at every prefix equals a fresh fold, in both shapes" '(() ())
          (list (replay ra) (replay rb)))
        (machine-cell "regions C9: the export's SHA-256 is the pin" +regions-rows-sha256+
          (sha256-hex (regions-export-text ra rb)))))))
