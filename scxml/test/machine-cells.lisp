;;;; scxml/test/machine-cells.lisp — the machine layer's cells (internal record of 2026-11-29):
;;;; the first target of David's handover "Reference-Driven State Machines
;;;; for Loom" (2026-11-28, its §7), a form's machine whose contract accepts
;;;; the reference "complete", one or more cells per acceptance criterion of
;;;; its §8, and the export of rows a later Rust implementation is ratcheted
;;;; against.
;;;;
;;;; THE FIXTURE. An application form (fields name and email) on the
;;;; XForms-instance data model, and its machine: form (GET everywhere)
;;;; holding open (PUT writes a field, DELETE withdraws) with editing and
;;;; ready, the final complete (POST from ready) and withdrawn, from which
;;;; no final state is reachable. FIXTURE-RUN drives one runtime through a
;;;; script — deployments, instances, references, verbs, refusals — and
;;;; keeps each step's answer and the log index it landed at, so the cells
;;;; read indices the run found, never numbers written here.
;;;;
;;;; THE EXPORT (decision of 2026-11-28): for every log prefix k of the fixture's log
;;;; and every instance then existing, one row of a fresh fold to k — the
;;;; definition version in force, c, r, e, o, unviable-p, the legal verbs,
;;;; the conflict and unviable entries, p, and the deployment gate's verdict
;;;; on each candidate definition at that prefix — tab-separated, with the
;;;; SHA-256 of the prefix's entry texts so a port can prove it read the same
;;;; log.

(in-package #:cl-xml-vocabularies-scxml/test)

(defparameter +application-form+
  "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms'><h:head><xf:model id='m'><xf:instance><application><name/><email/></application></xf:instance></xf:model></h:head><h:body/></h:html>"
  "The application form: a name and an email, both empty.")

(defun application-definition (&key (ready "ready") (post t) script)
  "The application form's SCXML definition: READY the id of the state in
   which POST completes the form (\"review\" in version 2), POST NIL to
   leave that transition out (version 3), SCRIPT true to put a <script> in
   it (the code §9 Q1's default refuses)."
  (concatenate
   'string
   "<scxml xmlns='http://www.w3.org/2005/07/scxml' version='1.0' datamodel='xforms-instance' initial='form'>"
   "<state id='form' initial='open'><transition event='GET'/>"
   "<state id='open' initial='editing'>"
   "<transition event='PUT'><assign location=\"*[local-name() = string($_event/data/data[@id = 'field'])]\" expr=\"string($_event/data/data[@id = 'value'])\"/></transition>"
   "<transition event='DELETE' target='withdrawn'/>"
   "<state id='editing'><transition cond=\"normalize-space(name) != '' and normalize-space(email) != ''\" target='" ready "'/></state>"
   "<state id='" ready "'>"
   (if script "<onentry><script>1</script></onentry>" "")
   "<transition cond=\"normalize-space(name) = '' or normalize-space(email) = ''\" target='editing'/>"
   (if post "<transition event='POST' target='complete'/>" "")
   "</state></state>"
   "<final id='complete'/><state id='withdrawn'/></state></scxml>"))

(defun application-contract (version &key (exposes "map{'stage': $c?active[1], 'error': $e}"))
  "The application machine's contract at VERSION: it accepts the reference
   complete and exposes its stage and its error (the handover's §4.1)."
  (format nil "<m:contract xmlns:m='urn:loom:machine' machine='application' version='~d'><m:definition href='/definitions/application.v~d.scxml'/><m:accepts><m:config id='complete'/></m:accepts><m:exposes select=\"~a\"/></m:contract>"
          version version exposes))

(defun loom-entry (verb target &optional (content ""))
  "A log entry shaped as the handover's §4.2: <loom:VERB target=…> with
   CONTENT, in the fixture's placeholder log namespace."
  (format nil "<loom:~a xmlns:loom='urn:loom:log' target='~a'>~a</loom:~a>" verb target content verb))

(defparameter +deployment-candidates+
  (list (list "v2-mapped" 2 (lambda () (application-definition :ready "review")) '(("ready" . "review")))
        (list "v2-unmapped" 2 (lambda () (application-definition :ready "review")) '())
        (list "v3-no-post" 3 (lambda () (application-definition :ready "review" :post nil)) '(("ready" . "review")))
        (list "v2-script" 2 (lambda () (application-definition :ready "review" :script t)) '(("ready" . "review"))))
  "The definitions the deployment gate is asked about: (NAME VERSION
   DEFINITION-THUNK MAPPINGS), MAPPINGS (OLD-STATE . NEW-STATE) for a
   configuration the new version has no counterpart for.")

(defun fixture-run ()
  "Drive one machine runtime through the fixture's script. (values RUNTIME
   STEPS): STEPS ((NAME STATUS DETAIL LENGTH) …) in order, STATUS and
   DETAIL the door's two values (:ACCEPTED and the entry's index, :REFUSED
   and why; a deployment's verdict and its reasons), LENGTH the log's
   length after the step; a step that signals is (NAME :ERROR TEXT NIL),
   and the script goes on."
  (let ((runtime (ignore-errors (make-machine-runtime)))
        (steps '()))
    (flet ((run-step (name thunk)
             (push (handler-case (multiple-value-bind (status detail) (funcall thunk)
                                   (list name status detail (log-length (runtime-log runtime))))
                     (error (e) (list name :error (princ-to-string e) nil)))
                   steps))
           (form-field (instance field value)
             (loom-entry "PUT" (format nil "/forms/~a/~a" instance field) value))
           (reference (instance setter)
             (loom-entry "POST" (format nil "/forms/~a" instance)
                         (format nil "<m:reference xmlns:m='urn:loom:machine' setter='~a' to='complete'/>" setter))))
      (macrolet ((submit (name text) `(run-step ,name (lambda () (submit-entry runtime ,text))))
                 (deploy (name version definition &optional mappings exposes)
                   `(run-step ,name (lambda ()
                                      (deploy-definition runtime
                                                         ,(if exposes
                                                              `(application-contract ,version :exposes ,exposes)
                                                              `(application-contract ,version))
                                                         ,definition :mappings ,mappings)))))
        (deploy :deploy-v1 1 (application-definition))
        (submit :f1 (loom-entry "POST" "/forms/f1"
                                (format nil "<m:instance xmlns:m='urn:loom:machine' machine='application'>~a</m:instance>"
                                        +application-form+)))
        (submit :f1-reference (reference "f1" "portal"))
        (submit :f1-name (form-field "f1" "name" "Ada"))
        (submit :f1-post-while-editing (loom-entry "POST" "/forms/f1"))
        (submit :f1-email (form-field "f1" "email" "ada@example.org"))
        (submit :f1-email-cleared (form-field "f1" "email" ""))
        (submit :f1-email-again (form-field "f1" "email" "ada@example.org"))
        (submit :f1-second-setter (reference "f1" "registry"))
        (submit :f1-second-setter-withdraws
                (loom-entry "DELETE" "/forms/f1" "<m:reference xmlns:m='urn:loom:machine' setter='registry'/>"))
        (submit :f1-same-setter-again (reference "f1" "portal"))
        (submit :f2 (loom-entry "POST" "/forms/f2"
                                (format nil "<m:instance xmlns:m='urn:loom:machine' machine='application'>~a</m:instance>"
                                        +application-form+)))
        (submit :f2-reference (reference "f2" "portal"))
        (submit :f2-delete (loom-entry "DELETE" "/forms/f2"))
        (submit :f2-put-while-withdrawn (form-field "f2" "name" "Bo"))
        (submit :reference-without-setter
                (loom-entry "POST" "/forms/f1" "<m:reference xmlns:m='urn:loom:machine' to='complete'/>"))
        (submit :reference-to-unaccepted
                (loom-entry "POST" "/forms/f1" "<m:reference xmlns:m='urn:loom:machine' setter='portal' to='withdrawn'/>"))
        (submit :contract-posted (loom-entry "POST" "/contracts/application" (application-contract 9)))
        (deploy :deploy-v2-unmapped 2 (application-definition :ready "review"))
        (deploy :deploy-v3-no-post 3 (application-definition :ready "review" :post nil) '(("ready" . "review")))
        (deploy :deploy-v2-script 2 (application-definition :ready "review" :script t) '(("ready" . "review")))
        (deploy :deploy-v2-custom-function 2 (application-definition :ready "review") '(("ready" . "review"))
                "map{'stage': custom($c)}")
        (deploy :deploy-v2 2 (application-definition :ready "review") '(("ready" . "review")))
        (submit :f1-post-after-v2 (loom-entry "POST" "/forms/f1"))))
    (values runtime (reverse steps))))

(defun fixture-step (steps name)
  "The step NAME of FIXTURE-RUN's STEPS: (NAME STATUS DETAIL LENGTH)."
  (assoc name steps))

(defun fresh-snapshot (runtime k instance)
  "INSTANCE's snapshot (INSTANCE-SNAPSHOT's plist) in a FRESH fold of
   RUNTIME's log to its first K entries."
  (find instance (projection-snapshot (fold-log (runtime-log runtime) :end k))
        :key (lambda (s) (getf s :id)) :test #'equal))

(defmacro machine-cell (name expected &body body)
  "One cell: BODY's value against EXPECTED (EQUAL). A condition BODY
   signals is its value, as (:ERROR TEXT), and one EXPECTED signals (an
   index the run never reached) is (:EXPECTED-ERROR TEXT), which no value
   equals; so a cell at the base is red alone and the rest still run."
  `(check ,name
          (handler-case ,expected
            (error (e) (list :expected-error (princ-to-string e))))
          (handler-case (progn ,@body)
            (error (e) (list :error (princ-to-string e))))
          :test #'equal))

(defun payload-attribute (entry name)
  "The value of the unqualified attribute NAME of ENTRY's m: payload, or NIL."
  (let ((payload (entry-payload entry)))
    (and payload
         (loop for a in (nav:attributes payload)
               when (string= (nav:local-name a) name) return (nav:string-value a)))))

(defun payload-indices (runtime local-name)
  "The indices of RUNTIME's log entries whose m: payload is LOCAL-NAME."
  (let ((log (runtime-log runtime)))
    (loop for i below (log-length log)
          for payload = (entry-payload (log-entry log i))
          when (and payload (string= (nav:local-name payload) local-name)) collect i)))

(defun parsed-payload (text)
  "The document element of TEXT, an m: payload written alone."
  (nav:document-element (nav:parse-xml (coerce text '(simple-array character (*))))))

(defparameter +machine-rows-sha256+
  "0fcbf3c8a9b514e71be0459627e693f7ee014fa869aaf46c4108073bddfb4b57"
  "The SHA-256 of MACHINE-EXPORT-TEXT as internal record of 2026-11-29 S2 wrote it (29 rows,
   the fixture's log of 20 entries; table s2-machine-rows of the record,
   kept by tools/table-store.sh): the rows a port of the machine layer is
   ratcheted against. A change that moves a byte reddens the pin, and the
   table is then rewritten and re-declared in the commit that says why.")

(defun test-machine ()
  "The machine layer's cells, by the handover's §8 criteria (K1 to K9), on
   one run of the fixture."
  (format t "~&  -- the machine layer (internal record of 2026-11-29) --~%")
  (multiple-value-bind (runtime steps) (fixture-run)
    (labels ((len (name) (fourth (fixture-step steps name)))
             (status (name) (second (fixture-step steps name)))
             (detail (name) (third (fixture-step steps name)))
             (at (name instance key) (getf (fresh-snapshot runtime (len name) instance) key))
             (mentions-p (name text)
               (let ((detail (detail name)))
                 (and (search text (if (listp detail) (format nil "~{~a~^ ~}" detail) detail)) t))))
      ;; K1 the vocabulary and its XSD (§8: an XSD for m:contract, m:reference, m:unviable, a conflict entry)
      (machine-cell "machine K1a: every m: payload in the fixture's log is valid against machine.xsd" 0
        (loop for i below (log-length (runtime-log runtime))
              for payload = (entry-payload (log-entry (runtime-log runtime) i))
              when payload sum (length (machine-payload-violations payload))))
      (machine-cell "machine K1b: the log holds every kind of m: entry" '("conflict" "contract" "instance" "migrate" "reference" "unviable")
        (sort (remove-duplicates (loop for i below (log-length (runtime-log runtime))
                                       for payload = (entry-payload (log-entry (runtime-log runtime) i))
                                       when payload collect (nav:local-name payload))
                                 :test #'string=)
              #'string<))
      (machine-cell "machine K1c: a contract without its machine is invalid" t
        (plusp (length (machine-payload-violations
                        (parsed-payload "<m:contract xmlns:m='urn:loom:machine' version='1'><m:definition href='/d'/><m:accepts><m:config id='complete'/></m:accepts></m:contract>")))))
      (machine-cell "machine K1d: an unviable entry with a child is invalid" t
        (plusp (length (machine-payload-violations
                        (parsed-payload "<m:unviable xmlns:m='urn:loom:machine' machine='/forms/f2' from='withdrawn'><m:config id='x'/></m:unviable>")))))
      (machine-cell "machine K1e: a conflict entry without its contender is invalid" t
        (plusp (length (machine-payload-violations
                        (parsed-payload "<m:conflict xmlns:m='urn:loom:machine' machine='/forms/f1'><m:held setter='a' to='complete'/></m:conflict>")))))
      (machine-cell "machine K1f: a reference without a setter is refused before the log" :refused
        (status :reference-without-setter))
      (machine-cell "machine K1g: a reference to a configuration the contract does not accept is refused" :refused
        (status :reference-to-unaccepted))
      (machine-cell "machine K1h: a contract is deployed, never posted as an entry" :refused
        (status :contract-posted))
      ;; K2 a definition stored as a log object, loaded by version
      (machine-cell "machine K2a: version 1 deployed: its definition and contract are the log's first two entries" '(:accepted 2)
        (list (status :deploy-v1) (len :deploy-v1)))
      (machine-cell "machine K2b: entry 0 is the definition, posted at its href" "/definitions/application.v1.scxml"
        (entry-target (log-entry (runtime-log runtime) 0)))
      (machine-cell "machine K2c: f1 folds through version 1, then version 2 once it is deployed" '(1 2)
        (list (at :f1 "/forms/f1" :version) (at :deploy-v2 "/forms/f1" :version)))
      ;; K3 c by fold; replay to any index reproduces it
      (machine-cell "machine K3a: f1 starts in editing" '("form" "open" "editing") (at :f1 "/forms/f1" :c))
      (machine-cell "machine K3b: name and email given, f1 is ready" '("form" "open" "ready") (at :f1-email "/forms/f1" :c))
      (machine-cell "machine K3c: the configuration recorded live at every log index equals a fresh fold to that index" '()
        (loop for k from 0 to (log-length (runtime-log runtime))
              unless (equal (aref (runtime-snapshots runtime) k)
                            (projection-snapshot (fold-log (runtime-log runtime) :end k)))
                collect k))
      (machine-cell "machine K3d: a fold to an index twice gives one answer" t
        (let ((k (len :f1-email-again)))
          (equal (projection-snapshot (fold-log (runtime-log runtime) :end k))
                 (projection-snapshot (fold-log (runtime-log runtime) :end k)))))
      (machine-cell "machine K3e: two exports of the rows are byte-identical, and they are rows" '(t nil)
        (let ((first (machine-export-text runtime)))
          (list (string= first (machine-export-text runtime)) (and (search "# not built" first) t))))
      ;; K4 e as the shortest path; infinite emits m:unviable
      (machine-cell "machine K4a: e from editing to complete is 2" '(2) (at :f1-reference "/forms/f1" :e))
      (machine-cell "machine K4b: e from ready is 1" '(1) (at :f1-email "/forms/f1" :e))
      (machine-cell "machine K4c: the graph alone: editing to complete 2, withdrawn to complete infinite" '(2 :infinity)
        (let ((chart (read-scxml (application-definition))))
          (list (configuration-distance chart '("form" "open" "editing") "complete")
                (configuration-distance chart '("form" "withdrawn") "complete"))))
      (machine-cell "machine K4d: f2 withdrawn: e infinite, unviable-p true" '((:infinity) t)
        (list (at :f2-delete "/forms/f2" :e) (at :f2-delete "/forms/f2" :unviable)))
      (machine-cell "machine K4e: exactly one m:unviable, appended right after f2's DELETE" (list (1- (len :f2-delete)))
        (payload-indices runtime "unviable"))
      (machine-cell "machine K4f: the m:unviable names f2, its reference and where it stands" '("/forms/f2" "complete" "withdrawn")
        (let ((e (log-entry (runtime-log runtime) (first (payload-indices runtime "unviable")))))
          (list (payload-attribute e "machine") (payload-attribute e "reference") (payload-attribute e "from"))))
      (machine-cell "machine K4g: f1 is never unviable, at any log index" '()
        (loop for k from 0 to (log-length (runtime-log runtime))
              for s = (fresh-snapshot runtime k "/forms/f1")
              when (and s (getf s :unviable)) collect k))
      ;; K5 a disturbance moves c; the machine re-plans
      (machine-cell "machine K5a: in ready the plan is POST" "ready[POST]->complete" (at :f1-email "/forms/f1" :o))
      (machine-cell "machine K5b: the email cleared (a disturbance) moves f1 back to editing, e 2" '(("form" "open" "editing") (2))
        (list (at :f1-email-cleared "/forms/f1" :c) (at :f1-email-cleared "/forms/f1" :e)))
      (machine-cell "machine K5c: re-planned: the eventless route to ready" "editing[]->ready" (at :f1-email-cleared "/forms/f1" :o))
      (machine-cell "machine K5d: given again, f1 is ready, e 1" '(1) (at :f1-email-again "/forms/f1" :e))
      ;; K6 the state-legality gate
      (machine-cell "machine K6a: POST in editing is refused" :refused (status :f1-post-while-editing))
      (machine-cell "machine K6b: the refusal names the verb and the configuration" t
        (and (mentions-p :f1-post-while-editing "POST") (mentions-p :f1-post-while-editing "editing")))
      (machine-cell "machine K6c: legal in editing: PUT, DELETE, GET" '("PUT" "DELETE" "GET") (at :f1-name "/forms/f1" :legal))
      (machine-cell "machine K6d: legal in ready: POST, PUT, DELETE, GET" '("POST" "PUT" "DELETE" "GET") (at :f1-email "/forms/f1" :legal))
      (machine-cell "machine K6e: legal in withdrawn: GET alone; a PUT there is refused" '(("GET") :refused)
        (list (at :f2-delete "/forms/f2" :legal) (status :f2-put-while-withdrawn)))
      ;; K7 a second setter's reference is a conflict entry
      (machine-cell "machine K7a: exactly one m:conflict, right after the second setter's reference" (list (1- (len :f1-second-setter)))
        (payload-indices runtime "conflict"))
      (machine-cell "machine K7b: r holds both references, e one each, and no plan" '(("portal=complete" "registry=complete") (1 1) nil)
        (list (at :f1-second-setter "/forms/f1" :r) (at :f1-second-setter "/forms/f1" :e) (at :f1-second-setter "/forms/f1" :o)))
      (machine-cell "machine K7c: the conflict names the holder and the contender" '("portal" "registry")
        (let ((payload (entry-payload (log-entry (runtime-log runtime) (first (payload-indices runtime "conflict"))))))
          (loop for child in (nav:child-nodes payload)
                when (eq (nav:node-type child) :element)
                  collect (loop for a in (nav:attributes child)
                                when (string= (nav:local-name a) "setter") return (nav:string-value a)))))
      (machine-cell "machine K7d: the second setter withdrawn, one reference and the plan again" '(("portal=complete") "ready[POST]->complete")
        (list (at :f1-second-setter-withdraws "/forms/f1" :r) (at :f1-second-setter-withdraws "/forms/f1" :o)))
      (machine-cell "machine K7e: the same setter's new reference replaces its own: no conflict" '(("portal=complete") 1)
        (list (at :f1-same-setter-again "/forms/f1" :r) (length (payload-indices runtime "conflict"))))
      ;; K8 the deployment gate, and migrate-by-event
      (machine-cell "machine K8a: version 2 without a mapping for ready is rejected" '(:rejected t)
        (list (status :deploy-v2-unmapped) (mentions-p :deploy-v2-unmapped "ready")))
      (machine-cell "machine K8b: version 3, where complete becomes unreachable, is rejected" '(:rejected t)
        (list (status :deploy-v3-no-post) (mentions-p :deploy-v3-no-post "complete")))
      (machine-cell "machine K8c: a definition carrying a script is rejected (§9 Q1's default)" '(:rejected t)
        (list (status :deploy-v2-script) (mentions-p :deploy-v2-script "script")))
      (machine-cell "machine K8d: an exposes calling a function the host does not have is rejected" :rejected
        (status :deploy-v2-custom-function))
      (machine-cell "machine K8e: a rejected version appends nothing" 0
        (- (len :deploy-v2-custom-function) (len :contract-posted)))
      (machine-cell "machine K8f: version 2, mapped, is accepted: definition, contract and one MOVE appended" '(:accepted 3)
        (list (status :deploy-v2) (- (len :deploy-v2) (len :deploy-v2-custom-function))))
      (machine-cell "machine K8g: the MOVE migrates f1 from ready to review, by event" '("MOVE" "/forms/f1" "2" "form open ready" "form open review")
        (let ((e (log-entry (runtime-log runtime) (first (payload-indices runtime "migrate")))))
          (list (entry-verb e) (payload-attribute e "machine") (payload-attribute e "version")
                (payload-attribute e "from") (payload-attribute e "to"))))
      (machine-cell "machine K8h: before its MOVE is folded, f1 is unmigrated and no verb is legal" '(:unmigrated ())
        (let ((k (1- (len :deploy-v2))))
          (list (getf (fresh-snapshot runtime k "/forms/f1") :status) (getf (fresh-snapshot runtime k "/forms/f1") :legal))))
      (machine-cell "machine K8i: after it, f1 is in review under version 2, e 1; f2 carried, withdrawn" '(("form" "open" "review") (1) ("form" "withdrawn"))
        (list (at :deploy-v2 "/forms/f1" :c) (at :deploy-v2 "/forms/f1" :e) (at :deploy-v2 "/forms/f2" :c)))
      (machine-cell "machine K8j: POST completes f1 under version 2: e 0, viable" '(("form" "complete") (0) nil)
        (list (at :f1-post-after-v2 "/forms/f1" :c) (at :f1-post-after-v2 "/forms/f1" :e) (at :f1-post-after-v2 "/forms/f1" :unviable)))
      ;; K9 perception through the contract's exposes
      (machine-cell "machine K9a: p in ready" "error=1;stage=ready" (at :f1-email "/forms/f1" :p))
      (machine-cell "machine K9b: p in withdrawn" "error=INF;stage=withdrawn" (at :f2-delete "/forms/f2" :p))
      ;; K10 the export a port is ratcheted against (decision of 2026-11-28)
      (machine-cell "machine K10a: the export holds a row per instance per log prefix" 29
        (length (export-rows runtime)))
      (machine-cell "machine K10b: the export's SHA-256 is the pin" +machine-rows-sha256+
        (sha256-hex (machine-export-text runtime))))))

(defun export-field (value)
  "VALUE as one field of the export: a list space-joined, :INFINITY INF,
   true and false spelled out, an empty value -."
  (cond ((eq value :infinity) "INF")
        ((eq value t) "true")
        ((null value) "-")
        ((keywordp value) (string-downcase (symbol-name value)))
        ((listp value) (format nil "~{~a~^ ~}" (mapcar #'export-field value)))
        (t (princ-to-string value))))

(defparameter +export-columns+
  '("k" "prefix-sha256" "instance" "machine" "version" "status" "c" "r" "e" "o"
    "unviable-p" "legal" "conflicts" "unviable-entries" "p" "deployment")
  "The export's columns: (definition version, log prefix) to (c, r, e,
   unviable-p, the legal verbs, the conflict entries, the deployment
   verdicts), with o, p and the instance's status beside them.")

(defun export-rows (runtime)
  "The export's rows for RUNTIME's log, each a list of strings in
   +EXPORT-COLUMNS+' order: for every prefix k (0 to the log's length) a
   fresh fold to k, one row an instance then existing (one row of - when
   none does), the deployment gate asked about every candidate of
   +DEPLOYMENT-CANDIDATES+ at that prefix."
  (let* ((log (runtime-log runtime))
         (texts (loop for i below (log-length log) collect (entry-text (log-entry log i)))))
    (loop for k from 0 to (log-length log)
          for projection = (fold-log log :end k)
          for prefix = (sha256-hex (format nil "~{~a~%~}" (subseq texts 0 k)))
          for deployment = (format nil "~{~a~^ ~}"
                                   (loop for (name version definition mappings) in +deployment-candidates+
                                         collect (format nil "~a=~(~a~)" name
                                                         (deployment-verdict projection (application-contract version)
                                                                             (funcall definition) :mappings mappings))))
          for snapshots = (projection-snapshot projection)
          append (if snapshots
                     (loop for s in snapshots
                           collect (list (princ-to-string k) prefix
                                         (export-field (getf s :id)) (export-field (getf s :machine))
                                         (export-field (getf s :version)) (export-field (getf s :status))
                                         (export-field (getf s :c)) (export-field (getf s :r))
                                         (export-field (getf s :e)) (export-field (getf s :o))
                                         (if (getf s :unviable) "true" "false")
                                         (export-field (getf s :legal)) (export-field (getf s :conflicts))
                                         (export-field (getf s :unviable-entries)) (export-field (getf s :p))
                                         deployment))
                     (list (append (list (princ-to-string k) prefix)
                                   (make-list 13 :initial-element "-")
                                   (list deployment)))))))

(defun tab-line (fields)
  "FIELDS, strings, joined by tabs."
  (with-output-to-string (s)
    (loop for (field . more) on fields
          do (write-string field s)
             (when more (write-char #\Tab s)))))

(defun machine-export-text (&optional (runtime (fixture-run)))
  "The export as tab-separated text: the header, then EXPORT-ROWS; where
   the layer cannot answer (at the base), the header and one line saying
   why, so the file exists from the first code commit."
  (with-output-to-string (out)
    (format out "~a~%" (tab-line +export-columns+))
    (handler-case (dolist (row (export-rows runtime))
                    (format out "~a~%" (tab-line row)))
      (error (e)
        (format out "# not built: ~a~%" (remove #\Newline (princ-to-string e)))))))
