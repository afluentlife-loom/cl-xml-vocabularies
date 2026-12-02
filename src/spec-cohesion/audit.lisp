;;;; audit.lisp — pattern-catalogue audit against the codebase ontology.
;;;;
;;;; Purpose dual:
;;;;
;;;;   1. Surface structural drift in the hand-written patterns.ttl and
;;;;      the generated specs.ttl + cohesion.ttl — files that move with
;;;;      the codebase and the corpus.
;;;;
;;;;   2. Each check carries an OWL-RL annotation: the axiom that, under
;;;;      OWL 2 RL entailment, would *enforce* (or simply derive) the
;;;;      property the check verifies. The shape of the audit then
;;;;      previews which OWL 2 RL features would be most load-bearing
;;;;      for Tier 2.
;;;;
;;;; The audit is dependency-free CL — patterns.ttl is parsed via
;;;; simple line scanning, not the project's Turtle reader, so this
;;;; module stays inside the lean spec-cohesion system. Round-trip
;;;; via the SPARQL evaluator already lives in /tmp/ontology-demo.lisp.
;;;;
;;;; Output: docs/ontology/audit-report.md — human-readable findings
;;;; plus the Tier-2 OWL-RL annotations.
;;;;
;;;; Public entry point: (audit-ontology).

(in-package #:cl-xml-vocabularies/spec-cohesion)

;;; ===================================================================
;;; Tiny TTL scanner — pattern-matched, not a full Turtle reader.
;;; ===================================================================
;;;
;;; patterns.ttl is hand-written in a regular shape: every instance
;;; declaration starts at column 0 with `:Name a ...` and the
;;; properties indent. We only need to extract:
;;;
;;;   - The set of subjects + the rdf:types they assert
;;;   - The set of (subject, predicate, literal-or-IRI) triples
;;;
;;; That's enough for every audit check below.

(defstruct ttl-fact
  subject     ; string, e.g. ":EbvDispatcher"
  predicate   ; string, e.g. ":locatedAt" or "a"
  object)     ; string, e.g. "\"src/...\"" or ":DecisionTableConsolidation"

(defun scan-patterns-ttl ()
  "Read docs/ontology/patterns.ttl and return a flat list of
   ttl-fact structs. The scanner handles the file's hand-written
   shape — `:S a :C ; :p1 v1 ; :p2 v2 .` paragraphs — without
   pretending to be a full Turtle parser."
  (let* ((path (merge-pathnames "docs/ontology/patterns.ttl"
                                (project-root)))
         (lines (uiop:read-file-lines path))
         (facts nil)
         (current-subject nil))
    (dolist (raw lines)
      (let ((line (string-trim '(#\Space #\Tab) raw)))
        (cond
          ;; Skip blank lines and comments.
          ((zerop (length line)))
          ((char= (char line 0) #\#))
          ;; Skip @prefix / @base declarations.
          ((or (uiop:string-prefix-p "@prefix" line)
               (uiop:string-prefix-p "@base"   line)))
          (t
           ;; If the line starts with ":" at column 0 of the original
           ;; (not the trimmed) line, it begins a new subject.
           (when (and (plusp (length raw))
                      (char= (char raw 0) #\:))
             (let ((space-pos (position #\Space line)))
               (when space-pos
                 (setf current-subject (subseq line 0 space-pos))
                 ;; Rest of the line after the subject is the first
                 ;; predicate-object clause — feed it back through.
                 (setf line (string-trim '(#\Space #\Tab)
                                         (subseq line space-pos))))))
           ;; Now `line` is a `predicate object[, object...] [;|.]` clause,
           ;; possibly without the subject prefix. Split on whitespace.
           (when (and current-subject (plusp (length line)))
             (let* ((trimmed (string-trim '(#\Space #\Tab #\; #\.) line))
                    (pieces (split-ws trimmed)))
               (when (>= (length pieces) 2)
                 (let ((pred (first pieces))
                       ;; Object is the remaining tokens joined back —
                       ;; preserves multi-word string literals.
                       (obj  (join-ws (rest pieces))))
                   (push (make-ttl-fact :subject current-subject
                                        :predicate pred
                                        :object obj)
                         facts)))))))))
    (nreverse facts)))

(defun split-ws (s)
  "Split S on runs of whitespace, but treat \"...\" as one token."
  (let ((out nil)
        (buf (make-string-output-stream))
        (in-string nil)
        (have-content nil))
    (loop for c across s do
      (cond
        ((and (not in-string) (or (char= c #\Space) (char= c #\Tab)))
         (when have-content
           (push (get-output-stream-string buf) out)
           (setf buf (make-string-output-stream)
                 have-content nil)))
        ((char= c #\")
         (write-char c buf)
         (setf in-string (not in-string)
               have-content t))
        (t
         (write-char c buf)
         (setf have-content t))))
    (let ((tail (get-output-stream-string buf)))
      (when (plusp (length tail))
        (push tail out)))
    (nreverse out)))

(defun join-ws (pieces)
  (with-output-to-string (out)
    (loop for (p . rest) on pieces do
      (write-string p out)
      (when rest (write-char #\Space out)))))

(defun facts-for-subject (subject facts)
  (remove-if-not (lambda (f) (string= (ttl-fact-subject f) subject))
                 facts))

(defun subjects-with-type (type-iri facts)
  (let ((seen (make-hash-table :test 'equal))
        (out  nil))
    (dolist (f facts)
      (when (and (string= (ttl-fact-predicate f) "a")
                 (search type-iri (ttl-fact-object f))
                 (not (gethash (ttl-fact-subject f) seen)))
        (setf (gethash (ttl-fact-subject f) seen) t)
        (push (ttl-fact-subject f) out)))
    (nreverse out)))

(defun fact-value (subject predicate facts)
  "Return the first object string for (subject predicate _) or NIL."
  (dolist (f facts)
    (when (and (string= (ttl-fact-subject f) subject)
               (string= (ttl-fact-predicate f) predicate))
      (return-from fact-value (ttl-fact-object f))))
  nil)

(defun fact-values (subject predicate facts)
  "Return *all* object strings for (subject predicate _)."
  (let ((out nil))
    (dolist (f facts)
      (when (and (string= (ttl-fact-subject f) subject)
                 (string= (ttl-fact-predicate f) predicate))
        (push (ttl-fact-object f) out)))
    (nreverse out)))

;;; ===================================================================
;;; Individual audits
;;; ===================================================================
;;;
;;; Each returns a plist:
;;;   (:id :kw :title "..." :findings (list of strings)
;;;    :owl-rl "axiom note for Tier 2")
;;;
;;; A finding is a structural drift the audit detected. Empty findings
;;; mean the property holds under the current ABox.

(defun audit-pattern-doc-coverage (facts)
  "Every pattern class with ≥3 instances must declare :patternDoc.
   Under OWL 2 RL: this would be an annotation-property completeness
   assertion (annotation properties are intentionally NOT inferred,
   but the cardinality min-3 → require-:patternDoc shape is exactly
   the kind of axiom OWL RL's qualified cardinality restrictions
   could express via SubClassOf(Pattern :hasPatternDoc some xsd:string)."
  (let ((pattern-classes
          ;; Classes that subClassOf an *Pattern abstract — collect
          ;; from the patterns.ttl text.
          (subjects-with-type "rdfs:Class" facts))
        (findings nil))
    (dolist (cls pattern-classes)
      (let* ((parent (fact-value cls "rdfs:subClassOf" facts))
             (instance-count
               (count-if (lambda (f)
                           (and (string= (ttl-fact-predicate f) "a")
                                (search cls (ttl-fact-object f))
                                (not (string= (ttl-fact-subject f) cls))))
                         facts))
             (has-doc (fact-value cls ":patternDoc" facts)))
        (when (and parent
                   (search "Pattern" parent)
                   ;; Skip the abstract supers themselves.
                   (not (member cls
                                '(":ArchitecturalPattern"
                                  ":MethodologyPattern"
                                  ":DocumentationPattern")
                                :test #'string=))
                   (>= instance-count 3)
                   (not has-doc))
          (push (format nil "~A has ~D instances but no :patternDoc"
                        cls instance-count)
                findings))))
    (list :id :pattern-doc-coverage
          :title "Pattern docs exist for promoted patterns"
          :findings (nreverse findings)
          :owl-rl "SubClassOf(Pattern (DataSomeValuesFrom :patternDoc xsd:string)) under qualified-cardinality enforcement. RL doesn't quite express 'count(instance) ≥ 3 → require doc' natively — that's a SHACL shape, not an OWL axiom. Notable: this audit would NOT translate cleanly to OWL 2 RL.")))

(defun audit-instance-located-at (facts)
  "Every PatternInstance must declare :locatedAt — patterns are
   anchored to code. Under OWL 2 RL: SubClassOf(PatternInstance
   (DataSomeValuesFrom :locatedAt xsd:string)) — this is exactly the
   shape OWL RL supports cleanly via owl:Restriction + owl:someValuesFrom."
  (let ((instances (subjects-with-type ":PatternInstance" facts))
        (findings  nil))
    (dolist (inst instances)
      (unless (fact-value inst ":locatedAt" facts)
        (push (format nil "~A lacks :locatedAt" inst) findings)))
    (list :id :instance-located-at
          :title "PatternInstance → :locatedAt completeness"
          :findings (nreverse findings)
          :owl-rl "SubClassOf(PatternInstance (DataSomeValuesFrom :locatedAt xsd:string)). Clean RL fit — owl:someValuesFrom on a data property is in the profile.")))

(defun audit-strict-mode-toggle-shape (facts)
  "Every StrictModeToggle instance must declare :forVariable.
   Under OWL 2 RL: SubClassOf(StrictModeToggle (DataSomeValuesFrom
   :forVariable xsd:string)) — class-specific shape constraint. RL
   supports this directly."
  (let ((toggles (subjects-with-type ":StrictModeToggle" facts))
        (findings nil))
    (dolist (toggle toggles)
      (unless (fact-value toggle ":forVariable" facts)
        (push (format nil "~A lacks :forVariable" toggle) findings)))
    (list :id :strict-mode-shape
          :title "StrictModeToggle instances declare :forVariable"
          :findings (nreverse findings)
          :owl-rl "SubClassOf(StrictModeToggle (DataSomeValuesFrom :forVariable xsd:string)). Same OWL-RL shape as :locatedAt — clean fit.")))

(defun audit-composes-with-symmetry (facts)
  "Audit :composesWith symmetry under two modes:

   (a) If :composesWith is declared a owl:SymmetricProperty in the
       TBox, the :owl-rl regime *derives* the reverse direction at
       query time. The hand-mirrored assertions are redundant; the
       audit just notes that the axiom carries the property.

   (b) If the axiom isn't declared (pre-Tier-2 / :simple regime),
       fall back to the strict hand-mirroring check.

   Phase 2.1 (v0.18.29) shipped owl:SymmetricProperty in
   src/rdf/owl-rl.lisp; patterns.ttl declares the axiom; this audit
   now exercises path (a)."
  (let* ((symmetric-p
           (some (lambda (f)
                   (and (string= (ttl-fact-subject f) ":composesWith")
                        (string= (ttl-fact-predicate f) "a")
                        (search "owl:SymmetricProperty"
                                (ttl-fact-object f))))
                 facts))
         (edges nil)
         (findings nil))
    (dolist (f facts)
      (when (string= (ttl-fact-predicate f) ":composesWith")
        (push (cons (ttl-fact-subject f) (ttl-fact-object f)) edges)))
    (unless symmetric-p
      (dolist (edge edges)
        (let ((reverse (cons (cdr edge) (car edge))))
          (unless (find reverse edges :test #'equal)
            (push (format nil "~A :composesWith ~A asserted, reverse missing (owl:SymmetricProperty not declared, regime defaults to :simple/:rdfs)"
                          (car edge) (cdr edge))
                  findings)))))
    (list :id :composes-with-symmetry
          :title ":composesWith symmetry"
          :findings (nreverse findings)
          :owl-rl (if symmetric-p
                      "**RETIRED under Tier-2 Phase 2.1.** owl:SymmetricProperty declared; reverse direction is derived by the :owl-rl saturator (src/rdf/owl-rl.lisp:apply-rule-prp-symp). The audit now passes by inference, not assertion — the brittle hand-mirroring that this audit caught on first Tier-1 run is no longer possible to introduce."
                      "SymmetricObjectProperty(:composesWith) — OWL 2 RL's bread and butter. Declare in TBox; reverse direction derives."))))

(defun audit-introduced-in-targets (facts)
  "Every :introducedIn value must be a declared :SessionArc.

   This check stays text-based deliberately. Even under :owl-rl with
   rdfs:range :SessionArc, *every* object of :introducedIn would be
   type-derived as :SessionArc — including typos. Inference makes
   typos invisible to a type-check; the explicit-declaration check
   is what catches them. So the audit's value is *strengthened* by
   Tier-2, not retired by it."
  (let ((arcs (subjects-with-type ":SessionArc" facts))
        (referenced (mapcar #'ttl-fact-object
                            (remove-if-not
                             (lambda (f)
                               (string= (ttl-fact-predicate f) ":introducedIn"))
                             facts)))
        (findings nil))
    (dolist (target referenced)
      (let ((trimmed (string-trim '(#\Space) target)))
        (unless (find trimmed arcs :test #'string=)
          (push (format nil ":introducedIn ~A — target not declared as :SessionArc"
                        trimmed)
                findings))))
    (list :id :introduced-in-targets
          :title ":introducedIn targets are declared SessionArcs"
          :findings (nreverse findings)
          :owl-rl "**Reframed v0.18.30 (Phase 2.2 review)**: rdfs:range :SessionArc (already in patterns.ttl) carries type-derivation under :rdfs and :owl-rl alike. But rdfs:range applied to a typo *derives the typo as a :SessionArc* — inference makes the typo invisible to a type-check. This audit's text-scan check is what catches typos; Tier-2 doesn't retire it, it strengthens it by contrast. To catch typos via inference you'd need owl:FunctionalProperty + owl:differentFrom (Phase 2.5) and a closed-world frame OWL-RL doesn't provide.")))

(defun audit-citation-coverage (edges)
  "For each :spec-section edge, is the spec known via *spec-prefixes*?
   Edges whose spec doesn't resolve indicate a corpus gap.
   Under OWL 2 RL: this is a data-completeness audit, not an OWL axiom
   — the resolver runs in Lisp, not in entailment."
  (let ((findings nil)
        (unresolved (make-hash-table :test 'equal)))
    (dolist (edge edges)
      (when (eq (edge-kind edge) :spec-section)
        (let* ((file (edge-file edge))
               (spec-key (file-path-spec file)))
          (unless spec-key
            (incf (gethash file unresolved 0))))))
    (loop for file being the hash-keys of unresolved
            using (hash-value count)
          do (push (format nil "file ~A has ~D spec-section edges but no spec-prefix mapping"
                           file count)
                   findings))
    (list :id :citation-coverage
          :title "Every cited file maps to a known spec"
          :findings (nreverse findings)
          :owl-rl "Not an OWL axiom — this is a data-source completeness check. Reflects extractor health, not ontology entailment.")))

(defun audit-section-curation-rate (edges)
  "Reports the curation rate — fraction of :spec-section edges whose
   spec-id is curated in *section-titles*. Informs how 'rich' the
   ontology actually is. Not an error condition: low rates just mean
   the section was cited but its title hasn't been looked up yet.
   Under OWL 2 RL: not applicable — this is corpus richness, not
   logical entailment."
  (let ((curated 0)
        (uncurated 0)
        (uncurated-set (make-hash-table :test 'equal)))
    (dolist (edge edges)
      (when (eq (edge-kind edge) :spec-section)
        (let* ((spec-id (edge-spec-id edge))
               (file (edge-file edge))
               ;; BY WHAT THE EDGE DECLARES, not by its directory. Reading
               ;; the file's directory made every RFC 3986 citation under
               ;; src/rdf/ resolve as Turtle, find no such section, and
               ;; count as UNCURATED — so this rate under-reported exactly
               ;; the citations that had done the most to be resolvable.
               (resolved (resolve-spec-id-for-key spec-id (edge-spec-key edge))))
          (cond
            ((and resolved (getf resolved :title))
             (incf curated))
            (t
             (incf uncurated)
             (let ((key (format nil "~A in ~A" spec-id file)))
               (setf (gethash key uncurated-set) t)))))))
    (let* ((total (+ curated uncurated))
           (rate (if (zerop total) 0 (/ curated total))))
      (list :id :section-curation-rate
            :title "Section-title curation rate"
            :findings (list
                       (format nil "~D / ~D :spec-section edges have curated titles (~,1F%)."
                               curated total (* 100 rate))
                       (format nil "~D distinct uncurated (spec-id × file) pairs."
                               (hash-table-count uncurated-set)))
            :owl-rl "Not OWL-modelable. The curation rate reflects how richly the spec corpus has been seeded with section titles — a corpus-quality metric, not a logical property."))))

;;; ===================================================================
;;; Driver — runs all audits, emits docs/ontology/audit-report.md
;;; ===================================================================

(defun run-all-audits (facts edges)
  "Every audit, in report order. Extracted from AUDIT-ONTOLOGY 2026-08-30
   so the generator and tools/ontology-freshness-check.lisp share ONE
   definition of \"all the audits\". Inline, the freshness check would
   have had to restate this list, and a restated list drifts: adding an
   audit here would have made the check assert the report against a
   report it no longer describes, and it would have passed."
  (list (audit-pattern-doc-coverage      facts)
        (audit-instance-located-at       facts)
        (audit-strict-mode-toggle-shape  facts)
        (audit-composes-with-symmetry    facts)
        (audit-introduced-in-targets     facts)
        (audit-citation-coverage         edges)
        (audit-section-curation-rate     edges)))

(defun audit-ontology ()
  "Run all audit checks. Returns the list of audit result plists and
   writes audit-report.md into *VIEWS-DIRECTORY* (untracked).

   Each audit has an :owl-rl annotation documenting what Tier 2's OWL
   2 RL entailment would change about the check — whether the check
   becomes redundant (axiom enforces it), structurally improves (axiom
   simplifies it), or remains a non-OWL data-completeness check."
  (let* ((facts (scan-patterns-ttl))
         (edges (edges))
         (results (run-all-audits facts edges))
         ;; an untracked view since 2026-10-02 (see *VIEWS-DIRECTORY*)
         (path (merge-pathnames "audit-report.md"
                                (merge-pathnames *views-directory* (project-root)))))
    (ensure-directories-exist path)
    (with-open-file (s path :direction :output
                            :if-exists :supersede
                            :if-does-not-exist :create
                            :external-format :utf-8)
      (write-audit-report s results facts edges))
    (values results path)))

(defun write-audit-report (s results facts edges)
  (format s "# Ontology Audit Report~%~%")
  (format s "Generated by `cl-xml-vocabularies/spec-cohesion:audit-ontology`.~%")
  (format s "Re-run after editing `docs/ontology/patterns.ttl` or after the~%")
  (format s "cohesion extractor picks up new citations, with:~%~%")
  ;; Runs as printed — see `regen-command'.
  (format s "    ~A~%~%" (regen-command "audit-ontology"))
  (format s "## Counts~%~%")
  (format s "- patterns.ttl facts: ~D~%" (length facts))
  (format s "- citation edges: ~D~%~%" (length edges))
  (format s "## Findings~%~%")
  (let ((clean t))
    (dolist (r results)
      (let ((findings (getf r :findings))
            (title    (getf r :title))
            (owl-rl   (getf r :owl-rl)))
        (format s "### ~A~%~%" title)
        (cond
          ((null findings)
           (format s "**No drift detected.**~%~%"))
          (t
           (setf clean nil)
           (dolist (f findings)
             (format s "- ~A~%" f))
           (format s "~%")))
        (format s "*OWL 2 RL note:* ~A~%~%" owl-rl)))
    (format s "## Summary~%~%")
    (format s "~A~%~%"
            (if clean
                "All structural audits pass under the current ABox."
                "Some audits surfaced drift — see findings above."))
    (format s "## Tier 2 implications~%~%")
    (format s "Of the 7 audits above:~%~%")
    (format s "- **Translates cleanly to OWL 2 RL**: 3 (instance-located-at,~%")
    (format s "  strict-mode-shape, introduced-in-targets) — `owl:someValuesFrom` +~%")
    (format s "  `owl:ObjectPropertyRange` carry these.~%")
    (format s "- **Becomes a derivation rather than a check**: 1~%")
    (format s "  (composes-with-symmetry) — `owl:SymmetricProperty` derives the~%")
    (format s "  inverse direction.~%")
    (format s "- **Remains a SHACL-shape concern**: 1 (pattern-doc-coverage) —~%")
    (format s "  count-conditional cardinality is outside OWL 2 RL.~%")
    (format s "- **Stays out-of-band (data completeness, not entailment)**: 2~%")
    (format s "  (citation-coverage, section-curation-rate).~%~%")
    (format s "**Tier-2 priority signal**: `owl:SymmetricProperty` +~%")
    (format s "`owl:ObjectPropertyRange` + `owl:someValuesFrom` are the three~%")
    (format s "axioms that pay for themselves under the *current* ontology.~%")
    (format s "Transitive properties (e.g. composition-transitive-closure)~%")
    (format s "would pay off only once the pattern-composition graph grows.~%")))
