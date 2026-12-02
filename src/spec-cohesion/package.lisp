;;;; package.lisp — cl-xml-vocabularies/spec-cohesion.

(defpackage #:cl-xml-vocabularies/spec-cohesion
  (:nicknames #:spec-cohesion)
  (:use #:cl)
  ;; IRIs are minted in one place (src/iri/iri.lisp)
  (:local-nicknames (#:iri #:cl-xml-vocabularies/iri))
  (:export
   ;; Public API — extraction
   #:build-index               ; walk source, return list of edges
   ;; Public API — cache (v0.18.26)
   #:edges                     ; lazy cache; (edges) or (edges :refresh t)
   #:refresh-cache             ; force rebuild after source changes
   #:*cached-edges*            ; the cache itself, for advanced use
   ;; Public API — queries (all default EDGES to (edges))
   #:sites-for-spec
   #:sites-for-spec-prefix
   #:specs-for-file
   #:specs-for-function
   #:coverage-gaps
   #:edges-by-spec-id
   #:edges-by-kind
   ;; Public API — spec corpus (v0.18.27)
   #:resolve-spec-id           ; spec-id + file-path → url, title, spec-name
   #:resolve-spec-id-for-key   ; spec-id + SPEC KEY → the same, without the guess
   #:edges-by-spec-id-and-key  ; one group per (section number, document)
   #:file-path-spec
   ;; Public API — emit
   #:emit-coverage-doc         ; write docs/spec-coverage.md
   #:emit-ontology-ttl         ; write docs/ontology/specs.ttl + cohesion.ttl
   ;; The ONE definition of the regenerate-this-artefact command, shared
   ;; by every header written here and by the FAIL line in
   ;; tools/ontology-freshness-check.lisp, so the two cannot disagree.
   #:regen-command             ; entry-point name -> runnable shell command
   ;; Public API — audit (Tier-1 → Tier-2 transition)
   #:audit-ontology            ; structural audit + OWL-RL annotations
   ;; Data accessors (edges are plists, but symbolic access is clearer)
   #:edge-declared-spec       ; the spec the citation NAMES, or NIL
   #:edge-role                ; a :spec-fragment edge's XLink role
   #:edge-title               ; a :spec-fragment edge's quoted phrase
   #:find-fragment-refs       ; the spec:KEY#FRAGMENT (role) “title” scanner
   #:+fragment-roles+
   #:edge-role                ; a :spec-fragment edge's XLink role
   #:edge-title               ; a :spec-fragment edge's quoted phrase
   #:find-fragment-refs       ; the spec:KEY#FRAGMENT (role) “title” scanner
   #:+fragment-roles+
   #:edge-slug                ; the author's name for what THIS use is for
   #:edge-revision            ; the draft revision a :spec-fragment edge names (KEY@REV)
   #:slug-at                  ; the @slug scanner (see +SLUG-MARK+)
   #:+slug-charset+
   #:edge-document            ; the project .md a :doc-section edge cites
   #:edge-section             ; that citation's bare §N (spec-id is qualified)
   #:document-present-p       ; does a cited document exist in the repo?
   #:edge-spec-key            ; declared, else the directory's guess
   #:edge-package             ; the file's in-package — makes edge-function resolvable
   #:edge-qualified-function  ; PACKAGE::NAME, or the prefixed name as written
   #:edge-spec-id
   #:edge-kind
   #:edge-file
   #:edge-line
   #:edge-function))
