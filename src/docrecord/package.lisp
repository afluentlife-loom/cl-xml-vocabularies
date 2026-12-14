;;;; package.lisp — docrecord: the typed record a docstring already is.
;;;;
;;;; A docstring in this tree is not prose with decorations. Measured
;;;; 2026-09-03 over src/ by top-level form: 906 carry a §-citation, 1,638
;;;; an uppercase cross-reference, 507 a date, 96 an "until <date>"
;;;; history clause, 73 a project-document path, 71 a stamped
;;;; measurement, 66 a commit SHA, 26 a memory link. Four scanners were
;;;; already reading five of those kinds, each by regex, each with a
;;;; measured failure mode. This package reads them ONCE, from the form
;;;; rather than the line, into one record — so the code graph, the
;;;; citation corpus and the gate consume a record and not a string.
;;;;
;;;; THE SIGILS ARE THE ONES ALREADY IN USE, codified rather than
;;;; invented — the measurement is in grammar.lisp. What is new is that
;;;; each has ONE meaning and the gate checks it (tools/docrecord-check).

(defpackage #:cl-xml-vocabularies/docrecord
  (:use #:cl)
  (:nicknames #:docrecord)
  ;; the SBCL facade: the one place src/ names SBCL's internals (internal record of 2026-12-06)
  (:local-nicknames (#:host #:cl-xml-vocabularies/host))
  (:export
   ;; the index
   #:index #:refresh #:records-for-file #:record-for #:report
   #:unresolved-definitions #:abstentions #:uppercase-definitions
   ;; one docstring -> one record (pure over text + lambda list)
   #:parse-docstring
   ;; record accessors (records are plists; symbolic access is clearer)
   #:record-name #:record-kind #:record-file #:record-line #:record-package
   #:record-lambda-list #:record-text
   #:record-definitions #:record-vocabulary #:record-code #:record-parameters
   #:record-uppercase-definitions #:record-citations #:record-documents
   #:record-spec-links
   #:record-links #:record-dates #:record-measured #:record-history #:record-shas
   ;; the write half — one literal in the source, escaping owned here
   #:update-docstring #:set-docstring #:edit-docstring #:docstring-literal
   #:docstring-write-error #:writer-self-test #:insert-docstring #:insert-self-test
   ;; maps — a document that references records and names their required slots
   #:parse-map #:map-files #:map-gaps #:map-problems #:map-report #:map-scaffold
   #:*maps-directory*
   ;; knobs
   #:*memory-directory* #:*definers*))
