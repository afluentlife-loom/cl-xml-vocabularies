;;;; emit.lisp — render the extracted index as docs/spec-coverage.md.
;;;;
;;;; The emitted markdown is the static, browsable form of the
;;;; spec↔code graph. It lists every spec-id (sections, anchors,
;;;; test-ids), every site that cites it, and coverage-gap summaries.
;;;;
;;;; Sections:
;;;;   1. Headline counts
;;;;   2. Spec-section citations (sorted by section)
;;;;   3. Project-document citations (sorted by document + section)
;;;;   4. @grammar/<topic> anchors (sorted by topic)
;;;;   5. W3C test-id references (sorted by id)
;;;;   6. Coverage gaps (audit starting point)
;;;;
;;;; The file regenerates from scratch each emit; don't hand-edit.

(in-package #:cl-xml-vocabularies/spec-cohesion)

;;; ===================================================================
;;; The remediation string — ONE definition
;;; ===================================================================
;;;
;;; WHY THIS IS A FUNCTION AND NOT FOUR LITERALS. Every generated
;;; artefact this package writes carries a header naming the command
;;; that regenerates it, and tools/ontology-freshness-check.lisp prints
;;; the same command on the FAIL line. Until 2026-09-01 all four said
;;; `(spec-cohesion:emit-ontology-ttl)' or its siblings, and none of
;;; them ran: each dies at READ time with
;;; SIMPLE-READER-PACKAGE-ERROR, "Package SPEC-COHESION does not
;;; exist", before any function is looked up.
;;;
;;; AND THE OBVIOUS READING OF THAT MESSAGE IS WRONG, which is worth a
;;; paragraph because it is the reading this file's own house style
;;; invites. It is NOT that `spec-cohesion' is a package-local nickname
;;; invisible to a CL-USER REPL: package.lisp declares it in
;;; `(:nicknames #:spec-cohesion)', which is global, and once the system
;;; is loaded the short form reads perfectly well in CL-USER. Measured
;;; both ways 2026-09-01.
;;;
;;; The package simply DOES NOT EXIST YET, and reading precedes loading.
;;; It comes from a system of its own — NOT from
;;; cl-xml-vocabularies/impl, because this extractor is `:depends-on ()'
;;; on purpose — so nothing that loads the engine brings it with it.
;;; Checked in the live lisp-eval image the same day: impl loaded, every
;;; spec-cohesion package absent.
;;;
;;; So THE LOAD-SYSTEM LINE IS THE LOAD-BEARING HALF, and the qualified
;;; name is defence in depth. A nickname is a claim the defpackage can
;;; withdraw, and this project already runs two prefixes that name
;;; different packages to different readers (`FN' and `DOM'), so a
;;; remediation that survives losing its nickname is worth the
;;; characters.
;;;
;;; Measured 2026-09-01: the printed command cost two failed cold runs
;;; before a working invocation was found. That is the same failure the
;;; heap refusals in tools/verify-everything.lisp and
;;; tools/xslt30-survey.sh exist to prevent — name the exact command, so
;;; the failure is a message rather than a mystery — and the freshness
;;; guard was naming a command that does not work.
;;;
;;; A remediation string is a CLAIM, and it ages exactly the way the
;;; artefacts around it do. One definition is what stops the four copies
;;; disagreeing; that the FAIL line and the file header render from the
;;; same call is why they cannot.

(defun regen-command (entry-point)
  "The shell command that regenerates a spec-cohesion artefact, runnable
   AS PRINTED from the project root. ENTRY-POINT is the exported
   function's name, a string.

   The load-system line that has to precede the call, and the fully
   qualified package name — in that order of importance; see the
   commentary above for which half the READ error was actually about.
   Verified 2026-09-01 cold: 0.3s for all three entry points, because
   this system depends on nothing."
  (format nil "sbcl --non-interactive ~
               --eval '(asdf:load-system \"cl-xml-vocabularies/spec-cohesion\")' ~
               --eval '(cl-xml-vocabularies/spec-cohesion:~A)'"
          entry-point))

(defun emit-coverage-doc (&key (output (concatenate 'string *views-directory*
                                                    "spec-coverage.md"))
                              (root-rel "src/"))
  "Walk the source tree under ROOT-REL, extract edges, write the
   coverage report to OUTPUT (relative to project root) — by default an
   untracked view in *VIEWS-DIRECTORY*; docs/spec-coverage.md was retired
   2026-10-02. Returns the absolute pathname written."
  (let* ((edges (build-index :root-rel root-rel))
         (out-path (merge-pathnames output (project-root))))
    (ensure-directories-exist out-path)
    (with-open-file (s out-path :direction :output
                                :if-exists :supersede
                                :if-does-not-exist :create
                                :external-format :utf-8)
      (emit-coverage-stream s edges))
    out-path))

(defun emit-coverage-stream (s edges)
  "Write the coverage report to stream S. Public so callers can
   redirect to *standard-output* etc."
  (let ((by-kind (edges-by-kind edges))
        (gaps (coverage-gaps edges)))
    (emit-header s edges by-kind)
    ;; Spec sections bucket by (id . spec); the other two kinds have no
    ;; spec to bucket ON — `@grammar/x` and `W3C bev-6` name themselves,
    ;; and running them through EDGE-SPEC-KEY would split each id by the
    ;; DIRECTORY its sites happen to sit in, which is not a distinction
    ;; about the citation.
    (emit-spec-groups s "Spec-section citations"
                      (edges-by-spec-id-and-key (getf by-kind :spec-section)))
    (emit-doc-sections s (edges-by-spec-id (getf by-kind :doc-section)))
    (emit-id-groups s "Grammar production anchors"
                    (edges-by-spec-id (getf by-kind :grammar-anchor)))
    (emit-id-groups s "W3C test-ID references"
                    (edges-by-spec-id (getf by-kind :test-id)))
    (emit-gaps s gaps)))

(defun emit-header (s edges by-kind)
  "Write the report's title, the regeneration command and the headline-count table for EDGES, partitioned BY-KIND, to S."
  (format s "# Spec ↔ Code Cohesion~%~%")
  (format s "Generated by `cl-xml-vocabularies/spec-cohesion:emit-coverage-doc` ~
             walking `src/`. Hand-edits will be overwritten.~%~%")
  (format s "Re-generate with:~%~%    ~A~%~%" (regen-command "emit-coverage-doc"))
  (format s "## Headline counts~%~%")
  (format s "| Edge kind | Distinct ids | Total edges |~%")
  (format s "|---|---|---|~%")
  (format s "| Spec sections (§N.N) | ~D | ~D |~%"
          (count-distinct (getf by-kind :spec-section))
          (length (getf by-kind :spec-section)))
  (format s "| Project-document sections (`doc.md §N`) | ~D | ~D |~%"
          (count-distinct (getf by-kind :doc-section))
          (length (getf by-kind :doc-section)))
  (format s "| Grammar anchors (@grammar/...) | ~D | ~D |~%"
          (count-distinct (getf by-kind :grammar-anchor))
          (length (getf by-kind :grammar-anchor)))
  (format s "| Test IDs (W3C ...) | ~D | ~D |~%"
          (count-distinct (getf by-kind :test-id))
          (length (getf by-kind :test-id)))
  (format s "| **All** | **~D** | **~D** |~%"
          (count-distinct edges)
          (length edges))
  (format s "~%"))

(defun count-distinct (edges)
  "How many distinct spec-ids EDGES carry."
  (let ((seen (make-hash-table :test 'equal)))
    (dolist (e edges) (setf (gethash (edge-spec-id e) seen) t))
    (hash-table-count seen)))

(defun emit-sites (s sites)
  "One `- file — function` bullet per edge in SITES, to S, then a blank
   line.

   NO LINE NUMBER, since 2026-09-20. It used to read `file:line —
   function', and the line was the reason this document churned on
   every insertion anywhere above a citation: a 117-line addition to
   src/coercion-kernel/convert.lisp moved hundreds of bullets that
   described nothing that had changed. The function name is the stable
   half and was already here; the coordinate was the half that moved.

   A reader who wants to jump looks the name up — `code-document',
   `cg:', `sm:', `clgrep' are all keyed by name, and looking a
   reference up by coordinate is the same smell as generating one
   (memory:feedback_references_to_identities_not_coordinates).

   DEDUPLICATED, which the line number was previously hiding: several
   citations from one function to one section produced several
   identical-but-for-the-line bullets, and without the line they are
   the same fact written more than once. Collapsing them is what the
   document meant to say."
  (let ((seen (make-hash-table :test #'equal)))
    (dolist (e sites)
      (let ((row (list (edge-file e) (edge-function e))))
        (unless (gethash row seen)
          (setf (gethash row seen) t)
          (format s "- `~A`~@[ — `~A`~]~%" (edge-file e) (edge-function e))))))
  (format s "~%"))

(defun emit-id-groups (s title groups)
  "Sections keyed by id alone — GROUPS is an alist of (ID . SITES).
   For the kinds that name themselves and resolve to no document."
  (format s "## ~A~%~%" title)
  (if (null groups)
      (format s "_None._~%~%")
      (dolist (group groups)
        (format s "### `~A` — ~D site~:P~%~%" (car group) (length (cdr group)))
        (emit-sites s (cdr group)))))

(defun emit-spec-groups (s title groups)
  "Sections keyed by (ID . SPEC-KEY) — GROUPS from EDGES-BY-SPEC-ID-AND-KEY.

   ONE HEADING PER (SECTION NUMBER, DOCUMENT), not per section number.
   Grouping on the number alone made `§3.1` a single heading over RFC
   3986, SPARQL Update and every other document that has one, carrying a
   single link that could only be right for one of them.

   The document is part of the heading TEXT, which is what keeps the
   headings distinct now that a number can appear more than once — and
   incidentally what keeps their anchors distinct, since a Markdown slug
   is made from the text.

   Three render levels, degrading rather than inventing:
     full entry   [§5.2.2](url#anchor) — Transform References — _RFC 3986_
     spec only    [§5.3](landing-page) — _RFC 3986_
     no spec key  `§3.11.1.1`   (declares nothing, directory maps nothing)"
  (format s "## ~A~%~%" title)
  (when groups
    (format s "One heading per (section number, document): the same number ~
               in two specifications is two rows, because it is two ~
               sections. ~D heading~:P over ~D distinct number~:P.~%~%"
            (length groups)
            (length (remove-duplicates (mapcar #'caar groups) :test #'equal))))
  (if (null groups)
      (format s "_None._~%~%")
      (dolist (group groups)
        (let* ((id (car (car group)))
               (spec-key (cdr (car group)))
               (sites (cdr group))
               (r (resolve-spec-id-for-key id spec-key)))
          (cond
            ((and r (getf r :title))
             (format s "### [`~A`](~A) — ~A — _~A_ — ~D site~:P~%~%"
                     id (getf r :url) (getf r :title) (getf r :spec) (length sites)))
            (r
             (format s "### [`~A`](~A) — _~A_ — ~D site~:P~%~%"
                     id (getf r :url) (getf r :spec) (length sites)))
            (t
             (format s "### `~A` — ~D site~:P~%~%" id (length sites))))
          (emit-sites s sites)))))

(defparameter +doc-link-prefix+ "../"
  "Path prefix that turns a project-relative document path into a link
   that works from the emitted report. The report is written to
   `docs/spec-coverage.md`, one level down, so `../docs/foo.md` is the
   sibling. Emitted as a link only when the document actually exists.")

(defun emit-doc-sections (s groups)
  "Render project-document citations — the same § tokens, a different
   referent. GROUPS is an alist of (QUALIFIED-ID . SITES) from
   EDGES-BY-SPEC-ID; the id is already `doc.md §N`, so it names itself.

   These are NOT resolved against the spec corpus, and that is the point
   of the section existing. Before 2026-09-03 they were rendered in the
   list above this one, under whatever specification the citing file's
   directory maps to: the report said `docs/xspec-harness-spec.md §4.2`
   was XSLT 3.0's \"XDM versions\" and `docs/xquery-context-scope.md §4`
   was XQuery 3.1's \"Modules and Prologs\".

   Two render levels: a link to the document when it is a file in this
   repository, and a marked plain id when it is not — a memory topic
   file, or a name that wrapped across comment lines and arrived as its
   tail."
  (format s "## Project-document citations~%~%")
  (cond
    ((null groups)
     (format s "_None._~%~%"))
    (t
     (format s "Sections of documents in this repository, not of a W3C ~
                specification. The section number is qualified by the ~
                document because `§4` names nothing on its own. A derived ~
                project document (typing-rung-scope, static-typing-scope, ~
                scaffold-mutation-spec) is NOT listed here: the corpus ~
                resolves it, so it appears above with a deep link.~%~%")
     (dolist (group groups)
       (let* ((sites (cdr group))
              (doc (edge-document (first sites)))
              (section (edge-section (first sites)))
              (present (document-present-p doc)))
         (cond
           (present
            (format s "### [`~A`](~A~A) ~A — ~D site~:P~%~%"
                    doc +doc-link-prefix+ doc section (length sites)))
           (t
            (format s "### `~A` ~A — ~D site~:P — _not a file in this repo_~%~%"
                    doc section (length sites))))
         (emit-sites s sites))))))

(defun emit-gaps (s gaps)
  "Write the coverage-gap sections — files without citations, spec-ids cited once, documents cited but absent, single-site grammar anchors — from the GAPS plist to S."
  (format s "## Coverage gaps (audit starting points)~%~%")

  (let ((files-no-spec (getf gaps :files-no-spec)))
    (format s "### Files with zero spec citations (~D)~%~%"
            (length files-no-spec))
    (cond
      ((null files-no-spec) (format s "_None._~%~%"))
      (t (format s "These files have no `§`, `@grammar/`, or `W3C` ~
                    citation. Many are intentional (utility / glue / ~
                    package files); audit periodically for spec gaps.~%~%")
         (dolist (f files-no-spec)
           (format s "- `~A`~%" f))
         (format s "~%"))))

  (let ((once (getf gaps :spec-once-only)))
    (format s "### Spec-ids cited exactly once (~D)~%~%" (length once))
    (cond
      ((null once) (format s "_None._~%~%"))
      (t (format s "Citing a spec section in only one place may be ~
                    correct (single implementation site) or may ~
                    indicate the cross-references haven't been stamped ~
                    yet. Worth scanning for anchor-stamp opportunities.~%~%")
         (dolist (id once)
           (format s "- `~A`~%" id))
         (format s "~%"))))

  (let ((docs (getf gaps :unresolved-documents)))
    (format s "### Project documents cited but not present (~D)~%~%"
            (length docs))
    (cond
      ((null docs) (format s "_None._~%~%"))
      (t (format s "A `<name>.md §N` citation whose document is not a file ~
                    in this repository. Either the document lives ~
                    elsewhere (a memory topic file, say), or the name the ~
                    scanner saw is partial — this scanner reads one line ~
                    at a time, so a path broken across a comment wrap ~
                    arrives as its tail.~%~%")
         (dolist (d docs)
           (format s "- `~A`~%" d))
         (format s "~%"))))

  (let ((singletons (getf gaps :grammar-singletons)))
    (format s "### `@grammar/` anchors with only one site (~D)~%~%"
            (length singletons))
    (cond
      ((null singletons) (format s "_None._~%~%"))
      (t (format s "Single-site `@grammar/` topics may be intentional ~
                    (single-file topics that don't need cross-references) ~
                    or may be missing their cross-reference stamps in ~
                    related files. Audit when fixing a related grammar ~
                    production.~%~%")
         (dolist (id singletons)
           (format s "- `~A`~%" id))
         (format s "~%")))))
