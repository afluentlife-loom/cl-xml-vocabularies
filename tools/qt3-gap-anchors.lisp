;;;; qt3-gap-anchors.lisp — the join between the QT3 skip ledgers and
;;;; the tracked W3C documents.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Why this exists
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; The QT3 gate skips ~3,000 cases. Measured 2026-08-30, 2,964 of them
;;;; classify with NO evaluation at all — `qt3-case-applicability` is
;;;; pure XML over the corpus, and the parse decision needs only the
;;;; reader. Two of those buckets carry an identifier that the tracked
;;;; specification documents already anchor on:
;;;;
;;;;   *qt3-known-expected-error-skips* names an ERROR CODE per case,
;;;;   and F&O 3.1 / XPath 3.1 anchor every code as `ERR<code>`.
;;;;
;;;;   `prod/X.xml` names a GRAMMAR PRODUCTION, and XQuery 3.1 anchors
;;;;   every production as `doc-xquery31-X` / `prod-xquery31-X`.
;;;;
;;;; So "which part of which specification is this skip about" was
;;;; answerable all along and answered nowhere: `docs/ontology/anchors.ttl`
;;;; holds 233 anchors, all SPARQL Query; `sections-derived.lisp` covers
;;;; 15 specs by section NUMBER and holds zero `ERR` anchors.
;;;;
;;;; This file writes that join down, generated rather than typed, and
;;;; CHECK holds it to the documents in both directions.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; What makes the anchors trustworthy
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; Nothing here CHOOSES an anchor. `ERR` + the ledger's code, and
;;;; `doc-xquery31-` + the set's production, are mechanical — there is no
;;;; human judgment to get wrong. What could go wrong is the anchor not
;;;; being there, so every emitted anchor is looked up in the tracked
;;;; document before it is written, and CHECK looks it up again.
;;;;
;;;; The fifth section is different: it is the driver's own §-citations,
;;;; resolved through `spec-cohesion`. Those ARE hand-written prose, and
;;;; they are reproduced rather than invented — this file does not add
;;;; citations to buckets that have none. The buckets with no anchor are
;;;; listed as having none: a ledger that quietly covered only the
;;;; anchorable part would read as complete.

(defpackage #:qt3-gap-anchors
  (:use #:cl)
  (:export #:emit #:check #:*document*))

(in-package #:qt3-gap-anchors)

(defparameter *document* "build/citation-views/qt3-gap-anchors.md"
  "Where EMIT writes the join, project-relative: an UNTRACKED view, beside
   the citation graph's (tools/citation-graph.lisp write-views). Until
   2026-10-02 it was docs/qt3-gap-anchors.md, committed and inspected for
   staleness — and it went stale when the driver's own citations were
   repaired (narrative citation-graph-on-edit-2026-10). CHECK holds the JOIN
   to the documents; nothing holds a copy of it.")

(defparameter *retired-document* "docs/qt3-gap-anchors.md"
  "The tracked copy the view replaced. CHECK asserts it stays untracked.")

(defun project-root ()
  (asdf:system-source-directory :cl-xml-vocabularies))

(defun spec-dir ()
  (merge-pathnames "specs/" (project-root)))

(defun squash (s)
  "Collapse a multi-line declared reason onto one line, for a table cell."
  (let ((out (make-string-output-stream)) (pending nil) (started nil))
    (loop for ch across s
          do (if (member ch '(#\Space #\Tab #\Newline #\Return))
                 (when started (setf pending t))
                 (progn (when pending (write-char #\Space out) (setf pending nil))
                        (write-char ch out) (setf started t))))
    (get-output-stream-string out)))

;;; ===================================================================
;;; Declared exceptions — an identifier this file CANNOT anchor
;;; ===================================================================
;;;
;;; Each entry is a claim that gets falsified every gate run: CHECK
;;; fails if an exception's identifier turns out to be anchorable after
;;; all. A ratchet whose entries are never re-tested is a list of things
;;; that used to be true.

(defparameter *unanchorable-productions*
  '(("ArrowPostfix"
     . "A QT3 set name, not a REC production. XQuery 3.1 spells the two
        halves ArrowExpr and PostfixExpr; the corpus invented the
        compound for the test set, so there is nothing in the document
        to point at."))
  "Production names from `prod/*.xml` with no anchor, and why.")

(defparameter *unanchorable-codes*
  '(("Q{http://www.example.com/}EXER3141"
     . "A user-defined error raised by fn:error in the test itself. Not
        a specification code; no W3C document defines it.")
    ("XPST0005,XPTY0004"
     . "Two codes in one ledger cell. A data-shape defect in the ledger
        rather than a missing anchor — both codes anchor individually."))
  "Error codes from the ledgers with no `ERR<code>` anchor, and why.")

;;; ===================================================================
;;; Buckets with no anchor at all — named, not omitted
;;; ===================================================================

(defparameter *unanchored-buckets*
  '(("unsupported assertion kind"
     "check-qt3-assertion-element"
     "The QT3 catalog's own vocabulary (assert-xml, assert-permutation,
      assert, assert-count) — test/qt3tests/catalog-schema.xsd, not a W3C
      Recommendation. Tracked, but not a spec in the corpus.")
    ("feature: advanced-uca-fallback, non_unicode_codepoint_collation"
     "*qt3-unsupported-features*"
     "Same: declared in the driver without a §-citation.")
    ("unicode-version"
     "qt3-unmet-dependency"
     "The driver cites catalog bug numbers (#29444, #29630) — W3C
      Bugzilla entries rather than specification sections.")
    ("xml-version, spec (another XPath edition)"
     "qt3-unmet-dependency, qt3-case-applicability"
     "A version pin, not a rule: the case asserts another edition's
      answer. What would be anchored is the edition itself, which the
      dependency already names."))
  "Skip buckets this join does not reach. Listed so the ledger cannot be
   read as covering the whole skip set.")

;;; ===================================================================
;;; The tracked documents
;;; ===================================================================

(defun derived-specs ()
  "Spec key → tracked filename, from `section-anchors:*checked-specs*`.

   Read from that file rather than copied: two tables naming the same
   documents is exactly the disagreement `qt3-case-applicability`'s
   docstring was written about. NIL when the table cannot be reached —
   the caller reports UNCHECKED rather than proceeding on a guess."
  (let ((sym (and (find-package "SECTION-ANCHORS")
                  (find-symbol "*CHECKED-SPECS*" "SECTION-ANCHORS"))))
    (and sym (boundp sym) (symbol-value sym))))

(defun ensure-section-anchors ()
  "Load tools/section-anchor-check.lisp if its package is not present."
  (unless (find-package "SECTION-ANCHORS")
    (let ((f (merge-pathnames "tools/section-anchor-check.lisp" (project-root))))
      (when (probe-file f) (handler-case (load f) (error () nil)))))
  (derived-specs))

(defvar *id-cache* (make-hash-table :test #'eq)
  "Spec key → hash-table of every @id in that tracked document.")

(defun pkg-sym (package name)
  "FIND-SYMBOL that answers NIL for a MISSING PACKAGE instead of signalling.

   `(find-symbol name \"NO-SUCH-PACKAGE\")` does not return NIL — it
   signals PACKAGE-DOES-NOT-EXIST, because a string package designator
   must denote a package. Every reachability guard in this file is
   written as though it returned NIL, so before 2026-08-31 those guards
   COULD NOT FIRE: `check` says it reports UNCHECKED when the QT3
   ledgers are unreachable, and `spec-ids` says it answers NIL when the
   DOM is not loaded, and both of them crashed instead. Measured by
   running `emit` in an image with nothing loaded.

   `derived-specs` above already had the correct idiom — the
   `find-package` guard in front — so this is that one form factored
   out and applied to the seven sites that lacked it, not a new
   invention.

   Verified both ways on a pre-fix tree and a fixed one: `(check)` in an
   image with nothing loaded CRASHED with PACKAGE-DOES-NOT-EXIST before
   this, and now returns (values 0 0 1) — the skip its own text promises.
   That path runs in the gate, so it was a false claim in a checked
   file, not merely an unused branch."
  (let ((p (find-package package)))
    (and p (find-symbol name p))))

(defun dom-sym (name) (pkg-sym "CL-XML-VOCABULARIES/DOM" name))

(defun sc-sym (name) (pkg-sym "CL-XML-VOCABULARIES/SPEC-COHESION" name))

(defun test-sym (name) (pkg-sym "CL-XML-VOCABULARIES/TEST" name))

(defun spec-ids (key)
  "Every @id in KEY's tracked document, as a hash-table. NIL when the
   spec has no tracked document, or the DOM is not loaded."
  (or (gethash key *id-cache*)
      (let ((file (cdr (assoc key (derived-specs)))))
        (when file
          (let ((path (merge-pathnames file (spec-dir)))
                (parse (dom-sym "PARSE-XML"))
                (kind (dom-sym "NODE-TYPE"))
                (kids (dom-sym "CHILD-NODES"))
                (attr (test-sym "ATTRIBUTE-VALUE")))
            (when (and (probe-file path) parse kind kids attr)
              (let ((ids (make-hash-table :test #'equal)))
                (labels ((walk (n)
                           (when (eq :element (funcall kind n))
                             (let ((v (funcall attr n "id")))
                               (when v (setf (gethash v ids) t))))
                           (dolist (c (funcall kids n)) (walk c))))
                  (walk (funcall parse path)))
                (setf (gethash key *id-cache*) ids))))))))

(defun anchored-p (key id)
  "Is ID an @id in KEY's tracked document?"
  (let ((ids (spec-ids key))) (and ids (gethash id ids) t)))

(defvar *text-cache* (make-hash-table :test #'eq)
  "Spec key → the tracked document's STRING VALUE, whitespace squeezed.")

(defun spec-text (key)
  "KEY's tracked document as one squeezed string, or NIL.

   The string VALUE, not the source: a normative sentence in these
   documents runs through half a dozen elements — `SequenceType
   Matching` is a link, `err:XPTY0004` is a link, and the source wraps
   between them — so a quote checked against the raw markup can only
   ever be a quote short enough to fit inside one element, which is
   exactly the quote not worth checking."
  (or (gethash key *text-cache*)
      (let ((file (cdr (assoc key (derived-specs)))))
        (when file
          (let ((path (merge-pathnames file (spec-dir)))
                (parse (dom-sym "PARSE-XML"))
                (string-value (dom-sym "STRING-VALUE")))
            (when (and (probe-file path) parse string-value)
              (setf (gethash key *text-cache*)
                    (squash (funcall string-value (funcall parse path))))))))))

(defun spec-meta (key)
  (let ((meta (sc-sym "*SPEC-META*")))
    (and meta (boundp meta) (cdr (assoc key (symbol-value meta))))))

(defun url-for (key id)
  (let ((meta (spec-meta key)))
    (when meta (format nil "~A#~A" (getf meta :url-base) id))))

(defun spec-short (key)
  (let ((meta (spec-meta key)))
    (if meta (getf meta :short) (string-downcase (symbol-name key)))))

(defun anchor-cell (key id)
  "A markdown table cell for an anchor, or an em dash when there is none."
  (if (and key id (url-for key id))
      (format nil "[`~A`](~A)" id (url-for key id))
      "—"))

;;; ===================================================================
;;; The joins
;;; ===================================================================

(defun ledger (name)
  (let ((s (test-sym name)))
    (and s (boundp s) (symbol-value s))))

(defun ledger-bound-p (name)
  "Is the ledger NAME reachable — its symbol bound in the test package?
   Reachable is not non-empty: an empty ledger is the goal state (all four
   were drained by Q1-Q3, 2026-10-09), and reading it as `unreachable'
   reported the suite UNCHECKED on the day it had nothing left to anchor."
  (let ((s (test-sym name)))
    (and s (boundp s))))

(defparameter +error-code-specs+ '(:fn-31 :xpath-31 :xquery-31)
  "Documents searched for an `ERR<code>` anchor, in order. F&O defines
   the FO* families, XPath the XP* static and type errors; XQuery is
   searched last, for the codes only it raises.")

(defun code-anchor (code)
  "(spec-key . anchor-id) for an error CODE, or NIL."
  (let ((id (format nil "ERR~A" code)))
    (dolist (key +error-code-specs+ nil)
      (when (anchored-p key id) (return (cons key id))))))

;;; -------------------------------------------------------------------
;;; The RULE behind a code, as distinct from the code's entry
;;; -------------------------------------------------------------------
;;;
;;; `code-anchor` above lands in the error LIST — appendix F of XPath
;;; 3.1, appendix C of F&O — which says what a code MEANS. Every row of
;;; the expected-error ledger is a refusal the engine does not perform,
;;; and a refusal is a RULE: what must be true for the code to be
;;; raised, which the error list never states.
;;;
;;; Opened 2026-08-30 by the observation that XPTY0004 is a
;;; SEQUENCE TYPE MISMATCH and its requirement is enumerated in the
;;; subsections of §2.5.5 SequenceType Matching. Both halves of that
;;; measured true, and the second half is why nothing here picks A
;;; section: §3.1.5.2 delegates to §2.5.5 in so many words, AND XPath
;;; 3.1 raises XPTY0004 from thirteen sections in all. A single "the
;;; rule for XPTY0004" pointer would trade a shallow right answer for a
;;; confident wrong one, so the whole set is rendered.

(defparameter +rule-delegation-quote+
  '(:spec :xpath-31 :anchor "id-function-conversion-rules" :section "3.1.5.2"
    :text "If, after the above conversions, the resulting value does not \
match the expected type according to the rules for SequenceType Matching, \
a type error is raised [err:XPTY0004].")
  "The sentence section 2 rests on, checked against the tracked document.

   ONE COPY, rendered from here rather than typed into the prose, because
   a quote that appears twice is a quote that can disagree with itself.
   CHECK asserts it is a substring of XPath 3.1's squeezed string value;
   the section it anchors must also be a live raise site in
   `*derived-error-raise-sites*`, so the claim fails in two independent
   ways rather than one.

   It is quoted rather than paraphrased because it is the sentence that
   makes §2.5.5 the rule for the largest QT3 bucket — a reader who
   thought the function-call door had type rules of its own is answered
   by the words `according to the rules for SequenceType Matching` and
   by nothing shorter.")

(defparameter +raise-site-specs+ '(:xpath-31 :fn-31 :xquery-31 :ser-31)
  "Documents `raise-site-rows` consults, in rendering order. These are
   the four tracked documents that spell error codes `err:CODE`; XSLT
   3.0/2.0 spell theirs `[ERR XTDE1450]` and are covered by neither this
   table nor the generator that builds it — see tools/error-raise-sites.sh,
   which names every omitted document and why.")

(defun derived-sections (key)
  "((number anchor title) …) for KEY, from `*derived-section-titles*`."
  (let ((sym (sc-sym "*DERIVED-SECTION-TITLES*")))
    (and sym (boundp sym) (cdr (assoc key (symbol-value sym))))))

(defun derived-raise-sites (key)
  "((code defining-section linked unlinked) …) for KEY."
  (let ((sym (sc-sym "*DERIVED-ERROR-RAISE-SITES*")))
    (and sym (boundp sym) (cdr (assoc key (symbol-value sym))))))

(defun section< (a b)
  "Order two dotted section numbers componentwise: 2.5.5 before 2.10,
   which `string<` gets backwards."
  (labels ((parts (s) (loop with start = 0
                           for dot = (position #\. s :start start)
                           collect (parse-integer s :start start :end dot :junk-allowed t)
                           while dot do (setf start (1+ dot)))))
    (loop for x in (parts a) for y in (parts b)
          do (cond ((null x) (return t)) ((null y) (return nil))
                   ((< x y) (return t)) ((> x y) (return nil)))
          finally (return (< (length (parts a)) (length (parts b)))))))

(defun raise-site-rows (code)
  "((spec-key anchor number title mentions) …) — every section of every
   tracked document that mentions CODE, minus the section that DEFINES
   it, sorted by document then section number.

   NUMBER and TITLE come from `*derived-section-titles*` and are NIL for
   a lettered appendix, which that table does not cover. Kept rather
   than dropped: an unnumbered row is the change log or the error list
   mentioning the code, and saying so is the honest rendering of a table
   that covers the numbered body only."
  (let (rows)
    (dolist (key +raise-site-specs+)
      (let ((row (find code (derived-raise-sites key) :key #'first :test #'equal)))
        (when row
          (destructuring-bind (c defining linked unlinked) row
            (declare (ignore c))
            (dolist (site (append linked unlinked))
              (let ((anchor (car site)))
                (unless (equal anchor defining)
                  (let ((s (find anchor (derived-sections key) :key #'second :test #'equal)))
                    (push (list key anchor (first s) (third s) (cdr site)) rows)))))))))
    (sort (nreverse rows)
          (lambda (a b)
            (let ((ka (position (first a) +raise-site-specs+))
                  (kb (position (first b) +raise-site-specs+)))
              (cond ((/= ka kb) (< ka kb))
                    ((and (third a) (third b)) (section< (third a) (third b)))
                    ((third a) t)
                    ((third b) nil)
                    (t (string< (second a) (second b)))))))))

(defparameter +production-specs+ '((:xquery-31 . "xquery31")
                                   (:xpath-31 . "xpath31")))

(defun production-anchor (production)
  "(spec-key . anchor-id) for a grammar PRODUCTION, or NIL."
  (loop for (key . stem) in +production-specs+
        do (dolist (prefix '("doc-" "prod-"))
             (let ((id (format nil "~A~A-~A" prefix stem production)))
               (when (anchored-p key id)
                 (return-from production-anchor (cons key id))))))
  nil)

(defun expected-error-rows ()
  "((code n-cases spec-key anchor-id) …), sorted by descending case count
   then code. N-CASES is ledger cardinality — static, not a run result."
  (let ((by-code (make-hash-table :test #'equal)))
    (dolist (e (ledger "*QT3-KNOWN-EXPECTED-ERROR-SKIPS*"))
      (push (list (first e) (second e)) (gethash (third e) by-code)))
    (let (rows)
      (maphash (lambda (code cases)
                 (let ((a (code-anchor code)))
                   (push (list code (length cases) (car a) (cdr a)) rows)))
               by-code)
      (sort rows (lambda (a b) (or (> (second a) (second b))
                                   (and (= (second a) (second b))
                                        (string< (first a) (first b)))))))))

(defun code-mismatch-rows ()
  "((code spec-key anchor-id) …) for every distinct expected code."
  (let ((codes (remove nil (remove-duplicates
                            (mapcar #'third (ledger "*QT3-KNOWN-CODE-MISMATCH-SKIPS*"))
                            :test #'equal))))
    (sort (mapcar (lambda (c) (let ((a (code-anchor c)))
                                (list c (car a) (cdr a))))
                  codes)
          #'string< :key #'first)))

(defun set-production (set)
  "The grammar production a `prod/X[.variant].xml` set is named for."
  (let ((base (pathname-name (pathname set))))
    (subseq base 0 (or (position #\. base) (length base)))))

(defun production-rows ()
  "((production (set …) spec-key anchor-id) …) for every prod/* set."
  (let ((by-prod (make-hash-table :test #'equal)))
    (dolist (set (ledger "*QT3-IMPLEMENTED-SETS*"))
      (when (eql 0 (search "prod/" set))
        (push set (gethash (set-production set) by-prod))))
    (let (rows)
      (maphash (lambda (prod sets)
                 (let ((a (production-anchor prod)))
                   (push (list prod (sort sets #'string<) (car a) (cdr a)) rows)))
               by-prod)
      (sort rows #'string< :key #'first))))

(defun driver-citation-rows ()
  "The §-citations in test/qt3-driver.lisp, resolved the way the cohesion
   graph resolves them: DECLARED document first, the directory map second.

   Reproduced, not invented — this is what the file already says.

   NO LINE NUMBER, since 2026-09-30 — the change emit-sites made on
   2026-09-20, one generator over. The line column made this document
   stale on every edit above a citation in the driver: a one-line edit to
   *QT3-BASE-PATH* re-staled 24 rows that described nothing that had
   changed, and failed the gate. Rows keep SOURCE ORDER, which an
   insertion above does not reorder, and are DEDUPLICATED on (function,
   citation) — the line was the only thing telling repeats apart
   (memory:feedback_references_to_identities_not_coordinates)."
  (let ((extract (sc-sym "EXTRACT-FROM-FILE"))
        (spec-key (sc-sym "EDGE-SPEC-KEY"))
        (spec-id (sc-sym "EDGE-SPEC-ID"))
        (fname (sc-sym "EDGE-FUNCTION"))
        (kind (sc-sym "EDGE-KIND"))
        (section (sc-sym "SECTION-ENTRY"))
        (path (merge-pathnames "test/qt3-driver.lisp" (project-root))))
    (when (and extract spec-key spec-id fname kind section (probe-file path))
      (let (rows (seen (make-hash-table :test #'equal)))
        (dolist (e (funcall extract path "test/qt3-driver.lisp"))
          (when (and (eq :spec-section (funcall kind e))
                     (not (gethash (list (funcall fname e) (funcall spec-id e)) seen)))
            (setf (gethash (list (funcall fname e) (funcall spec-id e)) seen) t)
            (let* ((key (funcall spec-key e))
                   (id (funcall spec-id e))
                   (entry (and key (funcall section id key)))
                   (meta (and key (spec-meta key))))
              (push (list (funcall fname e)
                          id
                          (and meta (getf meta :short))
                          (and entry (getf entry :title))
                          (cond ((and meta entry)
                                 (format nil "~A#~A" (getf meta :url-base)
                                         (getf entry :anchor)))
                                (meta (getf meta :url-base))))
                    rows))))
        (nreverse rows)))))

(defun ledger-cases-absent ()
  "Ledger entries naming a (set, case) the implemented sets do not have.
   A ledger rots from both ends: an anchor can go missing, so can a case."
  (let ((have (make-hash-table :test #'equal))
        (absent nil)
        (parse (test-sym "PARSE-QT3-FILE"))
        (kids (test-sym "QT3-CHILDREN"))
        (attr (test-sym "QT3-ATTR"))
        (docel (dom-sym "DOCUMENT-ELEMENT")))
    (when (and parse kids attr docel)
      (dolist (set (ledger "*QT3-IMPLEMENTED-SETS*"))
        (handler-case
            (let ((root (funcall docel (funcall parse set))))
              (dolist (tc (funcall kids root "test-case"))
                (setf (gethash (cons set (funcall attr tc "name")) have) t)))
          (error () nil)))
      (dolist (name '("*QT3-KNOWN-EXPECTED-ERROR-SKIPS*"
                      "*QT3-KNOWN-CODE-MISMATCH-SKIPS*"
                      "*QT3-KNOWN-ASSERT-TYPE-FAILURES*"))
        (dolist (e (ledger name))
          (unless (gethash (cons (first e) (second e)) have)
            (push (list name (first e) (second e)) absent)))))
    (nreverse absent)))

;;; ===================================================================
;;; Emit
;;; ===================================================================

(defparameter +regen-evals+
  '("(asdf:load-system \"cl-xml-vocabularies/test\")"
    "(asdf:load-system \"cl-xml-vocabularies/spec-cohesion\")"
    "(load \"tools/qt3-gap-anchors.lisp\")"
    "(qt3-gap-anchors:emit)")
  "The `--eval' arguments that regenerate the tracked document, in order,
   as ONE definition: the header `render' writes into the document and
   the FAIL text `check' prints both come from here.

   THEY USED TO BE TWO STRINGS AND BOTH WERE WRONG. The header said
   `Re-generate by loading tools/qt3-gap-anchors.lisp and calling
   (qt3-gap-anchors:emit)' and the suite's own failure said `run
   (qt3-gap-anchors:emit)'. Measured 2026-09-01: loading the file and
   calling `emit' REFUSES — `emit' needs cl-xml-vocabularies/test,
   /spec-cohesion and /dom loaded, and this file pulls in none of them.
   The refusal is a good one: it names each absent package and the
   system that supplies it, and writes nothing. But a guard that names a
   command which does not work is the same object as a generated file
   nothing regenerates — see `regen-command' in
   src/spec-cohesion/emit.lisp, where four sibling headers had the same
   defect from a different cause on the same day.

   /test brings /dom with it, so two load-systems cover the three
   packages the refusal enumerates. Verified cold from the project root,
   run exactly as printed: exit 0, 1.7s, default heap, and the tracked
   document a fixpoint.")

(defun regen-command (&key wrapped)
  "+REGEN-EVALS+ as a shell command. WRAPPED gives the backslash-
   continued form for the document header, where the four steps are
   worth seeing; the flat form is for a gate FAIL line, which is read in
   a log where a wrapped command would be interleaved with other
   suites' output."
  (if wrapped
      (format nil "sbcl --non-interactive \\~%~{      --eval '~A'~^ \\~%~}"
              +regen-evals+)
      (format nil "sbcl --non-interactive~{ --eval '~A'~}" +regen-evals+)))

(defun render (stream)
  (let ((ee (expected-error-rows))
        (cm (code-mismatch-rows))
        (pr (production-rows))
        (cite (driver-citation-rows)))
    (format stream "# QT3 gap anchors~%~%")
    (format stream "**GENERATED FILE, DO NOT HAND-EDIT.**~%~%")
    ;; ONE command, off +REGEN-EVALS+, whose docstring carries what the
    ;; two steps this header used to describe got wrong.
    ;;
    ;; "From the project root" is not boilerplate: the `(load
    ;; "tools/...")` step is a RELATIVE pathname, so this is the one kind
    ;; of remediation in this gate that cares where you run it. The .sh
    ;; generators all `cd "$(dirname "$0")/.."` and work from anywhere,
    ;; and the spec-cohesion commands resolve their output through the
    ;; ASDF system directory rather than cwd. Say which kind this is
    ;; rather than leave the reader to find out.
    (format stream "Re-generate with, from the project root:~%~%")
    (format stream "    ~A~%~%" (regen-command :wrapped t))
    (format stream "Checked by the `qt3-gap-anchors` suite in~%")
    (format stream "`tools/verify-everything.lisp`.~%~%")
    (format stream "Every anchor below was looked up in the tracked document under~%")
    (format stream "`specs/` before being written. The anchor ids are MECHANICAL — `ERR`~%")
    (format stream "plus the ledger's code, `doc-xquery31-` plus the set's production —~%")
    (format stream "so the only thing that can be wrong is whether the document has~%")
    (format stream "them, and that is checked both ways: a declared exception that~%")
    (format stream "becomes anchorable fails the gate too.~%~%")
    (format stream "This covers the two skip buckets that carry a specification~%")
    (format stream "identifier. The buckets that carry none are section 6, listed~%")
    (format stream "rather than omitted.~%~%")

    (format stream "## 1. Declared missing refusals → error-code anchors~%~%")
    (format stream "`*qt3-known-expected-error-skips*` — cases where the corpus asserts~%")
    (format stream "a refusal the engine does not perform. Each declared case stays a~%")
    (format stream "SKIP; an undeclared one is a hard FAIL. Case counts are ledger~%")
    (format stream "cardinality, not a run result.~%~%")
    (format stream "**~D cases across ~D distinct codes.**~%~%"
            (length (ledger "*QT3-KNOWN-EXPECTED-ERROR-SKIPS*")) (length ee))
    (format stream "| code | cases | spec | anchor |~%|---|---:|---|---|~%")
    (dolist (r ee)
      (destructuring-bind (code n key id) r
        (format stream "| `~A` | ~D | ~A | ~A |~%"
                code n (if key (spec-short key) "—") (anchor-cell key id))))
    (format stream "~%")

    ;; REFUSE rather than render a section that reads as an answer.
    ;; `*derived-error-raise-sites*` is a generated component of
    ;; spec-cohesion; if it is not loaded, every `raise-site-rows` call
    ;; returns NIL and section 2 prints "no tracked document mentions
    ;; this code" 24 times — a confident, uniform, entirely false answer,
    ;; of exactly the shape this project keeps measuring (a uniform probe
    ;; answer is evidence about the probe). An error here is the cheap
    ;; failure; a plausible document is the expensive one.
    (unless (derived-raise-sites :xpath-31)
      (error "qt3-gap-anchors: *DERIVED-ERROR-RAISE-SITES* is unreachable — ~
              load cl-xml-vocabularies/spec-cohesion, or regenerate it with ~
              tools/error-raise-sites.sh. Refusing to render section 2 as empty."))

    (format stream "## 2. Declared missing refusals → the sections that RAISE the code~%~%")
    (format stream "Section 1 points at the error LIST, which says what a code MEANS.~%")
    (format stream "Every row of that ledger is a refusal the engine does not perform,~%")
    (format stream "and a refusal is a RULE — what must be true for the code to be~%")
    (format stream "raised. The error list never states it. This is where it is stated,~%")
    (format stream "from `*derived-error-raise-sites*` (`tools/error-raise-sites.sh`),~%")
    (format stream "with the defining entry itself removed.~%~%")
    (format stream "**No code gets ONE section, and that is the finding.** `XPTY0004`~%")
    (format stream "is a sequence-type mismatch whose requirement is enumerated in the~%")
    (format stream "nine subsections of §2.5.5 SequenceType Matching, and §~A~%"
            (getf +rule-delegation-quote+ :section))
    (format stream "delegates to it in so many words:~%~%")
    ;; SQUASHED on the way out: the constant is wrapped in the source so
    ;; it stays readable there, and a blockquote whose second line lacks
    ;; its `>` is a lazy continuation that renders by luck.
    (format stream "> ~A~%>~%> — [~A §~A](~A)~%~%"
            (squash (getf +rule-delegation-quote+ :text))
            (spec-short (getf +rule-delegation-quote+ :spec))
            (getf +rule-delegation-quote+ :section)
            (url-for (getf +rule-delegation-quote+ :spec)
                     (getf +rule-delegation-quote+ :anchor)))
    (format stream "It is also raised by value comparisons, arithmetic, cast, node~%")
    (format stream "comparisons, map constructors and unary lookup, on their own~%")
    (format stream "account. Naming one of those THE rule would trade a shallow right~%")
    (format stream "pointer for a confident wrong one.~%~%")
    (format stream "A row with no § is a lettered appendix — the error list or the~%")
    (format stream "change log mentioning the code. `*derived-section-titles*` covers~%")
    (format stream "the numbered body only, so those resolve to their anchor and no~%")
    (format stream "number, which is the honest rendering rather than a dropped row.~%~%")
    (dolist (r ee)
      (destructuring-bind (code n key id) r
        (declare (ignore key id))
        (let ((sites (raise-site-rows code)))
          (format stream "### `~A` — ~D case~:P~%~%" code n)
          (if (null sites)
              (format stream "No tracked document mentions this code outside its own~%entry.~%~%")
              (progn
                (format stream "| spec | § | section | mentions |~%|---|---|---|---:|~%")
                (dolist (s sites)
                  (destructuring-bind (skey anchor number title mentions) s
                    (format stream "| ~A | ~A | ~A | ~D |~%"
                            (spec-short skey)
                            (if number (format nil "§~A" number) "—")
                            (if title
                                (format nil "[~A](~A)" title (url-for skey anchor))
                                (anchor-cell skey anchor))
                            mentions)))
                (format stream "~%"))))))

    (format stream "## 3. `prod/*` test sets → grammar-production anchors~%~%")
    (format stream "The sets behind the XQuery-only and parse-error skip buckets. A set~%")
    (format stream "named for a production is a claim about that production; this is~%")
    (format stream "where the claim points.~%~%")
    (format stream "**~D productions across ~D sets.**~%~%"
            (length pr) (reduce #'+ pr :key (lambda (r) (length (second r)))))
    (format stream "| production | sets | spec | anchor |~%|---|---|---|---|~%")
    (dolist (r pr)
      (destructuring-bind (prod sets key id) r
        (format stream "| `~A` | ~{`~A`~^, ~} | ~A | ~A |~%"
                prod sets (if key (spec-short key) "—") (anchor-cell key id))))
    (format stream "~%")

    (format stream "## 4. Code-mismatch ledger → error-code anchors~%~%")
    (format stream "`*qt3-known-code-mismatch-skips*` is not a skip ledger — a declared~%")
    (format stream "mismatch still scores PASS — but it is the same join over the same~%")
    (format stream "identifier, and it rots the same way.~%~%")
    (format stream "| expected code | spec | anchor |~%|---|---|---|~%")
    (dolist (r cm)
      (destructuring-bind (code key id) r
        (format stream "| `~A` | ~A | ~A |~%"
                code (if key (spec-short key) "—") (anchor-cell key id))))
    (format stream "~%")

    (format stream "## 5. The driver's own §-citations, resolved~%~%")
    (format stream "`test/qt3-driver.lisp` reached the cohesion extractor on 2026-08-30;~%")
    (format stream "before that it contributed zero citation edges, because~%")
    (format stream "`walk-source-files` defaults to `src/`. These are the citations the~%")
    (format stream "file already carried, resolved declared-document-first.~%~%")
    (format stream "A row that resolves to nothing is a citation naming no document, in~%")
    (format stream "a file the directory map does not cover — and that is the honest~%")
    (format stream "outcome, not a defect to paper over: the driver's `§28` cites a~%")
    (format stream "PROJECT document (`docs/typing-rung-scope.md`). It is also why this~%")
    (format stream "file gets no `*spec-prefixes*` entry — a directory guess would~%")
    (format stream "render that row as a confident wrong link into F&O.~%~%")
    (if cite
        (progn
          (format stream "| in | citation | resolves to |~%|---|---|---|~%")
          (dolist (r cite)
            (destructuring-bind (fn id short title url) r
              (format stream "| ~A | ~A | ~A |~%"
                      (if fn (format nil "`~A`" fn) "—") id
                      (cond ((and url title) (format nil "[~A ~A — ~A](~A)" short id title url))
                            (url (format nil "[~A ~A](~A)" short id url))
                            (t "— (declares no document, and the file has no directory spec key)"))))))
        (format stream "*(none extracted — the extractor was not reachable)*~%"))
    (format stream "~%")

    (format stream "## 6. Skip buckets with no anchor~%~%")
    (format stream "| bucket | declared in | why there is nothing to point at |~%|---|---|---|~%")
    (dolist (b *unanchored-buckets*)
      (format stream "| ~A | `~A` | ~A |~%" (first b) (second b) (squash (third b))))
    (format stream "~%### Declared exceptions~%~%")
    (format stream "Identifiers inside a covered bucket that still have no anchor.~%")
    (format stream "Re-tested every gate run: one that becomes anchorable fails.~%~%")
    (format stream "| identifier | why |~%|---|---|~%")
    (dolist (e *unanchorable-productions*)
      (format stream "| `~A` (production) | ~A |~%" (car e) (squash (cdr e))))
    (dolist (e *unanchorable-codes*)
      (format stream "| `~A` (error code) | ~A |~%" (car e) (squash (cdr e))))))

(defun rendered ()
  (with-output-to-string (s) (render s)))

(defparameter *emit-prerequisites*
  '(("CL-XML-VOCABULARIES/TEST"          "cl-xml-vocabularies/test"
     "the QT3 ledgers and the corpus reader")
    ("CL-XML-VOCABULARIES/SPEC-COHESION" "cl-xml-vocabularies/spec-cohesion"
     "the driver citations and the per-spec URL metadata")
    ("CL-XML-VOCABULARIES/DOM"           "cl-xml-vocabularies/dom"
     "reading @id out of the tracked specs"))
  "(PACKAGE SYSTEM WHAT-IT-IS-FOR) for every package a COMPLETE render
   needs. EMIT refuses up front unless all three are present.

   THIS IS DIAGNOSTICS, NOT THE SAFETY MECHANISM, and the distinction is
   measured rather than asserted. Falsified 2026-08-31 by building the
   two halves of this repair as separate variants and running three
   failure modes against each:

     scenario   pre-fix   prereq-only   render-first   both
     nothing    DELETED   intact        intact         intact
     partial    DELETED   intact        intact         intact
     inject     DELETED   *DELETED*     intact         intact

   `inject` is a row function signalling AFTER the prerequisites pass —
   and there the prerequisite check does nothing, because it has already
   returned. **The render-to-string in EMIT is what saves the artefact;
   this list only turns a deep PACKAGE-DOES-NOT-EXIST backtrace into a
   sentence naming the system to load.** Worth having, and not a reason
   to think the write is safe.

   Refusing rather than degrading, deliberately, and the two differ by
   caller: `check` REPORTS on a document and can honestly say UNCHECKED,
   but `emit` REPLACES one, and a partial regeneration is a silent
   deletion of whatever section the missing package fed.")

(defun missing-prerequisites ()
  (remove-if (lambda (row) (find-package (first row))) *emit-prerequisites*))

(defun emit (&key (path *document*))
  "Write the ledger to PATH (project-relative). Returns the pathname.

   RENDERS FIRST, WRITES SECOND, and refuses before either if a
   prerequisite package is absent.

   Both halves are paid for. Until 2026-08-31 this opened the tracked
   file and streamed into it, and `render` computes ALL FOUR row sets
   before it emits its first byte — so any failure in a row function
   destroyed `docs/qt3-gap-anchors.md` without writing anything.
   Not truncated: DELETED. `with-open-file` creates the superseding
   file at open time and, unwinding, closes it with `:abort t`, which
   discards it and leaves no original behind. Observed twice on
   2026-08-30 while regenerating after a ledger change, each time
   recoverable only by `git checkout --` of a file the run had given no
   sign it was touching.

   Rendering to a string first means a failed run cannot reach the
   artefact at all: the same reason `tools/error-raise-sites.sh` builds
   its table through mktemp with a trap, and the same principle its
   header states — terminate rather than emit a document that does not
   account for everything it claims to.

   OF THE TWO CHANGES HERE, THIS IS THE ONE THAT REPAIRS THE DEFECT.
   The prerequisite refusal above covers only the two shapes that were
   actually observed; a variant carrying it alone still destroys the
   file the moment anything fails after it returns. See
   `*emit-prerequisites*` for the measured table."
  (ensure-section-anchors)
  (let ((missing (missing-prerequisites)))
    (when missing
      (error "qt3-gap-anchors:emit — cannot regenerate ~A: ~
              ~{~%  package ~A is absent — (asdf:load-system ~S), needed for ~A~}~
              ~%Nothing was written; the tracked file is untouched."
             *document*
             (loop for (pkg sys what) in missing append (list pkg sys what)))))
  ;; Render to a string BEFORE the file is opened. A row function that
  ;; signals now leaves the artefact exactly as it found it.
  (let ((text (rendered))
        (full (merge-pathnames path (project-root))))
    (ensure-directories-exist full)
    (with-open-file (s full :direction :output :if-exists :supersede
                            :if-does-not-exist :create :external-format :utf-8)
      (write-string text s))
    full))

;;; ===================================================================
;;; Check
;;; ===================================================================

(defun check (&key verbose)
  "Hold the join to the tracked documents. Returns (values PASS FAIL SKIP).

   Ten checks. The two that matter most are the reverse ones: a
   declared exception that turns out to be anchorable FAILS, and a
   ledger entry naming a case the corpus does not have FAILS. Both are
   the direction a ratchet cannot see on its own."
  (let ((pass 0) (fail 0) (skip 0))
    (labels ((note (name ok detail)
               (if ok (incf pass) (incf fail))
               (when (or verbose (not ok))
                 (format t "~&  ~:[FAIL~;pass~]  qt3-gap-anchors ~A — ~A~%"
                         ok name detail))))
      (unless (ensure-section-anchors)
        (format t "~&  [qt3-gap-anchors: SECTION-ANCHORS:*CHECKED-SPECS* unreachable — ~
                   the document map is UNCHECKED, not assumed]~%")
        (return-from check (values 0 0 1)))
      (unless (ledger-bound-p "*QT3-KNOWN-EXPECTED-ERROR-SKIPS*")
        (format t "~&  [qt3-gap-anchors: QT3 ledgers unreachable — UNCHECKED]~%")
        (return-from check (values 0 0 1)))
      (unless (spec-ids :fn-31)
        ;; the copy named when this tree lacks it (SPEC-COPIES, internal record of 2026-12-01)
        (format t "~&  [qt3-gap-anchors: specs/ documents unreadable~@[ — ~A~] — UNCHECKED]~%"
                (and (find-package "SPEC-COPIES")
                     (funcall (find-symbol "SKIP-REASON" "SPEC-COPIES") '("fn-31"))))
        (return-from check (values 0 0 1)))

      (let* ((ee (expected-error-rows))
             (cm (code-mismatch-rows))
             (pr (production-rows))
             (ee-miss (remove-if #'third ee))
             (cm-miss (remove-if #'second cm))
             (pr-miss (remove-if #'third pr))
             (declared-codes (mapcar #'car *unanchorable-codes*))
             (declared-prods (mapcar #'car *unanchorable-productions*)))

        ;; 1. Every expected-error code anchors. No exception list here:
        ;; all 259 declared skips carry a specification code.
        (note "expected-error-codes" (null ee-miss)
              (if ee-miss
                  (format nil "~D of ~D codes have no ERR<code> anchor: ~{~A~^, ~}"
                          (length ee-miss) (length ee) (mapcar #'first ee-miss))
                  (format nil "all ~D codes anchored, covering ~D declared skips"
                          (length ee) (reduce #'+ ee :key #'second))))

        ;; 2. Code-mismatch codes anchor, or are declared.
        (let ((undeclared (remove-if (lambda (r) (member (first r) declared-codes
                                                         :test #'string=))
                                     cm-miss)))
          (note "code-mismatch-codes" (null undeclared)
                (if undeclared
                    (format nil "~D unanchored and undeclared: ~{~A~^, ~}"
                            (length undeclared) (mapcar #'first undeclared))
                    (format nil "~D of ~D codes anchored, ~D declared unanchorable"
                            (- (length cm) (length cm-miss)) (length cm)
                            (length cm-miss)))))

        ;; 3. prod/* productions anchor, or are declared.
        (let ((undeclared (remove-if (lambda (r) (member (first r) declared-prods
                                                         :test #'string=))
                                     pr-miss)))
          (note "prod-set-productions" (null undeclared)
                (if undeclared
                    (format nil "~D unanchored and undeclared: ~{~A~^, ~}"
                            (length undeclared) (mapcar #'first undeclared))
                    (format nil "~D of ~D productions anchored, ~D declared unanchorable"
                            (- (length pr) (length pr-miss)) (length pr)
                            (length pr-miss)))))

        ;; 4/5. The reverse checks. A declared exception the document
        ;; turns out to anchor is a stale entry, and a stale entry is
        ;; indistinguishable from a live one until something asks.
        (let ((stale (remove-if-not #'production-anchor declared-prods)))
          (note "declared-productions-still-unanchorable" (null stale)
                (if stale
                    (format nil "~{~A~^, ~} now anchors — delete the exception" stale)
                    (format nil "all ~D declared exception(s) still have no anchor"
                            (length declared-prods)))))
        (let ((stale (remove-if-not #'code-anchor declared-codes)))
          (note "declared-codes-still-unanchorable" (null stale)
                (if stale
                    (format nil "~{~A~^, ~} now anchors — delete the exception" stale)
                    (format nil "all ~D declared exception(s) still have no anchor"
                            (length declared-codes)))))

        ;; 6. The ledgers name cases that EXIST.
        (let ((absent (ledger-cases-absent)))
          (note "ledger-cases-exist" (null absent)
                (if absent
                    (format nil "~D ledger entr~:@P pointing at a case not in the corpus, first ~S"
                            (length absent) (first absent))
                    "every ledger entry names a case present in the implemented sets")))

        ;; 7. The join RENDERS, and no tracked copy of it exists. Until
        ;; 2026-10-02 this was `document-current': a committed
        ;; docs/qt3-gap-anchors.md compared against a fresh render — the
        ;; inspection the citation graph retired (narrative
        ;; citation-graph-on-edit-2026-10). The view is EMIT's, untracked.
        (let ((tracked (uiop:run-program (list "git" "-C" (namestring (project-root))
                                               "ls-files" "--" *retired-document*)
                                         :output :string :ignore-error-status t))
              (fresh (ignore-errors (rendered))))
          (note "document-retired"
                (and (string= (string-trim '(#\Newline #\Space) tracked) "")
                     (plusp (length fresh)))
                (cond ((plusp (length (string-trim '(#\Newline #\Space) tracked)))
                       (format nil "~A is tracked again — it was retired 2026-10-02; the join renders on demand: ~A"
                               *retired-document* (regen-command)))
                      ((zerop (length fresh)) "the join renders NOTHING")
                      (t (format nil "the join renders (~D chars); ~A is not tracked"
                                 (length fresh) *retired-document*)))))

        ;; 8. Zero-check control: a suite that checks nothing reports
        ;; pass 0, fail 0 and shows GREEN. The PRODUCTION half must
        ;; always join (the prod/* sets never go away); the ledger half
        ;; may be empty only when every ledger is — drained, not lost —
        ;; and the detail says which (2026-10-09, ledgers drained by Q1-Q3).
        (let ((ledgers-empty (every (lambda (n) (null (ledger n)))
                                    '("*QT3-KNOWN-EXPECTED-ERROR-SKIPS*"
                                      "*QT3-KNOWN-CODE-MISMATCH-SKIPS*"
                                      "*QT3-KNOWN-ASSERT-TYPE-FAILURES*"
                                      "*QT3-KNOWN-ASSERT-FAILURES*"))))
          (note "set-non-empty" (and (plusp (length pr))
                                     (or (plusp (length ee)) ledgers-empty))
                (format nil "~D error codes and ~D productions joined~:[~; — the four QT3 ledgers are empty (drained): nothing to anchor~]"
                        (length ee) (length pr) (and (null ee) ledgers-empty))))

        ;; 9. Every raise-site anchor section 2 renders is a real @id in
        ;; the document it names. The generator reads them OUT of that
        ;; document, so this cannot fail on a fresh regeneration — which
        ;; is the point: it fails when the artefact and the specs/ tree
        ;; have drifted apart, the one way a derived table goes wrong
        ;; without anyone editing it.
        (let ((sites (loop for r in ee append (raise-site-rows (first r))))
              bad)
          (dolist (s sites)
            (unless (anchored-p (first s) (second s)) (push s bad)))
          (note "raise-site-anchors" (and (or sites (null ee)) (null bad))
                (cond ((null ee)
                       "no expected-error ledger code to find raise sites for — the ledger is empty")
                      ((null sites)
                       "*derived-error-raise-sites* reached no site for any \
ledger code — section 2 would render EMPTY, which reads as \"no rule exists\"")
                      (bad (format nil "~D of ~D raise-site anchors are not in \
the document they name, first ~S" (length bad) (length sites) (first bad)))
                      (t (format nil "all ~D raise-site anchors resolve, over ~D \
codes" (length sites) (length ee))))))

        ;; 10. The one QUOTE this file makes, held to the document both
        ;; ways: the sentence must be in XPath 3.1's string value, and
        ;; the section it comes from must still be a live raise site for
        ;; XPTY0004. Either alone can pass while the claim is dead — a
        ;; sentence survives a section being renumbered, and a section
        ;; survives its sentence being rewritten.
        (let* ((q +rule-delegation-quote+)
               (text (spec-text (getf q :spec)))
               (quoted (and text (search (squash (getf q :text)) text)))
               ;; SCOPED TO THE QUOTE'S OWN DOCUMENT. An unscoped
               ;; membership test passed the falsification variant that
               ;; deleted this very site from XPath 3.1 — because XQuery
               ;; 3.1 carries a section with the SAME anchor id, and the
               ;; quote's liveness was being certified by a document it
               ;; is not from. Two specs sharing an id is the normal case
               ;; for this family, not a curiosity.
               (live (member (getf q :anchor)
                             (mapcar #'second
                                     (remove-if-not (lambda (r) (eq (first r) (getf q :spec)))
                                                    (raise-site-rows "XPTY0004")))
                             :test #'equal)))
          (note "rule-delegation-quote" (and quoted live)
                (cond ((null text)
                       (format nil "~A is unreadable — the quote is UNCHECKED, \
not assumed" (getf q :spec)))
                      ((null quoted)
                       (format nil "the §~A sentence is not in ~A's string value \
— it has been rewritten" (getf q :section) (spec-short (getf q :spec))))
                      ((null live)
                       (format nil "§~A no longer raises XPTY0004 — the quote is \
stale even if the words survive" (getf q :section)))
                      (t (format nil "§~A quoted verbatim and still a live \
XPTY0004 raise site" (getf q :section)))))))

      ;; ---- EMIT MUST NOT DESTROY THE ARTEFACT IT FAILS TO WRITE ----
      ;;
      ;; The defect this pins: `emit` used to open the tracked file and
      ;; stream into it, while `render` computes all four row sets before
      ;; emitting a byte — so any failure in a row function left
      ;; docs/qt3-gap-anchors.md DELETED (not truncated: the superseding
      ;; stream is closed with :abort, which discards it and leaves no
      ;; original). Observed twice on 2026-08-30 regenerating after a
      ;; ledger change, each time recoverable only by `git checkout --`.
      ;;
      ;; Pinned BEHAVIOURALLY rather than structurally: the property is
      ;; `a failed emit does not touch the file`, and a test that read
      ;; the source for a `rendered` call would pass any rewrite that
      ;; kept the name and lost the property.
      ;;
      ;; It writes to a TEMP path, never the tracked document, and it
      ;; restores the row function under UNWIND-PROTECT so a failure
      ;; here cannot leave the image with a broken generator.
      (let* ((tmp (merge-pathnames (format nil "qt3-gap-anchors-guard-~D.tmp" (get-universal-time))
                                   (uiop:temporary-directory)))
             (sentinel (format nil "SENTINEL ~D~%" (get-universal-time)))
             (saved (symbol-function 'driver-citation-rows)))
        (unwind-protect
             (progn
               (with-open-file (o tmp :direction :output :if-exists :supersede
                                      :if-does-not-exist :create :external-format :utf-8)
                 (write-string sentinel o))
               (setf (symbol-function 'driver-citation-rows)
                     (lambda () (error "qt3-gap-anchors guard: induced mid-render failure")))
               (handler-case (progn (emit :path tmp) nil) (error () nil))
               (note "emit-does-not-destroy-on-failure"
                     (and (probe-file tmp)
                          (string= sentinel
                                   (with-open-file (i tmp :external-format :utf-8)
                                     (let ((buf (make-string (file-length i))))
                                       (subseq buf 0 (read-sequence buf i))))))
                     (cond ((not (probe-file tmp))
                            "a failed emit DELETED its output file")
                           (t "a failed emit left the file byte-identical"))))
          (setf (symbol-function 'driver-citation-rows) saved)))

      ;; ...and the converse, so the cell above cannot be satisfied by an
      ;; EMIT that never writes at all. A door stuck shut and a door
      ;; repaired look identical if you only ever push one way.
      (let ((tmp (merge-pathnames (format nil "qt3-gap-anchors-ok-~D.tmp" (get-universal-time))
                                  (uiop:temporary-directory))))
        (unwind-protect
             (progn
               (handler-case (emit :path tmp) (error () nil))
               (note "emit-still-writes"
                     (and (probe-file tmp) (plusp (with-open-file (i tmp) (file-length i))))
                     (if (probe-file tmp)
                         "a successful emit wrote a non-empty document"
                         "a successful emit wrote NOTHING — the guard above is vacuous")))
          (ignore-errors (delete-file tmp)))))
    (values pass fail skip)))
