;;;; tools/docrecord-check.lisp — does a backticked name in a docstring
;;;; name something that EXISTS?
;;;;
;;;; THE SIBLING OF citation-target-check, one level in: that one asks
;;;; whether a §-citation names a section its document has; this asks
;;;; whether a `name` in a docstring names a definition the tree has.
;;;; Same shape of answer — read out of the image and the source, never
;;;; judged — and the same reason for a ratchet: on the day it was
;;;; written the tree carried some dozens of backticked names that
;;;; resolve nowhere, and a suite red on all of them is a suite switched
;;;; off by the next day.
;;;;
;;;; WHAT IS CHECKED. Every record's :definitions (docrecord's grammar:
;;;; a backticked token that looks like a Lisp name — a hyphen or
;;;; earmuffs — or a `pkg:name` whose prefix IS a package) must resolve
;;;; in one of three tiers: :loaded (the reading package sees a symbol
;;;; that is fbound, bound, a macro, a class or a type), :source (a
;;;; definer somewhere in src/ has that name), :package. A pair (file,
;;;; token) that resolves in none is a ghost, and *LEDGER* is the known
;;;; set with ceilings — shrink freely, never grow.
;;;;
;;;; WHAT IS NOT CHECKED, AND SAID. Uppercase tokens that name a
;;;; definition — the legacy typography, thousands of uses — are
;;;; REPORTED as a count, never failed: migrating them is editorial work
;;;; over 1,500 records and a red gate would not make it happen sooner.
;;;; Files the code DOM cannot fully read (package-local nicknames of an
;;;; unloaded system) are named as ABSTENTIONS with their warning count.
;;;;
;;;; THE BAR MOVES ONLY BY FIXING: delete a ledger line in the commit
;;;; that repairs it (rename the reference, unbacktick a word that was
;;;; never a name, or restore a definition that was removed under a
;;;; docstring still pointing at it). A drained line is a FAILURE until it
;;;; is deleted (internal record plan-0144, review G8; until 2026-11-09 it printed TIGHTEN
;;;; and passed, and three such lines stood through gate i69a).

;; SPEC-COPIES (tools/spec-copies.lisp, internal record plan-0683): a citation into a spec copy
;; this tree lacks is unjudged, the copy named
(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SPEC-COPIES")
    (asdf:load-system "cl-xml-vocabularies/spec-copies")))

(defpackage #:docrecord-check
  (:use #:cl)
  (:export #:check #:check-maps #:report #:*ledger*))

(in-package #:docrecord-check)

(defun sym (name package)
  (let ((p (find-package package))) (and p (find-symbol name p))))

(defparameter *ledger*
  '(
   ("src/datetime/types.lisp" "yyyy-mm-dd" 1)
   ("src/dom/navigator.lisp" "attrib-name" 1)
   ("src/dom/navigator.lisp" "element-name" 1)
   ("src/dom/piece-xml.lisp" "use-character-maps" 1)
   ("src/eval/eval.lisp" "fn-strings" 2)
   ("src/eval/eval.lisp" "inline-fn-031" 1)
   ("src/eval/eval.lisp" "var-let-for" 3)
   ("src/eval/eval.lisp" "xsd-migration-test" 1)
   ("src/eval/static-type.lisp" "+numeric-atomic-locals+" 1)
   ("src/fn/context.lisp" "supports-dynamic-evaluation" 1)
   ("src/sparql/dispatch/equality.lisp" "+INF" 1)
   ("src/sparql/eval/eval.lisp" "numeric-coerce" 1)
   ("src/types/registry.lisp" "xpath-decimal-p" 1)
   ("src/xnum/xnum.lisp" "test-guard-ascii-lexical-space" 1)
   ("src/xquery/ast.lisp" "empty-order" 1)
   ("src/xquery/context-table.lisp" "xpath-runtime-variables" 1)
   ("src/xquery/xqueryx.lisp" "descendant-or-self" 1)
   ("src/xquery/xqueryx.lisp" "xqx:prefix" 2)
   ("src/xsd/canonicalisation.lisp" "content-model" 1)
   ("src/xslt/attribute-models.lisp" "merge-source" 1)
   ("src/xslt/builder.lisp" "use-character-maps" 1)
   ("src/xslt/compiler.lisp" "data-type" 1)
   ("src/xslt/compiler.lisp" "default-mode" 1)
   ("src/xslt/compiler.lisp" "expand-text" 1)
   ("src/xslt/compiler.lisp" "extension-element-prefixes" 1)
   ("src/xslt/compiler.lisp" "last-declaration-wins" 1)
   ("src/xslt/compiler.lisp" "use-attribute-sets" 1)
   ("src/xslt/compiler.lisp" "xmlns:foo" 2)
   ("src/xslt/compiler.lisp" "xpath-default-namespace" 1)
   ("src/xslt/instructions.lisp" "case-order" 1)
   ("src/xslt/instructions.lisp" "use-attribute-sets" 1)
   ("src/xslt/serializer/cdata-sections.lisp" "cdata-section-elements" 1)
   ("src/xslt/static-exclusion.lisp" "use-when" 1)
   ("src/xslt/vocabulary.lisp" "data-type" 1)
   )
  "Known (FILE TOKEN SITE-COUNT) backticked references that resolve to
   no definition — the ratchet floor. Written 2026-09-03 from the first
   run of `docrecord:report`, the day the grammar was codified: 41 pairs
   over 150 candidates (68% resolved). Three kinds live here, and the
   repair differs by kind — XSLT attribute names in backticks
   (`use-attribute-sets`, `data-type`: unbacktick or quote them, they
   were never Lisp names); test ids and file names (`inline-fn-031`,
   `yyyy-mm-dd`: quote them); and real TOMBSTONES (`xpath-decimal-p`,
   `numeric-coerce`, `xpath-range`: the definition is gone or renamed and
   the docstring still points at it — the class this check exists for).

   SITE-COUNT IS A CEILING, not a fact to preserve; the check asserts
   the current count is no higher. Delete the row when it reaches zero.
   ENUMERATED so that adding one is an edit somebody makes on purpose.")

(defun current-ghosts ()
  "Hash (FILE . TOKEN) -> count, or NIL when docrecord is not loadable."
  (let ((unresolved (sym "UNRESOLVED-DEFINITIONS" "CL-XML-VOCABULARIES/DOCRECORD")))
    (when unresolved
      (let ((h (make-hash-table :test 'equal)))
        (dolist (row (funcall unresolved) h)
          (setf (gethash (cons (first row) (second row)) h) (third row)))))))

(defun report (&optional (stream *standard-output*))
  "Print the CURRENT ghost pairs in *LEDGER* form."
  (let ((rep (sym "REPORT" "CL-XML-VOCABULARIES/DOCRECORD")))
    (if rep (funcall rep stream) (format stream "~&docrecord unavailable~%"))))

(defun check (&key verbose)
  "Returns (values PASS FAIL SKIP). One check per ledger row, plus
   records-found, definitions-found, ledger-non-empty and no-new-pairs;
   abstentions are SKIPs, named."
  (let ((index (sym "INDEX" "CL-XML-VOCABULARIES/DOCRECORD"))
        (abst (sym "ABSTENTIONS" "CL-XML-VOCABULARIES/DOCRECORD"))
        (upper (sym "UPPERCASE-DEFINITIONS" "CL-XML-VOCABULARIES/DOCRECORD")))
    (unless index
      (format t "~&  [docstring-records: docrecord unavailable — skipped]~%")
      (return-from check (values 0 0 (1+ (length *ledger*)))))
    (let* ((records (funcall index :refresh t))
           (ghosts (current-ghosts))
           (pass 0) (fail 0) (skip 0) (drained 0)
           (defs (loop for r in records sum (length (getf r :definitions)))))
      (flet ((note (ok name detail)
               (if ok (incf pass) (incf fail))
               (when (or verbose (not ok))
                 (format t "~&  ~:[FAIL~;pass~]  docstring-records ~A — ~A~%" ok name detail))))
        (note (plusp (length records)) "records-found" (format nil "~D record(s)" (length records)))
        (note (plusp defs) "definitions-found" (format nil "~D backticked definition reference(s)" defs))
        (note (plusp (length *ledger*)) "ledger-non-empty" (format nil "~D known pair(s)" (length *ledger*)))
        ;; the XLink-shaped citations: every fragment resolves in its document
        (let* ((links (loop for r in records append (getf r :spec-links)))
               (missing (remove :missing links :key (lambda (l) (getf l :resolved)) :test-not #'eq))
               (unknown (count :unknown links :key (lambda (l) (getf l :resolved)))))
          (note (plusp (length links)) "spec-links-found"
                (format nil "~D XLink-shaped citation(s) (spec:KEY#FRAGMENT)" (length links)))
          ;; a citation into a spec copy this tree lacks cannot resolve and
          ;; is not judged (SPEC-COPIES, internal record plan-0683): with nothing else
          ;; missing, the cell is a skip naming the copies
          (let* ((lacking (lambda (l)
                            (let* ((key (string (getf l :key)))
                                   (canonical (and (find-package "SPEC-QUERIES")
                                                   (find-symbol "CANONICAL-KEY" "SPEC-QUERIES")))
                                   (base (let ((b (subseq key 0 (position #\@ key))))
                                           ;; an alias (xsd-11) asked as the key it names
                                           (if canonical
                                               (string-downcase (string (funcall canonical (intern (string-upcase b) :keyword))))
                                               b))))
                              (cond ((and (spec-copies:copy-row base) (not (spec-copies:copy-present-p base)))
                                     base)
                                    ((and (position #\@ key) (not (spec-copies:copy-present-p "drafts/register.xml")))
                                     "drafts/register.xml")))))
                 (absent (remove-duplicates (remove nil (mapcar lacking missing)) :test #'string=))
                 (judged (remove-if lacking missing)))
            (if (and absent (null judged))
                (progn (incf skip)
                       (format t "~&  [docstring-records: spec-links-resolve skipped — ~D fragment citation(s) into ~{~A~^; ~}]~%"
                               (length missing) (mapcar #'spec-copies:absent-reason absent)))
                (note (null judged) "spec-links-resolve"
                      (if judged
                          (format nil "~D fragment citation(s) resolve to nothing — first ~A"
                                  (length judged) (getf (first judged) :href))
                          "every fragment citation resolves through spec-queries:pointer"))))
          (when (plusp unknown)
            (incf skip)
            (format t "~&  [docstring-records: ~D fragment citation(s) unjudged — spec-queries not loaded]~%" unknown)))
        (dolist (row *ledger*)
          (destructuring-bind (file token ceiling) row
            (let ((now (gethash (cons file token) ghosts 0)))
              ;; a DRAINED line is RED (internal record plan-0144, review G8): the ledger
              ;; counts exactly, and a line left after its pair drained is
              ;; a ceiling a returning ghost would pass under — gate-40's
              ;; :stale rule. It printed and passed until 2026-11-09.
              (cond ((zerop now)
                     (incf fail) (incf drained)
                     (format t "~&  FAIL  docstring-records DRAINED: ~A `~A` — 0 sites, ceiling ~D. Delete this ledger line.~%"
                             file token ceiling))
                    (t (note (<= now ceiling) (format nil "~A `~A`" file token)
                             (format nil "~D site(s), ceiling ~D" now ceiling)))))))
        ;; a namespace package the engine makes from a document, named by a
        ;; URI with no dot, is still vocabulary: what a suite before this one
        ;; happened to parse must not turn `xsl:output` into a ghost (i54)
        (let ((make (sym "SCAFFOLD-NAMESPACE-PACKAGE" "CL-XML-VOCABULARIES/EQNAME"))
              (judge (sym "NAMESPACE-PACKAGE-P" "CL-XML-VOCABULARIES/DOCRECORD")))
          (if (and make judge)
              (note (funcall judge (funcall make "DOCRECORD-CHECK-BARE-URI"))
                    "uri-named-namespace-is-vocabulary"
                    "a package named by a bare-word namespace URI reads as a code package")
              (progn (incf skip)
                     (format t "~&  [docstring-records: the namespace registry is not loaded — one cell skipped]~%"))))
        (let ((new nil))
          (maphash (lambda (k v)
                     (unless (find-if (lambda (r) (and (string= (first r) (car k)) (string= (second r) (cdr k)))) *ledger*)
                       (push (list (car k) (cdr k) v) new)))
                   ghosts)
          (note (null new) "no-new-pairs"
                (if new
                    (format nil "~D NEW backticked name(s) resolve to no definition — first ~A `~A` (~D site(s)). ~
                                 Rename it, unbacktick a word that was never a name, or restore the definition. ~
                                 To see them all: (docrecord-check:report)"
                            (length new) (first (first new)) (second (first new)) (third (first new)))
                    "every backticked name outside the ledger resolves")))
        ;; the WRITE half, on a scratch copy: six round-trip and refusal
        ;; cells — see docrecord:writer-self-test
        (let ((self-test (sym "WRITER-SELF-TEST" "CL-XML-VOCABULARIES/DOCRECORD")))
          (if self-test
              (multiple-value-bind (p f) (handler-case (funcall self-test)
                                           (error (e) (values 0 (progn (format t "~&  writer-self-test ERROR: ~A~%" e) 1))))
                (note (zerop f) "writer-round-trip" (format nil "~D of ~D cells pass on a scratch copy" p (+ p f))))
              (note nil "writer-round-trip" "docrecord:writer-self-test is not defined")))
        (dolist (a (funcall abst))
          (incf skip)
          (format t "~&  [docstring-records: ~A — ~D form(s) unread (package-local nicknames of an unloaded system); its records are partial]~%"
                  (car a) (cdr a)))
        (multiple-value-bind (uses recs) (funcall upper records)
          (format t "~&  [docstring-records: ~D uppercase token(s) in ~D record(s) name a definition — legacy typography, reported not failed]~%"
                  uses recs))
        (when (plusp drained)
          (format t "~&  docstring-records: ~D ledger line(s) now describe nothing — delete them (each a failure)~%" drained))
        (values pass fail skip)))))


;;; -------------------------------------------------------------------
;;; Maps — the document owns the bar
;;; -------------------------------------------------------------------
;;;
;;; One suite per map file under docs/maps/: the map parses with entries
;;; and no problems (an unknown requirement name or a bullet that
;;; references nothing is a FAIL — a map that says nothing checkable is
;;; a map somebody meant to write), every definition it names exists,
;;; and its gaps are at most its own `Gap ceiling:` — TIGHTEN when
;;; fewer. Plus maps-found, because a directory that silently emptied
;;; would otherwise read green. And the insert self-test, five cells on
;;; a scratch file, because scaffolding writes.

(defun check-maps (&key verbose)
  "Returns (values PASS FAIL SKIP)."
  (let ((files (sym "MAP-FILES" "CL-XML-VOCABULARIES/DOCRECORD"))
        (parse (sym "PARSE-MAP" "CL-XML-VOCABULARIES/DOCRECORD"))
        (gaps-fn (sym "MAP-GAPS" "CL-XML-VOCABULARIES/DOCRECORD"))
        (problems (sym "MAP-PROBLEMS" "CL-XML-VOCABULARIES/DOCRECORD"))
        (insert-test (sym "INSERT-SELF-TEST" "CL-XML-VOCABULARIES/DOCRECORD"))
        (index (sym "INDEX" "CL-XML-VOCABULARIES/DOCRECORD")))
    (unless (and files parse gaps-fn)
      (format t "~&  [docstring-maps: docrecord maps unavailable — skipped]~%")
      (return-from check-maps (values 0 0 1)))
    (let ((pass 0) (fail 0) (skip 0) (records (funcall index)))
      (flet ((note (ok name detail)
               (if ok (incf pass) (incf fail))
               (when (or verbose (not ok))
                 (format t "~&  ~:[FAIL~;pass~]  docstring-maps ~A — ~A~%" ok name detail))))
        (let ((maps (funcall files)))
          (note (plusp (length maps)) "maps-found" (format nil "~D map(s) under docs/maps/" (length maps)))
          (dolist (path maps)
            (let* ((map (funcall parse path))
                   (name (getf map :file))
                   (probs (funcall problems map)))
              (note (null probs) (format nil "~A well-formed" name)
                    (if probs (format nil "~{~A~^; ~}" probs) (format nil "~D entries" (length (getf map :entries)))))
              (let* ((gaps (funcall gaps-fn map records))
                     (unknown (remove-if-not (lambda (g) (equal (second g) "defined")) gaps))
                     (n (length gaps)) (ceiling (getf map :ceiling)))
                (note (null unknown) (format nil "~A names only definitions the tree has" name)
                      (if unknown
                          (format nil "~D unknown — first: ~A" (length unknown)
                                  (let ((subj (first (first unknown))))
                                    (format nil "~A:~A" (second subj) (third subj))))
                          "all resolve"))
                (note (<= n ceiling) (format nil "~A gaps within ceiling" name)
                      (format nil "~D gap(s), ceiling ~D~:[~; — first: ~A~]" n ceiling (> n ceiling)
                              (and (> n ceiling) (let ((g (first gaps))) (format nil "~A ~A" (second g) (third g))))))
                (when (< n ceiling)
                  (format t "~&  docstring-maps: ~A has ~D gap(s) under a ceiling of ~D — TIGHTEN the map~%" name n ceiling))))))
        (if insert-test
            (multiple-value-bind (p f) (handler-case (funcall insert-test)
                                         (error (e) (values 0 (progn (format t "~&  insert-self-test ERROR: ~A~%" e) 1))))
              (note (zerop f) "insert-docstring-round-trip" (format nil "~D of ~D cells pass on a scratch file" p (+ p f))))
            (incf skip))
        (values pass fail skip)))))
