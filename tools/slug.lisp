;;;; tools/slug.lisp — the slug API: list, check, and RENAME.
;;;;
;;;; WHAT A SLUG IS. The author's name for what ONE citation site is
;;;; for, written immediately after the citation it names:
;;;;
;;;;     ;; XSLT 3.0 §5.4.2 @empty-sequence-guard — prose continues
;;;;
;;;; It exists because a locator addressing (file, function, section)
;;;; cannot separate two citations of the SAME section from the SAME
;;;; function. Measured 2026-09-20 over 2784 citation arcs: 2355 need
;;;; no slug at all, and 429 over 234 groups do. Everywhere else a slug
;;;; would be ceremony, and this file will not ask for one.
;;;;
;;;; WHY THERE IS AN API AT ALL, which is David's constraint and the
;;;; whole reason this file exists rather than a convention:
;;;;
;;;;   "edits to a slug should be under api control as well (doubly so
;;;;    since references would have to be changed)"
;;;;
;;;; WRITING a slug is AUTHORSHIP — once, at the point of use, like a
;;;; docstring, and it costs nothing to keep true. RENAMING one is a
;;;; REFACTOR, because references point at it, and the reference set
;;;; has two halves that behave differently:
;;;;
;;;;   INSIDE the regenerated set — docs/ontology/citation-linkbase.xml,
;;;;   cohesion.ttl, spec-coverage.md — a rename is FREE. They are
;;;;   projections of the source and are re-derived; nothing needs
;;;;   rewriting and `ontology-freshness' will say so.
;;;;
;;;;   OUTSIDE it — docs/*.md, the narrative log, commit messages,
;;;;   chips — a rename BREAKS a reference SILENTLY. Nothing regenerates
;;;;   those and nothing checks them.
;;;;
;;;; So RENAME's real job is not the rewrite. It is the REPORT of what
;;;; it could not rewrite. A rename that quietly succeeded while
;;;; leaving four stale mentions in docs/ would be the failure this
;;;; file exists to prevent.
;;;;
;;;; Usage, from lisp-eval or a cold image with spec-cohesion loaded:
;;;;   (slug:report)                       ; every slug, and the groups needing one
;;;;   (slug:check :verbose t)             ; the gate's view
;;;;   (slug:rename "old-name" "new-name") ; dry run: says what it WOULD do
;;;;   (slug:rename "old-name" "new-name" :apply t)

(defpackage #:slug
  (:use #:cl)
  (:export #:report #:check #:rename #:slugs #:groups-needing-slugs))

(in-package #:slug)

(defun sym (name package)
  "The spec-cohesion symbol NAME, or NIL when it is not loaded — every
   call goes through this so the file loads cold and CHECK reports a
   skip rather than dying."
  (let ((p (find-package package))) (and p (find-symbol name p))))

(defun project-root ()
  (asdf:system-source-directory :cl-xml-vocabularies))

(defun edges ()
  (let ((build (sym "BUILD-INDEX" "CL-XML-VOCABULARIES/SPEC-COHESION")))
    (and build (funcall build :root-rel "src/"))))

(defun edge-site (e)
  "The (file, function, section) key a locator addresses. Two citations
   sharing it are exactly the pair a slug must separate."
  (let ((file (sym "EDGE-FILE" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (fn (sym "EDGE-QUALIFIED-FUNCTION" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (sid (sym "EDGE-SPEC-ID" "CL-XML-VOCABULARIES/SPEC-COHESION")))
    (list (funcall file e) (funcall fn e) (funcall sid e))))

(defun edge-locator-key (e)
  "EDGE-SITE with the cited DOCUMENT: the key the locator actually groups
   by since 2026-10-30 (internal record of 2026-10-30, EMIT-LINKBASE-XML's site-key). Two
   citations of one section id in two documents — spec:fn-31#X and
   spec:fn-40#X — are two sites, and need no slug between them."
  (let ((key (sym "EDGE-SPEC-KEY" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (rev (sym "EDGE-REVISION" "CL-XML-VOCABULARIES/SPEC-COHESION")))
    ;; and its REVISION when one is named (internal record of 2026-10-31), as the site-key has it
    (append (edge-site e) (list (and key (funcall key e)))
            (let ((r (and rev (funcall rev e)))) (and r (list r))))))

(defun slugs (&optional (edges (edges)))
  "(SLUG FILE FUNCTION SECTION LINE) for every citation carrying one."
  (let ((slug (sym "EDGE-SLUG" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (line (sym "EDGE-LINE" "CL-XML-VOCABULARIES/SPEC-COHESION")))
    (loop for e in edges
          for s = (and slug (funcall slug e))
          when s collect (append (list s) (edge-site e) (list (funcall line e))))))

(defun groups-needing-slugs (&optional (edges (edges)))
  "((FILE FUNCTION SECTION DOCUMENT) . COUNT) for every site cited more than
   once and not yet fully slugged — the authorship queue.

   A group is DONE when every citation in it carries a slug; a group
   with some slugs and some bare is still here, because the bare ones
   still fall back to an ordinal."
  (let ((slug (sym "EDGE-SLUG" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (total (make-hash-table :test #'equal))
        (unslugged (make-hash-table :test #'equal)))
    (dolist (e edges)
      (let ((k (edge-locator-key e)))
        (when (second k)                ; sites in no named form are file-level
          (incf (gethash k total 0))
          (unless (and slug (funcall slug e))
            (incf (gethash k unslugged 0))))))
    (let (rows)
      (maphash (lambda (k n)
                 (when (and (> n 1) (plusp (gethash k unslugged 0)))
                   (push (cons k n) rows)))
               total)
      (sort rows #'> :key #'cdr))))

(defun malformed (&optional (edges (edges)))
  "Slugs outside +SLUG-CHARSET+. The scanner cannot produce one, so a
   hit here means an edge was built by something other than SLUG-AT —
   the check is against a future caller, not against the parser."
  (let ((charset (let ((s (sym "+SLUG-CHARSET+" "CL-XML-VOCABULARIES/SPEC-COHESION")))
                   (and s (boundp s) (symbol-value s)))))
    (when charset
      (loop for row in (slugs edges)
            for s = (first row)
            unless (and (plusp (length s))
                        (every (lambda (c) (find c charset)) s))
              collect row))))

(defun collisions (&optional (edges (edges)))
  "Two citations at the SAME (file, function, section, document) sharing a
   slug.

   This is the failure the guard exists for: the locator would emit one
   fragment for both, fusing two citations into one — which reads as a
   smaller corpus rather than as an error."
  (let ((slug (sym "EDGE-SLUG" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (seen (make-hash-table :test #'equal))
        (bad nil))
    (dolist (e edges)
      (let ((s (and slug (funcall slug e))))
        (when s
          (let ((k (append (edge-locator-key e) (list s))))
            (if (gethash k seen) (pushnew k bad :test #'equal)
                (setf (gethash k seen) t))))))
    bad))

;;; ------------------------------------------------------------------
;;; RENAME — the operation the API exists for
;;; ------------------------------------------------------------------

(defparameter *regenerated-artefacts*
  '("docs/ontology/specs.ttl")
  "Tracked files that are PROJECTIONS of the citation index. A rename never
   rewrites these: they are re-derived, and `ontology-freshness' fails
   if they were not. Listing them is what lets RENAME tell a reference
   it can ignore from one it must report.

   Four left this list 2026-10-02 — cohesion.ttl, citation-linkbase.xml,
   audit-report.md, docs/spec-coverage.md — when they stopped being
   tracked: the citation graph is built on demand from the source
   (tools/citation-graph.lisp), so a rename has no copy of it to ignore.")

(defun grep-mentions (needle)
  "Every tracked file mentioning NEEDLE, as (PATH . LINE-NUMBER) pairs,
   excluding the regenerated artefacts.

   Deliberately a plain textual scan: a slug can be mentioned in prose
   that no parser reads — a narrative entry, a commit message quoted
   into a doc, a comment that names the slug without being it. Those
   are exactly the references a rename breaks silently, so the scan
   must not be limited to what the extractor understands.

   SCANNED: src/, tools/, docs/. NOT test/, and that bound is worth
   stating rather than leaving implicit — test/ is mostly IMPORTED
   third-party corpora (the QT3 and XSLT 3.0 suites, thousands of
   files), where a project slug cannot be referenced and where the
   scan is slow and noisy. It also contains material this reader
   cannot decode: the first attempt died on
   test/qt3tests/fn/id/HighUnicode2.xml, a UTF-16 document whose
   opening octets #(255 254 60 0) are not UTF-8.

   DECODING IS TOTAL. The external format substitutes for an
   undecodable octet rather than signalling, because a rename that
   ABORTS on an unrelated file is useless, and one that SKIPS a file
   silently is worse — it would under-report the very references this
   exists to name."
  (let ((root (project-root))
        (hits nil))
    (dolist (rel (list "src/" "tools/" "docs/"))
      (dolist (path (directory (merge-pathnames (concatenate 'string rel "**/*.*") root)))
        (let ((p (enough-namestring path root)))
          (unless (member p *regenerated-artefacts* :test #'string=)
            (when (and (pathname-name path)
                       (member (pathname-type path)
                               '("lisp" "md" "xsl" "sh" "xml" "txt" "ttl" "asd")
                               :test #'equal))
              (with-open-file (s path :external-format '(:utf-8 :replacement #\?)
                                      :if-does-not-exist nil)
                (when s
                  (loop for line = (read-line s nil nil)
                        for n from 1
                        while line
                        when (search needle line)
                          do (push (cons p n) hits)))))))))
    (nreverse hits)))

(defun rename (old new &key apply)
  "Rename slug OLD to NEW. DRY RUN unless :APPLY is true.

   Returns (values SOURCE-SITES OTHER-MENTIONS), and prints both.

   WHAT IT REWRITES: the `@OLD' occurrences in source, which are the
   slug itself. WHAT IT REPORTS: every other mention of OLD anywhere
   tracked outside the regenerated artefacts — prose in docs/, a
   narrative entry, a comment that names the slug without being it.
   Those are the references a silent rename breaks, and this cannot
   fix them because it cannot know which mentions MEAN the slug. Naming
   them is the point; fixing them is the author's call."
  (let* ((charset (let ((s (sym "+SLUG-CHARSET+" "CL-XML-VOCABULARIES/SPEC-COHESION")))
                    (and s (boundp s) (symbol-value s)))))
    (unless (and charset (plusp (length new))
                 (every (lambda (c) (find c charset)) new))
      (error "slug:rename — ~S is not a legal slug (charset ~S)" new charset)))
  (let* ((sites (remove-if-not (lambda (r) (string= (first r) old)) (slugs)))
         (marked (format nil "@~A" old))
         (replacement (format nil "@~A" new))
         (mentions (remove-if (lambda (hit)
                                ;; a source line carrying the slug ITSELF is a
                                ;; site, not a loose mention
                                (find-if (lambda (r)
                                           (and (string= (second r) (car hit))
                                                (= (fifth r) (cdr hit))))
                                         sites))
                              (grep-mentions old))))
    (format t "~&slug:rename ~A -> ~A~@[  (DRY RUN — pass :apply t)~]~%"
            old new (not apply))
    (format t "~&  ~D source site~:P carrying the slug:~%" (length sites))
    (dolist (r sites) (format t "     ~A:~D  ~A~%" (second r) (fifth r) (third r)))
    (format t "~&  ~D other mention~:P this CANNOT rewrite:~%" (length mentions))
    (dolist (h mentions) (format t "     ~A:~D~%" (car h) (cdr h)))
    (when (and apply sites)
      (let ((files (remove-duplicates (mapcar #'second sites) :test #'string=)))
        (dolist (f files)
          (let* ((path (merge-pathnames f (project-root)))
                 (text (with-open-file (s path :external-format :utf-8)
                         (let ((buf (make-string (file-length s))))
                           (subseq buf 0 (read-sequence buf s))))))
            (with-open-file (o path :direction :output :external-format :utf-8
                                    :if-exists :supersede)
              (write-string (%replace-all text marked replacement) o))))
        (format t "~&  rewrote ~D file~:P. The regenerated artefacts are NOT ~
                   touched — re-run the ontology generators and gate.~%"
                (length files))))
    (values sites mentions)))

(defun %replace-all (text needle replacement)
  (with-output-to-string (out)
    (loop with start = 0
          for at = (search needle text :start2 start)
          while at
          do (write-string text out :start start :end at)
             (write-string replacement out)
             (setf start (+ at (length needle)))
          finally (write-string text out :start start))))

;;; ------------------------------------------------------------------
;;; The gate's view
;;; ------------------------------------------------------------------

(defun report (&optional (stream *standard-output*))
  "Every slug, and the groups still waiting for one."
  (let ((e (edges)))
    (unless e (format stream "~&slug: spec-cohesion unavailable~%")
      (return-from report nil))
    (let ((s (slugs e)) (g (groups-needing-slugs e)))
      (format stream "~&~D slug(s) in src/:~%" (length s))
      (dolist (r s) (format stream "   ~A~30T~A ~A~%" (first r) (third r) (fourth r)))
      (format stream "~&~D group(s) still addressed by an ordinal ~
                      (one function, one section, cited more than once):~%"
              (length g))
      (dolist (row (subseq g 0 (min 10 (length g))))
        (format stream "   x~D  ~A  ~A~%" (cdr row)
                (second (car row)) (third (car row))))
      (length g))))

(defparameter *definition-line-cells*
  '(;; THE BUG, 2026-09-21: the name is the last thing on the line.
    ("(defstruct iri-parts"          "iri-parts")
    ("(defparameter +b2-eq+"         "+b2-eq+")
    ("(defvar *x*   "                "*x*")
    ("(defmethod foo"                "foo")
    ("(defgeneric g"                 "g")
    ;; CONTROLS that always worked — the lambda list terminates the name.
    ("(defun parse-iri-parts (iri)"  "parse-iri-parts")
    ("(defun f (x) ..."              "f")
    ;; CONTROLS the fix must NOT swallow. A form with no name at all,
    ;; a form that is not a definition, and — the one that matters —
    ;; a COMMENTED-OUT definition, which must stay invisible: the
    ;; fallback is `end of line is a terminator', not `scan anywhere'.
    ("(defun"                        nil)
    ("(defun "                       nil)
    ("(not-a-def name"               nil)
    ("  ;; (defstruct commented"     nil)
    ("   (defun nested-is-column-0-only (x)" "nested-is-column-0-only")
    ;; THE OPTIONS FORM of defstruct, where the name heads a nested
    ;; list. Found by the corpus arm below AFTER the end-of-line fix,
    ;; not by anyone writing cells — six in src/, every one of them a
    ;; node or context struct whose docstring cites a specification.
    ("(defstruct (xpath-qname"        "xpath-qname")
    ("(defstruct (namespace-node (:constructor %make-ns))" "namespace-node")
    ;; THE LINE MUST START WITH `(`. Without that guard the scan drops
    ;; the FIRST character whatever it is and reads on, so a line
    ;; opening with any single character before `defun NAME` — a quote
    ;; in prose, a reader macro — would be read as a definition and
    ;; every citation after it filed under a function that does not
    ;; exist. Added after a falsification that removed the guard and
    ;; stayed GREEN: nothing in the suite could see it, which made the
    ;; guard an unpinned claim rather than a checked one.
    ("\"defun foo\" is the shape"      nil)
    ("'defun quoted-not-a-definition"  nil))
  "(LINE . EXPECTED-NAME) for DEFUN-LINE-FUNCTION-NAME.

   WHY THIS LIVES IN THE SLUG SUITE. A citation's locator is (file,
   FUNCTION, section); the function half comes from this one predicate
   walking the file, and when it misses a definition the walker keeps
   the PREVIOUS name — so the citation is not lost, it is filed under
   the wrong identity, which reads as a perfectly good locator. That
   is the exact failure the locator arc was opened to remove, one
   level down, and it is why the queue this suite reports can only be
   trusted as far as the predicate is.

   Measured 2026-09-21: 390 definitions in src/ end their name at
   end-of-line, and 335 citations — 10% of all 3311 — were filed
   against the preceding definition because of it.")

(defparameter *slug-at-cells*
  ;; (LINE POSITION EXPECTED) — POSITION is where the citation ended.
  '(("§13.1's @value-space rule"        5 "value-space")
    ("§13.1'S @capital-possessive"      5 "capital-possessive")
    ("§13.1's@no-space"                 5 "no-space")
    ("§13.1 @plain rule"                5 "plain")
    ;; CONTROLS. A lone apostrophe is a CLOSING QUOTE in this
    ;; codebase's prose, and reading it as a possessive would take the
    ;; words after a QUOTED citation as its slug — the one way this
    ;; extension could do damage.
    ("`spec:xpath-40#id-value-comparisons “Value Comparisons”', and the rest" 18 nil)
    ;; THE CELL THAT PINS THE `s'. A permissive check — skip any
    ;; apostrophe — reads this quoted citation as owning the words
    ;; after it, and answers "not-its-slug". Without this cell the
    ;; `s' requirement is an unpinned claim: the control above cannot
    ;; see it, because there is no @ after that comma to be stolen.
    ("`spec:xpath-40#id-value-comparisons “Value Comparisons”' @not-its-slug"  18 nil)
    ("§13.1's rule with no slug"        5 nil)
    ("§2.3 [4]/[4a] production"         4 nil)
    ("§13.1 see @ the end"              5 nil))
  "SLUG-AT, which accepts a POSSESSIVE between the citation and the mark.

   WHY THE POSSESSIVE IS ADMITTED. Measured 2026-09-22 while draining
   the queue: of the 90 sites where a slug had nowhere to go, 85 were
   the single construction `§N's X'. Every one would otherwise have to
   be REWRITTEN rather than annotated, and many span two lines
   (`§5.3.5's first' / `arm …'), so rewriting means restructuring
   hand-written prose to say what it already says. Admitting the
   possessive turns 85 rewrites into 85 insertions.")

(defparameter *section-ref-cells*
  '(("§14bis.4: a fragment"        ("§14bis.4"))
    ("(§14bis) none"               ("§14bis"))
    ("§4.6.1, §14bis.5)"           ("§4.6.1" "§14bis.5"))
    ("§14 plain"                   ("§14"))
    ("§17.3. trailing"             ("§17.3"))
    ;; CONTROLS: the suffix must END the word, or `bis'/`ter' would
    ;; swallow the start of the next one.
    ("§3bistro glued"              ("§3"))
    ("§12terse glued"              ("§12")))
  "FIND-SECTION-REFS, which reads a `bis'/`ter' suffix as PART OF THE
   NUMBER.

   Measured 2026-09-22: the scan stopped at the first non-digit, so
   every `§14bis.4' was recorded as a citation of `§14'. ELEVEN
   distinct sections — §14bis through §14bis.10 — collapsed into one,
   and the graph asserted 21 references to a §14 the prose never
   cites. A wrong section reads exactly like a right one.")

(defun citation-syntax-failures ()
  "The cells above that the two readers get wrong."
  (let ((sl (sym "SLUG-AT" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (fs (sym "FIND-SECTION-REFS" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (bad '()))
    (when sl
      (dolist (cell *slug-at-cells*)
        (destructuring-bind (line pos want) cell
          (let ((got (funcall sl line pos)))
            (unless (equal got want) (push (list :slug line got want) bad))))))
    (when fs
      (dolist (cell *section-ref-cells*)
        (destructuring-bind (line want) cell
          (let ((got (mapcar #'third (funcall fs line))))
            (unless (equal got want) (push (list :section line got want) bad))))))
    (nreverse bad)))

(defun definition-line-failures ()
  "The cells above that DEFUN-LINE-FUNCTION-NAME gets wrong, plus a
   CORPUS arm: every line in src/ shaped `(<defform> NAME' with
   nothing after the name must be detected. The unit cells state the
   rule; the corpus arm is what notices when real code grows a shape
   the cells did not imagine."
  (let ((d (sym "DEFUN-LINE-FUNCTION-NAME" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (bad '()))
    (when d
      (dolist (cell *definition-line-cells*)
        (destructuring-bind (line want) cell
          (let ((got (funcall d line)))
            (unless (equal got want)
              (push (list line got want) bad)))))
      (dolist (file (directory (merge-pathnames
                                 "src/**/*.lisp"
                                 (asdf:system-source-directory :cl-xml-vocabularies))))
        (with-open-file (in file :external-format :utf-8
                                 :element-type 'character)
          (loop for line = (read-line in nil nil)
                while line
                do (let* ((trimmed (string-right-trim '(#\Space #\Tab #\Return) line))
                          (n (length trimmed)))
                     ;; the shape the bug missed: `(<defform> NAME' and
                     ;; nothing more, at column 0.
                     (when (and (plusp n)
                                (char= (char trimmed 0) #\()
                                (not (find #\) trimmed))
                                (= 1 (count #\Space trimmed))
                                (null (funcall d trimmed))
                                (let ((sp (position #\Space trimmed)))
                                  (member (subseq trimmed 1 sp)
                                          '("defun" "defmethod" "defmacro"
                                            "defgeneric" "defstruct" "defclass"
                                            "defvar" "defparameter" "defconstant")
                                          :test #'string-equal)))
                       (push (list (format nil "~a" trimmed) nil :corpus) bad)))))))
    (nreverse bad)))

(defun check (&key verbose)
  "Returns (values PASS FAIL SKIP).

   THREE CHECKS, and deliberately NOT a fourth. Slugs must be
   well-formed and must not collide, and the authorship queue must be
   REPORTED — but a group without a slug is NOT a failure. Making it
   one would turn 234 groups into a wall that forces either a mass
   migration or a ceiling nobody reads; the ordinal is a correct, if
   weaker, reference in the meantime. The queue shrinks by authorship.
   See memory:feedback_references_to_identities_not_coordinates."
  (let ((e (edges)) (pass 0) (fail 0))
    (unless e
      (format t "~&  [slug: spec-cohesion unavailable — skipped]~%")
      (return-from check (values 0 0 1)))
    (flet ((note (ok name detail)
             (if ok (incf pass) (incf fail))
             (when (or verbose (not ok))
               (format t "~&  ~:[FAIL~;pass~]  slug ~A — ~A~%" ok name detail))))
      (let ((bad (malformed e)) (dup (collisions e)) (q (groups-needing-slugs e)))
        (note (null bad) "well-formed"
              (if bad (format nil "~D slug(s) outside the charset, first ~S"
                              (length bad) (first (first bad)))
                  (format nil "~D slug(s), all within the charset" (length (slugs e)))))
        (note (null dup) "no-collisions"
              (if dup (format nil "~D (file, function, section) key~:P carry ~
                                   the same slug twice — the locator would ~
                                   fuse them: ~S" (length dup) (first dup))
                  "no two citations at one site share a slug"))
        (note t "queue"
              (format nil "~D group~:P still addressed by an ordinal (reported, ~
                           not failed — see the docstring)" (length q)))
        ;; THE FOURTH CHECK, and it IS a failure: the other three judge
        ;; slugs, and this one judges whether the locator they attach
        ;; to names the right definition at all.
        (let ((bad (citation-syntax-failures)))
          (note (null bad) "citation-syntax"
                (if bad
                    (format nil "~D cell~:P wrong, first ~S" (length bad) (first bad))
                    (format nil "~D slug-at and ~D section-ref cell~:P"
                            (length *slug-at-cells*) (length *section-ref-cells*)))))
        (let ((bad (definition-line-failures)))
          (note (null bad) "enclosing-definition"
                (if bad
                    (format nil "~D line~:P mis-read by DEFUN-LINE-FUNCTION-NAME, ~
                                 first ~S" (length bad) (first bad))
                    (format nil "~D unit cell~:P and every `(<defform> NAME' line ~
                                 in src/" (length *definition-line-cells*)))))))
    (values pass fail 0)))
