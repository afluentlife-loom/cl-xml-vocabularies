;;;; tools/citation-hook.lisp — what an edit did to a file's spec
;;;; citations, told at the edit.
;;;;
;;;; WHY (narrative citation-graph-on-edit-2026-10). David: "we are dealing
;;;; with a graph database that perhaps should be updated in conjunction
;;;; with an edit and that is where I thought the (automated) hook should
;;;; lie … the Deming problem of relying on inspection over process." The
;;;; graph is now built on demand from the source (tools/citation-graph.lisp),
;;;; so there is nothing to UPDATE; what an edit can still do is make the
;;;; source less graphable. The gate's ratchet (tools/citation/ledger.sexp)
;;;; catches that fifteen minutes and a branch later; this tells the editor
;;;; at the edit, while the reason is in front of them.
;;;;
;;;; HOW. ai-interact-mcp's post-edit protocol calls REPORT with the edited
;;;; file and its text from before the edit. For a cited source file (under
;;;; src/, or one of spec-cohesion's extra cited files) both texts become
;;;; citation documents, both are checked against
;;;; tools/citation/citations.rnc and citations.sch, and the report says
;;;; what moved: each rule's failure count before → after, and the
;;;; Schematron's message — which names the repair — for each failure the
;;;; edit introduced. It INFORMS; it never refuses. A file that cites
;;;; nothing before or after gets no report.
;;;;
;;;; Beside the two schemas' rules it makes one judgment of its own,
;;;; `unresolved-section': a § citation whose specification — as the
;;;; citation document attributes it — has a derived section table that
;;;; lacks the section. The gate's citation-targets asks the same of the
;;;; whole tree; this asks it of the edit. Added 2026-10-03, when an edit
;;;; citing `§99.9' was reported as `every rule holds'.
;;;;
;;;; The project root is found from the FILE (the directory holding
;;;; cl-xml-vocabularies.asd), not from ASDF, so an edit in a worktree is
;;;; checked against that worktree's schemas.

(defpackage #:citation-hook
  (:use #:cl)
  (:local-nicknames (#:cd #:citation-document)
                    (#:sc #:cl-xml-vocabularies/spec-cohesion)
                    (#:dom #:cl-xml-vocabularies/dom)
                    (#:rng #:cl-xml-vocabularies/relaxng)
                    (#:sch #:cl-xml-vocabularies/schematron)
                    (#:ev #:cl-xml-vocabularies/eval))
  (:export #:report #:check-text #:cited-path-p #:register))

(in-package #:citation-hook)

(defun project-root-of (file)
  "The nearest ancestor directory of FILE holding cl-xml-vocabularies.asd."
  (loop for dir = (uiop:pathname-directory-pathname file)
          then (uiop:pathname-parent-directory-pathname dir)
        repeat 30
        when (probe-file (merge-pathnames "cl-xml-vocabularies.asd" dir)) return dir
        until (equal dir (uiop:pathname-parent-directory-pathname dir))))

(defun cited-path-p (rel)
  "Does spec-cohesion walk the project-relative path REL? The .lisp files
under src/ but its own directory, which quotes citations as examples, and
its extra cited files. The edit's report and the commit's check both ask
this, so the two cannot disagree about which files they judge — they did
until 2026-10-03, each with its own copy and neither with the skip."
  (and (string-equal (pathname-type rel) "lisp")
       (or (and (eql 0 (search "src/" rel)) (not (sc::skip-directory-p rel)))
           (and (member rel sc::*extra-cited-files* :test #'string=) t))))

(defun cited-rel (file root)
  "FILE's project-relative path when spec-cohesion walks it, else NIL."
  (let ((rel (enough-namestring (truename file) (truename root))))
    (when (cited-path-p rel) rel)))

;;; ── the two schemas, compiled once per root and schema version ─────

(defvar *compiled* (make-hash-table :test 'equal)
  "(root rnc-date sch-date) → (grammar . rules).")

(defun schemas (root)
  (let* ((rnc (merge-pathnames "tools/citation/citations.rnc" root))
         (sch (merge-pathnames "tools/citation/citations.sch" root))
         (key (list (namestring root) (file-write-date rnc) (file-write-date sch))))
    (or (gethash key *compiled*)
        (setf (gethash key *compiled*)
              (cons (rng::compile-compact (uiop:read-file-string rnc))
                    (sch:compile-schematron sch))))))

(defun normalise (message)
  "MESSAGE with its line numbers and runs of whitespace gone, so a failure
an edit merely MOVED down the file is not reported as one it introduced."
  (let ((words (uiop:split-string message :separator '(#\Space #\Newline #\Tab))))
    (format nil "~{~A~^ ~}"
            (loop for w in (remove "" words :test #'string=)
                  unless (or (every #'digit-char-p (string-right-trim ".,;:)" w))
                             (string= w "line"))
                    collect w))))

(defun unresolved-sections (sites file-level)
  "Each § citation among SITES and FILE-LEVEL whose specification — as the
citation document attributes it, an inherited scope's included — has a
derived section table that lacks the cited section, as (id . message): the
judgment the gate's citation-targets makes, made at the edit. A
specification with no table is not judged here, as it is not there; a
fragment citation needs the engine, and is left to the gate."
  (loop for (cite . where) in (append (loop for site in sites
                                            append (mapcar (lambda (c) (cons c (cd::site-pointer site)))
                                                           (cd::site-cites site)))
                                      (mapcar (lambda (c) (cons c "file level")) file-level))
        for key = (sc:edge-spec-key cite)
        for ref = (getf cite :spec-id)
        when (and (eq (getf cite :kind) :spec-section) ref
                  (cd::tabled-p key) (not (sc::section-entry ref key)))
          collect (cons "unresolved-section"
                        (format nil "~A ~A in ~A: ~A has no section ~A. The number may be ~
                                     another specification's; name that one, or cite the ~
                                     section this one has."
                                key ref where key ref))))

(defun check-text (text rel root)
  "TEXT (a source file's contents, at project path REL) as its citation
document, checked. Returns (values CITATIONS GRAMMAR-OK FAILURES): the
number of citations, and each failed assertion as (id . message)."
  (uiop:with-temporary-file (:pathname tmp :type "lisp" :stream s :direction :output
                             :external-format :utf-8)
    (write-string text s)
    (finish-output s)
    (multiple-value-bind (sites file-level) (cd:file-citations tmp rel)
      (let* ((count (+ (length file-level)
                       (reduce #'+ sites :key (lambda (x) (length (cd::site-cites x))))))
             (doc (dom:parse-xml (cd:citation-document tmp rel)))
             (schemas (schemas root))
             (root-element (find :element (dom:child-nodes doc) :key #'dom:node-type))
             (svrl (sch:validate (cdr schemas) doc))
             (ids (ev:evaluate-xpath
                   "//Q{http://purl.oclc.org/dsdl/svrl}failed-assert !
                      (string(@id) || codepoints-to-string(57344)
                       || normalize-space(string-join(.//text(), ' ')))"
                   :environment (ev:make-environment :context-item svrl))))
        (values count
                (rng:validate (car schemas) root-element)
                (append (mapcar (lambda (row)
                                  (let ((p (position (code-char #xE000) row)))
                                    (cons (subseq row 0 p) (subseq row (1+ p)))))
                                (if (listp ids) ids (list ids)))
                        (unresolved-sections sites file-level)))))))

(defun report (file old-text)
  "The post-edit report for FILE, whose text before the edit was OLD-TEXT;
NIL when FILE is not a cited source file or cites nothing either side."
  (let* ((root (project-root-of file))
         (rel (and root (cited-rel file root))))
    (when rel
      (multiple-value-bind (n-before ok-before before) (check-text old-text rel root)
        (declare (ignore ok-before))
        (multiple-value-bind (n-after ok-after after)
            (check-text (uiop:read-file-string file :external-format :utf-8) rel root)
          (unless (and (zerop n-before) (zerop n-after))
            (let* ((ids (remove-duplicates (mapcar #'car (append before after)) :test #'string=))
                   (counts (loop for id in (sort ids #'string<)
                                 for b = (count id before :key #'car :test #'string=)
                                 for a = (count id after :key #'car :test #'string=)
                                 collect (list id b a)))
                   (seen (mapcar (lambda (f) (cons (car f) (normalise (cdr f)))) before))
                   (introduced (remove-if (lambda (f)
                                            (member (cons (car f) (normalise (cdr f))) seen
                                                    :test #'equal))
                                          after)))
              (with-output-to-string (s)
                (format s "CITATIONS: ~A — ~D citation~:P~:[ (was ~D)~;~*~]; ~
                           ~:[GRAMMAR REFUSES THE DOCUMENT (a parser or document bug)~;graphable shape~]"
                        rel n-after (= n-before n-after) n-before ok-after)
                (let ((open (remove-if #'zerop counts :key #'third)))
                  (if open
                      (format s "; open: ~{~{~A ~D~}~^, ~}"
                              (mapcar (lambda (c) (list (first c) (third c))) open))
                      (format s "; every rule holds")))
                (loop for (id b a) in counts
                      unless (= a b)
                        do (format s "~%  ~A: ~D → ~D~:[ (the edit repaired ~D)~; (the edit ADDED ~D)~]"
                                   id b a (> a b) (abs (- a b))))
                (loop for f in introduced
                      for i from 0
                      while (< i 5)
                      do (format s "~%  NEW ~A: ~A" (car f) (cdr f)))
                (when (> (length introduced) 5)
                  (format s "~%  … and ~D more" (- (length introduced) 5)))))))))))

(defun register ()
  "Add REPORT to ai-interact-mcp's post-edit hooks, when that server is the
image. By symbol, so a reloaded REPORT is the one called."
  (let ((hooks (and (find-package "AI-INTERACT-MCP")
                    (find-symbol "*POST-EDIT-HOOKS*" "AI-INTERACT-MCP"))))
    (when (and hooks (boundp hooks))
      (pushnew 'report (symbol-value hooks))
      t)))

(register)
