;;;; file-graph.lisp — file-level projection of the call graph (fg).
;;;;
;;;; The file-as-node view: contract cg's function call graph by file
;;;; membership. Each function edge becomes either INTERNAL (both ends
;;;; in one file — the file's cohesion, collapsed into the node) or a
;;;; BOUNDARY crossing (its coupling). A file's crossings split into
;;;; INBOUND (who depends on this file) and OUTBOUND (what this file
;;;; depends on) — the two symmetric halves of the file's membrane.
;;;; See the file-as-node design discussion in
;;;; narrative/code-topic-context-2026-07.
;;;;
;;;; Membership is the symbol's real definition-source (sb-introspect),
;;;; NOT sm's source-parsed def-package: cg keys nodes by a symbol's
;;;; HOME package (the vocab package for fn: functions) while sm records
;;;; the FILE's in-package (the impl package), so a name+package join
;;;; mismatches exactly on the namespaced vocabularies. The definition
;;;; source is authoritative and is the same substrate cg is built on.

(defpackage #:file-graph
  (:nicknames #:fg)
  (:use #:cl)
  (:export #:build #:file-of #:membrane #:report #:members #:file-topic
           #:*file-of* #:*edges*))

(in-package #:file-graph)

(defvar *file-of* nil "fn-iri -> repo-relative source file (string), or NIL.")
(defvar *edges* nil  "List of (caller-iri . callee-iri) from cg's call graph.")

(defun %rel-path (pathname)
  "Repo-relative path (src/fn/context.lisp) so same-basename files in
   different modules (package.lisp, eval.lisp) don't collide. Falls back
   to the trailing dir + name for files outside the project tree."
  (let* ((dirs (pathname-directory pathname))
         (pos (position "cl-xml-vocabularies" dirs :test #'string=))
         (rest (if pos (nthcdr (1+ pos) dirs) (last dirs 2))))
    (format nil "~{~A/~}~A" rest (file-namestring pathname))))

(defun %iri->sym (iri)
  "urn:clfn:PKG:NAME -> the interned symbol, or NIL. PKG carries no
   colon, so the first colon after the 9-char prefix separates it from
   NAME."
  (when (and (stringp iri) (> (length iri) 9))
    (let* ((body (subseq iri 9))
           (c (position #\: body)))
      (when c
        (let ((p (find-package (subseq body 0 c))))
          (and p (find-symbol (subseq body (1+ c)) p)))))))

(defun %sym->file (sym)
  (ignore-errors
    (let* ((obj (or (macro-function sym)
                    (and (fboundp sym) (fdefinition sym))))
           (ds (and obj (sb-introspect:find-definition-source obj)))
           (p  (and ds (sb-introspect:definition-source-pathname ds))))
      (and p (%rel-path p)))))

(defun build ()
  "Project cg's call graph to the file level: ensure cg is built,
   resolve every distinct function node to its defining file (once,
   cached), and keep the edge list.
   Returns (values file-count node-count edge-count)."
  (unless cg:*graph* (cg:build))
  (let ((edges (cg:query "SELECT ?s ?o WHERE { ?s <urn:clcg:calls> ?o }"))
        (files (make-hash-table :test 'equal))
        (nodes (make-hash-table :test 'equal))
        (pairs nil))
    (dolist (sol edges)
      (let ((s (cdr (assoc "s" sol :test #'string=)))
            (o (cdr (assoc "o" sol :test #'string=))))
        (when (and s o)
          (push (cons s o) pairs)
          (setf (gethash s nodes) t (gethash o nodes) t))))
    (maphash (lambda (iri v) (declare (ignore v))
               (let ((sym (%iri->sym iri)))
                 (setf (gethash iri files) (and sym (%sym->file sym)))))
             nodes)
    (setf *file-of* files *edges* (nreverse pairs))
    (values (length (remove-duplicates
                      (loop for f being the hash-values of files when f collect f)
                      :test #'equal))
            (hash-table-count files)
            (length *edges*))))

(defun file-of (iri) (and *file-of* (gethash iri *file-of*)))

(defun %ensure () (unless *edges* (build)))

(defun membrane (file)
  "The file-as-node membrane for FILE (a repo-relative path). Plist:
   :members (function count), :cohesion (internal edge count),
   :inbound / :outbound as ((other-file . crossing-count) …) sorted
   desc. Internal edges collapse into cohesion; boundary crossings are
   the coupling, split into who-depends-on-me / what-I-depend-on."
  (%ensure)
  (let ((internal 0)
        (inbound (make-hash-table :test 'equal))
        (outbound (make-hash-table :test 'equal))
        (members 0))
    (maphash (lambda (iri f) (declare (ignore iri))
               (when (equal f file) (incf members)))
             *file-of*)
    (dolist (e *edges*)
      (let ((fs (file-of (car e))) (fo (file-of (cdr e))))
        (cond
          ((and (equal fs file) (equal fo file)) (incf internal))
          ((equal fo file) (incf (gethash (or fs "?") inbound 0)))
          ((equal fs file) (incf (gethash (or fo "?") outbound 0))))))
    (flet ((sorted (h)
             (sort (let (a) (maphash (lambda (k v) (push (cons k v) a)) h) a)
                   #'> :key #'cdr)))
      (list :file file :members members :cohesion internal
            :inbound (sorted inbound) :outbound (sorted outbound)))))

(defun members (file)
  "The function nodes (iris) defined in FILE."
  (%ensure)
  (let (acc)
    (maphash (lambda (iri f) (when (equal f file) (push iri acc))) *file-of*)
    (nreverse acc)))

(defun %short-name (iri)
  (let ((s (%iri->sym iri))) (if s (symbol-name s) iri)))

(defun %file-tail (relpath)
  "Drop the leading src/ for compact display; ? stays ?."
  (cond ((or (null relpath) (equal relpath "?")) "?")
        ((and (>= (length relpath) 4) (string= "src/" relpath :end2 4))
         (subseq relpath 4))
        (t relpath)))

(defun %pairs->string (pairs)
  (format nil "~{~A~^ ~}"
          (mapcar (lambda (p) (format nil "~A(~D)" (%file-tail (car p)) (cdr p)))
                  pairs)))

(defun file-topic (file &optional (stream *standard-output*))
  "Render FILE's two-level @topic: the module-level membrane (fg) plus
   per-function spokes (each member's external callee files, the
   drill-in level). The build is itself a GUARD SET: rather than
   failing fast on the first problem, it harvests ALL issues into a set
   and reports them, so latent problems aren't masked by the first one.
   Returns (values membrane-plist issues)."
  (%ensure)
  (let* ((m (membrane file))
         (mem (members file))
         (mem-set (let ((h (make-hash-table :test 'equal)))
                    (dolist (i mem h) (setf (gethash i h) t))))
         (out (make-hash-table :test 'equal))    ; member -> set of external files
         (touched (make-hash-table :test 'equal)))
    (dolist (e *edges*)
      (let ((s (car e)) (o (cdr e)))
        (when (gethash s mem-set)
          (setf (gethash s touched) t)
          (let ((fo (file-of o)))
            (unless (equal fo file) (pushnew (or fo "?") (gethash s out) :test #'equal))))
        (when (gethash o mem-set) (setf (gethash o touched) t))))
    ;; The build is a GUARD SET — harvest ALL issues (ic:with-issue-collector),
    ;; never fail-fast, so no tripped check masks a latent one.
    (let ((issues
            (ic:with-issue-collector (issue)
              (let ((unresolved (loop for (f . n) in (getf m :outbound)
                                      when (equal f "?") sum n)))
                (when (plusp unresolved)
                  (issue "~D outbound crossing(s) to an unresolved file (sb-introspect gap)"
                         unresolved)))
              (let ((isolated (remove-if (lambda (i) (gethash i touched)) mem)))
                (when isolated
                  (issue "~D member(s) with no static edge (dynamic-only or dead): ~{~A~^ ~}"
                         (length isolated) (mapcar #'%short-name isolated))))
              (when (and (> (getf m :members) 1) (zerop (getf m :cohesion)))
                (issue "no internal cohesion: ~D members that never call each other (a bag, not a module)"
                       (getf m :members))))))
      ;; --- render ---
      (format stream "~&#|@topic-file ~A~%" file)
      (format stream "  module   ~D fns · cohesion ~D internal edges~%"
              (getf m :members) (getf m :cohesion))
      (format stream "  in       ~:[(none — dynamic-inbound)~;~:*~A~]~%"
              (and (getf m :inbound) (%pairs->string (getf m :inbound))))
      (format stream "  out      ~:[(none)~;~:*~A~]~%"
              (and (getf m :outbound) (%pairs->string (getf m :outbound))))
      (format stream "  members  (fn -> external callee files; drill-in spokes)~%")
      (dolist (i mem)
        (format stream "    ~28A ~{~A~^ ~}~%"
                (%short-name i)
                (or (mapcar #'%file-tail (gethash i out)) '("(internal only)"))))
      (format stream "  issues   (harvested — a fail-fast guard would show only the 1st)~%")
      (if issues
          (dolist (x issues) (format stream "    - ~A~%" x))
          (format stream "    (none)~%"))
      (format stream "|#~%")
      (values m issues))))

(defun report (file &optional (stream *standard-output*))
  "Print FILE's membrane — the substrate a multi-function @topic renders."
  (let ((m (membrane file)))
    (format stream "~&== file-as-node: ~A ==~%" file)
    (format stream "  members ~D · internal cohesion ~D edges~%"
            (getf m :members) (getf m :cohesion))
    (format stream "  INBOUND  (who depends on this file):~%")
    (if (getf m :inbound)
        (loop for (f . n) in (getf m :inbound) do (format stream "  ~5D  ~A~%" n f))
        (format stream "    (none)~%"))
    (format stream "  OUTBOUND (what this file depends on):~%")
    (if (getf m :outbound)
        (loop for (f . n) in (getf m :outbound) do (format stream "  ~5D  ~A~%" n f))
        (format stream "    (none)~%"))
    m))
