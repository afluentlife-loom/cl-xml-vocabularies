;;;; query.lisp — REPL-callable queries against an extracted index.
;;;;
;;;; All queries take EDGES (a list as returned by build-index) plus
;;;; a target identifier. Lookups are linear scans — fine for the
;;;; expected scale (hundreds to low thousands of edges); a hashed
;;;; index would matter if we crossed 100k edges.

(in-package #:cl-xml-vocabularies/spec-cohesion)

;;; ===================================================================
;;; In-image cache (v0.18.26)
;;; ===================================================================
;;;
;;; build-index walks the source tree and takes 2-3 seconds cold.
;;; The walk is amortisable: cache the result in *cached-edges* so
;;; the first query in an image triggers the walk and subsequent
;;; queries hit the cache. All public query entry points default
;;; their EDGES argument to (edges), which returns the cached value
;;; (building on first call).
;;;
;;; Source changes mid-session don't auto-invalidate — call
;;; (refresh-cache) after editing source if you want a fresh walk.
;;; Image restart discards the cache (no persistence).

(defvar *cached-edges* nil
  "Lazy-populated cache of (build-index) result. NIL means uncached;
   first query in an image triggers the walk. (refresh-cache)
   forces a rebuild.")

(defun edges (&key refresh)
  "Return the cached edges (building lazily on first call). When
   :REFRESH is T, force a rebuild from current source state."
  (cond
    ((or refresh (null *cached-edges*))
     (setf *cached-edges* (build-index)))
    (t *cached-edges*)))

(defun refresh-cache ()
  "Force a rebuild of *cached-edges* from current source state.
   Returns the new edge count for sanity-checking."
  (length (edges :refresh t)))

;;; ===================================================================
;;; Forward query: spec-id → sites
;;; ===================================================================

(defun sites-for-spec (spec-id &optional (edges (edges)))
  "Return all edges referencing SPEC-ID. SPEC-ID is matched literally
   against edge-spec-id (case-sensitive). Useful for `@grammar/...`
   anchors and for exact section refs like `§17.3`.

   For prefix-match semantics (e.g. \"give me everything under
   §17\"), use sites-for-spec-prefix."
  (remove-if-not (lambda (e) (string= (edge-spec-id e) spec-id))
                 edges))

(defun sites-for-spec-prefix (prefix &optional (edges (edges)))
  "Return edges whose spec-id starts with PREFIX. Useful for
   subsection rollups: `(sites-for-spec-prefix \"§17.\" edges)`
   returns every site under §17 (operator family)."
  (remove-if-not (lambda (e)
                   (let ((id (edge-spec-id e)))
                     (and (>= (length id) (length prefix))
                          (string= id prefix
                                   :end1 (length prefix)))))
                 edges))

;;; ===================================================================
;;; Reverse query: site → spec-ids
;;; ===================================================================

(defun specs-for-file (file &optional (edges (edges)))
  "Return all distinct spec-ids referenced anywhere in FILE.
   FILE is matched as a suffix of edge-file so callers can use a
   short path (`equality.lisp`) or a full relative path
   (`src/sparql/dispatch/equality.lisp`)."
  (let ((seen (make-hash-table :test 'equal))
        (out nil))
    (dolist (e edges)
      (let ((ef (edge-file e)))
        (when (and (>= (length ef) (length file))
                   (string= ef file
                            :start1 (- (length ef) (length file))))
          (let ((id (edge-spec-id e)))
            (unless (gethash id seen)
              (setf (gethash id seen) t)
              (push id out))))))
    (sort out #'string<)))

(defun specs-for-function (fn-name &optional (edges (edges)))
  "Return all distinct spec-ids referenced inside the function
   named FN-NAME. FN-NAME is matched exact against edge-function."
  (let ((seen (make-hash-table :test 'equal))
        (out nil))
    (dolist (e edges)
      (when (and (edge-function e)
                 (string= (edge-function e) fn-name))
        (let ((id (edge-spec-id e)))
          (unless (gethash id seen)
            (setf (gethash id seen) t)
            (push id out)))))
    (sort out #'string<)))

;;; ===================================================================
;;; Coverage queries
;;; ===================================================================

(defun coverage-gaps (&optional (edges (edges)))
  "Return a plist summarising coverage gaps:
     :files-no-spec       — files with zero spec citations (orphans)
     :spec-once-only      — spec-ids cited exactly once (likely under-anchored)
     :grammar-singletons  — @grammar anchors at only one site (likely
                            single-file topics, not really cross-cutting)
     :unresolved-documents — project documents cited from src/ that are
                            not files in the repository
   This is heuristic — coverage gaps may be intentional, but the
   query gives an audit starting point.

   :DOC-SECTION edges do NOT satisfy :files-no-spec and are not counted in
   :spec-once-only. A file citing only `docs/xquery-context-scope.md §4`
   has a design document, which is not the same as having a specification
   anchor, and this tool exists to measure the second. Counting the two
   together is how a project document came to be reported as XQuery 3.1
   in the first place."
  (let* ((spec-counts (make-hash-table :test 'equal))
         (files-with-spec (make-hash-table :test 'equal))
         (grammar-counts (make-hash-table :test 'equal))
         (unresolved-docs (make-hash-table :test 'equal)))
    (dolist (e edges)
      (cond
        ((eq (edge-kind e) :doc-section)
         (unless (document-present-p (edge-document e))
           (setf (gethash (edge-document e) unresolved-docs) t)))
        (t
         (incf (gethash (edge-spec-id e) spec-counts 0))
         (setf (gethash (edge-file e) files-with-spec) t)
         (when (eq (edge-kind e) :grammar-anchor)
           (incf (gethash (edge-spec-id e) grammar-counts 0))))))
    (let ((spec-once nil)
          (grammar-once nil)
          (all-files (mapcar #'cdr (walk-source-files))))
      (maphash (lambda (id count)
                 (when (= count 1) (push id spec-once)))
               spec-counts)
      (maphash (lambda (id count)
                 (when (= count 1) (push id grammar-once)))
               grammar-counts)
      (list :files-no-spec
            (sort (loop for f in all-files
                        unless (gethash f files-with-spec)
                          collect f)
                  #'string<)
            :spec-once-only (sort spec-once #'string<)
            :grammar-singletons (sort grammar-once #'string<)
            :unresolved-documents
            (sort (loop for d being the hash-keys of unresolved-docs collect d)
                  #'string<)))))

;;; ===================================================================
;;; Summary helpers
;;; ===================================================================

(defun edges-by-spec-id (&optional (edges (edges)))
  "Group EDGES by spec-id. Returns alist sorted by spec-id."
  (let ((groups (make-hash-table :test 'equal)))
    (dolist (e edges)
      (push e (gethash (edge-spec-id e) groups nil)))
    (sort
     (loop for id being the hash-keys of groups
           collect (cons id (gethash id groups)))
     #'string< :key #'car)))

(defun edges-by-kind (&optional (edges (edges)))
  "Partition EDGES by :kind. Returns plist
   (:spec-section LIST :doc-section LIST :grammar-anchor LIST :test-id LIST).

   A CASE with no fallthrough silently drops an unlisted kind, which is
   why :doc-section had to be added here in the same edit that introduced
   it: the emitted index is built from this plist, so a missing clause
   would have removed the citations from the report rather than
   reclassifying them."
  (let ((spec nil) (doc nil) (gram nil) (test nil))
    (dolist (e edges)
      (case (edge-kind e)
        (:spec-section   (push e spec))
        (:doc-section    (push e doc))
        (:grammar-anchor (push e gram))
        (:test-id        (push e test))))
    (list :spec-section (nreverse spec)
          :doc-section (nreverse doc)
          :grammar-anchor (nreverse gram)
          :test-id (nreverse test))))
