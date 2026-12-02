;;;; error-audit.lisp — find error codes that want a single guard (erra).
;;;;
;;;; Operationalises the reflective observation from 2026-07: a spec
;;;; error code (XPDY0002, XTTE0570, …) thrown for the SAME condition
;;;; from MANY functions is an architectural smell — it should funnel
;;;; through one guard, with the differing context recovered from the
;;;; call stack (cf. ensure-focus / nearest-fn-name). But multi-site is
;;;; NOT automatically a smell; it depends on two properties:
;;;;
;;;;   - distinct ENCLOSING FUNCTIONS (scatter), not throw-line count —
;;;;     three branches of one guard (check-as-cardinality) are fine.
;;;;   - near-identical MESSAGES (same condition), not distinct
;;;;     conditions that merely share a spec code (XTDE0420: comment vs
;;;;     processing-instruction "not allowed here").
;;;;
;;;; Classification per code:
;;;;   :funnel-candidate    ≥2 functions AND one message  → the smell
;;;;   :local-duplication   1 function,  ≥2 sites, one msg → extract a helper
;;;;   :distinct-conditions ≥2 messages                    → legitimate
;;;;   :single              1 site                          → already funneled
;;;;
;;;; Error codes are strings, invisible to cg (same gap as macros), so
;;;; this is a textual scan: throw form + 4-letter/4-digit code on one
;;;; line, attributed to the nearest top-level (def… on the line.
;;;; Candidates are HARVESTED (issue-collector) — one run reports them
;;;; all, and re-running after a change tells you if new scatter crept in.

(defpackage #:error-audit
  (:nicknames #:erra)
  (:use #:cl)
  (:export #:audit #:classify #:report #:*dirs*))

(in-package #:error-audit)

(defvar *dirs* '("src" "tools") "Repo-relative subtrees to scan.")

(defparameter +code-re+  "[A-Z]{4}[0-9]{4}")
(defparameter +throw-re+ "\\((error|cerror|signal|warn|[a-z][a-z-]*-error)\\b")
(defparameter +def-re+   "^\\((?:defun|defmethod|defmacro|defgeneric)\\s+([^ (]+)")

(defstruct site code fn file line)

(defun %root () (asdf:system-source-directory :cl-xml-vocabularies))

(defun %files ()
  (loop for d in *dirs*
        append (directory (merge-pathnames (format nil "~A/**/*.lisp" d) (%root)))))

(defun %rel (path)
  (let* ((dirs (pathname-directory path))
         (pos (position "cl-xml-vocabularies" dirs :test #'string=))
         (rest (if pos (nthcdr (1+ pos) dirs) (last dirs 2))))
    (format nil "~{~A/~}~A" rest (file-namestring path))))

(defun %message-signature (line code)
  "Reduce LINE to a condition signature: drop the code, format
   directives, digits and punctuation; keep lowercased words. Two throw
   sites with the same signature are raising for the same condition."
  (let* ((s (string-downcase line))
         (s (cl-ppcre:regex-replace-all (string-downcase code) s " "))
         (s (cl-ppcre:regex-replace-all "~.?[a-z@\\[\\]*<>]" s " ")) ; format dirs
         (s (cl-ppcre:regex-replace-all "[^a-z ]" s " "))
         (s (cl-ppcre:regex-replace-all "\\s+" s " ")))
    (string-trim " " s)))

(defun audit ()
  "Scan every throw site; return a hash CODE -> list of SITEs and a
   parallel hash CODE -> list of message signatures."
  (let ((by-code (make-hash-table :test 'equal))
        (sigs    (make-hash-table :test 'equal)))
    (dolist (f (%files))
      (let ((current-fn nil) (n 0))
        (with-open-file (s f :if-does-not-exist nil)
          (when s
            (loop for line = (read-line s nil :eof) until (eq line :eof) do
              (incf n)
              (multiple-value-bind (m g) (cl-ppcre:scan-to-strings +def-re+ line)
                (when m (setf current-fn (aref g 0))))
              (let ((trimmed (string-left-trim '(#\Space #\Tab) line)))
                (when (and (plusp (length trimmed))
                           (char/= (char trimmed 0) #\;)          ; not a comment
                           (cl-ppcre:scan +throw-re+ line))
                  (dolist (code (cl-ppcre:all-matches-as-strings +code-re+ line))
                    (push (make-site :code code :fn current-fn :file (%rel f) :line n)
                          (gethash code by-code))
                    (push (%message-signature line code) (gethash code sigs))))))))))
    (values by-code sigs)))

(defun classify (sites signatures)
  "Return (values class distinct-functions distinct-messages) for one
   code's SITES and message SIGNATURES."
  (let ((nfn  (length (remove-duplicates (mapcar #'site-fn sites) :test #'equal)))
        (nmsg (length (remove-duplicates signatures :test #'equal)))
        (n    (length sites)))
    (values (cond ((= n 1) :single)
                  ((>= nmsg 2) :distinct-conditions)
                  ((>= nfn 2) :funnel-candidate)
                  (t :local-duplication))
            nfn nmsg)))

(defun report (&optional (stream *standard-output*))
  "Audit the tree and report each multi-site error code by class,
   harvesting the funnel candidates (the ensure-focus smell). Returns
   the list of candidate issue strings."
  (multiple-value-bind (by-code sigs) (audit)
    (let ((buckets (make-hash-table :test 'eq)))
      (maphash (lambda (code sites)
                 (multiple-value-bind (class nfn nmsg)
                     (classify sites (gethash code sigs))
                   (push (list code sites nfn nmsg) (gethash class buckets))))
               by-code)
      (flet ((fns-of (sites)
               (remove-duplicates (remove nil (mapcar #'site-fn sites)) :test #'equal)))
        (format stream "~&== error-throw audit (~D codes) ==~%" (hash-table-count by-code))
        (dolist (class '(:funnel-candidate :local-duplication :distinct-conditions))
          (let ((rows (sort (gethash class buckets) #'> :key #'third)))
            (format stream "~%~A (~D):~%" class (length rows))
            (dolist (row rows)
              (destructuring-bind (code sites nfn nmsg) row
                (format stream "  ~A  ~D site(s), ~D fn(s), ~D msg(s)~%    ~{~A~^ · ~}~%"
                        code (length sites) nfn nmsg (fns-of sites))))))
        ;; harvest the actionable smell
        (let ((issues
                (ic:call-with-issue-collector
                  (lambda (issue)
                    (dolist (row (gethash :funnel-candidate buckets))
                      (destructuring-bind (code sites nfn nmsg) row
                        (declare (ignore nmsg))
                        (funcall issue
                                 "~A: one condition thrown from ~D functions (~{~A~^, ~}) — funnel to a single guard (cf. ensure-focus)"
                                 code nfn (fns-of sites))))))))
          (format stream "~%~D funnel candidate(s) harvested.~%" (length issues))
          issues)))))
