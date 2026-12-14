;;;; dead-code-guard.lisp — refine cg:dead-code by rescue reason.
;;;;
;;;; cg:dead-code lists project functions with zero STATIC in-project
;;;; callers (who-calls). That set is a candidate pool, not a verdict:
;;;; the code-map comparison (graph-vs-grep, 2026-07) showed who-calls
;;;; is blind to whole classes of reachability —
;;;;   - EXPORTED API           : callers live outside the analysed image
;;;;   - GENERIC functions       : method dispatch is not a static edge
;;;;   - #'NAME references        : passed to funcall/apply/mapcar/tables
;;;;   - 'NAME / "name" dispatch  : the evaluator calls F&O/XSLT/XPath
;;;;                                functions BY NAME through a table
;;;; so a raw "584 dead" is mostly false positives. This guard attaches
;;;; the reason(s) a candidate is likely NOT dead and returns the small
;;;; remainder that survives every rescue — the high-confidence set.
;;;;
;;;; Dogfoods both code-map substrates: cg (the call graph) for the
;;;; candidate pool, sf (the body-AST layer) for the dynamic signals
;;;; who-calls can't see.
;;;;
;;;;   (dcg:report)        ; breakdown + the surviving suspicious list
;;;;   (dcg:suspicious)    ; just the survivors, as data
;;;;   (dcg:analyze)       ; full per-candidate classification
;;;;   (dcg:analyze :edge-kinds '(:xref))  ; over the compiler's edges alone:
;;;;                       ; what only a registry calls joins the pool, and is
;;;;                       ; rescued REGISTRY-HELD with the registry holding it
;;;;                       ; (:registry-held), or reported (decision of 2026-11-21)
;;;;   (dcg:report *standard-output* '(:xref))

(defpackage #:dead-code-guard
  (:use #:cl)
  (:nicknames #:dcg)
  (:export #:analyze #:report #:suspicious))

(in-package #:dead-code-guard)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SOURCE-FORMS")
    (load (merge-pathnames "source-forms.lisp"
                           (or *load-pathname* *compile-file-pathname*
                               *default-pathname-defaults*)))))

(defun %norm (s) (string-upcase s))   ; case-fold PKG:NAME so cg (real
                                       ; package-name case) and sf (declared
                                       ; in-package case) compare equal.

(defun dynamic-signals ()
  "Scan every defun once (via the lenient reader — load-independent) for
what who-calls misses. Returns (values SHARP QUOTED STRINGS DEFNAMES),
all keyed by up-cased \"PKG:NAME\" (STRINGS by downcased literal):
  SHARP    — reached via #'SYM   (function SYM)
  QUOTED   — reached via 'SYM     (quote SYM)
  STRINGS  — downcased string literals (name-dispatch keys)
  DEFNAMES — actual source (defun …)s.
A candidate absent from DEFNAMES is fboundp but not hand-written —
a defstruct copier/predicate, a method, a macro — not deletable source."
  (let ((sharp (make-hash-table :test 'equal))
        (quoted (make-hash-table :test 'equal))
        (strings (make-hash-table :test 'equal))
        (defnames (make-hash-table :test 'equal)))
    (dolist (def (sf:defuns))
      (let ((pkg (sf:def-package def)))
        (setf (gethash (%norm (sf:def-fqn def)) defnames) t)
        (labels ((w (f)
                   (cond
                     ((stringp f) (setf (gethash (string-downcase f) strings) t))
                     ((consp f)
                      (let ((head (and (sf:stok-p (car f)) (sf:stok-name (car f)))))
                        (when (and head (member head '("FUNCTION" "QUOTE") :test #'string=)
                                   (sf:stok-p (second f)))
                          (let ((fqn (sf:tok-fqn (second f) pkg)))
                            (when fqn
                              (setf (gethash (%norm fqn)
                                             (if (string= head "FUNCTION") sharp quoted))
                                    t)))))
                      (loop for tl = f then (cdr tl) while (consp tl) do (w (car tl)))))))
          (mapc #'w (sf:def-body def)))))
    (values sharp quoted strings defnames)))

(defun classify (candidate sharp quoted strings defnames &optional holders)
  "Rescue reasons for a \"PKG:NAME\" CANDIDATE, most-authoritative first.
STRONG = not-source-defun / exported / generic / sharp-quoted / quoted /
registry-held (generated-or-method, public surface, a concrete reference,
or a function a declared registry holds — HOLDERS, REGISTRY-HOLDERS'
table; such a function is a candidate only over compiler edges). WEAK =
name-dispatched (downcased name is a string literal somewhere — the
evaluator's by-name call, a loose heuristic). NIL reasons ⇒ survives as
a genuine hand-written uncalled defun."
  (let* ((colon (position #\: candidate :from-end t))
         (pkg (and colon (find-package (subseq candidate 0 colon))))
         (nm  (and colon (subseq candidate (1+ colon))))
         (key (%norm candidate))
         (reasons nil))
    (when (and pkg nm)
      (unless (gethash key defnames) (push :not-source-defun reasons))
      (multiple-value-bind (sym status) (find-symbol nm pkg)
        (when (eq status :external) (push :exported reasons))
        (when (and sym (fboundp sym) (typep (fdefinition sym) 'generic-function))
          (push :generic reasons))
        (when (gethash key sharp)  (push :sharp-quoted reasons))
        (when (gethash key quoted) (push :quoted reasons))
        (when (and holders (gethash key holders)) (push :registry-held reasons))
        (when (and nm (gethash (string-downcase nm) strings))
          (push :name-dispatched reasons))))
    (nreverse reasons)))

(defparameter *strong-reasons*
  '(:not-source-defun :exported :generic :sharp-quoted :quoted :registry-held))

(defun registry-holders ()
  "The registries of the last cg:build that hold each function: an EQUAL
hash table, up-cased \"PKG:NAME\" -> the names of the registries whose
edges target it (code-graph:registry-edges — `function-library', a
table's or hook's variable, a hook binding's hook)."
  (let ((holders (make-hash-table :test 'equal)))
    (dolist (e (code-graph:registry-edges) holders)
      (pushnew (third e) (gethash (%norm (second e)) holders) :test #'equal))))

(defun analyze (&key (edge-kinds :all))
  "Classify every cg:dead-code candidate over EDGE-KINDS (code-graph's
*EDGE-KINDS*: :ALL, every edge, the default; '(:XREF), the compiler's
edges alone — the pool then holds what only a registry calls, the
function library's home functions among it, decision of 2026-11-21). Returns a
plist: :total :by-reason (alist reason->count, overlapping) :suspicious
(list of candidates with NO rescue reason) :weak-only (rescued only by
the loose name-dispatch heuristic — review-worthy) :registry-held (alist
candidate -> the registries holding it, REGISTRY-HOLDERS: each such
candidate rescued by name, with its registry)."
  (multiple-value-bind (sharp quoted strings defnames) (dynamic-signals)
    (let ((dead (let ((cg::*query-backend* :pgraph) (code-graph:*edge-kinds* edge-kinds))
                  (code-graph:dead-code)))
          (holders (registry-holders))
          (by-reason (make-hash-table)) (suspicious nil) (weak-only nil) (held nil))
      (dolist (d dead)
        (let ((rs (classify d sharp quoted strings defnames holders)))
          (dolist (r rs) (incf (gethash r by-reason 0)))
          (when (member :registry-held rs)
            (push (cons d (gethash (%norm d) holders)) held))
          (cond ((null rs) (push d suspicious))
                ((null (intersection rs *strong-reasons*)) (push d weak-only)))))
      (let (alist) (maphash (lambda (k v) (push (cons k v) alist)) by-reason)
        (list :total (length dead)
              :by-reason (sort alist #'> :key #'cdr)
              :suspicious-n (length suspicious)
              :weak-only-n (length weak-only)
              :suspicious (sort suspicious #'string<)
              :weak-only (sort weak-only #'string<)
              :registry-held (sort held #'string< :key #'car))))))

(defun suspicious (&key (edge-kinds :all)) (getf (analyze :edge-kinds edge-kinds) :suspicious))

(defun report (&optional (s *standard-output*) (edge-kinds :all))
  (let* ((a (analyze :edge-kinds edge-kinds)))
    (format s "~&== dead-code guard (~:[compiler edges only~;every edge~]) ==~%" (eq edge-kinds :all))
    (format s "~D raw candidates (zero static in-project callers)~%" (getf a :total))
    (format s "~%rescued by (overlapping):~%")
    (dolist (row (getf a :by-reason))
      (format s "  ~18@A  ~D~%" (string-downcase (symbol-name (car row))) (cdr row)))
    (when (getf a :registry-held)
      (format s "~%~D rescued as registry-held, each with the registry holding it:~%"
              (length (getf a :registry-held)))
      (dolist (h (getf a :registry-held))
        (format s "    ~A  ~{~A~^ ~}~%" (string-downcase (car h)) (cdr h))))
    (format s "~%~D survive every rescue — high-confidence suspicious:~%"
            (getf a :suspicious-n))
    (dolist (d (getf a :suspicious)) (format s "    ~A~%" (string-downcase d)))
    (format s "~%(~D more rescued ONLY by the loose name-dispatch heuristic — worth a look)~%"
            (getf a :weak-only-n))
    (getf a :suspicious-n)))
