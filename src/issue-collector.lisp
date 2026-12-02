;;;; issue-collector.lisp — harvest a guard SET instead of failing fast.
;;;;
;;;; A guard set is a run of checks. Fail-fast raises on the first that
;;;; trips and MASKS every latent one behind it; you fix, re-run, hit
;;;; the next, repeat. Harvesting runs the whole set, collecting every
;;;; failure into a returned list, so all issues surface at once.
;;;;
;;;; The FUNCTION is the real primitive — a higher-order function is
;;;; enough, no macro capability required. The macro is ergonomic sugar
;;;; over it (removes the lambda/flet boilerplate per site) and is
;;;; therefore LEVERAGE-justified: provisional until it earns a second
;;;; call site. Status tracked in docs/abstraction-ledger.sexp.

(defpackage #:issue-collector
  (:nicknames #:ic)
  (:use #:cl)
  (:export #:call-with-issue-collector #:with-issue-collector))

(in-package #:issue-collector)

(defun call-with-issue-collector (fn)
  "Call FN with a reporter — (report fmt &rest args) — that accumulates
   one formatted issue per call; return the issues in call order. FN
   runs to completion: a guard SET, not fail-fast, so no tripped check
   masks a later one. This HOF is the primitive; WITH-ISSUE-COLLECTOR
   is sugar over it."
  (let ((issues '()))
    (funcall fn (lambda (fmt &rest args) (push (apply #'format nil fmt args) issues)))
    (nreverse issues)))

(defmacro with-issue-collector ((report) &body body)
  "Bind REPORT to a local reporter function inside BODY and return the
   harvested issue list (in order). Each `(REPORT \"fmt\" args…)` records
   an issue and continues — the set is harvested, never short-circuited.

   Sugar over CALL-WITH-ISSUE-COLLECTOR (the real, capability-free
   primitive), so it earns its keep on leverage (avoided boilerplate),
   not capability — see the ledger + @macro block below."
  (let ((rf (gensym "REPORT-FN")))
    `(call-with-issue-collector
       (lambda (,rf)
         (flet ((,report (fmt &rest args) (apply ,rf fmt args)))
           (declare (ignorable #',report))
           ,@body)))))

#|@macro with-issue-collector
  why       ergonomic sugar over call-with-issue-collector (a HOF — the
            real primitive); removes the lambda+flet boilerplate per
            harvest site. LEVERAGE-justified, NOT capability (the
            function suffices).
  sites     2 — fg:file-topic · xsd:collect-type-violations
            (cg can't see macro sites; grep)
  status    ESTABLISHED 2026-07-09 — reached the 2-site leverage
            threshold and relocated from the code-tools into its own
            zero-dep system (cl-xml-vocabularies/issues) so an engine
            consumer (XSD facet validation) could depend on it.
            Trajectory tracked in docs/abstraction-ledger.sexp.
  verdict   KEEP.
|#
