;;;; boundary-audit.lisp — channel-coverage audit (Tool A).
;;;;
;;;; Boundary-membrane instrument for M2, the function/argument
;;;; coercion membrane (design-boundary-membrane-instruments.md,
;;;; narrative membrane-instruments-2026-06).
;;;;
;;;; Detects MISTRANSPORT: a function parameter that is USED AS a node
;;;; (its body applies a node-only operation to it) but crosses a
;;;; non-node channel — i.e. its position in *fn-arg-conventions* is
;;;; absent or :atomic, so the node is atomised to a string before the
;;;; body sees it. This is the fn:key class (2026-06-12): key's
;;;; node()? 3rd arg had no convention entry, atomised, and key fell
;;;; back to the principal source document.
;;;;
;;;; The body is the source of truth. This REPLACES the hand-curated
;;;; manifest in fn-signature-conformance.lisp with a derived check:
;;;; a node-using parameter with no node-admitting channel is a breach,
;;;; whether or not anyone remembered to list it.
;;;;
;;;; Source forms come from the shared Phase 0 substrate (source-forms /
;;;; sf) — no longer a private copy of the reader.
;;;;
;;;;   (load "tools/boundary-audit.lisp")  ; engine already loaded
;;;;   (ba:report)                         ; human-readable audit
;;;;   (ba:breaches)                       ; list of breach plists
;;;;   (ba:audit)                          ; (values breaches lints)

(defpackage #:boundary-audit
  (:use #:cl)
  (:nicknames #:ba)
  (:export #:audit #:breaches #:report #:gate
           #:*node-sinks* #:*fn-package* #:*fo-surface-package*))

(in-package #:boundary-audit)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SOURCE-FORMS")
    (load (merge-pathnames "source-forms.lisp"
                           (or *load-pathname* *compile-file-pathname*
                               *default-pathname-defaults*)))))

(defparameter *fn-package* "com.afluentlife.fn"
  "Home package of the F&O function definitions analysed.")

(defparameter *node-sinks*
  '(;; STRUCTURAL / identity operations — they need the node's
    ;; identity or tree position, which atomisation destroys. A
    ;; parameter used this way must arrive AS A NODE.
    "parent-node" "child-nodes" "attributes" "node-type"
    "document-element" "local-name" "namespace-uri" "qualified-name"
    "root"
    ;; engine-internal coercers that only make sense on a node
    "%node-arg" "%context-node-or-xpdy0002")
  "Operations whose first argument must be a NODE (identity/structure
   needed). Deliberately EXCLUDES string-value / typed-value-of / data:
   those are the bridge OUT of nodehood — a parameter only atomised
   that way is correctly served by an :atomic channel (which hands the
   body the string-value), so they are not needs-node signals. Matched
   by symbol-name, package-independent (dom:/nav:/% all resolve to the
   same op).")

(defparameter *fo-surface-package* "com.afluentlife.fn"
  "Home package of the public F&O functions — the ones the evaluator
   dispatches by name and that therefore cross the M2 argument-coercion
   membrane. The `fn:` source nickname maps here. Internal helpers
   (defined in cl-xml-vocabularies/fn) live INSIDE the membrane and are
   not governed by *fn-arg-conventions*; the audit skips them.")

;;; ── convention table lookup ────────────────────────────────────────

(defun conventions-for (local-name)
  (let ((tbl (symbol-value (find-symbol "*FN-ARG-CONVENTIONS*"
                                        "CL-XML-VOCABULARIES/EVAL"))))
    (cdr (assoc local-name tbl :test #'equal))))

(defun node-admitting-p (convention)
  "T iff CONVENTION lets a node cross unatomised. :node preserves a
   singleton node; :item* keeps raw items (nodes survive). Everything
   else (:atomic, (:atomic …), :numeric, :string, NIL/default)
   atomises — a node would arrive as a string."
  (or (eq convention :node) (eq convention :item*)))

;;; ── the audit ──────────────────────────────────────────────────────
;;; Body forms + param/usage queries come from sf (Phase 0 substrate).
;;; We scope reading to src/fn/, with the loaded fn package as the
;;; read-time fallback so dom:/nav:/… body references resolve.

(defun audit ()
  "Return (values BREACHES LINTS). BREACH = a node-using parameter
   whose channel does not admit a node. LINT = a :node channel on a
   parameter the body never uses as a node (over-broad)."
  (let ((breaches nil) (lints nil))
    (dolist (def (sf:defuns :subdir "src/fn/"))
      (when (string-equal (or (sf:def-package def) "") *fo-surface-package*)
        (let* ((local (string-downcase (sf:def-name def)))
               (params (sf:positional-params (sf:def-lambda-list def)))
               (node-used (sf:params-as-first-arg-of (sf:def-body def) params *node-sinks*))
               (conv (conventions-for local)))
          (loop for p in params for i from 0
                for channel = (nth i conv)
                for used = (member p node-used :test #'string=)
                do (cond
                     ((and used (not (node-admitting-p channel)))
                      (push (list :fn local :pos i :param p
                                  :used-as :node :channel channel
                                  :file (pathname-name (sf:def-file def)))
                            breaches))
                     ((and (not used) (eq channel :node))
                      (push (list :fn local :pos i :param p
                                  :channel :node :note "declared :node, body never node-uses it")
                            lints)))))))
    (values (nreverse breaches) (nreverse lints))))

(defun breaches () (values (audit)))

(defun report (&optional (stream *standard-output*) &key show-lints)
  (multiple-value-bind (breaches lints) (audit)
    (format stream "~&== M2 channel-coverage audit ==~%")
    (if breaches
        (progn
          (format stream "~%BREACHES (node-using param on a non-node channel):~%")
          (dolist (b breaches)
            (format stream "  ~A  arg ~D (~A)  used-as :node  channel ~S  [~A]~%"
                    (getf b :fn) (getf b :pos) (string-downcase (getf b :param))
                    (getf b :channel) (getf b :file))))
        (format stream "~%  no breaches — every node-using parameter crosses a node channel~%"))
    ;; Lints (declared :node, no direct node-use detected) are ADVISORY:
    ;; v1 breach detection is conservative — it only fires on a param
    ;; used as the direct first argument of a structural sink — so it
    ;; under-detects indirect node use (e.g. (%node-arg (if … node …))).
    ;; That keeps breaches false-positive-free (gate-safe) at the cost
    ;; of recall, which is why lints are noisy and off by default.
    (when (and show-lints lints)
      (format stream "~%lints (advisory — declared :node, no direct node-use seen):~%")
      (dolist (l lints)
        (format stream "  ~A  arg ~D (~A)~%"
                (getf l :fn) (getf l :pos)
                (string-downcase (getf l :param)))))
    (format stream "~%~D breach(es)~@[, ~D advisory lint(s)~]~%"
            (length breaches) (and show-lints (length lints)))
    (values (length breaches) (length lints))))

(defun gate ()
  "Gate entry point: returns (values PASS FAIL) for
   verify-everything. One synthetic check that passes iff there are no
   M2 channel-coverage breaches; FAIL = the breach count."
  (let ((n (length (breaches))))
    (if (zerop n) (values 1 0) (values 0 n))))
