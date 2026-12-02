;;;; boundary-map.lisp — the boundary map (Phase 4).
;;;;
;;;; The single pane over the membrane instruments
;;;; (design-boundary-membrane-instruments.md, narrative
;;;; membrane-instruments-2026-06). Makes the engine's boundaries
;;;; visible to ourselves: names each membrane, its channels, the
;;;; instrument that guards it, and its LIVE state — read fresh from
;;;; the instruments the gate keeps current.
;;;;
;;;;   (load "tools/boundary-map.lisp")   ; engine loaded
;;;;   (bm:report)                        ; the full live map
;;;;   (bm:status-line)                   ; one-line summary for the gate

(defpackage #:boundary-map
  (:use #:cl)
  (:nicknames #:bm)
  (:export #:report #:status-line #:membranes))

(in-package #:boundary-map)

(eval-when (:load-toplevel :execute)
  (let ((here (or *load-pathname* *default-pathname-defaults*)))
    (unless (find-package "BOUNDARY-AUDIT")
      (load (merge-pathnames "boundary-audit.lisp" here)))
    (unless (find-package "DERIVATION-CLONES")
      (load (merge-pathnames "derivation-clones.lisp" here)))))

(defun call* (pkg name &rest args)
  (apply (find-symbol name pkg) args))

(defun membranes ()
  "The three membranes, each with its identity, channels, guarding
   instrument, and a thunk returning (values pass fail detail) live."
  (list
   (list :id "M1" :name "navigator protocol"
         :sep "model (XDM)  ↔  host trees (cxml-stp · rune-dom · sxml)"
         :channels "parent-node · child-nodes · node-type · string-value · typed-value-of · …"
         :instrument "m1-derivation-clones"
         :breach "a model concept reconstructed at call sites (root ×N)"
         :state (lambda ()
                  (multiple-value-bind (p f) (call* "DERIVATION-CLONES" "GATE")
                    (values p f
                            (let ((cl (call* "DERIVATION-CLONES" "CLUSTERS")))
                              (format nil "~D advisory cluster(s) reported" (length cl)))))))
   (list :id "M2" :name "argument coercion"
         :sep "a function body  ↔  the evaluator's runtime values"
         :channels ":node · :item* · :atomic · (:atomic xs:type) · :numeric"
         :instrument "m2-channel-coverage"
         :breach "a node-typed parameter atomised at the boundary (fn:key)"
         :state (lambda ()
                  (multiple-value-bind (p f) (call* "BOUNDARY-AUDIT" "GATE")
                    (values p f
                            (let ((b (call* "BOUNDARY-AUDIT" "BREACHES")))
                              (if b (format nil "~{~A~^, ~}"
                                            (mapcar (lambda (x) (getf x :fn)) b))
                                  "every node-using param crosses a node channel"))))))
   (list :id "M3" :name "document identity"
         :sep "a node's own tree  ↔  other trees (principal source, params, document())"
         :channels "root · per-(name,doc) key cache · node identity"
         :instrument "m3-provenance"
         :breach "a foreign node served a privileged default's data"
         :state (lambda ()
                  (multiple-value-bind (p f) (call* "DERIVATION-CLONES" "PROVENANCE-GATE")
                    (values p f
                            (format nil "~{~A~^, ~} (spec-mandated defaults)"
                                    (call* "DERIVATION-CLONES" "PROVENANCE-CONSUMERS"))))))))

(defun report (&optional (s *standard-output*))
  (format s "~&╔════════════════════════════════════════════════════════════╗~%")
  (format s   "║  BOUNDARY MAP — the engine's membranes, live              ║~%")
  (format s   "╚════════════════════════════════════════════════════════════╝~%")
  (format s "~%The model is reasonable-about because each boundary is a typed~%")
  (format s "membrane: a concept is DERIVED ONCE inside it, and a value~%")
  (format s "crosses only through a channel typed to its receiver.~%")
  (dolist (m (membranes))
    (multiple-value-bind (pass fail detail) (funcall (getf m :state))
      (declare (ignore pass))
      (format s "~%──────────────────────────────────────────────────────────────~%")
      (format s "~A · ~A   [~A]~%" (getf m :id) (getf m :name)
              (if (zerop fail) "✓ intact" (format nil "✗ ~D breach(es)" fail)))
      (format s "   ~A~%" (getf m :sep))
      (format s "   channels:  ~A~%" (getf m :channels))
      (format s "   leak mode: ~A~%" (getf m :breach))
      (format s "   instrument: ~A — ~A~%" (getf m :instrument) detail)))
  (format s "~%──────────────────────────────────────────────────────────────~%")
  (format s "~A~%" (status-line))
  (values))

(defun status-line ()
  (format nil "Boundary map:  ~{~A~^  ·  ~}"
          (mapcar (lambda (m)
                    (multiple-value-bind (p f) (funcall (getf m :state))
                      (declare (ignore p))
                      (format nil "~A ~A" (getf m :id) (if (zerop f) "✓" (format nil "✗~D" f)))))
                  (membranes))))
