;;;; The differential's engine side: run the generated streamed forms (cases.sexp,
;;;; written by the Lean executable xfdiff) through this engine's XForms FormModel, and
;;;; write one line per event in the model's format, for cmp.
;;;;
;;;;   engine-inc.txt   an arrival loads the form so far (inputs already shown keep
;;;;                    their current values), then xforms-rebuild + xforms-recalculate
;;;;                    + xforms-revalidate, as after an insert;
;;;;                    writes recalculate INCREMENTALLY (the engine's own path)
;;;;   engine-full.txt  the same, with a forced full recalculation after every write
;;;;
;;;; The driver itself is the XForms test system's (xforms/test/xf17-recalculation-
;;;; repairs.lisp: XFD-RUN, XFD-SIBLING), where the gate runs it against the model's
;;;; answers by SHA-256; this file loads it, for README.md's re-run. Measurement only.
;;;; Load with CL_SOURCE_REGISTRY pinned to the worktree (README.md).
(require :asdf)

(asdf:load-system "cl-xml-vocabularies-xforms/test")
