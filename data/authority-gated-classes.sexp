;;;; data/authority-gated-classes.sexp — the authority controller's GATED
;;;; CLASSES, in the repository (internal record of 2026-11-18, decision of 2026-11-18). internal record docs/rules.md's
;;;; "The authority controller" names this file and CLAUDE.md states the rule
;;;; from there (tools/layered-view.sh regen). Before anything in one of these
;;;; classes, call (authority:check-intent (list :goal G :substrate …
;;;; :rationale …)), G one of the class's :GOALS, and act on the verdict.
;;;;
;;;; PROVENANCE. Moved from the auto-memory's design_authority_controller.md
;;;; ("Gated classes"), on the Apple M5 Max machine. On the x86-64 Intel Mac where this file was written
;;;; neither that memory file nor cl-authority-controller exists (internal record of 2026-11-18
;;;; S1, K3; internal record of 2026-11-09 found the same on 2026-11-09), so the classes here are
;;;; the repository's own last statement of them — CLAUDE.md before internal record of 2026-11-09
;;;; (55b8ada9, lines 81-85) — and the goals the briefs record. :VERIFIED-AGAINST
;;;; says what each was read from. The suite authority-classes
;;;; (tools/authority-classes-check.lisp) compares the class ids with the
;;;; controller's wherever ASDF finds it, and SKIPS — never passes — that arm
;;;; where it does not; :CONTROLLER names the function it asks.
(:classes
 ((:archive-or-namespaced-xml-shell
   :goals (:tool-use)
   :text "Bash invocations on file paths matching .docx, .xlsx, .pptx, .epub, .zip, or namespaced .xml")
  (:surgical-edit-dsl
   :goals (:tool-use)
   :text "surgical-edit DSL invocations (a corpus's fix DSL and its per-volume fix files)")
  (:corpus-rename
   :goals (:tool-use)
   :text "any rename / canonicalisation across a corpus")
  (:unzip-grep-analog
   :goals (:tool-use)
   :text "anything where the analog of \"unzip + grep\" or \"sed on XML\" is on the table")
  (:substantial-work-and-completion
   :goals (:build :design :refactor :ship :arc-completion)
   :text "starting substantial build, design or refactor work, and declaring a ship or an arc complete"))
 :controller
 (:system "cl-authority-controller"
  :package "AUTHORITY"
  :entry "CHECK-INTENT"
  ;; the controller's answer to `which classes are gated' — a list of class
  ;; ids, or of entries whose first element is one. CHECKED 2026-11-19 on the
  ;; M5: cl-authority-controller (src/service.lisp) defines CHECK-INTENT but NO
  ;; classes function, so where it loads this suite FAILS naming this key —
  ;; adding one to the controller is David's call (a separate project).
  :classes-function "GATED-CLASSES")
 :verified-against
 (("55b8ada9:CLAUDE.md" "lines 81-85: before gated tool-use, substantial build/design/refactor, or ship/arc-completion")
  ("docs/scaffold-mutation-brief.md" "line 35: the redirect fires on :goal :design / :build")
  ("memory:design_authority_controller.md" "READ on the Apple M5 Max machine 2026-11-19 by the orchestrator: its five \"Gated classes\" bullets, verbatim but for one client file name generalised; NOT gated: Read, Edit on plain source, internal Lisp evaluation, in-ecosystem CLI with no anti-pattern equivalent")))
