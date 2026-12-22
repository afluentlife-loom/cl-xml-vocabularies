;;;; xforms/test/run.lisp — the XForms suites, run as the gate's one entry.

(in-package #:cl-xml-vocabularies-xforms/test)

(defun settle-define-times ()
  "Give each registered primary system whose DEFINE-OP time is T its .asd's
   write date, the stamp a completed DEFINE-OP records; the systems settled,
   by name. Why: ASDF 3.3.1's LOAD-ASD sets that time to T before it operates,
   and inside one session the operation is then answered from the session's
   cache, so the T stays. A cold load of this test system does that to
   cl-xml-vocabularies (its tier search reads cl-xml-vocabularies-tools.asd,
   and each secondary found after that LOAD-ASDs the primary's file again).
   Outside the session T reads as older than the file: the next FIND-SYSTEM
   reads the .asd again, which marks every secondary system not loaded, and
   the next load of anything reloads the engine under the run (XR1). Nothing
   is loaded here."
  (let ((op (asdf:make-operation 'asdf:define-op))
        (settled '()))
    (asdf:map-systems
     (lambda (system)
       (let ((name (asdf:component-name system))
             (file (asdf:system-source-file system)))
         (when (and (string= name (asdf:primary-system-name name))
                    (eq (asdf::component-operation-time op system) t)
                    file (probe-file file))
           (setf (asdf::component-operation-time op system) (file-write-date file))
           (push name settled)))))
    (nreverse settled)))

(defun run-xforms-tests ()
  "Run every XForms suite; (values pass fail [skip]), skip the cells this
   host lacks a facility for (REPORT, SKIP-CHECK). The gate's suite \"xforms\"
   (tools/verify-everything.lisp) calls this and nothing else of XForms.
   The suites run watched (CALL-WATCHING-RELOADS, the engine harness's
   since internal record of 2026-11-27, which RUN-ALL runs every label inside too), and XR1 is
   red when the run loaded again a system it had loaded before it began
   (internal record of 2026-11-27)."
  (reset-counts)
  ;; before the watch: a stale define time left by a cold load would read
  ;; the .asd again mid-run and reload the engine (SETTLE-DEFINE-TIMES)
  (settle-define-times)
  (format t "~%========================================~%")
  (format t "  XForms (xforms/)~%")
  (format t "========================================~%")
  (let ((reloaded (call-watching-reloads #'%run-xforms-suites)))
    ;; internal record of 2026-11-27 (decision of 2026-11-27): a reload mid-run puts the reloaded files'
    ;; code back over whatever the run redefined, as XF Q5's runner load
    ;; did in internal record of 2026-11-26's and internal record of 2026-11-26's images
    (format t "~%--- XR1: the run reloaded no system it had loaded ---~%")
    (check "XR1 the run loaded no system it had loaded before it began" nil reloaded :test #'equal))
  (format t "~%========================================~%")
  (report))

(defun %run-xforms-suites ()
  "Every XForms suite, in order: RUN-XFORMS-TESTS's body, which counts them,
   watches them for reloads (internal record of 2026-11-27) and reports. Call that, not this."
  (test-xquery-reader-xl1-separation)
  ;; XF Q2 / Q3, moved from test/xqueryx-tests.lisp with every cell (XL2)
  (test-xquery-reader-xf2-xpath10-idioms)
  (test-xquery-reader-xf3-xqueryx)
  (test-xquery-reader-xl2-provider-door)
  ;; XF Q5: the model-level catalogue and its runner stub (XL3)
  (test-xquery-reader-xf5-model-catalogue)
  (test-xquery-reader-xl3-catalogue-fidelity)
  ;; Q4's first slice: the compiler passes (XL4)
  (test-xquery-reader-xl4-compiler-passes)
  ;; Q4 continued (XC): the controls (X4a)
  (test-xquery-reader-x4a-controls)
  ;; the containers (X4b)
  (test-xquery-reader-x4b-containers)
  ;; actions and events (X4c)
  (test-xquery-reader-x4c-actions)
  ;; the compiled form's hashes (X4d)
  (test-xquery-reader-x4d-hashes)
  ;; the seams the lens and presentation-hints decisions go into (XD1)
  (test-xquery-reader-xd1-seams)
  ;; the lens, declared by the author's xfc:lens on a bind (XE1)
  (test-xquery-reader-xe1-lens)
  ;; the three layers: hints in declared effects, the substrate seam (XE2)
  (test-xquery-reader-xe2-layers)
  ;; the design note records both decisions (XE3)
  (test-xquery-reader-xe3-note)
  ;; the in-process FormModel over xml-text instances (XF1)
  (test-xquery-reader-xf1-form-model)
  ;; the scene target's generic scene and canonical frames (XSC1, internal record of 2026-11-14)
  (test-xquery-reader-xsc1-scene-frames)
  ;; SVG-hosted forms: the XE2 split and the authored scene (XSC2, internal record of 2026-11-14)
  (test-xquery-reader-xsc2-scene-host)
  ;; scene substrates that extend (XSC3, internal record of 2026-11-14)
  (test-xquery-reader-xsc3-substrate-extends)
  ;; gesture endings as events from a player (XSC4, internal record of 2026-11-14)
  (test-xquery-reader-xsc4-gesture-endings)
  ;; the scene's style element: its CSS subset and restyling (XSC5, internal record of 2026-11-15)
  (test-xquery-reader-xsc5-scene-style)
  ;; the headless scene player and a session (XSC6, internal record of 2026-11-15 H7)
  (test-xquery-reader-xsc6-scene-player)
  ;; X3D's pointing-device sensors in the scene (XSC7, internal record of 2026-11-26)
  (test-xquery-reader-xsc7-scene-sensors)
  ;; the Q5 catalogue on the FormModel, as a ratchet (XF2)
  (test-xquery-reader-xf2-catalogue-gate)
  ;; the change feed as an event stream (XF3)
  (test-xquery-reader-xf3-change-feed)
  ;; the actions' edits through the layer XQuery Update stands on, the batch
  ;; from their change records (XF8, internal record of 2026-12-03)
  (test-xquery-reader-xf8-change-records)
  ;; one delete of several nodes, setvalue to nothing, an insert's IDs (XF9,
  ;; internal record of 2026-12-03)
  (test-xquery-reader-xf9-mutation-defects)
  ;; setvalue on a text node, text nodes inserted together, id() by the
  ;; schema (XF10, internal record of 2026-12-04)
  (test-xquery-reader-xf10-leftover-defects)
  ;; a form over a live document, told by the change log (XF11, internal record of 2026-12-04)
  (test-xquery-reader-xf11-change-log)
  ;; the order of an insert's clones (XF12, internal record of 2026-12-04)
  (test-xquery-reader-xf12-insert-order)
  ;; an insert's origins as they stood (XF13, internal record of 2026-12-04)
  (test-xquery-reader-xf13-insert-origin-and-root)
  ;; an insert beside an instance's root element (XF14, internal record of 2026-12-04)
  (test-xquery-reader-xf14-root-comment-insert)
  ;; an insert beside an instance's root element, told by the change log
  ;; (XF15, internal record of 2026-12-05)
  (test-xquery-reader-xf15-root-sibling-change-set)
  ;; the feed a view of the edit set it writes in (XF16, internal record of 2026-12-06)
  (test-xquery-reader-xf16-feed-edit-sets)
  ;; a change inside an element is a change to it, the per-node calculate
  ;; order, and the recalculation differential against the Lean model's
  ;; answers, standing (XF17, internal record of 2026-12-15)
  (test-xquery-reader-xf17-recalculation-repairs)
  ;; a filter expression's predicates are read: (p)[q] records q's reads
  ;; (XF17, internal record of 2026-12-15)
  (test-xquery-reader-xf17-filter-reads)
  ;; the repeat index when rows appear or leave without an insert: XForms
  ;; 2.0's rule at refresh (XF18)
  (test-xquery-reader-xf18-repeat-index-refresh)
  ;; the design note records the IB oracle's Q1 and its rules (QJ1)
  (test-xquery-reader-qj1-ib-oracle)
  ;; the design note compares decision of 2026-11-18's two options (QJ2)
  (test-xquery-reader-qj2-decision-3)
  ;; the design note records decision of 2026-11-18 as decided (QJ3)
  (test-xquery-reader-qj3-decision-3-decided)
  ;; the separation guard and nested worktrees (XI1, issue #13)
  (test-xquery-reader-xi1-nested-worktrees)
  ;; the AppKit .xib emitter's first slice (XI2, issue #17)
  (test-xquery-reader-xi2-appkit-emitter)
  ;; pending as distinct from invalid, the schema consulted (afl-fp P5)
  (test-xquery-reader-fp-xforms)
  ;; the compiler targets carry pending as distinct from invalid (intel-fe E1)
  (test-xquery-reader-fe1-compiler-targets)
  ;; orientation in the UI: the completion set and the recovery as each
  ;; control's hint, the value as written (intel-fe E2)
  (test-xquery-reader-fe2-orientation)
  ;; the three uses end to end: live editing, a multi-page draft, a
  ;; fragment checked "valid so far" (intel-fe E3)
  (test-xquery-reader-fe3-three-uses)
  ;; the SwiftUI emitter: every control, bound live to the controller
  ;; protocol, built by this host's Swift toolchain (intel-xsw X1)
  (test-xquery-reader-xsw1-swiftui-emitter)
  ;; the HTML emitter: every control as HTML5 with the feed client,
  ;; accessible, read by the engine's HTML5 parser, live (intel-xsw X2)
  (test-xquery-reader-xsw2-html-emitter)
  ;; one conformance table, every control x every target, generated into
  ;; the design note and held to its floor (intel-xsw X3)
  (test-xquery-reader-xsw3-conformance-table)
  ;; the UIKit storyboard emitter: its bindings, what it leaves out, a
  ;; document ibtool compiles (XUK1)
  (test-xquery-reader-xuk1-uikit-emitter)
  ;; a switch as navigation: cases as scenes, the back trigger as the back
  ;; button, an input's Return as its DOMActivate (XUK2)
  (test-xquery-reader-xuk2-uikit-navigation)
  ;; the pre-flight layout estimate, the compact row style, and paging as
  ;; the declared remedy for a form that would not fit (XPL1)
  (test-xquery-reader-xpl1-preflight-layout)
  ;; the Jetpack Compose emitter: the UIKit emitter's constructs on Android,
  ;; the feed contract its runtime decodes (internal record of 2026-10-26 C2)
  (test-xquery-reader-xco1-compose-emitter)
  ;; a host-facility cell is a named skip, never an absence (intel-gh H1)
  (test-xquery-reader-gh1-host-population)
  ;; the FormModel's expression profile: XPath 3.1 by default, XPath 1.0
  ;; compatibility named (internal record of 2026-10-27 S1)
  (test-xquery-reader-xf6-expression-profile)
  ;; XPath 4.0 when the host asks, the port's language_version (internal record of 2026-11-17)
  (test-xquery-reader-xf6-xpath-40-profile)
  ;; a repeated unreadable text refused with its code (internal record of 2026-11-17)
  (test-xquery-reader-xf6-unreadable-memo)
  ;; …and the compiler reads its form under that generation (internal record of 2026-11-17)
  (test-xquery-reader-xf6-compile-generation)
  ;; a failed computed expression: XForms 2.0's stand-in under XPath 3.1,
  ;; XForms 1.1's exception under XPath 1.0 compatibility (internal record of 2026-10-28)
  (test-xquery-reader-xf7-failure-policy))
