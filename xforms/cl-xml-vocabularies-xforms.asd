;;;; xforms/cl-xml-vocabularies-xforms.asd — XForms, in this repository but
;;;; not of the engine (David, 2026-10-15: "while we use the umbrella
;;;; xml-vocabularies I think we can keep xforms in the same repository but we
;;;; should bear in mind that we may wish to separate it later so xforms/").
;;;;
;;;; Found by ASDF the way every system here is: each play worktree, gate and
;;;; tool script pins CL_SOURCE_REGISTRY="$TREE//:", a RECURSIVE tree, and
;;;; Quicklisp's local-projects indexes nested .asd files — so no path to this
;;;; file is written anywhere.
;;;;
;;;; THE SEPARATION RULE (xforms/README.md; guarded by
;;;; xforms/test/separation.lisp, which the gate's ONE xforms suite runs):
;;;; the engine depends on nothing here, every component of these systems
;;;; lives under xforms/, and the gate reaches xforms through one entry.

(asdf:defsystem #:cl-xml-vocabularies-xforms
  :description "XForms on cl-xml-vocabularies: the XForms compiler's extension functions (xfc:)."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :depends-on (#:cl-xml-vocabularies/xquery
               ;; the compiler's stylesheets run on the engine's XSLT
               (:require #:cl-xml-vocabularies/xslt)
               ;; the FormModel's digest() and hmac() (XForms 1.1 §7.8.3,
               ;; §7.8.4) and its patterns
               #:ironclad #:cl-ppcre)
  :components ((:module "src"
                :serial t
                :components
                ((:file "package")
                 ;; xfc:xqueryx — registers the :XFC declared-function
                 ;; provider when it loads (moved from src/xquery, XL2)
                 (:file "xqueryx-function")
                 ;; the compiler's stylesheets (xsl/) run on this engine (Q4, XL4)
                 (:file "compiler")
                 ;; the in-process FormModel over xml-text instances (XF1):
                 ;; its state and model processing, its function library,
                 ;; its events, its actions and write surface
                 (:file "form-model")
                 (:file "form-functions")
                 (:file "form-events")
                 ;; an insert's clones and their xsd:ID values (internal record of 2026-12-03)
                 (:file "form-ids")
                 (:file "form-actions")
                 ;; its change feed as an event stream (XF3)
                 (:file "form-feed")
                 ;; the per-control state every compiler target reads,
                 ;; pending as distinct from invalid (intel-fe E1)
                 (:file "form-targets")
                 ;; the scene target: stable item ids, the generic scene,
                 ;; its canonical frames (internal record of 2026-11-14); the style element's
                 ;; CSS subset and its cascade (internal record of 2026-11-15)
                 (:file "scene-style")
                 (:file "form-scene")
                 (:file "scene-slice")
                 ;; the headless scene player and a session (internal record of 2026-11-15 H7)
                 (:file "scene-player")
                 ;; X3D's pointing-device sensors in the headless player
                 ;; (internal record of 2026-11-26; ISO/IEC 19775-1:2023 clause 20)
                 (:file "scene-sensors")
                 ;; every control x every target, generated from the
                 ;; emitters' own reports (intel-xsw X3)
                 (:file "conformance")
                 ;; the pre-flight layout estimate and the pager: a form
                 ;; that will not fit its device is caught before it reaches
                 ;; one (emit/preflight.xsl, emit/pager.xsl, data/layout-metrics.xml)
                 (:file "layout")))))

(asdf:defsystem #:cl-xml-vocabularies-xforms/test
  :description "The XForms suites: the separation guard and the XForms pins, run as the gate's one xforms suite."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :depends-on ((:require #:cl-xml-vocabularies-xforms)
               ;; the harness (CHECK, REPORT) and the reader helpers the
               ;; pins share with test/xqueryx-tests.lisp
               (:require #:cl-xml-vocabularies/test)
               ;; the separation guard's instruments: the code DOM for names,
               ;; tools/source-map.lisp (sm:, over SPARQL) for components
               (:require #:cl-xml-vocabularies/code-dom)
               (:require #:cl-xml-vocabularies/sparql)
               ;; the compiled-form IR's and the catalogue's grammars
               #:cl-xml-vocabularies/relaxng
               ;; the IB oracle's emitter-rules.sch over every emitted .xib (XI2)
               (:require #:cl-xml-vocabularies/schematron)
               ;; the engine's HTML5 parser, the HTML emitter's round trip (intel-xsw X2)
               (:require #:cl-xml-vocabularies/dom-html5)
               ;; programs found on PATH in Lisp, not by which(1) (FE1; internal record of 2026-12-15)
               (:require #:cl-xml-vocabularies/harness-os)
               #:cl-ppcre
               ;; not named by these suites: cl-xml-vocabularies/test needs
               ;; it, and a dist's client, which that (:require ...) keeps
               ;; from walking there, installs only what it meets (the trunk
               ;; rule, cl-xml-vocabularies.asd)
               #:cxml-stp)
  :components ((:module "test"
                :serial t
                :components
                ((:file "package")
                 (:file "separation")
                 ;; XF Q2 / Q3, moved from test/xqueryx-tests.lisp (XL2)
                 (:file "xf2-xpath10-idioms")
                 (:file "xf3-xqueryx")
                 (:file "provider-door")
                 ;; XF Q5: the catalogue and the runner stub (XL3)
                 (:file "xf5-model-catalogue")
                 ;; Q4's first slice: the compiler passes (XL4)
                 (:file "xl4-compiler")
                 ;; Q4 continued (XC): the controls (X4a)
                 (:file "x4a-controls")
                 ;; the containers (X4b)
                 (:file "x4b-containers")
                 ;; actions and events (X4c)
                 (:file "x4c-actions")
                 ;; the compiled form's hashes (X4d)
                 (:file "x4d-hashes")
                 ;; the lens and presentation-hints seams (XD1)
                 (:file "xd1-seams")
                 ;; the lens, declared (XE1)
                 (:file "xe1-lens")
                 ;; the three layers and the substrate seam (XE2)
                 (:file "xe2-layers")
                 ;; the design note records both decisions (XE3)
                 (:file "xe3-note")
                 ;; the in-process FormModel over xml-text instances (XF1)
                 (:file "xf1-form-model")
                 ;; the scene target's frames (XSC1, internal record of 2026-11-14)
                 (:file "xsc1-scene-frames")
                 ;; SVG-hosted forms, split and rendered (XSC2, internal record of 2026-11-14)
                 (:file "xsc2-scene-host")
                 ;; scene substrates that extend (XSC3, internal record of 2026-11-14)
                 (:file "xsc3-substrate-extends")
                 ;; gesture endings as events (XSC4, internal record of 2026-11-14)
                 (:file "xsc4-gesture-endings")
                 ;; the scene's style element (XSC5, internal record of 2026-11-15)
                 (:file "xsc5-scene-style")
                 ;; the headless scene player (XSC6, internal record of 2026-11-15 H7)
                 (:file "xsc6-scene-player")
                 ;; X3D's pointing-device sensors (XSC7, internal record of 2026-11-26)
                 (:file "xsc7-scene-sensors")
                 ;; the Q5 catalogue on the FormModel, as a ratchet (XF2)
                 (:file "xf2-catalogue-gate")
                 ;; the change feed as an event stream (XF3)
                 (:file "xf3-change-feed")
                 ;; the actions' edits and their change records (XF8, internal record of 2026-12-03)
                 (:file "xf8-change-records")
                 ;; what the actions leave in the instance data (XF9, internal record of 2026-12-03)
                 (:file "xf9-mutation-defects")
                 ;; what internal record of 2026-12-03 found and left (XF10, internal record of 2026-12-04)
                 (:file "xf10-leftover-defects")
                 ;; a form over a live document, told by the change log (internal record of 2026-12-04)
                 (:file "xf11-change-log")
                 ;; the order of an insert's clones (XF12, internal record of 2026-12-04)
                 (:file "xf12-insert-order")
                 ;; an insert's origins as they stood (XF13, internal record of 2026-12-04)
                 (:file "xf13-insert-origin-and-root")
                 ;; an insert beside an instance's root element (XF14, internal record of 2026-12-04)
                 (:file "xf14-root-comment-insert")
                 ;; an insert beside an instance's root element, told by the
                 ;; change log (XF15, internal record of 2026-12-05)
                 (:file "xf15-root-sibling-change-set")
                 ;; the feed a view of the edit set it writes in (XF16, internal record of 2026-12-06)
                 (:file "xf16-feed-edit-sets")
                 ;; a change inside an element is a change to it; the per-node
                 ;; calculate order; the recalculation differential (XF17, internal record of 2026-12-15)
                 (:file "xf17-recalculation-repairs")
                 ;; the repeat index when rows appear or leave without an
                 ;; insert: XForms 2.0's rule at refresh (XF18)
                 (:file "xf18-repeat-index-refresh")
                 ;; the design note records the IB oracle's Q1 (QJ1)
                 (:file "qj1-ib-oracle")
                 ;; the design note compares decision of 2026-11-18's options (QJ2)
                 (:file "qj2-decision-3")
                 ;; the design note records decision of 2026-11-18 as decided (QJ3)
                 (:file "qj3-decision-3-decided")
                 ;; the separation guard and nested worktrees (XI1, issue #13)
                 (:file "xi1-nested-worktrees")
                 ;; the AppKit .xib emitter's first slice (XI2, issue #17)
                 (:file "xi2-appkit-emitter")
                 ;; pending as distinct from invalid, the schema consulted (afl-fp P5)
                 (:file "xp5-partial-validity")
                 ;; the compiler targets carry pending (intel-fe E1)
                 (:file "fe1-compiler-targets")
                 ;; orientation in the UI: hints and values as written (intel-fe E2)
                 (:file "fe2-orientation")
                 ;; the three uses end to end (intel-fe E3)
                 (:file "fe3-three-uses")
                 ;; the SwiftUI emitter: every control, live (intel-xsw X1)
                 (:file "xsw1-swiftui-emitter")
                 ;; the HTML emitter: every control, HTML5, live (intel-xsw X2)
                 (:file "xsw2-html-emitter")
                 ;; the conformance table, every control x every target (intel-xsw X3)
                 (:file "xsw3-conformance-table")
                 ;; the UIKit storyboard emitter, for selvedge-remote (XUK1)
                 (:file "xuk1-uikit-emitter")
                 (:file "xpl1-preflight-layout")
                 ;; the Jetpack Compose emitter, Android (internal record of 2026-10-26 C2)
                 (:file "xco1-compose-emitter")
                 ;; a host-facility cell is a named skip, never an absence (intel-gh H1)
                 (:file "gh1-host-population")
                 ;; the FormModel's expression profile, 3.1 by default (internal record of 2026-10-27)
                 (:file "xf6-expression-profile")
                 ;; a failed computed expression, the profile's failure policy (internal record of 2026-10-28)
                 (:file "xf7-failure-policy")
                 (:file "run")))))
