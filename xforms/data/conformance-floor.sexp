;;;; xforms/data/conformance-floor.sexp — each conformance-table cell's
;;;; floor (intel-xsw X3, 2026-10-22): (KIND (:APPKIT STATUS) (:SWIFTUI
;;;; STATUS) (:HTML STATUS)), STATUS emitted, limited or not-emitted, as
;;;; measured when the table was first generated
;;;; (xforms/src/conformance.lisp). The xforms suite XSW3 holds every cell
;;;; to its floor: a cell below it is red (a control lost), a cell above it
;;;; is red until the floor is raised here in the same commit (the ratchet's
;;;; stale booking). A floor is only ever raised.
(("input"    (:appkit "emitted")     (:swiftui "emitted") (:html "emitted"))
 ("secret"   (:appkit "not-emitted") (:swiftui "emitted") (:html "emitted"))
 ("textarea" (:appkit "not-emitted") (:swiftui "limited") (:html "emitted"))
 ("output"   (:appkit "emitted")     (:swiftui "emitted") (:html "emitted"))
 ("range"    (:appkit "not-emitted") (:swiftui "emitted") (:html "emitted"))
 ("select1"  (:appkit "limited")     (:swiftui "emitted") (:html "emitted"))
 ("select"   (:appkit "not-emitted") (:swiftui "emitted") (:html "emitted"))
 ("upload"   (:appkit "not-emitted") (:swiftui "limited") (:html "limited"))
 ("trigger"  (:appkit "not-emitted") (:swiftui "emitted") (:html "emitted"))
 ("submit"   (:appkit "limited")     (:swiftui "emitted") (:html "emitted"))
 ("group"    (:appkit "limited")     (:swiftui "emitted") (:html "emitted"))
 ("repeat"   (:appkit "emitted")     (:swiftui "emitted") (:html "emitted"))
 ("switch"   (:appkit "not-emitted") (:swiftui "emitted") (:html "emitted")))
