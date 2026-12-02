;;;; abstraction-ledger.sexp — status history of tracked abstractions.
;;;;
;;;; Append-only. One plist per status EVENT (introduced / promoted /
;;;; site-gained / established / demoted). The point is to track an
;;;; abstraction's status AS IT GAINS EXPERIENCE: a macro promoted ahead
;;;; of its leverage threshold is provisional and must earn its keep;
;;;; this log is where "did it?" is answered over time. Live site count
;;;; is derived (grep); this records the JUDGMENTS the live count can't.
;;;;
;;;; Read by aledger:report / aledger:history; appended by aledger:record.
;;;; git tracks this file's own evolution, so the history-of-the-history
;;;; is free. One top-level plist per line-group; fields:
;;;;   :name :kind :date :event :sites :status :note
;;;;   :event   one of introduced promoted site-gained established demoted
;;;;   :status  one of provisional established at-risk retired
;;;;   :sites   call-site count observed at the event

(:name "with-issue-collector" :kind macro :date "2026-07-09"
 :event promoted :sites 1 :status provisional
 :note "Promoted from an inlined harvest (fg:file-topic) ahead of the 2-site leverage threshold, at the user's call. The FUNCTION call-with-issue-collector is the real primitive; this macro is sugar, so 1 site is under-threshold. Tracked to keep the early promotion honest: gain a 2nd site (an engine validator that currently fails fast — schema validation, XPTY arg-checks) or inline it back.")

(:name "with-issue-collector" :kind macro :date "2026-07-09"
 :event established :sites 2 :status established
 :note "Gained its 2nd site: xsd:collect-type-violations — the fail-slow form of validate-against-type, which returned on the FIRST violated facet and masked the rest; the harvest form reports every facet a value violates. Relocated from the code-tools into its own zero-dep system cl-xml-vocabularies/issues so the engine (XSD) can depend on it. Over the leverage threshold now — established.")
