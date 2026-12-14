;;;; package.lisp — XInclude 1.0 resolver.
;;;;
;;;; Implements W3C XML Inclusions (XInclude) Version 1.0 (Second
;;;; Edition), Recommendation 15 November 2006 — the include mechanism
;;;; for XML/XHTML composition. Tracked at specs/xinclude-rec10.xml.
;;;;
;;;; THIS SAID "XInclude 1.1 (Rec 2006)" until 2026-08-30, which is two
;;;; errors in five words: XInclude 1.1 is a W3C Working Group NOTE of
;;;; 21 July 2016 and explicitly non-normative, and the 2006
;;;; Recommendation is 1.0 Second Edition. Nothing here implements 1.1 —
;;;; not set-xml-id, not attribute copying, not the further `parse`
;;;; values — so the version was wrong as a description of the code as
;;;; well as of the document. Caught by acquiring the specification: the
;;;; claim was unfalsifiable for as long as the document was absent.
;;;;
;;;; Since 2026-10-01 it implements TWO things the 1.1 Note adds, and
;;;; only those: `fragid' (XInclude 1.1 §3.1.1 — an XPointer for XML, the media type's
;;;; fragment identifier for text: RFC 5147 for text/plain, others through
;;;; CL-XML-VOCABULARIES/FN:TEXT-FRAGMENT), and `parse' as a media type
;;;; (text/* is text, an XML type is XML, anything else is refused). Still
;;;; not set-xml-id, not attribute copying. And an href whose scheme has a
;;;; URI-scheme handler (rev:, the archive parts) is retrieved through it.
;;;;
;;;; Each <xi:include> in a document specifies
;;;;
;;;;   href      — URI of the source document (relative to base URI)
;;;;   parse     — 'xml' (default) | 'text' | a text/* or XML media type
;;;;   xpointer  — fragment identifier within the source document
;;;;   fragid    — the same for any parse: XPointer, or the media type's
;;;;   accept    — Accept header hint for HTTP resolution (ignored)
;;;;   accept-language — likewise (ignored)
;;;;
;;;; Plus optional <xi:fallback> child for graceful degradation when
;;;; the referenced resource can't be resolved.
;;;;
;;;; Pipeline: the result is a NEW document, a copy of the source with
;;;; each xi:include replaced by either the resolved content, or by
;;;; xi:fallback's content if resolution fails (resource missing, no
;;;; fallback → error). The source is untouched.
;;;;
;;;; Tree representation: the ENGINE's own (internal record of 2026-11-25, decision of 2026-11-25). A
;;;; resource is read by the scaffold reader, read back through the
;;;; navigator, and the result built by a piece builder, so the core sees
;;;; the nodes the evaluator does. It was FXML's DOM, read and mutated in
;;;; place, from 6e95a4e until then. core.lisp is the engine core, each
;;;; step a generic a policy can replace; resolver.lisp the XInclude 1.0
;;;; facade over it; htmx-rewrite.lisp another policy.
;;;;
;;;; XPointer resolution delegates to cl-xml-vocabularies/xpointer,
;;;; which implements Framework + element() + xmlns() + xpointer()
;;;; schemes with host-language ID recognition (XHTML's @id by default).

(defpackage #:cl-xml-vocabularies/xinclude
  (:use #:cl)
  (:local-nicknames
   ;; The engine's navigator and piece builder: the ONE tree this system
   ;; reads and builds since internal record of 2026-11-25. FDOM (fxml.dom), the mutable tree
   ;; it spliced before, is gone, and with it the two-faced-DOM hazard
   ;; of naming both.
   (#:dom      #:cl-xml-vocabularies/dom)
   (#:xpointer #:cl-xml-vocabularies/xpointer)
   (#:host     #:cl-xml-vocabularies/host))
  (:export
   ;; ── the facade: XInclude 1.0 (Second Edition), eager
   #:resolve
   #:resolve-file
   #:parse-document
   #:serialize-to-string
   #:serialize-to-file
   #:xinclude-error
   #:xinclude-unresolved
   #:xinclude-loop
   #:xinclude-loop-location
   #:xinclude-loop-pointer
   #:xinclude-resource-error
   #:*include-loop-limit*
   #:+xinclude-namespace-uri+
   ;; ── the core (core.lisp): each step a generic a policy can replace
   #:xinclude-processor
   #:processor-documents
   #:fixup-base-p
   #:fixup-language-p
   #:include-request
   #:include-node
   #:include-href
   #:include-parse
   #:include-kind
   #:include-pointer
   #:include-encoding
   #:include-base
   #:include-chain
   #:include-content-base
   #:include-location
   #:include-element-p
   #:read-include
   #:include-wanted-p
   #:check-inclusion-loop
   #:acquire
   #:retain-document
   #:select-included
   #:fixup-attributes
   #:emit-included
   #:fall-back
   #:process-include
   #:copy-into
   #:process-document
   ;; F&O 4.0's xinclude option (fn-option.lisp): a facade over the core
   ;; whose acquisition asks the calling code's trust (internal record of 2026-11-26)
   #:fn-option-processor
   #:expand-for-fn-option
   ;; the lazy assembly (lazy.lisp, internal record of 2026-11-26): a policy over the core
   #:lazy-assembly
   #:make-lazy-assembly
   #:assembly-skeleton
   #:assembly-base
   #:assembly-parts
   #:assembly-budget
   #:assembly-resident
   #:assembly-peak
   #:assembly-counts
   #:assembly-log
   #:assembly-part-index
   #:lazy-part
   #:part-index
   #:part-include
   #:part-document
   #:part-charge
   #:part-pins
   #:reach
   #:with-part
   #:evict
   #:assembly-id
   #:assembly-xpointer
   ;; which includes an edit touched (live.lisp, internal record of 2026-12-04)
   #:include-address
   #:include-addresses
   #:watched-include
   #:watch-address
   ;; what an include with no pointer includes (internal record of 2026-12-06)
   #:top-level-items
   #:rewatch
   #:watched-href
   #:watched-pointer
   #:watched-nodes
   #:change-effect
   #:include-touched-p
   #:edit-places
   ;; htmx rewrite (async-load mode): a policy over the core
   #:htmx-stub-processor
   #:rewrite-to-htmx
   #:rewrite-to-htmx-file
   #:*fragment-endpoint-path*
   #:*htmx-stub-class*
   #:*default-stub-content*
   #:*htmx-trigger*
   #:*htmx-update-event*
   #:url-encode))
