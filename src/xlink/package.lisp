;;;; package.lisp — W3C XLink 1.1 element-type classification and
;;;; constraint checking.
;;;;
;;;; Implements W3C XML Linking Language (XLink) Version 1.1,
;;;; Recommendation 6 May 2010 — tracked at specs/xlink-rec11.xml
;;;; (xlink-11-acquisition-2026-09), its normative constraint
;;;; catalogue extracted to src/xlink/rules.xml
;;;; (xlink-11-rules-extraction-2026-09, tools/xlink-rules.xsl).
;;;;
;;;; XLink defines an ATTRIBUTE vocabulary applied to arbitrary
;;;; host-language elements, not its own elements — there is no
;;;; <xlink:something> to parse, only xlink:type/href/role/arcrole/
;;;; title/show/actuate/label/from/to attributes on elements the HOST
;;;; language names. So this system is a read-only classifier over
;;;; the navigator protocol (nav:, like src/xpointer/), not a mutating
;;;; resolver (unlike src/xinclude/, which splices fxml.dom trees) —
;;;; there is nothing here to splice.
;;;;
;;;; SCOPE, stated once rather than per function. XLink 1.1 §3.3.2
;;;; Simple Conformance permits an application to ignore every link that
;;;; is not simple-type; this system classifies every type and checks
;;;; the static constraints a document's OWN markup can answer (see
;;;; src/xlink/xlink.lisp's header), and since internal record of 2026-10-30 also: makes an
;;;; href absolute by the method of XML Base (XLink 1.1 §5.4), computes
;;;; the traversals a link's arcs define (XLink 1.1 §5.1.3, XLink 1.1
;;;; §2.3), and — only when the host trusts it to — loads linkbases
;;;; (XLink 1.1 §5.1.5), which is where
;;;; spec:xlink-11#require-xls-xml (a linkbase must be XML) becomes
;;;; checkable. It PRESENTS nothing: show and actuate are reported, never
;;;; acted on.

(defpackage #:cl-xml-vocabularies/xlink
  (:use #:cl)
  (:local-nicknames
   (#:dom #:cl-xml-vocabularies/dom)
   (#:fn-ns #:|com.afluentlife.fn|)         ; internal record of 2026-11-19: fn-ns:|resolve-uri|
   (#:xn  #:cl-xml-vocabularies/xml-names))
  (:export
   #:+xlink-namespace-uri+
   #:xlink-attribute
   #:xlink-type
   #:xlink-element-type
   #:xlink-href
   #:xlink-href-absolute
   #:xlink-href-warning
   #:xlink-href-warning-node
   #:xlink-href-warning-href
   #:xlink-href-warning-problem
   #:xlink-role
   #:xlink-arcrole
   #:xlink-title-attribute
   #:xlink-show
   #:xlink-actuate
   #:xlink-label
   #:xlink-from
   #:xlink-to
   #:xlink-significant-child-types
   #:xlink-violation
   #:xlink-violation-p
   #:xlink-violation-constraint
   #:xlink-violation-node
   #:xlink-violation-message
   #:check-type-value
   #:check-show-value
   #:check-actuate-value
   #:check-locator-atts
   #:check-arc-duplicates
   #:check-fromto-values
   #:+xlink-attribute-names+
   #:check-xlink-attributes
   #:check-placement
   #:check-semantic-identifiers
   #:xlink-violations
   #:xlink-violations-in-tree
   ;; §5.1.3 / §2.3 — the traversal model (internal record of 2026-10-30 S3)
   #:xlink-traversal
   #:xlink-traversal-p
   #:xlink-traversal-start
   #:xlink-traversal-end
   #:xlink-traversal-arc
   #:xlink-traversal-start-locality
   #:xlink-traversal-end-locality
   #:xlink-traversal-direction
   #:xlink-traversal-arcrole
   #:xlink-traversal-title
   #:xlink-traversal-show
   #:xlink-traversal-actuate
   #:extended-link-arcs
   #:simple-link-arcs
   #:link-traversals
   ;; §5.1.5 — linkbases (internal record of 2026-10-30 S4)
   #:+linkbase-arcrole+
   #:linkbase-traversal-p
   #:traversal-effective-show
   #:traversal-effective-actuate
   #:*linkbase-trust*
   #:*linkbase-loader*
   #:*suspend-linkbase-traversal*
   #:linkbase-load
   #:linkbase-load-p
   #:linkbase-load-traversal
   #:linkbase-load-uri
   #:linkbase-load-depth
   #:linkbase-load-status
   #:linkbase-load-document
   #:linkbase-load-links
   #:load-linkbases))
