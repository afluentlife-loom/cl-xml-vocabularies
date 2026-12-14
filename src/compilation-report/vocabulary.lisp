;;;; vocabulary.lisp — the compilation report's namespace (internal record of 2026-12-11, decision of 2026-12-11)
;;;;
;;;; URI: urn:cl-xml-vocabularies:compilation-report
;;;; Conventional prefix: compilation-report
;;;;
;;;; As every namespace the engine meets, a package REGISTERED for its URI
;;;; (CL-XML-XMLNS, CLAUDE.md's naming convention), beside the registers' own
;;;; urn:cl-xml-vocabularies:* namespaces. Its names are the report grammar's
;;;; (compilation-report.rnc, beside this file): its elements, then its
;;;; attributes.

(cl-xml-xmlns:define-xml-vocabulary compilation-report
  :full-name "com.afluentlife.compilation-report"
  :uri "urn:cl-xml-vocabularies:compilation-report"
  :exports (;; elements
            "compilation-report" "aspect" "package" "static-error" "component"
            "rule" "template" "function" "global" "reads"
            ;; attributes
            "version" "engine" "name" "spec" "anchor" "section" "module" "status"
            "package-version" "explicit" "code" "line" "message" "kind" "arity"
            "visibility" "declared" "source" "mode" "match" "ordinal" "asked"
            "posture" "sweep" "category"))
