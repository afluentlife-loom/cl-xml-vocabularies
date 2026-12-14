;;;; tools/layered-view-shapes.sexp — the WRITTEN half of the layered view
;;;; (tools/layered-view.lisp; META-REVIEW-PHASE1.md §3 (W)): per
;;;; instrument, the question shape it answers (:use), what it is not for
;;;; (:not), how to load it (:load) and one example call (:call). Everything
;;;; else on a page is generated: the file's header and USAGE block, the
;;;; packages and nicknames it defines, a registry where it has one, and its
;;;; load state in a fresh image with the server's preload. :shapes are the
;;;; index's question keys (*SHAPE-TITLES*). :file NIL: the instrument lives
;;;; outside this tree (clgrep and the structure editors are ai-interact-mcp's
;;;; own). :counts (FILE FUNCTION) names the function whose DOCSTRING states
;;;; the unit the instrument's answer counts, in a paragraph beginning
;;;; "Unit:" (internal record of 2026-11-10; decision of 2026-11-10): the page quotes it, never this table.
;;;; A FILE "aim:PATH" is PATH in ai-interact-mcp's source.

((:name "clgrep" :file nil :package "AI-INTERACT-MCP/CL-MCP/UTILS/CLGREP" :prefix nil
  :surface "the lisp-search MCP tool"
  :shapes (:where-used)
  :use "Where is this token, string or name used: code, strings, comments, docstrings? Each hit comes with its enclosing top-level form's type, name and signature; in the image (ai-interact-mcp/cl-mcp/utils/clgrep:semantic-grep DIR REGEX :include-form nil)."
  :not "Call structure (code-graph) or dispatch (type-graph): it matches text, it does not resolve calls."
  :load "Nothing: built into the ai-interact-mcp server."
  :call "lisp-search with pattern \"record-parsed-element-name\" and path \"src/\""
  :counts ("aim:src/cl-mcp/utils/clgrep.lisp" "SEMANTIC-GREP"))
 (:name "code-graph" :file "tools/code-graph.lisp" :package "CODE-GRAPH" :prefix "cg"
  :shapes (:callers)
  :use "Who calls F; what breaks if F changes (callers, impact, reaches)? Run (cg:impact \"FN\") before any risky refactor."
  :not "Strings and comments (clgrep). A FUNCALL of a looked-up function is seen only when its registry is declared (cg:*registries*; a run-time hook through what src/ binds it to, cg:hook-bindings; cg:undeclared-dispatch-sites lists the rest), and a reach takes every branch, run or not. A tools/ file's functions are nodes only when cg:*extra-project-packages* names its package around (cg:build); a constant-name FIND-SYMBOL call into one is then a dispatch edge, in cg:callers' second value."
  :load "(asdf:load-system \"cl-xml-vocabularies/code-tools\") then (cg:build) after loading the code to analyse."
  :load-form "(asdf:load-system \"cl-xml-vocabularies/code-tools\")"
  :call "(cg:impact \"FN\")"
  :counts ("tools/code-graph.lisp" "CALLERS"))
 (:name "type-graph" :file "tools/type-graph.lisp" :package "TYPE-GRAPH" :prefix "tgraph"
  :shapes (:dispatch)
  :use "What types are there, what dispatches on type T: methods and generic functions specialised on a class (the CLOS MOP)?"
  :not "Call edges (code-graph); classes that are not loaded. Its prefix is tgraph:, not tg: (trivial-garbage)."
  :load "(asdf:load-system \"cl-xml-vocabularies/code-tools\") then (tgraph:build) with the classes loaded."
  :load-form "(asdf:load-system \"cl-xml-vocabularies/code-tools\")"
  :call "(tgraph:dispatchers-on \"CLASS-NAME\")"
  :counts ("tools/type-graph.lisp" "DISPATCHERS-ON"))
 (:name "source-map" :file "tools/source-map.lisp" :package "SOURCE-MAP" :prefix "sm"
  :shapes (:defined-where :why-not-load)
  :use "Where is S defined, what does a file define, why won't this load (missing packages, duplicate definitions, cycles), straight from source?"
  :not "Runtime questions; it reads text, so it works when nothing loads."
  :load "(asdf:load-system \"cl-xml-vocabularies/code-tools\")"
  :load-form "(asdf:load-system \"cl-xml-vocabularies/code-tools\")"
  :call "(sm:map-tree \"DIR/\") then (sm:missing-packages) (sm:duplicate-definitions)"
  :counts ("tools/source-map.lisp" "MAP-TREE"))
 (:name "code-query" :file "src/code-dom/edit.lisp" :package "CL-XML-VOCABULARIES/CODE-DOM" :prefix nil
  :shapes (:structure)
  :use "What is the STRUCTURE of this code (forms, clauses, bindings): XPath over CL source."
  :not "Reach questions: one concept lands under several node shapes, so one XPath under-counts (union them, or use clgrep)."
  :load "(asdf:load-system \"cl-xml-vocabularies/code-dom\"); takes a DOM from (cl-xml-vocabularies/code-dom:file-to-dom PATH)."
  :load-form "(asdf:load-system \"cl-xml-vocabularies/code-dom\")"
  :call "(cl-xml-vocabularies/code-dom:code-query DOM \"//defun\")"
  :counts ("src/code-dom/edit.lisp" "CODE-QUERY"))
 (:name "code-document" :file "tools/code-document.lisp" :package "CODE-DOCUMENT" :prefix "code-document"
  :shapes (:door :raisers :file-shape)
  :use "What is the SHAPE of function F or file F: its door (leading refusals and their codes), its raise-set, who raises code C, its forms and line spans?"
  :not "Files it cannot project; cross-file reach (code-graph)."
  :load "(load \"tools/code-document.lisp\") with the engine loaded."
  :load-form "(progn (asdf:load-system \"cl-xml-vocabularies/impl\") (load (merge-pathnames \"tools/code-document.lisp\" (asdf:system-source-directory \"cl-xml-vocabularies\"))))"
  :call "(code-document:query :guards \"FILE\" :name \"FN\")"
  :counts ("tools/code-document.lisp" "QUERY"))
 (:name "spec-queries" :file "tools/spec-queries.lisp" :package "SPEC-QUERIES" :prefix "spec-queries"
  :shapes (:spec-anchor :citations)
  :use "Which spec anchor defines error code Z, what does a section say, which code cites a section: named XPath over the tracked specifications."
  :not "Regex over specs/*.xhtml (the documents are XPath-indexed); tools/spec-prose.lisp, which it supersedes for reading a spec."
  :load "(load \"tools/spec-queries.lisp\") with the engine loaded."
  :load-form "(progn (asdf:load-system \"cl-xml-vocabularies/impl\") (load (merge-pathnames \"tools/spec-queries.lisp\" (asdf:system-source-directory \"cl-xml-vocabularies\"))))"
  :call "(spec-queries:query :error-definition :xslt-30 :code \"XTSE0265\")"
  :counts ("tools/spec-queries.lisp" "QUERY"))
 (:name "sbcl-dependence" :file "tools/sbcl-dependence.lisp" :package "CL-XML-VOCABULARIES/SBCL-DEPENDENCE" :prefix "sbcl-dependence"
  :use "Where does the code reach into SBCL, and what would an SBCL upgrade touch: the census's names by concern (memory, float bits, the control stack …), by file (directly or through the facade, src/host/facade.lisp), by tier (internal, extension, contrib), by name, or through the facade; and which SBCL versions and platforms the census has been checked against (docs/sbcl-dependence.md's summary and matrix)."
  :not "What an internal name touches inside SBCL (the architecture guide, docs/sbcl-architecture/, part 6); names that are not SBCL's (code-graph, clgrep); whether a name's behaviour changed in a new SBCL (the gate, the upgrade's step 4)."
  :load "(load \"tools/sbcl-dependence.lisp\") in any SBCL; nothing of the engine is needed."
  :load-form "(load (merge-pathnames \"tools/sbcl-dependence.lisp\" (asdf:system-source-directory \"cl-xml-vocabularies\")))"
  :call "(sbcl-dependence:query :concern :memory :stream t)"
  :counts ("tools/sbcl-dependence.lisp" "QUERY"))
 (:name "decision-trace" :file "tools/decision-trace.lisp" :package "DECISION-TRACE" :prefix "decision-trace"
  :use "What did decision N change — the plans, commits, files and forms that carry it out, each with how it was reached (a Decision: trailer, a Reason naming the decision, the register's own followed commits, a message naming it, a plan the row names) — and which decisions explain this line or form (git blame or the edit notes -> commit -> its trailers and plan -> the register). A decision that calls for no change (a no, a keep, a rule, a publication choice) says so explicitly. The register's rows with their computed `carried out by': docs/decisions/carried-out.md (WRITE-VIEW, private, untracked)."
  :not "Whether a decision is right, or what it says (docs/decisions/register.xml, register.md); decisions no plan, trailer or message reaches (a plan's commits are all of the plan's: a plan carrying out two decisions answers both until Decision: trailers tell them apart); history before the edit notes for forms (use DECISIONS-AT on a line)."
  :load "(load \"tools/decision-trace.lisp\") in any SBCL with ASDF finding cl-xml-vocabularies and git on PATH; nothing of the engine is needed."
  :load-form "(load (merge-pathnames \"tools/decision-trace.lisp\" (asdf:system-source-directory \"cl-xml-vocabularies\")))"
  :call "(decision-trace:report 1745)"
  :counts ("tools/decision-trace.lisp" "CHANGES"))
 (:name "structure-editors" :file nil :package "AI-INTERACT-MCP" :prefix nil
  :surface "the lisp-patch-form / lisp-edit-form / lisp-outline MCP tools"
  :shapes (:edit)
  :use "Change ONE top-level form, or text inside it: lisp-patch-form (old-text -> new-text, an exactly-once anchor, the form must still read), lisp-edit-form (replace / insert_before / insert_after / delete a whole form; create / append for a new file). Anchor with lisp-outline first; dry-run previews. Text tools (sed, python, Edit) on Lisp source are the same smell as grep."
  :not "More than one form per call; relative paths. A symbol the image does not know is REPORTED, never refused (a stale image). lisp-intent-edit's XPath address needs a subform-address resolver nothing installs in the MCP image: use its short path form (drag-move/let*[1]). The other editors' address needs *form-address-resolver*, set when cl-xml-vocabularies/form-address loads (the editor-protocols preload); without it name the form by form-type + form-name. A quote in a docstring inside content needs escaping."
  :load "Nothing: built into the ai-interact-mcp server."
  :call "lisp-patch-form with file-path (absolute), form-type \"defun\", form-name \"FN\", old-text, new-text"))

;; The question shapes, in the index's order: (KEY . TITLE), read by
;; layered-view's index and by ai-interact-mcp's guide (profile e) alike.
((:where-used . "Where is token / string / name T used (code, strings, comments)?")
 (:callers . "Who calls F; what breaks if F changes?")
 (:dispatch . "What types are there; what dispatches on type T?")
 (:defined-where . "Where is S defined?")
 (:why-not-load . "Why won't this load?")
 (:structure . "What is the structure of this code (forms, clauses, bindings)?")
 (:door . "What is F's door (its leading refusals and their codes)?")
 (:raisers . "Who raises error code C?")
 (:file-shape . "What is the shape of file / function F (forms, signatures, line spans)?")
 (:spec-anchor . "Which spec anchor governs Z (an error code, a section)?")
 (:citations . "Which code cites spec section S?")
 (:edit . "Change this form, or text inside a form?"))
