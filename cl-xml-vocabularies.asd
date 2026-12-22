;;;; cl-xml-vocabularies.asd — XML vocabulary packages for XPath 2.0/3.1

;;; Vocabulary declarations only — package definitions with exported symbols.

;;; DEV RECORDS MODE — its own FASL cache, chosen HERE because the .asd is
;;; read before any component compiles (src/records/records.lisp;
;;; docs/backlog/development-records.xhtml).
;;;
;;; DEFINE-RECORD picks its expansion at COMPILE time, and ASDF's cache does
;;; not key on *FEATURES*: a dev compile into the shared cache would be
;;; loaded by the next release image, and the other way round. Nor is it
;;; only the files that define records — SBCL inlines structure accessors
;;; into their CALLERS — so the whole tree changes cache, not a file.
;;;
;;; The switch is the feature :CL-XML-VOCABULARIES-DEV-RECORDS or the
;;; environment variable CL_XML_VOCABULARIES_DEV_RECORDS (any non-empty
;;; value). Either one turns on both the feature and the cache root
;;; ~/.cache/common-lisp/dev-records/ (keyed below by implementation and
;;; source path, as the default cache is, so worktrees stay apart).
(eval-when (:compile-toplevel :load-toplevel :execute)
  (when (or (member :cl-xml-vocabularies-dev-records *features*)
            (uiop:getenvp "CL_XML_VOCABULARIES_DEV_RECORDS"))
    ;; A record system already loaded in RELEASE mode means compiled code
    ;; with the release layouts is live: switching now would mix the two.
    ;; REGISTERED-SYSTEM, not FIND-SYSTEM: this file is the one being loaded.
    (let ((records (asdf:registered-system "cl-xml-vocabularies/records")))
      (when (and records (asdf:component-loaded-p records)
                 (not (member :cl-xml-vocabularies-dev-records-cache *features*)))
        (error "cl-xml-vocabularies: dev-records mode was requested in an image ~
                that already loaded cl-xml-vocabularies/records in RELEASE mode. ~
                Start a fresh image with CL_XML_VOCABULARIES_DEV_RECORDS=1 (or ~
                push :cl-xml-vocabularies-dev-records before loading anything).")))
    (pushnew :cl-xml-vocabularies-dev-records *features*)
    (unless (member :cl-xml-vocabularies-dev-records-cache *features*)
      (asdf:initialize-output-translations
       `(:output-translations
         (t (,(uiop:xdg-cache-home "common-lisp" "dev-records/")
             :implementation :**/ :*.*.*))
         :ignore-inherited-configuration))
      (pushnew :cl-xml-vocabularies-dev-records-cache *features*))))

;;; THE IMPLEMENTATION LAYER (internal record of 2026-12-09, decision of 2026-12-09): the package
;;; CL-XML-VOCABULARIES/HOST (named …/SBCL until internal record of 2026-12-09, decision of 2026-12-09;
;;; the old names — the system cl-xml-vocabularies/sbcl, the package nickname
;;; CL-XML-VOCABULARIES/SBCL and the engine packages' local nickname SBCL —
;;; were an alias for one release, shipped in 0.1.0 and REMOVED IN 0.2.0,
;;; internal record of 2026-12-14) —
;;; the interface (src/host/interface.lisp) and a
;;; backend per implementation, facade.lisp for SBCL (internal record of 2026-12-06) and ccl.lisp
;;; for Clozure CL — as a system of its own, below everything, so the systems
;;; that have no other dependency (/records, /xdm-map) reach the
;;; implementation through it too (docs/design/ccl-compatibility-layer.md).
;;; It does NOT depend on cl-xml-vocabularies/ccl-store-patch (decision of 2026-12-14,
;;; internal record of 2026-12-14): loading the engine changes nothing in Clozure CL's compiler;
;;; that patch loads only when asked for (its comment, below).
(asdf:defsystem #:cl-xml-vocabularies/host
  :description "The implementation layer: one interface package, CL-XML-VOCABULARIES/HOST, and a backend per implementation (SBCL, Clozure CL)."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :depends-on (;; the SBCL facade's system calls and lambda lists (internal record of 2026-12-06)
               #+sbcl (:require #:sb-posix)
               #+sbcl (:require #:sb-introspect)
               ;; the mailbox (internal record of 2026-12-10), the DOM's stream source's queue
               #+sbcl (:require #:sb-concurrency))
  :components ((:module "src/host"
                :serial t
                :components
                ((:file "interface")
                 (:file "facade" :if-feature :sbcl)
                 (:file "ccl" :if-feature :ccl)))))

;;; THE CCL COMPILER PATCH, AN OPT-IN (internal record of 2026-12-13; internal record of 2026-12-13 made it the default, decision
;;; 2478; internal record of 2026-12-14 took that back, decision of 2026-12-14): nothing in this repository depends on
;;; this system, so loading the engine changes nothing in Clozure CL's compiler. A user who
;;; wants the fix in their own image loads it explicitly, before compiling the code that
;;; needs it: (asdf:load-system "cl-xml-vocabularies/ccl-store-patch"). On SBCL its one file is
;;; :if-feature :ccl, so SBCL compiles and loads nothing from it. It redefines
;;; CCL::ARM642- / X862-TARGET-REG-FOR-ASET with the one-line source fix of the nested
;;; specialised store (data/host-differences.sexp ccl-arm64-store-value), guarded: applied
;;; only on the CCL revisions it was tested on (1.14, master a150bf4b) and only when the
;;; function's original source text matches; a no-op where the compiler already stores right.
;;; One ";; CCL nested-store patch:" line at load says applied, not needed, or skipped and
;;; why; it never signals. The engine does not need it: its own stores of that shape go
;;; through host:setf-value, the host layer's workaround (internal record of 2026-12-12). The same file is the
;;; upstream report's load-time-patch.lisp, so it names no plan and no engine path.
(asdf:defsystem #:cl-xml-vocabularies/ccl-store-patch
  :description "Clozure CL only, loaded only when asked for (the engine does not need it): a guarded load-time patch of CCL's compiler for the nested specialised-array store, applied only on the CCL revisions it was tested on (ARM64 and x86-64)."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :components ((:module "src/host"
                :components
                ((:file "ccl-store-patch" :if-feature :ccl)))))

;;; THE TRUNK RULE — why most in-project dependencies below are written
;;; (:require #:cl-xml-vocabularies/X) (internal record of 2026-12-02, decision of 2026-12-02).
;;;
;;; To ASDF the two spellings are ONE edge: for (:require NAME) it takes the
;;; system of that name when there is one, as there always is here, and only
;;; otherwise an implementation module. Order, compilation and load are the
;;; same. To a Quicklisp-format dist they differ: the index keeps a plain
;;; dependency and drops a (:require ...). Quicklisp's client walks the
;;; index with no record of where it has been, so with nothing of ours
;;; installed it walks every PATH through the plain edges: 20.3 million
;;; calls for /impl when all of them were plain, and it never finished. One
;;; release holds all these systems, so the walk gains nothing from them
;;; but the third-party systems it meets on the way.
;;;
;;; So: of a system's in-project dependencies that reach another repository,
;;; the few that together meet every third-party system the load needs (most
;;; often one, the TRUNK) are plain, and the others are (:require ...), each
;;; in its place in the list. A system that reaches no other repository
;;; (/records, /xdm-map, /datetime) is plain anywhere. A new in-project
;;; dependency is written (:require ...). The dependency-pins label holds
;;; both halves (tools/dist-readiness.lisp, dist-walk and
;;; dist-walk-externals) and names the system that breaks one. The tier
;;; files are in no index and stay plain. Code that reads :depends-on must
;;; read (:require X), X one of ours, as the edge to X it is.

(asdf:defsystem #:cl-xml-vocabularies
  ;; The project's one-line description and its long description, as
  ;; README.md's first two paragraphs write them (standard-readme: the
  ;; README's short description is the package's; internal record of 2026-12-02). This system
  ;; itself is the namespace vocabulary packages; the engine is
  ;; cl-xml-vocabularies/impl. release-scorecard's README cells hold both.
  :description "XPath, XSLT and XQuery in Common Lisp, with XML Schema, RELAX NG, Schematron, RDF and SPARQL, tested on W3C suites"
  :long-description "An XML processing stack for SBCL and Clozure CL. It includes an XML reader, XPath 3.1 and the 4.0
drafts, XSLT 3.0 and the 4.0 draft, XQuery 3.1 and XQueryX, XML Schema 1.1
types, RELAX NG, ISO Schematron, XLink, XPointer, XInclude, RDF 1.1 and
SPARQL 1.1. XML namespaces map to Lisp packages and schema types to CLOS
classes."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  ;; The repository's HOME: the one place in this repository that names a
  ;; hosting service or organisation (David, 2026-10-22: "make sure urls are
  ;; system agnostic"). The sibling repositories (cl-xml-xmlns, heddle,
  ;; cl-xmlns-xhtml5, cl-xmlns-mathml, cl-xmlns-xlink, cl-xmlns-svg) live beside this one under the
  ;; same home; the prose says so in words. Moving home is these two lines;
  ;; tools/home-url-scan.sh fails on a host URL anywhere else.
  :homepage "https://github.com/afluentlife-loom/cl-xml-vocabularies"
  :source-control (:git "https://github.com/afluentlife-loom/cl-xml-vocabularies.git")
  :serial t
  :depends-on (#:cl-xml-xmlns
               ;; the implementation layer, CL-XML-VOCABULARIES/HOST: the SBCL
               ;; facade (internal record of 2026-12-06, decision of 2026-12-06), since internal record of 2026-12-09 an
               ;; interface with a backend per implementation, in a system
               ;; of its own (above), renamed from …/SBCL by internal record of 2026-12-09
               (:require #:cl-xml-vocabularies/host))
  :components ((:module "src/vocab"
                ;; :SERIAL, as src/xsd, src/eval, src/types and src/parser
                ;; (2026-10-20). Measured, no file here reads another at
                ;; compile time — each defines its own package — so this
                ;; protects the first edge someone adds; the order is the
                ;; listed one.
                :serial t
                :components
                ((:file "xml-namespace")
                 (:file "xml-schema-datatypes")
                 (:file "xml-schema-instance")
                 (:file "xpath-functions")
                 (:file "xpath-math")
                 (:file "xpath-map")
                 (:file "xpath-array")
                 (:file "xpath-operators")
                 ;; Element vocabulary for the XSLT instruction
                 ;; namespace — the counterpart to the fn:/op:/math:
                 ;; function vocabularies. Exports the element names
                 ;; the XSLT compiler recognizes; kept in lockstep
                 ;; with the engine by the conformance test in tools/.
                 (:file "xslt-elements")
                 ;; NOT a vocabulary: the one code-bearing file in the
                 ;; umbrella — the EQName URI lexical rule, which the
                 ;; parser, dom and xslt all consume and which has no
                 ;; other common ancestor (see the file's header).
                 (:file "eqname")
                 ;; Nor a vocabulary: the XML Name productions, for the
                 ;; same reason as eqname beside it — the XPath lexer,
                 ;; the F&O QName validators, the XQuery reader and the
                 ;; evaluator all ask whether a character may appear in
                 ;; a name, and /xpath-syntax sits BELOW /eval, so the
                 ;; evaluator cannot be the one place that knows.
                 (:file "xml-names")
                 ;; Nor this: the KIND of a W3C error code (static, type,
                 ;; dynamic) and the coded raise that makes a refusal's
                 ;; condition of that kind — src/fn, src/types and
                 ;; src/protocol raise coded errors and load below
                 ;; src/eval, which owns the classes (internal record of 2026-12-01).
                 (:file "error-kind")))))

;;; ── XDM value substrate: fine-grained leaf systems extracted from
;;;    /impl 2026-07 (Phase 1), plus the xdm-core facade (Phase 0) that
;;;    aggregates the whole value layer behind one dependency handle.
;;;    See narrative standalone-projects-2026-07 §10. Kept fine-grained;
;;;    the facade is the single handle consumers depend on — consolidate
;;;    into a merged system later if the granularity proves unwieldy.

(asdf:defsystem #:cl-xml-vocabularies/atomic-types
  :description "Lean shared XDM atomic-type spine — type identity (name/base/primitive/keyword). Zero deps; /types and /xsd build on it (option B2)."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :components ((:module "src/atomic-types"
                :components
                ((:file "atomic-types")))))

;;; The XML-free typing kernel: finite lattices from parent-pointer
;;; forests, the occurrence interval algebra, item × occurrence
;;; sequence types over a pluggable item order, and rule tables with a
;;; totality check. Zero dependencies BY DESIGN — its law suite
;;; (tools/typing-kernel-check.lisp) runs cold in seconds with no engine
;;; loaded. /types (the item-kind table) and /xpath-eval (static-type)
;;; instantiate it; the XML lives in their data, never here. Narrative:
;;; memory/narrative/typing-kernel-2026-09.md.
(asdf:defsystem #:cl-xml-vocabularies/typing-kernel
  :description "XML-free typing kernel — forest lattices, occurrence intervals, sequence types over a pluggable item order, total rule tables. Zero deps."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :components ((:module "src/typing-kernel"
                ;; :SERIAL, as src/eval (2026-10-20): the system's :serial
                ;; orders its one module, not these files. Measured, the
                ;; one definition edge is occurrence's +OCC-ZERO+, read by
                ;; sequence-type.
                :serial t
                :components
                ((:file "package")
                 (:file "laws")          ; CHECK-LAWS: the exhaustive driver every algebra below uses
                 (:file "lattice")
                 (:file "occurrence")
                 (:file "sequence-type")
                 (:file "inference")))))

(asdf:defsystem #:cl-xml-vocabularies/datetime
  :description "XPath date/time/duration value types — parsers, arithmetic, comparison, string conversion."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  ;; the numeric digit cap's cell and checks (XNUM:*NUMERIC-DIGIT-LIMIT*),
  ;; which bound a year's, a duration field's and a fraction's digits
  :depends-on (#:cl-xml-vocabularies/xnum)
  :components ((:module "src/datetime"
                ;; :SERIAL, as src/eval (2026-10-20): the system's :serial
                ;; orders its one module, not these files. The one edge is
                ;; the package.
                :serial t
                :components
                ((:file "package")
                 (:file "types")))))

(asdf:defsystem #:cl-xml-vocabularies/collation
  :description "Unicode Collation Algorithm (UCA) for XPath string compare / contains / starts-with / substring-before."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on (#:cl-ppcre                ; collation-URI parsing
               #:puri                    ; F&O §5.3.5 arm 3: relative collation URIs
               ;; the owned case mapping and normalisation (internal record of 2026-12-08); text
               ;; depends only on the umbrella, so no cycle
               #:cl-xml-vocabularies/text)
  :components ((:module "src/collation"
                ;; :SERIAL, as src/eval (2026-10-20): the system's :serial
                ;; orders its one module, not these files. Measured:
                ;; generator's +GENERATED-BLOCKS+ is read by compare,
                ;; compare's TAILORING structure by tailoring.
                :serial t
                :components
                ((:file "package")
                 (:file "generator")
                 (:file "compare")
                 (:file "tailoring")))))

(asdf:defsystem #:cl-xml-vocabularies/xdm-map
  :description "The XDM map protocol — the one owner of what an XDM map is: recognising, reading, iterating, building and persistent update. No dependencies but the implementation layer: coercion-kernel and src/fn use it, below the map package that supplies op:same-key."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  ;; the implementation layer: the weak certificate table (internal record of 2026-12-09)
  :depends-on ((:require #:cl-xml-vocabularies/host))
  :components ((:module "src/xdm-map"
                ;; :SERIAL, as src/eval (2026-10-20): the system's :serial
                ;; orders its one module, not these files. Measured, hamt
                ;; reaches protocol at compile time: the ENTRY structure,
                ;; inline KEY-HASH, +WIDTH+, *MAP-KEY-TEST*.
                :serial t
                :components
                ((:file "package")
                 (:file "hamt")        ; the persistent structures
                 (:file "protocol")))))

(asdf:defsystem #:cl-xml-vocabularies/sequences
  :description "XPath 3.1 sequence protocol — head/tail/empty/count/fold/…, xpath-range, xpath-lazy-seq."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on (#:cl-xml-vocabularies/xnum) ; xn: nickname (range/lazy-seq numerics)
  :components ((:module "src/protocol"
                ;; :SERIAL, as src/eval (2026-10-20): the system's :serial
                ;; orders its one module, not these files. The one edge is
                ;; the package.
                :serial t
                :components
                ((:file "package")
                 (:file "sequences")))))

(asdf:defsystem #:cl-xml-vocabularies/types
  :description "XPath type system — typed-value wrapper, xpath-type-of inference, subtype hierarchy, boolean abstraction / EBV, xpath-read-value (#$)."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on (#:cl-xml-vocabularies/atomic-types ; atype: identity spine
               #:cl-xml-vocabularies/typing-kernel ; the item-kind table is a kernel lattice
               #:cl-xml-vocabularies/datetime      ; dt: date/time carriers
               (:require #:cl-xml-vocabularies/xnum)          ; xn: numeric carriers
               #:cl-xml-vocabularies/reader)       ; xpath-read-value lexer
  :components ((:module "src/types"
                ;; :SERIAL, as src/xsd and src/eval (2026-10-20): the
                ;; system's :serial orders its one module, not these
                ;; files. Measured, the module's one compile-time edge is
                ;; b2-arith-derived's +B2-ARITH+, read by b2-arith.
                :serial t
                :components
                ((:file "package")
                 (:file "registry")
                 ;; XPath 3.1 appendix B.2 as data — the requisite
                 ;; variety of the comparison operators. After
                 ;; registry (it uses XPATH-SUBTYPE-P), and test/
                 ;; compare-matrix.lisp imports it rather than
                 ;; keeping a second transcription.
                 (:file "compare-table")
                 ;; B.2's ARITHMETIC half, generated by
                 ;; tools/b2-arith.sh.  compare-table holds the
                 ;; comparison half; B.2 is one table declaring both,
                 ;; and until 2026-08-31 the arithmetic dispatch had
                 ;; no way to ask its question.
                 (:file "b2-arith-derived")
                 ;; XPath 4.0 §4.9's arithmetic tables, the same
                 ;; generator (afl-q4c Q2c, 2026-10-22).
                 (:file "b2-arith-40-derived")
                 ;; The READER over that table, hand-written and
                 ;; deliberately NOT inside the generated file — see
                 ;; its header for the gate run that proved why.
                 (:file "b2-arith")
                 ;; XPath 3.1 §2.5.6.2 item-type-kind subtyping, as
                 ;; data — declared-domain-tables item 5 (docs/
                 ;; typing-rung-scope.md §29). After registry (it is
                 ;; the atomic leaf lattice this table's :atomic-type
                 ;; node delegates to).
                 (:file "subtype-table")
                 (:file "reader")))))

;;; Facade over the fine-grained value substrate — one dependency handle
;;; for the whole XDM value layer. Consumers depend on this; the modules
;;; stay independently loadable/testable underneath (Phase 0/1/2).
(asdf:defsystem #:cl-xml-vocabularies/xdm-core
  :description "Aggregator facade over the XDM value substrate (namespaces + xnum + typed-math + reader + text + atomic-types + datetime + collation + sequences)."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :depends-on (#:cl-xml-vocabularies         ; base namespaces / vocab packages
               (:require #:cl-xml-vocabularies/xnum)
               (:require #:cl-xml-vocabularies/typed-math)
               (:require #:cl-xml-vocabularies/reader)
               (:require #:cl-xml-vocabularies/text)
               #:cl-xml-vocabularies/atomic-types
               #:cl-xml-vocabularies/datetime
               (:require #:cl-xml-vocabularies/collation)
               (:require #:cl-xml-vocabularies/sequences)
               (:require #:cl-xml-vocabularies/types)))

;;; Typed reader — standalone-loadable string→value entry point.
;;;
;;; Factored as its own system so it can be tested and developed
;;; without dragging in the full XPath/XSLT machinery. Depends on
;;; cl-xml-vocabularies (vocabulary packages) and xnum (numeric
;;; primitives/sentinels) only. See design_typed_reader_convergence.md.
;;; XPath numeric type with IEEE 754 semantics. Used by /reader's
;;; numeric lexer AND /xsd's facet-compiler (decimal precision
;;; facets). Factored out so /xsd can depend on it without dragging
;;; /reader (Step C bite 1 fixed pre-existing /xsd → xnum dep gap
;;; alongside the /xsd → /dom one).
(asdf:defsystem #:cl-xml-vocabularies/xnum
  :description "XPath numeric type — IEEE 754 semantics, NaN / ±∞ / xs:decimal."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on (#:cl-xml-vocabularies)
  :components ((:module "src/xnum"
                ;; :SERIAL, as src/eval (2026-10-20): the system's :serial
                ;; orders its one module, not these files. The one edge is
                ;; the package.
                :serial t
                :components
                ((:file "package")
                 (:file "xnum")))))

;;; XPath/XSD-typed arithmetic via shadowed CL operators. Inside any
;;; package using or local-nicknaming this one, `+ - * / mod abs`
;;; dispatch on XSD-typed values and produce in-system typed results.
;;; Closes the type-closure invariant BY CONSTRUCTION at the namespace
;;; boundary — same shape as Apple's NSNumber / Smalltalk message-send
;;; arithmetic. Legacy wrappers (xn:xnum+ / xpath-add / etc.) delegate
;;; here with a deprecation tripwire so migration is observable.
(asdf:defsystem #:cl-xml-vocabularies/typed-math
  :description "XPath/XSD-typed arithmetic via shadowed CL operators."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on (#:cl-xml-vocabularies/xnum
               (:require #:cl-xml-vocabularies/coercion-kernel)) ; ck:promote-operands — B.2 promotion by the B.1 table
  :components ((:module "src/typed-math"
                ;; :SERIAL, as src/eval (2026-10-20): the system's :serial
                ;; orders its one module, not these files. Measured, the
                ;; only edges are the package's.
                :serial t
                :components
                ((:file "package")
                 (:file "arithmetic")
                 (:file "comparison")
                 (:file "math")))))

;;; The engine's own Unicode library (internal record of 2026-12-12, decisions 2424-2427): step 1
;;; of internal record of 2026-12-11's option A, a system in this repository that depends on
;;; NOTHING in the engine (ASDF and UIOP; its own host shim). WORKING NAME:
;;; the final name and home are David's (internal record of 2026-12-11 question 2). The protocol
;;; is internal record of 2026-12-11 round 2's calling convention: one function per operation, the
;;; backend chosen at load time, a handle remembered per version, a version
;;; not held refused unless the caller asks for the fallback. Since internal record of 2026-12-12
;;; the stock pack is the library's too, src/unicode/ucd/, and the XML
;;; specifications' own Unicode notions (F&O's composing character and
;;; FULLY-NORMALIZED, XSD 1.0's block names) are /text's, over it.
(asdf:defsystem #:cl-xml-vocabularies/unicode-protocol
  :description "The Unicode protocol alone: the package, the conditions every backend signals and the operations' names. A backend system (the owned one, cl-xml-vocabularies/unicode, or an adapter loaded in its place) defines the operations."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :components ((:module "src/unicode"
                :serial t
                :components
                ((:file "package")
                 (:file "protocol")))))

(asdf:defsystem #:cl-xml-vocabularies/unicode
  :description "The engine's own Unicode library with its OWNED backend (working name): versioned Unicode databases read from ucd-packs, general category, blocks, combining class, decomposition, UAX #15 normalisation, simple and full case mapping and folding, digit and numeric values; the protocol's handle, remembered per version, and refuse-by-default. Depends on nothing in the engine."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on (#:cl-xml-vocabularies/unicode-protocol)
  :components ((:module "src/unicode"
                ;; :SERIAL: the shim, then the seam (its tables and the
                ;; protocol's door), then the owned case tables over it
                :serial t
                :components
                ((:file "host")
                 (:file "unicode-database")
                 (:file "owned-unicode")
                 (:file "case-mapping")))))

;;; Text-layer abstraction above CL's char-array string substrate.
;;; v0.1 scope: Unicode case mapping with variable-length expansion.
;;; Future scope (layer sized for): normalisation (NFC/NFD/NFKC/NFKD),
;;; grapheme-cluster iteration, locale-sensitive collation, title case,
;;; case folding. Designed per the Apple NSString shape — bytes are
;;; storage, this layer is where text operations are well-defined.
(asdf:defsystem #:cl-xml-vocabularies/text
  :description "Text-layer abstraction: Unicode case mapping with expansion (v0.1); grows to normalisation, grapheme clusters, collation."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on (#:cl-xml-vocabularies
               ;; octets.lisp's encodings past its own (internal record of 2026-12-10): the
               ;; serializer's encoding parameter can name any of babel's
               #:babel
               ;; The Unicode layer itself (internal record of 2026-12-12, decision of 2026-12-11): the
               ;; version seam, the owned tables, case mapping and
               ;; normalisation moved to their own system; the package
               ;; re-exports every name, so no caller changed
               #:cl-xml-vocabularies/unicode)
  :components ((:module "src/text"
                ;; :SERIAL, as src/eval (2026-10-20): the system's :serial
                ;; orders its one module, not these files. The one edge is
                ;; the package.
                :serial t
                :components
                ((:file "package")
                 ;; The XML specifications' own Unicode notions over the
                 ;; library (internal record of 2026-12-12): F&O's composing character and
                 ;; FULLY-NORMALIZED, XSD 1.0's block names
                 (:file "xml-unicode")
                 ;; The one meet between octets and strings (internal record of 2026-12-10):
                 ;; standard CL and babel only
                 (:file "octets")
                 ;; The host drift oracle over the owned tables (decision
                 ;; 2381): the cross-check that asks the engine's host layer
                 ;; (host:UNICODE-*), so it stays here, outside the library
                 (:file "owned-unicode")))))

(asdf:defsystem #:cl-xml-vocabularies/reader
  :description "Single string→typed-value entry point with per-sink failure policy."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on (#:cl-xml-vocabularies
               (:require #:cl-xml-vocabularies/xnum))
  :components ((:module "src/reader"
                :serial t
                :components
                ((:file "package")
                 (:file "read-typed")
                 (:file "numeric-lexer")
                 (:file "targets-numeric")))))

;;; XSD type model + built-in registry.
;;;
;;; Factored as its own system for the same reason as /reader: it can
;;; be loaded and tested without dragging in the full XPath/XSLT
;;; machinery. Depends only on the cl-xml-vocabularies base system
;;; (for the xs vocabulary package). The s-xsd walker, facet
;;; validator compilation, and define-schema-vocabulary macro land
;;; in this system in follow-up sessions.
;;; Navigator protocol — generic-function tree access plus per-shape
;;; backends (cxml-stp, rune-dom, s-xml-form). Factored as its own
;;; system so /xsd's symbol-walker can depend on it without dragging
;;; in /impl (which itself depends on /xsd → would be circular).
;;; Step B (commit c0913a7) introduced the /xsd → /dom code coupling
;;; without an asd-level dep declaration; this system makes the
;;; dependency explicit. Pre-existing fasl cache entries hid the
;;; ordering bug until cleared.

(asdf:defsystem #:cl-xml-vocabularies/records
  :description "define-record: DEFSTRUCT in release, a layout-stable record in development (feature :cl-xml-vocabularies-dev-records); equality OWNED by RECORD= / RECORD-HASH / MAKE-RECORD-TABLE, the same in both modes. docs/backlog/development-records.xhtml."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  ;; No dependencies but the implementation layer (RECORD='s hash-table
  ;; test, internal record of 2026-12-09): anything that defines a record can load this first.
  :depends-on ((:require #:cl-xml-vocabularies/host))
  :components ((:module "src/records"
                :components ((:file "records")
                             (:static-file "equality-guard.sch")))))

(asdf:defsystem #:cl-xml-vocabularies/dom
  :description "The navigator protocol and our own tree representations (scaffold, piece, mutation, sink) — depends on NO XML library. Backends over cxml-stp / fxml / cxml are the dom-stp / dom-fxml / dom-cxml systems."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  ;; ▶ No cxml-stp, no fxml. This line is the point of the 2026-08-19
  ;; split: until then the core depended on both for its navigator
  ;; BACKENDS, so every consumer of the protocol loaded both libraries
  ;; whether or not it ever read a tree they built. Now a caller who
  ;; parses with the scaffold, builds with pieces and serialises with
  ;; piece-xml loads no XML library at all; one who reads an STP tree
  ;; adds dom-stp. "Loadable but not automatically included" (David,
  ;; 2026-08-18) is a property of THIS dependency list, and
  ;; tools/dependency-guard.lisp asserts it.
  :depends-on (#:cl-xml-vocabularies  ; for cl-xml-xmlns vocabulary symbols
               ;; define-record: PIECE-DOCUMENT (piece.lisp)
               #:cl-xml-vocabularies/records
               ;; a JNode wraps an XDM map and reads its entries through the
               ;; a JNode's jvalue may be a lazy range or sequence, read as
               ;; its items by %JVALUE-ITEMS (jnode.lisp, internal record of 2026-11-12);
               ;; sequences depends on xnum alone
               (:require #:cl-xml-vocabularies/sequences)
               ;; map protocol (jnode.lisp); xdm-map has no dependencies
               #:cl-xml-vocabularies/xdm-map
               ;; TEXT:COMPOSING-CHARACTER-P, the judgment behind
               ;; normalization-form="fully-normalized" (piece-xml's
               ;; %REFUSE-COMPOSING-START; internal record of 2026-10-30). text depends only on
               ;; the umbrella, so this adds no cycle and no XML library.
               (:require #:cl-xml-vocabularies/text)
               ;; the stream source's bounded mailbox (stream-source.lisp)
               #+sbcl (:require #:sb-concurrency))
  :components ((:module "src/dom"
                ;; :SERIAL here too, not only on the system: without it the
                ;; files inside carry no dependency on each other, so a
                ;; change to a DEFSTRUCT (dtd-model.lisp's DTD-MODEL,
                ;; 2026-10-18) recompiles that file alone and its readers'
                ;; fasls keep the old layout, which then refuses to load
                ;; ("attempt to redefine the STRUCTURE-OBJECT class …
                ;; incompatibly"). The list is the load order already.
                :serial t
                :components
                ((:file "package")
                 ;; WITH-ENGINE-SCOPE, before every door it wraps (the
                 ;; scaffold scan, the stream source, the code trust here;
                 ;; the evaluator's, XQuery's and XSLT's later; internal record of 2026-11-19)
                 (:file "engine-scope")
                 (:file "navigator")
                 (:file "sxml-navigator")
                 ;; the next interesting octet, sixteen a step where the
                 ;; optional sb-simd loads (byte-scan.lisp); SCAFFOLD's
                 ;; door and text loop call it
                 (:file "byte-scan")
                 ;; HTML's named character references and HTML Standard §14.2's
                 ;; public identifiers (GENERATED by tools/fn40-unicode-tables.sh),
                 ;; and the one owner of an undeclared reference under an
                 ;; unread external subset (the the x86-64 Linux machine E queue, 2026-10-15)
                 (:file "html5-character-references")
                 (:file "readings")
                 ;; The readings a user may choose: switches, bundles, profiles
                 ;; (internal record of 2026-12-09, decisions of 2026-12-06, 2026-12-06)
                 (:file "reading-profiles")
                 (:file "undeclared-entities")
                 ;; What a DTD declares, kept whole only when a parse asks
                 ;; (*DTD-MODEL*) — the declaration model a validator reads
                 ;; (the DTD validation queue's V0, 2026-10-18)
                 (:file "dtd-model")
                 (:file "scaffold")
                 ;; The DOCTYPE rewritten at the door: external subset,
                 ;; parameter entities, conditional sections (dtd.lisp).
                 (:file "dtd")
                 ;; The document judged against its DTD: the post-scan
                 ;; walk and the content-model automata (DTD validation V1)
                 (:file "dtd-validate")
                 ;; What each element declaration obliges a streamed
                 ;; validator to hold (streamed validation step U, 2026-10-19)
                 (:file "declaration-units")
                 (:file "sibling-match")
                 ;; The undo journal's write side: the open edit set and
                 ;; JOURNALED-SETF, which piece.lisp's writers use (internal record of 2026-12-05)
                 (:file "edit-journal")
                 (:file "piece")
                 ;; The event-sink protocol, over the piece builder and
                 ;; the text/item collectors. Any producer of a built
                 ;; tree targets this; src/xslt is one such producer.
                 (:file "sink")
                 ;; A foreign tree (cxml-stp, FXML, cxml, cl-html5-parser)
                 ;; copied once where it enters, through the piece builder:
                 ;; ADMIT-NODE and its way back (internal record of 2026-11-19)
                 (:file "foreign-door")
                 ;; THE SEAM between fn:parse-html and an HTML parser: one
                 ;; door, one protocol, no parser (the S queue's H1, 2026-10-14)
                 (:file "html-parser")
                 (:file "piece-xml")
                 ;; The canonical piece document: one tree as bytes the CL,
                 ;; Swift and Rust engines all write and read, the parity
                 ;; matrix's format (docs/canonical-piece-document.xhtml)
                 (:file "canonical-piece")
                 ;; The serialiser AS a sink: octets as events arrive,
                 ;; no tree; and the tee that lets a shadow tree listen.
                 (:file "octet-sink")
                 ;; PULL over the scanner in a producer thread, and the
                 ;; stream-node backend — the streamed XSLT executor's
                 ;; substrate (narrative/streamed-execution-2026-09).
                 (:file "stream-source")
                 ;; Obligations and PRISTINE-P over fold taps: the streamed
                 ;; validators' library (docs/backlog/streamed-validation.xhtml)
                 (:file "obligations")
                 ;; A streamed violation as a published condition, with
                 ;; restarts (streamed validation step W1, afl-w 2026-10-20)
                 (:file "streamed-violations")
                 ;; Declared exact counts checked at a boundary: the size
                 ;; contract, its mismatch condition beside W1's, and the
                 ;; internal boundaries at *safety* 2 (the x86-64 Linux machine day10, 2026-10-22)
                 (:file "size-contracts")
                 ;; What the engine is known to answer wrongly, said where a
                 ;; run meets it (internal record of 2026-12-03, decision of 2026-12-03)
                 (:file "conformance-notices")
                 ;; The document judged against its DTD AS IT IS READ: one
                 ;; validator core, a fold tap of obligations over it, and a
                 ;; scanner handler (streamed validation step D, 2026-10-19;
                 ;; on fold taps and obligations, afl-sw)
                 (:file "dtd-stream")
                 (:file "canonical")
                 (:file "mutation")
                 ;; One edit applied now and the record of what it changed: the
                 ;; layer the XQuery Update Facility and XForms share (internal record of 2026-12-03)
                 (:file "change")
                 ;; WITH-EDIT-SET: a set of edits made atomic by the undo
                 ;; journal, and the edit history it keeps (internal record of 2026-12-05)
                 (:file "edit-set")
                 ;; partial validation's records (valid / pending / violated
                 ;; per unit) and its DTD half (afl-fp, 2026-10-21)
                 (:file "dtd-partial")
                 ;; JNodes, XDM 4.0's trees of maps and arrays: a navigator
                 ;; backend that is not an XNode (docs/backlog/jnodes.xhtml).
                 ;; After scaffold.lisp, whose counter orders its trees.
                 (:file "jnode")))))

;;; The three backends. Each depends on the core and on ITS library and
;;; on nothing else — never on each other, so that fxml and cxml do not
;;; meet through us. A consumer that reads trees from one library
;;; depends on that one system.

(asdf:defsystem #:cl-xml-vocabularies/dom-stp
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "Navigator backend over cxml-stp, plus the piece→STP exit and the STP canonicaliser. Optional."
  :depends-on (#:cl-xml-vocabularies/dom #:cxml-stp)
  :components ((:module "src/dom"
                :components ((:file "stp-navigator")))))

(asdf:defsystem #:cl-xml-vocabularies/dom-fxml
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "Navigator backend over fxml's DOM (fxml.dom / rune-dom). Optional."
  :depends-on (#:cl-xml-vocabularies/dom #:fxml)
  :components ((:module "src/dom"
                :components ((:file "fxml-navigator")))))

(asdf:defsystem #:cl-xml-vocabularies/dom-cxml
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "Navigator backend over cxml's DOM. Optional."
  :depends-on (#:cl-xml-vocabularies/dom #:cxml)
  :components ((:module "src/dom"
                :components ((:file "cxml-navigator")))))

;;; The fourth: over a tree that was never XML. cl-html5-parser builds
;;; the DOM a browser would from an HTML document (2026-09-02, the
;;; spec-convert arc); this lets XPath/XSLT address it without the
;;; serialise-and-reparse round trip tools/spec-convert.lisp performs
;;; for TRACKED artefacts. Same rule as its siblings: depends on the
;;; core and on its library, never on another backend.

(asdf:defsystem #:cl-xml-vocabularies/dom-html5
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "Navigator backend over cl-html5-parser's DOM, plus PARSE-HTML. Optional."
  :depends-on (#:cl-xml-vocabularies/dom #:cl-html5-parser)
  :components ((:module "src/dom"
                :components ((:file "html5-navigator")
                             ;; the seam's cl-html5-parser backend (html-parser.lisp)
                             (:file "html5-xdm" :depends-on ("html5-navigator"))))))

(asdf:defsystem #:cl-xml-vocabularies/issues
  :description "Guard-set issue harvesting (fail-slow validation): a value/document is a guard SET; harvest ALL violations rather than fail-fast on the first. Zero deps; shared by the engine (XSD validation) and the code-tools."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :pathname "src"
  :components ((:file "issue-collector")))

(asdf:defsystem #:cl-xml-vocabularies/xsd
  :description "XSD type model, registry, and built-in XSD 1.1 types."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on ((:require #:cl-xml-vocabularies)
               #:cl-xml-vocabularies/issues ; ic:with-issue-collector — collect-type-violations harvests all facet failures
               (:require #:cl-xml-vocabularies/dom)
               ;; Leaf module (deps: cl-ppcre only) — added 2026-08-27 so
               ;; the instance validator can use the REAL temporal parsers
               ;; instead of accepting anything (:no-lexical-parser).
               #:cl-xml-vocabularies/datetime   ; navigator protocol — symbol-walker uses nav:* generics (since Step B)
               ;; ONE JUDGMENT, ONE IMPLEMENTATION. Added 2026-08-27 by
               ;; the numeric/binary lexical census: simple-type-
               ;; strictness carried its own hexBinary and base64Binary
               ;; lexical checks with the note "the /types parsers are
               ;; out of reach: /xsd does not depend on /types, and the
               ;; check is small". The check was not small enough --
               ;; the near-copy used CL:ALPHANUMERICP for the base64
               ;; alphabet (so `eeee`, `aaÅå` and `aa١٢` all validated)
               ;; and neither copy implemented the B16/B04 zero-bit
               ;; rule at all. This is the same edge, for the same
               ;; reason, as the /xsd -> /datetime one the temporal
               ;; census added a day earlier: the parsers existed all
               ;; along, the missing piece was the dependency.
               ;; /types depends on atomic-types, datetime, xnum and
               ;; reader -- all leaves, none of which depends on /xsd.
               (:require #:cl-xml-vocabularies/types)
               (:require #:cl-xml-vocabularies/xnum)  ; facet-compiler uses parse-xnum / nan-p / infinite-p for numeric facets
               #:cl-xml-vocabularies/regex ; xs:pattern compilation via the
                                           ; pluggable backend with XSD/XPath
                                           ; → PCRE2 translation layer (handles
                                           ; char-class subtraction, \\i\\c, etc.)
               #:closer-mop)               ; portable MOP — slot-def subclassing
  :components ((:module "src/xsd"
                ;; :SERIAL, as src/dom, src/fn, src/map and src/array
                ;; (2026-10-20): without it a change to one file recompiles
                ;; that file alone, and the files compiled against it keep
                ;; what they compiled (KF2's XSD-VOCABULARY slot loaded a
                ;; stale fasl). The order is the module's measured
                ;; compile-time dependencies (structures, classes, types,
                ;; specials, an inline function), every edge forward.
                :serial t
                :components
                ((:file "package")
                 (:file "model")
                 (:file "registry")
                 (:file "facet-compiler")
                 (:file "builtins")
                 ;; One-pass bitmask classification of a lexical form
                 ;; against the cheap built-in lexical spaces. The MASK
                 ;; argument is the prior: full = infer, one bit =
                 ;; validate a declared type. Leaf — depends on nothing
                 ;; but the package.
                 (:file "lexical-classifier")
                 (:file "lexical-patterns")
                 ;; MOP-based rewrite (see design_xsd_via_clos_mop.md).
                 ;; Loaded alongside the struct-based implementation so
                 ;; both can be developed side-by-side; will replace the
                 ;; struct-based path once the MVP stages prove out.
                 (:file "mop")
                 (:file "install-classes")
                 ;; Phase 1 of the schema-aware SAX builder roadmap:
                 ;; minimal symbol-interning XSD walker producing the
                 ;; xsd-vocabulary registry described in
                 ;; design_schema_aware_sax_builder.md §4.
                 (:file "symbol-walker")
                 ;; Step C bite 9 deleted walker.lisp's deep-walk
                 ;; internals; walk-schema lives on as a thin
                 ;; compatibility wrapper in simple-type-strictness.
                 ;; The two s-xml-form helpers it carried (element-
                 ;; attrs, attr-value) moved into define-vocabulary.
                 ;; After symbol-walker, whose XSD-VOCABULARY structure
                 ;; its functions and DEFINE-SCHEMA-VOCABULARY read
                 ;; (measured, 2026-10-20: the module's one compile-time
                 ;; edge that pointed backwards).
                 (:file "define-vocabulary")
                 ;; Phase 3: simple-type strictness — string→native-CL
                 ;; conversion at SAX time, dispatched by the
                 ;; vocabulary's recorded type-refs.
                 (:file "simple-type-strictness")
                 ;; Step C bite 10 split out from simple-type-
                 ;; strictness: canonical xsd-type building (the
                 ;; build-vocab-* family, walk-xsd-form, eager-
                 ;; populate, content-model parsing). Forward-
                 ;; references from simple-type-strictness's
                 ;; parse-typed-content to canonicalisation's
                 ;; vocab-type-effective-validator resolve at
                 ;; runtime per Lisp's late binding.
                 (:file "canonicalisation")
                 ;; The transitive substitution-group index, lifted out
                 ;; of instance-validator's local closure so pattern
                 ;; matching and instance-of can query it too — schema-
                 ;; aware arc 8. Loads BEFORE instance-validator, which
                 ;; is now a CONSUMER of this file rather than the
                 ;; index's only owner.
                 (:file "substitution-groups")
                 ;; xs:unique / xs:key / xs:keyref, XSD 1.1 Part 1 §3.11.4:
                 ;; the one owner VALIDATE-INSTANCE calls (2026-10-14)
                 (:file "identity-constraints")
                 ;; streamed validation step X (2026-10-19): each complex
                 ;; type's content model compiled to an explicit automaton,
                 ;; which the validator's per-element frames step
                 (:file "content-automaton")
                 ;; The same constraints over events, an obligation-validator
                 ;; fold tap (streamed validation step K, 2026-10-20)
                 (:file "ic-stream")
                 (:file "instance-validator")
                 ;; the schema-compiled validation pass: names by a perfect
                 ;; hash, content models as automata on name ids, typed
                 ;; values kept — a PROTOTYPE, off unless
                 ;; *SCHEMA-COMPILED-VALIDATION* (internal record of 2026-11-30, decision of 2026-11-30)
                 (:file "schema-compiled")
                 ;; partial validation: valid / pending / violated per unit,
                 ;; completion sets, over the frames (afl-fp, 2026-10-21)
                 (:file "partial-validation")
                 ;; ... and after an edit, judged locally (P4)
                 (:file "partial-rejudge")
                 ;; What each element declaration obliges a streamed
                 ;; validator to hold (streamed validation step U, 2026-10-19)
                 (:file "declaration-units")
                 ;; the frames on fold taps and obligations: the XSD stream
                 ;; driver (streamed validation XT1, 2026-10-20)
                 (:file "xsd-stream")
                 ;; the walk before step X, kept verbatim as the frames'
                 ;; oracle (the differential, the *SAFETY* 3 dual run)
                 ;; until the step is gated
                 (:file "instance-validator-reference")
                 ;; Plain-defclass emission from canonical types —
                 ;; proof of concept that a canonical xsd-complex-
                 ;; type carries enough structure to drive vanilla
                 ;; CLOS class generation without the metaclass
                 ;; machinery in install-classes.lisp.
                 (:file "defclass-emit")
                 ;; Phase 2: SAX consumer producing s-xml-form trees
                 ;; with namespace-aware symbol interning, using the
                 ;; xsd-vocabulary registry as URI → package map.
                 (:file "symbol-tree-builder")
                 ;; Phase 4: bridge from s-xml-form trees to CLOS
                 ;; instances of the schema-derived CT_* classes —
                 ;; type-aware recursive descent through the parent
                 ;; complex-type's content-model.
                 (:file "dom-to-clos")
                 ;; Phase 5: serialise s-xml-form trees to XML text.
                 ;; The output side of the round-trip pair (parse-to-
                 ;; symbol-tree is the input side).
                 (:file "s-xml-emit")
                 ;; The W3C schema for the XML namespace, resolved by PROCESS-IMPORT
                 ;; when a schema imports that namespace without a location.
                 (:static-file "xml.xsd")))))

;;; Function implementations — pure CL functions on vocabulary symbols.
;;; The regex engine is HEDDLE, its own library since 2026-09-24
;;; (quicklisp/local-projects/heddle; narrative heddle-delegation-no-pcre2-
;;; 2026-09): the systems heddle (no dependencies), heddle/xpath (the XPath /
;;; XSD dialect) and heddle/ppcre (the cl-ppcre backend), in package HEDDLE.
;;; They were regex-core / regex-xpath / regex-ppcre here, extracted at
;;; 6927b7fb. The umbrella keeps the name every consumer depends on.
(asdf:defsystem #:cl-xml-vocabularies/regex
  :description "XPath / XSD regex engine, whole: heddle, its XPath dialect
                and its :ppcre backend. The name stays so no consumer
                changes (docs/regex-engine-scope.md D′)."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :depends-on (#:heddle #:heddle/xpath #:heddle/ppcre
               ;; heddle's \p, \d and \w answered from the engine's Unicode
               ;; version seam (U1, 2026-10-22): heddle has no provider seam,
               ;; so the one file below wraps its two predicate factories.
               #:cl-xml-vocabularies/text)
  :components ((:file "src/text/heddle-unicode")))

;;; ── The XPath 2.0/3.1 engine, carved out of /impl 2026-07 (Phase 3)
;;;    as three independently-loadable pipeline STAGES + an `xpath`
;;;    facade. Kept as stages for legibility/experimentation (the
;;;    parser is a standalone grammar playground; eval is the evaluator
;;;    in isolation; fn is the F&O standard library). See narrative
;;;    standalone-projects-2026-07 §13. The fn↔eval coupling is
;;;    inverted through fn's *function-invoke-hook* so fn never
;;;    statically references eval — no cycle; load order syntax→fn→eval.

(asdf:defsystem #:cl-xml-vocabularies/xpath-syntax
  :description "XPath 2.0/3.1 front-end — lexer, yacc grammar, parse → list AST. Loadable alone as a grammar/parsing playground."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on (#:cl-xml-vocabularies         ; base QName / vocabulary packages
               (:require #:cl-xml-vocabularies/xnum)    ; xn: numeric literals
               (:require #:cl-xml-vocabularies/types)   ; xt: type-name AST nodes
               ;; ck:*language-version* — the grammar's XPath 4.0
               ;; productions are refused, XPST0003, unless the
               ;; generation in force is :4.0 (2026-10-12, Y2). The
               ;; kernel is XML-free and sits on types and xnum, which
               ;; this system already needs.
               (:require #:cl-xml-vocabularies/coercion-kernel)
               ;; heddle: the lexer's rule table compiles to its lexer
               ;; door (C8, 2026-09-15). cl-ppcre left the parser with
               ;; it — the dialect's own parser reads the rules.
               #:heddle/xpath
               #:yacc)
  :components ((:module "src/parser"
                ;; :SERIAL, as src/xsd and src/eval (2026-10-20): the
                ;; system's :serial orders its one module, not these
                ;; files, and a slot added to lexer.lisp's XPATH-TOKEN
                ;; recompiled the lexer alone, so parse.fasl's load
                ;; refused the redefinition (measured). Every measured
                ;; edge is forward: lexer -> grammar, parse; grammar ->
                ;; parse.
                :serial t
                :components
                ((:file "package")
                 (:file "operators")
                 (:file "lexer")
                 (:file "grammar")
                 (:file "parse")))))

(asdf:defsystem #:cl-xml-vocabularies/xpath-fn
  :description "XPath 2.0/3.1 function & operator standard library (fn: / math: / map: / array:). Higher-order re-entry via *function-invoke-hook* — no static dep on the evaluator."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on ((:require #:cl-xml-vocabularies)         ; base vocabulary namespaces
               ;; PARSE-DECLARED-TYPE (src/fn/signatures.lisp:189) calls
               ;; cl-xml-vocabularies/parser:parse-xpath fully qualified, so the
               ;; package must exist at READ time. Undeclared until 2026-08-30:
               ;; /xpath-fn is never loaded first in practice, so /xpath-syntax
               ;; was always already there and nothing noticed. Found by
               ;; cold-compile-guard's isolation check on its first run — the
               ;; second instance of the class that arc was opened for.
               (:require #:cl-xml-vocabularies/xpath-syntax)
               (:require #:cl-xml-vocabularies/xnum)
               (:require #:cl-xml-vocabularies/typed-math)
               (:require #:cl-xml-vocabularies/sequences)
               (:require #:cl-xml-vocabularies/types)
               (:require #:cl-xml-vocabularies/coercion-kernel) ; ck:promote-operands — the eq-family, min/max, sum/avg, fn:sort
               #:cl-xml-vocabularies/xdm-map ; xm: what an XDM map is (the map protocol)
               #:cl-xml-vocabularies/regex   ; rx: fn:matches/replace/tokenize
               (:require #:cl-xml-vocabularies/text)
               (:require #:cl-xml-vocabularies/collation)
               #:cl-xml-vocabularies/datetime
               (:require #:cl-xml-vocabularies/dom)     ; nav: + direct cxml/dom (leak logged §13)
               (:require #:cl-xml-vocabularies/dom-fxml) ; backend: fxml trees still reach a few functions; STP no longer (2026-08-19)
               #:alexandria
               #:babel
               #:cl-ppcre
               #:fxml
               #:named-readtables
               #:zip                          ; uri-schemes: the zip: archive-part reader
               #:cl-xml-vocabularies/zip-order ; ...its entries in archive order (internal record of 2026-12-14)
               ;; fn:hash's digests (F&O 4.0, 2026-10-12). Not a new library
               ;; for the repository: /sparql and /impl already depend on it.
               #:ironclad
               ;; SBCL's alone: fn/sequences' lambda lists, host:function-lambda-list
               ;; since internal record of 2026-12-12 (CCL's is CCL:ARGLIST, no module)
               #+sbcl (:require "sb-introspect"))    ; fn/sequences: function-lambda-list
  :components ((:module "src/math"
                ;; :SERIAL, as src/fn (2026-10-20): the system's :serial
                ;; orders the two modules, not the files inside them. The
                ;; one edge is the package.
                :serial t
                :components
                ((:file "package")
                 (:file "functions")))
               (:module "src/fn"
                ;; :SERIAL here too, not only on the system, as src/dom
                ;; (2026-10-18): without it the files inside carry no
                ;; dependency on each other, so a change to a DEFSTRUCT
                ;; (context.lisp's XPATH-QNAME, measured) recompiles that file
                ;; alone and its readers' fasls keep the old layout, which then
                ;; refuses to load ("attempt to redefine the STRUCTURE-OBJECT
                ;; class ... incompatibly") -- and reverting the source does
                ;; not recover the cache. The list is the load order already.
                :serial t
                :components
                ((:file "package")
                 (:file "runtime")
                 (:file "signatures")
                 (:file "abs")
                 (:file "ceiling")
                 (:file "floor")
                 (:file "round")
                 (:file "number")
                 (:file "string")
                 (:file "regex")
                 (:file "codepoints")
                 (:file "boolean")
                 ;; CONTEXT before SEQUENCES (2026-08-24, review of
                 ;; declared-domain-tables item 4): the XPATH-QNAME
                 ;; defstruct lives in context.lisp, and sequences.lisp
                 ;; now calls its accessors (XPATH-SPECIAL-EQ) -- with
                 ;; the old order that was a forward reference SBCL
                 ;; could only warn about, not fail on (the calls
                 ;; compile as ordinary function calls, just un-inlined
                 ;; until the struct is seen), so it shipped silently.
                 (:file "context")
                 (:file "sequences")
                 ;; F&O 4.0's fn: functions, first slice (2026-09-21).
                 ;; AFTER sequences: %ITEMS-OF is the item()* door these
                 ;; share, and it is defined beside the 3.1 functions whose
                 ;; judgment it reuses. Its Unicode/HTML tables first:
                 ;; GENERATED by tools/fn40-unicode-tables.sh (2026-10-11).
                 (:file "fn40-unicode-tables")
                 (:file "fn40")
                 ;; F&O 4.0, the structured-data families, one file each
                 ;; (2026-10-12): they share nothing with fn40.lisp but the
                 ;; version gate, which is ENV-RESOLVE-FUNCTION's.
                 ;; GENERATED by tools/fn-options-40.sh (X45a): the option
                 ;; names each function's section describes.
                 (:file "fn40-options-derived")
                 (:file "fn40-options")
                 (:file "fn40-uri")
                 (:file "fn40-csv")
                 (:file "fn40-collation")
                 ;; BLAKE3 in the repository (Cloud2 B3, 2026-10-19): the
                 ;; production hasher, and the reference that checks it at
                 ;; *SAFETY* 3 and in the tests — fn:hash reads both
                 (:file "blake3")
                 (:file "blake3-reference")
                 (:file "fn40-hash")
                 ;; the V queue's families (2026-10-12), a file each
                 (:file "fn40-extremes")
                 (:file "fn40-resources")
                 (:file "datetime")
                 (:file "format-number")
                 ;; CLDR rule-based number format over data/cldr/ — the
                 ;; number words FORMAT-INTEGER speaks (2026-09-29)
                 (:file "rbnf")
                 (:file "format-integer")
                 (:file "format-datetime")
                 (:file "uri-schemes")
                 (:file "text-fragments")
                 (:file "json")
                 ;; after json: fn:regex's record calls fn:analyze-string
                 (:file "fn40-regex")
                 ;; fn:update (the draft of 28 October 2026, internal record of 2026-11-04
                 ;; S3): fn40's %ITEMS-OF and fn:jtree, the piece
                 ;; builder's sink protocol
                 (:file "fn40-update")))
               (:module "src/map"
                ;; :SERIAL, as src/fn and src/dom (2026-10-18): without it a
                ;; change to functions.lisp recompiles that file alone, and
                ;; functions-40.lisp keeps what it compiled against (a macro
                ;; probe kept its old expansion, measured).
                :serial t
                :components
                ((:file "package")
                 (:file "functions")
                 ;; F&O 4.0's map: functions (2026-09-21).
                 (:file "functions-40")))
               (:module "src/array"
                ;; :SERIAL, as src/fn and src/dom (2026-10-18): without it a
                ;; change to functions.lisp recompiles that file alone, and
                ;; functions-40.lisp keeps what it compiled against (a macro
                ;; probe kept its old expansion, measured).
                :serial t
                :components
                ((:file "package")
                 (:file "functions")
                 ;; F&O 4.0's array: functions (2026-09-21). array:slice
                 ;; is FN::XPATH-SLICE with a conversion on each end, as
                 ;; the REC defines it, so this loads after src/fn.
                 (:file "functions-40")))))

(asdf:defsystem #:cl-xml-vocabularies/xpath-eval
  :description "XPath 2.0/3.1 evaluator — environment + tree-walking eval over the list AST. Depends on the syntax stage (AST/parse) and the fn stage (function library + invoke-hook)."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on ((:require #:cl-xml-vocabularies)
               (:require #:cl-xml-vocabularies/xnum)
               (:require #:cl-xml-vocabularies/typed-math)
               (:require #:cl-xml-vocabularies/sequences)
               (:require #:cl-xml-vocabularies/types)
               #:cl-xml-vocabularies/typing-kernel ; static-type: occurrence algebra, seq join/concat, rule tables
               (:require #:cl-xml-vocabularies/coercion-kernel) ; ck:promotable-p — THE B.1 table, shared with the XSLT as= floor
               #:cl-xml-vocabularies/datetime
               (:require #:cl-xml-vocabularies/dom)
               (:require #:cl-xml-vocabularies/xsd)      ; instance-of / cast-as facet checks
               (:require #:cl-xml-vocabularies/xpath-syntax) ; parse: dynamic parse + AST contract
               #:cl-xml-vocabularies/xpath-fn     ; fn: function library + *function-invoke-hook*
               ;; corpus-cache: where the pinned tzdata (src/eval/tz.lisp) is cached
               #:cl-xml-vocabularies/corpora)
  :components ((:module "src/eval"
                ;; :SERIAL, as src/xsd (2026-10-20). The system's own
                ;; :serial orders its one module, not the files inside it:
                ;; without this, a change to environment.lisp recompiled
                ;; that file alone and eval.lisp kept the ENVIRONMENT
                ;; layout and inline accessors it had compiled (a probe
                ;; slot made eval.fasl's load refuse the redefinition,
                ;; measured). The listed order already had every measured
                ;; compile-time edge forward (structures, conditions,
                ;; specials, inline functions, one macro).
                :serial t
                :components
                ((:file "package")
                 (:file "spec-codes")
                 ;; Normative SENTENCES as declared data, the sibling of
                 ;; spec-codes' declared CODES. Checked against the local
                 ;; RECs by tools/spec-rule-conformance.lisp.
                 (:file "spec-rules")
                 ;; GENERATED (tools/fn-signatures.sh): every function
                 ;; signature F&O 3.1 declares, read out of its markup.
                 ;; The EXPECTED TYPE half of §3.1.5.2's function
                 ;; conversion rules — CONVERT-FN-VALUE in eval.lisp has
                 ;; always had the pipeline and never had the type.
                 ;; Loads BEFORE eval, which consults it.
                 (:file "fn-signatures-derived")
                 ;; GENERATED (tools/fn-signatures-40.sh): the same for
                 ;; F&O 4.0. It joined the build on 2026-09-21, when it
                 ;; got its first consumer — ENVIRONMENT's version gate
                 ;; derives the 4.0-only name set as the difference of
                 ;; this table and the one above, rather than from a
                 ;; hand-kept list. Until then it was tracked and gated
                 ;; for freshness but not loaded, which its own header
                 ;; says and which this line now falsifies.
                 (:file "fn-signatures-40-derived")
                 ;; GENERATED (tools/fn-records-40.sh): F&O 4.0's built-in
                 ;; nominal record types, read by BUILTIN-RECORD-ENTRIES
                 ;; (issue #20 call 1, 2026-10-19)
                 (:file "fn-records-40-derived")
                 (:file "ir-manifest")
                 ;; The shape column of the manifest above and a validator total
                 ;; over an IR tree (2026-09-17, step 0 of the Rust arc); the XSLT
                 ;; half is src/xslt/ir-shapes.lisp.
                 (:file "ir-shape")
                 (:file "environment")
                 (:file "eval")
                 ;; the XPath IR compiled to closures beside the interpreter,
                 ;; the doors' evaluation (internal record of 2026-12-02)
                 (:file "closures")
                 ;; F&O 4.0 §14.6, the element-to-map family (2026-10-12).
                 ;; Here and not in src/fn because a conversion plan's
                 ;; types go through CAST-VALUE, eval's one cast pipeline.
                 (:file "fn40-element-map")
                 ;; the civil time-zone database fn:civil-timezone reads: a
                 ;; TZif reader, a tz text-source reader and the source chain
                 ;; (Cloud1 TZ, issue #34, 2026-10-19)
                 (:file "tz")
                 ;; F&O 4.0's date/time additions (2026-10-12): here because
                 ;; fn:build-dateTime's value is made by APPLY-XS-CONSTRUCTOR.
                 (:file "fn40-datetime")
                 ;; the V queue (2026-10-12): names and node sets
                 (:file "fn40-names")
                 ;; the S queue (2026-10-14): schema components as records
                 (:file "fn40-schema-types")
                 ;; the S queue (2026-10-14): the processor's properties
                 (:file "fn40-system-properties")
                 ;; The OPTIONAL XPath 3.1 Static Typing Feature (§4.1):
                 ;; one pessimistic inference surface over the IR heads
                 ;; ir-manifest declares. Loads AFTER eval because the
                 ;; JUDGMENT already lives there — sequence-type-subtype-p
                 ;; and the F&O signature table — and only the INFERENCE
                 ;; is new. Inert unless *STATIC-TYPING-ENABLED*.
                 (:file "static-type")
                 ;; GENERATED (tools/stream-usages.sh): XSLT 3.0 §19.8.9's
                 ;; operand usages for every built-in function, read out of
                 ;; the markup. Loads BEFORE stream-type, which reads it.
                 (:file "stream-usages-derived")
                 ;; GENERATED (tools/stream-usages-40.sh): XSLT Streaming 4.0
                 ;; §12.9's, the same list; stream-type reads it under 4.0 (X41a)
                 (:file "stream-usages-40-derived")
                 ;; XSLT 3.0 §19 for expressions — posture × sweep as the
                 ;; typing kernel's third instantiation, over the same IR
                 ;; heads. After static-type: numeric predicates ask it.
                 (:file "stream-type")
               (:file "syntax")))))

;;; Facade over the three engine stages — one handle for consumers.
(asdf:defsystem #:cl-xml-vocabularies/xpath
  :description "XPath 2.0/3.1 engine facade — aggregates xpath-syntax + xpath-fn + xpath-eval."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :depends-on ((:require #:cl-xml-vocabularies/xpath-syntax)
               (:require #:cl-xml-vocabularies/xpath-fn)
               (:require #:cl-xml-vocabularies/xpath-eval)
               ;; F&O 4.0 §17.3's HTML functions and their parser, by
               ;; default since 2026-10-14 (David: `we should be fluent in
               ;; html5 and xhtml5 so bring it in by default'). HERE, in the
               ;; XPath facade, because fn:parse-html is an XPath function:
               ;; every host — XPath alone, XSLT, XQuery, and /impl above
               ;; them — has it. The parser stays behind its seam
               ;; (DOM:*HTML-PARSER*, src/dom/html-parser.lisp).
               #:cl-xml-vocabularies/html))

;;; Streaming evaluation over an event log. The architectural
;;; equation: full = f(streaming, static conveniences) — queries in
;;; the streamable fragment run as a bounded-state fold over events;
;;; the rest route through materialization (evaluate-hybrid). See
;;; narrative streamable-xpath-2026-08.
(asdf:defsystem #:cl-xml-vocabularies/xpath-stream
  :description "Streaming XPath over an event log — fragment classifier (spec-status communicated), stack-automaton fold, hybrid composition with the tree evaluator."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on (#:cl-xml-vocabularies/xpath   ; parser IR + static side of the hybrid
               (:require #:cl-xml-vocabularies/dom)     ; tree adapter + island materialization
               ;; typed-delivery uses the lexical classifier AND the
               ;; lexical-pattern table + tagged-alternation stepper
               ;; (stage C, 2026-08-20) directly. /regex and /datetime
               ;; both arrive transitively via /xsd and /xpath
               ;; respectively, but this file's own comments record
               ;; what transitive deps cost when they later move — so
               ;; each is declared where it is used.
               (:require #:cl-xml-vocabularies/xsd)
               (:require #:cl-xml-vocabularies/regex)
               #:cl-xml-vocabularies/datetime)
  :components ((:module "src/xpath-stream"
                :serial t
                :components ((:file "package")
                             ;; before xpath-stream: the fold calls it
                             (:file "typed-delivery")
                             ;; the COMPLETE half — see its header for
                             ;; why it is a separate file from the
                             ;; sound half it inverts.
                             (:file "reject-machine")
                             (:file "xpath-stream")
                             ;; after: it constructs xevents
                             (:file "scanner-source")))))

;;; ── The language layer, carved out of /impl 2026-07 (Phase 4). Each
;;;    is a front-end / composition language over the xpath engine; a
;;;    clean DAG (xslt→xpath; xquery→xpath+xslt; xpointer→xpath;
;;;    xinclude→xpointer). See narrative standalone-projects-2026-07 §14.
;;;    xslt is the compiler proper (patterns → ir → compiler.lisp).

;;; The COERCION KERNEL — XPath 3.1 §3.1.5.2 (function conversion
;;; rules) and F&O 3.1 appendix B.1 (promotion) as an algebra over
;;; atomic values, with the nine XML-shaped operations supplied by a
;;; HOST struct. Depends on /types only, which is itself XML-free, so
;;; tools/coercion-kernel-check.lisp runs cold with no engine loaded.
;;; The XSLT door (COERCE-ITEM-BY-PLAN) supplies the XSLT host and
;;; keeps the surface syntax; the judgment does not know it is being
;;; asked by XSLT. Narrative: memory/narrative/coercion-kernel-2026-09.md.
(asdf:defsystem #:cl-xml-vocabularies/coercion-kernel
  :description "XML-free coercion kernel — the function conversion rules and type promotion over a pluggable host."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on ((:require #:cl-xml-vocabularies/types)  ; xt: the atomic type spine, itself XML-free
               #:cl-xml-vocabularies/xnum   ; xn: the decimal struct PROMOTE-TO unwraps
               #:cl-xml-vocabularies/xdm-map) ; map(*): what an XDM map is
  :components ((:module "src/coercion-kernel"
                ;; :SERIAL, as src/eval (2026-10-20): the system's :serial
                ;; orders its one module, not these files. Measured,
                ;; host's COERCION-HOST structure (its HOST- accessors)
                ;; reaches convert.
                :serial t
                :components
                ((:file "package")
                 (:file "host")
                 (:file "convert")))))

(asdf:defsystem #:cl-xml-vocabularies/xslt
  :description "XSLT 3.0 processor — pattern matcher, IR, template/instruction compiler, result serializer. Compiles onto the xpath evaluator."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on ((:require #:cl-xml-vocabularies)         ; xsl: instruction vocabulary
               #:cl-xml-vocabularies/xpath   ; eval + fn + parser + substrate
               (:require #:cl-xml-vocabularies/dom)     ; nav: result-tree construction
               ;; No dom-stp, no cxml-stp, no fxml — since 2026-08-19. The result
               ;; tree is a piece document; the serialiser is PIECE-TO-XML-OCTETS;
               ;; the STP sink AND the fxml proxy serialiser were the optional
               ;; xslt-stp system until internal record of 2026-12-06 retired it (decision of 2026-12-06); a
               ;; caller wanting an STP tree copies the piece result out with
               ;; dom-stp's PIECE-MATERIALIZE-STP. tools/dependency-guard.lisp
               ;; asserts it.
               (:require #:cl-xml-vocabularies/xsd)     ; xsl:import-schema (schema-aware)
               (:require #:cl-xml-vocabularies/coercion-kernel) ; ck: the function conversion rules
               #:alexandria
               #:babel
               #:cl-ppcre
               #:named-readtables
               #:zip            ; result-delivery: zip archive parts
               #:flexi-streams)
  :components ((:module "src/xslt"
                :serial t
                :components
                ((:file "package")
                 (:file "vocabulary")   ; xsl-element-p + its compiler macro: must precede every caller
                 (:file "patterns")
                 (:file "ir")
                 ;; The shape column of +xslt-ir-heads+ and the operand forms that
                 ;; carry XPath inside instructions (2026-09-17).
                 (:file "ir-shapes")
                 (:file "builder")
                 (:file "templates")
                 (:file "instructions")
                 (:file "accumulators")
                 ;; The streamed doors: consuming operands over a
                 ;; stream-node pull (narrative/streamed-execution-2026-09).
                 (:file "streamed")
                 (:file "builtins")
                 (:file "compiler")
                 ;; XSLT 3.0 §19 at the XSLT level (2026-09-07): reads the
                 ;; compile state and the IR heads, so after compiler.
                 (:file "streamability")
                 ;; After compiler: names COMPILE-XSL-SORTS and the
                 ;; SORT-KEY-* functions in :implemented-by, which
                 ;; tools/sort-prose-guard.lisp resolves with FBOUNDP.
                 (:file "sort-notes")
                 (:file "attribute-models")
                 (:file "static-exclusion")
                 (:file "validate")
                 (:file "xslt")
                 ;; exsl:node-set, EXSLT common's one function here
                 ;; (decision of 2026-10-06, internal record of 2026-11-29): registered through the
                 ;; eval layer's function-library door when it loads.
                 (:file "exslt-common")
                 ;; Delivering secondary results to a URI — the outbound
                 ;; mirror of src/fn/uri-schemes.lisp: file and zip parts
                 ;; (result-document-resolver arc, 2026-09-16).
                 (:file "result-delivery")
                 ;; fn:transform (F&O 3.1 §16.3.2) — the engine behind
                 ;; the option map; after xslt.lisp's TRANSFORM.
                 (:file "fn-transform")))))

(asdf:defsystem #:cl-xml-vocabularies/compilation-report
  :description "OPTIONAL: the XSLT compilation report (internal record of 2026-12-11; decisions of 2026-12-11, 2026-12-11, 2026-12-11) — what the compiler decided about each component of a package (visibility, declared and resolved; the globals each body reads; every template rule's posture and sweep, declared or hypothetical) as a canonical XML document in urn:cl-xml-vocabularies:compilation-report (compilation-report.rnc), an architect's reference of tighten-only limits, and the check that observes the one against the other. OUTSIDE the compiler: it binds cl-xml-vocabularies/xslt:*compilation-observer*. Loaded by nothing in the default graph."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on (#:cl-xml-vocabularies/xslt
               #:cl-xml-vocabularies/relaxng
               #:uiop)
  :components ((:module "src/compilation-report"
                :serial t
                :components
                ((:static-file "compilation-report.rnc")
                 ;; the namespace, a package registered for its URI
                 (:file "vocabulary")
                 (:file "package")
                 ;; the writer: harvests the state the observer is handed
                 (:file "writer")
                 ;; the architect's reference: tighten-only, a looser child refused
                 (:static-file "reference.rnc")
                 (:file "reference")
                 ;; the check: an XSLT stylesheet the engine runs, observations only
                 (:static-file "check.xsl")
                 (:file "check")))))

(asdf:defsystem #:cl-xml-vocabularies/http
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "An OPTIONAL http: / https: scheme handler for the shared resolver, through the system curl. Loading registers nothing; (cl-xml-vocabularies/http:install) does. Loaded by nothing in the default graph, so no gate run touches the network."
  :depends-on (#:cl-xml-vocabularies/xpath-fn (:require #:cl-xml-vocabularies/dom) #:uiop)
  :components ((:module "src/http"
                :components ((:file "http-scheme")))))

(asdf:defsystem #:cl-xml-vocabularies/expath-binary
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "OPTIONAL: EXPath Binary 1.0 (http://expath.org/ns/binary) — loading it registers the module's 26 functions in the static context (eval:register-function-library); not loaded, a call is XPST0017 naming this system. Loaded by nothing in the default graph (docs/backlog/expath-extensions.xhtml)."
  :depends-on (#:cl-xml-vocabularies/xpath #:babel)
  :components ((:module "src/expath"
                :components ((:file "binary")))))

(asdf:defsystem #:cl-xml-vocabularies/expath-file
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "OPTIONAL, BEHIND TRUST: EXPath File 1.0 (http://expath.org/ns/file) — loading it registers the module's 35 functions in the static context, but each refuses (FODC0016) until cl-xml-vocabularies/dom:*trust-expath-file* is T or a sandbox directory; not loaded, a call is XPST0017 naming this system. Loaded by nothing in the default graph (docs/backlog/expath-extensions.xhtml)."
  :depends-on (#:cl-xml-vocabularies/xpath
               (:require #:cl-xml-vocabularies/xslt)   ; the serializer file:write / file:append use
               #:uiop #:babel)
  :components ((:module "src/expath"
                :components ((:file "file")))))

(asdf:defsystem #:cl-xml-vocabularies/xquery
  :description "XQuery 1.0/3.1 — orient-stage compose language over XML trees; s-xquery AST, evaluated via the xpath core and xslt constructor primitives."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on ((:require #:cl-xml-vocabularies)
               #:cl-xml-vocabularies/xpath   ; eval + fn + substrate
               (:require #:cl-xml-vocabularies/xslt)    ; xslt/builder constructor primitives
               (:require #:cl-xml-vocabularies/dom))
               ;; ▶ No cxml-stp since 2026-10-02. It was declared here, the
               ;; last engine system to have it, while the constructors built
               ;; STP nodes (a piece port was reverted on 2026-08-18: a piece
               ;; node could not be a parentless root). 0fc72010 built them
               ;; through the sink protocol with detached roots instead, and
               ;; this line and the package's STP nickname went with it
               ;; (narrative/stp-out-of-core-2026-10). dependency-guard asserts it.
  :components ((:module "src/xquery"
                :serial t
                :components
                ((:file "package")
                 (:file "ast")
                 (:file "eval")
                 ;; the S queue (2026-10-14): the validate expression as a function
                 (:file "fn40-xsd-validator")
                 (:file "xqueryx")
                 (:file "xqueryx-emit")
                 ;; The §2.1.1/§2.1.2 evaluation-context components as
                 ;; engine data. Pure data + queries, no dependency on
                 ;; the files above; it sits here because /xquery is the
                 ;; lowest system holding both of its subjects (the
                 ;; XQueryX contributors and the XQuery evaluator),
                 ;; while /eval's environment.lisp is a CONSUMER and so
                 ;; cannot host a table that describes it.
                 (:file "context-table")
                 ;; Context components computed FROM the XQueryX tree,
                 ;; one accessor per algebra. Pure functions of the
                 ;; tree — they consult no engine carrier, which is
                 ;; what makes them a specification the compiler can be
                 ;; checked against rather than a reading of it.
                 (:file "context-accessors")
                 ;; ─────────────────────────────────────────────────
                 ;; The READER: string-XQuery -> s-xquery, built from
                 ;; the specification's own grammar rather than from a
                 ;; reading of it. These four files are one pipeline
                 ;; and the order is the pipeline's order.
                 ;;
                 ;;   peg          what a production MEANS (hand, once)
                 ;;   notes        the seven named grammar notes, each
                 ;;                quoting its anchor (hand, seven times)
                 ;;   grammar-31   GENERATED from src/xquery/grammar-31.xml,
                 ;;                itself copied out of the REC's markup by
                 ;;                tools/xquery-grammar.xsl through bin/cl-xslt
                 ;;   actions      parse tree -> s-xquery, one entry per
                 ;;                production, each citing its number
                 ;;   reader       PARSE-XQUERY / EVALUATE-XQUERY
                 (:file "peg")
                 (:file "notes")
                 (:file "grammar-31")
                 ;;   grammar-40   GENERATED from src/xquery/grammar-40.xml, the
                 ;;                XQuery 4.0 draft's grammar; inert until a
                 ;;                production is adopted (peg.lisp, 2026-10-11)
                 (:file "grammar-40")
                 ;;   grammar-xpath-31  GENERATED from src/xquery/grammar-xpath-31.xml,
                 ;;                the XPath 3.1 REC's grammar by the same
                 ;;                stylesheet; read only under *GRAMMAR*
                 ;;                :XPATH-31 (internal record of 2026-10-28, 2026-10-28)
                 (:file "grammar-xpath-31")
                 ;;   grammar-xpath-40  GENERATED from src/xquery/grammar-xpath-40.xml,
                 ;;                the XPath 4.0 draft's grammar by the 4.0
                 ;;                stylesheet; a delta over grammar-xpath-31,
                 ;;                read only under *GRAMMAR* :XPATH-31 and :4.0
                 ;;                (internal record of 2026-10-28, 2026-10-28)
                 (:file "grammar-xpath-40")
                 ;;   grammar-xslt-patterns-30, -40  GENERATED from
                 ;;                src/xquery/grammar-xslt-patterns-30.xml and
                 ;;                -40.xml: XSLT 3.0 §5.5.2's pattern grammar and
                 ;;                the XSLT 4.0 draft's appendix E, laid over
                 ;;                XPath's; read only while *PATTERN-PRODUCTIONS*
                 ;;                is bound (internal record of 2026-10-29, 2026-10-29)
                 (:file "grammar-xslt-patterns-30")
                 (:file "grammar-xslt-patterns-40")
                 (:file "actions")
                 ;; What building against the REC established ABOUT the
                 ;; REC, each fact anchored to the spec anchor it
                 ;; answers to. The pipeline runs both ways and this is
                 ;; the return leg; tools/xquery-annotate.lisp renders
                 ;; it beside the specification's own prose.
                 (:file "findings")
                 (:file "reader")
                 ;; canonical IR -> XQuery text, the reader run backwards
                 ;; (arrow 3 of the self-consistency arc, S3P)
                 (:file "print")))))

(asdf:defsystem #:cl-xml-vocabularies/xquery-update
  :description "XQuery Update Facility 3.0 — an OPTIONAL extension of cl-xml-vocabularies/xquery: loading it turns it on. Off, the reader refuses update syntax XPST0003 naming this system (docs/backlog/xquery-update.xhtml)."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  ;; Depends on the system it extends and nothing the core needs; the core
  ;; owns the seams (the reader's grammar extensions and prolog readers,
  ;; EVAL:REGISTER-IR-EXTENSION, the query-extent wrappers) and names no
  ;; extension. The umbrella does not load it.
  :depends-on (#:cl-xml-vocabularies/xquery)
  :components ((:module "src/xquery-update"
                :serial t
                :components
                (;; the grammar delta; the extension is on from here
                 (:file "grammar")
                 ;; parse tree -> the facility's IR heads
                 (:file "actions")
                 ;; simple / updating, XQUF 3.0 §2.2 and §7: XUST0001 …
                 (:file "static")
                 ;; pending update lists: primitives, compatibility, apply
                 (:file "pul")
                 ;; the expressions, copy modify, the snapshot
                 (:file "eval")
                 ;; the update forms in XQueryX, written and read
                 ;; (XQUF 3.0 Appendix E, internal record of 2026-11-23)
                 (:file "xqueryx")))))

(asdf:defsystem #:cl-xml-vocabularies/xpointer
  :description "XPointer — URL-fragment locator language (framework + element() + xmlns() + xpointer() scheme hosted on XPath 3.1)."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on ((:require #:cl-xml-vocabularies)
               #:cl-xml-vocabularies/xpath   ; xpointer() scheme on the eval core
               (:require #:cl-xml-vocabularies/dom))
  :components ((:module "src/xpointer"
                :serial t
                :components
                ((:file "package")
                 (:file "parser")
                 (:file "id-source")
                 (:file "scheme-element")
                 (:file "scheme-xmlns")
                 (:file "scheme-xpointer")
                 (:file "resolver")))))

(asdf:defsystem #:cl-xml-vocabularies/xinclude
  :description "XInclude 1.0 (Second Edition) — XML composition via <xi:include>, fragments resolved through xpointer; xi:fallback + htmx rewrite."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on ((:require #:cl-xml-vocabularies)
               #:cl-xml-vocabularies/xpointer
               (:require #:cl-xml-vocabularies/dom)
               ;; the SHARED resolver (2026-09-27): a remote href, and
               ;; parse="text"'s decoding, go through fn:'s
               ;; RETRIEVE-RESOURCE / UNPARSED-TEXT-DECODE
               (:require #:cl-xml-vocabularies/xpath-fn)
               ;; NO fxml, and no /dom-fxml (internal record of 2026-11-25, decision of 2026-11-25): the
               ;; core reads with the engine's scaffold reader, builds the
               ;; result with its piece builder and serialises with its
               ;; serialiser, all in /dom. fxml was THE tree here from
               ;; 6e95a4e (2026-08-18) until then.
               ;; Declared 2026-08-30, having been used and unnamed:
               ;; ALEXANDRIA:STARTS-WITH-SUBSEQ in core.lisp (resolver.lisp
               ;; until internal record of 2026-11-25),
               ;; BABEL:STRING-TO-OCTETS in htmx-rewrite.lisp. Both
               ;; arrive through the base system anyway — which is the
               ;; whole reason it was possible not to notice.
               #:alexandria
               #:babel)
  :components ((:module "src/xinclude"
                :serial t
                :components
                ((:file "package")
                 ;; the engine core: each step a generic (internal record of 2026-11-25)
                 (:file "core")
                 ;; the XInclude 1.0 facade over it
                 (:file "resolver")
                 ;; F&O 4.0's xinclude option of fn:doc / fn:parse-xml, a
                 ;; facade asking the calling code's trust; installs
                 ;; FN::*XINCLUDE-HOOK* (internal record of 2026-11-26)
                 (:file "fn-option")
                 ;; a second policy over it
                 (:file "htmx-rewrite")
                 ;; a third: the lazy assembly (internal record of 2026-11-26)
                 (:file "lazy")
                 ;; which includes an edit touched, from its change
                 ;; records (internal record of 2026-12-04)
                 (:file "live")))))

;;; ── XLink 1.1 — element-type classification + the six statically-
;;;    checkable constraints (xlink-11-rules-extraction-2026-09). A
;;;    read-only classifier over nav:, like /xpointer, not a mutating
;;;    resolver like /xinclude — XLink defines attribute semantics on
;;;    arbitrary host-language elements, so there is no tree to splice.
(asdf:defsystem #:cl-xml-vocabularies/xlink
  :description "XLink 1.1 — element-type classification (simple/extended/locator/arc/resource/title/none), attribute accessors, and the six statically-checkable constraints."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on ((:require #:cl-xml-vocabularies)
               (:require #:cl-xml-vocabularies/dom)
               ;; the engine's URI machinery, reused rather than written
               ;; twice (internal record of 2026-10-30): the scheme test behind §5.5's "must
               ;; not be relative", fn:base-uri / fn:resolve-uri for §5.4's
               ;; XML Base resolution, the shared resolver and the trust
               ;; door for §5.1.5's linkbases
               #:cl-xml-vocabularies/xpath-fn)
  :components ((:module "src/xlink"
                :serial t
                :components
                ((:file "package")
                 (:file "xlink")))))

(asdf:defsystem #:cl-xml-vocabularies/zip-order
  :description "A zip archive's entries in archive order (local-header offset), never the zip library's hash-table order, which is the host's: insertion order on SBCL, not on Clozure CL (internal record of 2026-12-14). The one walk the archive layer, the zip: URI scheme, xsl:result-document's archive delivery and the editor share."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :depends-on (#:zip)
  :components ((:module "src/zip-order"
                :components ((:file "zip-order")))))

;;; ── OOXML (docx) — carved out of /impl 2026-07 (Phase 5). WordprocessingML
;;;    editing primitives + the archive/package layer (zip parts,
;;;    relationships, placeholder substitution). ENGINE-INDEPENDENT — no
;;;    XPath/XSLT (references only nav:/fxml/zip). docx loads before
;;;    archive so archive's navigator-delegation can reach docx:paragraph-
;;;    text (the "archive→docx" edge — internal to this system, so the
;;;    layering inversion is harmless; logged for a later invert). §15.
(asdf:defsystem #:cl-xml-vocabularies/ooxml
  :description "OOXML / docx — WordprocessingML editing + archive package layer (zip parts, relationships, placeholder substitution). Engine-independent."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on (#:cl-xml-vocabularies
               (:require #:cl-xml-vocabularies/dom)     ; nav: navigator-delegation
               (:require #:cl-xml-vocabularies/dom-fxml) ; backend: fxml.dom parts
               #:fxml                        ; fxml.dom
               #:zip
               #:cl-xml-vocabularies/zip-order ; entries in archive order (internal record of 2026-12-14)
               #:babel
               #:flexi-streams
               #:alexandria
               #:cl-ppcre)
  :components ((:module "src/docx"
                :serial t
                :components
                ((:file "package")
                 (:file "paragraphs")
                 (:file "splice")))
               (:module "src/archive"
                :serial t
                :components
                ((:file "package")
                 (:file "classes")
                 (:file "zip-source")
                 (:file "parts")
                 (:file "relationships")
                 (:file "save")
                 (:file "placeholders")
                 (:file "substitute")
                 (:file "navigator-delegation")))))

;;; ── CL Code DOM — carved out of /impl 2026-07 (Phase 6). A CONSUMER
;;;    above the engine: represents CL source as an s-xml-shaped tree and
;;;    runs XPath over it (code-query) plus structural edit/refactor ops.
;;;    Depends on the xpath engine; not part of it. §16.
(asdf:defsystem #:cl-xml-vocabularies/code-dom
  :description "CL Code DOM — CL source as a navigable s-xml-shaped tree; code-query (XPath over code) + structural edit/refactor operations."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on ((:require #:cl-xml-vocabularies)
               (:require #:cl-xml-vocabularies/dom)     ; nav:
               #:cl-xml-vocabularies/xpath   ; xeval: code-query runs XPath over the code DOM
               #:cl-xml-vocabularies/source-parse) ; the builder reads source lexically, not with READ
  :components ((:module "src/code-dom"
                ;; :SERIAL, as src/xsd and src/eval (2026-10-20): the
                ;; system's :serial orders its one module, not these
                ;; files. Measured, nodes' classes reach every later file
                ;; and projection's *LOSSLESS* / *NODE-PN* reach builder.
                :serial t
                :components
                ((:file "package")
                 (:file "nodes")
                 (:file "projection") ; PLAY: the code DOM as a projection over the file (play/cdom-lossless)
                 (:file "builder")
                 (:file "serializer")
                 (:file "splice")     ; an edit's output: the file's text, only its span replaced
                 (:file "edit")
                 (:file "refactor")))))

;;; ── RDF / SPARQL — the graph branch, carved out of /impl 2026-07
;;;    (Phase 7). rdf is the XML-package-INDEPENDENT graph base (only
;;;    fxml/cxml-stp for RDF/XML syntax). sparql rides on rdf + the
;;;    xpath value engine (the parked knot §9: FILTER/BIND reuse
;;;    parse-xpath / eval-xpath-ir). Packaging-only — parked SPARQL code
;;;    untouched. §17.
(asdf:defsystem #:cl-xml-vocabularies/rdf
  :description "RDF 1.1 — graph data model + syntaxes (N-Triples, Turtle, RDF/XML) + RDFS + OWL 2 RL entailment. The graph-branch base; independent of the XML vocabulary packages."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  ;; NO cxml-stp. The RDF/XML reader walks a DOM, and since 2026-08-18
  ;; that DOM is OURS — `nav:parse-xml` over the scaffold reader, read
  ;; through the navigator protocol. Nothing under src/rdf/ references
  ;; cxml-stp any more (measured by xref over the STP symbols, not by
  ;; grep), so the dependency goes with it.
  ;;
  ;; ▶ This line is the point of the exercise. Removing call sites is
  ;; reversible by accident; removing the DEPENDENCY means the next
  ;; STP call under src/rdf/ fails to compile rather than quietly
  ;; working because some other system happened to load the library.
  :depends-on (#:fxml                  ; RDF/XML SAX parse
               #:cl-xml-vocabularies/dom)
  :components ((:module "src/rdf"
                :serial t
                :components
                ((:file "package")
                 (:file "data-model")
                 (:file "ntriples")
                 (:file "turtle")
                 (:file "rdfxml")
                 (:file "rdfs")
                 ;; OWL 2 RL entailment — Phase 2.1 (SymmetricProperty +
                 ;; inverseOf). Loads after rdfs.lisp because owl-rl
                 ;; saturation calls rdfs-saturation-pass directly (OWL
                 ;; 2 RL subsumes RDFS per W3C Profiles §4.3).
                 (:file "owl-rl")))))

(asdf:defsystem #:cl-xml-vocabularies/sparql
  :description "SPARQL 1.1 query + update over the RDF data model. FILTER/BIND expressions reuse the XPath value engine (parse-xpath / eval-xpath-ir) — the shared value layer, not XML structure (§9)."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on ((:require #:cl-xml-vocabularies)         ; com.afluentlife.fn namespace pkg
               (:require #:cl-xml-vocabularies/rdf)
               #:cl-xml-vocabularies/xpath   ; eval + parser (FILTER/BIND) + fn impls
               (:require #:cl-xml-vocabularies/typed-math)
               (:require #:cl-xml-vocabularies/types)
               #:cl-xml-vocabularies/datetime
               (:require #:cl-xml-vocabularies/xnum)
               #:babel
               #:ironclad                    ; SPARQL 1.1 hash builtins (SHA1/256, MD5)
               #:fxml)
  :components ((:module "src/sparql"
                :serial t
                :components
                ((:file "package")
                 (:file "ast")
                 (:module "dispatch"
                  :serial t
                  :components
                  ((:file "equality")
                   (:file "rdf-compare-table")
                   (:file "ebv")))
                 (:file "builtins")
                 (:module "eval"
                  :serial t
                  :components
                  ((:file "eval")
                   (:file "algebra")
                   (:file "update")))
                 (:file "results")
                 (:file "solution-compare")
                 (:module "parser"
                  :serial t
                  :components
                  ((:file "main")
                   (:file "token-rewriter")
                   (:file "token-rewriter-rules")))))))

;;; /impl is now a pure UMBRELLA (Phase 7, §17): every module has been
;;; carved into its own system. It depends-on the whole XML stack +
;;; rdf/sparql so existing consumers (test, form-schema, web, code-tools)
;;; keep loading everything by depending on /impl. It has no components
;;; of its own. Kept named /impl for compatibility; the intended public
;;; name is `cl-xml`.
(asdf:defsystem #:cl-xml-vocabularies/impl
  :description "Umbrella — the full XML engine (xpath + xslt/xquery/xpointer/xinclude + ooxml + code-dom + rdf/sparql). The load-everything handle for existing consumers."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on (#+sbcl (:require "sb-introspect") ; src/fn/sequences: function-lambda-list (compile+load); SBCL's alone (internal record of 2026-12-12)
               #:cl-xml-vocabularies/xpath ; XPath engine facade (syntax + fn + eval); transitively brings xdm-core substrate
               ;; Language layer extracted 2026-07 (§14); /impl stays the
               ;; umbrella so existing consumers keep loading the whole
               ;; engine by depending on /impl.
               (:require #:cl-xml-vocabularies/xslt)
               (:require #:cl-xml-vocabularies/xquery)
               (:require #:cl-xml-vocabularies/xpointer)
               (:require #:cl-xml-vocabularies/xinclude)
               (:require #:cl-xml-vocabularies/xlink) ; element-type classification + constraints (xlink-11-rules-extraction-2026-09)
               (:require #:cl-xml-vocabularies/ooxml) ; docx/archive (engine-independent); kept under the umbrella so form-schema/web still load it via /impl
               (:require #:cl-xml-vocabularies/code-dom) ; CL Code DOM consumer; kept under the umbrella (loads via /impl as before §16)
               (:require #:cl-xml-vocabularies/rdf) ; graph branch (§17); code-tools reaches rdf/sparql via /impl
               (:require #:cl-xml-vocabularies/sparql)
               (:require #:cl-xml-vocabularies/xsd) ; XPath ↔ XSD facet integration
               (:require #:cl-xml-vocabularies/regex) ; pluggable regex backends
               #:cl-ppcre
               #:cl-ppcre-unicode
               #:named-readtables
               #:yacc
               #:fxml
               ;; No cxml-stp (2026-10-02, narrative/stp-out-of-core-2026-10):
               ;; no file this umbrella compiles reads STP, and nothing in its
               ;; closure declares cxml-stp: /xquery, the engine's last STP
               ;; user, dropped its own line the same day (0fc72010f), its
               ;; constructors building pieces. internal record of 2026-12-06 measured it: a cold
               ;; image of the umbrella holds no CXML-STP package. A caller
               ;; reading STP trees loads dom-stp.
               #:zip
               #:babel
               #:ironclad
               #:flexi-streams)
  :components (
               ;; src/{atomic-types,protocol,datetime,types,collation}
               ;; extracted 2026-07 → the xdm-core substrate (§10-§12).
               ;; src/{math,fn,map,array,parser,eval} extracted 2026-07
               ;; → the xpath engine (xpath-syntax/xpath-fn/xpath-eval,
               ;; §13); pulled in via the /impl → xpath dep above.
               ;; src/dom moved to its own system (cl-xml-vocabularies/dom)
               ;; — pulled in transitively via /xsd → /dom. Step B latent
               ;; bug fix (commit TBD): /xsd's symbol-walker uses nav:*
               ;; generics but couldn't declare the dep when /dom lived
               ;; here (would have created a /xsd → /impl cycle).
               ;; src/{docx,archive} extracted 2026-07 → cl-xml-vocabularies/ooxml
               ;; (engine-independent, §15); reached via /impl→ooxml above.
               ;; src/regex moved to its own system
               ;; (cl-xml-vocabularies/regex) 2026-04.
               ;; src/{math,fn,map,array,parser,eval} extracted 2026-07
               ;; → the xpath engine stages (§13); reached via /impl→xpath.
               ;; src/code-dom extracted 2026-07 → cl-xml-vocabularies/code-dom
               ;; (consumer above the engine, §16); reached via /impl→code-dom.
               ;; src/{xslt,xquery,xpointer,xinclude} extracted 2026-07
               ;; → their own systems (§14); reached via /impl's
               ;; depends-on above (umbrella).
               ;; src/rdf and src/sparql extracted 2026-07 → their own
               ;; systems cl-xml-vocabularies/{rdf,sparql} (§17); reached
               ;; via /impl's depends-on above. /impl now has NO modules
               ;; of its own — it is a pure umbrella.
               ))

(asdf:defsystem #:cl-xml-vocabularies/relaxng
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "RELAX NG validation (OASIS Committee Specification, 3 December
   2001; specs/relaxng-spec-20011203.xml): §4 simplification and §7
   restrictions to a simple pattern graph, validated by derivatives (James
   Clark's algorithm); datatypes from the built-in library and, for XSD,
   this engine's own XPath. Tested by test/relaxng/driver.lisp against
   James Clark's spectest.xml."
  :depends-on ((:require #:cl-xml-vocabularies/dom) #:cl-xml-vocabularies/xpath)
  :components ((:module "src/relaxng"
                :serial t
                :components ((:file "package")
                             (:file "datatypes")
                             (:file "patterns")
                             (:file "simplify")
                             ;; the compact syntax, read by translation to XML
                             (:file "compact")))))

(asdf:defsystem #:cl-xml-vocabularies/schematron
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "ISO Schematron: a schema compiled to an XSLT 3.0 stylesheet by
   three stylesheets (include, expand, compile) run on this engine; the
   generated stylesheet reports in SVRL. Tested by test/schematron/driver.lisp
   against the Schematron conformance suite."
  :depends-on (#:cl-xml-vocabularies/impl)
  :components ((:module "src/schematron"
                :serial t
                :components ((:file "package")
                             (:file "schematron")
                             (:static-file "include.xsl")
                             (:static-file "expand.xsl")
                             (:static-file "compile.xsl")))))

(asdf:defsystem #:cl-xml-vocabularies/source-parse
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "Lisp source as TEXT: the standard syntax parsed lexically,
   never interning and never consulting a package, so the result is a
   function of the text and not of the reading image. Every node carries
   its character span; comments are nodes at every depth. The raw-source
   projection of the spec-citation graph. Plain CL, no dependencies."
  :components ((:module "src/source-parse"
                :serial t
                :components ((:file "package")
                             (:file "parse")))))

(asdf:defsystem #:cl-xml-vocabularies/corpora
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "The external test corpora as a service: CORPUS-ROOT
   resolves a corpus named in data/corpora.sexp to its digest-checked,
   read-only cache (tools/corpus.sh fills it). No dependencies, so it
   loads on a tree where the engine does not."
  :components ((:module "tools"
                :components ((:file "corpus-cache")))))

(asdf:defsystem #:cl-xml-vocabularies/spec-copies
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "Is this tree's copy of a specification here? SPEC-COPIES:
   COPY-PRESENT-P, by spec-cache key (data/spec-cache.sexp), the one
   predicate a gate cell asks before it reads specs/ — the public snapshot
   carries none (internal record of 2026-12-01) — and the skip's reason naming the copy. No
   dependencies, so it loads on a tree where the engine does not."
  :components ((:module "tools"
                :components ((:file "spec-copies")))))

;;; F&O 4.0 §17.3's front door, fn:parse-html and fn:html-doc (the H queue,
;;; 2026-10-14). Its own system because it brings an HTML parser: the
;;; functions reach one only through DOM:PARSE-HTML-DOCUMENT (the seam,
;;; src/dom/html-parser.lisp), and the parser in use is dom-html5's
;;; cl-html5-parser backend. Loaded by default through the XPath facade
;;; (cl-xml-vocabularies/xpath) since the H2 queue.
(asdf:defsystem #:cl-xml-vocabularies/html
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "fn:parse-html and fn:html-doc over the HTML-parser seam. Part of the XPath facade."
  :depends-on (#:cl-xml-vocabularies/xpath-fn (:require #:cl-xml-vocabularies/xpath-eval)
               #:cl-xml-vocabularies/dom-html5)
  :components ((:module "src/fn"
                :components ((:file "fn40-html")))))

;;; THE NETWORK STACK (internal record of 2026-12-17, David #54: "Selvedge uses xml-vocabularies
;;; so the network stack could (live here) | (managed from here) and selvedge
;;; still has all it needs"). Grown inside selvedge as cl-selvedge-quic,
;;; -http, -http2 and -http3, imported with their history under src/net/.
;;; Each knows nothing of the engine: QUIC (RFC 9000-9002, 9221), TLS 1.3
;;; (RFC 8446), X.509, RSA and PKI (RFC 5280, 8017, 9525) on ironclad alone;
;;; HTTP's semantics (RFC 9110) on nothing; HTTP/2 (RFC 9113, HPACK RFC 7541)
;;; and HTTP/3 (RFC 9114, QPACK RFC 9204) on those. Every rule is cited to its
;;; RFC section, and the RFCs are in src/net/quic/specs/. The sockets are
;;; kept apart (net-quic-endpoint, net-http2-server) so the protocols depend
;;; on ironclad alone. Loaded by nothing in the default graph. The old names
;;; (cl-selvedge-*, selvedge-*) are transition systems beside each directory's
;;; sources, each loading only its new one. Tests: cl-xml-vocabularies-tools.asd.
(asdf:defsystem #:cl-xml-vocabularies/net-quic
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "QUIC (RFC 9000, 9001, 9002, 9221), TLS 1.3 (RFC 8446), X.509, RSA and PKI (RFC 5280, 8017, 9525) in Lisp, on ironclad alone."
  :pathname "src/net/quic"
  :depends-on (#:ironclad)
  :components ((:module "src"
                :serial t
                :components
                ((:file "package")
                 (:file "octets")
                 ;; RFC 9000 §16
                 (:file "varint")
                 ;; RFC 9000 §17.1, Appendix A.2, A.3
                 (:file "packet-number")
                 ;; RFC 5869, RFC 8446 §7.1, RFC 8439
                 (:file "crypto")
                 ;; RFC 9001 §5
                 (:file "protection")
                 ;; RFC 9000 §1.3's notation, interpreted
                 (:file "layout")
                 ;; RFC 9000 §12.4, §19; RFC 9221 §4
                 (:file "frames")
                 ;; RFC 9000 §17, §12.2
                 (:file "packets")
                 ;; RFC 9000 §18
                 (:file "params")
                 ;; RFC 8446, the subset a QUIC server needs
                 (:file "tls")
                 ;; a certificate's key read, a self-signed one written
                 (:file "x509")
                 ;; RFC 8017: RSA signatures verified
                 (:file "rsa")
                 ;; RFC 5280, RFC 9525: a server's certificates trusted
                 (:file "pki")
                 ;; RFC 9000 §2, §3: streams
                 (:file "streams")
                 ;; RFC 9001: a server's side of a connection, its handshake
                 (:file "connection")
                 ;; RFC 9002: loss detection
                 (:file "recovery")
                 ;; RFC 9001: a client's side, its handshake
                 (:file "client")))))

(asdf:defsystem #:cl-xml-vocabularies/net-quic-endpoint
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "A UDP socket serving QUIC connections: SBCL's sockets, kept apart so the protocol depends on ironclad alone."
  :pathname "src/net/quic"
  :depends-on (#:cl-xml-vocabularies/net-quic (:require #:sb-bsd-sockets))
  :components ((:module "src" :components ((:file "endpoint")))))

(asdf:defsystem #:cl-xml-vocabularies/net-http
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "HTTP semantics (RFC 9110): requests, responses, fields, methods and status codes, shared by HTTP/2 and HTTP/3; Structured Fields (RFC 9651) and priorities (RFC 9218)."
  :pathname "src/net/http"
  :components ((:module "src"
                :serial t
                :components
                ((:file "package")
                 ;; RFC 9110 §5-§9, §15: messages and what they hold
                 (:file "messages")
                 ;; RFC 9651: Structured Fields, a Dictionary's part
                 (:file "structured")
                 ;; RFC 9218: priorities, and the order responses are sent in
                 (:file "priority")))))

(asdf:defsystem #:cl-xml-vocabularies/net-http2
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "HTTP/2 (RFC 9113) and HPACK (RFC 7541), TLS 1.3's record layer over TCP, and APNs' provider token (RFC 7515, 7518, 7519), on net-quic and net-http."
  :pathname "src/net/http2"
  ;; net-quic the trunk (ironclad); net-http reaches nothing beyond (the trunk rule)
  :depends-on (#:cl-xml-vocabularies/net-quic (:require #:cl-xml-vocabularies/net-http))
  :components ((:module "src"
                :serial t
                :components
                ((:file "package")
                 ;; RFC 7541
                 (:file "hpack")
                 ;; RFC 9113 §4, §6, §7
                 (:file "frames")
                 ;; RFC 9113 §3-8: a server's side of a connection
                 (:file "connection")
                 ;; RFC 8446 over TCP: the record layer
                 (:file "tls")
                 ;; RFC 9113: a client's side of a connection
                 (:file "client")
                 ;; RFC 7515, 7518, 7519: APNs' provider token and fields
                 (:file "apns")))))

(asdf:defsystem #:cl-xml-vocabularies/net-http2-server
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "HTTP/2 connections over TCP, a server's and a client's link over TLS: SBCL's sockets, kept apart so the protocol depends on net-quic alone."
  :pathname "src/net/http2"
  :depends-on (#:cl-xml-vocabularies/net-http2 (:require #:sb-bsd-sockets))
  :components ((:module "src" :serial t :components ((:file "server")
                                                     ;; a client's connection over TLS
                                                     (:file "link")))))

(asdf:defsystem #:cl-xml-vocabularies/net-http3
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "HTTP/3 (RFC 9114) and QPACK (RFC 9204) over net-quic, carrying net-http's requests and responses."
  :pathname "src/net/http3"
  ;; net-quic-endpoint the trunk (net-quic's ironclad, and the sockets); the
  ;; rest reach nothing beyond it (the trunk rule)
  :depends-on ((:require #:cl-xml-vocabularies/net-quic) #:cl-xml-vocabularies/net-quic-endpoint
               (:require #:cl-xml-vocabularies/net-http) (:require #:cl-xml-vocabularies/net-http2))
  :components ((:module "src"
                :serial t
                :components
                ((:file "package")
                 ;; RFC 9204
                 (:file "qpack")
                 ;; RFC 9114: frames, fields, a connection's session, the
                 ;; server and the client
                 (:file "frames")
                 (:file "fields")
                 (:file "session")
                 (:file "server")
                 (:file "client")))))

;;; Umbrella system — loads all known XML vocabularies
(asdf:defsystem #:cl-xml-vocabularies/all
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "All registered XML vocabularies: XPath/XSchema + SVG, XHTML5, MathML"
  :depends-on (#:cl-xml-vocabularies
               ;; the vocabulary family, renamed together cl-xmlns-*
               ;; (decision of 2026-11-30, internal record of 2026-12-01): Quicklisp's cl-svg is an
               ;; unrelated library
               #:cl-xmlns-svg
               #:cl-xmlns-xhtml5
               #:cl-xmlns-mathml))

;;; THE TIERS (proposal, branch play/afl-tiers; docs/dependency-map.md). This
;;; file is the USER SURFACE. The development tooling (tests, the gate's
;;; instruments, the code and citation tools, the graph oracle harness) is
;;; defined in cl-xml-vocabularies-tools.asd, so that every
;;; cl-xml-vocabularies/X name still resolves through this file.
;;; Definitions only: nothing in it is loaded, and none of its dependencies
;;; is needed, until one of its systems is asked for. The optional CONTRIB
;;; systems (the Clack endpoint, the lwcells navigator, the form schema) are
;;; named cl-xml-vocabularies-contrib/X since internal record of 2026-12-03 (decision of 2026-12-03):
;;; ASDF and a dist's index find them through cl-xml-vocabularies-contrib.asd
;;; itself, and this file does not read it.
;;;
;;; READ ON DEMAND, NOT AS THIS FILE IS READ (internal record of 2026-12-02, decision of 2026-12-02). A
;;; dist indexes a repository by reading each .asd and keeping the systems
;;; registered while it is read whose primary name is the file's name
;;; (Ultralisp's quickdist, GET-SYSTEMS): read from here eagerly, the 35 tier
;;; systems were offered by the dist beside the user surface. So the tools
;;; tier is read the first time ASDF is asked for a secondary
;;; cl-xml-vocabularies/X it has not registered — the search function below
;;; (the ASDF manual, "Controlling where ASDF searches for systems") — every
;;; name unchanged, and (asdf:load-system "cl-xml-vocabularies/test") works
;;; as before. docs/dist-readiness.md says what each dist sees.
(defparameter *cl-xml-vocabularies-tier-files*
  (mapcar (lambda (tier) (merge-pathnames tier (or *load-truename* *compile-file-truename*)))
          '("cl-xml-vocabularies-tools.asd")))

(defun cl-xml-vocabularies-tier-search (name)
  "ASDF search function: asked for a secondary cl-xml-vocabularies/X that is
   not registered, read the tier files (once: cl-xml-vocabularies/test, a
   tools-tier system, registered says they were read) and answer X's system
   if they define it. Anything else is NIL, and ASDF's other searches go on."
  (let ((name (asdf:coerce-name name)))
    (when (and (string= (asdf:primary-system-name name) "cl-xml-vocabularies")
               (string/= name "cl-xml-vocabularies")
               (not (asdf:registered-system name))
               (not (asdf:registered-system "cl-xml-vocabularies/test")))
      (dolist (tier *cl-xml-vocabularies-tier-files*)
        (asdf:load-asd tier))
      (asdf:registered-system name))))

;;; FIRST in the list: ASDF's own searches answer a secondary name with its
;;; primary's .asd (this file), which defines no tier system, and stop there.
(pushnew 'cl-xml-vocabularies-tier-search asdf:*system-definition-search-functions*)
