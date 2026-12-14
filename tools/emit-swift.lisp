;;;; tools/emit-swift.lisp — emit Swift source from the engine's
;;;; declared data.
;;;;
;;;; Usage (cold image):
;;;;   sbcl --non-interactive --load ~/quicklisp/setup.lisp \
;;;;        --eval '(load "tools/emit-swift.lisp")' \
;;;;        --eval '(cl-xml-vocabularies/swift-emit:emit-all)'
;;;;   ;; and to check committed output is current:
;;;;   --eval '(cl-xml-vocabularies/swift-emit:check-drift)'
;;;;
;;;; Same invocation convention as tools/verify-everything.lisp: an
;;;; explicit run form, deliberately no auto-run on load.
;;;;
;;;; WHAT THIS IS FOR
;;;;
;;;; The Swift target is a hybrid — a small hand-written kernel plus
;;;; large surfaces generated from here, because those surfaces are
;;;; already DECLARED DATA in this image (the casting matrix, the
;;;; argument conventions, the law tables) and re-typing them by hand
;;;; into another language is how two implementations start
;;;; disagreeing.
;;;;
;;;; This is a DEVELOPMENT-TIME step. Its output is committed to the
;;;; Swift repo like any other source; the Swift package must build
;;;; with only a Swift toolchain, so this is never an SPM build
;;;; plugin.
;;;;
;;;; ON NOT PRETTIFYING
;;;;
;;;; Emitted Swift identifiers are a MECHANICAL kebab->camel transform
;;;; of the CL keywords, so `:STRING-F` becomes `stringF` and
;;;; `:ANY-URI` becomes `anyUri` — not `stringFamily`, not `anyURI`.
;;;; Prettifying would mean the generator encoding judgments about
;;;; naming, and those judgments are exactly what drifts away from the
;;;; source it is supposed to track. The raw CL spelling travels with
;;;; every case as its rawValue, so the mapping back is never lost.

(unless (find-package "CL-XML-VOCABULARIES/EVAL")
  (asdf:load-system "cl-xml-vocabularies/impl"))

(defpackage #:cl-xml-vocabularies/swift-emit
  (:nicknames #:swift-emit)
  (:use #:cl)
  (:export #:emit-all #:check-drift #:*emitter-version* #:*default-output-root*))

(in-package #:cl-xml-vocabularies/swift-emit)

(defparameter *emitter-version* 6
  "Bumped when the emitted SHAPE changes (not when the data does).
   Travels in every banner so a generated file states which emitter
   produced it. 2 (internal record of 2026-10-30 S2, 2026-10-30): FunctionTable.Row's
   `language' and the FunctionTable.Language enum. 3 (internal record of 2026-11-06 S2,
   internal record of 2026-11-05 Q9, Swift plan-0094 S3): the signature rows naming a map or
   an array, as SequenceType.ItemType's .map(key:value:) and .array(_:)
   (RENDERABLE-SEQUENCE-TYPE-P). 4 (internal record of 2026-11-06; David, internal record of 2026-11-06 Q1 and Q2;
   Swift plan-0100 Q3): every signature key is `prefix:local#arity' and a
   variadic rule's `prefix:local' (SIGNATURE-KEY), in the 3.1 and the 4.0
   tables alike; each table carries the keys it leaves out with their
   reasons (leftOut, UNRENDERABLE-REASONS); the 4.0 index carries map:,
   array:, math: and xs:; xnode() renders as the ports' node and a 4.0
   node() (a GNode test) is left out; a kind test's name is kept
   (.namedNode). 5 (internal record of 2026-11-09; David, Rust plan-0134 Q1 and Swift plan-0133
   Q4): the 3.1 index carries F&O 3.1's map:, array: and math: rows and
   fn:error (.noneType), from FO31-SIGNATURE-ENTRIES; every 4.0 key is
   carried, in SequenceType.ItemType's .choice([ItemType]),
   .enumeration([String]), .namedRecord(QName), .gnode,
   .jnode(root:value:) and .mapKeyed(key:value:); byID covers every
   namespace of the index; fn:snapshot#0/#1's undeclared hand types and the
   function table's arities no static context has
   (STATIC-CONTEXT-ARITY-P) are dropped. 6 (internal record of 2026-12-12, decision of 2026-12-12; Swift
   plan-1048 item 4): CaseMapping.generated.swift, the case tables and full
   case folding at the owned Unicode version (EMIT-CASE-MAPPING, from
   CASE-MAPPING-TABLES, which emit-rust prints too).")

(defparameter *default-output-root*
  (merge-pathnames "swift-xml-vocabularies/Sources/XDMGenerated/"
                   (asdf:system-source-directory "cl-xml-vocabularies"))
  "Where generated Swift lands. A nested, parent-ignored checkout —
   absent in most environments, which CHECK-DRIFT must tolerate.")

;;; ===================================================================
;;; Helpers
;;; ===================================================================

(defun engine-revision ()
  "The engine's git SHA in its first 8 hex digits (git lengthens it only
   if 8 are ambiguous among the checkout's objects — not met at 8 here),
   or \"unknown\" outside a checkout. A FIXED length (internal record of 2026-10-30 S3, Rust
   plan-0049 F5): bare
   `--short' is as long as the host's core.abbrev and object count make
   it, so two hosts could print one revision two ways into the same
   banner. Every emitter and exporter that names the engine's revision
   reads it here (emit-rust, the Rust stylesheet printer and ratchet, the
   grammar JSON, the export manifest)."
  (handler-case
      (string-trim '(#\Newline #\Space)
                   (uiop:run-program
                    (list "git" "-C"
                          (namestring (asdf:system-source-directory
                                       "cl-xml-vocabularies"))
                          "rev-parse" "--short=8" "HEAD")
                    :output :string))
    (error () "unknown")))

(defparameter *char-names*
  '((#\* . "Star") (#\+ . "Plus") (#\? . "Optional") (#\! . "Bang")
    (#\/ . "Slash") (#\= . "Equal") (#\< . "Lt") (#\> . "Gt"))
  "Characters legal in a CL keyword but not in a Swift identifier.
   Spelled out rather than dropped, so `:ITEM*` and a hypothetical
   `:ITEM` cannot collapse onto the same Swift case.")

(defun camel (name)
  "Mechanical kebab->lowerCamelCase. `\"ANY-URI\"` => `\"anyUri\"`."
  (let ((parts (remove "" (uiop:split-string (string-downcase name) :separator "-")
                       :test #'string=)))
    (if (null parts)
        "x"
        (format nil "~a~{~a~}"
                (first parts)
                (mapcar #'string-capitalize (rest parts))))))

(defun swift-identifier (name)
  "CAMEL, then made legal as a Swift identifier.

   This is sanitisation, not prettification — the difference being
   that the output would not COMPILE without it. `:ITEM*` camelises to
   `item*`, which is not an identifier; it becomes `itemStar`."
  (let ((out (make-string-output-stream)))
    (loop for ch across (camel name)
          do (cond ((or (alphanumericp ch)) (write-char ch out))
                   ((assoc ch *char-names*)
                    (write-string (cdr (assoc ch *char-names*)) out))
                   (t (write-string "X" out))))
    (let ((s (get-output-stream-string out)))
      (if (and (plusp (length s)) (digit-char-p (char s 0)))
          (concatenate 'string "n" s)
          s))))

(defun check-distinct (names context)
  "Refuse to emit colliding case names.

   The emitter's first run produced BOTH `case atomic` and
   `case atomic(String)` in one enum — two different CL shapes
   mapping onto one Swift name. Swift would have rejected it; better
   that the generator does, with the source names in hand."
  (let ((seen (make-hash-table :test 'equal)))
    (dolist (n names)
      (when (gethash n seen)
        (error "swift-emit: ~a would emit duplicate case ~s" context n))
      (setf (gethash n seen) t)))
  names)

(define-condition empty-raw-enum (error)
  ((name :initarg :name :reader empty-raw-enum-name))
  (:report (lambda (c stream)
             (format stream "swift-emit: ~a would emit an enum with a raw type and no cases, ~
                             which swiftc refuses (\"an enum with no cases cannot declare a ~
                             raw type\")"
                     (empty-raw-enum-name c))))
  (:documentation "Signalled by CHECK-RAW-ENUM-CASES (internal record of 2026-10-31 S3)."))

(defun check-raw-enum-cases (names context)
  "Refuse to emit an enum with a raw type and no cases, as CHECK-DISTINCT
   refuses duplicate cases: `enum X: String, … {' `}' is not Swift — swiftc
   5.7.2, \"an enum with no cases cannot declare a raw type\" (measured in
   internal record of 2026-10-31 S1 and internal record of 2026-10-31 S3). CastFamily and WhitespaceFacet print
   their cases from engine tables that are never empty today, so the
   emitter is where an empty one must stop. Signals EMPTY-RAW-ENUM naming
   CONTEXT, with a CONTINUE restart that prints the empty enum anyway — for
   a caller that asks for it, such as a pin rendering an empty world;
   EMIT-ALL and CHECK-DRIFT do not ask. Returns NAMES. CL internal record of 2026-10-31 Q4 and
   R3."
  (when (null names)
    (cerror "Print the empty enum anyway." 'empty-raw-enum :name context))
  names)

(defun swift-string (s)
  (format nil "~s" (princ-to-string s)))

(defun dictionary-literal (stream declaration print-entries)
  "Open a Swift DICTIONARY literal on STREAM: DECLARATION (`    public static
   let NAME: [K: V] =') and ` [', then the entries PRINT-ENTRIES writes to the
   stream it is given; the caller prints the closing `    ]'. With no entries
   the opening is ` [:' — `[' and `]' alone are an empty ARRAY literal, which
   swiftc refuses where a dictionary is declared (\"use [:] to get an empty
   dictionary literal\"; The Swift Programming Language, Lexical Structure:
   dictionary-literal → [ dictionary-literal-items ] | [ : ]). Every `[K: V]'
   table of this file opens here (internal record of 2026-10-31 S2; Swift plan-0065 Q1, the
   empty declaredNotImplemented at fe8d5646)."
  (let ((entries (with-output-to-string (s) (funcall print-entries s))))
    (format stream "~a [~:[:~;~]~%~a" declaration (plusp (length entries)) entries)))

(defun banner (stream what)
  (format stream "// ~a~%" what)
  (format stream "//~%")
  (format stream "// GENERATED — DO NOT EDIT.~%")
  (format stream "//~%")
  (format stream "// Emitted from cl-xml-vocabularies by tools/emit-swift.lisp~%")
  (format stream "//   engine revision : ~a~%" (engine-revision))
  (format stream "//   emitter version : ~a~%" *emitter-version*)
  (format stream "//~%")
  ;; RUNNABLE AS PRINTED, from the project root. The package name was
  ;; already the qualified one, which is the half this banner had right;
  ;; what was missing is the line that brings the package into existence,
  ;; so pasting either form into a cold REPL died at READ time before any
  ;; function was looked up. Same defect the spec-cohesion headers
  ;; carried until 2026-09-01 — see `regen-command' in
  ;; src/spec-cohesion/emit.lisp for the measurement and for why the load
  ;; line, not the qualified name, is the load-bearing half.
  ;;
  ;; There is no ASDF system for this emitter, so the load is of the file
  ;; itself, which pulls cl-xml-vocabularies/impl in on its own. Verified
  ;; cold 2026-09-01: exit 0, default heap.
  (format stream "// Both commands are run FROM THE PROJECT ROOT — the~%")
  (format stream "// load is a relative pathname.~%")
  (format stream "// Regenerate:  sbcl --non-interactive --eval '(load \"tools/emit-swift.lisp\")' --eval '(cl-xml-vocabularies/swift-emit:emit-all)'~%")
  (format stream "// Verify:      sbcl --non-interactive --eval '(load \"tools/emit-swift.lisp\")' --eval '(cl-xml-vocabularies/swift-emit:check-drift)'~%")
  (format stream "~%"))

(defun sym-value (name package)
  (let ((s (find-symbol name package)))
    (and s (boundp s) (symbol-value s))))

(defun function-namespace-packages ()
  "(URI . PACKAGE-NAME) for the standard function namespaces, in DOM's one
   table's order (fn, math, map, array: +STANDARD-NAMESPACES+'s :functions
   rows, read through SYM-VALUE like every table here, so the internal record of 2026-10-31 empty
   world empties this one too): each URI's home as the registry has it, by
   EVAL's FUNCTION-NAMESPACE-PACKAGE-NAME. Until internal record of 2026-11-19 this read EVAL's
   +FUNCTION-NAMESPACE-URI-PACKAGES+, a table of names beside the registry,
   which is gone."
  (loop for (nil uri . roles) in (sym-value "+STANDARD-NAMESPACES+" "CL-XML-VOCABULARIES/DOM")
        for name = (and (member :functions roles)
                        (uiop:symbol-call "CL-XML-VOCABULARIES/EVAL" "FUNCTION-NAMESPACE-PACKAGE-NAME" uri))
        when name collect (cons uri name)))

;;; ===================================================================
;;; The casting matrix
;;; ===================================================================
;;;
;;; Three tables, all declared data in CL-XML-VOCABULARIES/EVAL:
;;;
;;;   +CAST-MATRIX+           source family -> permitted targets,
;;;                           where a dotted `(:STRING . :ALL)` means
;;;                           every family is reachable.
;;;   +CAST-TARGET-FAMILIES+  xs: local name -> family
;;;   +CAST-WHITESPACE-FACETS+ xs: local name -> preserve/replace/collapse
;;;
;;; NOT emitted: +CAST-LEXICAL-TESTS+, whose values are CL FUNCTION
;;; symbols (lex-integer-p and friends). The mapping is data but the
;;; predicates are code, so only the shape would survive the crossing.
;;; That boundary — declared data ends where a function reference
;;; begins — is worth knowing, because it is exactly where a generator
;;; stops being able to help.

(defun families ()
  "Every family keyword appearing anywhere, sorted. The source and
   target vocabularies overlap but are not identical, so this is their
   union rather than either one."
  (let ((acc nil)
        (matrix (sym-value "+CAST-MATRIX+" "CL-XML-VOCABULARIES/EVAL"))
        (targets (sym-value "+CAST-TARGET-FAMILIES+" "CL-XML-VOCABULARIES/EVAL")))
    (dolist (row matrix)
      (pushnew (car row) acc)
      (unless (eq (cdr row) :all)
        (dolist (target (cdr row)) (pushnew target acc))))
    (dolist (entry targets) (pushnew (cdr entry) acc))
    (sort acc #'string< :key #'symbol-name)))

(defun matrix-rows ()
  "((source . (targets...)) ...) with :ALL expanded, sorted."
  (let* ((matrix (sym-value "+CAST-MATRIX+" "CL-XML-VOCABULARIES/EVAL"))
         (all-families (families)))
    (sort (mapcar (lambda (row)
                    (let ((source (car row))
                          (targets (cdr row)))
                      (cons source
                            (sort (copy-list
                                   (if (eq targets :all)
                                       all-families
                                       (remove-duplicates targets)))
                                  #'string< :key #'symbol-name))))
                  matrix)
          #'string< :key (lambda (r) (symbol-name (car r))))))

(defun emit-cast-matrix (stream)
  (banner stream "Casting matrix — which xs: types may cast to which.")
  (format stream "/// A cast family: the equivalence class the casting rules~%")
  (format stream "/// actually dispatch on, rather than the type itself.~%")
  (check-raw-enum-cases (families) "CastFamily")
  (format stream "public enum CastFamily: String, Sendable, Hashable, CaseIterable {~%")
  (check-distinct (mapcar (lambda (f) (swift-identifier (symbol-name f))) (families))
                  "CastFamily")
  (dolist (f (families))
    (format stream "    case ~a = ~a~%" (swift-identifier (symbol-name f))
            (swift-string (string-downcase (symbol-name f)))))
  (format stream "}~%~%")

  (format stream "public enum CastMatrix {~%~%")

  (format stream "    /// Target families reachable from each source family.~%")
  (dictionary-literal stream "    public static let allowed: [CastFamily: Set<CastFamily>] ="
    (lambda (stream)
      (dolist (row (matrix-rows))
        (format stream "        .~a: [~{.~a~^, ~}],~%"
                (camel (symbol-name (car row)))
                (mapcar (lambda (t*) (camel (symbol-name t*))) (cdr row))))))
  (format stream "    ]~%~%")

  (format stream "    public static func isAllowed(from source: CastFamily,~%")
  (format stream "                                 to target: CastFamily) -> Bool {~%")
  (format stream "        allowed[source]?.contains(target) ?? false~%")
  (format stream "    }~%~%")

  (format stream "    /// xs: local name -> the family it casts as.~%")
  (dictionary-literal stream "    public static let familyByTypeName: [String: CastFamily] ="
    (lambda (stream)
      (dolist (entry (sort (copy-list
                            (sym-value "+CAST-TARGET-FAMILIES+" "CL-XML-VOCABULARIES/EVAL"))
                           #'string< :key #'car))
        (format stream "        ~a: .~a,~%"
                (swift-string (car entry)) (camel (symbol-name (cdr entry)))))))
  (format stream "    ]~%~%")

  (format stream "    /// xs: local name -> whitespace facet applied before~%")
  (format stream "    /// the lexical form is examined.~%")
  (dictionary-literal stream "    public static let whitespaceFacet: [String: WhitespaceFacet] ="
    (lambda (stream)
      (dolist (entry (sort (copy-list
                            (sym-value "+CAST-WHITESPACE-FACETS+" "CL-XML-VOCABULARIES/EVAL"))
                           #'string< :key #'car))
        (format stream "        ~a: .~a,~%"
                (swift-string (car entry)) (camel (symbol-name (cdr entry)))))))
  (format stream "    ]~%")
  (format stream "}~%~%")

  (format stream "/// XSD whitespace facet (xs:whiteSpace).~%")
  (let ((facets (check-raw-enum-cases
                 (sort (remove-duplicates
                        (mapcar #'cdr (sym-value "+CAST-WHITESPACE-FACETS+"
                                                 "CL-XML-VOCABULARIES/EVAL")))
                       #'string< :key #'symbol-name)
                 "WhitespaceFacet")))
    (format stream "public enum WhitespaceFacet: String, Sendable, Hashable, CaseIterable {~%")
    (dolist (v facets)
      (format stream "    case ~a = ~a~%" (camel (symbol-name v))
              (swift-string (string-downcase (symbol-name v))))))
  (format stream "}~%"))

;;; ===================================================================
;;; Argument conventions
;;; ===================================================================
;;;
;;; *FN-ARG-CONVENTIONS* — 102 entries of (name convention...), where a
;;; convention is a keyword or a two-element (:ATOMIC :XS-TYPE) pair.
;;; This is the "conventions at introduction" discipline: what each
;;; fn: argument is coerced to, declared once rather than re-decided
;;; per implementation.

(defun convention-swift (c)
  ;; The pair form gets its own case name rather than overloading the
  ;; bare `:ATOMIC` one — see CHECK-DISTINCT for why that mattered.
  (if (consp c)
      (format nil ".atomicOf(~a)"
              (swift-string (string-downcase (symbol-name (second c)))))
      (format nil ".~a" (swift-identifier (symbol-name c)))))

(defun simple-conventions ()
  (sort (remove-duplicates
         (remove-if #'consp
                    (loop for entry in (sym-value "*FN-ARG-CONVENTIONS*"
                                                  "CL-XML-VOCABULARIES/EVAL")
                          append (rest entry))))
        #'string< :key #'symbol-name))

(defun emit-conventions (stream)
  (banner stream "fn: argument conventions — what each argument coerces to.")
  (format stream "/// How one argument position is coerced before the~%")
  (format stream "/// function body sees it.~%")
  (format stream "public enum ArgConvention: Sendable, Hashable {~%")
  (dolist (name (check-distinct
                 (append (mapcar (lambda (c) (swift-identifier (symbol-name c)))
                                 (simple-conventions))
                         (list "atomicOf"))
                 "ArgConvention"))
    (if (string= name "atomicOf")
        (progn
          (format stream "    /// The (:ATOMIC :XS-TYPE) pair form — coerce to a~%")
          (format stream "    /// specific atomic type, named by its xs: local name.~%")
          (format stream "    case atomicOf(String)~%"))
        (format stream "    case ~a~%" name)))
  (format stream "}~%~%")

  (format stream "public enum ArgConventions {~%")
  (format stream "    /// fn: local name -> convention per argument position.~%")
  (dictionary-literal stream "    public static let byFunctionName: [String: [ArgConvention]] ="
    (lambda (stream)
      (dolist (entry (sort (copy-list (sym-value "*FN-ARG-CONVENTIONS*"
                                                 "CL-XML-VOCABULARIES/EVAL"))
                           #'string< :key #'car))
        (format stream "        ~a: [~{~a~^, ~}],~%"
                (swift-string (car entry))
                (mapcar #'convention-swift (rest entry))))))
  (format stream "    ]~%")
  (format stream "}~%"))

;;; ===================================================================
;;; Spec error codes
;;; ===================================================================
;;;
;;; +SPEC-ERROR-CODES+ is the shared code space of BOTH implementations
;;; — which is the point of emitting it rather than re-typing it. The
;;; Swift kernel throws codes; QT3 asserts on codes; xsl:try/catch
;;; selects on codes. Two hand-maintained lists of the same 46 strings
;;; would disagree, and the disagreement would show up as conformance
;;; failures nobody could attribute.
;;;
;;; NOTE ON PLACEMENT. This one file is emitted INTO the hand-written
;;; XDM target rather than into XDMGenerated, breaking the
;;; generated-code-gets-its-own-target rule on purpose: the kernel's
;;; own guards throw these codes, so a separate downstream target
;;; would be a dependency cycle. The rule holds for every surface that
;;; does not have that bootstrap problem.

(defun emit-spec-codes (stream)
  (banner stream "W3C spec error codes — the shared code space.")
  (format stream "extension ErrorCode {~%~%")
  (let ((codes (sort (copy-list
                      (sym-value "+SPEC-ERROR-CODES+" "CL-XML-VOCABULARIES/EVAL"))
                     #'string< :key #'first)))
    (check-distinct (mapcar #'first codes) "ErrorCode")
    (dolist (row codes)
      ;; a row may carry `:source' after its gloss (decision of 2026-12-05), which
      ;; the Swift side does not take
      (destructuring-bind (code family gloss &key source) row
        (declare (ignore family source))
        (format stream "    /// ~a~%" gloss)
        (format stream "    public static let ~a = ErrorCode(~a)~%~%" code
                (swift-string code))))
    (format stream "    /// Every code the engine declares, with its one-line~%")
    (format stream "    /// gloss. Present so a Swift-side diagnostic can say what~%")
    (format stream "    /// a code MEANS without a second copy of the table.~%")
    (dictionary-literal stream "    public static let catalogue: [String: String] ="
      (lambda (stream)
        (dolist (row codes)
          (format stream "        ~a: ~a,~%" (swift-string (first row))
                  (swift-string (third row))))))
    (format stream "    ]~%"))
  (format stream "}~%"))

;;; ===================================================================
;;; The IR head vocabulary
;;; ===================================================================
;;;
;;; Emitted as DATA, not as a Swift enum. The Swift side names its IR
;;; cases idiomatically (`.add`, not `.+`; `.valueEqual`, not `.eq`),
;;; and generating the enum would either force CL's spelling onto
;;; Swift or bake a name-mapping into the emitter — the second being
;;; exactly the kind of judgment a generator should not be making.
;;;
;;; So what crosses is the LIST, and the Swift side keeps a
;;; hand-written coverage table classifying each head as implemented
;;; or deferred. The test asserts the table's keys are exactly this
;;; list, which means a head added to the engine fails the Swift
;;; build until somebody decides what it means over there. That check
;;; is the thing whose absence let the July port drift for five weeks
;;; while still compiling and passing.

(defun emit-ir-heads (stream)
  (banner stream "XPath IR head vocabulary — the engine's core IR.")
  (let ((heads (sym-value "+XPATH-IR-HEADS+" "CL-XML-VOCABULARIES/EVAL")))
    (format stream "/// One head of the engine's core XPath IR.~%")
    (format stream "public struct XPathIRHead: Hashable, Sendable {~%")
    (format stream "    public let name: String~%")
    (format stream "    public let category: String~%")
    (format stream "    public let summary: String~%")
    (format stream "}~%~%")
    (format stream "public enum XPathIRVocabulary {~%")
    (format stream "    /// Every core head the engine dispatches on.~%")
    (format stream "    ///~%")
    (format stream "    /// Consumer-registered extension heads (SPARQL's COALESCE)~%")
    (format stream "    /// are deliberately absent: the core vocabulary stays~%")
    (format stream "    /// closed while consumers extend it at runtime.~%")
    (format stream "    public static let all: [XPathIRHead] = [~%")
    (dolist (row (sort (copy-list heads) #'string< :key (lambda (r) (symbol-name (first r)))))
      (destructuring-bind (head category summary) row
        (format stream "        XPathIRHead(name: ~a, category: ~a, summary: ~a),~%"
                (swift-string (string-downcase (symbol-name head)))
                (swift-string (string-downcase (symbol-name category)))
                (swift-string (remove #\Newline
                                      (substitute #\Space #\Tab summary))))))
    (format stream "    ]~%~%")
    (format stream "    public static let names: Set<String> =~%")
    (format stream "        Set(all.map(\\.name))~%")
    (format stream "}~%")))

;;; ===================================================================
;;; Collation capabilities
;;; ===================================================================
;;;
;;; The one part of collation genuinely worth solving once.
;;;
;;; The ALGORITHM is what everybody delegates — Saxon-HE does not
;;; implement UCA at all, and Saxon-PE/EE gets it by loading ICU4J.
;;; So the shared asset is not the comparison; it is the DECLARATION
;;; of which UCA parameters a processor honours exactly versus accepts
;;; and ignores, because that declaration is what decides the
;;; fallback=no behaviour, and two implementations that disagree about
;;; it give different answers to the same query.

(defun emit-collation-capabilities (stream)
  (banner stream "Collation capabilities — which UCA parameters are honoured.")
  (format stream "/// What this family of implementations claims about UCA~%")
  (format stream "/// collation parameters.~%")
  (format stream "///~%")
  (format stream "/// F&O gives `fallback=no` its meaning by reference to this~%")
  (format stream "/// distinction: honour the request exactly, or fail. So the~%")
  (format stream "/// two engines have to agree on the list, which is why it is~%")
  (format stream "/// declared once in the CL engine and emitted here.~%")
  (format stream "public enum CollationCapabilities {~%")
  (format stream "    /// Parameters applied exactly.~%")
  (format stream "    public static let honoured: Set<String> = [~{~a~^, ~}]~%"
          (mapcar #'swift-string
                  (sort (copy-list (sym-value "+UCA-PARAMETERS-HONOURED+"
                                              "CL-XML-VOCABULARIES/COLLATION"))
                        #'string<)))
  (format stream "~%    /// Parameters accepted and NOT applied. Requesting one of~%")
  (format stream "    /// these with fallback=no must raise FOCH0002.~%")
  (format stream "    public static let lax: Set<String> = [~{~a~^, ~}]~%"
          (mapcar #'swift-string
                  (sort (copy-list (sym-value "+UCA-PARAMETERS-LAX+"
                                              "CL-XML-VOCABULARIES/COLLATION"))
                        #'string<)))
  (format stream "}~%"))


;;; ===================================================================
;;; The atomic type spine
;;; ===================================================================
;;;
;;; *BUILTIN-SPINE* is (name base-type primitive-type) per row — the
;;; XSD subtype hierarchy, which is what `instance of` and `castable`
;;; need and what nobody should be re-typing by hand into a second
;;; language. It is the same argument as the casting matrix: the
;;; relation is data, and only the data crossing keeps the two
;;; implementations agreeing about what xs:integer IS.

(defun emit-atomic-types (stream)
  (banner stream "XSD atomic type spine — name, base type, primitive.")
  (let ((spine (sym-value "*BUILTIN-SPINE*" "CL-XML-VOCABULARIES/ATOMIC-TYPES")))
    (format stream "public enum AtomicTypes {~%~%")
    (format stream "    /// Each type's immediate base type. Absent for~%")
    (format stream "    /// xs:anyAtomicType, which is the root.~%")
    (dictionary-literal stream "    public static let baseType: [String: String] ="
      (lambda (stream)
        (dolist (row (sort (copy-list spine) #'string< :key #'first))
          (destructuring-bind (name base primitive) row
            (declare (ignore primitive))
            (when base
              (format stream "        ~a: ~a,~%" (swift-string name) (swift-string base)))))))
    (format stream "    ]~%~%")
    (format stream "    /// The primitive type each type reduces to.~%")
    (dictionary-literal stream "    public static let primitiveType: [String: String] ="
      (lambda (stream)
        (dolist (row (sort (copy-list spine) #'string< :key #'first))
          (destructuring-bind (name base primitive) row
            (declare (ignore base))
            (when primitive
              (format stream "        ~a: ~a,~%" (swift-string name) (swift-string primitive)))))))
    (format stream "    ]~%~%")
    (format stream "    /// Every declared type name.~%")
    (format stream "    public static let all: Set<String> = [~{~a~^, ~}]~%"
            (mapcar #'swift-string (sort (mapcar #'first (copy-list spine)) #'string<)))
    (format stream "~%    /// Is NAME the same as, or derived from, ANCESTOR?~%")
    (format stream "    ///~%")
    (format stream "    /// Walks the emitted base-type chain, so the answer comes~%")
    (format stream "    /// from the engine's hierarchy rather than a second copy~%")
    (format stream "    /// of it written from memory.~%")
    (format stream "    public static func isSubtype(_ name: String, of ancestor: String) -> Bool {~%")
    (format stream "        if name == ancestor { return true }~%")
    (format stream "        var current = name~%")
    (format stream "        while let base = baseType[current] {~%")
    (format stream "            if base == ancestor { return true }~%")
    (format stream "            current = base~%")
    (format stream "        }~%")
    (format stream "        return false~%")
    (format stream "    }~%")
    (format stream "}~%")))

(defvar *render-version* :|3.1|
  "The language the types being rendered were read under, :|3.1| or :|4.0|:
   what node() renders as (internal record of 2026-11-09 S2). Under 3.1 every node is an XNode,
   the ports' node; under 4.0 node() is a GNode test — spec:xpath-40#id-generalized-node-types
   `The type node() is equivalent to the choice type jnode() | xnode()' — and
   renders as the ports' GNode case. Bound :|4.0| by the two 4.0 signature
   emitters (EMIT-FN-SIGNATURES-40, RUST-EMIT::EMIT-FUNCTION-SIGNATURES-40),
   as READER-VERSION judges their rows.")

;;; ===================================================================
;;; Driver
;;; ===================================================================

(defun swift-occurrence (occ)
  (case occ
    ((nil) nil)
    (:? ".optional")
    (:* ".zeroOrMore")
    (:+ ".oneOrMore")
    (t (error "unrenderable occurrence indicator ~s" occ))))

(defun none-as-sequence-type (seq-type)
  "SEQ-TYPE, a declared type as a reader answers it, with F&O 3.1's `none'
   (FN::PARSE-DECLARED-TYPE's :NONE, fn:error's result) made the sequence
   type (:SEQ-TYPE (:NONE)) the renderers write as the ports' none case —
   spec:fn-31#func-error `The type \"none\" is a special type […] It
   indicates that the function never returns' — so fn:error#0-3 are carried
   rather than left out (internal record of 2026-11-09 S2; David, Rust plan-0134 Q1). Any other
   value is returned as it is."
  (if (eq seq-type :none) '(:seq-type (:none)) seq-type))

(defun enumeration-strings (item-type)
  "The strings of an enumeration type's IR, (:ENUM-TYPE S …), in the order
   written. Rendered as a form of its own (Swift's .enumeration, Rust's
   ItemType::Enum), NOT as xs:string with a list beside it (internal record of 2026-11-09 S2;
   David, Rust plan-0134 Q1 offered either): spec:xpath-40#id-enumeration-types
   `An enumeration type has a value space consisting of a set of xs:string
   values' and `An enumeration type is a generalized atomic type' — a type of
   its own, with its own matching (`xs:untypedAtomic(\"red\") instance of
   enum(\"red\", \"green\", \"blue\") returns false') and its own subtyping
   (#id-item-subtype-enum). Written as xs:string it would read as a supertype
   of itself to a port, admitting fn:round#3's mode `banana' to a function
   test."
  (rest item-type))

(defun record-ref-name (item-type)
  "The expanded name (URI . LOCAL) of a labeled record type's IR,
   (:RECORD-REF NAMED), NAMED a PARSER:NAMED-RECORD-TYPE: the record type by
   name (internal record of 2026-11-09 S2; David, Rust plan-0134 Q1) —
   spec:xpath-40#id-labeled-record-types `Labeled record types are always
   named, and can only be referenced by name.' The built-in fn: ones are
   F&O 4.0's appendix C."
  (funcall (find-symbol "NAMED-RECORD-TYPE-NAME" "CL-XML-VOCABULARIES/PARSER") (second item-type)))

(defun swift-item-type (item-type)
  (cond
    ;; a kind test with a name (KIND-TEST-NAME): the port's
    ;; .namedNode(kind, QName) since emitter version 4 (internal record of 2026-11-06 S3)
    ((and (eq (first item-type) :kind-test) (kind-test-name item-type))
     (destructuring-bind (uri . local) (kind-test-name item-type)
       (format nil ".namedNode(.~a, QName(namespaceURI: ~a, localName: ~a))"
               (ecase (second item-type) (:element "element") (:attribute "attribute") (:document-node "document"))
               (swift-string uri) (swift-string local))))
    ((eq (first item-type) :kind-test)
     (case (second item-type)
       (:item ".anyItem")
       (:empty-sequence ".emptySequence")
       ;; 3.1's node() and 4.0's xnode() — an XML node — are the port's
       ;; node; 4.0's node(), a GNode, is .gnode since emitter version 5
       ;; (*RENDER-VERSION*, internal record of 2026-11-09 S2)
       (:node (if (eq *render-version* :|4.0|) ".gnode" ".node(nil)"))
       (:xnode ".node(nil)")
       (:element ".node(.element)")
       (:attribute ".node(.attribute)")
       (:text ".node(.text)")
       (:comment ".node(.comment)")
       (:processing-instruction ".node(.processingInstruction)")
       (:document-node ".node(.document)")
       (t (error "unrenderable kind test ~s" item-type))))
    ((eq (first item-type) :atomic-type)
     (format nil ".atomic(~a)" (swift-string (third item-type))))
    ((eq (first item-type) :function-test)
     (if (eq (second item-type) :wildcard)
         ".function(.wildcard)"
         (format nil ".function(.typed(parameters: [~{~a~^, ~}], result: ~a))"
                 (mapcar #'swift-sequence-type (second item-type))
                 (swift-sequence-type (third item-type)))))
    ;; the Swift port's SequenceType.ItemType.map(key:value:) and
    ;; .array(_:) (Swift plan-0094 S3, internal record of 2026-11-05 Q9, internal record of 2026-11-06 S2): map(*)
    ;; and array(*) are both nil; a typed map's key is its atomic type's
    ;; local name, as .atomic writes one
    ((and (eq (first item-type) :map-test) (rest item-type)
          (not (eq (first (second item-type)) :atomic-type)))
     ;; a map keyed by a choice or an enumeration, map((xs:NCName |
     ;; enum('')), xs:anyURI): .mapKeyed since emitter version 5 (internal record of 2026-11-09
     ;; S2), so the rows whose map key is an atomic type's name keep their
     ;; bytes
     (format nil ".mapKeyed(key: ~a, value: ~a)"
             (swift-item-type (second item-type))
             (swift-sequence-type (third item-type))))
    ((eq (first item-type) :map-test)
     (if (rest item-type)
         (format nil ".map(key: ~a, value: ~a)"
                 (swift-string (third (second item-type)))
                 (swift-sequence-type (third item-type)))
         ".map(key: nil, value: nil)"))
    ((eq (first item-type) :array-test)
     (if (rest item-type)
         (format nil ".array(~a)" (swift-sequence-type (second item-type)))
         ".array(nil)"))
    ;; THE 4.0 ITEM FORMS, since emitter version 5 (internal record of 2026-11-09 S2; David,
    ;; Rust plan-0134 Q1): each as written, never dropped. A choice is its
    ;; alternatives in order; an enumeration its strings, a form of its own
    ;; (ENUMERATION-STRINGS says why not xs:string); a labeled record its
    ;; expanded name; a JNode its root selector and value type.
    ((eq (first item-type) :choice-type)
     (format nil ".choice([~{~a~^, ~}])" (mapcar #'swift-item-type (rest item-type))))
    ((eq (first item-type) :enum-type)
     (format nil ".enumeration([~{~a~^, ~}])" (mapcar #'swift-string (enumeration-strings item-type))))
    ((eq (first item-type) :record-ref)
     (destructuring-bind (uri . local) (record-ref-name item-type)
       (format nil ".namedRecord(QName(namespaceURI: ~a, localName: ~a))"
               (swift-string uri) (swift-string local))))
    ((eq (first item-type) :jnode-type)
     (format nil ".jnode(root: ~a, value: ~a)"
             (if (eq (second item-type) :root) "true" "false")
             (if (third item-type) (swift-sequence-type (third item-type)) "nil")))
    ((eq (first item-type) :none) ".noneType")
    (t (error "unrenderable item type ~s" item-type))))

(defun swift-sequence-type (seq-type)
  (let* ((seq-type (none-as-sequence-type seq-type))
         (item (second seq-type))
         (occ (swift-occurrence (third seq-type))))
    (format nil "SequenceType(~a~@[, ~a~])" (swift-item-type item) occ)))

(defparameter +fo-prefix-namespaces+
  '(("fn" . "http://www.w3.org/2005/xpath-functions")
    ("math" . "http://www.w3.org/2005/xpath-functions/math")
    ("map" . "http://www.w3.org/2005/xpath-functions/map")
    ("array" . "http://www.w3.org/2005/xpath-functions/array")
    ("xs" . "http://www.w3.org/2001/XMLSchema"))
  "The derived tables' PREFIX column, for the prefixes a function table
   row can carry. op: (operators) and eg: (F&O's examples) name nothing
   callable by name, and are not read.")

(defun kind-test-name (item-type)
  "The name a kind test constrains, as (URI . LOCAL), for the ports'
   named-node case (Swift's .namedNode(kind, QName), Rust's
   ItemType::NamedNode): element(Q) and attribute(Q), and the document
   element's of document-node(element(Q)) — 4.0's document-node(Q) reads the
   same. NIL for a test with no name or a wildcard one (element(*), *:L,
   P:*), and for every other kind test, which render as the bare kind, as
   every named test did until emitter version 4 (internal record of 2026-11-06 S3; Swift
   plan-0100 Q3: analyze-string#2 and #3 rendered element() and dropped
   fn:analyze-string-result). A type argument, element(Q, T), is dropped,
   as the Swift port's reader drops it. A prefix +FO-PREFIX-NAMESPACES+ does
   not bind is an error: the emitter does not guess a namespace."
  (destructuring-bind (head kind &optional name &rest more) item-type
    (declare (ignore head more))
    (cond ((and (eq kind :document-node) (consp name) (eq (first name) :kind-test)
                (eq (second name) :element))
           (kind-test-name name))
          ((not (member kind '(:element :attribute))) nil)
          ((not (consp name)) nil)
          ((eq (first name) :qname-uri) (cons (second name) (third name)))
          ((eq (first name) :qname)
           ;; and F&O's output: prefix, which fn:serialize#2's choice names
           ;; (element(output:serialization-parameters)), carried since
           ;; emitter version 5 (internal record of 2026-11-09 S2)
           (cons (or (cdr (assoc (second name)
                                 (append +fo-prefix-namespaces+
                                         '(("output" . "http://www.w3.org/2010/xslt-xquery-serialization")))
                                 :test #'equal))
                     (error "kind-test-name: ~s names a prefix F&O does not bind" item-type))
                 (third name)))
          (t nil))))

(defun renderable-sequence-type-p (seq-type &optional (version :|3.1|))
  "Can SWIFT-SEQUENCE-TYPE — and RUST-SEQUENCE-TYPE, which reads the same
   cases — render SEQ-TYPE, a type read under VERSION (:|3.1| or :|4.0|)?
   Its item type is item(), empty-sequence(), a node kind the ports'
   SequenceType names, an atomic type, a function test whose types are all
   renderable, or — since emitter version 3 (internal record of 2026-11-06 S2, internal record of 2026-11-05 Q9) — a
   map test, map(*) or one whose key is an atomic type and whose value type
   is renderable, or an array test, array(*) or one whose member type is
   renderable: both ports' SequenceType has those cases (Swift's
   .map(key:value:) and .array(_:), Rust's MapWildcard, MapTyped,
   ArrayWildcard, ArrayTyped). Until then a map or array test was not
   renderable (internal record of 2026-11-05 S3), and the two port workers (Rust plan-0093,
   Swift plan-0094) each wrote this widening for its own emitter; it is one
   judgment, so it is written once, here.

   THE NODE TESTS since emitter version 4 (internal record of 2026-11-06 S3; David, internal record of 2026-11-06
   Q2). The ports' node (.node(nil), ItemType::Node(None)) is an XML node:
   neither port has a JNode. So 4.0's xnode() renders as it. A kind test with
   a name renders with it (KIND-TEST-NAME: element(Q), attribute(Q),
   document-node(element(Q))); a wildcard name as the bare kind.

   THE 4.0 ITEM FORMS since emitter version 5 (internal record of 2026-11-09 S2; David, Rust
   plan-0134 Q1). Until then a row naming one was left out whole — 82 of F&O
   4.0's 550 keys — and the ports carried it themselves. Now a choice item
   type renders when each alternative does; an enumeration, a labeled
   record (by name), F&O 3.1's none and 4.0's node() (a GNode, as
   *RENDER-VERSION* says) always; a JNode when its key is jnode()'s any or
   jnode(())'s root and its value type, if written, renders (no F&O row
   names a jnode key constant, so none is carried yet); and a map keyed by
   a choice or an enumeration, as the ports' keyed map. VERSION is passed
   down to the parts and decides nothing of its own since then."
  (flet ((item-p (item-type) (renderable-sequence-type-p (list :seq-type item-type) version)))
    (and (consp seq-type) (eq (first seq-type) :seq-type)
         (let ((item-type (second seq-type)))
           (case (first item-type)
             (:kind-test (and (member (second item-type)
                                      '(:item :empty-sequence :node :xnode :element :attribute :text :comment
                                        :processing-instruction :document-node))
                              t))
             ((:atomic-type :enum-type :record-ref :none) t)
             (:choice-type (every #'item-p (rest item-type)))
             (:jnode-type (and (member (second item-type) '(:* :root))
                               (or (null (third item-type))
                                   (renderable-sequence-type-p (third item-type) version))))
             (:function-test (or (eq (second item-type) :wildcard)
                                 (and (every (lambda (p) (renderable-sequence-type-p p version)) (second item-type))
                                      (renderable-sequence-type-p (third item-type) version))))
             (:map-test (or (null (rest item-type))
                            (and (consp (second item-type))
                                 (item-p (second item-type))
                                 (renderable-sequence-type-p (third item-type) version))))
             (:array-test (or (null (rest item-type))
                              (renderable-sequence-type-p (second item-type) version)))
             (t nil))))))

(defun signature-key (prefix local &optional arity)
  "THE key of a signature row in every table the emitters write: the
   function's lexical QName under F&O's prefix (+FO-PREFIX-NAMESPACES+:
   fn, map, array, math, xs) and its arity, `fn:abs#1', `map:get#2' — or,
   for a variadic rule, which no arity names, the QName alone,
   `fn:concat'. Since emitter version 4 (internal record of 2026-11-06; David, internal record of 2026-11-06 Q1):
   until then the 3.1 and the 4.0 tables were keyed `local#arity', which
   names one function only while a table holds fn: alone, so the 4.0 index
   could not carry map:, array:, math: and xs:. Both tables, both emitters
   and Rust's SIGNATURE_INDEX_BY_ID read the key here, so the two tables
   keep one shape."
  (if arity
      (format nil "~a:~a#~d" prefix local arity)
      (format nil "~a:~a" prefix local)))

(defparameter +left-out-reasons+
  '(("none" "declared to return none (fn:error): there is no sequence type to compare against")
    ("unread" "a declared type the engine's reader does not take")
    ("choice-type" "a choice item type, (A | B), or a map keyed by one")
    ("record-ref" "a labeled record type (fn:parse-uri's uri-structure-record ...)")
    ("enum-type" "an enumeration type, enum(\"a\", \"b\")")
    ("jnode-type" "a JNode type, jnode(...)")
    ("gnode" "node() under the 4.0 grammar, a GNode test (an XNode or a JNode): neither port has a JNode (internal record of 2026-11-06 Q2)"))
  "The reasons a table's leftOut carries for a key it leaves out
   (UNRENDERABLE-REASONS), each with the gloss the generated files print.
   Another reason is the IR head of an item type, or a kind test's kind,
   that no case of the ports' SequenceType renders; the generated files
   print each reason they carry.")

(defun reader-version (parse)
  "The language a declared-type reader PARSE reads under: :|4.0| for
   FO40-DECLARED-TYPE (F&O 4.0's rows), :|3.1| for any other
   (FN::PARSE-DECLARED-TYPE, F&O 3.1's) — the version
   RENDERABLE-SEQUENCE-TYPE-P judges node() by (internal record of 2026-11-06 S3), so a row's
   reader and its judgment cannot be given apart."
  (if (or (eq parse 'fo40-declared-type)
          (and (functionp parse) (eq parse (fdefinition 'fo40-declared-type))))
      :|4.0|
      :|3.1|))

(defun unrenderable-reasons (entry &key (parse (find-symbol "PARSE-DECLARED-TYPE" "CL-XML-VOCABULARIES/FN"))
                                        (version (reader-version parse)))
  "Why the exports leave ENTRY out — a signature row (LOCAL ARITY (PARAM …)
   RETURN …) — as a sorted list of reason strings, NIL for a row they carry
   (since emitter version 5, internal record of 2026-11-09 S2, every row of both catalogues: a
   function declared to return none is carried, as are choice, enumeration,
   record and GNode types, so the reasons below name what a later draft may
   bring): `unread' for a type PARSE
   cannot read (NIL), and otherwise, for each type, every innermost item
   type no case of the ports' SequenceType renders (RENDERABLE-SEQUENCE-TYPE-P):
   inside a function, map or array test its parts are walked, so a map keyed
   by a choice is `choice-type'; an item type is named by its IR head
   (choice-type, record-ref, enum-type, jnode-type) and a kind test by its
   kind, node() read under 4.0 as `gnode'. VERSION is the language the types
   were read under (READER-VERSION of PARSE). +LEFT-OUT-REASONS+ glosses the
   common ones.

   Since emitter version 4 (internal record of 2026-11-06; Swift plan-0100 Q3) every table
   carries its left-out keys with these reasons, so a key absent from both
   means only that the catalogue declares no such signature: the Swift port
   measured that an absence read either way costs 4 qt4 verdicts. And since
   then the reasons ARE the admission judgment (EXPORTABLE-SIGNATURE-P is
   their absence), so a carried key and a left-out one cannot disagree."
  (destructuring-bind (name arity params return &rest more) entry
    (declare (ignore name arity more))
    (let ((reasons '()))
      (labels ((note (reason) (pushnew reason reasons :test #'string=))
               (walk-seq (seq-type) (walk-item (second seq-type)))
               (walk-item (item-type)
                 (case (first item-type)
                   (:function-test (unless (eq (second item-type) :wildcard)
                                     (mapc #'walk-seq (second item-type))
                                     (walk-seq (third item-type))))
                   (:map-test (when (rest item-type)
                                (unless (eq (first (second item-type)) :atomic-type)
                                  (walk-item (second item-type)))
                                (walk-seq (third item-type))))
                   (:array-test (when (rest item-type) (walk-seq (second item-type))))
                   ;; since emitter version 5 (internal record of 2026-11-09 S2) a choice is
                   ;; carried when every alternative is, so the reason names
                   ;; the alternative that is not
                   (:choice-type (mapc #'walk-item (rest item-type)))
                   (t (unless (renderable-sequence-type-p (list :seq-type item-type) version)
                        (note (cond ((equal item-type '(:kind-test :node)) "gnode")
                                    ((eq (first item-type) :kind-test) (string-downcase (second item-type)))
                                    (t (string-downcase (first item-type))))))))))
        (dolist (text (cons return params))
          ;; `none' (fn:error's) is carried since emitter version 5
          ;; (NONE-AS-SEQUENCE-TYPE, internal record of 2026-11-09 S2)
          (let ((seq-type (none-as-sequence-type (funcall parse text))))
            (cond ((not (and (consp seq-type) (eq (first seq-type) :seq-type))) (note "unread"))
                  (t (walk-seq seq-type))))))
      (sort reasons #'string<))))

(defun exportable-signature-p (entry &key (parse (find-symbol "PARSE-DECLARED-TYPE" "CL-XML-VOCABULARIES/FN")))
  "Is ENTRY, a signature row (LOCAL ARITY (PARAM …) RETURN …), one the
   exports carry? Not a function declared to return none (fn:error: no
   sequence type to compare against), nor one with a type the ports'
   SequenceType cannot hold (RENDERABLE-SEQUENCE-TYPE-P). Since internal record of 2026-11-05
   S3 the table is derived from F&O 3.1 whole; the rows that name a map or
   an array (fn:apply, the JSON functions …) were left out of the export
   until emitter version 3 (internal record of 2026-11-06 S2), and are carried since: of the
   231 rows only fn:error#0-3 are left out. ONE judgment for both
   emitters: tools/emit-rust.lisp calls this function — and for both
   catalogues: PARSE reads a declared type, FN::PARSE-DECLARED-TYPE for
   F&O 3.1's rows, FO40-DECLARED-TYPE for F&O 4.0's (FO40-SIGNATURE-ENTRIES,
   internal record of 2026-11-06 S2b); a type PARSE cannot read (NIL) is not renderable. Since
   emitter version 4 (internal record of 2026-11-06) it is the absence of UNRENDERABLE-REASONS,
   the reasons a table's leftOut carries."
  (null (unrenderable-reasons entry :parse parse :version (reader-version parse))))

(defun fo40-declared-type (text)
  "F&O 4.0's declared type TEXT as the engine reads it: EVAL::FN-SEQ-TYPE-IR,
   the 4.0 grammar, a labeled record type expanded; :NONE for `none'
   (fn:error); NIL for a type it cannot read. FN::PARSE-DECLARED-TYPE reads
   the 3.1 grammar, which refuses 4.0's choice types and its function types
   with named parameters.

   UNDER 4.0, bound here: FN-SEQ-TYPE-IR parses under 4.0 whatever the
   caller's version, but expands a built-in record type only when the
   CALLER is at 4.0 (EXPAND-BUILTIN-RECORD-TYPES), and memoizes by the
   string alone. Read from a 3.1 image, fn:location-record was memoized
   declined (NIL), and a later 4.0 caller in the same image found
   fn:location#0, #1 and fn:schema-type#1 without an item signature
   (internal record of 2026-11-06 S4, internal record of 2026-11-05 S3's cell red)."
  (if (string= text "none")
      :none
      (progv (list (find-symbol "*LANGUAGE-VERSION*" "CL-XML-VOCABULARIES/COERCION-KERNEL")) (list :|4.0|)
        (funcall (find-symbol "FN-SEQ-TYPE-IR" "CL-XML-VOCABULARIES/EVAL") text))))

;;; ===================================================================
;;; The function table — tier-0 identity
;;; ===================================================================
;;;
;;; The id space for the Swift engine's interned function identity
;;; (swift-xml-vocabularies/docs/function-space-spec.md). ONE row per
;;; (namespace, local name, arity); one row per variadic family. The
;;; row INDEX is the FunctionID, which is why the numbering has to be
;;; assigned in one place and emitted rather than agreed between two
;;; implementations by convention.
;;;
;;; The universe is this image's declared vocabulary: the exported
;;; symbols of the four function-namespace packages, plus the xs:
;;; constructors — one for every atomic type except xs:anyAtomicType
;;; and xs:NOTATION (XPath 3.1 §3.1.5.3), AND one for each of the three
;;; built-in LIST types, xs:NMTOKENS / xs:IDREFS / xs:ENTITIES (F&O 3.1
;;; §18.3). The list types are not in the atomic spine, so they were
;;; missing from the table until 2026-09-12 while the engine
;;; implemented them. `xmlns` is exported by every namespace package as
;;; vocabulary machinery and is not a function.
;;;
;;; ARITY comes from the lambda list — required parameters narrow,
;;; &optional widens — EXCEPT for a name in *FN-VARIADIC-SIGNATURES*,
;;; which is one variadic row with that table's minimum. `fn:concat`
;;; is the only &rest function in the four packages (measured: 204
;;; fbound exported symbols, 73 with &optional, 1 with &rest) and it is
;;; the table's only entry — so the rule is total, and an &rest
;;; function that ever appears without an entry is a hard error here
;;; rather than a silently unbounded row.
;;;
;;; DECLARED BUT NOT IMPLEMENTED. Eight fn: names are exported by the
;;; vocabulary and have no defun: collation-key, load-xquery-module,
;;; parse-ietf-date, parse-xml-fragment, random-number-generator,
;;; transform, unparsed-text-lines, uri-collection — every one a real
;;; F&O 3.1 / XSLT 3.0 function. They get NO ROW, because a row needs
;;; an arity and this image has none for them: no lambda list, and no
;;; entry in *FN-SIGNATURES* either. They are emitted as a separate
;;; NAME-level set so the Swift side can still tell a user "the engine
;;; declares this and does not implement it" rather than "no such
;;; function" — which is the distinction a design review asked for
;;; (▶ CORRECTION in spec §5.1) without an arity to hang it on.
;;; Inventing their arities from the W3C text here would re-type spec
;;; data by hand into the generator, which is the one thing this file
;;; exists to prevent.

(defparameter +xs-constructor-namespace+ "http://www.w3.org/2001/XMLSchema")

(defun lambda-list-arities (symbol)
  "(min . max) for SYMBOL's lambda list; max NIL means unbounded.
   &AUX ends the parameters as &OPTIONAL, &REST and &KEY do: its bindings
   are locals, not arguments. Counted as required, fn:transform (OPTIONS
   &AUX A B C) read as arity 5 at 98ae45c8, and as 3 in the Swift port's
   table since 97579469 added the first binding (Rust plan-0049 F3,
   internal record of 2026-10-30 S1)."
  (let* ((ll (sb-introspect:function-lambda-list symbol))
         (required (loop for x in ll until (member x '(&optional &rest &key &aux)) count t))
         (optional (let ((tail (member '&optional ll)))
                     (if tail
                         (loop for x in (cdr tail) until (member x '(&rest &key &aux)) count t)
                         0))))
    (if (member '&rest ll)
        (cons required nil)
        (cons required (+ required optional)))))

(defun variadic-minimum (local-name)
  "The declared minimum for a variadic fn: name, or NIL."
  (second (assoc local-name (sym-value "*FN-VARIADIC-SIGNATURES*"
                                       "CL-XML-VOCABULARIES/FN")
                 :test #'string=)))

(defun static-context-arity-p (symbol arity)
  "Is the function SYMBOL names at ARITY in some static context the engine
   makes, under 3.1 or under 4.0? Asked of the engine's own judgment, never
   of a list typed here (internal record of 2026-11-09 S2; David, Swift plan-0133 Q4): not a
   function the tracked draft dropped (EVAL::FN-RETIRED-SYMBOL-P —
   fn:csv-to-arrays, fn:jposition, fn:subsequence-where, declared only by
   fn-40@2026-09-15; their definitions and fn vocabulary declarations went
   in plans 0180 and 0182, so none reaches here now and the test keeps one
   from coming back unannounced), and an arity EVAL::FN-SIGNATURE-ADMITS-ARITY-P admits
   under either version, or one it does not decide under either (an XSLT
   function, which no F&O table declares: its lambda list stands, as
   EVAL::STATIC-FUNCTION-RESOLVABLE-P lets it). A lambda list's &OPTIONAL
   arity F&O declares no signature at — fn:sort-by#1, array:sort-by#1,
   fn:in-scope-prefixes#0, fn:parse-xml#0, fn:parse-xml-fragment#0 — is
   refused under both, and the engine answers a call to it XPST0017
   (internal record of 2026-11-09/s1-engine-cells.txt), so the table does not offer it."
  (let ((version (find-symbol "*LANGUAGE-VERSION*" "CL-XML-VOCABULARIES/COERCION-KERNEL"))
        (admits (find-symbol "FN-SIGNATURE-ADMITS-ARITY-P" "CL-XML-VOCABULARIES/EVAL"))
        (decided nil))
    (and (not (funcall (find-symbol "FN-RETIRED-SYMBOL-P" "CL-XML-VOCABULARIES/EVAL") symbol))
         (or (loop for v in '(:|3.1| :|4.0|)
                   thereis (multiple-value-bind (admitted decides)
                               (progv (list version) (list v) (funcall admits symbol arity))
                             (when decides (setf decided t))
                             admitted))
             (not decided)))))

(defun function-table-rows ()
  "The ordered tier-0 rows: (uri local min-arity max-arity), sorted by
   (uri, local, min-arity). The row index IS the FunctionID."
  (let ((rows nil))
    (loop for (uri . package-name) in (function-namespace-packages)
          for package = (find-package package-name)
          do (do-external-symbols (symbol package)
               (let ((local (symbol-name symbol)))
                 (when (and (fboundp symbol) (not (string= local "xmlns")))
                   (let ((minimum (variadic-minimum local)))
                     (if minimum
                         (push (list uri local minimum nil) rows)
                         (destructuring-bind (low . high) (lambda-list-arities symbol)
                           (unless high
                             (error "~a:~a has &rest and no *fn-variadic-signatures* entry — ~
                                     its arity range is undeclared, and a row cannot be ~
                                     invented for it here."
                                    uri local))
                           ;; an arity no static context of the engine has
                           ;; is not a row (STATIC-CONTEXT-ARITY-P,
                           ;; internal record of 2026-11-09 S2)
                           (loop for arity from low to high
                                 when (static-context-arity-p symbol arity)
                                   do (push (list uri local arity arity) rows)))))))))
    (dolist (type (sort (mapcar #'first (copy-list (sym-value "*BUILTIN-SPINE*"
                                                             "CL-XML-VOCABULARIES/ATOMIC-TYPES")))
                        #'string<))
      (unless (member type '("anyAtomicType" "NOTATION") :test #'string=)
        (push (list +xs-constructor-namespace+ type 1 1) rows)))
    ;; The three built-in LIST types have constructor functions too
    ;; (F&O 3.1 §18.3: "Each of the three built-in list types … has an
    ;; associated constructor function", signature
    ;; xs:NMTOKENS($arg as xs:anyAtomicType?) as xs:NMTOKEN*). They are
    ;; NOT in the atomic spine above — a list value is a sequence — so
    ;; the spine loop cannot reach them, and the table said the engine
    ;; has no such function while the engine answered
    ;; `xs:NMTOKENS('a b')` perfectly well. The Swift port consumes this
    ;; table as its static context, so 365 survey cases refused with
    ;; XPST0017 on a function the REC defines (the streaming sets'
    ;; `DIMENSIONS!xs:NMTOKENS(.)!xs:decimal(.)`). Derived from
    ;; +XSD-LIST-TYPES+, the engine's own declaration, not a second
    ;; list typed here.
    (dolist (type (sort (mapcar (lambda (entry) (symbol-name (car entry)))
                                (copy-list (sym-value "+XSD-LIST-TYPES+"
                                                      "CL-XML-VOCABULARIES/EVAL")))
                        #'string<))
      (push (list +xs-constructor-namespace+ type 1 1) rows))
    (sort (nreverse rows)
          (lambda (a b)
            (cond ((string/= (first a) (first b)) (string< (first a) (first b)))
                  ((string/= (second a) (second b)) (string< (second a) (second b)))
                  (t (< (third a) (third b))))))))

;;; THE LANGUAGE COLUMN (internal record of 2026-10-30 S2; Rust plan-0049 P4, F4). A row says
;;; which F&O catalogues declare its name at its arity, read from the
;;; engine's own tables derived from the two documents
;;; (src/eval/fn-signatures-derived.lisp, fn-signatures-40-derived.lisp),
;;; never typed here: a 3.1 static context resolves a call only against a
;;; name it declares (XPath 3.1 §3.1.5.1: otherwise XPST0017), and the rows
;;; F&O 4.0 added — the options arities doc#2, doc-available#2, parse-xml#2,
;;; parse-xml-fragment#2, and the 4.0 functions — are otherwise rows a 3.1
;;; port cannot tell from 3.1's.
(defparameter +function-languages+
  '((:fo31-and-fo40 "3.1 4.0" "declared by F&O 3.1 and by F&O 4.0")
    (:fo31-only "3.1" "declared by F&O 3.1, not by F&O 4.0 (withdrawn or changed)")
    (:fo40-only "4.0" "declared by F&O 4.0 only: a 3.1 static context does not have it (XPST0017)")
    (:engine-only "engine" "declared by neither catalogue: XSLT's functions, an xs: constructor F&O does not list, the engine's own"))
  "(KEY spelling gloss) for each value of the function table's language
   column, in printing order.")

(defparameter +fo-notation-anchors+
  '("func-signatures" "id-function-calls" "id-function-signatures-signature")
  "Sections whose rows are F&O's worked example of how to READ a signature
   (fn:function-name, fn:median), not functions the catalogue declares —
   both derived tables' headers say so.")

(defun fo-declared-arities (version)
  "(namespace . local) -> the arity ranges ((low . high) ..., HIGH NIL
   unbounded) the F&O VERSION (:|3.1| or :|4.0|) catalogue declares. A 3.1
   row is (PREFIX LOCAL ARITY VARARGS-P RETURN ANCHOR CONTEXT ARGS), a
   variadic row unbounded from ARITY; a 4.0 row is (PREFIX LOCAL ARITY
   MIN-ARITY VARARGS-P RETURN ANCHOR ARGS), MIN-ARITY to ARITY, unbounded
   when VARARGS-P or its last parameter is written `T ...' (fn:concat)."
  (let ((table (make-hash-table :test #'equal)))
    (flet ((add (prefix local range anchor)
             (let ((uri (cdr (assoc prefix +fo-prefix-namespaces+ :test #'string=))))
               (when (and uri (not (member anchor +fo-notation-anchors+ :test #'string=)))
                 (push range (gethash (cons uri local) table)))))
           (ellipsis-p (type)
             (and (stringp type)
                  (let ((n (length type)))
                    (and (>= n 3) (string= "..." type :start2 (- n 3)))))))
      (ecase version
        (:|3.1|
         (dolist (row (cdr (assoc :fn-31 (sym-value "*DERIVED-FN-SIGNATURES*" "CL-XML-VOCABULARIES/EVAL"))))
           (destructuring-bind (prefix local arity varargs return anchor &rest more) row
             (declare (ignore return more))
             (add prefix local (cons arity (if varargs nil arity)) anchor))))
        (:|4.0|
         (dolist (row (cdr (assoc :fn-40 (sym-value "*DERIVED-FN-SIGNATURES-40*" "CL-XML-VOCABULARIES/EVAL"))))
           (destructuring-bind (prefix local arity minimum varargs return anchor args) row
             (declare (ignore return))
             (add prefix local
                  (cons minimum (if (or varargs (ellipsis-p (first (car (last args))))) nil arity))
                  anchor))))))
    table))

(defparameter +fo40-index-prefixes+ '("fn" "map" "array" "math" "xs")
  "The namespaces of F&O 4.0 whose functions CL's 4.0 signature index carries
   (internal record of 2026-11-06 S2; David, internal record of 2026-11-06 Q1; Rust plan-0093 Q4's \"every 4.0
   function\"): fn: alone until emitter version 4, when the keys became
   prefixed (SIGNATURE-KEY) and a `local#arity' no longer had to name one
   function. op: (operators) and eg: (F&O's examples) name nothing callable.")

(defun fo40-signature-entries ()
  "The signatures of CL's F&O 4.0 signature index (internal record of 2026-11-05 Q2, internal record of 2026-11-05
   S2), for the exports' 4.0 tables (internal record of 2026-11-06 S2b, Rust plan-0093 Q4):
   (VALUES FIXED VARIADIC).

   FIXED is ((LOCAL ARITY (PARAM …) RETURN PREFIX) …) — *FN-SIGNATURES*' row
   shape with the function's F&O prefix after it — one row per arity F&O 4.0
   declares (MIN-ARITY to DECLARED-ARITY of each row of
   *DERIVED-FN-SIGNATURES-40*) in the namespaces +FO40-INDEX-PREFIXES+ names,
   in the table's order, the types those EVAL::%DERIVED-SIGNATURE-ROW
   answers under 4.0 — the last row whose arity range includes the arity,
   the declared types the engine's 4.0 static context reads. VARIADIC is
   ((LOCAL MINIMUM PARAM RETURN PREFIX) …) for a row whose last parameter is
   written `T ...' (fn:concat), PARAM without the marker, as
   *FN-VARIADIC-SIGNATURES* is for 3.1.

   The rows of the notation section (+FO-NOTATION-ANCHORS+) are F&O's worked
   examples of how to read a signature, not functions, and are left out as
   the 3.1 table leaves them out. fn: alone until emitter version 4
   (internal record of 2026-11-06 S2), the keys being `local#arity'; map:, array:, math: and xs:
   since, each key SIGNATURE-KEY's. Which rows an export carries is
   EXPORTABLE-SIGNATURE-P's, the 3.1 rows' judgment, each type read by
   FO40-DECLARED-TYPE."
  (let ((version (find-symbol "*LANGUAGE-VERSION*" "CL-XML-VOCABULARIES/COERCION-KERNEL"))
        (row-of (find-symbol "%DERIVED-SIGNATURE-ROW" "CL-XML-VOCABULARIES/EVAL"))
        (fixed '())
        (variadic '()))
    (progv (list version) (list :|4.0|)
      (dolist (row (cdr (assoc :fn-40 (sym-value "*DERIVED-FN-SIGNATURES-40*" "CL-XML-VOCABULARIES/EVAL"))))
        (destructuring-bind (prefix local declared minimum varargs return anchor args) row
          (when (and (member prefix +fo40-index-prefixes+ :test #'string=)
                     (not (member anchor +fo-notation-anchors+ :test #'string=)))
            (let* ((last-type (first (car (last args))))
                   (marker (and last-type (search " ..." last-type))))
              (if (or varargs marker)
                  (push (list local minimum (string-trim " " (subseq last-type 0 marker)) return prefix) variadic)
                  (loop for arity from minimum to declared
                        unless (find-if (lambda (e) (and (string= (fifth e) prefix) (string= (first e) local)
                                                         (= (second e) arity)))
                                        fixed)
                          do (destructuring-bind (params result) (funcall row-of prefix local arity)
                               (push (list local arity params result prefix) fixed)))))))))
    (values (nreverse fixed) (nreverse variadic))))

(defparameter +xslt-declared-signatures+
  '(("copy-of" 0 "xslt-30#func-copy-of" "fn:copy-of() as item()")
    ("copy-of" 1 "xslt-30#func-copy-of" "fn:copy-of($input as item()*) as item()*"))
  "The rows of FN::*XSLT-FN-SIGNATURES* the 3.1 index carries, each with the
   specification that declares it (KEY#ANCHOR) and that declaration's
   signature as it is written there: (LOCAL ARITY ANCHOR SIGNATURE). A hand
   row is carried only when its types are the declaration's (internal record of 2026-11-09 S1,
   S2; David, Swift plan-0133 Q4: name the declaring draft of every row
   emitted, or drop it). fn:snapshot#0/#1 are not here: the hand rows say
   `() as node()*' and `(node()*) as node()*', where xslt-30#func-snapshot
   declares `fn:snapshot() as item()' and `fn:snapshot($input as item()*)
   as item()*' (internal record of 2026-11-09/s1-undeclared.tsv). test/xqueryx-tests.lisp's
   internal record of 2026-11-09 cell holds each SIGNATURE to its anchor's text.")

(defun fo31-signature-entries ()
  "The rows of the export's 3.1 signature index (FunctionSignatures.table,
   FUNCTION_SIGNATURES), ((LOCAL ARITY (PARAM …) RETURN PREFIX) …), the shape
   FO40-SIGNATURE-ENTRIES answers: every row F&O 3.1 declares in the four
   callable namespaces — fn:, map:, array:, math: — as
   EVAL::*DERIVED-FN-SIGNATURES* reads it out of the document, the notation
   section (+FO-NOTATION-ANCHORS+) left out, then the XSLT rows
   +XSLT-DECLARED-SIGNATURES+ names, from FN::*XSLT-FN-SIGNATURES*.

   Until emitter version 5 (internal record of 2026-11-09 S2; David, Rust plan-0134 Q1) the index
   read FN::*FN-SIGNATURES*, the fn: rows alone: F&O 3.1's 46
   map:/array:/math: rows were in no table of the export, and the Rust port
   carried them itself (xdm::rt::carried). The fn: rows' types are the same
   strings *FN-SIGNATURES* holds (EVAL::INSTALL-DERIVED-FN-SIGNATURES copies
   them from the same table), so their rendering is unchanged."
  (let ((rows '()))
    (dolist (row (cdr (assoc :fn-31 (sym-value "*DERIVED-FN-SIGNATURES*" "CL-XML-VOCABULARIES/EVAL"))))
      (destructuring-bind (prefix local arity varargs return anchor context args) row
        (declare (ignore varargs context))
        (when (and (member prefix '("fn" "map" "array" "math") :test #'string=)
                   (not (member anchor +fo-notation-anchors+ :test #'string=)))
          (push (list local arity args return prefix) rows))))
    (dolist (entry (sym-value "*XSLT-FN-SIGNATURES*" "CL-XML-VOCABULARIES/FN"))
      (destructuring-bind (local arity params return) entry
        (when (find-if (lambda (d) (and (string= (first d) local) (= (second d) arity)))
                       +xslt-declared-signatures+)
          (push (list local arity params return "fn") rows))))
    (nreverse rows)))

(defun arity-range-covered-p (ranges low high)
  "Do RANGES ((low . high) ..., HIGH NIL unbounded) cover every arity from
   LOW to HIGH (HIGH NIL: LOW and up)?"
  (flet ((covered (a)
           (some (lambda (r) (and (<= (car r) a) (or (null (cdr r)) (<= a (cdr r))))) ranges)))
    (if high
        (loop for a from low to high always (covered a))
        (let ((open (loop for r in ranges unless (cdr r) minimize (car r))))
          (and (some (lambda (r) (null (cdr r))) ranges)
               (loop for a from low below open always (covered a)))))))

(defun function-table-languages (rows)
  "The language column of ROWS ((uri local min max) ...): per row a key of
   +FUNCTION-LANGUAGES+, both derived tables read once."
  (let ((fo31 (fo-declared-arities :|3.1|))
        (fo40 (fo-declared-arities :|4.0|)))
    (loop for (uri local low high) in rows
          for in31 = (arity-range-covered-p (gethash (cons uri local) fo31) low high)
          for in40 = (arity-range-covered-p (gethash (cons uri local) fo40) low high)
          collect (cond ((and in31 in40) :fo31-and-fo40)
                        (in31 :fo31-only)
                        (in40 :fo40-only)
                        (t :engine-only)))))

(defparameter +schema-component-tables+
  '("XSD-VOCABULARY-ELEMENTS" "XSD-VOCABULARY-ATTRIBUTES"
    "XSD-VOCABULARY-SIMPLE-TYPES" "XSD-VOCABULARY-COMPLEX-TYPES"
    "XSD-VOCABULARY-GROUPS" "XSD-VOCABULARY-ATTRIBUTE-GROUPS")
  "The accessors of every name-keyed table of a registered vocabulary — one
   per kind of top-level schema component src/xsd/symbol-walker.lisp interns
   and exports a symbol for. Until internal record of 2026-10-30 S1 only the first, third and
   fourth were asked, so an attribute group or a model group in a function
   namespace read as a function declared and not implemented.")

(defun schema-declared-symbol-p (symbol)
  "T when SYMBOL names a schema element/type declaration rather than
   a candidate for a missing `fn:`-family function.

   Arc 6c (2026-08-21): fn:analyze-string's result is validated
   against F&O's OWN analyze-string-result schema (§5.6.6), which
   necessarily targets the real xpath-functions namespace — the same
   namespace, and so the SAME CL package (COM.AFLUENTLIFE.FN), every
   real `fn:` function symbol lives in (src/xsd/symbol-walker.lisp's
   INTERN-VOCAB-SYMBOL interns+exports one symbol per declared
   element/type, into whichever package that namespace URI maps to —
   foundational, and correct; a namespace hosting both functions and
   a spec-fixed result schema is a genuine, permanent overlap, not a
   one-off accident to route around at the schema's call site).

   Without this check, DECLARED-NOT-IMPLEMENTED could only ask
   `(and (exported) (not (fboundp)))`, which cannot tell a schema
   declaration from an actually-missing function — measured: walking
   the schema populated this list with analyze-string-result/match/
   group/non-match plus synthesised -type names for the referenced
   (non-anonymous) elements' canonical complex types.

   Two signals, matching the two ways this codebase's schema layer
   marks a symbol as schema-owned rather than function-owned:
   - CANONICALISATION.LISP's REGISTER-AND-BIND attaches the built
     canonical XSD-TYPE to the symbol via `(get sym 'xsd-type)` —
     its own docstring names this as the intended way to ask
     \"is this symbol a canonicalised schema type\".
   - A plain element-declaration name (no canonical-type property of
     its own) is checked against every registered vocabulary's own
     component tables (+SCHEMA-COMPONENT-TABLES+: elements, attributes,
     simple and complex types, groups, attribute groups) — string-keyed
     by local name — restricted to vocabularies whose PACKAGE is EQ to
     SYMBOL's home package, so a same-named but unrelated function in
     a DIFFERENT namespace's package is never excluded by mistake."
  (or (let ((prop (find-symbol "XSD-TYPE" "CL-XML-VOCABULARIES/XSD")))
        (and prop (get symbol prop)))
      (let ((name (symbol-name symbol))
            (pkg (symbol-package symbol))
            (all-vocabularies (find-symbol "ALL-VOCABULARIES" "CL-XML-VOCABULARIES/XSD")))
        (and all-vocabularies (fboundp all-vocabularies)
             (some (lambda (vocab)
                     (and (eq (funcall (find-symbol "XSD-VOCABULARY-PACKAGE" "CL-XML-VOCABULARIES/XSD") vocab)
                              pkg)
                          ;; every table a schema walk interns names from
                          ;; (+SCHEMA-COMPONENT-TABLES+): an attribute group
                          ;; too — F&O's schema-for-json.xsd, walked on the
                          ;; first json-to-xml validate=true(), exports
                          ;; fn::|key-group|, which read as `declared, not
                          ;; implemented' in an image that had run the QT3
                          ;; export first (Rust plan-0049 F2, internal record of 2026-10-30 S1)
                          (some (lambda (accessor)
                                  (nth-value 1 (gethash name (funcall (find-symbol accessor "CL-XML-VOCABULARIES/XSD") vocab))))
                                +schema-component-tables+)))
                   (funcall all-vocabularies))))))

(defun vocabulary-declared-names (package-name)
  "The local names the vocabulary PACKAGE-NAME (\"com.afluentlife.fn\")
   DECLARES: the :EXPORTS of the CL-XML-XMLNS:DEFINE-XML-VOCABULARY form
   in src/vocab/ whose :FULL-NAME it is, read from the file, sorted and
   without duplicates; NIL when no form names it.

   READ FROM THE SOURCE, NOT THE PACKAGE (internal record of 2026-10-30 S2). The package's
   external symbols are these AND every name a schema walk has exported
   since the image started (src/xsd/symbol-walker.lisp's
   INTERN-VOCAB-SYMBOL): F&O's own result schemas and any schema a query
   or stylesheet imports for the namespace. The source's list is the same
   in every image, whatever ran before."
  ;; the wild name merged onto the directory: SYSTEM-RELATIVE-PATHNAME reads
  ;; `*.lisp' as a literal name, and DIRECTORY then finds nothing
  (dolist (file (directory (merge-pathnames "*.lisp" (asdf:system-relative-pathname
                                                      :cl-xml-vocabularies "src/vocab/"))))
    (with-open-file (in file :external-format :utf-8)
      (let ((*read-eval* nil)
            (*package* (find-package "CL-USER")))
        ;; each file READ in its own package, as the compiler reads it: a
        ;; file's IN-PACKAGE is followed when its package exists, so a
        ;; package-local nickname the file's package declares resolves —
        ;; src/vocab/eqname.lisp's `host:' (internal record of 2026-12-09), which CL-USER
        ;; does not have, and READ refused the whole walk
        (loop for form = (read in nil in)
              until (eq form in)
              when (and (consp form)
                        (symbolp (first form))
                        (string= (symbol-name (first form)) "IN-PACKAGE")
                        (find-package (second form)))
                do (setf *package* (find-package (second form)))
              when (and (consp form)
                        (symbolp (first form))
                        (string= (symbol-name (first form)) "DEFINE-XML-VOCABULARY")
                        (equal (getf (cddr form) :full-name) package-name))
                do (return-from vocabulary-declared-names
                     (sort (remove-duplicates (copy-list (getf (cddr form) :exports)) :test #'string=)
                           #'string<)))))))

(defun declared-not-implemented ()
  "((uri local ...) ...) — the names each function namespace's vocabulary
   DECLARES (VOCABULARY-DECLARED-NAMES, read from src/vocab/) with no
   defun.

   Until internal record of 2026-10-30 S2 the candidates were the package's EXTERNAL symbols,
   less those SCHEMA-DECLARED-SYMBOL-P found in a vocabulary the image
   still held. That asked the image's history twice: what schema walks had
   exported, and which of their vocabularies were still registered. Gate
   i41 (9701393d): engine-gaps' gap166 walks F&O 4.0's schema for
   fn:csv-to-xml's result (ENGINE-SCHEMA-VOCABULARY), exporting fn:csv,
   fn:columns, fn:column, fn:rows, fn:row and fn:field; an xqueryx test
   then calls FORGET-ENGINE-SCHEMA-VOCABULARIES, so the symbols stayed
   exported and no vocabulary named them — six names of a schema read as
   six functions declared and not implemented. The declared list does not
   move with what ran before."
  (loop for (uri . package-name) in (function-namespace-packages)
        for package = (find-package package-name)
        for names = (and package
                         (loop for local in (vocabulary-declared-names package-name)
                               for symbol = (find-symbol local package)
                               unless (and symbol (fboundp symbol))
                                 collect local))
        when names collect (cons uri names)))

(defun emit-function-table (stream)
  (banner stream "Function identity — the tier-0 id space.")
  (format stream "//  ONE row per (namespace, local name, arity); one row per~%")
  (format stream "//  variadic family. **The row INDEX is the FunctionID.**~%")
  (format stream "//~%")
  (format stream "//  Ids are not stable across engine versions and nothing may~%")
  (format stream "//  persist them: not to disk, not into IR JSON, not across~%")
  (format stream "//  processes. The only coupling is between the generated files~%")
  (format stream "//  of one commit, which check-drift guards.~%")
  (format stream "//~%")
  (format stream "//  Order is (namespaceURI, localName, arity), which puts xs:~%")
  (format stream "//  (2001) before fn: (2005). Deterministic and source-free;~%")
  (format stream "//  nobody may care about the numbers.~%~%")
  (let* ((rows (function-table-rows))
         (languages (function-table-languages rows)))
    (format stream "public enum FunctionTable {~%~%")
    (format stream "    /// Which F&O catalogues declare a row's name at its arity, read from~%")
    (format stream "    /// the engine's tables derived from F&O 3.1 and F&O 4.0. A 3.1 static~%")
    (format stream "    /// context has no `fo40Only` row (XPath 3.1 §3.1.5.1: XPST0017).~%")
    (check-raw-enum-cases +function-languages+ "FunctionTable.Language")
    (format stream "    public enum Language: String, Sendable {~%")
    (loop for (key spelling gloss) in +function-languages+
          do (format stream "        /// ~a~%        case ~a = ~a~%"
                     gloss (swift-identifier (symbol-name key)) (swift-string spelling)))
    (format stream "    }~%~%")
    (format stream "    public struct Row: Sendable, Equatable {~%")
    (format stream "        public let namespaceURI: String~%")
    (format stream "        public let localName: String~%")
    (format stream "        public let minArity: Int~%")
    (format stream "        /// nil = variadic, accepting minArity and up.~%")
    (format stream "        public let maxArity: Int?~%")
    (format stream "        public let language: Language~%")
    (format stream "    }~%~%")
    (format stream "    /// ~a rows. The index is the id. By language:~{ ~a ~a~^,~}.~%" (length rows)
            (loop for (key) in +function-languages+
                  append (list (count key languages) (swift-identifier (symbol-name key)))))
    (format stream "    public static let rows: [Row] = [~%")
    (loop for row in rows
          for language in languages
          do (destructuring-bind (uri local low high) row
               (format stream "        Row(namespaceURI: ~a, localName: ~a, minArity: ~a, maxArity: ~a, language: .~a),~%"
                       (swift-string uri) (swift-string local) low
                       (if high (format nil "~a" high) "nil")
                       (swift-identifier (symbol-name language)))))
    (format stream "    ]~%~%")

    (format stream "    /// Argument conventions by id; nil where none are declared.~%")
    (format stream "    ///~%")
    (format stream "    /// The conventions table is keyed by fn: LOCAL NAME — the~%")
    (format stream "    /// positions apply across every arity of a name — so this~%")
    (format stream "    /// column is that table joined onto the rows here.~%")
    (format stream "    public static let conventions: [[ArgConvention]?] = [~%")
    (let ((by-name (sym-value "*FN-ARG-CONVENTIONS*" "CL-XML-VOCABULARIES/EVAL"))
          (fn-uri "http://www.w3.org/2005/xpath-functions"))
      (dolist (row rows)
        (destructuring-bind (uri local low high) row
          (declare (ignore low high))
          (let ((entry (and (string= uri fn-uri) (assoc local by-name :test #'string=))))
            (if entry
                (format stream "        [~{~a~^, ~}],~%"
                        (mapcar #'convention-swift (rest entry)))
                (format stream "        nil,~%"))))))
    (format stream "    ]~%~%")

    (format stream "    /// Names this engine's vocabulary DECLARES and does not~%")
    (format stream "    /// implement — no defun, so no lambda list, so no arity and~%")
    (format stream "    /// no row above.~%")
    (format stream "    ///~%")
    (format stream "    /// They are here so a diagnostic can say `declared, not~%")
    (format stream "    /// implemented` rather than `no such function`: the~%")
    (format stream "    /// difference is invisible to a user and the arbitrary line~%")
    (format stream "    /// between them was a design-review finding (spec §5.1). A name~%")
    (format stream "    /// listed here never resolves, at any arity.~%")
    (dictionary-literal stream "    public static let declaredNotImplemented: [String: Set<String>] ="
      (lambda (stream)
        (dolist (entry (declared-not-implemented))
          (format stream "        ~a: [~{~a~^, ~}],~%"
                  (swift-string (car entry)) (mapcar #'swift-string (cdr entry))))))
    (format stream "    ]~%")
    (format stream "}~%")))

(defun emit-swift-left-out (stream left-out)
  "The `leftOut' dictionary of a signature enum: LEFT-OUT is ((KEY REASONS) …),
   the catalogue's keys the table does not carry (UNRENDERABLE-REASONS), each
   written with its reasons joined by a space, sorted by key, after a gloss
   of every reason they name (internal record of 2026-11-06 S1; Swift plan-0100 Q3)."
  (let ((named (sort (remove-duplicates (loop for (nil reasons) in left-out append reasons)
                                        :test #'string=)
                     #'string<)))
    (format stream "    /// The keys the catalogue declares that `table' leaves out, each with~%")
    (format stream "    /// why: a key in neither is one the catalogue does not declare.~%")
    (dolist (reason named)
      (format stream "    ///   ~a — ~a~%" reason
              (or (second (assoc reason +left-out-reasons+ :test #'string=))
                  "an item type no SequenceType case renders, by its IR head"))))
  (dictionary-literal stream "    public static let leftOut: [String: String] ="
    (lambda (stream)
      (loop for (key reasons) in (sort (copy-list left-out) #'string< :key #'first)
            do (format stream "        ~a: ~a,~%" (swift-string key)
                       (swift-string (format nil "~{~a~^ ~}" reasons))))))
  (format stream "    ]~%~%"))

(defun emit-fn-signatures (stream)
  (banner stream "Declared signatures of F&O 3.1 (fn:, map:, array:, math:), as sequence types.")
  ;; QName, for .namedNode (emitter version 4, internal record of 2026-11-06 S3)
  (format stream "import XDM~%~%")
  ;; the declaring documents of every row (internal record of 2026-11-09 S2; David, Swift
  ;; plan-0133 Q4)
  (format stream "//  Declared by: F&O 3.1 (fn-31), every row but fn:copy-of#0 and #1,~%")
  (format stream "//  which XSLT 3.0 declares (xslt-30#func-copy-of). fn:error's result is~%")
  (format stream "//  F&O 3.1's none (.noneType): no value matches it, not even ().~%//~%")
  (format stream "//  Emitted as SequenceType EXPRESSIONS rather than as text.~%")
  (format stream "//  The CL side declares these as spec strings and parses them~%")
  (format stream "//  with the engine's own XPath parser; rendering the parsed~%")
  (format stream "//  form here means the port needs no sequence-type parser of~%")
  (format stream "//  its own — which is the whole point, since a second type~%")
  (format stream "//  reader is a second thing to disagree with the first.~%")
  (format stream "//~%")
  (format stream "//  A function ABSENT from this table keeps the arity-only~%")
  (format stream "//  answer for typed function tests. Coverage is partial by~%")
  (format stream "//  declaration, not by accident: see src/fn/signatures.lisp.~%~%")
  (format stream "//  Sendable: these are immutable rows in a static table that~%")
  (format stream "//  every thread reads and none writes. Marked so the table can~%")
  (format stream "//  be a `static let` under strict concurrency (the engine builds~%")
  (format stream "//  with StrictConcurrency on every target since 2026-08-16).~%")
  (format stream "public struct FunctionSignature: Sendable {~%")
  (format stream "    public let parameters: [SequenceType]~%")
  (format stream "    public let result: SequenceType~%~%")
  (format stream "    /// Public because a HOST writes one: a function~%")
  (format stream "    /// registered with a signature gets the XPath 3.1~%")
  (format stream "    /// §3.1.5.2 conversion rules applied to its arguments~%")
  (format stream "    /// and its result. The implicit memberwise init of a~%")
  (format stream "    /// public struct is internal, which made the type~%")
  (format stream "    /// readable and unbuildable from outside.~%")
  (format stream "    public init(parameters: [SequenceType], result: SequenceType) {~%")
  (format stream "        self.parameters = parameters~%")
  (format stream "        self.result = result~%")
  (format stream "    }~%")
  (format stream "}~%~%")
  (format stream "public struct VariadicSignature: Sendable {~%")
  (format stream "    public let minimumArity: Int~%")
  (format stream "    public let parameter: SequenceType~%")
  (format stream "    public let result: SequenceType~%")
  (format stream "}~%~%")
  (format stream "public enum FunctionSignatures {~%")
  (format stream "    /// Keyed by `prefix:localName#arity` (`fn:abs#1`), the spelling~%")
  (format stream "    /// a named function reference uses, under F&O's prefix.~%")
  (let ((rows nil)
        (left-out nil))
    ;; F&O 3.1's rows of all four callable namespaces and the XSLT rows
    ;; declared as written (FO31-SIGNATURE-ENTRIES, emitter version 5,
    ;; internal record of 2026-11-09 S2): fn:error's `none' is carried as .noneType; a row
    ;; naming a type SequenceType has no case for is still left out
    ;; (EXPORTABLE-SIGNATURE-P), and none does
    (dolist (entry (fo31-signature-entries))
      (destructuring-bind (name arity params return prefix) entry
        (let ((parse (find-symbol "PARSE-DECLARED-TYPE" "CL-XML-VOCABULARIES/FN")))
          (unless (exportable-signature-p entry)
            (push (list (signature-key prefix name arity) (unrenderable-reasons entry)) left-out))
          (when (exportable-signature-p entry)
            (push (list (signature-key prefix name arity)
                        (mapcar (lambda (p) (swift-sequence-type (funcall parse p))) params)
                        (swift-sequence-type (funcall parse return)))
                  rows)))))
    (dictionary-literal stream "    public static let table: [String: FunctionSignature] ="
      (lambda (stream)
        (dolist (row (sort (nreverse rows) #'string< :key #'first))
          (destructuring-bind (key params return) row
            (format stream "        ~a: FunctionSignature(~%" (swift-string key))
            (format stream "            parameters: [~{~a~^,~%                         ~}],~%" params)
            (format stream "            result: ~a),~%" return)))))
    (format stream "    ]~%~%")
    (emit-swift-left-out stream left-out))
  ;; Variadic functions are a RULE, not a list. fn:concat is the only
  ;; one in F&O 3.1, and it is not variadic as a value: a named
  ;; reference fixes the arity, so concat#3 has a completely known
  ;; fixed-arity type. Emitting the rule lets the port synthesise the
  ;; signature at whatever arity is asked for.
  (format stream "    /// Functions admitting any arity above a minimum, with~%")
  (format stream "    /// every parameter of one type. A named reference FIXES the~%")
  (format stream "    /// arity (§3.1.6), so each one yields an ordinary~%")
  (format stream "    /// fixed-arity function type — there is no variadic function~%")
  (format stream "    /// TYPE in XPath for anything to depend on. Keyed by the~%")
  (format stream "    /// function's `prefix:localName` (`fn:concat`).~%")
  (dictionary-literal stream "    public static let variadic: [String: VariadicSignature] ="
    (lambda (stream)
      (dolist (entry (sym-value "*FN-VARIADIC-SIGNATURES*" "CL-XML-VOCABULARIES/FN"))
        (destructuring-bind (name minimum parameter return) entry
          (let ((parse (find-symbol "PARSE-DECLARED-TYPE" "CL-XML-VOCABULARIES/FN")))
            (format stream "        ~a: VariadicSignature(minimumArity: ~a,~%"
                    (swift-string (signature-key "fn" name)) minimum)
            (format stream "                              parameter: ~a,~%"
                    (swift-sequence-type (funcall parse parameter)))
            (format stream "                              result: ~a),~%"
                    (swift-sequence-type (funcall parse return))))))))
  (format stream "    ]~%~%")
  (format stream "    /// The signature for NAME (`prefix:localName`, `fn:abs`) at~%")
  (format stream "    /// ARITY, synthesising the variadic case. Absent means no~%")
  (format stream "    /// signature this table carries (`leftOut` says which are~%")
  (format stream "    /// declared), and callers fall back to checking arity alone.~%")
  (format stream "    public static func signature(_ name: String, arity: Int)~%")
  (format stream "        -> FunctionSignature? {~%")
  (format stream "        if let exact = table[\"\\(name)#\\(arity)\"] { return exact }~%")
  (format stream "        guard let rule = variadic[name], arity >= rule.minimumArity else {~%")
  (format stream "            return nil~%")
  (format stream "        }~%")
  (format stream "        return FunctionSignature(~%")
  (format stream "            parameters: Array(repeating: rule.parameter, count: arity),~%")
  (format stream "            result: rule.result)~%")
  (format stream "    }~%~%")

  ;; The same data indexed by FunctionID — the property list's
  ;; signature column. Emitted from the SAME row order as
  ;; FunctionTable, by calling the same function, so the two cannot
  ;; drift into disagreeing about which id is which.
  (format stream "    // ---- The signature column, by id -------------------------~%~%")
  (format stream "    /// Indexed by `FunctionTable.rows`. nil = no declared~%")
  (format stream "    /// signature, and a typed function test on that id answers by~%")
  (format stream "    /// arity alone. Sparse by declaration, not by accident.~%")
  (format stream "    public static let byID: [FunctionSignature?] = [~%")
  ;; every namespace of the index since emitter version 5 (internal record of 2026-11-09 S2):
  ;; a map:, array: or math: id has its row too
  (let ((signatures (fo31-signature-entries))
        (parse (find-symbol "PARSE-DECLARED-TYPE" "CL-XML-VOCABULARIES/FN")))
    (dolist (row (function-table-rows))
      (destructuring-bind (uri local low high) row
        (let ((entry (and high
                          (find-if (lambda (e) (and (string= (first e) local)
                                                    (= (second e) low)
                                                    (equal (cdr (assoc (fifth e) +fo-prefix-namespaces+
                                                                       :test #'string=))
                                                           uri)))
                                   signatures))))
          (if (and entry (exportable-signature-p entry))
              (destructuring-bind (name arity params return prefix) entry
                (declare (ignore name arity prefix))
                (format stream "        FunctionSignature(parameters: [~{~a~^, ~}], result: ~a),~%"
                        (mapcar (lambda (p) (swift-sequence-type (funcall parse p))) params)
                        (swift-sequence-type (funcall parse return))))
              (format stream "        nil,~%"))))))
  (format stream "    ]~%~%")
  (format stream "    /// The variadic rule for a variadic id, by id; nil for every~%")
  (format stream "    /// fixed-arity row. A variadic row has no entry in `byID` —~%")
  (format stream "    /// its signature is synthesised at the arity asked for.~%")
  (format stream "    public static let variadicByID: [VariadicSignature?] = [~%")
  (let ((variadics (sym-value "*FN-VARIADIC-SIGNATURES*" "CL-XML-VOCABULARIES/FN"))
        (fn-uri "http://www.w3.org/2005/xpath-functions")
        (parse (find-symbol "PARSE-DECLARED-TYPE" "CL-XML-VOCABULARIES/FN")))
    (dolist (row (function-table-rows))
      (destructuring-bind (uri local low high) row
        (declare (ignore low))
        (let ((entry (and (string= uri fn-uri) (null high)
                          (assoc local variadics :test #'string=))))
          (if entry
              (destructuring-bind (name minimum parameter return) entry
                (declare (ignore name))
                (format stream "        VariadicSignature(minimumArity: ~a, parameter: ~a, result: ~a),~%"
                        minimum
                        (swift-sequence-type (funcall parse parameter))
                        (swift-sequence-type (funcall parse return))))
              (format stream "        nil,~%"))))))
  (format stream "    ]~%")
  (format stream "}~%"))

(defun emit-fn-signatures-40 (stream)
  "FunctionSignaturesFO40.generated.swift: CL's F&O 4.0 signature index, the
   fn: rows FO40-SIGNATURE-ENTRIES answers, carried as FunctionSignatures'
   3.1 rows are (EXPORTABLE-SIGNATURE-P, each type read by
   FO40-DECLARED-TYPE), in FunctionSignatures.generated.swift's shapes, so a
   port can have a 4.0 static context (internal record of 2026-11-06 S2b, Rust plan-0093 Q4).
   Named apart from the Swift port's own FunctionSignatures40, which its
   tools/fo40-signatures.py writes from the same draft. Rendered under
   *RENDER-VERSION* :|4.0|, node() a GNode; since emitter version 5
   (internal record of 2026-11-09 S2) every key is carried, the choice, enumeration, record,
   JNode and GNode types in forms of their own, and leftOut is empty."
  (banner stream "Declared signatures of F&O 4.0 (fn:, map:, array:, math:, xs:), as sequence types.")
  ;; QName, for .namedNode (emitter version 4, internal record of 2026-11-06 S3)
  (format stream "import XDM~%~%")
  (format stream "//  CL's F&O 4.0 signature index: for every arity F&O 4.0 declares~%")
  (format stream "//  a fn:, map:, array:, math: or xs: function at (each key the~%")
  (format stream "//  function's prefix:localName#arity), the declared types the engine's 4.0 static~%")
  (format stream "//  context reads, parsed by the engine's own 4.0 grammar. The~%")
  (format stream "//  draft is specs/functions-and-operators-40.xml in this export~%")
  (format stream "//  (fn-40@2026-10-28), which declares every row.~%")
  (format stream "//  Every key is carried: a choice item type is .choice, an~%")
  (format stream "//  enumeration .enumeration, a labeled record .namedRecord by its~%")
  (format stream "//  name, a JNode .jnode, node() — a GNode under 4.0 — .gnode,~%")
  (format stream "//  xnode() the port's node, a map keyed by a choice .mapKeyed.~%")
  (format stream "//  `leftOut' names a key a later draft's type has no case for;~%")
  (format stream "//  a key in neither is not declared.~%~%")
  (let ((*render-version* :|4.0|))
    (multiple-value-bind (fixed variadic) (fo40-signature-entries)
      (let ((rows (loop for entry in fixed
                        when (exportable-signature-p entry :parse #'fo40-declared-type)
                          collect (destructuring-bind (name arity params return prefix) entry
                                    (list (signature-key prefix name arity)
                                          (mapcar (lambda (p) (swift-sequence-type (fo40-declared-type p))) params)
                                          (swift-sequence-type (fo40-declared-type return))))))
            (left-out (loop for entry in fixed
                            unless (exportable-signature-p entry :parse #'fo40-declared-type)
                              collect (list (signature-key (fifth entry) (first entry) (second entry))
                                            (unrenderable-reasons entry :parse #'fo40-declared-type)))))
        (format stream "public enum FunctionSignaturesFO40 {~%")
        (format stream "    /// Keyed by `prefix:localName#arity`, as FunctionSignatures.table is.~%")
        (dictionary-literal stream "    public static let table: [String: FunctionSignature] ="
          (lambda (stream)
            (dolist (row (sort rows #'string< :key #'first))
              (destructuring-bind (key params return) row
                (format stream "        ~a: FunctionSignature(~%" (swift-string key))
                (format stream "            parameters: [~{~a~^,~%                         ~}],~%" params)
                (format stream "            result: ~a),~%" return)))))
        (format stream "    ]~%~%")
        (emit-swift-left-out stream left-out)
        (format stream "    /// Functions admitting any arity above a minimum, every parameter~%")
        (format stream "    /// of one type (F&O 4.0's `T ...': fn:concat), keyed by `prefix:localName`.~%")
        (dictionary-literal stream "    public static let variadic: [String: VariadicSignature] ="
          (lambda (stream)
            (dolist (entry variadic)
              (destructuring-bind (name minimum parameter return prefix) entry
                (when (exportable-signature-p (list name minimum (list parameter) return) :parse #'fo40-declared-type)
                  (format stream "        ~a: VariadicSignature(minimumArity: ~a,~%" (swift-string (signature-key prefix name)) minimum)
                  (format stream "                              parameter: ~a,~%"
                          (swift-sequence-type (fo40-declared-type parameter)))
                  (format stream "                              result: ~a),~%"
                          (swift-sequence-type (fo40-declared-type return))))))))
        (format stream "    ]~%~%")
        (format stream "    /// The signature for NAME (`prefix:localName`) at ARITY,~%")
        (format stream "    /// synthesising the variadic case. Absent means no signature~%")
        (format stream "    /// this table carries; `leftOut` says which are declared.~%")
        (format stream "    public static func signature(_ name: String, arity: Int)~%")
        (format stream "        -> FunctionSignature? {~%")
        (format stream "        if let exact = table[\"\\(name)#\\(arity)\"] { return exact }~%")
        (format stream "        guard let rule = variadic[name], arity >= rule.minimumArity else {~%")
        (format stream "            return nil~%")
        (format stream "        }~%")
        (format stream "        return FunctionSignature(~%")
        (format stream "            parameters: Array(repeating: rule.parameter, count: arity),~%")
        (format stream "            result: rule.result)~%")
        (format stream "    }~%")
        (format stream "}~%")))))

(defun emit-operator-table (stream)
  (banner stream "Binary operator precedence, for a precedence-climbing parser.")
  (format stream "//  The CL grammar expresses precedence STRUCTURALLY, as a chain~%")
  (format stream "//  of nonterminals. A hand-written parser wants the same facts as~%")
  (format stream "//  a TABLE, so climbing can be a loop rather than sixteen mutually~%")
  (format stream "//  recursive functions. The two parsers are written twice; the~%")
  (format stream "//  facts about spelling, binding power and associativity are~%")
  (format stream "//  declared once and emitted here.~%~%")
  (format stream "public struct BinaryOperator: Sendable {~%")
  (format stream "    public let spelling: String~%")
  (format stream "    /// The IR head this operator builds.~%")
  (format stream "    public let head: String~%")
  (format stream "    /// Higher binds tighter.~%")
  (format stream "    public let power: Int~%")
  (format stream "    public let isLeftAssociative: Bool~%")
  (format stream "}~%~%")
  (format stream "public enum OperatorTable {~%")
  (format stream "    public static let binary: [BinaryOperator] = [~%")
  (dolist (row (funcall (find-symbol "BINARY-OPERATOR-TABLE"
                                     "CL-XML-VOCABULARIES/PARSER")))
    (destructuring-bind (spelling head power associativity) row
      (format stream "        BinaryOperator(spelling: ~a, head: ~a, power: ~a, ~
isLeftAssociative: ~a),~%"
              (swift-string spelling)
              (swift-string (string-downcase (symbol-name head)))
              power
              (if (eq associativity :left) "true" "false"))))
  (format stream "    ]~%~%")
  (format stream "    /// Spelled with TWO keywords, so they cannot be lexed as~%")
  (format stream "    /// single operator tokens. Postfix, and their right operand~%")
  (format stream "    /// is a sequence type rather than an expression — which is~%")
  (format stream "    /// why they are not in the binary table: a climbing loop~%")
  (format stream "    /// would try to parse the type as an expression.~%")
  (format stream "    public static let typeOperators: [(head: String, first: String, second: String)] = [~%")
  (dolist (row (sym-value "*TYPE-OPERATOR-SPELLINGS*" "CL-XML-VOCABULARIES/PARSER"))
    (destructuring-bind (head first second) row
      (format stream "        (head: ~a, first: ~a, second: ~a),~%"
              (swift-string (string-downcase (symbol-name head)))
              (swift-string first) (swift-string second))))
  (format stream "    ]~%~%")
  (format stream "    /// Binding power of the prefix operators, tighter than every~%")
  (format stream "    /// binary operator above.~%")
  (format stream "    public static let unaryPower = 15~%~%")
  (format stream "    public static func binaryOperator(for spelling: String) -> BinaryOperator? {~%")
  (format stream "        binaryBySpelling[spelling]~%")
  (format stream "    }~%~%")
  (format stream "    private static let binaryBySpelling: [String: BinaryOperator] =~%")
  (format stream "        Dictionary(uniqueKeysWithValues: binary.map { ($0.spelling, $0) })~%")
  (format stream "}~%"))

(defun case-mapping-tables ()
  "The engine's case tables at its OWNED Unicode version, read ONCE for both
   ports: this file's EMIT-CASE-MAPPING and tools/emit-rust.lisp's print the
   same rows in the same order (internal record of 2026-12-12; the Swift port's plan-1048 REPORT,
   item 4). A plist:

     :VERSION — +OWNED-UNICODE-VERSION+, the version every table answers at.
     :UPPER, :LOWER, :FOLD — ((CODE . (CODE ...)) ...) sorted, one row per
       character whose full uppercase, lowercase out of context, or full
       case folding (CaseFolding C and F) is not itself. Each is ASKED OF
       THE ENGINE one character at a time (TO-UPPER-CASE, TO-LOWER-CASE,
       OWNED-CASEFOLD), so the ports agree with it by construction; one
       character is the whole mapping, since the engine's only
       locale-insensitive context, Final_Sigma, needs a cased letter before
       the sigma.
     :CASED, :CASE-IGNORABLE — ((START . END) ...) sorted inclusive ranges of
       the owned bits Final_Sigma reads (Unicode §3.13), OWNED-CASED and
       OWNED-CASE-IGNORABLE: the library's own readers, exported since
       internal record of 2026-12-12 (named with :: here until then).

   NEVER SB-UNICODE. Its predicates answer at the host SBCL's Unicode (15.0
   on 2.6.9), while the engine's case mapping answers at the owned version on
   every host (internal record of 2026-12-08); until internal record of 2026-12-12 the Rust module's two bit tables
   came from SB-UNICODE beside mappings from the owned tables, and disagreed
   with them by 272 Cased and 184 Case_Ignorable code points."
  (let ((cased (cl-xml-vocabularies/unicode:owned-cased (cl-xml-vocabularies/unicode:owned-tables)))
        (ignorable (cl-xml-vocabularies/unicode:owned-case-ignorable
                    (cl-xml-vocabularies/unicode:owned-tables)))
        (upper '()) (lower '()) (fold '()) (cased-ranges '()) (ignorable-ranges '()))
    (flet ((note-range (cp list)
             ;; LIST holds (start . end) newest first; extend it or open one.
             (if (and list (= (cdr (first list)) (1- cp)))
                 (progn (setf (cdr (first list)) cp) list)
                 (cons (cons cp cp) list)))
           (note-mapping (cp s mapped list)
             (if (string= mapped s) list (cons (cons cp (map 'list #'char-code mapped)) list))))
      (dotimes (cp #x110000)
        (unless (<= #xD800 cp #xDFFF)
          (let ((s (string (code-char cp))))
            (setf upper (note-mapping cp s (cl-xml-vocabularies/unicode:to-upper-case s) upper)
                  lower (note-mapping cp s (cl-xml-vocabularies/unicode:to-lower-case s) lower)
                  fold (note-mapping cp s (cl-xml-vocabularies/unicode:owned-casefold s) fold)))
          (when (= 1 (sbit cased cp)) (setf cased-ranges (note-range cp cased-ranges)))
          (when (= 1 (sbit ignorable cp)) (setf ignorable-ranges (note-range cp ignorable-ranges))))))
    (list :version cl-xml-vocabularies/unicode:+owned-unicode-version+
          :upper (nreverse upper) :lower (nreverse lower) :fold (nreverse fold)
          :cased (nreverse cased-ranges) :case-ignorable (nreverse ignorable-ranges))))

(defun emit-case-mapping (stream)
  "fn:upper-case / fn:lower-case (F&O 3.1 §5.4.7-8) and full case folding,
   as the five tables of CASE-MAPPING-TABLES — the Rust module's four
   (tools/emit-rust.lisp, the same rows in the same order) and FOLD, which
   fn:lang's caseless default match needs (F&O 3.1 §13.4: `a caseless
   default match as specified in section 3.13 of [The Unicode Standard]').
   The algorithm over them is the port's (Rust: xdm::unicode::{upper_case,
   lower_case}): map each scalar through UPPERCASE or LOWERCASE, else keep
   it; in LOWERCASE, U+03A3 becomes U+03C2 where Final_Sigma holds, read off
   CASED and CASE_IGNORABLE. Plain tuple arrays with their types written,
   so the type checker has nothing to infer (internal record of 2026-12-12: swiftc -typecheck
   of the whole file under one second)."
  (let ((tables (case-mapping-tables)))
    (banner stream "Unicode full case mapping, full case folding, and the two properties Final_Sigma reads.")
    (format stream "//  Derived from the engine's own case mapping, at its owned Unicode~%")
    (format stream "//  version, one character at a time: the Rust port's case_mapping.rs~%")
    (format stream "//  carries the same rows.~%~%")
    (format stream "public enum CaseMapping {~%")
    (format stream "    /// The Unicode version every table answers at: the engine's owned version.~%")
    (format stream "    public static let unicodeVersion = ~a~%~%" (swift-string (getf tables :version)))
    (flet ((mapping (name doc rows)
             (format stream "    /// ~a~%" doc)
             (format stream "    public static let ~a: [(UInt32, [UInt32])] = [~%" name)
             (dolist (row rows)
               (format stream "        (0x~4,'0X, [~{0x~4,'0X~^, ~}]),~%" (car row) (cdr row)))
             (format stream "    ]~%~%"))
           (ranges (name doc rows)
             (format stream "    /// ~a~%" doc)
             (format stream "    public static let ~a: [(UInt32, UInt32)] = [~%" name)
             (dolist (row rows)
               (format stream "        (0x~4,'0X, 0x~4,'0X),~%" (car row) (cdr row)))
             (format stream "    ]~%~%")))
      (mapping "uppercase" "Every character whose full uppercase is not itself, sorted." (getf tables :upper))
      (mapping "lowercase" "Every character whose full lowercase (out of context) is not itself, sorted."
               (getf tables :lower))
      (ranges "cased" "Unicode `Cased`, as sorted inclusive ranges." (getf tables :cased))
      (ranges "caseIgnorable" "Unicode `Case_Ignorable`, as sorted inclusive ranges."
              (getf tables :case-ignorable))
      (mapping "fold" "Every character whose full case folding (CaseFolding C and F) is not itself, sorted."
               (getf tables :fold)))
    (format stream "}~%")))

(defparameter *files*
  '(("CastMatrix.generated.swift" . emit-cast-matrix)
    ("FunctionTable.generated.swift" . emit-function-table)
    ("ArgConventions.generated.swift" . emit-conventions)
    ("XPathIRVocabulary.generated.swift" . emit-ir-heads)
    ("CollationCapabilities.generated.swift" . emit-collation-capabilities)
    ("AtomicTypes.generated.swift" . emit-atomic-types)
    ;; the case tables and full case folding at the owned Unicode version (internal record of 2026-12-12)
    ("CaseMapping.generated.swift" . emit-case-mapping))
  "Emitted into the XDMGenerated target.")

(defparameter *xpath-files*
  '(("FunctionSignatures.generated.swift" . emit-fn-signatures)
    ;; CL's F&O 4.0 signature index (internal record of 2026-11-06 S2b)
    ("FunctionSignaturesFO40.generated.swift" . emit-fn-signatures-40)
    ("OperatorTable.generated.swift" . emit-operator-table))
  "Emitted into the XPath target: these reference SequenceType, which
   lives there, so they cannot sit downstream in XDMGenerated.")

(defparameter *kernel-files*
  '(("SpecCodes.generated.swift" . emit-spec-codes))
  "Emitted into the hand-written XDM target — see emit-spec-codes for
   why this one cannot live downstream.")

(defun render (emitter)
  (with-output-to-string (s) (funcall emitter s)))

(defun body-only (text)
  "TEXT with its leading banner stripped.

   The banner carries the engine's git SHA, which changes on every
   commit — so comparing it made the drift guard permanently
   unsatisfiable: emit at SHA X, commit, HEAD becomes Y, guard goes
   RED; regenerate at Y, commit, HEAD becomes Z, RED again. A
   provenance stamp that moves on every commit turns a drift guard
   into a treadmill.

   The banner is provenance, the body is content, and only the
   content is what the guard is actually asking about."
  (let ((start 0)
        (length* (length text)))
    (loop while (and (< start length*)
                     (or (and (< (1+ start) length*)
                              (string= "//" (subseq text start (+ start 2))))
                         (char= #\Newline (char text start))))
          do (let ((newline (position #\Newline text :start start)))
               (if newline (setf start (1+ newline)) (return))))
    (subseq text start)))

(defun kernel-root (output-root)
  (merge-pathnames "../XDM/" output-root))

(defun xpath-root (output-root)
  (merge-pathnames "../XPath/" output-root))

(defun targets (output-root)
  "((absolute-path . emitter) ...) across both destinations."
  (append (loop for (name . emitter) in *files*
                collect (cons (merge-pathnames name output-root) emitter))
          (loop for (name . emitter) in *kernel-files*
                collect (cons (merge-pathnames name (kernel-root output-root))
                              emitter))
          (loop for (name . emitter) in *xpath-files*
                collect (cons (merge-pathnames name (xpath-root output-root))
                              emitter))))

(defun emit-all (&key (output-root *default-output-root*) (verbose t))
  "Write every generated file. Returns an alist of (path . byte-count)."
  (ensure-directories-exist output-root)
  (ensure-directories-exist (kernel-root output-root))
  (ensure-directories-exist (xpath-root output-root))
  (loop for (path . emitter) in (targets output-root)
        for text = (render emitter)
        do (with-open-file (out path :direction :output
                                     :if-exists :supersede
                                     :if-does-not-exist :create
                                     ;; the banner's dash is not ASCII: the
                                     ;; bytes must not follow the host's
                                     ;; locale (internal record of 2026-10-30 S1; emit-rust
                                     ;; already names it)
                                     :external-format :utf-8)
             (write-string text out))
           (when verbose
             (format t "~&emitted ~a (~a bytes)~%" (file-namestring path) (length text)))
        collect (cons (namestring path) (length text))))

(defun check-drift (&key (output-root *default-output-root*) (verbose t))
  "Compare committed output against a fresh render.

   Returns :MISSING-CHECKOUT when the Swift repo isn't present — the
   normal case in any environment that only cloned the Lisp side, and
   the reason this must never be a hard failure. Otherwise returns
   :OK, or a list of file names that differ."
  (if (not (probe-file output-root))
      (progn
        (when verbose
          (format t "~&swift-emit: no Swift checkout at ~a — skipping drift check~%"
                  output-root))
        :missing-checkout)
      (let ((stale nil))
        (loop for (path . emitter) in (targets output-root)
              for name = (file-namestring path)
              for fresh = (render emitter)
              for current = (when (probe-file path)
                              (with-open-file (in path :external-format :utf-8)
                                (let ((buf (make-string (file-length in))))
                                  (subseq buf 0 (read-sequence buf in)))))
              do (unless (and current (equal (body-only fresh) (body-only current)))
                   (push name stale)))
        (cond (stale
               (when verbose
                 (format t "~&swift-emit: STALE generated output: ~{~a~^, ~}~%" stale)
                 (format t "~&  regenerate with: sbcl --non-interactive --eval '(load \"tools/emit-swift.lisp\")' --eval '(cl-xml-vocabularies/swift-emit:emit-all)'~%"))
               stale)
              (t
               (when verbose (format t "~&swift-emit: generated output current~%"))
               :ok)))))
