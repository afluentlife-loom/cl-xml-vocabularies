;;;; tools/emit-rust.lisp — emit Rust source from the engine's declared
;;;; data, into the nested Rust checkout's `xdm-generated` crate.
;;;;
;;;; Usage (cold image, FROM THE PROJECT ROOT):
;;;;   sbcl --non-interactive --load ~/quicklisp/setup.lisp \
;;;;        --eval '(load "tools/emit-rust.lisp")' \
;;;;        --eval '(cl-xml-vocabularies/rust-emit:emit-all)'
;;;;   ;; and to check committed output is current:
;;;;   --eval '(cl-xml-vocabularies/rust-emit:check-drift)'
;;;;
;;;; This is the Rust printer BESIDE tools/emit-swift.lisp, not a copy
;;;; of it: the readers of the declared tables (families, matrix rows,
;;;; the function-table rows whose INDEX is the function id, the
;;;; declared-not-implemented set) are emit-swift's own functions,
;;;; loaded and called here, so the two targets receive the same rows
;;;; in the same order from one reading. What differs is only the
;;;; surface printed.
;;;;
;;;; THE RUST SURFACE. Everything is `const` data — slices of structs,
;;;; `enum`s with `as_str()` — so the generated crate has no runtime
;;;; initialisation, no allocation, no dependency, and builds for
;;;; wasm32 as it does natively. Lookups are linear or by index; the
;;;; tables are small (the largest is the ~500-row function table) and
;;;; a compiled stylesheet resolves them at compile time anyway.
;;;;
;;;; WHAT RUST RECEIVES THAT SWIFT DOES NOT YET: the step-0 tables —
;;;; the XSLT IR heads, the escape class per head on BOTH manifests,
;;;; and the operand shapes. These are what the emitted stylesheet's
;;;; lifetimes are decided from, so the Rust side is their first
;;;; consumer.
;;;;
;;;; ON NOT PRETTIFYING (as emit-swift): identifiers are a MECHANICAL
;;;; kebab->UpperCamel transform of the CL keyword — `:ANY-URI` becomes
;;;; `AnyUri`, `:ITEM*` becomes `ItemStar` — and every variant carries
;;;; its CL spelling in `as_str()`, so the mapping back is never lost.

(unless (find-package "CL-XML-VOCABULARIES/EVAL")
  (asdf:load-system "cl-xml-vocabularies/impl"))

(unless (find-package "CL-XML-VOCABULARIES/SWIFT-EMIT")
  (load (merge-pathnames "tools/emit-swift.lisp"
                         (asdf:system-source-directory "cl-xml-vocabularies"))))

(defpackage #:cl-xml-vocabularies/rust-emit
  (:nicknames #:rust-emit)
  (:use #:cl)
  (:export #:emit-all #:check-drift #:*emitter-version* #:*default-output-root*))

(in-package #:cl-xml-vocabularies/rust-emit)

(defparameter *emitter-version* 7
  "Bumped when the emitted SHAPE changes (not when the data does).
   Printed into lib.rs as EMITTER_VERSION and into every banner. 2
   (internal record of 2026-10-30 S2, 2026-10-30): FunctionRow's `language' and the
   FoLanguage enum in function_table.rs. 3 (internal record of 2026-11-06 S2, internal record of 2026-11-05 Q9,
   Rust plan-0093 S3): ItemType's MapWildcard, MapTyped, ArrayWildcard and
   ArrayTyped, so the signature rows naming a map or an array are carried
   (SWIFT-EMIT::RENDERABLE-SEQUENCE-TYPE-P, the one judgment both emitters
   read). 4 (internal record of 2026-11-06; David, internal record of 2026-11-06 Q1 and Q2; Swift plan-0100 Q3):
   every signature key `prefix:local#arity', a variadic rule's
   `prefix:local' (SWIFT-EMIT::SIGNATURE-KEY); LEFT_OUT_SIGNATURES and
   LEFT_OUT_SIGNATURES_40, the keys left out with their reasons; map:,
   array:, math: and xs: in the 4.0 index; xnode() as Node(None) and a 4.0
   node() left out; ItemType::NamedNode, a kind test's name kept. 5
   (internal record of 2026-11-09; David, Rust plan-0134 Q1 and Swift plan-0133 Q4):
   FUNCTION_SIGNATURES carries F&O 3.1's map:, array: and math: rows and
   fn:error (ItemType::NoneType), SIGNATURE_INDEX_BY_ID every namespace of
   it; every 4.0 key is carried, in ItemType's Choice, Enum, NamedRecord,
   GNode, JNode and MapKeyed; fn:snapshot#0/#1's undeclared hand types and
   the function table's arities no static context has are dropped
   (SWIFT-EMIT::FO31-SIGNATURE-ENTRIES, SWIFT-EMIT::STATIC-CONTEXT-ARITY-P).
   6 (internal record of 2026-11-16, decision of 2026-11-16): function_parameters_40.rs, F&O 4.0's
   parameter names and default texts by arity run
   (EMIT-FUNCTION-PARAMETERS-40), for the port's keyword arguments. 7
   (internal record of 2026-12-12, decision of 2026-12-12): case_mapping.rs's UNICODE_VERSION and FOLD
   (full case folding), and its CASED / CASE_IGNORABLE from the owned bits,
   all read through SWIFT-EMIT::CASE-MAPPING-TABLES, as the Swift port's
   CaseMapping.generated.swift is.")

(defparameter *default-output-root*
  (merge-pathnames "rust-xml-vocabularies/crates/xdm-generated/src/"
                   (asdf:system-source-directory "cl-xml-vocabularies"))
  "Where generated Rust lands: the `src/` of the generated crate in the
   nested, parent-ignored checkout — absent in most environments, which
   CHECK-DRIFT must tolerate.")

;;; ===================================================================
;;; Helpers
;;; ===================================================================

(defun sym-value (name package)
  (swift-emit::sym-value name package))

(defun upper-camel (name)
  "Mechanical kebab->UpperCamelCase, legal as a Rust identifier.
   `\"ANY-URI\"` => `\"AnyUri\"`; `\"ITEM*\"` => `\"ItemStar\"`."
  (let* ((parts (remove "" (uiop:split-string (string-downcase name) :separator "-")
                        :test #'string=))
         (camel (format nil "~{~a~}" (mapcar #'string-capitalize parts)))
         (out (make-string-output-stream)))
    (loop for ch across camel
          do (cond ((alphanumericp ch) (write-char ch out))
                   ((assoc ch swift-emit::*char-names*)
                    (write-string (cdr (assoc ch swift-emit::*char-names*)) out))
                   (t (write-string "X" out))))
    (let ((s (get-output-stream-string out)))
      (cond ((zerop (length s)) "X")
            ((digit-char-p (char s 0)) (concatenate 'string "N" s))
            ((string= s "Self") "SelfX")
            (t s)))))

(defun check-distinct (names context)
  (let ((seen (make-hash-table :test 'equal)))
    (dolist (n names)
      (when (gethash n seen)
        (error "rust-emit: ~a would emit duplicate variant ~s" context n))
      (setf (gethash n seen) t)))
  names)

(defun rust-string (s)
  "A Rust string literal for S: backslash, quote, newline, tab escaped."
  (with-output-to-string (out)
    (write-char #\" out)
    (loop for ch across (princ-to-string s)
          do (case ch
               (#\\ (write-string "\\\\" out))
               (#\" (write-string "\\\"" out))
               (#\Newline (write-string "\\n" out))
               (#\Tab (write-string "\\t" out))
               (#\Return (write-string "\\r" out))
               (t (write-char ch out))))
    (write-char #\" out)))

(defun one-line (s)
  (string-trim " " (substitute #\Space #\Newline (substitute #\Space #\Tab s))))

(defun banner (stream what)
  (format stream "// ~a~%" what)
  (format stream "//~%")
  (format stream "// GENERATED — DO NOT EDIT.~%")
  (format stream "//~%")
  (format stream "// Emitted from cl-xml-vocabularies by tools/emit-rust.lisp~%")
  (format stream "//   engine revision : ~a~%" (swift-emit::engine-revision))
  (format stream "//   emitter version : ~a~%" *emitter-version*)
  (format stream "//~%")
  (format stream "// Both commands are run FROM THE PROJECT ROOT — the~%")
  (format stream "// load is a relative pathname.~%")
  (format stream "// Regenerate:  sbcl --non-interactive --eval '(load \"tools/emit-rust.lisp\")' --eval '(cl-xml-vocabularies/rust-emit:emit-all)'~%")
  (format stream "// Verify:      sbcl --non-interactive --eval '(load \"tools/emit-rust.lisp\")' --eval '(cl-xml-vocabularies/rust-emit:check-drift)'~%")
  (format stream "~%"))

(defun emit-str-enum (stream name doc variants)
  "A `pub enum NAME` over VARIANTS ((RustName . cl-spelling) ...), with
   `as_str()` returning the CL spelling and `ALL` listing every variant."
  (check-distinct (mapcar #'car variants) name)
  (format stream "/// ~a~%" doc)
  (format stream "#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]~%")
  (format stream "pub enum ~a {~%" name)
  (dolist (v variants)
    (format stream "    /// `~a`~%    ~a,~%" (cdr v) (car v)))
  (format stream "}~%~%")
  (format stream "impl ~a {~%" name)
  (format stream "    /// Every variant, in the engine's declared order.~%")
  (format stream "    pub const ALL: &'static [~a] = &[~{~a::~a~^, ~}];~%~%"
          name (loop for v in variants append (list name (car v))))
  (format stream "    /// The engine's spelling of the variant.~%")
  (format stream "    pub const fn as_str(self) -> &'static str {~%")
  (format stream "        match self {~%")
  (dolist (v variants)
    (format stream "            ~a::~a => ~a,~%" name (car v) (rust-string (cdr v))))
  (format stream "        }~%    }~%~%")
  (format stream "    /// The variant spelled S, if any.~%")
  (format stream "    pub fn from_str(s: &str) -> Option<~a> {~%" name)
  (format stream "        Self::ALL.iter().copied().find(|v| v.as_str() == s)~%")
  (format stream "    }~%}~%~%"))

(defun kw-variants (keywords)
  "((RustName . \"cl-spelling\") ...) for a list of keywords, in order."
  (mapcar (lambda (k) (cons (upper-camel (symbol-name k))
                            (string-downcase (symbol-name k))))
          keywords))

;;; ===================================================================
;;; The casting matrix
;;; ===================================================================

(defun emit-cast-matrix (stream)
  (banner stream "Casting matrix — which xs: types may cast to which.")
  (let ((families (swift-emit::families)))
    (emit-str-enum stream "CastFamily"
                   "A cast family: the equivalence class the casting rules dispatch on, rather than the type itself."
                   (kw-variants families))
    (format stream "/// Target families reachable from each source family.~%")
    (format stream "pub const CAST_ALLOWED: &[(CastFamily, &[CastFamily])] = &[~%")
    (dolist (row (swift-emit::matrix-rows))
      (format stream "    (CastFamily::~a, &[~{CastFamily::~a~^, ~}]),~%"
              (upper-camel (symbol-name (car row)))
              (mapcar (lambda (f) (upper-camel (symbol-name f))) (cdr row))))
    (format stream "];~%~%")
    (format stream "/// May a value of family FROM cast to family TO?~%")
    (format stream "pub fn is_cast_allowed(from: CastFamily, to: CastFamily) -> bool {~%")
    (format stream "    CAST_ALLOWED~%        .iter()~%        .find(|(f, _)| *f == from)~%")
    (format stream "        .map(|(_, targets)| targets.contains(&to))~%        .unwrap_or(false)~%}~%~%")
    (format stream "/// xs: local name -> the family it casts as.~%")
    (format stream "pub const FAMILY_BY_TYPE_NAME: &[(&str, CastFamily)] = &[~%")
    (dolist (entry (sort (copy-list (sym-value "+CAST-TARGET-FAMILIES+" "CL-XML-VOCABULARIES/EVAL"))
                         #'string< :key #'car))
      (format stream "    (~a, CastFamily::~a),~%"
              (rust-string (car entry)) (upper-camel (symbol-name (cdr entry)))))
    (format stream "];~%~%")
    (let ((facets (sym-value "+CAST-WHITESPACE-FACETS+" "CL-XML-VOCABULARIES/EVAL")))
      (emit-str-enum stream "WhitespaceFacet" "XSD whitespace facet (xs:whiteSpace)."
                     (kw-variants (sort (remove-duplicates (mapcar #'cdr facets))
                                        #'string< :key #'symbol-name)))
      (format stream "/// xs: local name -> whitespace facet applied before the lexical form is examined.~%")
      (format stream "pub const WHITESPACE_FACET: &[(&str, WhitespaceFacet)] = &[~%")
      (dolist (entry (sort (copy-list facets) #'string< :key #'car))
        (format stream "    (~a, WhitespaceFacet::~a),~%"
                (rust-string (car entry)) (upper-camel (symbol-name (cdr entry)))))
      (format stream "];~%"))))

;;; ===================================================================
;;; Argument conventions
;;; ===================================================================

(defun convention-rust (c)
  (if (consp c)
      (format nil "ArgConvention::AtomicOf(~a)"
              (rust-string (string-downcase (symbol-name (second c)))))
      (format nil "ArgConvention::~a" (upper-camel (symbol-name c)))))

(defun emit-conventions (stream)
  (banner stream "fn: argument conventions — what each argument coerces to.")
  (let ((simple (swift-emit::simple-conventions)))
    (check-distinct (cons "AtomicOf" (mapcar (lambda (c) (upper-camel (symbol-name c))) simple))
                    "ArgConvention")
    (format stream "/// How one argument position is coerced before the function body sees it.~%")
    (format stream "#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]~%")
    (format stream "pub enum ArgConvention {~%")
    (dolist (c simple)
      (format stream "    /// `~a`~%    ~a,~%" (string-downcase (symbol-name c))
              (upper-camel (symbol-name c))))
    (format stream "    /// The (:ATOMIC :XS-TYPE) pair form — coerce to a specific atomic type, named by its xs: local name.~%")
    (format stream "    AtomicOf(&'static str),~%")
    (format stream "}~%~%")
    (format stream "/// fn: local name -> convention per argument position.~%")
    (format stream "pub const ARG_CONVENTIONS: &[(&str, &[ArgConvention])] = &[~%")
    (dolist (entry (sort (copy-list (sym-value "*FN-ARG-CONVENTIONS*" "CL-XML-VOCABULARIES/EVAL"))
                         #'string< :key #'car))
      (format stream "    (~a, &[~{~a~^, ~}]),~%"
              (rust-string (car entry)) (mapcar #'convention-rust (rest entry))))
    (format stream "];~%")))

;;; ===================================================================
;;; Spec error codes
;;; ===================================================================

(defun emit-spec-codes (stream)
  (banner stream "W3C spec error codes — the shared code space.")
  (let ((codes (sort (copy-list (sym-value "+SPEC-ERROR-CODES+" "CL-XML-VOCABULARIES/EVAL"))
                     #'string< :key #'first)))
    (check-distinct (mapcar #'first codes) "SpecCode")
    (format stream "/// One W3C error code the engine declares.~%")
    (format stream "#[derive(Clone, Copy, Debug, PartialEq, Eq)]~%")
    (format stream "pub struct SpecCode {~%")
    (format stream "    pub code: &'static str,~%")
    (format stream "    /// The spec family the code belongs to (`fo`, `xp`, `xt`, …).~%")
    (format stream "    pub family: &'static str,~%")
    (format stream "    pub gloss: &'static str,~%")
    (format stream "    /// Whose code it is: `recommendation` (a W3C specification defines it),~%")
    (format stream "    /// or the W3C test suite that expects it where no specification names one~%")
    (format stream "    /// (`w3c-xslt30-test-suite`: XTDE3086, decision of 2026-12-05).~%")
    (format stream "    pub source: &'static str,~%")
    (format stream "}~%~%")
    (format stream "/// Every code, sorted; the kernel's own errors must name one of these.~%")
    (format stream "pub const SPEC_CODES: &[SpecCode] = &[~%")
    (dolist (row codes)
      (destructuring-bind (code family gloss &key (source :recommendation)) row
        (format stream "    SpecCode { code: ~a, family: ~a, gloss: ~a, source: ~a },~%"
                (rust-string code) (rust-string (string-downcase (symbol-name family)))
                (rust-string (one-line gloss))
                (rust-string (string-downcase (symbol-name source))))))
    (format stream "];~%~%")
    (format stream "/// The declared code spelled CODE, if any.~%")
    (format stream "pub fn spec_code(code: &str) -> Option<&'static SpecCode> {~%")
    (format stream "    SPEC_CODES.iter().find(|c| c.code == code)~%}~%~%")
    (format stream "/// The codes as constants, so a kernel site names one by identifier.~%")
    (format stream "pub mod codes {~%")
    (dolist (row codes)
      (format stream "    /// ~a~%    pub const ~a: &str = ~a;~%"
              (one-line (third row)) (first row) (rust-string (first row))))
    (format stream "}~%")))

;;; ===================================================================
;;; The IR vocabularies: heads, escape classes, operand shapes
;;; ===================================================================

(defun strict-operand-rust (spec)
  (cond ((integerp spec) (format nil "StrictOperand::Position(~a)" spec))
        ((eq spec :rest-ir) "StrictOperand::RestIr")
        ((and (consp spec) (eq (first spec) :rest-ir-from))
         (format nil "StrictOperand::RestIrFrom(~a)" (second spec)))
        ((and (consp spec) (integerp (first spec)) (eq (second spec) :optional))
         (format nil "StrictOperand::OptionalPosition(~a)" (first spec)))
        (t (error "rust-emit: unrenderable strict operand spec ~s" spec))))

(defun shape-max-rust (max)
  (if (eq max :rest) "None" (format nil "Some(~a)" max)))

(defun emit-ir-rows (stream const-name heads escape shapes kind-label)
  (format stream "pub const ~a: &[IrHead] = &[~%" const-name)
  (dolist (row heads)
    (destructuring-bind (head category doc) row
      (let ((esc (cdr (assoc head escape)))
            (shape (cdr (assoc head shapes))))
        (unless esc (error "rust-emit: ~a has no escape class" head))
        (unless shape (error "rust-emit: ~a has no operand shape" head))
        (destructuring-bind (min max strict) shape
          (format stream "    IrHead { name: ~a, ~a: ~a, summary: ~a, escape: EscapeClass::~a, min_operands: ~a, max_operands: ~a, strict: &[~{~a~^, ~}] },~%"
                  (rust-string (string-downcase (symbol-name head)))
                  kind-label
                  (rust-string (string-downcase (symbol-name category)))
                  (rust-string (one-line doc))
                  (upper-camel (symbol-name esc))
                  min (shape-max-rust max)
                  (mapcar #'strict-operand-rust strict))))))
  (format stream "];~%~%"))

(defun emit-ir-vocabulary (stream)
  (banner stream "IR vocabularies — heads, escape classes, operand shapes, on both manifests.")
  (let ((classes (sym-value "+IR-ESCAPE-CLASSES+" "CL-XML-VOCABULARIES/EVAL")))
    (format stream "/// How a value produced under a head outlives its evaluation — the door~%")
    (format stream "/// through which it escapes, which decides its region in a compiled stylesheet.~%")
    (format stream "#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]~%")
    (format stream "pub enum EscapeClass {~%")
    (dolist (row classes)
      (format stream "    /// ~a~%    ~a,~%" (one-line (second row)) (upper-camel (symbol-name (first row)))))
    (format stream "}~%~%"))
  (format stream "/// A strict operand slot: the positions that must themselves be IR.~%")
  (format stream "#[derive(Clone, Copy, Debug, PartialEq, Eq)]~%")
  (format stream "pub enum StrictOperand {~%")
  (format stream "    /// Operand N (1-based) is IR.~%    Position(usize),~%")
  (format stream "    /// Operand N is IR when present.~%    OptionalPosition(usize),~%")
  (format stream "    /// Every operand is IR.~%    RestIr,~%")
  (format stream "    /// Every operand from N on is IR.~%    RestIrFrom(usize),~%")
  (format stream "}~%~%")
  (format stream "/// One head of an IR manifest, with its escape class and operand shape.~%")
  (format stream "#[derive(Clone, Copy, Debug, PartialEq, Eq)]~%")
  (format stream "pub struct IrHead {~%")
  (format stream "    pub name: &'static str,~%")
  (format stream "    /// XPath: the category (`primary`, `path`, `call`, …); XSLT: the kind (`instruction`, `internal`, …).~%")
  (format stream "    pub kind: &'static str,~%")
  (format stream "    pub summary: &'static str,~%")
  (format stream "    pub escape: EscapeClass,~%")
  (format stream "    pub min_operands: usize,~%")
  (format stream "    /// None = any number (`:rest`).~%")
  (format stream "    pub max_operands: Option<usize>,~%")
  (format stream "    pub strict: &'static [StrictOperand],~%")
  (format stream "}~%~%")
  (format stream "impl IrHead {~%")
  (format stream "    /// The head named NAME in TABLE, if any.~%")
  (format stream "    pub fn find(table: &'static [IrHead], name: &str) -> Option<&'static IrHead> {~%")
  (format stream "        table.iter().find(|h| h.name == name)~%    }~%}~%~%")
  (format stream "/// Every core XPath head the engine dispatches on, in manifest order.~%")
  (emit-ir-rows stream "XPATH_IR_HEADS"
                (sym-value "+XPATH-IR-HEADS+" "CL-XML-VOCABULARIES/EVAL")
                (sym-value "+XPATH-IR-ESCAPE+" "CL-XML-VOCABULARIES/EVAL")
                (sym-value "+XPATH-IR-SHAPES+" "CL-XML-VOCABULARIES/EVAL")
                "kind")
  (format stream "/// Every XSLT instruction head, in manifest order.~%")
  (emit-ir-rows stream "XSLT_IR_HEADS"
                (sym-value "+XSLT-IR-HEADS+" "CL-XML-VOCABULARIES/XSLT")
                (sym-value "+XSLT-IR-ESCAPE+" "CL-XML-VOCABULARIES/XSLT")
                (sym-value "+XSLT-IR-SHAPES+" "CL-XML-VOCABULARIES/XSLT")
                "kind")
  (format stream "/// The operand FORMS XSLT heads carry (`(:xpath …)`, `(:sort …)` …), with their shapes.~%")
  (format stream "pub const XSLT_OPERAND_FORMS: &[(&str, usize, Option<usize>, &[StrictOperand])] = &[~%")
  (dolist (row (sym-value "+XSLT-OPERAND-FORMS+" "CL-XML-VOCABULARIES/XSLT"))
    (destructuring-bind (form min max strict) row
      (format stream "    (~a, ~a, ~a, &[~{~a~^, ~}]),~%"
              (rust-string (string-downcase (symbol-name form)))
              min (shape-max-rust max) (mapcar #'strict-operand-rust strict))))
  (format stream "];~%"))

;;; ===================================================================
;;; Collation capabilities and the atomic type spine
;;; ===================================================================

(defun emit-collation-capabilities (stream)
  (banner stream "Collation capabilities — which UCA parameters are honoured.")
  (format stream "/// UCA parameters applied exactly.~%")
  (format stream "pub const UCA_HONOURED: &[&str] = &[~{~a~^, ~}];~%~%"
          (mapcar #'rust-string
                  (sort (copy-list (sym-value "+UCA-PARAMETERS-HONOURED+" "CL-XML-VOCABULARIES/COLLATION"))
                        #'string<)))
  (format stream "/// UCA parameters accepted and NOT applied; requesting one with fallback=no must raise FOCH0002.~%")
  (format stream "pub const UCA_LAX: &[&str] = &[~{~a~^, ~}];~%"
          (mapcar #'rust-string
                  (sort (copy-list (sym-value "+UCA-PARAMETERS-LAX+" "CL-XML-VOCABULARIES/COLLATION"))
                        #'string<))))

(defun emit-atomic-types (stream)
  (banner stream "XSD atomic type spine — name, base type, primitive.")
  (let ((spine (sort (copy-list (sym-value "*BUILTIN-SPINE*" "CL-XML-VOCABULARIES/ATOMIC-TYPES"))
                     #'string< :key #'first)))
    (format stream "/// One built-in atomic type: its immediate base (None for the root) and its primitive.~%")
    (format stream "#[derive(Clone, Copy, Debug, PartialEq, Eq)]~%")
    (format stream "pub struct AtomicType {~%    pub name: &'static str,~%    pub base: Option<&'static str>,~%    pub primitive: Option<&'static str>,~%}~%~%")
    (format stream "/// Every declared type, sorted by name.~%")
    (format stream "pub const ATOMIC_TYPES: &[AtomicType] = &[~%")
    (dolist (row spine)
      (destructuring-bind (name base primitive) row
        (format stream "    AtomicType { name: ~a, base: ~a, primitive: ~a },~%"
                (rust-string name)
                (if base (format nil "Some(~a)" (rust-string base)) "None")
                (if primitive (format nil "Some(~a)" (rust-string primitive)) "None"))))
    (format stream "];~%~%")
    (format stream "/// The type named NAME, if declared.~%")
    (format stream "pub fn atomic_type(name: &str) -> Option<&'static AtomicType> {~%")
    (format stream "    ATOMIC_TYPES.iter().find(|t| t.name == name)~%}~%~%")
    (format stream "/// Is NAME the same as, or derived from, ANCESTOR? Walks the emitted base chain.~%")
    (format stream "pub fn is_subtype(name: &str, ancestor: &str) -> bool {~%")
    (format stream "    if name == ancestor {~%        return true;~%    }~%")
    (format stream "    let mut current = name;~%")
    (format stream "    while let Some(base) = atomic_type(current).and_then(|t| t.base) {~%")
    (format stream "        if base == ancestor {~%            return true;~%        }~%")
    (format stream "        current = base;~%    }~%    false~%}~%")))

;;; ===================================================================
;;; The function table and the signatures
;;; ===================================================================

(defun rust-occurrence (occ)
  (case occ
    ((nil) "Occurrence::One")
    (:? "Occurrence::Optional")
    (:* "Occurrence::ZeroOrMore")
    (:+ "Occurrence::OneOrMore")
    (t (error "rust-emit: unrenderable occurrence indicator ~s" occ))))

(defun rust-item-type (item-type)
  (cond
    ;; a kind test with a name (swift-emit::kind-test-name): NamedNode
    ;; since emitter version 4 (internal record of 2026-11-06 S3)
    ((and (eq (first item-type) :kind-test) (swift-emit::kind-test-name item-type))
     (destructuring-bind (uri . local) (swift-emit::kind-test-name item-type)
       (format nil "ItemType::NamedNode { kind: NodeKindTest::~a, namespace_uri: ~a, local_name: ~a }"
               (ecase (second item-type) (:element "Element") (:attribute "Attribute") (:document-node "Document"))
               (rust-string uri) (rust-string local))))
    ((eq (first item-type) :kind-test)
     (case (second item-type)
       (:item "ItemType::AnyItem")
       (:empty-sequence "ItemType::EmptySequence")
       ;; 3.1's node() and 4.0's xnode() are Node(None); 4.0's node(), a
       ;; GNode, is GNode since emitter version 5
       ;; (SWIFT-EMIT::*RENDER-VERSION*, internal record of 2026-11-09 S2)
       (:node (if (eq swift-emit::*render-version* :|4.0|) "ItemType::GNode" "ItemType::Node(None)"))
       (:xnode "ItemType::Node(None)")
       (:element "ItemType::Node(Some(NodeKindTest::Element))")
       (:attribute "ItemType::Node(Some(NodeKindTest::Attribute))")
       (:text "ItemType::Node(Some(NodeKindTest::Text))")
       (:comment "ItemType::Node(Some(NodeKindTest::Comment))")
       (:processing-instruction "ItemType::Node(Some(NodeKindTest::ProcessingInstruction))")
       (:document-node "ItemType::Node(Some(NodeKindTest::Document))")
       (t (error "rust-emit: unrenderable kind test ~s" item-type))))
    ((eq (first item-type) :atomic-type)
     (format nil "ItemType::Atomic(~a)" (rust-string (third item-type))))
    ((eq (first item-type) :function-test)
     (if (eq (second item-type) :wildcard)
         "ItemType::FunctionWildcard"
         (format nil "ItemType::FunctionTyped { params: &[~{~a~^, ~}], result: &~a }"
                 (mapcar #'rust-sequence-type (second item-type))
                 (rust-sequence-type (third item-type)))))
    ;; (:map-test) map(*); (:map-test KEY VALUE) map(K, V), K an atomic
    ;; type by its xs: local name (internal record of 2026-11-06 S2, Rust plan-0093 S3)
    ;; a map keyed by a choice or an enumeration: MapKeyed since emitter
    ;; version 5 (internal record of 2026-11-09 S2), so MapTyped's rows keep their bytes
    ((and (eq (first item-type) :map-test) (rest item-type)
          (not (eq (first (second item-type)) :atomic-type)))
     (format nil "ItemType::MapKeyed { key: &~a, value: &~a }"
             (rust-item-type (second item-type))
             (rust-sequence-type (third item-type))))
    ((eq (first item-type) :map-test)
     (if (rest item-type)
         (format nil "ItemType::MapTyped { key: ~a, value: &~a }"
                 (rust-string (third (second item-type)))
                 (rust-sequence-type (third item-type)))
         "ItemType::MapWildcard"))
    ;; (:array-test) array(*); (:array-test MEMBER) array(T)
    ((eq (first item-type) :array-test)
     (if (rest item-type)
         (format nil "ItemType::ArrayTyped { member: &~a }" (rust-sequence-type (second item-type)))
         "ItemType::ArrayWildcard"))
    ;; THE 4.0 ITEM FORMS and 3.1's none, since emitter version 5 (internal record of 2026-11-09
    ;; S2; David, Rust plan-0134 Q1), as swift-emit::swift-item-type writes
    ;; them: a choice its alternatives, an enumeration its strings
    ;; (swift-emit::enumeration-strings says why not xs:string), a labeled
    ;; record its name, a JNode its root selector and value type
    ((eq (first item-type) :choice-type)
     (format nil "ItemType::Choice(&[~{~a~^, ~}])" (mapcar #'rust-item-type (rest item-type))))
    ((eq (first item-type) :enum-type)
     (format nil "ItemType::Enum(&[~{~a~^, ~}])"
             (mapcar #'rust-string (swift-emit::enumeration-strings item-type))))
    ((eq (first item-type) :record-ref)
     (destructuring-bind (uri . local) (swift-emit::record-ref-name item-type)
       (format nil "ItemType::NamedRecord { namespace_uri: ~a, local_name: ~a }"
               (rust-string uri) (rust-string local))))
    ((eq (first item-type) :jnode-type)
     (format nil "ItemType::JNode { root: ~a, value: ~a }"
             (if (eq (second item-type) :root) "true" "false")
             (if (third item-type) (format nil "Some(&~a)" (rust-sequence-type (third item-type))) "None")))
    ((eq (first item-type) :none) "ItemType::NoneType")
    (t (error "rust-emit: unrenderable item type ~s" item-type))))

(defun rust-sequence-type (seq-type)
  ;; F&O 3.1's none (fn:error) as ItemType::NoneType since emitter version 5
  ;; (SWIFT-EMIT::NONE-AS-SEQUENCE-TYPE, internal record of 2026-11-09 S2)
  (let ((seq-type (swift-emit::none-as-sequence-type seq-type)))
    (format nil "SequenceType { item: ~a, occurrence: ~a }"
            (rust-item-type (second seq-type))
            (rust-occurrence (third seq-type)))))

(defun parse-declared-type (text)
  (funcall (find-symbol "PARSE-DECLARED-TYPE" "CL-XML-VOCABULARIES/FN") text))

(defun emit-rust-left-out (stream const-name left-out)
  "CONST-NAME, the keys a signature table leaves out with their reasons:
   LEFT-OUT is ((KEY REASONS) …) (SWIFT-EMIT::UNRENDERABLE-REASONS), sorted
   by key, each reason list joined by a space, after a gloss of every reason
   named — the Swift tables' leftOut (internal record of 2026-11-06 S1; Swift plan-0100 Q3)."
  (let ((named (sort (remove-duplicates (loop for (nil reasons) in left-out append reasons)
                                        :test #'string=)
                     #'string<)))
    (format stream "/// The keys the catalogue declares that the table leaves out, sorted, each with~%")
    (format stream "/// why: a key in neither is one the catalogue does not declare.~%")
    (dolist (reason named)
      (format stream "///   ~a — ~a~%" reason
              (or (second (assoc reason swift-emit::+left-out-reasons+ :test #'string=))
                  "an item type no SequenceType case renders, by its IR head"))))
  (format stream "pub const ~a: &[(&str, &str)] = &[~%" const-name)
  (loop for (key reasons) in (sort (copy-list left-out) #'string< :key #'first)
        do (format stream "    (~a, ~a),~%" (rust-string key) (rust-string (format nil "~{~a~^ ~}" reasons))))
  (format stream "];~%"))

(defun emit-function-table (stream)
  (banner stream "Function identity — the tier-0 id space; signatures as sequence types.")
  (format stream "// ONE row per (namespace, local name, arity); one row per variadic~%")
  (format stream "// family. THE ROW INDEX IS THE FUNCTION ID. Ids are not stable across~%")
  (format stream "// engine versions and nothing may persist them; the only coupling is~%")
  (format stream "// between the generated files of one commit, which check-drift guards.~%")
  (format stream "// Order is (namespaceURI, localName, arity).~%~%")
  (format stream "use crate::arg_conventions::ArgConvention;~%~%")
  (let* ((rows (swift-emit::function-table-rows))
         (languages (swift-emit::function-table-languages rows))
         (fn-uri "http://www.w3.org/2005/xpath-functions"))
    ;; the language column (internal record of 2026-10-30 S2): swift-emit's reading, one key per row
    (emit-str-enum stream "FoLanguage"
                   "Which F&O catalogues declare a row's name at its arity, read from the engine's tables derived from F&O 3.1 and F&O 4.0. A 3.1 static context has no `Fo40Only` row (XPath 3.1 §3.1.5.1: XPST0017)."
                   (loop for (key spelling) in swift-emit::+function-languages+
                         collect (cons (upper-camel (symbol-name key)) spelling)))
    (format stream "/// One function identity.~%")
    (format stream "#[derive(Clone, Copy, Debug, PartialEq, Eq)]~%")
    (format stream "pub struct FunctionRow {~%")
    (format stream "    pub namespace_uri: &'static str,~%    pub local_name: &'static str,~%")
    (format stream "    pub min_arity: usize,~%    /// None = variadic, accepting min_arity and up.~%    pub max_arity: Option<usize>,~%")
    (format stream "    pub language: FoLanguage,~%")
    (format stream "}~%~%")
    (format stream "/// ~a rows. The index is the id. By language:~{ ~a ~a~^,~}.~%" (length rows)
            (loop for (key) in swift-emit::+function-languages+
                  append (list (count key languages) (upper-camel (symbol-name key)))))
    (format stream "pub const FUNCTION_TABLE: &[FunctionRow] = &[~%")
    (loop for row in rows
          for language in languages
          do (destructuring-bind (uri local low high) row
               (format stream "    FunctionRow { namespace_uri: ~a, local_name: ~a, min_arity: ~a, max_arity: ~a, language: FoLanguage::~a },~%"
                       (rust-string uri) (rust-string local) low
                       (if high (format nil "Some(~a)" high) "None")
                       (upper-camel (symbol-name language)))))
    (format stream "];~%~%")
    (format stream "/// The id of (URI, LOCAL) at ARITY, if the engine declares it.~%")
    (format stream "pub fn function_id(namespace_uri: &str, local_name: &str, arity: usize) -> Option<usize> {~%")
    (format stream "    FUNCTION_TABLE.iter().position(|r| {~%")
    (format stream "        r.namespace_uri == namespace_uri~%            && r.local_name == local_name~%")
    (format stream "            && r.min_arity <= arity~%            && r.max_arity.map(|m| arity <= m).unwrap_or(true)~%")
    (format stream "    })~%}~%~%")
    (format stream "/// Argument conventions by id; None where none are declared (the table is keyed by fn: local name).~%")
    (format stream "pub const CONVENTIONS_BY_ID: &[Option<&[ArgConvention]>] = &[~%")
    (let ((by-name (sym-value "*FN-ARG-CONVENTIONS*" "CL-XML-VOCABULARIES/EVAL")))
      (dolist (row rows)
        (destructuring-bind (uri local low high) row
          (declare (ignore low high))
          (let ((entry (and (string= uri fn-uri) (assoc local by-name :test #'string=))))
            (if entry
                (format stream "    Some(&[~{~a~^, ~}]),~%" (mapcar #'convention-rust (rest entry)))
                (format stream "    None,~%"))))))
    (format stream "];~%~%")
    (format stream "/// Names the vocabulary DECLARES and does not implement — no row above; a diagnostic says~%")
    (format stream "/// `declared, not implemented` rather than `no such function`.~%")
    (format stream "pub const DECLARED_NOT_IMPLEMENTED: &[(&str, &[&str])] = &[~%")
    (dolist (entry (swift-emit::declared-not-implemented))
      (format stream "    (~a, &[~{~a~^, ~}]),~%" (rust-string (car entry)) (mapcar #'rust-string (cdr entry))))
    (format stream "];~%~%")
    ;; Sequence types and signatures.
    (format stream "/// Occurrence indicator of a sequence type.~%")
    (format stream "#[derive(Clone, Copy, Debug, PartialEq, Eq)]~%")
    (format stream "pub enum Occurrence {~%    One,~%    Optional,~%    ZeroOrMore,~%    OneOrMore,~%}~%~%")
    (format stream "/// The node kinds a kind test names.~%")
    (format stream "#[derive(Clone, Copy, Debug, PartialEq, Eq)]~%")
    (format stream "pub enum NodeKindTest {~%    Document,~%    Element,~%    Attribute,~%    Text,~%    Comment,~%    ProcessingInstruction,~%}~%~%")
    (format stream "/// An item type, as the engine's own parser read the declared signature.~%")
    (format stream "#[derive(Clone, Copy, Debug, PartialEq, Eq)]~%")
    (format stream "pub enum ItemType {~%")
    (format stream "    AnyItem,~%    EmptySequence,~%    /// None = any node kind.~%    Node(Option<NodeKindTest>),~%")
    (format stream "    /// element(Q), attribute(Q), document-node(element(Q)) (KIND Document): a kind~%")
    (format stream "    /// test that also constrains the name, by namespace URI and local name.~%")
    (format stream "    NamedNode { kind: NodeKindTest, namespace_uri: &'static str, local_name: &'static str },~%")
    (format stream "    /// By xs: local name.~%    Atomic(&'static str),~%    FunctionWildcard,~%")
    (format stream "    FunctionTyped { params: &'static [SequenceType], result: &'static SequenceType },~%")
    (format stream "    /// map(*).~%    MapWildcard,~%")
    (format stream "    /// map(K, V): K by xs: local name.~%    MapTyped { key: &'static str, value: &'static SequenceType },~%")
    (format stream "    /// array(*).~%    ArrayWildcard,~%")
    (format stream "    ArrayTyped { member: &'static SequenceType },~%")
    ;; since emitter version 5 (internal record of 2026-11-09 S2; David, Rust plan-0134 Q1)
    (format stream "    /// map(K, V) whose K is not an atomic type's name: a choice or an enumeration.~%")
    (format stream "    MapKeyed { key: &'static ItemType, value: &'static SequenceType },~%")
    (format stream "    /// A choice item type, (A | B | ...): matches an item any alternative matches.~%")
    (format stream "    Choice(&'static [ItemType]),~%")
    (format stream "    /// An enumeration type, enum(\"a\", \"b\"): an xs:string equal to one of these (codepoints).~%")
    (format stream "    Enum(&'static [&'static str]),~%")
    (format stream "    /// A labeled record type, by its expanded name (F&O 4.0 appendix C for the fn: ones).~%")
    (format stream "    NamedRecord { namespace_uri: &'static str, local_name: &'static str },~%")
    (format stream "    /// node() under XPath 4.0: a GNode, an XNode or a JNode (jnode() | xnode()).~%")
    (format stream "    GNode,~%")
    (format stream "    /// jnode(): any JNode, or with root a JTree's root, jnode(()); value its jvalue's type.~%")
    (format stream "    JNode { root: bool, value: Option<&'static SequenceType> },~%")
    (format stream "    /// F&O 3.1's none, fn:error's result: no value matches it, not even ().~%")
    (format stream "    NoneType,~%}~%~%")
    (format stream "#[derive(Clone, Copy, Debug, PartialEq, Eq)]~%")
    (format stream "pub struct SequenceType {~%    pub item: ItemType,~%    pub occurrence: Occurrence,~%}~%~%")
    (format stream "/// A declared fixed-arity signature.~%")
    (format stream "#[derive(Clone, Copy, Debug, PartialEq, Eq)]~%")
    (format stream "pub struct FunctionSignature {~%    pub params: &'static [SequenceType],~%    pub result: SequenceType,~%}~%~%")
    (format stream "/// A variadic rule: every parameter of one type from MINIMUM_ARITY up. A named~%")
    (format stream "/// reference fixes the arity, so each yields an ordinary fixed-arity type.~%")
    (format stream "#[derive(Clone, Copy, Debug, PartialEq, Eq)]~%")
    (format stream "pub struct VariadicSignature {~%    pub minimum_arity: usize,~%    pub param: SequenceType,~%    pub result: SequenceType,~%}~%~%")
    (let ((sigs nil)
          (left-out nil))
      ;; F&O 3.1's rows of all four callable namespaces and the XSLT rows
      ;; declared as written (swift-emit::fo31-signature-entries, emitter
      ;; version 5, internal record of 2026-11-09 S2); fn:error's none is ItemType::NoneType.
      ;; One admission judgment for both emitters
      ;; (swift-emit::exportable-signature-p)
      (dolist (entry (swift-emit::fo31-signature-entries))
        (destructuring-bind (name arity params return prefix) entry
          (unless (swift-emit::exportable-signature-p entry)
            (push (list (swift-emit::signature-key prefix name arity) (swift-emit::unrenderable-reasons entry))
                  left-out))
          (when (swift-emit::exportable-signature-p entry)
            (push (list (swift-emit::signature-key prefix name arity) name arity
                        (mapcar (lambda (p) (rust-sequence-type (parse-declared-type p))) params)
                        (rust-sequence-type (parse-declared-type return)))
                  sigs))))
      (setf sigs (sort (nreverse sigs) #'string< :key #'first))
      (format stream "/// Declared signatures keyed by `prefix:localName#arity` (`fn:abs#1`), sorted. A~%")
      (format stream "/// function absent here keeps the arity-only answer; coverage is partial by~%")
      (format stream "/// declaration, and LEFT_OUT_SIGNATURES names the declared keys left out.~%")
      (format stream "/// Declared by F&O 3.1 (fn-31), fn:, map:, array: and math:, every row but~%")
      (format stream "/// fn:copy-of#0 and #1, which XSLT 3.0 declares (xslt-30#func-copy-of).~%")
      (format stream "pub const FUNCTION_SIGNATURES: &[(&str, FunctionSignature)] = &[~%")
      (dolist (row sigs)
        (destructuring-bind (key name arity params return) row
          (declare (ignore name arity))
          (format stream "    (~a, FunctionSignature { params: &[~{~a~^, ~}], result: ~a }),~%"
                  (rust-string key) params return)))
      (format stream "];~%~%")
      (emit-rust-left-out stream "LEFT_OUT_SIGNATURES" left-out)
      (format stream "~%/// Variadic rules keyed by `prefix:localName` (`fn:concat`).~%")
      (format stream "pub const VARIADIC_SIGNATURES: &[(&str, VariadicSignature)] = &[~%")
      (dolist (entry (sym-value "*FN-VARIADIC-SIGNATURES*" "CL-XML-VOCABULARIES/FN"))
        (destructuring-bind (name minimum parameter return) entry
          (format stream "    (~a, VariadicSignature { minimum_arity: ~a, param: ~a, result: ~a }),~%"
                  (rust-string (swift-emit::signature-key "fn" name)) minimum
                  (rust-sequence-type (parse-declared-type parameter))
                  (rust-sequence-type (parse-declared-type return)))))
      (format stream "];~%~%")
      (format stream "/// The signature column by id: an index into FUNCTION_SIGNATURES, or None. Emitted~%")
      (format stream "/// from the same row order as FUNCTION_TABLE so the two cannot disagree about an id.~%")
      (format stream "pub const SIGNATURE_INDEX_BY_ID: &[Option<usize>] = &[~%")
      (dolist (row rows)
        (destructuring-bind (uri local low high) row
          ;; every namespace of the index since emitter version 5 (internal record of 2026-11-09 S2)
          (let* ((prefix (car (rassoc uri swift-emit::+fo-prefix-namespaces+ :test #'string=)))
                 (index (and prefix high
                             (position (swift-emit::signature-key prefix local low) sigs :key #'first :test #'string=))))
            (format stream "    ~a,~%" (if index (format nil "Some(~a)" index) "None")))))
      (format stream "];~%~%")
      (format stream "/// The variadic rule by id: an index into VARIADIC_SIGNATURES, or None.~%")
      (format stream "pub const VARIADIC_INDEX_BY_ID: &[Option<usize>] = &[~%")
      (let ((variadics (sym-value "*FN-VARIADIC-SIGNATURES*" "CL-XML-VOCABULARIES/FN")))
        (dolist (row rows)
          (destructuring-bind (uri local low high) row
            (declare (ignore low))
            (let ((index (and (string= uri fn-uri) (null high)
                              (position local variadics :key #'first :test #'string=))))
              (format stream "    ~a,~%" (if index (format nil "Some(~a)" index) "None"))))))
      (format stream "];~%~%")
      (format stream "/// The declared signature of function id ID, if any (variadic ids answer None here;~%")
      (format stream "/// synthesise from VARIADIC_SIGNATURES at the arity asked for).~%")
      (format stream "pub fn signature_of(id: usize) -> Option<&'static FunctionSignature> {~%")
      (format stream "    SIGNATURE_INDEX_BY_ID.get(id).copied().flatten().map(|i| &FUNCTION_SIGNATURES[i].1)~%}~%"))))

(defun emit-function-signatures-40 (stream)
  "function_signatures_40.rs: CL's F&O 4.0 signature index, the fn: rows
   SWIFT-EMIT::FO40-SIGNATURE-ENTRIES answers, carried as
   FUNCTION_SIGNATURES' 3.1 rows are (SWIFT-EMIT::EXPORTABLE-SIGNATURE-P,
   each type read by SWIFT-EMIT::FO40-DECLARED-TYPE), in function_table.rs's
   types, so a port can have a 4.0 static context (internal record of 2026-11-06 S2b, Rust
   plan-0093 Q4). The same rows as FunctionSignaturesFO40.generated.swift."
  (banner stream "Declared signatures of F&O 4.0 (fn:, map:, array:, math:, xs:), as sequence types.")
  (format stream "// CL's F&O 4.0 signature index: for every arity F&O 4.0 declares a fn:,~%")
  (format stream "// map:, array:, math: or xs: function at (each key the function's~%")
  (format stream "// prefix:localName#arity), the declared types the engine's 4.0 static context reads,~%")
  (format stream "// parsed by the engine's own 4.0 grammar. The draft is~%")
  (format stream "// specs/functions-and-operators-40.xml in this export (fn-40@2026-10-28),~%")
  (format stream "// which declares every row. Every key is carried: a choice item type is~%")
  (format stream "// ItemType::Choice, an enumeration Enum, a labeled record NamedRecord by its~%")
  (format stream "// name, a JNode JNode, node() — a GNode under 4.0 — GNode, xnode() Node(None),~%")
  (format stream "// a map keyed by a choice MapKeyed. LEFT_OUT_SIGNATURES_40 names a key a later~%")
  (format stream "// draft's type has no case for: a key in neither is not declared.~%~%")
  (format stream "#[allow(unused_imports)]~%")
  (format stream "use crate::function_table::{FunctionSignature, ItemType, NodeKindTest, Occurrence, SequenceType, VariadicSignature};~%~%")
  (multiple-value-bind (fixed variadic) (swift-emit::fo40-signature-entries)
    (let ((parse #'swift-emit::fo40-declared-type)
          (sigs '())
          (left-out '())
          ;; node() a GNode under 4.0 (swift-emit::*render-version*,
          ;; internal record of 2026-11-09 S2): every rendering below is inside this binding
          (swift-emit::*render-version* :|4.0|))
      (dolist (entry fixed)
        (unless (swift-emit::exportable-signature-p entry :parse parse)
          (push (list (swift-emit::signature-key (fifth entry) (first entry) (second entry))
                      (swift-emit::unrenderable-reasons entry :parse parse))
                left-out))
        (when (swift-emit::exportable-signature-p entry :parse parse)
          (destructuring-bind (name arity params return prefix) entry
            (push (list (swift-emit::signature-key prefix name arity)
                        (mapcar (lambda (p) (rust-sequence-type (funcall parse p))) params)
                        (rust-sequence-type (funcall parse return)))
                  sigs))))
      (setf sigs (sort sigs #'string< :key #'first))
      (format stream "/// F&O 4.0's declared signatures keyed by `prefix:localName#arity`, sorted. A~%")
      (format stream "/// function absent here has no declared 4.0 signature this table can carry:~%")
      (format stream "/// LEFT_OUT_SIGNATURES_40 names the declared keys left out.~%")
      (format stream "pub const FUNCTION_SIGNATURES_40: &[(&str, FunctionSignature)] = &[~%")
      (dolist (row sigs)
        (destructuring-bind (key params return) row
          (format stream "    (~a, FunctionSignature { params: &[~{~a~^, ~}], result: ~a }),~%"
                  (rust-string key) params return)))
      (format stream "];~%~%")
      (emit-rust-left-out stream "LEFT_OUT_SIGNATURES_40" left-out)
      (format stream "~%/// F&O 4.0's variadic rules (`T ...': fn:concat) keyed by `prefix:localName`.~%")
      (format stream "pub const VARIADIC_SIGNATURES_40: &[(&str, VariadicSignature)] = &[~%")
      (dolist (entry variadic)
        (destructuring-bind (name minimum parameter return prefix) entry
          (when (swift-emit::exportable-signature-p (list name minimum (list parameter) return) :parse parse)
            (format stream "    (~a, VariadicSignature { minimum_arity: ~a, param: ~a, result: ~a }),~%"
                    (rust-string (swift-emit::signature-key prefix name)) minimum
                    (rust-sequence-type (funcall parse parameter))
                    (rust-sequence-type (funcall parse return))))))
      (format stream "];~%"))))

(defun emit-function-parameters-40 (stream)
  "function_parameters_40.rs: the parameters a keyword argument is matched
   against — for every fn:, xs:, math:, map: and array: function F&O 4.0
   declares with a fixed arity range, each run of arities whose calls bind
   to the same declared parameters, as (NAME, DEFAULT) in declaration
   order: NAME without its `$', DEFAULT the default value expression's text
   or None for a required parameter (cl internal record of 2026-11-16, Rust internal record of 2026-11-10 G2). Each
   arity is answered by the engine's own reader,
   EVAL::FN-40-SIGNATURE-PARAMETERS — the last row of a name whose range
   includes it, as EVAL::KEYWORD-CALL-POSITIONAL-ARGUMENTS asks — so the
   port matches keywords by the engine's reading, never a hand list. A
   variadic rule (fn:concat) has no run here."
  (banner stream "F&O 4.0's declared parameter names and default value texts, for keyword arguments.")
  (format stream "// What a keyword argument is matched against: for every fn:, xs:, math:,~%")
  (format stream "// map: and array: function F&O 4.0 declares with a fixed arity range, each~%")
  (format stream "// run of arities MIN..=MAX whose calls bind to the same declared parameters~%")
  (format stream "// (the engine's FN-40-SIGNATURE-PARAMETERS at each arity: the last row of the~%")
  (format stream "// name whose range includes it). A default is the declaration's own text,~%")
  (format stream "// read as XPath 4.0 by the consumer; a variadic rule (fn:concat) has no run.~%~%")
  (format stream "/// One declared parameter: its name as a keyword argument writes it (no~%")
  (format stream "/// `$`), and its default value expression's text, None when required.~%")
  (format stream "#[derive(Clone, Copy, Debug, PartialEq, Eq)]~%")
  (format stream "pub struct Parameter {~%    pub name: &'static str,~%    pub default: Option<&'static str>,~%}~%~%")
  (let ((names '())
        (runs '()))
    (dolist (row (cdr (assoc :fn-40 cl-xml-vocabularies/eval::*derived-fn-signatures-40*)))
      (destructuring-bind (prefix local declared-arity min-arity varargs-p &rest more) row
        (declare (ignore more))
        (when (and (member prefix '("fn" "xs" "math" "map" "array") :test #'string=)
                   (not varargs-p))
          (let ((entry (assoc (cons prefix local) names :test #'equal)))
            (if entry
                (setf (second entry) (min (second entry) min-arity)
                      (third entry) (max (third entry) declared-arity))
                (push (list (cons prefix local) min-arity declared-arity) names))))))
    (dolist (entry names)
      (destructuring-bind ((prefix . local) low high) entry
        (let ((run nil))
          (loop for arity from low to high
                for parameters = (cl-xml-vocabularies/eval::fn-40-signature-parameters prefix local arity)
                do (cond ((and run (equal (fourth run) parameters))
                          (setf (third run) arity))
                         (t (when (and run (fourth run)) (push run runs))
                            (setf run (list (format nil "~a:~a" prefix local) arity arity parameters))))
                finally (when (and run (fourth run)) (push run runs))))))
    (setf runs (sort runs (lambda (a b)
                            (or (string< (first a) (first b))
                                (and (string= (first a) (first b)) (< (second a) (second b)))))))
    (format stream "/// `prefix:localName`, the arities MIN..=MAX of the run, its parameters; sorted.~%")
    (format stream "pub const FUNCTION_PARAMETERS_40: &[(&str, usize, usize, &[Parameter])] = &[~%")
    (dolist (run runs)
      (destructuring-bind (key low high parameters) run
        (format stream "    (~a, ~d, ~d, &[~{~a~^, ~}]),~%"
                (rust-string key) low high
                (mapcar (lambda (p)
                          (format nil "Parameter { name: ~a, default: ~a }"
                                  (rust-string (car p))
                                  (if (eq (cdr p) :required)
                                      "None"
                                      (format nil "Some(~a)" (rust-string (cdr p))))))
                        parameters))))
    (format stream "];~%")))

;;; ===================================================================
;;; The operator table
;;; ===================================================================

(defun emit-operator-table (stream)
  (banner stream "Binary operator precedence, for a precedence-climbing parser.")
  (format stream "/// One binary operator: spelling, the IR head it builds, binding power (higher binds tighter).~%")
  (format stream "#[derive(Clone, Copy, Debug, PartialEq, Eq)]~%")
  (format stream "pub struct BinaryOperator {~%    pub spelling: &'static str,~%    pub head: &'static str,~%    pub power: u8,~%    pub left_associative: bool,~%}~%~%")
  (format stream "pub const BINARY_OPERATORS: &[BinaryOperator] = &[~%")
  (dolist (row (funcall (find-symbol "BINARY-OPERATOR-TABLE" "CL-XML-VOCABULARIES/PARSER")))
    (destructuring-bind (spelling head power associativity) row
      (format stream "    BinaryOperator { spelling: ~a, head: ~a, power: ~a, left_associative: ~a },~%"
              (rust-string spelling) (rust-string (string-downcase (symbol-name head)))
              power (if (eq associativity :left) "true" "false"))))
  (format stream "];~%~%")
  (format stream "/// Operators spelled with TWO keywords whose right operand is a sequence type: (head, first, second).~%")
  (format stream "pub const TYPE_OPERATORS: &[(&str, &str, &str)] = &[~%")
  (dolist (row (sym-value "*TYPE-OPERATOR-SPELLINGS*" "CL-XML-VOCABULARIES/PARSER"))
    (destructuring-bind (head first second) row
      (format stream "    (~a, ~a, ~a),~%"
              (rust-string (string-downcase (symbol-name head))) (rust-string first) (rust-string second))))
  (format stream "];~%~%")
  (format stream "/// Binding power of the prefix operators, tighter than every binary operator.~%")
  (format stream "pub const UNARY_POWER: u8 = 15;~%~%")
  (format stream "/// The binary operator spelled SPELLING, if any.~%")
  (format stream "pub fn binary_operator(spelling: &str) -> Option<&'static BinaryOperator> {~%")
  (format stream "    BINARY_OPERATORS.iter().find(|o| o.spelling == spelling)~%}~%"))

(defun emit-normalization (stream)
  "Unicode Normalization Form C, as three tables DERIVED FROM THE IMAGE
   rather than transcribed: the engine's OWNED Unicode database
   (OWNED-UNICODE-DATABASE, at +OWNED-UNICODE-VERSION+, the version the
   engine's own normalisation answers at: OWNED-NORMALIZE) answers every
   question and this prints the answers. Until internal record of 2026-12-12 (internal record of 2026-12-12 R1) the
   host Lisp's SB-UNICODE answered, at its own version (15.0 on SBCL
   2.6.9), so the port normalised at 15.0 while the engine answered at
   18.0.0; the derivation is unchanged, and the rows it adds are the
   characters 16.0 to 18.0 assigned.

   WHY THE KERNEL NEEDS THEM. Serialization 3.1 §6.1.13 / §7.4.12 escape
   a URI attribute value's non-ASCII characters, and HTML 4.01 B.2.1's
   recipe — which the XSLT30TS catalogue's expected results follow —
   puts the value in NFC FIRST: a decomposed `å' is `%C3%A5', not
   `a%CC%8A'. The compiled tier had no normalization at all, so
   output-0101/0101a/0101b/0164 and result-document-0263/0265 were six
   ratchet DIFFs the moment the html method opened (2026-09-23), each of
   them that one character.

   THE THREE TABLES, and why these three:
     CANONICAL_DECOMPOSITION — every non-Hangul character whose full
       canonical decomposition is not itself, ALREADY RECURSIVE (the
       emitter asks for NFD, which is the fixed point), so the kernel
       needs no recursion of its own. Hangul is algorithmic and is not
       listed.
     COMBINING_CLASS — the characters whose canonical combining class is
       not zero, for the canonical ORDERING step.
     COMPOSITION — the (starter, combining) pairs that compose, DERIVED
       BY ASKING: a two-character decomposition is a composition pair
       only when normalizing it back answers the original character.
       That is how the composition EXCLUSIONS get here without a list of
       them — 90 of the 779 two-character decompositions are excluded,
       and none of them is named in this file."
  (banner stream "Unicode Normalization Form C: decomposition, combining class, composition.")
  (format stream "//! Derived from the engine's owned Unicode ~a database by tools/emit-rust.lisp.~%"
          cl-xml-vocabularies/unicode:+owned-unicode-version+)
  (format stream "//! The algorithm over them is `xdm::unicode::nfc`.~%~%")
  (let ((decomps '()) (classes '()) (pairs '())
        (db (cl-xml-vocabularies/unicode:owned-unicode-database)))
    (dotimes (cp #x110000)
      (unless (<= #xD800 cp #xDFFF)
        (let ((ch (code-char cp)))
          (when ch
            (let ((class (or (ignore-errors (cl-xml-vocabularies/unicode:combining-class cp db)) 0)))
              (when (plusp class) (push (cons cp class) classes)))
            (let ((nfd (ignore-errors (cl-xml-vocabularies/unicode:owned-normalize (string ch) :nfd))))
              (when (and nfd (not (string= nfd (string ch))) (not (<= #xAC00 cp #xD7A3)))
                (push (cons cp (map 'list #'char-code nfd)) decomps)
                ;; The composition PAIR is the single-step one, which the
                ;; full decomposition does not show: e+macron+acute is
                ;; three characters in NFD and the pair that makes
                ;; U+1E17 is (U+0113, U+0301). So: compose the prefix,
                ;; and keep the pair only when the whole thing answers
                ;; this character — which also drops the exclusions,
                ;; without a list of them.
                (let* ((prefix (cl-xml-vocabularies/unicode:owned-normalize (subseq nfd 0 (1- (length nfd))) :nfc))
                       (last-ch (char nfd (1- (length nfd)))))
                  (when (= 1 (length prefix))
                    (let ((back (cl-xml-vocabularies/unicode:owned-normalize
                                 (coerce (list (char prefix 0) last-ch) 'string)
                                 :nfc)))
                      (when (and (= 1 (length back)) (char= (char back 0) ch))
                        (push (list (char-code (char prefix 0)) (char-code last-ch) cp)
                              pairs)))))))))))
    (setf decomps (nreverse decomps) classes (nreverse classes) pairs (nreverse pairs))
    (format stream "/// Every non-Hangul character whose full canonical decomposition is not~%")
    (format stream "/// itself, as (character, its decomposition). Already RECURSIVE: the~%")
    (format stream "/// mapping is the NFD fixed point, so no caller needs to re-apply it.~%")
    (format stream "pub const CANONICAL_DECOMPOSITION: &[(u32, &[u32])] = &[~%")
    (dolist (row decomps)
      (format stream "    (0x~4,'0X, &[~{0x~4,'0X~^, ~}]),~%" (car row) (cdr row)))
    (format stream "];~%~%")
    (format stream "/// The characters whose canonical combining class is not zero.~%")
    (format stream "pub const COMBINING_CLASS: &[(u32, u8)] = &[~%")
    (dolist (row classes)
      (format stream "    (0x~4,'0X, ~d),~%" (car row) (cdr row)))
    (format stream "];~%~%")
    ;; Sorted by (starter, combining) so the kernel can binary-search it.
    (setf pairs (sort pairs (lambda (a b)
                              (or (< (first a) (first b))
                                  (and (= (first a) (first b)) (< (second a) (second b)))))))
    (format stream "/// (starter, combining) -> composite, for the canonical composition~%")
    (format stream "/// step, sorted by the pair. Composition exclusions are absent by~%")
    (format stream "/// DERIVATION, not by a list: a pair is here only when normalizing it~%")
    (format stream "/// answers the composite.~%")
    (format stream "pub const COMPOSITION: &[(u32, u32, u32)] = &[~%")
    (dolist (row pairs)
      (format stream "    (0x~4,'0X, 0x~4,'0X, 0x~4,'0X),~%" (first row) (second row) (third row)))
    (format stream "];~%")))

(defun emit-case-mapping (stream)
  "fn:upper-case / fn:lower-case (F&O 3.1 §5.4.7-8) and full case folding as
   tables ASKED OF THE ENGINE, at its owned Unicode version: the rows of
   SWIFT-EMIT::CASE-MAPPING-TABLES, the one reading both ports receive (the
   Swift port's CaseMapping.generated.swift carries the same rows in the same
   order).

   WHY NOT RUST'S OWN to_uppercase. F&O leaves the Unicode version
   implementation-defined, and the two implementations were measured at
   different ones (2026-09-23): over every code point, 55 characters map
   differently in each direction. Neither answer is wrong; a kernel on std
   would simply change its answers with the toolchain, and the ratchet would
   find it on someone else's schedule.

   THE TABLES:
     UPPERCASE / LOWERCASE — every character whose full mapping is not
       itself, with the expansion (ß is SS), asked one character at a time.
     CASED / CASE_IGNORABLE — the two properties Final_Sigma reads (Unicode
       §3.13), as sorted inclusive ranges, from the OWNED bits the engine's
       own Final_Sigma reads. Until internal record of 2026-12-12 they came from SB-UNICODE, at
       the host SBCL's Unicode (15.0 on 2.6.9) beside mappings at the owned
       18.0.0.
     FOLD — full case folding (CaseFolding C and F), for fn:lang's caseless
       default match (F&O 3.1 §13.4)."
  (let ((tables (swift-emit::case-mapping-tables)))
    (banner stream "Unicode full case mapping, full case folding, and the two properties Final_Sigma reads.")
    (format stream "//! Derived from the engine's own case mapping by tools/emit-rust.lisp.~%")
    (format stream "//! The algorithm over them is `xdm::unicode::{upper_case, lower_case}`.~%~%")
    (format stream "/// The Unicode version every table answers at: the engine's owned version.~%")
    (format stream "pub const UNICODE_VERSION: &str = ~a;~%~%" (rust-string (getf tables :version)))
    (flet ((mapping (name doc rows)
             (format stream "/// ~a~%" doc)
             (format stream "pub const ~a: &[(u32, &[u32])] = &[~%" name)
             (dolist (row rows)
               (format stream "    (0x~4,'0X, &[~{0x~4,'0X~^, ~}]),~%" (car row) (cdr row)))
             (format stream "];~%~%"))
           (ranges (name doc rows)
             (format stream "/// ~a~%" doc)
             (format stream "pub const ~a: &[(u32, u32)] = &[~%" name)
             (dolist (row rows)
               (format stream "    (0x~4,'0X, 0x~4,'0X),~%" (car row) (cdr row)))
             (format stream "];~%~%")))
      (mapping "UPPERCASE" "Every character whose full uppercase is not itself, sorted." (getf tables :upper))
      (mapping "LOWERCASE" "Every character whose full lowercase (out of context) is not itself, sorted."
               (getf tables :lower))
      (ranges "CASED" "Unicode `Cased`, as sorted inclusive ranges." (getf tables :cased))
      (ranges "CASE_IGNORABLE" "Unicode `Case_Ignorable`, as sorted inclusive ranges." (getf tables :case-ignorable))
      (mapping "FOLD" "Every character whose full case folding (CaseFolding C and F) is not itself, sorted."
               (getf tables :fold)))))

;;; ===================================================================
;;; lib.rs and the driver
;;; ===================================================================

(defparameter *generated-modules*
  '(("cast_matrix" . emit-cast-matrix)
    ("arg_conventions" . emit-conventions)
    ("spec_codes" . emit-spec-codes)
    ("ir_vocabulary" . emit-ir-vocabulary)
    ("collation" . emit-collation-capabilities)
    ("atomic_types" . emit-atomic-types)
    ("function_table" . emit-function-table)
    ;; CL's F&O 4.0 signature index (internal record of 2026-11-06 S2b)
    ("function_signatures_40" . emit-function-signatures-40)
    ;; its parameter names and default texts, for keyword arguments (internal record of 2026-11-16)
    ("function_parameters_40" . emit-function-parameters-40)
    ("operator_table" . emit-operator-table)
    ("normalization" . emit-normalization)
    ("case_mapping" . emit-case-mapping))
  "Module name -> emitter; each becomes src/NAME.rs and a `pub mod` in lib.rs.")

(defun emit-lib (stream)
  (banner stream "The xdm-generated crate root.")
  (format stream "//! Surfaces EMITTED from the cl-xml-vocabularies image's declared tables.~%")
  (format stream "//!~%")
  (format stream "//! Nothing here is written by hand: `tools/emit-rust.lisp` in the parent~%")
  (format stream "//! checkout prints every module from the same declared data the Swift port~%")
  (format stream "//! receives as `XDMGenerated`, and `check-drift` there compares this text~%")
  (format stream "//! against a fresh rendering. Everything is `const`: no runtime, no~%")
  (format stream "//! allocation, no dependency, one build for native and wasm32.~%")
  (format stream "#![no_std]~%~%")
  (dolist (m *generated-modules*)
    (format stream "pub mod ~a;~%" (car m)))
  (format stream "~%/// Bumped by the emitter when the emitted SHAPE changes (not when the data does).~%")
  (format stream "pub const EMITTER_VERSION: u32 = ~a;~%" *emitter-version*))

(defun targets (output-root)
  (cons (cons (merge-pathnames "lib.rs" output-root) 'emit-lib)
        (loop for (name . emitter) in *generated-modules*
              collect (cons (merge-pathnames (format nil "~a.rs" name) output-root) emitter))))

(defun render (emitter)
  (with-output-to-string (s) (funcall emitter s)))

(defun emit-all (&key (output-root *default-output-root*) (verbose t))
  "Write every generated file. Returns an alist of (path . byte-count)."
  (ensure-directories-exist output-root)
  (loop for (path . emitter) in (targets output-root)
        for text = (render emitter)
        do (with-open-file (out path :direction :output :if-exists :supersede
                                     :if-does-not-exist :create :external-format :utf-8)
             (write-string text out))
           (when verbose
             (format t "~&emitted ~a (~a bytes)~%" (file-namestring path) (length text)))
        collect (cons (namestring path) (length text))))

(defun check-drift (&key (output-root *default-output-root*) (verbose t))
  "Compare committed output against a fresh render, banner excluded
   (the banner carries the engine SHA — see swift-emit::body-only for
   why comparing it would make the guard a treadmill).

   :MISSING-CHECKOUT when the Rust repo isn't present; :OK; or the list
   of stale file names."
  (if (not (probe-file output-root))
      (progn
        (when verbose
          (format t "~&rust-emit: no Rust checkout at ~a — skipping drift check~%" output-root))
        :missing-checkout)
      (let ((stale nil))
        (loop for (path . emitter) in (targets output-root)
              for name = (file-namestring path)
              for fresh = (render emitter)
              for current = (when (probe-file path)
                              (with-open-file (in path :external-format :utf-8)
                                (let ((buf (make-string (file-length in))))
                                  (subseq buf 0 (read-sequence buf in)))))
              do (unless (and current
                              (equal (swift-emit::body-only fresh)
                                     (swift-emit::body-only current)))
                   (push name stale)))
        (cond (stale
               (when verbose
                 (format t "~&rust-emit: STALE generated output: ~{~a~^, ~}~%" stale)
                 (format t "~&  regenerate with: sbcl --non-interactive --eval '(load \"tools/emit-rust.lisp\")' --eval '(cl-xml-vocabularies/rust-emit:emit-all)'~%"))
               stale)
              (t
               (when verbose (format t "~&rust-emit: generated output current~%"))
               :ok)))))
