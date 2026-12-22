;;;; tools/compile-stylesheet-rust.lisp — compile ONE stylesheet, from the
;;;; engine's own compiled IR, to a Rust crate over the xdm kernel.
;;;;
;;;; Usage (cold image, FROM THE PROJECT ROOT):
;;;;   sbcl --non-interactive --load ~/quicklisp/setup.lisp \
;;;;        --eval '(load "tools/compile-stylesheet-rust.lisp")' \
;;;;        --eval '(cl-xml-vocabularies/rust-stylesheet:compile-stylesheet-to-rust
;;;;                  (merge-pathnames "corpus/catalog.xsl" (cl-xml-vocabularies/rust-stylesheet:rust-tree))
;;;;                  :name "catalog")'
;;;;   ;; RUST-TREE is the rust-xml-vocabularies checkout: RUST_XML_VOCABULARIES,
;;;;   ;; or one nested in or beside this tree (internal record of 2026-10-29 S6). Then, in it:
;;;;   cargo run -q -p catalog-stylesheet --example run -- corpus/catalog.xml
;;;;
;;;; WHAT THIS IS. The Lisp image is the COMPILER; Rust is the target.
;;;; The printer walks the structures `compile-stylesheet' produces — the
;;;; same templates (pattern, priority, mode, body) and the same XPath IR
;;;; the evaluator and the streamability classifier read, the ones
;;;; +xslt-ir-heads+ / +xpath-ir-heads+ declare and the shape suites
;;;; validate over the whole corpus — and prints straight-line Rust that
;;;; navigates with `NodeRef<'d>', builds `Seq<'d>' values, writes into a
;;;; `Builder', and calls `xdm::rt' for the XPath rules. Nothing is
;;;; parsed in Rust.
;;;;
;;;; THE MEMORY CONTRACT is the generated signature:
;;;;     pub fn transform<'d>(doc: &'d Document, out: &mut Builder) -> XdmResult<()>
;;;; Every focus, binding and intermediate value carries `'d', the source
;;;; document's lifetime; the borrow checker proves no node handle
;;;; outlives it and no result node aliases it. The escape tables decide
;;;; the shape: heads of class :none / :binds become locals (`let', `for'
;;;; — the frame region); :captures / :persists (closures, globals,
;;:; accumulators, keys) would become owned `Rc' values and are DOORS this
;;;; first printer refuses by name rather than approximates.
;;;;
;;;; SCOPE is the first corpus (rust-xml-vocabularies/corpus/catalog.xsl,
;;;; step 3 of the Rust arc). Every head, function and axis outside it
;;;; errors with the head named — "not yet compiled to Rust" — so the
;;;; unsupported surface is a listed set, never a silent approximation.

(unless (find-package "CL-XML-VOCABULARIES/EVAL")
  (asdf:load-system "cl-xml-vocabularies/impl"))

(unless (find-package "CL-XML-VOCABULARIES/RUST-EMIT")
  (load (merge-pathnames "tools/emit-rust.lisp"
                         (asdf:system-source-directory "cl-xml-vocabularies"))))

(defpackage #:cl-xml-vocabularies/rust-stylesheet
  (:nicknames #:rust-stylesheet)
  (:use #:cl)
  (:export #:compile-stylesheet-to-rust #:*default-stylesheets-root* #:rust-tree
           #:unsupported #:crate-prefix #:kernel-dependency #:write-stylesheet-manifests))

(in-package #:cl-xml-vocabularies/rust-stylesheet)

(defun rust-tree ()
  "The rust-xml-vocabularies checkout the generated crates belong to,
   DISCOVERED, never assumed (Rust plan-0040 R4, internal record of 2026-10-29 S6): the
   directory RUST_XML_VOCABULARIES names; else one nested in this tree
   (the old layout) or beside it, whichever holds a Cargo.toml. An error
   naming the variable when there is none."
  (let* ((cl (asdf:system-source-directory "cl-xml-vocabularies"))
         (named (uiop:getenv "RUST_XML_VOCABULARIES"))
         (candidates (if (and named (plusp (length named)))
                         (list (uiop:ensure-directory-pathname named))
                         (list (merge-pathnames "rust-xml-vocabularies/" cl)
                               (merge-pathnames "../rust-xml-vocabularies/" cl)))))
    (or (find-if (lambda (d) (probe-file (merge-pathnames "Cargo.toml" d))) candidates)
        (error "rust-stylesheet: no rust-xml-vocabularies checkout at ~{~a~^ or ~}; set RUST_XML_VOCABULARIES"
               (mapcar #'namestring candidates)))))

(defparameter *default-stylesheets-root* nil
  "Where a compiled stylesheet's crate lands: crates/stylesheets/NAME/
   under this directory — NIL: RUST-TREE's crates/stylesheets/, found when
   a crate is written.")

(defun stylesheets-root (&optional (root *default-stylesheets-root*))
  "ROOT, or the discovered checkout's crates/stylesheets/ (RUST-TREE)."
  (or root (merge-pathnames "crates/stylesheets/" (rust-tree))))

(defun crate-prefix (dir)
  "The crate-name prefix of the Rust workspace DIR is in: the value of
   `prefix' in the [workspace.metadata.crate-names] table of the nearest
   Cargo.toml at or above DIR that declares [workspace] — the port's ONE
   setting (cl internal record of 2026-11-29, decisions of 2026-11-29 and 2026-11-29), which its
   tools/crate-names.py applies to the hand-written manifests. NIL when
   there is no such workspace or it sets no prefix: the names unprefixed,
   as before the setting."
  (loop for d = (uiop:ensure-directory-pathname dir) then (uiop:pathname-parent-directory-pathname d)
        for toml = (merge-pathnames "Cargo.toml" d)
        for text = (and (probe-file toml) (uiop:read-file-string toml :external-format :utf-8))
        when (and text (search (format nil "~%[workspace]") (format nil "~%~a" text)))
          return (let ((table (search (format nil "~%[workspace.metadata.crate-names]") text)))
                   (and table
                        (cl-ppcre:register-groups-bind (prefix)
                            ("(?m)^prefix\\s*=\\s*\"([a-z0-9-]*)\"" (subseq text (1+ table)))
                          (and (plusp (length prefix)) prefix))))
        until (equal d (uiop:pathname-parent-directory-pathname d))))

(defun kernel-dependency (key path prefix)
  "A generated crate's dependency line on the workspace crate whose
   dependency KEY (its unprefixed name: xdm, xdm-generated, xslt-runner) is
   the crate at PATH: under PREFIX the package PREFIX-KEY, so the generated
   Rust, which names the crate by KEY (`use xdm::...'), is the same text
   whatever the prefix (cl internal record of 2026-11-29: those sources are frozen inputs)."
  (if prefix
      (format nil "~a = { package = \"~a-~a\", path = \"~a\" }" key prefix key path)
      (format nil "~a = { path = \"~a\" }" key path)))

(define-condition unsupported (error)
  ((what :initarg :what :reader unsupported-what)
   (form :initarg :form :initform nil :reader unsupported-form))
  (:report (lambda (c s)
             (format s "rust-stylesheet: ~a is not yet compiled to Rust~@[: ~s~]"
                     (unsupported-what c) (unsupported-form c)))))

(defun door (what &optional form)
  "Refuse WHAT by name. A census binds a handler that invokes the
   PLACEHOLDER restart, records WHAT, and lets the printer continue on
   a `todo!()` so ONE stylesheet reports ALL its doors, not the first."
  (restart-case (error 'unsupported :what what :form form)
    (placeholder ()
      :report "Print a todo!() placeholder and continue."
      "todo!(\"door\")")))

;;; ===================================================================
;;; Slot consumption: every IR node the printer reads, its arity checked
;;; ===================================================================
;;;
;;; The printer reads the engine's IR by POSITION, and the engine adds
;;; slots (internal record of 2026-10-29, from Rust plan-0043 F2/F4: xsl:source-document's
;;; body read as (car (last rest)) after a base-URI slot was appended
;;; behind it — 1,693 modules printed an empty body, silently). So every
;;; head an arm prints carries a row in +CONSUMED-IR-SLOTS+: the slots the
;;; arm CONSUMES, each one read or deliberately set aside by name in the
;;; arm. A node with more slots than its row — a slot nobody read — or
;;; fewer is refused with IR-SLOT-DRIFT, an ERROR (a printer error, never a
;;; door), so an IR change stops the emit instead of misreading it. The
;;; gate pin test-xquery-reader-plan-0050-s1-slot-consumption holds every
;;; row against the engine's constructors (src/xslt/compiler.lisp) and
;;; shape tables (src/xslt/ir-shapes.lisp, src/eval/ir-shape.lisp).

(define-condition ir-slot-drift (error)
  ((head :initarg :head :reader ir-slot-drift-head)
   (context :initarg :context :reader ir-slot-drift-context)
   (slots :initarg :slots :reader ir-slot-drift-slots)
   (consumed :initarg :consumed :reader ir-slot-drift-consumed))
  (:report (lambda (c s)
             (format s "rust-stylesheet: IR slot drift — ~(~a~) ~s has ~d slot~:p, the printer consumes ~a"
                     (ir-slot-drift-context c) (ir-slot-drift-head c) (ir-slot-drift-slots c)
                     (ir-slot-drift-consumed c)))))

(defparameter +consumed-ir-slots+
  '(;; --- XSLT instructions (EMIT-INSTRUCTION and its helpers) ---------
    (:xslt :text 1 1)
    (:xslt :literal-result-element 4 12)
    (:xslt :xsl-attribute 4 7)
    (:xslt :xsl-comment 2 2)
    (:xslt :xsl-pi 3 3)
    (:xslt :xsl-namespace 3 3)
    (:xslt :tvt 0 :rest)
    (:xslt :value-of 1 2)
    (:xslt :value-of-body 1 2)
    (:xslt :variable 2 4)               ; AS-PLAN set aside (internal record of 2026-12-16)
    (:xslt :apply-templates 4 4)
    (:xslt :next-match 1 2)
    (:xslt :apply-imports 1 2)
    (:xslt :for-each 3 3)
    (:xslt :analyze-string 5 6)
    (:xslt :if 2 2)
    (:xslt :choose 0 :rest)
    (:xslt :copy-of 1 6)
    (:xslt :xsl-sequence 1 1)
    (:xslt :try 3 3)
    (:xslt :document 1 5)
    (:xslt :conditional-content 0 :rest)
    (:xslt :sequence 0 :rest)
    (:xslt :xsl-element 3 11)
    (:xslt :copy 2 7)
    (:xslt :source-document 8 8)
    (:xslt :call-template 2 2)
    (:xslt :xsl-number 6 7)
    (:xslt :for-each-group 5 7)
    (:xslt :result-document 4 11)
    (:xslt :xsl-message 3 4)
    ;; --- operand forms inside instructions -----------------------------
    (:operand :xpath 1 1)
    (:operand :rtf 1 2)
    (:operand :when 2 2)
    (:operand :otherwise 1 1)
    (:operand :catch 2 3)
    (:operand :attribute-avt 3 4)
    (:operand :attribute-constant 3 3)
    (:operand :on-empty 2 2)
    (:operand :on-non-empty 2 2)
    (:operand :sort 4 8)
    ;; --- XPath IR (EXPR, TEST-EXPR, IN-STATIC-CONTEXT) -----------------
    (:xpath :default-element-namespace 2 2)
    (:xpath :in-scope-namespaces 2 2)
    (:xpath :xpath-1.0-compat 1 1)
    (:xpath :static-base-uri 2 2)
    (:xpath :literal 1 1)
    (:xpath :number 1 1)
    (:xpath :neg 1 1) (:xpath :pos 1 1)
    (:xpath :to 2 2)
    (:xpath :variable 1 1)
    (:xpath :if 3 3)
    (:xpath :for 2 2)
    (:xpath :let 2 2)
    (:xpath :named-fn-ref 2 2)
    (:xpath :inline-fn 3 7)
    (:xpath :string-concat 2 :rest)
    (:xpath :context-item 0 0)
    (:xpath :path 0 :rest)
    (:xpath :child 1 :rest) (:xpath :attribute 1 :rest) (:xpath :self 1 :rest)
    (:xpath :descendant 1 :rest) (:xpath :parent 1 :rest) (:xpath :descendant-or-self 1 :rest)
    (:xpath :ancestor 1 :rest) (:xpath :ancestor-or-self 1 :rest)
    (:xpath :following-sibling 1 :rest) (:xpath :preceding-sibling 1 :rest)
    (:xpath :following 1 :rest) (:xpath :preceding 1 :rest)
    (:xpath :call 1 :rest)
    (:xpath :eq 2 2) (:xpath :ne 2 2) (:xpath :lt 2 2) (:xpath :le 2 2) (:xpath :gt 2 2) (:xpath :ge 2 2)
    (:xpath := 2 2) (:xpath :/= 2 2) (:xpath :!= 2 2) (:xpath :< 2 2) (:xpath :<= 2 2) (:xpath :> 2 2) (:xpath :>= 2 2)
    (:xpath :and 2 2) (:xpath :or 2 2)
    (:xpath :filter 1 :rest)
    (:xpath :simple-map 2 2)
    (:xpath :instance-of 2 2)
    (:xpath :is 2 2) (:xpath :precedes 2 2) (:xpath :follows 2 2)
    (:xpath :union 2 2)
    (:xpath :sequence 0 :rest))
  "(CONTEXT HEAD MIN MAX): the operand slots the printer's arm for HEAD
   consumes in CONTEXT (:xslt an instruction, :operand a form inside one,
   :xpath an expression) — MAX :rest when the arm walks every slot. A head
   with no row is not printed (its arm, if any, is a door).")

(defun consumed-ir-slots (context head)
  "The (MIN MAX) row of +CONSUMED-IR-SLOTS+ for HEAD in CONTEXT, or NIL."
  (cddr (find-if (lambda (row) (and (eq (first row) context) (eq (second row) head)))
                 +consumed-ir-slots+)))

(defun check-consumed (context ir)
  "IR, after refusing it with IR-SLOT-DRIFT when it is a node whose slot
   count is outside its row in +CONSUMED-IR-SLOTS+: a slot the printer
   would not read, or one it would read that is not there."
  (let ((row (and (consp ir) (keywordp (car ir)) (consumed-ir-slots context (car ir)))))
    (when row
      (let ((n (loop for tail on (cdr ir) count t))
            (min (first row))
            (max (second row)))
        (unless (and (<= min n) (or (eq max :rest) (<= n max)))
          (error 'ir-slot-drift :head (car ir) :context context :slots n
                                :consumed (if (eq max :rest)
                                              (format nil "~d or more" min)
                                              (format nil "~d to ~d" min max)))))))
  ir)

(defun constructor-arity (x)
  "When X is a form building an IR node — (list :HEAD …), (list* :HEAD …)
   or (cons :HEAD …) — the node's operand count as that form writes it:
   (list :HEAD a b) is 2; (cons :HEAD xs) is :rest; (list* :HEAD a b (and c
   (list d))), an optional trailing slot, is 3; any other LIST* is
   (:at-least 2). NIL for anything else, and for a LIST* whose tail is
   another node's (cdr / cddr / nthcdr / rest x): that rewrites a node, it
   does not define one."
  (when (and (consp x) (member (car x) '(list list* cons))
             (consp (cdr x)) (keywordp (second x)))
    (let ((fixed (length (cddr x)))
          (tail (car (last x))))
      (ecase (car x)
        (list fixed)
        (cons :rest)
        (list*
         (cond ((and (consp tail) (member (car tail) '(cdr cddr nthcdr rest))) nil)
               ((and (consp tail) (member (car tail) '(and when))
                     (consp (car (last tail))) (eq (car (car (last tail))) 'list))
                (+ (1- fixed) (length (cdr (car (last tail))))))
               (t (list :at-least (1- fixed)))))))))

(defun engine-constructor-arities
    (&optional (file (merge-pathnames "src/xslt/compiler.lisp"
                                      (asdf:system-source-directory "cl-xml-vocabularies"))))
  "HEAD -> the arities the stylesheet compiler FILE builds it with, read
   (never evaluated) in its package: the constructor is the definition the
   printer must follow (CONSTRUCTOR-ARITY says how each is counted)."
  (let ((table (make-hash-table))
        (*package* (find-package "CL-XML-VOCABULARIES/XSLT"))
        (*read-eval* nil))
    (labels ((walk (x)
               (when (consp x)
                 (let ((n (constructor-arity x)))
                   (when n (pushnew n (gethash (second x) table) :test #'equal)))
                 (loop for tail on x while (consp tail) do (walk (car tail))))))
      (with-open-file (s file)
        (loop for form = (read s nil s)
              until (eq form s)
              do (walk form))))
    table))

(defun engine-ir-arity (context head constructors)
  "(values MAX SOURCE): how many operand slots the engine gives HEAD in
   CONTEXT — an integer, :rest, or NIL when nothing declares it. For an
   instruction or an operand form, the compiler's constructors
   (CONSTRUCTORS, from ENGINE-CONSTRUCTOR-ARITIES): :rest if one is
   variadic, else the largest; failing a constructor, the XSLT shape
   tables (instruction rows first: xsl:on-empty is an instruction the
   printer reads as an operand of its conditional content). For XPath IR,
   the shape table written from the parser."
  (flet ((shape-max (&rest tables)
           (let ((row (some (lambda (rows) (assoc head rows)) tables)))
             (and row (third row)))))
    (if (eq context :xpath)
        (values (shape-max cl-xml-vocabularies/eval::+xpath-ir-shapes+) :xpath-shape)
        (let ((built (gethash head constructors)))
          (cond ((find-if (lambda (n) (or (consp n) (eq n :rest))) built) (values :rest :constructor))
                (built (values (reduce #'max built) :constructor))
                (t (values (shape-max cl-xml-vocabularies/xslt::+xslt-ir-shapes+
                                      cl-xml-vocabularies/xslt::+xslt-operand-forms+)
                           :xslt-shape)))))))

(defun slot-drift (&key (rows +consumed-ir-slots+) (constructors (engine-constructor-arities)))
  "The rows of ROWS whose consumed MAX disagrees with the engine's arity:
   ((CONTEXT HEAD CONSUMED ENGINE SOURCE) …). A printer that walks every
   slot (:rest) agrees with any arity; one that reads a fixed number agrees
   only with that number. A row whose head nothing declares comes back
   with ENGINE NIL (unverified)."
  (loop for (context head nil max) in rows
        for (engine source) = (multiple-value-list (engine-ir-arity context head constructors))
        unless (or (eq max :rest) (eql engine max))
          collect (list context head max engine source)))

(defun instruction-case-keys (form)
  "The keyword keys of the (case (car instr) …) in FORM, EMIT-INSTRUCTION's
   text: the instruction heads it dispatches."
  (let ((keys '()))
    (labels ((walk (x)
               (when (consp x)
                 (if (and (eq (car x) 'case) (equal (second x) '(car instr)))
                     (dolist (clause (cddr x))
                       (dolist (k (if (listp (car clause)) (car clause) (list (car clause))))
                         (when (keywordp k) (pushnew k keys))))
                     (loop for tail on x while (consp tail) do (walk (car tail)))))))
      (walk form))
    (nreverse keys)))

(defparameter *comparisons*
  ;; `!=' parses as :/= — the printer's table named :!= alone until
  ;; 2026-09-19, so every general not-equal was a door (254 stylesheets).
  '((:= . "Eq") (:!= . "Ne") (:/= . "Ne") (:< . "Lt") (:<= . "Le") (:> . "Gt") (:>= . "Ge")
    (:eq . "Eq") (:ne . "Ne") (:lt . "Lt") (:le . "Le") (:gt . "Gt") (:ge . "Ge")))

(defun expression-head-keys (form)
  "The heads FORM, EXPR's text, tests HEAD against: (eq head :K),
   (member head '(…)), and (assoc head *comparisons*)'s keys."
  (let ((keys '()))
    (labels ((walk (x)
               (when (consp x)
                 (cond ((and (eq (car x) 'eq) (eq (second x) 'head) (keywordp (third x)))
                        (pushnew (third x) keys))
                       ((and (eq (car x) 'member) (eq (second x) 'head)
                             (consp (third x)) (eq (car (third x)) 'quote))
                        (dolist (k (second (third x))) (pushnew k keys)))
                       ((and (eq (car x) 'assoc) (eq (second x) 'head))
                        (dolist (row *comparisons*) (pushnew (car row) keys))))
                 (loop for tail on x while (consp tail) do (walk (car tail))))))
      (walk form))
    (nreverse keys)))

(defun printer-dispatched-heads
    (&optional (file (merge-pathnames "tools/compile-stylesheet-rust.lisp"
                                      (asdf:system-source-directory "cl-xml-vocabularies"))))
  "((:xslt . HEADS) (:xpath . HEADS)): the heads EMIT-INSTRUCTION's case
   and EXPR's head tests name, read from this file's text — what
   +CONSUMED-IR-SLOTS+ must cover."
  (let ((*package* (find-package "CL-XML-VOCABULARIES/RUST-STYLESHEET"))
        (*read-eval* nil)
        (xslt '()) (xpath '()))
    (with-open-file (s file)
      (loop for form = (read s nil s)
            until (eq form s)
            when (and (consp form) (eq (car form) 'defun))
              do (case (second form)
                   (emit-instruction (setf xslt (instruction-case-keys form)))
                   (expr (setf xpath (expression-head-keys form))))))
    (list (cons :xslt xslt) (cons :xpath xpath))))

;;; ===================================================================
;;; Output helpers
;;; ===================================================================

(defvar *out* nil)
(defvar *indent* 0)

(defun line (fmt &rest args)
  ;; A plain indent string: `~v@{` would iterate over the REMAINING
  ;; arguments and eat the control string (measured: FORMAT's
  ;; (OR STRING FUNCTION) type error on the first line printed).
  (format *out* "~a~?~%" (make-string (* 4 *indent*) :initial-element #\Space) fmt args))

(defmacro with-indent (&body body)
  `(let ((*indent* (1+ *indent*))) ,@body))

(defun rs (s) (rust-emit::rust-string s))

(defun rust-ident (name)
  "A Rust identifier fragment from an XML name: non-alphanumerics to `_`."
  (let ((s (map 'string (lambda (c) (if (alphanumericp c) (char-downcase c) #\_)) name)))
    (if (and (plusp (length s)) (digit-char-p (char s 0))) (concatenate 'string "_" s) s)))

;;; ===================================================================
;;; XPath IR -> a Rust expression of type Seq<'d>
;;; ===================================================================
;;;
;;; Every function here returns a STRING holding one Rust expression.
;;; Blocks `{ … }` keep it expression-shaped where statements are
;;; needed. The dynamic focus is always the Rust variable `focus`;
;;; a predicate's closure rebinds it, which is XPath's own scoping.

(defvar *default-element-namespace* nil
  "The default element namespace of the expression being printed, bound
   from the compiler's `(:default-element-namespace NS …)' stamp; \"\"
   is a stamped NO namespace, NIL is unstamped (never seen from an XSLT
   compile, and a door rather than the engine's any-namespace leniency).")

(defvar *in-scope-namespaces* nil
  "The prefix → URI alist of the expression being printed, bound from
   the compiler's `(:in-scope-namespaces ALIST …)' stamp.")

(defvar *namespaces-stamped* nil
  "True inside an `(:in-scope-namespaces ALIST …)' stamp. Outside one, an
   expression's prefixes resolve as the engine resolves them at run time:
   against *STYLESHEET-STATIC-NAMESPACES* (see STATIC-NS-REF).")

(defvar *pattern-static-context* nil
  "The static-context slot of the pattern EMIT-PATTERN-MATCHER is printing
   under, so it binds each context once. See *STYLESHEET-STATIC-NAMESPACES*.")

(defvar *stylesheet-static-namespaces* nil
  "The compiled stylesheet's static namespaces, which the engine binds for
   the whole transformation (CALL-WITH-TRANSFORM-SCOPE) and so what a
   pattern whose static context records NO namespaces resolves against.
   Bound by EMIT-LIB.")

(defvar *compat* nil
  "True while printing an expression the compiler stamped
   `(:xpath-1.0-compat IR)' — XSLT 1.0 behavior (XSLT 3.0 §3.9.1). What
   the mode changes among what this printer prints: general comparison
   (XPath 3.1 §3.7.2's 1.0 rules, rt::general_compare_bc), V[1] for an
   argument declared as a single item (§3.1.5.2), and the FIRST item of
   an xsl:value-of with no separator and of an attribute value template.
   A value comparison under it is a door: the engine still applies 1.0
   conversions there that the spec does not.")

(defun static-context-p (ir)
  (and (consp ir) (member (car ir) '(:default-element-namespace :in-scope-namespaces
                                     :xpath-1.0-compat :static-base-uri))))

(defun compat-stamped-p (ir)
  "Is IR stamped for XPath 1.0 compatibility mode, under any other stamps?"
  (loop while (static-context-p ir)
        do (if (eq (car ir) :xpath-1.0-compat)
               (return t)
               (setf ir (third ir)))))

(defvar *stylesheet-path* nil
  "The principal stylesheet module's FILE, bound by the printer's callers
   (the ratchet, the census, COMPILE-STYLESHEET-TO-RUST): what
   fn:document('') and fn:doc('') answer — the engine's
   STYLESHEET-SOURCE-DOCUMENT, the principal module whatever module the
   call sits in.")

(defvar *stylesheet-base* nil
  "The directory of the stylesheet being printed, for resolving a constant
   xsl:source-document href — the base URI is a compile-time fact, so the
   printed crate carries an absolute path rather than resolving at run
   time against a working directory it does not control.")

(defun in-static-context (ir fn)
  "Call FN on IR with the compiler's static-context stamps BOUND, not
   stripped. The first printer stripped them, so every unprefixed name
   test printed as no-namespace whatever xpath-default-namespace said
   (xpath-default-namespace-0104 / -0601) and a prefixed one printed its
   PREFIX where the URI belongs (avt-2101: `http:val')."
  (check-consumed :xpath ir)
  (case (and (consp ir) (car ir))
    (:default-element-namespace
     (let ((*default-element-namespace* (second ir))) (in-static-context (third ir) fn)))
    (:in-scope-namespaces
     (let ((*in-scope-namespaces* (second ir)) (*namespaces-stamped* t))
       (in-static-context (third ir) fn)))
    (:xpath-1.0-compat
     (let ((*compat* t)) (in-static-context (second ir) fn)))
    ;; The static base an xml:base or an included module's own file made
    ;; (`(:static-base-uri URI …)'): what doc('') names and a relative
    ;; URI resolves beside, both print-time facts here — so the stamp
    ;; rebinds the two the printers read. A base naming no local file (an
    ;; http: xml:base) has nothing to print against: a door.
    (:static-base-uri
     (let ((path (static-base-stamp-path (second ir))))
       (if path
           (let ((*stylesheet-path* path)
                 (*stylesheet-base* (make-pathname :defaults path :name nil :type nil)))
             ;; both are DEFVARed further down this file
             (declare (special *stylesheet-path* *stylesheet-base*))
             (in-static-context (third ir) fn))
           (door "a static base URI naming no local file (xml:base)" ir))))
    (t (funcall fn ir))))

(defun static-base-stamp-path (uri)
  "The local PATHNAME a `(:static-base-uri URI …)' stamp names — a file:
   URI's path, or a bare path as the engine writes a module's base — or
   NIL for any other absolute URI."
  (cond ((and (>= (length uri) 5) (string-equal "file:" uri :end2 5))
         (cl-xml-vocabularies/fn::parse-file-uri uri))
        ((position #\: uri) nil)
        (t (pathname uri))))

(defvar *corpus-root* nil
  "The directory every file a printed module names lies under — the corpus
   its stylesheets come from, as the caller discovered it (the ratchet:
   the xslt30 driver's *XSLT30-ROOT*). A path under it prints as
   `rt::corpus_path(\"REL\")', which the kernel resolves at run time against
   the root the runner is given (XDM_CORPUS_ROOT); any other path is a door.
   So a crate is the same text on every host and answers wherever the
   corpus is (internal record of 2026-10-29 S5; Rust plan-0043 F6: 40,627 absolute paths into
   one host's corpus cache).")

(defun path-literal (path)
  "The Rust `&'static str' expression for PATH (a pathname, a path string,
   or a URI). An ABSOLUTE local path — a pathname, a string beginning `/',
   a file: URI — prints as `rt::corpus_path(\"REL\")', REL its path below
   *CORPUS-ROOT*, and one outside the root (or with no root) is a door:
   never a host's absolute path. Anything else — a relative reference, an
   http: base — names no host's file and prints as itself."
  (let ((file (cond ((pathnamep path) (namestring path))
                    ((and (>= (length path) 5) (string-equal "file:" path :end2 5))
                     (namestring (cl-xml-vocabularies/fn::parse-file-uri path)))
                    (t path))))
    (if (not (and (plusp (length file)) (char= (char file 0) #\/)))
        (rs file)
        (let* ((root (and *corpus-root* (namestring *corpus-root*)))
               (root (and root (string-right-trim "/" root)))
               (rel (and root (> (length file) (length root))
                         (string= root file :end2 (length root))
                         (char= (char file (length root)) #\/)
                         (subseq file (1+ (length root))))))
          (if rel
              (format nil "rt::corpus_path(~a)" (rs rel))
              (door "a file outside the corpus root" file))))))

(defvar *engine-revision* nil
  "The engine revision a module's header names, read ONCE by a caller
   printing many (the ratchet's EMIT), or NIL: git's HEAD, asked per
   module. Asked per module, a commit made while an emit ran split one
   crate across revisions (internal record of 2026-10-29 S5, measured on its own run).")

(defun engine-revision ()
  "*ENGINE-REVISION*, or git's HEAD now."
  (or *engine-revision* (swift-emit::engine-revision)))

(defvar *regenerate* nil
  "The text of a module header's `Regenerate' line, bound by a caller that
   writes modules into a crate layout of its own (the ratchet's EMIT: the
   xslt30 shards), or NIL: the COMPILE-STYLESHEET-TO-RUST call that remakes
   this one crate (REGENERATE-LINE). Until internal record of 2026-10-30 every module named
   rust-xml-vocabularies/corpus/NAME.xsl, the nested layout, wrong for the
   xslt30 modules in any layout (internal record of 2026-10-29 R4).")

(defun stylesheet-path-form (path)
  "The Lisp form a header prints for the stylesheet at PATH, with no host's
   absolute path in it: under the Rust tree, merged onto RUST-TREE; under
   this tree, the relative string COMPILE-STYLESHEET-TO-RUST merges onto
   the project root; elsewhere the file's name alone."
  (flet ((under (root)
           (let ((p (ignore-errors (truename path)))
                 (r (and root (ignore-errors (truename root)))))
             (and p r (uiop:subpathp p r)))))
    (let ((in-rust (under (ignore-errors (rust-tree))))
          (in-cl (under (asdf:system-source-directory "cl-xml-vocabularies"))))
      (cond (in-rust (format nil "(merge-pathnames ~s (cl-xml-vocabularies/rust-stylesheet:rust-tree))"
                             (uiop:unix-namestring in-rust)))
            (in-cl (format nil "~s" (uiop:unix-namestring in-cl)))
            (t (format nil "~s" (file-namestring path)))))))

(defun regenerate-line (name)
  "The header's `Regenerate' line for module NAME: *REGENERATE*, or the
   COMPILE-STYLESHEET-TO-RUST call over *STYLESHEET-PATH* (internal record of 2026-10-30,
   internal record of 2026-10-29 R4)."
  (or *regenerate*
      (format nil "Regenerate, from the CL project root: sbcl --non-interactive --load ~~/quicklisp/setup.lisp --eval '(load \"tools/compile-stylesheet-rust.lisp\")' --eval '(cl-xml-vocabularies/rust-stylesheet:compile-stylesheet-to-rust ~a :name \"~a\")'"
              (if *stylesheet-path*
                  (stylesheet-path-form *stylesheet-path*)
                  (format nil "~s" (format nil "~a.xsl" name)))
              name)))

(defvar *static-ns-tables* nil
  "While EMIT-LIB prints one stylesheet: an EQUAL hash table from a static
   namespace context — (BINDINGS . DEFAULT-ELEMENT-NAMESPACE) — to the
   index N of the `static NS_N: rt::StaticNs' it prints at the end, one
   per DISTINCT context. See STATIC-NS-REF.")

(defun static-ns-ref ()
  "A Rust `&rt::StaticNs' for the expression being printed: its
   statically known namespaces and its default element/type namespace
   (XPath 3.1 §2.1.1), which the kernel needs where it casts a string or
   an untypedAtomic to xs:QName — general comparison (§3.7.2) and the
   xs:QName constructor (F&O 3.1 §18.2). A compiled transform has no
   static context at run time, so the context is printed as data, one
   `static' per distinct set, and passed by reference. Per EXPRESSION, not
   per stylesheet: the three xsl:when of XSLT30TS choose-0106 each bind
   `my' differently, and so does an xsl:function body its caller (probe
   p43 g11). An expression the compiler did NOT stamp resolves as the
   engine resolves it at run time: against the stylesheet's static
   namespaces, which the transformation scope binds. COMPILE-XPATH writes
   no stamp for an EMPTY set, so unstamped means no prefix declared in
   scope — XSLT30TS bug-6201, whose XSLT namespace is the DEFAULT one.
   The first cut refused it, on the claim that every expression binds at
   least xsl; census 72 lost bug-6201 to that door."
  (unless *static-ns-tables*
    (door "a namespace-sensitive cast printed outside a stylesheet"))
  (let* ((bindings (loop with seen = '()
                         for (prefix . uri) in (if *namespaces-stamped*
                                                   *in-scope-namespaces*
                                                   *stylesheet-static-namespaces*)
                         ;; the default namespace (xmlns=) is NOT the default
                         ;; element/type namespace (XSLT 3.0 §5.1.2, p43 g17);
                         ;; the innermost binding of a prefix is the first,
                         ;; and an inner UNdeclaration hides an outer one
                         when (and (stringp prefix) (plusp (length prefix))
                                   (not (member prefix seen :test #'string=)))
                           do (push prefix seen)
                           and when (and (stringp uri) (plusp (length uri)))
                                 collect (cons prefix uri)))
         (default (and (stringp *default-element-namespace*)
                       (plusp (length *default-element-namespace*))
                       *default-element-namespace*))
         (key (cons (sort (copy-list bindings) #'string< :key #'car) default)))
    (format nil "&NS_~d"
            (or (gethash key *static-ns-tables*)
                (setf (gethash key *static-ns-tables*) (hash-table-count *static-ns-tables*))))))

(defun instruction-bindings-expr (bindings)
  "A Rust `&[(&str, &str)]' for an xsl:element / xsl:attribute name's
   prefix: the INSTRUCTION's in-scope namespaces (XSLT 3.0 §11.2 /
   §11.3), which the compiler records on the IR as (prefix uri) lists
   (INSTRUCTION-NAMESPACE-BINDINGS) — the `.bindings' of the same
   `static NS_k' table STATIC-NS-REF prints. Until step 42 this was the
   crate's STYLESHEET_NAMESPACES, the stylesheet-wide union, and a prefix
   RE-bound on the instruction took the outer meaning in the engine and
   here alike (probe p44)."
  ;; The escaping door EMIT-LIB applies to the union, for a URI only an
  ;; instruction's own re-binding declares (namespace-3202's shape).
  (when (some (lambda (b) (find-if (lambda (c) (member c '(#\" #\< #\&))) (second b))) bindings)
    (door "a namespace URI that an attribute value must escape"))
  (let ((ref (let ((*in-scope-namespaces* (mapcar (lambda (b) (cons (first b) (second b))) bindings))
                   (*namespaces-stamped* t)
                   (*default-element-namespace* nil))
               (static-ns-ref))))
    (format nil "~a.bindings" (subseq ref 1))))

(defun name-test (test axis)
  "TEST resolved against the static context on AXIS (XPath 3.1 §3.3.2.1):
   an unprefixed name is in the default element namespace on an element
   axis and in NO namespace on the attribute axis; a prefix resolves
   through the in-scope namespaces, unbound being XPST0081 in the engine."
  (flet ((q (ns local)
           (if (string= ns "")
               (format nil "rt::NameTest::Local(~a)" (rs local))
               (format nil "rt::NameTest::Q(~a, ~a)" (rs ns) (rs local)))))
    (cond ((and (symbolp test) (string= (symbol-name test) "*")) "rt::NameTest::Any")
          ((or (stringp test)
               (and (consp test) (eq (car test) :qname) (null (second test))))
           (let ((local (if (stringp test) test (third test))))
             (cond ((eq axis :attribute) (q "" local))
                   (*default-element-namespace* (q *default-element-namespace* local))
                   (t (door "an unprefixed name test with no stamped default namespace" test)))))
          ((and (consp test) (eq (car test) :qname))
           (let ((uri (or (cdr (assoc (second test) *in-scope-namespaces* :test #'equal))
                          (and (equal (second test) "xml") "http://www.w3.org/XML/1998/namespace"))))
             (if uri
                 (q uri (third test))
                 (door "a name test with an unbound prefix" test))))
          ;; `*:local` — that local name in any namespace or none.
          ((and (consp test) (eq (car test) :wildcard-local))
           (format nil "rt::NameTest::LocalAny(~a)" (rs (second test))))
          ;; `p:*` — any local name in p's namespace.
          ((and (consp test) (eq (car test) :namespace))
           (let ((uri (or (cdr (assoc (second test) *in-scope-namespaces* :test #'equal))
                          (and (equal (second test) "xml") "http://www.w3.org/XML/1998/namespace"))))
             (if uri
                 (format nil "rt::NameTest::Namespace(~a)" (rs uri))
                 (door "a namespace wildcard with an unbound prefix" test))))
          (t (door "name test" test)))))

(defvar *in-pattern* nil
  "True while a pattern's matcher function is printed: it binds only the
   globals, so a variable that is not one is refused by name (EXPR).")

(defvar *group-scope* nil
  "Inside an xsl:for-each-group body being printed: :KEYED under group-by /
   group-adjacent (current-grouping-key() is the group's key), T under
   group-starting-with / -ending-with (it is absent), NIL elsewhere — where
   fn:current-group / current-grouping-key are refused by name.")

(defvar *current-rule* nil
  "While a template RULE's body prints: (MODE-IDENT NEXT-MATCH-START
   APPLY-IMPORTS-START) — the mode's dispatcher and the two positions in
   its order the two re-dispatching instructions resume at. NEXT-MATCH-
   START is the first rule strictly worse than this one (§6.7); APPLY-
   IMPORTS-START is the first rule of strictly LOWER IMPORT PRECEDENCE
   (§6.6), which is a different number: xsl:next-match may step to a
   lower-priority rule of the SAME precedence and xsl:apply-imports may
   not. Both are positions in one order because that order is
   precedence-major (TEMPLATE-BETTER-P), so `lower precedence' is a
   suffix of it.

   NIL where there is no current template rule (§6.8): a named template,
   a function, a global, and any body evaluated with a changed focus
   (xsl:for-each, for-each-group, source-document, a sort body), which
   clears it. :ALL for a rule in mode #all, whose current mode is not
   static.")

(defvar *attribute-sets* nil
  "Each declared xsl:attribute-set name to the `asN' function that writes
   its attributes (ATTRIBUTE-SET-TABLE), for the use sites to call.")

(defvar *range-vars* nil
  "The Rust names of the RANGE variables in scope where an expression is
   printed — those an XPath `for' binds inside the expression itself.
   Kept apart from *IN-SCOPE-VARS* because a pattern's printed function
   cannot see an instruction's locals (the :variable arm refuses them
   there) but CAN see a range variable its own predicate binds.")

(defvar *catch-door-vars* nil
  "Inside an xsl:catch body: (RUST-NAME . LOCAL) for each $err:* variable
   the kernel does not carry — description, value, module, line-number,
   column-number, additional (XSLT 3.0 §6.4). Their values are the
   ENGINE's own text and locations, which a compiled transform cannot
   reproduce, so a reference is a door named for the variable rather than
   a value that would differ.")

(defparameter +err-ns+ "http://www.w3.org/2005/xqt-errors"
  "The standard errors namespace (XPath 3.1 §2.3.2), which the $err:*
   variables of an xsl:catch are in. A parameter, not a constant: a
   string DEFCONSTANT refuses a second load of this file.")

(defvar *for-counter* 0
  "A number for each printed `for', so nested ones name their
   accumulator and item distinctly rather than relying on shadowing.")

(defvar *in-scope-vars* nil
  "The Rust names (VAR-NAME) of the LOCAL variables and parameters in scope
   where an expression is being printed: pushed as each binding is printed,
   rebound around each body by EMIT-BODY (so a variable is in scope for its
   following siblings and their descendants — XSLT 3.0 §9.9's rule, which
   the printed Rust blocks mirror), and fresh for each template, named
   template and function. A reference to a name neither here nor a global
   is XPST0008, which the engine does not detect statically
   (error-xpst0008a/b); the printer refuses it by name rather than print a
   name Rust cannot resolve — or, worse, one an OUTER binding shadows.")

(defvar *temporary-state-expr* "out.is_temporary()"
  "The Rust bool a nested Builder's OUTPUT STATE (XSLT 3.0 §25.2) is set
   from: `true' for the value of an xsl:variable / param / with-param /
   function / key / sort (BODY-VALUE-EXPR and the key and sort bodies bind
   it), else the enclosing builder's own state — an xsl:attribute or
   xsl:message body is in its caller's state, since 3.0.")

(defun var-name (sym)
  "The Rust identifier for a variable, by its EXPANDED name: `v_LOCAL` in
   no namespace, `v_URI__LOCAL` in one. A name arrives as a symbol (the
   compiler's interned QName: a declaration) or, for a prefixed
   reference, as the lexical string `p:local`, resolved here through the
   in-scope namespaces the expression's stamp binds, or `Q{uri}local`,
   whose URI holds colons of its own (call-template-0703's
   `$Q{http://0702.com/}pvar1' read as the prefix `Q{http' until
   2026-09-20). Until 2026-09-17 the
   two spellings printed differently — declaration `txt:me` as `v_me`,
   reference `$txt:me` as `v_txt_me` — which only compiled while every
   reference sat in the declaring function (variable-1005 reached a
   global)."
  (multiple-value-bind (uri local)
      (cond ((symbolp sym)
             (values (or (cl-xml-vocabularies/eqname:name-uri sym) "") (symbol-name sym)))
            (t
             (let* ((s (princ-to-string sym))
                    (close (and (>= (length s) 2) (string= "Q{" s :end2 2)
                                (position #\} s)))
                    (colon (position #\: s)))
               (cond
                 (close (values (subseq s 2 close) (subseq s (1+ close))))
                 ((null colon) (values "" s))
                 (t
                  (let ((uri (cdr (assoc (subseq s 0 colon) *in-scope-namespaces* :test #'equal))))
                    (unless uri
                      (return-from var-name (door "a variable reference with an unbound prefix" s)))
                    (values uri (subseq s (1+ colon)))))))))
    (if (string= uri "")
        (format nil "v_~a" (rust-ident local))
        (format nil "v_~a__~a" (rust-ident uri) (rust-ident local)))))

(defvar *axis-order* nil
  "True while STEP-EXPR prints the bare axis step a PREDICATED step filters:
   a reverse axis must then hand its nodes over nearest first, since the
   predicates count positions in AXIS order (XPath 3.1 §3.3.2.1 —
   `ancestor::*[1]' is the parent); `rt::per_node' restores document order
   after them.")

(defvar *current-var* nil
  "The Rust name fn:current() reads, inside an XPath closure that rebinds
   `focus' (a predicate, `!', a path step): `cur_focus', the instruction's
   own focus captured before the first such closure (XSLT 3.0 §20.4.1: the
   current item does not change inside the expression). NIL where `focus'
   IS the instruction's — outside any closure, and in a sort key, a key's
   use=, a template body, which set the current item themselves.")

(defun with-current-capture (thunk)
  "THUNK's Rust expression — one that prints an XPath closure rebinding
   `focus' — with the instruction's focus captured as `cur_focus' for any
   fn:current() inside it. Only the OUTERMOST such expression captures, and
   only when fn:current() was actually printed: the capture is a
   `{ let cur_focus = &focus; … }' block around the whole expression."
  (if *current-var*
      (funcall thunk)
      (let* ((*current-var* "cur_focus")
             (text (funcall thunk)))
        (if (search "cur_focus" text)
            (format nil "{ let cur_focus = &focus; ~a }" text)
            text))))

(defun step-expr (input step)
  "INPUT is a Rust expression (Seq<'d>); STEP is (AXIS TEST . PREDICATES).

   A step's predicates apply PER CONTEXT NODE (XPath 3.1 §3.3.2: `*/z[2]`
   is the second z of EACH child, not the second z overall — position-5901
   answered 1 where the engine answers 5), so a predicated step runs the
   axis and its filters once per input item, through `rt::per_node`."
  (destructuring-bind (axis test &rest predicates) step
    (when predicates
      (return-from step-expr
        (with-current-capture
          (lambda ()
            (let ((inner (let ((*axis-order* t))              ; the bare axis step over ONE node,
                           (step-expr "one" (list axis test))))) ; in the order its predicates count
              (dolist (p predicates)
                (setf inner (format nil "rt::filter(~a, |focus: &rt::Focus<'d>| -> XdmResult<rt::Seq<'d>> { Ok(~a) })?"
                                    inner (expr p))))
              (format nil "rt::per_node(~a, |one: rt::Seq<'d>| -> XdmResult<rt::Seq<'d>> { Ok(~a) })?"
                      input inner))))))
    ;; A KIND test as the step's test (`text()`, `comment()`,
    ;; `attribute::node()`, `self::text()`, …) — the kernel's kind_step over
    ;; the axis, KIND-TEST-RUST's test. The three `node()` steps below keep
    ;; their own kernel functions.
    (when (and (consp test) (eq (car test) :kind-test)
               (member axis '(:child :attribute :self :descendant :descendant-or-self :parent))
               (not (and (eq (second test) :node) (member axis '(:child :parent :descendant-or-self)))))
      (return-from step-expr
        (format nil "rt::kind_step(&~a, rt::Axis::~a, ~a)?" input
                (ecase axis
                  (:child "Child") (:attribute "Attribute") (:self "SelfAxis")
                  (:descendant "Descendant") (:descendant-or-self "DescendantOrSelf") (:parent "Parent"))
                (kind-test-rust test step))))
    (let ((base
            (ecase axis
              (:child (if (and (consp test) (eq (car test) :kind-test) (eq (second test) :node))
                          (format nil "rt::child_nodes(&~a)?" input)
                          (format nil "rt::child_step(&~a, ~a)?" input (name-test test axis))))
              (:attribute (format nil "rt::attribute_step(&~a, ~a)?" input (name-test test axis)))
              (:self (format nil "rt::self_step(&~a, ~a)?" input (name-test test axis)))
              (:descendant (format nil "rt::descendant_step(&~a, ~a)?" input (name-test test axis)))
              (:parent (if (or (eq test :node)
                             (and (consp test) (eq (car test) :kind-test) (eq (second test) :node)))
                         (format nil "rt::parent_step(&~a)?" input)
                         ;; `parent::NAME` filters; the first printer dropped
                         ;; the test (a silent door: axes-025, path-006).
                         (format nil "rt::parent_step_named(&~a, ~a)?" input (name-test test axis))))
              ;; Every `//` is `(:descendant-or-self :node)` between two steps;
              ;; the explicit axis takes a name or node(). The kernel returns
              ;; document order, and every step after it re-establishes that
              ;; order over the now-nested input (rt::in_document_order).
              (:descendant-or-self
               (if (or (eq test :node)
                       (and (consp test) (eq (car test) :kind-test) (eq (second test) :node)))
                   (format nil "rt::descendant_or_self_nodes(&~a)?" input)
                   (format nil "rt::descendant_or_self_step(&~a, ~a)?" input (name-test test axis))))
              ;; The reverse and sibling axes (XPath 3.1 §3.3.2.1), through the
              ;; kernel's one walk (rt::axis_step): a name test selects
              ;; elements, a kind test what it names; document order, or axis
              ;; order under a predicate (*AXIS-ORDER*).
              ((:ancestor :ancestor-or-self :following-sibling
                :preceding-sibling :following :preceding)
               (format nil "rt::axis_step(&~a, rt::Axis::~a, ~a, ~:[false~;true~])?"
                       input
                       (ecase axis
                         (:ancestor "Ancestor") (:ancestor-or-self "AncestorOrSelf")
                         (:following-sibling "FollowingSibling") (:preceding-sibling "PrecedingSibling")
                         (:following "Following") (:preceding "Preceding"))
                       (cond ((eq test :node) "rt::StepTest::Kind(rt::KindTest::AnyNode)")
                             ((and (consp test) (eq (car test) :kind-test))
                              (format nil "rt::StepTest::Kind(~a)" (kind-test-rust test step)))
                             (t (format nil "rt::StepTest::Name(~a)" (name-test test axis))))
                       *axis-order*))
              ;; The kernel has no namespace nodes.
              (:namespace
               (door "the namespace axis" step)))))
      (dolist (p predicates base)
        (setf base (format nil "rt::filter(~a, |focus: &rt::Focus<'d>| -> XdmResult<rt::Seq<'d>> { Ok(~a) })?"
                           base (expr p)))))))

(defun path-expr (steps)
  "A path: the first step may be any expression (`$v/x`, `f()/x`); a
   later non-axis step (`a/name()`) is evaluated once per input item as
   the focus, the results joined in document order (XPath 3.1 §3.3.1.1)."
  (let ((input "focus.context()?")
        (first t)
        (axes '(:child :attribute :self :descendant :parent :descendant-or-self :ancestor
                :ancestor-or-self :following-sibling :preceding-sibling :following
                :preceding :namespace)))
    ;; FIRST is a flag, not a comparison against the initial expression: a
    ;; leading `.` PRINTS `focus.context()?`, so `./(a, b)` read its second
    ;; step as the first and skipped the document-order sort the path owes
    ;; it (bug-5802 — `./(//c[@id='33'], //c[@id='11'])`).
    (dolist (step steps input)
      (setf input
            (cond ((and (consp step) (eq (car step) :root))
                   "rt::root_node(&focus)?")
                  ((and (consp step) (member (car step) axes))
                   (step-expr input step))
                  (first
                   (expr step))
                  (t (let ((in input))
                       (with-current-capture
                         (lambda ()
                           (format nil "rt::path_expr_step(~a, |focus: &rt::Focus<'d>| -> XdmResult<rt::Seq<'d>> { Ok(~a) })?"
                                   in (expr step))))))))
      (setf first nil))))

(defparameter *derived-string-types*
  '(("normalizedString" . "NormalizedString") ("token" . "Token") ("language" . "Language")
    ("NMTOKEN" . "NmToken") ("Name" . "Name") ("NCName" . "NcName")
    ("ID" . "Id") ("IDREF" . "IdRef") ("ENTITY" . "Entity"))
  "The types derived from xs:string by restriction (XSD 1.1 Part 2 §3.4)
   and the kernel's rt::StrType for each (step 47): a constructor casts
   through the type's facets, and `as=' and `instance of' test the
   annotation the value carries.")

(defparameter *string-list-types*
  '(("NMTOKENS" . "NmToken") ("IDREFS" . "IdRef") ("ENTITIES" . "Entity"))
  "The built-in LIST types and their item types: a constructor splits the
   value into items (rt::cast_list).")

(defun derived-string-as-item (local)
  "The Rust `AsItem' for the derived string type LOCAL, or NIL."
  (let ((row (assoc local *derived-string-types* :test #'string=)))
    (and row (format nil "rt::AsItem::Derived(rt::StrType::~a)" (cdr row)))))

(defun constructor-expr (local args)
  "`xs:TYPE(value)` — a constructor function, printed as the kernel's cast.
   The type names the kernel's value space holds; any other is refused by
   name, as the `as=` door does."
  (unless (= (length args) 1)
    (door (format nil "xs:~a with ~d arguments" local (length args))))
  ;; xs:QName (F&O 3.1 §18.2): a string or untypedAtomic — ANY, not only a
  ;; literal; the literal-only rule was XPath 2.0's — cast with its prefix
  ;; resolved in the expression's STATIC context and no prefix taking the
  ;; default element/type namespace, which the kernel receives as data
  ;; (STATIC-NS-REF). Until step 41 a literal was resolved here at print
  ;; time and a non-literal or an unprefixed name was a door.
  (when (string= local "QName")
    (return-from constructor-expr
      (format nil "rt::cast_qname(&~a, ~a)?" (expr (first args)) (static-ns-ref))))
  ;; a built-in LIST type (step 47): the value split into its items
  (let ((row (assoc local *string-list-types* :test #'string=)))
    (when row
      (return-from constructor-expr
        (format nil "rt::cast_list(~a, rt::StrType::~a, \"xs:~a\")?" (expr (first args)) (cdr row) local))))
  (let ((item (or (derived-string-as-item local)
                  (cdr (assoc local '(("string" . "rt::AsItem::Str")
                                      ("boolean" . "rt::AsItem::Boolean")
                                      ("integer" . "rt::AsItem::Integer")
                                      ("decimal" . "rt::AsItem::Decimal")
                                      ("double" . "rt::AsItem::Double")
                                      ("date" . "rt::AsItem::Date")
                                      ("time" . "rt::AsItem::Time")
                                      ("dateTime" . "rt::AsItem::DateTime")
                                      ("anyAtomicType" . "rt::AsItem::AnyAtomic")
                                      ("untypedAtomic" . "rt::AsItem::UntypedAtomic"))
                              :test #'equal)))))
    (unless item (door (format nil "the constructor xs:~a" local)))
    (format nil "rt::cast(~a, ~a)?" (expr (first args)) (or item "rt::AsItem::Str"))))

(defun sub-picture-expr (picture df)
  "A Rust `rt::Picture` for one format-number sub-picture: the engine's own
   analysis (%PARSE-SUB-PICTURE) run NOW, at compile time, and printed as
   a literal — or, when the analysis raises, the FODF1310 message, which
   the kernel raises when this sub-picture is the one the value selects
   (when the engine would have analysed it)."
  (flet ((ch (c) (format nil "'\\u{~x}'" (char-code c))))
    (handler-case
        (let ((sp (cl-xml-vocabularies/fn::%parse-sub-picture picture df)))
          (format nil "rt::Picture::Valid(rt::SubPicture { prefix: ~a, suffix: ~a, min_int: ~d, min_frac: ~d, max_frac: ~d, int_groups: &[~{~d~^, ~}], regular: ~d, multiplier: ~d, exp_char: ~a, min_exp: ~d, zero_digit: ~a })"
                  (rs (cl-xml-vocabularies/fn::sub-pic-prefix sp))
                  (rs (cl-xml-vocabularies/fn::sub-pic-suffix sp))
                  (cl-xml-vocabularies/fn::sub-pic-min-int sp)
                  (cl-xml-vocabularies/fn::sub-pic-min-frac sp)
                  (cl-xml-vocabularies/fn::sub-pic-max-frac sp)
                  (cl-xml-vocabularies/fn::sub-pic-int-groups sp)
                  (or (cl-xml-vocabularies/fn::sub-pic-regular sp) 0)
                  (cl-xml-vocabularies/fn::sub-pic-multiplier sp)
                  (let ((e (cl-xml-vocabularies/fn::sub-pic-exp-char sp)))
                    (if e (format nil "Some(~a)" (ch e)) "None"))
                  (cl-xml-vocabularies/fn::sub-pic-min-exp sp)
                  (ch (cl-xml-vocabularies/fn::sub-pic-zero-digit sp))))
      (error (e) (format nil "rt::Picture::Invalid(~a)" (rs (princ-to-string e)))))))

(defun decimal-format-rust (df)
  "The kernel's `rt::DecimalFormat` for DF: the properties fn:format-number
   reads at RUN time (F&O 3.1 §4.7.1) — the separators, the minus sign,
   NaN and infinity. The picture's own characters (digit, zero-digit,
   pattern-separator, percent, per-mille, exponent-separator) were read at
   print time, by SUB-PICTURE-EXPR under the same DF. The default format
   prints as the kernel's DEFAULT."
  (let ((d cl-xml-vocabularies/fn::*default-decimal-format*))
    (flet ((ch (c) (format nil "'\\u{~x}'" (char-code c))))
      (if (and (char= (cl-xml-vocabularies/fn::decimal-format-decimal-separator df)
                      (cl-xml-vocabularies/fn::decimal-format-decimal-separator d))
               (char= (cl-xml-vocabularies/fn::decimal-format-grouping-separator df)
                      (cl-xml-vocabularies/fn::decimal-format-grouping-separator d))
               (char= (cl-xml-vocabularies/fn::decimal-format-minus-sign df)
                      (cl-xml-vocabularies/fn::decimal-format-minus-sign d))
               (string= (cl-xml-vocabularies/fn::decimal-format-nan df)
                        (cl-xml-vocabularies/fn::decimal-format-nan d))
               (string= (cl-xml-vocabularies/fn::decimal-format-infinity df)
                        (cl-xml-vocabularies/fn::decimal-format-infinity d)))
          "rt::DecimalFormat::DEFAULT"
          (format nil "rt::DecimalFormat { decimal_separator: ~a, grouping_separator: ~a, minus_sign: ~a, nan: ~a, infinity: ~a }"
                  (ch (cl-xml-vocabularies/fn::decimal-format-decimal-separator df))
                  (ch (cl-xml-vocabularies/fn::decimal-format-grouping-separator df))
                  (ch (cl-xml-vocabularies/fn::decimal-format-minus-sign df))
                  (rs (cl-xml-vocabularies/fn::decimal-format-nan df))
                  (rs (cl-xml-vocabularies/fn::decimal-format-infinity df)))))))

(defun regex-names-block-p (pattern)
  "Does the XPath regex PATTERN (a literal) use a Unicode block escape,
   \\p{Is…} or \\P{Is…}? The kernel's translator has no block table, so a
   literal that needs one is a printer door rather than a run-time
   refusal."
  (or (search "\\p{Is" pattern) (search "\\P{Is" pattern)))

(defvar *imported-schema-uris* nil
  "The target namespaces of the stylesheet's xsl:import-schema
   declarations, bound by EMIT-LIB: a call in one of them is a constructor
   for a user-defined type, not an undeclared function.")

(defvar *arena-expr* "g.arena"
  "The Rust expression for the transform's TreeArena where a temporary tree
   is being printed: `g.arena` in a template, `arena` inside `globals()`,
   which runs before `g` exists.")

(defvar *documents-expr* "g.documents"
  "The Rust expression for fn:document's per-transformation pool beside
   *ARENA-EXPR*: `g.documents` in a template, and inside `globals()` the
   local `documents` the struct is then built from — a global may call
   fn:document, and `g` does not exist yet there.")

(defun stylesheet-document-expr ()
  "fn:document('') / fn:doc(''): the principal stylesheet module, read
   from *STYLESHEET-PATH* through fn:document's pool and stripped as every
   source tree is (§4.3) — the engine retrieves it through the same
   %DOCUMENT-RETRIEVE. A door when no caller named the file."
  (if *stylesheet-path*
      (format nil "rt::document(~a, &~a, &rt::string(~a), ~a, |d| strip_source(d, ~a))?"
              *arena-expr* *documents-expr*
              (path-literal *stylesheet-path*)
              (path-literal (or *stylesheet-base* *default-pathname-defaults*))
              *arena-expr*)
      (door "fn:document('') — the stylesheet module itself")))

(defparameter *date-component-functions*
  '(("year-from-date" "Date" "Year") ("month-from-date" "Date" "Month") ("day-from-date" "Date" "Day")
    ("year-from-dateTime" "DateTime" "Year") ("month-from-dateTime" "DateTime" "Month")
    ("day-from-dateTime" "DateTime" "Day") ("hours-from-dateTime" "DateTime" "Hours")
    ("minutes-from-dateTime" "DateTime" "Minutes") ("seconds-from-dateTime" "DateTime" "Seconds")
    ("hours-from-time" "Time" "Hours") ("minutes-from-time" "Time" "Minutes")
    ("seconds-from-time" "Time" "Seconds"))
  "The component-extraction functions (F&O 3.1 §9.5) the kernel answers
   through rt::fn_date_component: name, the type it takes (rt::DateKind),
   the component (rt::DateField). Those answering a duration
   (timezone-from-*) wait for the kernel's durations.")

(defun temporal-call-p (ir)
  "Is IR, statically, a call answering a date, time or duration — an xs:
   constructor of one of those types, or the clock and fn:dateTime? The
   kernel's rt::arith knows numbers only (a date operand is its XPTY0004,
   where the engine answers a duration: date-090), so such arithmetic is a
   door until the kernel has durations (step 46b). An operand whose date
   type is only dynamic — a variable — is the ratchet's to catch."
  (and (consp ir) (eq (car ir) :call)
       (let ((name (second ir)))
         (or (and (stringp name)
                  (member name '("current-date" "current-time" "current-dateTime" "dateTime") :test #'string=))
             (and (consp name) (eq (car name) :qfunc) (equal (second name) "xs")
                  (member (third name) '("date" "time" "dateTime" "dateTimeStamp" "duration"
                                         "dayTimeDuration" "yearMonthDuration")
                          :test #'string=))))))

(defun static-fn-answer (fn args)
  "The Rust value of the engine's own FN applied to literal ARGS at PRINT
   time, with the expression's in-scope namespaces as the static context —
   system-property, element-available, type-available and
   function-available ask only static facts, so the compiled stylesheet
   carries the engine's exact answer. An error becomes the engine's code,
   raised when the call is evaluated (rt::dynamic_error), as the engine
   raises it then."
  (let ((cl-xml-vocabularies/dom:*static-namespace-bindings* *in-scope-namespaces*))
    (handler-case
        (let ((v (apply fn args)))
          (cond ((eq v :true) "rt::boolean(true)")
                ((eq v :false) "rt::boolean(false)")
                ((stringp v) (format nil "rt::string(~a)" (rs v)))
                (t (door "a static function answer of an unexpected kind" v))))
      (error (c)
        (let* ((m (princ-to-string c))
               (code (or (cl-ppcre:scan-to-strings "[A-Z]{4}[0-9]{4}" m) "FOER0000")))
          (format nil "rt::dynamic_error(~s, ~a)?" code (rs m)))))))

(defvar *in-inline-fn* nil
  "True while an inline function's body is printed (its `call_function'
   arm), where the focus is absent and fn:current is a door.")

(defvar *source-expr* "g.source"
  "The Rust expression for the source document (an `Option<&'d Document>`)
   beside *ARENA-EXPR*: a constructed sequence finds the EXISTING nodes an
   xsl:sequence kept among the arena's trees and this one
   (`Builder::finish_items`).")

(defvar *in-globals* nil
  "True while `globals()` is printed: there is no `g` yet, so an
   instruction that needs it — xsl:apply-templates, xsl:call-template —
   is refused inside a global's body rather than printed against a name
   that does not exist.")

(defvar *user-functions* nil
  "The stylesheet's xsl:function declarations as (URI LOCAL ARITY INDEX
   FUNCTION): a namespaced call finds its callee here by expanded name and
   arity, and each prints as `fI`.")

(defvar *decimal-formats* nil
  "The stylesheet's decimal formats while EMIT-LIB prints it: the
   compiled registry, keyed by EXPANDED name (FN::DECIMAL-FORMAT-KEY) and
   NIL for the unnamed one. fn:format-number resolves its format against
   it at PRINT time — a literal name, as a literal picture is analysed then
   too — and prints the run-time properties the kernel reads.")

(defvar *accumulators* nil
  "The stylesheet's xsl:accumulator declarations as (URI LOCAL ID DECL),
   sorted by expanded name — the engine's table is a hash, and its order
   must not reach the crate. Each prints as aID_value (EMIT-ACCUMULATORS).")

(defun call-expr (name args)
  ;; A `?' among the arguments makes the call a PARTIAL APPLICATION — a
  ;; function item, not a call (XPath 3.1 §3.1.5.1).
  (when (member '(:placeholder) args :test #'equal)
    (return-from call-expr (partial-application-expr name args)))
  (let ((n (cond
             ((stringp name) name)
             ;; `(:qfunc PREFIX LOCAL)`: the prefix resolves through the
             ;; expression's own stamp. fn: is the builtin under its own
             ;; name, xs: is a CONSTRUCTOR (a cast), and any other
             ;; namespace is an xsl:function in this stylesheet.
             ((and (consp name) (eq (car name) :qfunc))
              (let* ((prefix (second name))
                     (local (third name))
                     (uri (or (cdr (assoc prefix *in-scope-namespaces* :test #'equal))
                              (and (equal prefix "fn") "http://www.w3.org/2005/xpath-functions")
                              (and (equal prefix "xs") "http://www.w3.org/2001/XMLSchema"))))
                (cond
                  ((null uri) (return-from call-expr (door "a function call with an unbound prefix" name)))
                  ((equal uri "http://www.w3.org/2005/xpath-functions") local)
                  ((equal uri "http://www.w3.org/2001/XMLSchema")
                   (return-from call-expr (constructor-expr local args)))
                  (t
                   (let ((row (find-if (lambda (r) (and (equal (first r) uri)
                                                        (equal (second r) local)
                                                        (= (third r) (length args))))
                                       *user-functions*)))
                     (unless row
                       (return-from call-expr
                         ;; One the ENGINE knows (an extension it implements)
                         ;; keeps its door; one it does not is the engine's
                         ;; XPST0017, raised where the call is evaluated — the
                         ;; stylesheet compiled, so the call is guarded (by
                         ;; function-available or an unreached branch) and the
                         ;; engine raises nothing unless it runs (step 46).
                         ;; A name in an IMPORTED schema's target namespace
                         ;; is a constructor for its user-defined type (XPath
                         ;; 3.1 §3.1.5.4), which the engine's context-free
                         ;; function-available cannot see: its own door, or
                         ;; the XPST0017 arm raises where the engine casts
                         ;; (higher-order-functions-007, import-schema-065)
                         (cond
                           ((member uri *imported-schema-uris* :test #'equal)
                            (door (format nil "a constructor for the imported schema type Q{~a}~a" uri local)
                                  name))
                           ((eq (funcall (find-symbol "function-available" "com.afluentlife.fn")
                                         (format nil "Q{~a}~a" uri local) (length args))
                                :true)
                            (door (format nil "a call to Q{~a}~a#~d, which this stylesheet does not declare"
                                          uri local (length args))
                                  name))
                           ;; resolution fails before any argument runs
                           (t (format nil "rt::dynamic_error(\"XPST0017\", ~a)?"
                                      (rs (format nil "no function Q{~a}~a#~d in the static context"
                                                  uri local (length args))))))))
                     ;; A user function takes `g`, and a GLOBAL's value is
                     ;; computed before `g` exists — the same door
                     ;; apply-templates and call-template already have there.
                     (when *in-globals*
                       (return-from call-expr
                         (door "a call to an xsl:function in a global's body" name)))
                     (return-from call-expr
                       (format nil "f~d(g~{, ~a~})?" (fourth row) (mapcar #'expr args))))))))
             (t (return-from call-expr (door "a function call" name))))))
    (flet ((arity (k) (unless (= (length args) k) (door (format nil "~a with ~d arguments" n (length args)))))
           ;; Every argument these functions declare as a SINGLE item —
           ;; string's item()?, name's and base-uri's node()?, string-length's xs:string?,
           ;; concat's xs:anyAtomicType?, and the node-accessor family's
           ;; node()? (string-003's namespace-uri) — takes V[1] under 1.0
           ;; compatibility (§3.1.5.2); count, sum and not take sequences.
           ;; So do the date functions' xs:date? / xs:time? / xs:dateTime?
           ;; (xpath-compat-0102: dateTime($dates, $times)).
           (arg (i) (if (and *compat* (or (member n '("string" "name" "string-length" "concat" "base-uri"
                                                      "namespace-uri" "node-name" "root" "has-children"
                                                      "nilled" "path" "generate-id" "dateTime")
                                                  :test #'string=)
                                          (assoc n *date-component-functions* :test #'string=)))
                        (format nil "rt::first(~a)" (expr (nth i args)))
                        (expr (nth i args)))))
      (cond
        ((string= n "count") (arity 1) (format nil "rt::fn_count(&~a)" (arg 0)))
        ((string= n "sum") (arity 1) (format nil "rt::fn_sum(&~a)?" (arg 0)))
        ((string= n "not") (arity 1) (format nil "rt::fn_not(&~a)?" (arg 0)))
        ((string= n "string-length")
         (if (null args) "rt::fn_string_length(&focus.context()?)?"
             (progn (arity 1) (format nil "rt::fn_string_length(&~a)?" (arg 0)))))
        ((string= n "string")
         (if (null args) "rt::fn_string(&focus.context()?)?"
             (progn (arity 1) (format nil "rt::fn_string(&~a)?" (arg 0)))))
        ((string= n "name")
         (if (null args) "rt::fn_name(&focus.context()?)?"
             (progn (arity 1) (format nil "rt::fn_name(&~a)?" (arg 0)))))
        ((string= n "local-name")
         (if (null args) "rt::fn_local_name(&focus.context()?)?"
             (progn (arity 1) (format nil "rt::fn_local_name(&~a)?" (arg 0)))))
        ;; The current group and its key, printed as the enclosing
        ;; for-each-group body's locals (*GROUP-SCOPE*); anywhere else — a
        ;; called template or function, a key or sort expression, a
        ;; pattern — refused by name rather than guessed at (XTDE1061 /
        ;; XTDE1071 are the spec's answers where the group is absent).
        ((string= n "current-group")
         (arity 0)
         (if *group-scope* "current_group.clone()"
             (door "fn:current-group outside its xsl:for-each-group body")))
        ((string= n "current-grouping-key")
         (arity 0)
         (cond ((eq *group-scope* :keyed) "current_grouping_key.clone()")
               (*group-scope* (door "fn:current-grouping-key under group-starting-with / group-ending-with"))
               (t (door "fn:current-grouping-key outside its xsl:for-each-group body"))))
        ((string= n "position") (arity 0) "rt::fn_position(&focus)?")
        ((string= n "last") (arity 0) "rt::fn_last(&focus)?")
        ((string= n "true") (arity 0) "rt::boolean(true)")
        ((string= n "false") (arity 0) "rt::boolean(false)")
        ((string= n "concat")
         (format nil "rt::fn_concat(&[~{~a~^, ~}])?"
                 (loop for i below (length args) collect (arg i))))
        ((string= n "key") (key-call-expr args))
        ;; the QName functions (F&O 3.1 §10.1–10.2) — reached by
        ;; xsl:catch's $err:code and fn:error's own $code
        ((string= n "QName")
         (arity 2)
         (format nil "rt::fn_qname(&~a, &~a)?" (arg 0) (arg 1)))
        ((member n '("namespace-uri-from-QName" "prefix-from-QName") :test #'string=)
         (arity 1)
         (format nil "rt::fn_~a(&~a)?"
                 (if (string= n "prefix-from-QName") "prefix_from_qname" "namespace_uri_from_qname")
                 (arg 0)))
        ;; fn:error (F&O 3.1 §3.1.1): always an error, its code the
        ;; xs:QName $code (FOER0000 when absent or empty), its message
        ;; $description. A $value rides on no kernel error — the one
        ;; place it is read, $err:value, is a door — so a third argument
        ;; is a door too rather than a value silently dropped.
        ((string= n "error")
         (unless (<= (length args) 2)
           (door (format nil "fn:error with ~d arguments" (length args))))
         (format nil "rt::fn_error(~a, ~a)?"
                 (if args (format nil "Some(&~a)" (arg 0)) "None")
                 (if (second args) (format nil "Some(&~a)" (arg 1)) "None")))
        ;; fn:format-number with a LITERAL picture, under the decimal format
        ;; a LITERAL name (or none) selects — both resolved at print time,
        ;; as the engine resolves them at run time: the name is an EQName
        ;; (FN::DECIMAL-FORMAT-NAME-KEY, its prefix in the expression's
        ;; namespaces) looked up by expanded name in the stylesheet's
        ;; formats, the unnamed one when absent or `()'. An unknown or
        ;; malformed name is the engine's FODF1280, raised when the call is
        ;; evaluated. The picture compiles away under that format
        ;; (SUB-PICTURE-EXPR); under XPath 1.0 compatibility the value is
        ;; fn:number of its first item (engine = SaxonJ-HE 13.0).
        ((string= n "format-number")
         (unless (<= 2 (length args) 3)
           (return-from call-expr (door (format nil "fn:format-number with ~d arguments" (length args)))))
         (let ((picture (second args))
               (name (third args))
               (unnamed (or (and *decimal-formats* (gethash nil *decimal-formats*))
                            cl-xml-vocabularies/fn::*default-decimal-format*)))
           (unless (and (consp picture) (eq (car picture) :literal) (stringp (second picture)))
             (return-from call-expr (door "fn:format-number with a computed picture" picture)))
           (let ((df (cond
                       ((or (null name) (equal name '(:sequence))) unnamed)
                       ((and (consp name) (eq (car name) :literal) (stringp (second name)))
                        (multiple-value-bind (key reason)
                            (cl-xml-vocabularies/fn::decimal-format-name-key
                             (second name)
                             (lambda (prefix) (cdr (assoc prefix *in-scope-namespaces* :test #'equal))))
                          (cond
                            (reason
                             (return-from call-expr
                               (format nil "rt::dynamic_error(\"FODF1280\", ~a)?"
                                       (rs (format nil "fn:format-number: decimal-format name ~a" reason)))))
                            ((null key) unnamed)
                            ((and *decimal-formats* (gethash key *decimal-formats*)))
                            (t
                             (return-from call-expr
                               (format nil "rt::dynamic_error(\"FODF1280\", ~a)?"
                                       (rs (format nil "fn:format-number: no decimal-format named ~s in scope"
                                                   (second name)))))))))
                       (t (return-from call-expr
                            (door "fn:format-number with a computed decimal-format name" name))))))
             (destructuring-bind (pos &optional neg)
                 (cl-xml-vocabularies/fn::split-picture-on-pattern-separator (second picture) df)
               (format nil "rt::format_number(&~a, &~a, ~a, &~a)?"
                       (if *compat*
                           (format nil "rt::compat_number(&~a)?" (expr (first args)))
                           (expr (first args)))
                       (sub-picture-expr pos df)
                       (if neg (format nil "Some(&~a)" (sub-picture-expr neg df)) "None")
                       (decimal-format-rust df))))))
        ;; The codepoint collation only: a default collation arrives as a
        ;; (:default-collation …) stamp EXPR refuses, and a third argument
        ;; is accepted when it is that URI written as a literal.
        ;; fn:document (XSLT 3.0 §20.1). The URIs are resolved against the
        ;; STYLESHEET's base URI, known at print time, and each document is
        ;; stripped exactly as the principal source is (§4.3). document('')
        ;; is the containing stylesheet module, which this crate does not
        ;; carry: a door. A second argument (a base node) is a door too.
        ((string= n "document")
         (unless (= (length args) 1)
           (return-from call-expr (door "fn:document with a base-node argument")))
         ;; document('') is the principal stylesheet module (the engine's
         ;; STYLESHEET-SOURCE-DOCUMENT), retrieved and stripped as any
         ;; document is — its FILE, which the caller names (step 46)
         (when (equal (first args) '(:literal ""))
           (return-from call-expr (stylesheet-document-expr)))
         ;; A fragment identifier selects INSIDE the document (the
         ;; engine's shorthand pointer through fn:id); the kernel has no
         ;; fragments, and read the `#' as part of the file name
         ;; (document-1503, reached once the axes opened).
         (let ((a (first args)))
           (when (and (consp a) (eq (car a) :literal) (stringp (second a)) (find #\# (second a)))
             (return-from call-expr (door "fn:document with a fragment identifier" a))))
         (format nil "rt::document(~a, &~a, &~a, ~a, |d| strip_source(d, ~a))?"
                 *arena-expr* *documents-expr*
                 (arg 0)
                 (path-literal (or *stylesheet-base* *default-pathname-defaults*))
                 *arena-expr*))
        ;; The five that take a collation (F&O 3.1 §5.5): the codepoint
        ;; one only. Each converts its own arguments in the kernel —
        ;; STRING-ARG, with XPath 1.0 compatibility's V[1] and fn:string.
        ((member n '("contains" "starts-with" "ends-with" "substring-before" "substring-after")
                 :test #'string=)
         (unless (<= 2 (length args) 3)
           (door (format nil "fn:~a with ~d arguments" n (length args))))
         (when (and (third args)
                    (not (equal (third args)
                                '(:literal "http://www.w3.org/2005/xpath-functions/collation/codepoint"))))
           (door (format nil "fn:~a with a collation" n) (third args)))
         (format nil "rt::fn_~a(&~a, &~a, ~:[false~;true~])?"
                 (substitute #\_ #\- n) (arg 0) (arg 1) *compat*))
        ;; fn:substring's $start and $length are xs:double (§5.4.3), which
        ;; the kernel converts — fn:number of the first item under 1.0
        ;; compatibility.
        ((string= n "substring")
         (unless (<= 2 (length args) 3)
           (door (format nil "fn:substring with ~d arguments" (length args))))
         (format nil "rt::fn_substring(&~a, &~a, ~:[None~;~:*Some(&~a)~], ~:[false~;true~])?"
                 (arg 0) (arg 1) (and (third args) (arg 2)) *compat*))
        ((string= n "translate")
         (arity 3)
         (format nil "rt::fn_translate(&~a, &~a, &~a, ~:[false~;true~])?" (arg 0) (arg 1) (arg 2) *compat*))
        ;; With no argument, fn:string of the context item (§5.4.5) —
        ;; XPDY0002 where it is absent, as fn:string() raises it.
        ((string= n "normalize-space")
         (if (null args)
             (format nil "rt::fn_normalize_space(&rt::fn_string(&focus.context()?)?, ~:[false~;true~])?" *compat*)
             (progn (arity 1)
                    (format nil "rt::fn_normalize_space(&~a, ~:[false~;true~])?" (arg 0) *compat*))))
        ((member n '("upper-case" "lower-case") :test #'string=)
         (arity 1)
         (format nil "rt::fn_~a(&~a, ~:[false~;true~])?" (substitute #\_ #\- n) (arg 0) *compat*))
        ;; fn:data and fn:number with no argument take the context item
        ;; (F&O 3.1 §2.4, §4.5.1) — XPDY0002 where it is absent.
        ((string= n "data")
         (if (null args) "rt::fn_data(&focus.context()?)?"
             (progn (arity 1) (format nil "rt::fn_data(&~a)?" (arg 0)))))
        ((string= n "number")
         (if (null args)
             (format nil "rt::fn_number(&focus.context()?, ~:[false~;true~])?" *compat*)
             (progn (arity 1)
                    (format nil "rt::fn_number(&~a, ~:[false~;true~])?" (arg 0) *compat*))))
        ((string= n "string-join")
         (unless (<= 1 (length args) 2)
           (door (format nil "fn:string-join with ~d arguments" (length args))))
         (format nil "rt::fn_string_join(&~a, ~:[None~;~:*Some(&~a)~], ~:[false~;true~])?"
                 (arg 0) (and (second args) (arg 1)) *compat*))
        ;; The regex family (F&O 3.1 §5.6), over the kernel's translator
        ;; and fancy-regex (xdm/src/regex.rs). A literal pattern naming a
        ;; Unicode BLOCK is refused here: the kernel has no block table.
        ((member n '("matches" "replace" "tokenize") :test #'string=)
         (let ((pattern (second args)))
           (when (and (consp pattern) (eq (car pattern) :literal)
                      (regex-names-block-p (second pattern)))
             (door "a regex naming a Unicode block" pattern)))
         (cond
           ((string= n "matches")
            (unless (<= 2 (length args) 3)
              (door (format nil "fn:matches with ~d arguments" (length args))))
            (format nil "rt::fn_matches(&~a, &~a, ~:[None~;~:*Some(&~a)~], ~:[false~;true~])?"
                    (arg 0) (arg 1) (and (third args) (arg 2)) *compat*))
           ((string= n "replace")
            (unless (<= 3 (length args) 4)
              (door (format nil "fn:replace with ~d arguments" (length args))))
            (format nil "rt::fn_replace(&~a, &~a, &~a, ~:[None~;~:*Some(&~a)~], ~:[false~;true~])?"
                    (arg 0) (arg 1) (arg 2) (and (fourth args) (arg 3)) *compat*))
           (t
            (unless (<= 1 (length args) 3)
              (door (format nil "fn:tokenize with ~d arguments" (length args))))
            (format nil "rt::fn_tokenize(&~a, ~:[None~;~:*Some(&~a)~], ~:[None~;~:*Some(&~a)~], ~:[false~;true~])?"
                    (arg 0) (and (second args) (arg 1)) (and (third args) (arg 2)) *compat*))))
        ;; fn:regex-group reads the CURRENT CAPTURED SUBSTRINGS, a context
        ;; variable of dynamic scope (XSLT 3.0 §17.2) the kernel keeps: set
        ;; by xsl:matching-substring, cleared by xsl:non-matching-substring
        ;; and a stylesheet function's entry — and empty in a pattern,
        ;; which is printed as that answer.
        ((string= n "regex-group")
         (arity 1)
         (if *in-pattern*
             (format nil "{ let _ = ~a; rt::string(\"\") }" (arg 0))
             (format nil "rt::fn_regex_group(&~a)?" (arg 0))))
        ;; fn:round (F&O 3.1 §4.4.4), the type kept, a double rounded at its
        ;; exact value; under XPath 1.0 compatibility the argument is
        ;; fn:number of its first item, as for format-number.
        ((string= n "round")
         (unless (<= 1 (length args) 2)
           (door (format nil "fn:round with ~d arguments" (length args))))
         (format nil "rt::fn_round(&~a, ~:[None~;~:*Some(&~a)~])?"
                 (if *compat* (format nil "rt::compat_number(&~a)?" (expr (first args))) (expr (first args)))
                 (and (second args) (expr (second args)))))
        ;; fn:base-uri (F&O 3.1 §2.5): the node's document's base URI with
        ;; its ancestors' xml:base applied; with no argument, the context
        ;; item's — XPDY0002 where it is absent.
        ((string= n "base-uri")
         (if (null args) "rt::fn_base_uri(&focus.context()?)?"
             (progn (arity 1) (format nil "rt::fn_base_uri(&~a)?" (arg 0)))))
        ;; ---- step 39: the small functions (rt/small.rs) ----
        ;; fn:current (XSLT 3.0 §20.4.1): the instruction's own focus, which
        ;; an XPath closure rebinds — hence *CURRENT-VAR*. In a PATTERN the
        ;; current item is the item being MATCHED, which a predicate on an
        ;; earlier step cannot see through its own focus: a door.
        ((string= n "current")
         (arity 0)
         (cond (*in-pattern* (door "fn:current in a pattern"))
               (*in-inline-fn* (door "fn:current in an inline function"))
               (*current-var* (format nil "~a.current()?" *current-var*))
               (t "focus.current()?")))
        ;; the node-accessor family with the context item as default
        ((member n '("namespace-uri" "node-name" "root" "has-children" "nilled" "path" "generate-id")
                 :test #'string=)
         (unless (<= (length args) 1) (door (format nil "fn:~a with ~d arguments" n (length args))))
         (format nil "rt::fn_~a(&~a)?" (substitute #\_ #\- n)
                 (if args (arg 0) "focus.context()?")))
        ;; numeric, type kept; under 1.0 compatibility the argument is
        ;; fn:number of its first item
        ((member n '("floor" "ceiling" "abs") :test #'string=)
         (arity 1)
         (format nil "rt::fn_~a(&~a)?" n
                 (if *compat* (format nil "rt::compat_number(&~a)?" (expr (first args))) (expr (first args)))))
        ((string= n "round-half-to-even")
         (unless (<= 1 (length args) 2) (door (format nil "fn:round-half-to-even with ~d arguments" (length args))))
         (format nil "rt::fn_round_half_to_even(&~a, ~:[None~;~:*Some(&~a)~])?"
                 (if *compat* (format nil "rt::compat_number(&~a)?" (expr (first args))) (expr (first args)))
                 (and (second args) (expr (second args)))))
        ((member n '("empty" "exists") :test #'string=)
         (arity 1)
         (format nil "rt::fn_~a(&~a)" n (expr (first args))))
        ((string= n "boolean") (arity 1) (format nil "rt::fn_boolean(&~a)?" (expr (first args))))
        ((member n '("reverse" "head" "tail") :test #'string=)
         (arity 1)
         (format nil "rt::fn_~a(&~a)" n (expr (first args))))
        ((member n '("local-name-from-QName" "codepoints-to-string" "string-to-codepoints"
                     "distinct-values" "min" "max" "avg" "outermost" "innermost")
                 :test #'string=)
         (arity 1)
         (format nil "rt::fn_~a(&~a)?" (substitute #\_ #\- (string-downcase n)) (expr (first args))))
        ((string= n "remove")
         (arity 2)
         (format nil "rt::fn_remove(&~a, &~a)?" (expr (first args)) (expr (second args))))
        ((string= n "insert-before")
         (arity 3)
         (format nil "rt::fn_insert_before(&~a, &~a, &~a)?" (expr (first args)) (expr (second args)) (expr (third args))))
        ((string= n "index-of")
         (unless (= (length args) 2) (door (format nil "fn:index-of with ~d arguments" (length args))))
         (format nil "rt::fn_index_of(&~a, &~a)?" (expr (first args)) (expr (second args))))
        ((string= n "subsequence")
         (unless (<= 2 (length args) 3) (door (format nil "fn:subsequence with ~d arguments" (length args))))
         (format nil "rt::fn_subsequence(&~a, &~a, ~:[None~;~:*Some(&~a)~], ~:[false~;true~])?"
                 (expr (first args)) (expr (second args)) (and (third args) (expr (third args))) *compat*))
        ((member n '("compare" "codepoint-equal") :test #'string=)
         (unless (= (length args) 2) (door (format nil "fn:~a with a collation" n)))
         (format nil "rt::fn_~a(&~a, &~a)?" (substitute #\_ #\- n) (arg 0) (arg 1)))
        ;; fn:normalize-unicode: NFC (the default) and "" are the kernel's
        ;; forms; a literal other form is a door, an unknown one FOCH0003
        ((string= n "normalize-unicode")
         (unless (<= 1 (length args) 2) (door (format nil "fn:normalize-unicode with ~d arguments" (length args))))
         (let ((form (second args)))
           (cond ((null form) (format nil "rt::fn_normalize_unicode(&~a, \"NFC\")?" (arg 0)))
                 ((and (consp form) (eq (car form) :literal) (stringp (second form))
                       (member (string-upcase (string-trim " " (second form))) '("NFC" "")
                               :test #'string=))
                  (format nil "rt::fn_normalize_unicode(&~a, ~a)?" (arg 0) (rs (second form))))
                 ((and (consp form) (eq (car form) :literal) (stringp (second form))
                       (member (string-upcase (string-trim " " (second form))) '("NFD" "NFKC" "NFKD" "FULLY-NORMALIZED")
                               :test #'string=))
                  (door (format nil "fn:normalize-unicode to ~a" (second form))))
                 ((and (consp form) (eq (car form) :literal) (stringp (second form)))
                  (format nil "rt::fn_normalize_unicode(&~a, ~a)?" (arg 0) (rs (second form))))
                 (t (door "fn:normalize-unicode with a computed form" form)))))
        ;; fn:copy-of (XSLT 3.0 §18.3): deep copies, parentless, into a
        ;; SEQUENCE builder; atomic values pass unchanged
        ((string= n "copy-of")
         (unless (<= (length args) 1) (door (format nil "fn:copy-of with ~d arguments" (length args))))
         (format nil "{ let mut tree = Builder::new(); tree.set_sequence_mode(true); tree.set_temporary(true); rt::copy_of(&mut tree, &~a); tree.finish_items(~a, ~a)? }"
                 (if args (expr (first args)) "focus.context()?")
                 *arena-expr* *source-expr*))
        ;; fn:doc / fn:doc-available (F&O 3.1 §14.6.1/§14.6.2): a string
        ;; URI resolved against the static base, through fn:document's
        ;; retrieval and pool — the same URI is the same document
        ((member n '("doc" "doc-available") :test #'string=)
         (arity 1)
         ;; doc('') resolves to the static base URI itself — the
         ;; stylesheet module (document-0302/1001/1002), which this crate
         ;; does not carry: fn:document('')'s door, by the same name
         (when (equal (first args) '(:literal ""))
           (return-from call-expr
             (if (string= n "doc")
                 (stylesheet-document-expr)
                 (if *stylesheet-path* "rt::boolean(true)" (stylesheet-document-expr)))))
         ;; A COMPUTED "" is the static base too — the module's file, which
         ;; the kernel's directory BASE cannot name (use-when-0406)
         (let ((call (format nil "rt::document(~a, &~a, &~a, ~a, |d| strip_source(d, ~a))"
                             *arena-expr* *documents-expr*
                             (if *stylesheet-path*
                                 (format nil "rt::empty_href_to(&rt::fn_data(&~a)?, ~a)?"
                                         (arg 0) (path-literal *stylesheet-path*))
                                 (format nil "rt::fn_data(&~a)?" (arg 0)))
                             (path-literal (or *stylesheet-base* *default-pathname-defaults*))
                             *arena-expr*)))
           (if (string= n "doc")
               (format nil "~a?" call)
               (format nil "rt::boolean(~a.is_ok())" call))))
        ;; The static functions: answered at PRINT time by the engine's own
        ;; functions, for a literal argument (STATIC-FN-ANSWER)
        ((member n '("system-property" "element-available" "type-available") :test #'string=)
         (arity 1)
         (let ((a (first args)))
           (unless (and (consp a) (eq (car a) :literal) (stringp (second a)))
             (return-from call-expr (door (format nil "fn:~a with a computed name" n) a)))
           (static-fn-answer (find-symbol (string n) "com.afluentlife.fn") (list (second a)))))
        ;; fn:function-available: a stylesheet function by name AND arity
        ;; from this stylesheet's own table; anything else the engine's
        ;; library answers, at print time
        ((string= n "function-available")
         (unless (<= 1 (length args) 2) (door (format nil "fn:function-available with ~d arguments" (length args))))
         (let ((a (first args)) (ar (second args)))
           (unless (and (consp a) (eq (car a) :literal) (stringp (second a)))
             (return-from call-expr (door "fn:function-available with a computed name" a)))
           (when (and ar (not (and (consp ar) (eq (car ar) :number) (integerp (second ar)))))
             (return-from call-expr (door "fn:function-available with a computed arity" ar)))
           (let* ((name (string-trim " " (second a)))
                  (arity (and ar (second ar)))
                  (colon (position #\: name))
                  (uri (cond ((and (> (length name) 1) (string= "Q{" name :end2 2))
                              (subseq name 2 (position #\} name)))
                             (colon (cdr (assoc (subseq name 0 colon) *in-scope-namespaces* :test #'equal)))))
                  (local (cond ((and uri (string= "Q{" name :end2 (min 2 (length name))))
                                (subseq name (1+ (position #\} name))))
                               (colon (subseq name (1+ colon)))
                               (t name)))
                  (rows (and uri (remove-if-not (lambda (r) (and (equal (first r) uri) (equal (second r) local)))
                                                *user-functions*))))
             (if rows
                 (format nil "rt::boolean(~:[false~;true~])"
                         (or (null arity) (find arity rows :key #'third)))
                 (static-fn-answer (find-symbol "function-available" "com.afluentlife.fn")
                                   (if arity (list name arity) (list name)))))))
        ;; ---- step 46a: the current instant and the date components (F&O
        ;; 3.1 §15.4, §9.5) — rt/dates.rs; the instant is the kernel's,
        ;; pinned per transformation, UTC as the engine's implicit timezone
        ((member n '("current-dateTime" "current-date" "current-time") :test #'string=)
         (arity 0)
         (format nil "rt::fn_~a()" (cond ((string= n "current-dateTime") "current_datetime")
                                          ((string= n "current-date") "current_date")
                                          (t "current_time"))))
        ((assoc n *date-component-functions* :test #'string=)
         (arity 1)
         (destructuring-bind (kind field)
             (cdr (assoc n *date-component-functions* :test #'string=))
           (format nil "rt::fn_date_component(&~a, rt::DateKind::~a, rt::DateField::~a, \"fn:~a\")?"
                   (arg 0) kind field n)))
        ((string= n "dateTime")
         (arity 2)
         (format nil "rt::fn_datetime(&~a, &~a)?" (arg 0) (arg 1)))
        ;; ---- step 45: fn:accumulator-before / -after (XSLT 3.0 §18.2.6),
        ;; the name a LITERAL resolved here — `Q{uri}local', `prefix:local'
        ;; through the expression's namespaces, or a bare no-namespace
        ;; local — to the accumulator's aI_value; one no declaration names
        ;; is XTDE3340 when the call is evaluated, as the engine raises it
        ((member n '("accumulator-before" "accumulator-after") :test #'string=)
         (arity 1)
         (when *in-pattern* (return-from call-expr (door (format nil "fn:~a in a pattern" n))))
         (when *in-globals* (return-from call-expr (door (format nil "fn:~a in a global's body" n))))
         (let ((a (first args)))
           (unless (and (consp a) (eq (car a) :literal) (stringp (second a)))
             (return-from call-expr (door (format nil "fn:~a with a computed name" n) a)))
           (let* ((name (string-trim '(#\Space #\Tab #\Newline) (second a)))
                  (colon (position #\: name))
                  (uri (cond ((and (> (length name) 1) (string= "Q{" name :end2 2))
                              (subseq name 2 (position #\} name)))
                             (colon (cdr (assoc (subseq name 0 colon) *in-scope-namespaces* :test #'equal)))
                             (t "")))
                  (local (cond ((and (> (length name) 1) (string= "Q{" name :end2 2))
                                (subseq name (1+ (position #\} name))))
                               (colon (subseq name (1+ colon)))
                               (t name)))
                  (row (and uri (find-if (lambda (r) (and (equal (first r) uri) (equal (second r) local)))
                                         *accumulators*))))
             (if row
                 (format nil "a~d_value(g, &focus, rt::AccPhase::~a, \"fn:~a\")?"
                         (third row) (if (string= n "accumulator-before") "Start" "End") n)
                 (format nil "rt::dynamic_error(\"XTDE3340\", ~a)?"
                         (rs (format nil "fn:~a: no accumulator named ~s is declared" n name)))))))
        ;; ---- step 44: the higher-order functions (F&O 3.1 §16.2), printed
        ;; as loops over the stylesheet's `call_function'
        ((member n '("for-each" "filter" "fold-left" "fold-right" "for-each-pair") :test #'string=)
         (hof-call-expr n args))
        ((member n '("function-name" "function-arity") :test #'string=)
         (arity 1)
         (format nil "rt::~a(&~a)?" (substitute #\_ #\- n) (arg 0)))
        (t (door (format nil "fn:~a" n)))))))

(defvar *globals* nil
  "The stylesheet being printed's global variable and parameter NAME
   symbols, in evaluation order — the fields of the printed `Globals`.")

(defun expr (ir)
  "The Rust expression (a Seq<'d>) for XPath IR."
  (when (static-context-p ir)
    (return-from expr (in-static-context ir #'expr)))
  (progn
    (unless (consp ir)
      (return-from expr (door "an atom where IR was expected" ir)))
    (check-consumed :xpath ir)
    (let ((head (car ir)))
      (cond
        ((eq head :literal) (format nil "rt::string(~a)" (rs (second ir))))
        ((eq head :number)
         (let ((n (second ir)))
           ;; A decimal literal the parser BOXED (an xs:decimal struct — the
           ;; reader's answer for literals like `1.0' or `2.50', whose type
           ;; is xs:decimal even when the value is whole): its exact value,
           ;; printed as a decimal — never as an integer, which `1.0' is not.
           (when (cl-xml-vocabularies/xnum:xpath-decimal-p n)
             (let* ((v (rational (cl-xml-vocabularies/xnum:xpath-decimal-value n)))
                    (scale (cl-xml-vocabularies/typed-math::infer-decimal-scale v)))
               (return-from expr
                 (if (or (> scale 38) (>= (abs (* v (expt 10 scale))) (expt 10 38)))
                     (door "a decimal literal beyond 38 digits" n)
                     (format nil "rt::decimal(~di128, ~d)" (* v (expt 10 scale)) scale)))))
           (cond ((and (integerp n) (<= (- (expt 2 63)) n (1- (expt 2 63))))
                  (format nil "rt::integer(~d)" n))
                 ((integerp n) (door "an integer literal beyond 64 bits" n))
                 ((floatp n) (format nil "rt::double(~f)" n))
                 ;; A DECIMAL literal: the parser's exact rational (1.5 is
                 ;; 3/2), printed as unscaled × 10^-scale. Until 2026-09-19
                 ;; it printed as a DOUBLE, which nothing noticed while no
                 ;; arithmetic compiled: 0.1 + 0.2 would have been
                 ;; 0.30000000000000004.
                 ((rationalp n)
                  (let ((scale (cl-xml-vocabularies/typed-math::infer-decimal-scale n)))
                    (if (or (> scale 38) (>= (abs (* n (expt 10 scale))) (expt 10 38)))
                        (door "a decimal literal beyond 38 digits" n)
                        (format nil "rt::decimal(~di128, ~d)" (* n (expt 10 scale)) scale))))
                 (t (door "a numeric literal" ir)))))
        ;; Arithmetic (XPath 3.1 §3.5): the kernel's rt::arith / unary /
        ;; range, told whether XPath 1.0 compatibility is in force.
        ((and (assoc head '((:+ . "Add") (:- . "Sub") (:* . "Mul") (:div . "Div") (:idiv . "IDiv") (:mod . "Mod")))
              (or (temporal-call-p (second ir)) (temporal-call-p (third ir))))
         (door "arithmetic on a date, time or duration" ir))
        ((assoc head '((:+ . "Add") (:- . "Sub") (:* . "Mul") (:div . "Div") (:idiv . "IDiv") (:mod . "Mod")))
         (format nil "rt::arith(&~a, &~a, rt::Arith::~a, ~:[false~;true~])?"
                 (expr (second ir)) (expr (third ir))
                 (cdr (assoc head '((:+ . "Add") (:- . "Sub") (:* . "Mul") (:div . "Div") (:idiv . "IDiv") (:mod . "Mod"))))
                 *compat*))
        ((member head '(:neg :pos))
         (format nil "rt::unary(&~a, ~:[false~;true~], ~:[false~;true~])?" (expr (second ir)) (eq head :neg) *compat*))
        ((eq head :to)
         (format nil "rt::range(&~a, &~a, ~:[false~;true~])?" (expr (second ir)) (expr (third ir)) *compat*))
        ((eq head :variable)
         (let ((name (var-name (second ir))))
           ;; A pattern prints as a top-level function that binds only the
           ;; globals; xsl:number's count=/from= may name a LOCAL variable
           ;; of the instruction's scope (number-0403's $v3), which that
           ;; function cannot see.
           (when (and *in-pattern*
                      (not (member name *globals* :key #'var-name :test #'string=))
                      (not (member name *range-vars* :test #'string=)))
             (door "a pattern naming a local variable" (second ir)))
           (let ((err (assoc name *catch-door-vars* :test #'string=)))
             (when err
               (return-from expr (door (format nil "$err:~a in xsl:catch" (cdr err))))))
           (unless (or *in-pattern*
                       (member name *globals* :key #'var-name :test #'string=)
                       (member name *in-scope-vars* :test #'string=)
                       (member name *range-vars* :test #'string=))
             (door "a variable reference not in scope" (second ir)))
           (format nil "~a.clone()" name)))
        ;; `if (T) then A else B' (XPath 3.1 §3.13): T's effective boolean
        ;; value picks ONE branch, the other never evaluated — so a Rust
        ;; `if', not two computed values.
        ((eq head :if)
         (format nil "(if ~a { ~a } else { ~a })"
                 (test-expr (second ir)) (expr (third ir)) (expr (fourth ir))))
        ;; `for $x in E1, $y in E2 return R' (XPath 3.1 §3.9): the
        ;; bindings nest — $x is in scope in E2 — each variable bound to
        ;; ONE item of its sequence in turn, and the results of R
        ;; concatenated in that order. The focus does not change. A Rust
        ;; `for' loop per binding, and a block that yields the
        ;; accumulator, so the whole thing is still one expression.
        ((eq head :for)
         (for-expr (second ir) (third ir)))
        ;; (:rust CODE): a Seq the printer already holds as Rust — a
        ;; function item arm's argument (EMIT-FN-ITEM-ARM)
        ((eq head :rust) (second ir))
        ;; function items (XPath 3.1 §3.1.5–3.1.7): data plus an arm in
        ;; `call_function' (step 44)
        ((eq head :named-fn-ref) (named-fn-ref-expr (second ir) (third ir)))
        ((eq head :inline-fn) (inline-fn-ir-expr ir))
        ;; `let $x := E1, $y := E2 return R' (XPath 3.1 §3.12): each
        ;; variable bound to the WHOLE value of its expression, in scope
        ;; for the later bindings and R — nested Rust `let's in one block.
        ((eq head :let)
         (let-expr (second ir) (third ir)))
        ;; `A || B' (XPath 3.1 §3.6): fn:concat(A, B) — each operand
        ;; atomized to at most one item, the empty sequence as "".
        ((eq head :string-concat)
         (format nil "rt::fn_concat(&[~{~a~^, ~}])?" (mapcar #'expr (cdr ir))))
        ((eq head :context-item) "focus.context()?")
        ((eq head :path) (path-expr (cdr ir)))
        ((member head '(:child :attribute :self :descendant :parent :descendant-or-self
                        :ancestor :ancestor-or-self :following-sibling :preceding-sibling
                        :following :preceding))
         (step-expr "focus.context()?" ir))
        ((eq head :call) (call-expr (second ir) (cddr ir)))
        ;; A VALUE comparison is not a general one: an empty operand gives
        ;; the empty sequence, and untyped operands compare as strings
        ;; (boolean-071: `count($p1 eq $p3)' with $p3 empty is 0, not 1).
        ((and *compat* (member head '(:eq :ne :lt :le :gt :ge)))
         (door "a value comparison under XPath 1.0 compatibility" ir))
        ((member head '(:eq :ne :lt :le :gt :ge))
         (format nil "rt::value_compare(&~a, &~a, rt::Cmp::~a)?"
                 (expr (second ir)) (expr (third ir)) (cdr (assoc head *comparisons*))))
        ((assoc head *comparisons*)
         (format nil "rt::boolean(rt::general_compare~:[~;_bc~](&~a, &~a, rt::Cmp::~a, ~a)?)" *compat*
                 (expr (second ir)) (expr (third ir)) (cdr (assoc head *comparisons*)) (static-ns-ref)))
        ((member head '(:and :or)) (format nil "rt::boolean(~a)" (logical-test ir)))
        ;; A FILTER expression (XPath 3.1 §3.3.3: `E[p]`): the predicates
        ;; run over E's WHOLE sequence, in E's order — not per node, as a
        ;; step's do, and not re-sorted (`(//b, //a)[1]` is the b). The 3.1
        ;; postfix lookup and dynamic call are their own doors.
        ((eq head :filter)
         (with-current-capture
           (lambda ()
             (let ((value (expr (second ir))))
               (dolist (op (cddr ir) value)
                 (cond ((and (consp op) (eq (car op) :lookup-op))
                        (door "a `?` lookup postfix" op))
                       ;; `$f(A, B)' (XPath 3.1 §3.2.2): the base must be
                       ;; one function item of this arity (rt::callee), and
                       ;; the call goes through the stylesheet's dispatcher.
                       ;; A placeholder among the arguments would make a
                       ;; partial application of a DYNAMIC function: a door.
                       ((and (consp op) (eq (car op) :dynamic-call))
                        (fn-item-made)
                        (setf value
                              (if (member '(:placeholder) (cdr op) :test #'equal)
                                  ;; `$f(?, 1)': a partial application of a
                                  ;; DYNAMIC function — a new item capturing
                                  ;; the base (checked NOW: one function of
                                  ;; this arity) and the fixed arguments
                                  (let* ((args (cdr op))
                                         (pattern (mapcar (lambda (a) (if (equal a '(:placeholder)) :hole :fixed)) args))
                                         (id (fn-item-register (list :dynamic-partial pattern))))
                                    (format nil "{ let dp_base = ~a; rt::callee(&dp_base, ~d)?; rt::function_item(~d, ~d, None, vec![dp_base~{, ~a~}]) }"
                                            value (length args) id (count :hole pattern)
                                            (loop for a in args unless (equal a '(:placeholder)) collect (expr a))))
                                  (progn
                                    (fn-item-guard "a dynamic function call")
                                    (format nil "call_function(g, &*rt::callee(&~a, ~d)?, vec![~{~a~^, ~}])?"
                                            value (length (cdr op)) (mapcar #'expr (cdr op)))))))
                       (t (setf value (format nil "rt::filter(~a, |focus: &rt::Focus<'d>| -> XdmResult<rt::Seq<'d>> { Ok(~a) })?"
                                              value (expr op))))))))))
        ;; `E1 ! E2` (XPath 3.1 §3.3.3): E2 printed inside a closure over its
        ;; own focus, exactly as a predicate is, and the results
        ;; concatenated in E1's order (rt::simple_map) — items of any kind,
        ;; never re-sorted. `a ! b ! c` arrives left-nested and prints so.
        ((eq head :simple-map)
         (with-current-capture
           (lambda ()
             (format nil "rt::simple_map(~a, |focus: &rt::Focus<'d>| -> XdmResult<rt::Seq<'d>> { Ok(~a) })?"
                     (expr (second ir)) (expr (third ir))))))
        ;; `A | B` (XPath 3.1 §3.4.2): document order, no duplicates, XPTY0004
        ;; for an item that is not a node.
        ((eq head :instance-of) (instance-of-expr (expr (second ir)) (third ir)))
        ;; The node comparisons (XPath 3.1 §3.7.3): identity, and document
        ;; order either way.
        ((member head '(:is :precedes :follows))
         (format nil "rt::node_compare(&~a, &~a, rt::NodeCmp::~a)?"
                 (expr (second ir)) (expr (third ir))
                 (ecase head (:is "Is") (:precedes "Precedes") (:follows "Follows"))))
        ((eq head :union)
         (format nil "rt::union(&~a, &~a)?" (expr (second ir)) (expr (third ir))))
        ((eq head :sequence)
         (format nil "{ let mut s: rt::Seq<'d> = Vec::new(); ~{s.extend(~a); ~}s }" (mapcar #'expr (cdr ir))))
        (t (door (format nil "the ~(~s~) head" head) ir))))))

(defun for-expr (bindings return)
  "The Rust block for `for BINDINGS return RETURN': one loop per
   (:binding NAME EXPR), nested in source order so a later binding's
   expression sees the earlier variables, the innermost pushing RETURN's
   items onto one accumulator. Each variable is a one-item Seq, the
   shape every other variable in the printed code has, so a reference
   to it prints exactly as one to an xsl:variable does."
  (let* ((n (incf *for-counter*))
         (acc (format nil "for_acc_~d" n)))
    (labels ((nest (rows)
               (if (null rows)
                   (format nil "~a.extend(~a);" acc (expr return))
                   (destructuring-bind (tag sym range) (first rows)
                     (declare (ignore tag))
                     (let* ((name (var-name sym))
                            (item (format nil "for_item_~d_~a" n name))
                            ;; the range is evaluated with the EARLIER
                            ;; variables in scope, not this one
                            (range-code (expr range))
                            (*range-vars* (cons name *range-vars*)))
                       (format nil "for ~a in ~a.into_iter() { let ~a: rt::Seq<'d> = vec![~a]; ~a }"
                               item range-code name item (nest (rest rows))))))))
      (format nil "{ let mut ~a: rt::Seq<'d> = Vec::new(); ~a ~a }" acc (nest bindings) acc))))

(defun let-expr (bindings return)
  "The Rust block for `let BINDINGS return RETURN': one `let' per
   (:binding NAME EXPR) in source order, each expression printed with the
   EARLIER variables in scope, RETURN with all of them. A variable holds
   its expression's whole value as a Seq, the shape every other variable
   in the printed code has."
  (labels ((nest (rows)
             (if (null rows)
                 (expr return)
                 (destructuring-bind (tag sym value) (first rows)
                   (declare (ignore tag))
                   (let* ((name (var-name sym))
                          (value-code (expr value))
                          (*range-vars* (cons name *range-vars*)))
                     (format nil "{ let ~a: rt::Seq<'d> = ~a; ~a }"
                             name value-code (nest (rest rows))))))))
    (nest bindings)))

(defvar *fn-items* nil
  "While EMIT-LIB prints one stylesheet: the function items it makes, in id
   order — each (:named NAME ARITY CONTEXT), (:inline PARAMS RETURN BODY
   CAPTURED CONTEXT) or (:partial TARGET-ID PATTERN). An item is DATA
   (rt::FnItem); `call_function', printed last by EMIT-CALL-FUNCTION, has
   one match arm per id. CONTEXT is the print-time static context the arm
   is printed under (CAPTURE-PRINT-CONTEXT).")

(defvar *fn-item-keys* nil
  "While EMIT-LIB prints one stylesheet: an EQUAL hash table from a named
   function reference's (URI LOCAL ARITY) to its id, so a function named
   twice is one arm.")

(defvar *fn-items-used* nil
  "True once the stylesheet being printed makes or calls a function item:
   only then is `call_function' printed.")

(defparameter +print-context-specials+
  '(*in-scope-namespaces* *default-element-namespace* *namespaces-stamped* *compat*)
  "The printer's static-context specials a function item's arm is printed
   under: bound where the item is made, rebound when its arm is printed.")

(defun fn-item-register (entry &optional key)
  "ENTRY's id in *FN-ITEMS* — an existing one for a KEY already
   registered, else the next."
  (setf *fn-items-used* t)
  (or (and key (gethash key *fn-item-keys*))
      (let ((id (length *fn-items*)))
        (setf *fn-items* (append *fn-items* (list entry)))
        (when key (setf (gethash key *fn-item-keys*) id))
        id)))

(defun fn-item-guard (what)
  "Refuse WHAT — making or calling a function item — where `call_function'
   cannot be reached: a global's body (evaluated before `g' exists) and a
   pattern (printed as a function of the globals alone)."
  (setf *fn-items-used* t)
  (when *in-globals* (door (format nil "~a in a global's body" what)))
  (when *in-pattern* (door (format nil "~a in a pattern" what))))

(defun fn-item-made ()
  "Note that the stylesheet MAKES a function item. Making one needs nothing
   of `g' — it is data — so, unlike a call (FN-ITEM-GUARD), it is allowed
   in a global's body and a pattern."
  (setf *fn-items-used* t))

(defun capture-print-context ()
  "The current values of +PRINT-CONTEXT-SPECIALS+, for PROGV."
  (mapcar #'symbol-value +print-context-specials+))

(defun function-name-parts (name)
  "(values URI PREFIX LOCAL) of a function NAME as the parser gives it: a
   bare string is in the fn namespace; (:qfunc PREFIX LOCAL) resolves its
   prefix through the expression's namespaces. URI NIL when it cannot."
  (cond ((stringp name) (values "http://www.w3.org/2005/xpath-functions" "fn" name))
        ((and (consp name) (eq (car name) :qfunc))
         (values (cdr (assoc (second name) *in-scope-namespaces* :test #'equal))
                 (second name) (third name)))
        (t (values nil nil nil))))

(defun named-fn-ref-expr (name arity)
  "`NAME#ARITY' (XPath 3.1 §3.1.6): a function item for a stylesheet
   function, a built-in or a constructor — its arm is the ordinary call
   (CALL-EXPR) on the dispatcher's arguments, so every function the printer
   can call it can also reference. A ZERO-arity built-in is a door: many
   take the focus implicitly, which a reference captures (`name#0'), and an
   arm has none."
  (fn-item-made)
  (multiple-value-bind (uri prefix local) (function-name-parts name)
    (unless uri
      (return-from named-fn-ref-expr (door "a named function reference whose prefix is not bound" name)))
    (when (and (zerop arity) (equal uri "http://www.w3.org/2005/xpath-functions")
               ;; these read no focus, so a reference captures nothing
               (not (member local '("true" "false" "current-date" "current-dateTime" "current-time")
                            :test #'string=)))
      (return-from named-fn-ref-expr (door "a named reference to a zero-arity built-in function" name)))
    ;; A built-in or constructor with no such ARITY is XPST0017 —
    ;; `concat#1' (higher-order-functions-051). The engine's own
    ;; fn:function-available decides, and the engine raises it when the
    ;; reference is evaluated, so the compiled code raises it there too.
    (when (and (member uri '("http://www.w3.org/2005/xpath-functions" "http://www.w3.org/2001/XMLSchema")
                       :test #'equal)
               (eq (funcall (find-symbol "function-available" "com.afluentlife.fn")
                            (format nil "Q{~a}~a" uri local) arity)
                   :false))
      (return-from named-fn-ref-expr
        (format nil "rt::dynamic_error(\"XPST0017\", ~a)?"
                (rs (format nil "no function Q{~a}~a#~d in the static context" uri local arity)))))
    ;; fn:function-name answers the DECLARED lexical QName, whatever prefix
    ;; the reference used: fn: for a built-in, xs: for a constructor, and a
    ;; stylesheet function's own declaration prefix (SaxonJ-HE 13.0; the
    ;; engine's XSLT-FUNCTION-PREFIX, p44)
    (setf prefix
          (cond ((equal uri "http://www.w3.org/2005/xpath-functions") "fn")
                ((equal uri "http://www.w3.org/2001/XMLSchema") "xs")
                (t (let ((row (find-if (lambda (r) (and (equal (first r) uri) (equal (second r) local)
                                                        (= (third r) arity)))
                                       *user-functions*)))
                     (if row (cl-xml-vocabularies/xslt::xslt-function-prefix (fifth row)) prefix)))))
    (let ((id (fn-item-register (list :named name arity (capture-print-context))
                                (list uri local arity))))
      (values (format nil "rt::function_item(~d, ~d, Some(QName::new(~a, ~a, ~a)), Vec::new())"
                      id arity
                      (if (plusp (length uri)) (format nil "Some(~a)" (rs uri)) "None")
                      (if prefix (format nil "Some(~a)" (rs prefix)) "None")
                      (rs local))
              id))))

(defun ir-variable-names (ir)
  "The Rust names of every variable IR refers to, anywhere within it."
  (let ((acc '()))
    (labels ((walk (x)
               (when (consp x)
                 (when (and (eq (car x) :variable) (consp (cdr x)))
                   (let ((n (ignore-errors (var-name (second x)))))
                     (when n (pushnew n acc :test #'string=))))
                 (loop for y on x while (consp y) do (walk (car y))))))
      (walk ir))
    acc))

(defun seq-type-convert-expr (value seq-type code)
  "VALUE converted to the sequence type SEQ-TYPE — the parser's IR form
   (:seq-type ITEM OCCURRENCE), as an inline function declares its
   parameters and result — by the function conversion rules, reporting
   CODE; VALUE itself when SEQ-TYPE is NIL (item()*). A function test is
   checked by ARITY only (rt::AsItem::FunctionArity); the atomic and kind
   tests go through AS-CONVERT-EXPR as their spelled type."
  (if (null seq-type)
      value
      (destructuring-bind (tag item &optional occ) seq-type
        (declare (ignore tag))
        (let ((card (ecase occ
                      ((nil) "rt::AsCard::ExactlyOne") (:? "rt::AsCard::ZeroOrOne")
                      (:* "rt::AsCard::ZeroOrMore") (:+ "rt::AsCard::OneOrMore"))))
          (cond
            ((and (consp item) (eq (car item) :function-test))
             (format nil "rt::as_convert(~a, ~a, ~a, ~a)?" value
                     (if (eq (second item) :wildcard)
                         "rt::AsItem::Function"
                         (format nil "rt::AsItem::FunctionArity(~d)" (length (second item))))
                     card (rs code)))
            ((and (consp item) (eq (car item) :kind-test) (eq (second item) :empty-sequence))
             (as-convert-expr value "empty-sequence()" code))
            (t
             (let ((spelled (cond ((and (consp item) (eq (car item) :atomic-type))
                                   (format nil "~a:~a" (second item) (third item)))
                                  ((and (consp item) (eq (car item) :kind-test) (null (cddr item)))
                                   (format nil "~(~a~)()" (second item))))))
               (unless spelled
                 (return-from seq-type-convert-expr (door "an inline function's parameter or result type" seq-type)))
               (as-convert-expr value (format nil "~a~@[~a~]" spelled (and occ (string occ))) code))))))))

(defun inline-fn-expr (params return body)
  "`function($p …) as R { BODY }' (XPath 3.1 §3.1.7): a function item
   whose arm prints BODY later, in `call_function'. The local variables
   BODY reads — those in scope here, not its own parameters — are CAPTURED
   by value into the item, in a fixed order the arm rebinds them in; a
   global is read from `g' as in any function."
  (fn-item-made)
  (let* ((param-names (mapcar (lambda (p) (var-name (second p))) params))
         (captured (remove-if-not (lambda (n)
                                    (and (not (member n param-names :test #'string=))
                                         (or (member n *in-scope-vars* :test #'string=)
                                             (member n *range-vars* :test #'string=))))
                                  (sort (ir-variable-names body) #'string<)))
         (id (fn-item-register (list :inline params return body captured (capture-print-context)))))
    (format nil "rt::function_item(~d, ~d, None, vec![~{~a.clone()~^, ~}])"
            id (length params) captured)))

(defun inline-fn-ir-expr (ir)
  "EXPR's arm for (:inline-fn PARAMS RETURN-TYPE BODY [:annotations
   ANNOTATIONS] [:updating T]), the parser's INLINE-FUNCTION: the trailing
   slots, XQuery's %annotations, were never read (internal record of 2026-10-29 S3) and are a
   door; so is the XQUF walker's `:updating t' (internal record of 2026-11-18), which no
   stylesheet's IR carries."
  (destructuring-bind (params return-type body &key annotations updating) (cdr ir)
    (when annotations (door "an annotated inline function" annotations))
    (when updating (door "an updating inline function" updating))
    (inline-fn-expr params return-type body)))

(defun partial-application-expr (name args)
  "`NAME(A, ?, B)' (XPath 3.1 §3.1.5.1): a function item of as many
   parameters as there are placeholders. Its arm calls NAME's own arm (a
   named reference of the full arity) with the placeholders filled from its
   arguments and the other positions from what it captured — those argument
   values, evaluated here, once."
  (fn-item-made)
  (let* ((holes (count-if (lambda (a) (equal a '(:placeholder))) args))
         (target (nth-value 1 (named-fn-ref-expr name (length args))))
         (pattern (mapcar (lambda (a) (if (equal a '(:placeholder)) :hole :fixed)) args))
         (fixed (loop for a in args unless (equal a '(:placeholder)) collect (expr a)))
         (id (if target
                 (fn-item-register (list :partial target pattern))
                 ;; the reference was refused (a door, already named)
                 (return-from partial-application-expr "Vec::new()"))))
    (format nil "rt::function_item(~d, ~d, None, vec![~{~a~^, ~}])" id holes fixed)))

(defun hof-call-expr (n args)
  "fn:for-each, fn:filter, fn:fold-left, fn:fold-right and
   fn:for-each-pair (F&O 3.1 §16.2) as Rust loops calling the function
   argument through `call_function'. The function is checked FIRST — one
   function item of the arity the function takes (rt::callee, XPTY0004) —
   and fn:filter's predicate must answer one xs:boolean (rt::filter_keep)."
  (fn-item-guard (format nil "fn:~a" n))
  (let ((k (incf *for-counter*))
        (want (cdr (assoc n '(("for-each" . 2) ("filter" . 2) ("fold-left" . 3)
                               ("fold-right" . 3) ("for-each-pair" . 3))
                          :test #'string=))))
    (unless (= (length args) want)
      (return-from hof-call-expr (door (format nil "fn:~a with ~d arguments" n (length args)))))
    (let ((a (mapcar #'expr args)))
      (flet ((fi (arity) (format nil "let hof_f_~d = rt::callee(&~a, ~d)?;" k (car (last a)) arity)))
        (cond
          ((string= n "for-each")
           (format nil "{ ~a let mut hof_acc_~d: rt::Seq<'d> = Vec::new(); for hof_it_~d in ~a { hof_acc_~d.extend(call_function(g, &hof_f_~d, vec![vec![hof_it_~d]])?); } hof_acc_~d }"
                   (fi 1) k k (first a) k k k k))
          ((string= n "filter")
           (format nil "{ ~a let mut hof_acc_~d: rt::Seq<'d> = Vec::new(); for hof_it_~d in ~a { if rt::filter_keep(&call_function(g, &hof_f_~d, vec![vec![hof_it_~d.clone()]])?)? { hof_acc_~d.push(hof_it_~d); } } hof_acc_~d }"
                   (fi 1) k k (first a) k k k k k))
          ((string= n "fold-left")
           (format nil "{ ~a let mut hof_acc_~d: rt::Seq<'d> = ~a; for hof_it_~d in ~a { hof_acc_~d = call_function(g, &hof_f_~d, vec![hof_acc_~d, vec![hof_it_~d]])?; } hof_acc_~d }"
                   (fi 2) k (second a) k (first a) k k k k k))
          ((string= n "fold-right")
           (format nil "{ ~a let mut hof_acc_~d: rt::Seq<'d> = ~a; for hof_it_~d in ~a.into_iter().rev() { hof_acc_~d = call_function(g, &hof_f_~d, vec![vec![hof_it_~d], hof_acc_~d])?; } hof_acc_~d }"
                   (fi 2) k (second a) k (first a) k k k k k))
          (t
           (format nil "{ ~a let mut hof_acc_~d: rt::Seq<'d> = Vec::new(); for (hof_x_~d, hof_y_~d) in ~a.into_iter().zip(~a) { hof_acc_~d.extend(call_function(g, &hof_f_~d, vec![vec![hof_x_~d], vec![hof_y_~d]])?); } hof_acc_~d }"
                   (fi 2) k k k (first a) (second a) k k k k k)))))))

(defvar *in-function* nil
  "True while an xsl:function's body is printed: a function has no current
   mode and no template to return to.")

(defvar *current-mode* :default
  "The mode whose template body is being printed — what
   `xsl:apply-templates mode=\"#current\"` means. Static here: the
   compiler gives every template exactly one mode (`mode=\"m n\"` is
   compiled to one template per mode).")

(defun emit-fn-item-arm (id entry)
  "One arm of `call_function': the function item ID, printed as a function
   is — an absent focus, an empty tunnel set, cleared captures, the globals
   from `g' — under the static context it was made in. A named reference
   is the ordinary call on ARGS; an inline body rebinds its captured
   variables and converts its parameters and result by their declared
   types (XPTY0004); a partial application fills its holes from ARGS and
   calls its target's arm."
  (line "~d => {" id)
  (with-indent
    (line "let focus = rt::Focus::absent();")
    (line "let tunnel: &rt::Params<'d> = &[];")
    (line "let _captures = rt::captures_cleared();")
    (let ((*in-scope-vars* nil) (*range-vars* nil) (*in-globals* nil) (*in-function* t)
          (*in-pattern* nil) (*current-var* nil) (*current-mode* :default))
      (emit-global-prelude)
      (ecase (first entry)
        (:named
         (destructuring-bind (name arity ctx) (cdr entry)
           (progv +print-context-specials+ ctx
             (cond
               ;; fn:concat is variadic: its arm takes the argument vector
               ;; whole. Spelled out, `concat#123456' (higher-order-
               ;; functions-023) was one array literal of 123456 elements,
               ;; which rustc type-checked for hours.
               ((and (equal name "concat") (>= arity 2))
                (line "Ok(rt::fn_concat(&args)?)"))
               ;; any other reference that wide is refused rather than
               ;; printed one argument per element
               ((> arity 32)
                (door (format nil "a named function reference of arity ~d" arity) name))
               (t
                (line "Ok(~a)" (call-expr name (loop for k below arity
                                                     collect (list :rust (format nil "args[~d].clone()" k))))))))))
        (:inline
         (destructuring-bind (params return body captured ctx) (cdr entry)
           (progv +print-context-specials+ ctx
             (let ((*in-inline-fn* t))
               (loop for n in captured for k from 0
                     do (line "let ~a: rt::Seq<'d> = f.captured[~d].clone();" n k)
                        (push n *in-scope-vars*))
               (loop for p in params for k from 0
                     do (let ((n (var-name (second p))))
                          (line "let ~a: rt::Seq<'d> = ~a;" n
                                (seq-type-convert-expr (format nil "args[~d].clone()" k) (third p) "XPTY0004"))
                          (push n *in-scope-vars*)))
               (line "Ok(~a)" (seq-type-convert-expr (expr body) return "XPTY0004"))))))
        (:dynamic-partial
         ;; captured[0] is the base function (its arity checked when the
         ;; item was made), the rest the fixed arguments
         (destructuring-bind (pattern) (cdr entry)
           (line "let target = rt::callee(&f.captured[0], ~d)?;" (length pattern))
           (line "let mut holes = args.into_iter();")
           (line "let mut fixed = f.captured.iter().skip(1);")
           (line "let full: Vec<rt::Seq<'d>> = vec![~{~a~^, ~}];"
                 (mapcar (lambda (p) (if (eq p :hole)
                                         "holes.next().unwrap_or_default()"
                                         "fixed.next().cloned().unwrap_or_default()"))
                         pattern))
           (line "call_function(g, &*target, full)")))
        (:partial
         (destructuring-bind (target pattern) (cdr entry)
           (line "let mut holes = args.into_iter();")
           (line "let mut fixed = f.captured.iter();")
           (line "let full: Vec<rt::Seq<'d>> = vec![~{~a~^, ~}];"
                 (mapcar (lambda (p) (if (eq p :hole)
                                         "holes.next().unwrap_or_default()"
                                         "fixed.next().cloned().unwrap_or_default()"))
                         pattern))
           (line "call_function(g, &rt::FnItem { id: ~d, arity: ~d, name: None, captured: Vec::new() }, full)"
                 target (length pattern)))))))
  (line "}"))

(defun emit-call-function ()
  "`call_function(g, f, args)': every function item this stylesheet makes,
   dispatched by id — printed LAST, and in a loop that re-reads the count,
   because printing an inline body can make further function items. Only
   when the stylesheet makes or calls one."
  (when *fn-items-used*
    (line "/// Call the function item F with ARGS: the function items this stylesheet")
    (line "/// makes, dispatched by id (defunctionalized; see rt::FnItem).")
    (line "#[allow(unused_variables, unused_mut, unreachable_code)]")
    (line "fn call_function<'d>(g: &Globals<'d>, f: &rt::FnItem<'d>, args: Vec<rt::Seq<'d>>) -> XdmResult<rt::Seq<'d>> {")
    (with-indent
      (line "match f.id {")
      (with-indent
        (loop for i from 0
              while (< i (length *fn-items*))
              do (emit-fn-item-arm i (nth i *fn-items*)))
        (line "_ => Err(XdmError::new(\"XDMK0002\", \"a function item this stylesheet did not make\")),"))
      (line "}"))
    (line "}")
    (line "")))

(defun instance-of-expr (value seq-type)
  "`VALUE instance of SEQ-TYPE` (XPath 3.1 §3.13.1) as rt::instance_of: the
   occurrence indicator, and an item test — an atomic type the kernel's
   value space holds (a value of any OTHER type cannot exist in it, so
   `false' would be a guess about a value the engine may really have:
   refused by name), a kind test (KIND-TEST-RUST's), item(), or
   empty-sequence(). Arbitrated 2026-09-19: engine = SaxonJ-HE 13.0 on 50
   cells (probe ki/)."
  (destructuring-bind (tag item &optional occurrence) seq-type
    (declare (ignore tag))
    (let* ((card (ecase occurrence
                   ((nil) "ExactlyOne") (:? "ZeroOrOne") (:* "ZeroOrMore") (:+ "OneOrMore")))
           (atomic (append '(("anyAtomicType" . "AnyAtomic") ("string" . "Str") ("boolean" . "Boolean")
                             ("integer" . "Integer") ("decimal" . "Decimal") ("double" . "Double")
                             ("date" . "Date") ("time" . "Time") ("dateTime" . "DateTime")
                             ("QName" . "QName") ("untypedAtomic" . "UntypedAtomic"))
                           ;; the types derived from xs:string (step 47)
                           (mapcar (lambda (row)
                                     (cons (car row) (format nil "Derived(rt::StrType::~a)" (cdr row))))
                                   *derived-string-types*)))
           (test
             (cond
               ((and (consp item) (eq (car item) :kind-test) (eq (second item) :item)) "|_i| true")
               ((and (consp item) (eq (car item) :kind-test) (eq (second item) :empty-sequence))
                (setf card "ExactlyZero")
                "|_i| true")
               ;; function(*) — any function item; a typed function test
               ;; asks for a signature the kernel's items do not carry
               ((and (consp item) (eq (car item) :function-test) (eq (second item) :wildcard))
                "|i| matches!(i, rt::Item::Function(_))")
               ((and (consp item) (eq (car item) :function-test))
                (door "instance of a typed function test" item)
                "|_i| false")
               ((and (consp item) (eq (car item) :kind-test))
                (format nil "|i| i.as_node().map(|n| ~a.matches(n)).unwrap_or(false)"
                        (kind-test-rust item seq-type)))
               ((and (consp item) (eq (car item) :atomic-type))
                (let ((uri (cdr (assoc (second item) *in-scope-namespaces* :test #'equal)))
                      (row (assoc (third item) atomic :test #'string=)))
                  (if (and row (equal uri "http://www.w3.org/2001/XMLSchema"))
                      (format nil "|i| rt::AsItem::~a.accepts(i)" (cdr row))
                      (progn (door (format nil "instance of ~a:~a" (second item) (third item)) item)
                             "|_i| false"))))
               (t (door (format nil "instance of ~(~a~)" (if (consp item) (car item) item)) item)
                  "|_i| false"))))
      (format nil "rt::boolean(rt::instance_of(&~a, rt::AsCard::~a, ~a))" value card test))))

(defun logical-test (ir)
  "A Rust `bool' for (:and A B) / (:or A B), as the engine's
   EVAL-LOGICAL-IR: left to right, the right operand not evaluated when the
   left decides, in every mode (decision of 2026-12-04, internal record of 2026-12-04; XPath 1.0
   compatibility and 4.0 required it, and XPath 3.1 permits it) — Rust's
   own `&&' / `||', whose right operand, an error's `?' with it, is not
   reached when the left decides. Until internal record of 2026-12-04 the 3.0 test bound both
   operands first, the engine's eager law of then."
  (format nil "(~a ~a ~a)" (test-expr (second ir))
          (if (eq (car ir) :and) "&&" "||")
          (test-expr (third ir))))

(defun test-expr (ir)
  "A Rust `bool` expression for IR in a boolean context."
  ;; A comparison, `not`, or `and`/`or` already IS a boolean; print it
  ;; without the boolean-then-ebv round trip.
  (when (static-context-p ir)
    (return-from test-expr (in-static-context ir #'test-expr)))
  (let ((u (check-consumed :xpath ir)))
    (cond ((and (consp u) (member (car u) '(:eq :ne :lt :le :gt :ge)))
           (format nil "rt::ebv(&~a)?" (expr u)))
          ((and (consp u) (assoc (car u) *comparisons*))
           (format nil "rt::general_compare~:[~;_bc~](&~a, &~a, rt::Cmp::~a, ~a)?" *compat*
                   (expr (second u)) (expr (third u)) (cdr (assoc (car u) *comparisons*)) (static-ns-ref)))
          ((and (consp u) (member (car u) '(:and :or))) (logical-test u))
          ((and (consp u) (eq (car u) :call) (equal (second u) "not") (= (length u) 3))
           (format nil "!~a" (test-expr (third u))))
          (t (format nil "rt::ebv(&~a)?" (expr ir))))))

;;; ===================================================================
;;; AVTs and instructions -> Rust statements writing into `out`
;;; ===================================================================

(defun avt-expr (avt)
  "A Rust `String` expression for (:avt PART...)."
  (unless (and (consp avt) (eq (car avt) :avt)) (door "an attribute value template" avt))
  (let ((parts (cdr avt)))
    (cond ((null parts) "String::new()")
          ((and (null (cdr parts)) (stringp (car parts))) (format nil "String::from(~a)" (rs (car parts))))
          (t (format nil "{ let mut s = String::new(); ~{~a ~}s }"
                     (mapcar (lambda (p)
                               (cond ((stringp p) (format nil "s.push_str(~a);" (rs p)))
                                     ;; XSLT 1.0 behavior keeps the FIRST item (§5.6.1).
                                     ((and (consp p) (eq (car p) :expr))
                                      (format nil "s.push_str(&rt::~:[avt_string~;simple_content_first~](&~a)?);"
                                              (compat-stamped-p (second p)) (expr (second p))))
                                     (t (door "an AVT part" p))))
                             parts))))))

(defun qname-expr (ns local &optional prefix)
  "A Rust QName. PREFIX is the name's prefix AS WRITTEN (an LRE's, a
   literal attribute's); the empty prefix and a name in no namespace
   print without one — the first printer dropped every prefix, so
   `<out:row xmlns:out=…>` came out as `<row xmlns=…>` (use-when-0426)
   and `ext:size` as `size` in NO namespace (lre-010)."
  (let ((ns (and ns (plusp (length ns)) ns))
        (prefix (and prefix (plusp (length prefix)) prefix)))
    (format nil "QName::new(~a, ~a, ~a)"
            (if ns (format nil "Some(~a)" (rs ns)) "None")
            (if (and ns prefix) (format nil "Some(~a)" (rs prefix)) "None")
            (rs local))))

(defun with-params-expr (params)
  "(values PARAMS-EXPR TUNNEL-EXPR) for a template dispatch's
   xsl:with-params, each (NAME SOURCE TUNNEL-P AS) as for call-template:
   evaluated in the CALLER's focus once, before the dispatch (probe ap/
   cell 8: `name(.)` is the caller's), and passed by expanded name.

   The tunnel ones do not go to the callee's parameters: they OVERLAY the
   tunnel set the enclosing template was given (XSLT 3.0 §10.1.3, \"a set
   of tunnel parameters is passed from the calling template to the called
   template … overlaid on a base set\"), which is what `tunnel' names
   wherever a body is printed. Shared by xsl:apply-templates and
   xsl:next-match."
  (flet ((entries (rows)
           (loop for (wname source tunnel-p as) in rows
                 do (progn tunnel-p)
                 collect (format nil "(~a, ~a)" (rs (clark-name wname))
                                 (as-convert-expr
                                  (case (and (consp source) (car source))
                                    (:xpath (expr (second source)))
                                    (:body (body-value-expr (cdr source) as))
                                    (t (door "an xsl:with-param with a sequence constructor" wname)))
                                  as "XTTE0590")))))
    (let* ((regular (remove-if #'third params))
           (tunnels (remove-if-not #'third params))
           (plist (entries regular))
           (tlist (entries tunnels)))
      (values (if plist (format nil "&[~{~a~^, ~}]" plist) "&[]")
              (if tlist
                  (format nil "&rt::overlay_params(tunnel, &[~{~a~^, ~}])" tlist)
                  "tunnel")))))

(defun emit-body (body)
  ;; A body is a scope: the variables it binds are visible to the
  ;; instructions after them, and not after the body (*IN-SCOPE-VARS*).
  ;;
  ;; …and the PRINTED body must be a scope too, or the Rust shadowing
  ;; disagrees with the XSLT one. A literal result element's body is
  ;; printed between `out.start_element(…)' and `out.end_element()' with no
  ;; braces, so a `let v_y' inside <p1> stayed in Rust scope after </p1>
  ;; and shadowed the template parameter for the next sibling: XSLT30TS
  ;; param-0107 (\"Tests the shadowing of local variables\") answered
  ;; `bc x y z' where the engine answers `a' (2026-09-23, reached for the
  ;; first time when the `for' head opened). The Lisp-side check was right
  ;; all along; the Rust blocks it claimed to mirror were not there. A
  ;; body that binds nothing needs no block, so only one that does gets one.
  (let ((*in-scope-vars* *in-scope-vars*)
        (binds (some (lambda (i) (and (consp i) (eq (car i) :variable))) body)))
    (if binds
        (progn
          (line "{")
          (with-indent (dolist (instr body) (emit-instruction instr)))
          (line "}"))
        (dolist (instr body) (emit-instruction instr)))))

(defun source-document-path (href element-base)
  "The local pathname a constant xsl:source-document HREF names: resolved
   against the module's base (*STYLESHEET-BASE*), or, when ELEMENT-BASE —
   the element's own static base, which an xml:base shapes — is given,
   against that, itself made absolute against the module's base first, as
   the engine's %HREF-AGAINST-ELEMENT-BASE resolves it (XSLT 3.0 §18.1;
   stream-004's xml:base=\"../../..\"). A base naming no local file is a
   door."
  (let ((module (or *stylesheet-base* *default-pathname-defaults*)))
    (if (null element-base)
        (merge-pathnames href module)
        (flet ((resolve (relative base)
                 (princ-to-string
                  (cl-xml-vocabularies/types:unwrap (|com.afluentlife.fn|:|resolve-uri| relative base)))))
          (let* ((base (resolve (cl-xml-vocabularies/fn:xdm-uri element-base)
                                (cl-xml-vocabularies/fn::path-to-file-uri (namestring module))))
                 (path (static-base-stamp-path (resolve href base))))
            (or path
                (progn (door "xsl:source-document under a base naming no local file" element-base)
                       (merge-pathnames href module))))))))

(defun %static-avt-string (avt what)
  "AVT's value when every part of it is a STRING — an attribute value
   template with an expression in it is a run-time value, and an output
   definition this printer can express is a compile-time one. Doors by
   name otherwise."
  (cond ((stringp avt) avt)
        ((and (consp avt) (every #'stringp (cdr avt)))
         (apply #'concatenate 'string (cdr avt)))
        (t (door (format nil "xsl:result-document with a computed ~a" what) avt) "")))

(defun %xsl-yes-string-p (s what)
  "S as XSLT's boolean type reads it — yes/true/1 against no/false/0,
   the engine's XSL-YES-P. Anything else is that attribute's own error,
   which this printer does not raise: a door."
  (cond ((member s '("yes" "true" "1") :test #'equal) "true")
        ((member s '("no" "false" "0") :test #'equal) "false")
        (t (door (format nil "xsl:result-document ~a=~s" what s)) "false")))

(defun rust-output-method (m)
  "The kernel's `Method` for an output method name — xml, xhtml, html and
   text. Every other method (json, adaptive, an implementation one) is a
   door here exactly as it is on xsl:output."
  (cond ((equal m "xml") "Method::Xml")
        ((equal m "xhtml") "Method::Xhtml")
        ((equal m "html") "Method::Html")
        ((equal m "text") "Method::Text")
        (t (door (format nil "xsl:result-document method=~a" m)) "Method::Xml")))

(defun rust-standalone (v)
  "The kernel's `Option<bool>` for the standalone parameter
   (Serialization 3.1 §5.1.1): the engine's slot holds :YES / :NO / NIL,
   and NIL is `omit' — the declaration says nothing."
  (case v
    (:yes "Some(true)")
    (:no "Some(false)")
    ((nil) "None")
    (t (door (format nil "output parameter standalone=~(~a~)" v)) "None")))

(defun rust-media-type (v)
  "The kernel's `Option<&'static str>` for media-type (Serialization 3.1
   §7.4.13): the content type the injected Content-Type meta states. NIL
   is the method's own default, text/html."
  (if v (format nil "Some(~a)" (rs v)) "None"))

(defun emit-sepm0010-check ()
  "Serialization 3.1 §5.1.8, verbatim: `If the output method is XML or
   XHTML, the value of the undeclare-prefixes parameter is one of yes,
   true or 1, and the value of the version parameter is 1.0, a
   serialization error [err:SEPM0010] results; the serializer MUST
   signal the error.' This tier writes version 1.0 and nothing else, so
   the parameter can only ever be asked for in order to be refused.

   Printed at the END of the transform, on the EFFECTIVE definition —
   where the engine raises it (SERIALIZE-RESULT), and after an
   xsl:result-document on the principal result has had its say."
  (line "if ser.undeclare_prefixes && !matches!(ser.method, Method::Html | Method::Text) {")
  (with-indent
    (line "return Err(XdmError::new(\"SEPM0010\", \"undeclare-prefixes=\\\"yes\\\" with XML version 1.0: prefix undeclaration is not possible in Namespaces in XML 1.0\"));"))
  (line "}"))

(defun result-document-params (method ser)
  "The Rust `SerializationParams` an xsl:result-document on the PRINCIPAL
   result puts in force (XSLT 3.0 §25.1): the stylesheet's own definition
   with this instruction's attributes laid over it — which Rust's struct
   update syntax writes as `SerializationParams { …, ..OUTPUT }', the
   override semantics in the notation.

   METHOD is the instruction's method= (an AVT); SER the other
   serialization attributes as (local-name . AVT), the alist
   %RESULT-DOCUMENT-SERIALIZATION-AVTS builds. Only the parameters the
   kernel's serializer HAS are taken — method (xml, xhtml), indent,
   omit-xml-declaration, escape-uri-attributes; every other name is a
   door, as it is on xsl:output."
  (let ((fields '()))
    ;; METHOD arrives TWICE — as the IR's own resolved field and as a row
    ;; of SER, since +RESULT-DOCUMENT-SERIALIZATION-ATTRIBUTES+ is every
    ;; name the output definition holds. The row is the one read (it is
    ;; the AVT as written); the field is the fallback.
    (when (and method (not (assoc "method" ser :test #'equal)))
      (push (format nil "method: ~a" (rust-output-method (%static-avt-string method "method")))
            fields))
    (dolist (row ser)
      (destructuring-bind (name . avt) row
        (let ((v (%static-avt-string avt name)))
          (cond
            ((equal name "method")
             (push (format nil "method: ~a" (rust-output-method v)) fields))
            ((equal name "indent")
             (push (format nil "indent: ~a" (%xsl-yes-string-p v "indent")) fields))
            ((equal name "omit-xml-declaration")
             (push (format nil "omit_xml_declaration: ~a" (%xsl-yes-string-p v "omit-xml-declaration")) fields))
            ((equal name "escape-uri-attributes")
             (push (format nil "escape_uri_attributes: ~a" (%xsl-yes-string-p v "escape-uri-attributes")) fields))
            ((equal name "include-content-type")
             (push (format nil "include_content_type: ~a" (%xsl-yes-string-p v "include-content-type")) fields))
            ((equal name "undeclare-prefixes")
             ;; §5.1.8: `yes' with XML 1.0 is SEPM0010, which the caller
             ;; raises after the transform (the engine raises it in
             ;; SERIALIZE-RESULT, at the same moment). Carried, not
             ;; doored — the error is the behaviour.
             (push (format nil "undeclare_prefixes: ~a" (%xsl-yes-string-p v "undeclare-prefixes")) fields))
            ((equal name "media-type")
             (push (format nil "media_type: ~a" (rust-media-type v)) fields))
            ((equal name "standalone")
             (push (format nil "standalone: ~a"
                           (cond ((member v '("yes" "true" "1") :test #'equal) "Some(true)")
                                 ((member v '("no" "false" "0") :test #'equal) "Some(false)")
                                 ((equal v "omit") "None")
                                 (t (door (format nil "xsl:result-document standalone=~s" v)) "None")))
                   fields))
            ;; The ones the kernel already writes: naming them changes
            ;; nothing it can express, so they are not doors.
            ((and (equal name "encoding") (member v '("UTF-8" "utf-8") :test #'equal)))
            ((and (equal name "version") (equal v "1.0")))
            (t (door (format nil "xsl:result-document ~a=" name) v))))))
    (format nil "SerializationParams { ~{~a, ~}..OUTPUT }" (nreverse fields))))

(defun conditional-op-items (op)
  "The Rust `Seq<'d>` an xsl:on-empty / xsl:on-non-empty yields WHEN IT
   IS EVALUATED — XSLT 3.0 §8.4.2 and §8.4.3 give it xsl:sequence's
   rules, so a select= is the expression's value and a body is the
   sequence the constructor produces (the engine's
   %CONDITIONAL-INSTRUCTION-ITEMS). `(:on-empty SELECT-IR BODY)`, with
   SELECT-IR nil when the instruction has content instead."
  (destructuring-bind (tag select body) (check-consumed :operand op)
    (declare (ignore tag))
    (if select
        (expr select)
        (sequence-body-expr body))))

(defun catch-pattern-rust (pattern)
  "One RESOLVED errors= pattern (the engine's PARSE-ERROR-PATTERN-TOKEN) as
   an `rt::CatchPattern': :wildcard, or (:qname-pattern NS LOCAL) with NS
   `(:uri U)' or :ANY and LOCAL a string or :ANY — :ANY printing as None."
  (if (eq pattern :wildcard)
      "rt::CatchPattern { ns: None, local: None }"
      (destructuring-bind (tag ns local) pattern
        (declare (ignore tag))
        (format nil "rt::CatchPattern { ns: ~a, local: ~a }"
                (if (eq ns :any) "None" (format nil "Some(~a)" (rs (second ns))))
                (if (eq local :any) "None" (format nil "Some(~a)" (rs local)))))))

(defun ir-mentions-p (ir heads)
  "True when IR, a tree of instructions and expressions, holds a form
   whose head is one of HEADS anywhere within it."
  (and (consp ir)
       (or (and (member (car ir) heads) t)
           (loop for x on ir
                 thereis (and (consp x) (ir-mentions-p (car x) heads))))))

(defvar *named-templates* nil
  "The stylesheet being printed's named templates, as (NAME-SYMBOL INDEX
   TEMPLATE) in a stable order: a named template prints as `nINDEX`, and
   xsl:call-template finds its callee here by the symbol (EQ — the
   engine's table is keyed by identity).")

(defvar *acc-restrict-expr* "g.acc_restrict"
  "The Rust expression for the stack of accumulator restrictions an
   xsl:source-document pushes for its body (XSLT 3.0 §18.2.2), beside
   *ARENA-EXPR*: `g.acc_restrict` in a template, and inside `globals()`
   the local `acc_restrict` the struct is then built from — a global's
   initializer may read a document (accumulator-031: `g.acc_restrict`
   printed there, where no `g` exists, until internal record of 2026-10-29 S4).")

(defun emit-instruction (instr)
  ;; A bare string in a body is literal text (the compiler leaves text
  ;; content as strings beside instruction forms; measured over the
  ;; suite: " = ", "OK", "{count(*)}" — the last is text too, since
  ;; expand-text was off or the compiler would have built a :tvt).
  ;; A whitespace-only one is the stylesheet's own indentation, which
  ;; XSLT 3.0 §4.3 strips (the ratchet's first DIFF: choose-0102 printed
  ;; the stylesheet's newlines around <male/>). xml:space="preserve" is
  ;; not yet honoured here — the ratchet will say where it matters.
  ;; Whitespace-only strings are printed too: the engine now strips the
  ;; stylesheet's own whitespace at COMPILE time (§4.3), so a
  ;; whitespace-only string still in the IR is one xml:space="preserve"
  ;; kept — choose-0604's newlines, which this printer's own strip (until
  ;; 2026-09-19) dropped.
  (when (stringp instr)
    (line "out.text(~a);" (rs instr))
    (return-from emit-instruction nil))
  (unless (consp instr)
    (door "an atom where an instruction was expected" instr)
    (return-from emit-instruction nil))
  (check-consumed :xslt instr)
  (case (car instr)
    ;; `<xsl:text/>` makes a ZERO-LENGTH text node, which a tree drops and a
    ;; sequence keeps as an item (select-2303 binds one to as="text()").
    (:text (line "out.text(~a);" (rs (second instr))))
    (:literal-result-element
     ;; The engine's whole LRE IR (compiler.lisp COMPILE-LITERAL-RESULT-
     ;; ELEMENT): the first printer read four fields and IGNORED the
     ;; rest, so prefixes and namespace nodes vanished silently (eleven
     ;; ratchet DIFFs) and use-attribute-sets / xsl:type / xsl:validation
     ;; were dropped without a word.
     ;; INHERIT-P, the twelfth field (the engine's, 2026-10-06:
     ;; xsl:inherit-namespaces, XSLT 3.0 §11.1.2, default yes), was not
     ;; read here, so every literal result element was an ARG-COUNT-ERROR
     ;; and no stylesheet with one printed (internal record of 2026-10-29 S3). Yes is what this
     ;; arm prints; no is a door, as it is on xsl:copy.
     (destructuring-bind (ns local attrs body &optional use-sets lre-prefix lre-namespaces
                             effective-type effective-validation preserve-p lre-base
                             (inherit-p t))
         (cdr instr)
       ;; a parentless element's base URI: nothing this crate reads
       (declare (ignore lre-base))
       (unless inherit-p (door "xsl:inherit-namespaces=no on a literal result element"))

       (when effective-type (door "xsl:type on a literal result element" effective-type))
       (when effective-validation (door "xsl:validation on a literal result element" effective-validation))
       (when preserve-p (door "default-validation preserve on a literal result element"))
       (line "out.start_element(~a);" (qname-expr ns local lre-prefix))
       (with-indent
         ;; Its namespace nodes (§11.1.3: in scope at the element, minus
         ;; xsl: and the excluded prefixes — the compiler's list, EVEN WHEN
         ;; EMPTY). Aliases are refused at the stylesheet level.
         ;; An undeclaration (`xmlns=""`, the compiler's ("" . "")) is not a
         ;; namespace node — none has an empty URI — so it is not copied
         ;; (namespace-2616, spec bug 5857: `<s:element xmlns="">` inherits
         ;; the result's default rather than undeclaring it).
         (dolist (binding lre-namespaces)
           (when (plusp (length (cdr binding)))
             (line "out.namespace(~a, ~a);" (rs (car binding)) (rs (cdr binding)))))
         ;; The attribute sets FIRST, so the element's own attributes
         ;; override them (§10.2; the engine's EXEC-LITERAL-RESULT-ELEMENT
         ;; applies them in the same place).
         (attribute-set-call use-sets)
         (dolist (a attrs)
           (ecase (car (check-consumed :operand a))
             (:attribute-avt
              (destructuring-bind (ans alocal avt &optional aprefix) (cdr a)
                (line "out.attribute(~a, &~a);" (qname-expr ans alocal aprefix) (avt-expr avt))))
             (:attribute-constant
              (destructuring-bind (ans alocal value) (cdr a)
                (line "out.attribute(~a, ~a);" (qname-expr ans alocal) (rs value))))))
         (emit-body body))
       (line "out.end_element();")))
    (:xsl-attribute
     ;; (:xsl-attribute NAME NS SEPARATOR (:xpath IR | :body . BODY) TYPE VALIDATION BINDINGS):
     ;; the value is §5.7.2 simple content either way — a select= with a
     ;; space by default, a BODY evaluated as a sequence (the engine's
     ;; COLLECT-CONSTRUCTOR-ITEMS) with a ZERO-LENGTH default.
     (destructuring-bind (name-avt ns-avt sep-avt content &optional type validation bindings) (cdr instr)
       (when type (door "xsl:attribute with a type"))
       (when validation (door "xsl:attribute with validation"))
       (line "{")
       (with-indent
         (line "let name = ~a;" (avt-expr name-avt))
         ;; The name before the value, as the engine's EXEC-XSL-ATTRIBUTE
         ;; resolves it: a prefix against the INSTRUCTION's bindings — or,
         ;; with a namespace attribute (the name AVT evaluated first, as the
         ;; engine does), that namespace, which wins (§11.3); a conflict
         ;; with the element's bindings is namespace fixup's, when the
         ;; element closes (Builder::end_element). Refused until step 43.
         (if ns-avt
             (progn
               (line "let ns = ~a;" (avt-expr ns-avt))
               (line "let qname = rt::attribute_name_ns(&name, &ns)?;"))
             (line "let qname = rt::attribute_name(&name, ~a)?;" (instruction-bindings-expr bindings)))
         (line "let value = rt::simple_content(&~a, &~a)?;"
               (case (and (consp content) (car content))
                 (:xpath (expr (second content)))
                 (:body (sequence-body-expr (cdr content)))
                 (t (door "xsl:attribute with neither select nor a body" instr)))
               (cond (sep-avt (avt-expr sep-avt))
                     ((eq (car content) :body) "String::new()")
                     (t "String::from(\" \")")))
         (line "out.attribute(qname, &value);"))
       (line "}")))
    ;; (:xsl-comment SEPARATOR (:xpath IR | :body BODY)) — §11.5. The value
    ;; is simple content as xsl:attribute's is; `separator' is XTSE0090 on
    ;; this instruction, so the select= form joins with the §5.7.2 space
    ;; and a body with nothing. rt::comment_text applies the hyphen rule.
    (:xsl-comment
     (destructuring-bind (sep-avt content) (cdr instr)
       (line "{")
       (with-indent
         ;; §5.7.2, the engine's STRINGIFY-RESULT-BODY: xsl:comment (with
         ;; xsl:processing-instruction and xsl:namespace) joins with a
         ;; SINGLE SPACE in both forms and "cannot be changed" — it is
         ;; xsl:attribute and xsl:value-of that take a zero-length
         ;; separator for the body form (copy-4101, bug-1404).
         (line "let value = rt::comment_text(&rt::simple_content(&~a, &~a)?);"
               (case (and (consp content) (car content))
                 (:xpath (expr (second content)))
                 (:body (sequence-body-expr (cdr content)))
                 (t (door "xsl:comment with neither select nor a body" instr)))
               (if sep-avt (avt-expr sep-avt) "String::from(\" \")"))
         (line "out.comment(&value);"))
       (line "}")))
    ;; (:xsl-pi NAME-AVT SEPARATOR (:xpath IR | :body BODY)) and
    ;; (:xsl-namespace …), the same shape — §11.6 and §11.7. The name first,
    ;; then the value as xsl:comment's (simple content, one space either
    ;; way); the kernel applies each instruction's own rules and codes
    ;; (rt::xsl_processing_instruction, rt::xsl_namespace).
    ((:xsl-pi :xsl-namespace)
     (destructuring-bind (name-avt sep-avt content) (cdr instr)
       (line "{")
       (with-indent
         (line "let name = ~a;" (avt-expr name-avt))
         (line "let value = rt::simple_content(&~a, &~a)?;"
               (case (and (consp content) (car content))
                 (:xpath (expr (second content)))
                 (:body (sequence-body-expr (cdr content)))
                 (t (door (format nil "~(~a~) with neither select nor a body" (car instr)) instr)))
               (if sep-avt (avt-expr sep-avt) "String::from(\" \")"))
         (line "rt::~a(out, &name, &value)?;"
               (if (eq (car instr) :xsl-pi) "xsl_processing_instruction" "xsl_namespace")))
       (line "}")))
    ;; A text value template: ONE text node whose value is the template's
    ;; effective value (XSLT 3.0 §5.6.2) — the segments are an AVT's, so
    ;; AVT-EXPR prints them; in a sequence a zero-length one is still a
    ;; node (Builder::text keeps it at the top level, as Saxon HE 13.0).
    (:tvt
     (line "out.text(&~a);" (avt-expr (cons :avt (cdr instr)))))
    (:value-of
     (destructuring-bind (select &optional sep &rest rest) (cdr instr)
       (declare (ignore rest))
       ;; XSLT 1.0 behavior with no separator: the FIRST item (§11.4.3).
       (if (and (null sep) (compat-stamped-p select))
           (line "out.text(&rt::simple_content_first(&~a)?);" (expr select))
           (line "rt::value_of(out, &~a, &~a)?;" (expr select)
                 (if sep (avt-expr sep) "String::from(\" \")")))))
    ;; (:value-of-body BODY SEPARATOR?): xsl:value-of over a sequence
    ;; constructor (§11.4.3) — the body evaluated as a SEQUENCE, joined as
    ;; simple content with separator= or, absent, the ZERO-LENGTH string
    ;; (§5.7.2; the engine's EXEC-VALUE-OF-BODY). No first-item rule: that
    ;; is select='s under 1.0 compatibility.
    (:value-of-body
     (destructuring-bind (body &optional sep) (cdr instr)
       (line "rt::value_of(out, &~a, &~a)?;"
             (sequence-body-expr body)
             (if sep (avt-expr sep) "String::new()"))))
    (:variable
     ;; (:variable NAME (:xpath IR) AS-TYPE) or (:variable NAME (:rtf BODY
     ;; BASE-URI) AS-TYPE [AS-PLAN]). AS-TYPE was destructured into REST and
     ;; ignored until 2026-09-17 — a silent door; it is refused now. AS-PLAN
     ;; (internal record of 2026-12-16), there when AS-TYPE is, is the engine's compiled reading
     ;; of AS-TYPE for its own door: set aside, since the printer converts
     ;; by AS-TYPE itself (AS-CONVERT-EXPR) and the plan says nothing more.
     (destructuring-bind (sym content &optional as-type as-plan) (cdr instr)
       (declare (ignore as-plan))
       (line "let ~a: rt::Seq<'d> = ~a;" (var-name sym)
             (as-convert-expr
              (case (and (consp content) (car (check-consumed :operand content)))
                (:xpath (expr (second content)))
                (:rtf (body-value-expr (second content) as-type (third content)))
                (t (door "xsl:variable with a body" instr)))
              as-type "XTTE0570"))
       (line "let _ = &~a;" (var-name sym))
       (push (var-name sym) *in-scope-vars*)))
    (:apply-templates
     ;; (:apply-templates SELECT MODE SORTS WITH-PARAMS …) — SORTS third.
     ;; Until 2026-09-18 this read (… PARAMS SORT), so the two doors were
     ;; each other's: "with parameters" counted xsl:sort and "with
     ;; xsl:sort" counted xsl:with-param (the IR dump said so).
     (destructuring-bind (select mode sort params &rest rest) (cdr instr)
       (declare (ignore rest))
       (when *in-globals* (door "xsl:apply-templates in a global's body"))
       (multiple-value-bind (pexpr texpr) (with-params-expr params)
       ;; `#current` is the mode of the template being printed — static,
       ;; since the compiler gives each template exactly one mode; a
       ;; template in mode `#all` has no single current mode to mean.
       (let* ((seq (if select (expr select) "rt::child_nodes(&focus.context()?)?"))
              (seq (if sort (sorted-seq-expr seq sort) seq)))
         (cond
           ((and (eq mode :current) *in-function*)
            (door "xsl:apply-templates mode=\"#current\" inside an xsl:function"))
           ;; `#current` inside a named template: the caller's mode, carried.
           ((and (eq mode :current) (eq *current-mode* :dynamic))
            (line "{ let at_params: &rt::Params<'d> = ~a; apply_templates_by_mode(g, mode, &~a, out, at_params, ~a)?; }" pexpr seq texpr))
           ((and (eq mode :current) (eq *current-mode* :all))
            (door "xsl:apply-templates mode=\"#current\" in a mode=\"#all\" template"))
           (t
            (line "{ let at_params: &rt::Params<'d> = ~a; apply_templates_~a(g, &~a, out, at_params, ~a)?; }"
                  pexpr
                  (mode-ident (cond ((member mode '(:default nil)) :default)
                                    ((eq mode :current) *current-mode*)
                                    (t mode)))
                  seq texpr)))))))
    ;; (:next-match WITH-PARAMS): the current template rule's mode, from
    ;; the first rule strictly worse than it, with the same focus (§6.8).
    ;; Without a current template rule — a named template (whose rule is
    ;; the caller's, a runtime fact), a function, a global, a body under a
    ;; changed focus — the engine raises XTDE0560; refused by name here.
    (:next-match
     (multiple-value-bind (pexpr texpr) (with-params-expr (second instr))
       (cond
         ;; :pass-params — an XSLT 4.0 instruction passes on the current
         ;; rule's parameters, which the kernel does not keep (X2b, 2026-10-14)
         ((third instr) (door "an XSLT 4.0 xsl:next-match (implicit parameters)"))
         ((null *current-rule*) (door "xsl:next-match with no static current template rule"))
         ((eq *current-rule* :all) (door "xsl:next-match in a mode=\"#all\" template"))
         (t (line "{ let nm_params: &rt::Params<'d> = ~a; match_from_~a(g, &focus, out, nm_params, ~a, ~d)?; }"
                  pexpr (first *current-rule*) texpr (second *current-rule*))))))
    ;; (:apply-imports WITH-PARAMS) — XSLT 3.0 §6.6: the same re-dispatch
    ;; as xsl:next-match, but only among rules of STRICTLY LOWER IMPORT
    ;; PRECEDENCE than the current one, so an importing stylesheet's rule
    ;; can delegate to the one it overrode. It falls back to the built-in
    ;; rule the same way, which MATCH_FROM_ already does at the end of the
    ;; order. Without a current template rule the engine raises XTDE0560;
    ;; refused by name here, as next-match is.
    (:apply-imports
     (multiple-value-bind (pexpr texpr) (with-params-expr (second instr))
       (cond
         ((third instr) (door "an XSLT 4.0 xsl:apply-imports (implicit parameters)"))
         ((null *current-rule*) (door "xsl:apply-imports with no static current template rule"))
         ((eq *current-rule* :all) (door "xsl:apply-imports in a mode=\"#all\" template"))
         (t (line "{ let ai_params: &rt::Params<'d> = ~a; match_from_~a(g, &focus, out, ai_params, ~a, ~d)?; }"
                  pexpr (first *current-rule*) texpr (third *current-rule*))))))
    (:for-each
     (destructuring-bind (select sort body &rest rest) (cdr instr)
       (declare (ignore rest))
       (line "{")
       (with-indent
         (line "let seq: rt::Seq<'d> = ~a;"
               (if sort (sorted-seq-expr (expr select) sort) (expr select)))
         (line "let size = seq.len();")
         (line "for (i, item) in seq.iter().enumerate() {")
         (with-indent
           (line "let focus = rt::Focus { item: Some(item.clone()), position: i + 1, size };")
           (line "let _ = &focus;")
           ;; A changed focus clears the current template rule (§6.8).
           (let ((*current-rule* nil)) (emit-body body)))
         (line "}"))
       (line "}")))
    ;; (:analyze-string SELECT REGEX-AVT FLAGS-AVT MATCHING NON-MATCHING) —
    ;; XSLT 3.0 §17.1. The kernel segments the input (rt::analyze_string,
    ;; its errors XTDE1140 / XTDE1145); each segment is the context item,
    ;; its position among ALL segments the context position, and a
    ;; matching one sets the current captured substrings for its body
    ;; (§17.2), a non-matching one clears them — both reverting when the
    ;; body ends, by the scope value's drop.
    (:analyze-string
     (destructuring-bind (select regex flags m-body nm-body &optional regex-version) (cdr instr)
       ;; :4.0 — an XSLT 4.0 instruction's regex, F&O 4.0 syntax; the
       ;; kernel's segmenter reads 3.1's (RX1, 2026-10-13)
       (when regex-version
         (door "an XSLT 4.0 regular expression" regex))
       (when (and (consp regex) (eq (car regex) :avt)
                  (some (lambda (p) (and (stringp p) (regex-names-block-p p))) (cdr regex)))
         (door "a regex naming a Unicode block" regex))
       (line "{")
       (with-indent
         (line "let segs = rt::analyze_string(&~a, &~a, &~a)?;"
               (expr select) (avt-expr regex) (if flags (avt-expr flags) "String::new()"))
         (line "let size = segs.len();")
         (line "for (i, seg) in segs.iter().enumerate() {")
         (with-indent
           (line "let focus = rt::Focus { item: rt::string(&seg.text).pop(), position: i + 1, size };")
           (line "let _ = &focus;")
           (line "if seg.matched {")
           (with-indent
             (line "let _captures = rt::captures_scope(seg.groups.clone());")
             (let ((*current-rule* nil)) (emit-body m-body)))
           (line "} else {")
           (with-indent
             (line "let _captures = rt::captures_cleared();")
             (let ((*current-rule* nil)) (emit-body nm-body)))
           (line "}"))
         (line "}"))
       (line "}")))
    (:if
     (destructuring-bind (test body) (cdr instr)
       (line "if ~a {" (test-expr test))
       (with-indent (emit-body body))
       (line "}")))
    (:choose
     ;; An if / else-if / else chain; every arm's `{` is closed by the
     ;; NEXT arm's `} else …` or by the final `}`.
     (let ((open nil))
       (dolist (arm (cdr instr))
         (ecase (car (check-consumed :operand arm))
           (:when
            (line "~:[if~;} else if~] ~a {" open (test-expr (second arm)))
            (with-indent (emit-body (third arm)))
            (setf open t))
           (:otherwise
            (if open (line "} else {") (line "{"))
            (with-indent (emit-body (second arm)))
            (setf open t)
            (return))))
       (when open (line "}"))))
    ;; xsl:copy-of COPIES every node; xsl:sequence keeps its items as
    ;; themselves where they are items of a sequence (XSLT 3.0 §5.7.2 —
    ;; an existing node by identity, an atomic as an atomic) and copies
    ;; them into content elsewhere. Both join adjacent atomic values in
    ;; content with one space (§5.7.1), across instructions — which the
    ;; copy-of arm did not until 2026-09-19 (it printed each atomic as
    ;; its own unseparated text).
    (:copy-of
     ;; (:copy-of SELECT COPY-NAMESPACES TYPE VALIDATION COPY-ACCUMULATORS
     ;; STRIPS). Only SELECT was read until 2026-09-20: import-schema-088 /
     ;; -162 copy with type= and the engine's validation refuses them
     ;; (XTTE1535 / XTTE1540) — reached once the census and ratchet could
     ;; load a stylesheet's schema module. The kernel copies untyped, which
     ;; is what STRIPS asks; the rest are doors.
     ;; STRIPS, the sixth, was taken into an ignored &rest until internal record of 2026-10-29
     ;; S3; it is named and set aside: the kernel copies untyped, which is
     ;; what STRIPS asks, and an untyped copy is all a port without schema
     ;; awareness makes either way.
     (destructuring-bind (select &optional (copy-ns t) type validation copy-accs strips) (cdr instr)
       (declare (ignore strips))
       (unless copy-ns (door "xsl:copy-of with copy-namespaces=\"no\""))
       ;; copy-accumulators="yes": the copy answers with its ORIGIN's
       ;; accumulator values (§11.9.2) — a mapping the kernel's new tree
       ;; does not carry (copy-3003), as fn:snapshot's door says too
       (when copy-accs (door "xsl:copy-of with copy-accumulators=\"yes\""))
       (when type (door "xsl:copy-of with a type"))
       (when validation (door "xsl:copy-of with validation"))
       (line "rt::copy_of(out, &~a);" (expr select))))
    (:xsl-sequence
     (line "rt::sequence(out, &~a);" (expr (second instr))))
    ;; (:try BODY CATCHES ROLLBACK-P) — XSLT 3.0 §6.4. BODY is built as a
    ;; SEQUENCE in a closure, so an error anywhere in it leaves nothing
    ;; behind (the rollback §13.2 gives an xsl:try by default) and the
    ;; items reach `out' only on success. The first catch whose resolved
    ;; errors= patterns (the engine's compiler resolves them) match the
    ;; raised code runs in place; none re-raises. rollback-output="no" is
    ;; a door (its XTDE3530 depends on output already written), as is a
    ;; tail call out of the body — a closure cannot `break' an enclosing
    ;; xsl:iterate's loop.
    (:try
     (destructuring-bind (body catches rollback-p) (cdr instr)
       (unless rollback-p (door "xsl:try with rollback-output=\"no\""))
       (when (ir-mentions-p body '(:break :next-iteration))
         (door "xsl:break or xsl:next-iteration inside xsl:try"))
       (let ((n (incf *for-counter*)))
         (line "{")
         (with-indent
           (line "let try_result_~d: XdmResult<rt::Seq<'d>> = (|| -> XdmResult<rt::Seq<'d>> { Ok(~a) })();"
                 n (sequence-body-expr body))
           (line "match try_result_~d {" n)
           (with-indent
             (line "Ok(items) => rt::sequence(out, &items),")
             (dolist (c catches)
               ;; XSLT-40: the clause declares XSLT 4.0's catch variables too
               ;; (the engine's `:xslt-40' operand, internal record of 2026-12-07): doors here
               (destructuring-bind (tag patterns cbody &optional xslt-40) (check-consumed :operand c)
                 (declare (ignore tag))
                 (line "Err(e) if rt::catch_matches(&e, &[~{~a~^, ~}]) => {"
                       (mapcar #'catch-pattern-rust patterns))
                 (with-indent
                   (let ((code-var (var-name (format nil "Q{~a}code" +err-ns+))))
                     (line "let ~a: rt::Seq<'d> = rt::error_code(&e);" code-var)
                     (line "let _ = &~a;" code-var)
                     (let ((*in-scope-vars* (cons code-var *in-scope-vars*))
                           (*catch-door-vars*
                             (mapcar (lambda (l) (cons (var-name (format nil "Q{~a}~a" +err-ns+ l)) l))
                                     (append '("description" "value" "module" "line-number"
                                               "column-number" "additional")
                                             (and xslt-40 '("stack-trace" "map"))))))
                       (emit-body cbody))))
                 (line "}")))
             (line "Err(e) => return Err(e),"))
           (line "}"))
         (line "}"))))
    ;; (:document BODY BASE-URI TYPE VALIDATION PRESERVE) — XSLT 3.0 §11.4.1:
    ;; a NEW document node whose content is BODY, appended as ONE item (the
    ;; engine's EXEC-DOCUMENT). Where it lands decides what the item
    ;; becomes, which is xsl:sequence's rule: kept as a node at a
    ;; sequence's top level, its CHILDREN copied into an element (§5.7.1 —
    ;; a document node cannot be a child). The body runs in the CALLER's
    ;; output state: §25.2's list of instructions that switch to temporary
    ;; output state does not name xsl:document, so the tree is built under
    ;; *TEMPORARY-STATE-EXPR* as it stands, not under `true'. Validation
    ;; and a type are doors, as everywhere else.
    (:document
     (destructuring-bind (body &optional base-uri type validation preserve) (cdr instr)
       (declare (ignore base-uri))
       (when (or type validation) (door "xsl:document with validation or a type"))
       (when preserve (door "xsl:document under default-validation preserve"))
       (line "rt::sequence(out, &~a);" (temp-tree-expr body))))
    ;; (:conditional-content op…) — a sequence constructor holding an
    ;; xsl:on-empty or xsl:on-non-empty, which XSLT 3.0 §8.4.4 evaluates
    ;; as ONE thing: the ordinary instructions' results decide whether the
    ;; conditional ones run, so the constructor cannot be printed
    ;; instruction by instruction into `out'. Its result R is built as a
    ;; SEQUENCE and emitted at the end the way xsl:sequence would (the
    ;; engine's EXEC-CONDITIONAL-CONTENT), vacuous items included: §5.7.1
    ;; decides what they contribute.
    ;;
    ;; The algorithm's three variables are the three locals: R is
    ;; `cc_result', L is `cc_pending' — references to the on-non-empty
    ;; closures, in source order — and F is `cc_flag'. A pending closure
    ;; is declared at its own source position, so a body reading a
    ;; variable bound by an earlier sibling still compiles; `cc_pending'
    ;; is declared before them and may hold references to values declared
    ;; after it because Vec's Drop does not read its elements.
    (:conditional-content
     (line "{")
     (with-indent
       (line "let mut cc_result: rt::Seq<'d> = Vec::new();")
       (line "let mut cc_pending: Vec<&dyn Fn() -> XdmResult<rt::Seq<'d>>> = Vec::new();")
       (line "let mut cc_flag = false;")
       ;; the constructor is a scope, as EMIT-BODY's is
       (let ((*in-scope-vars* *in-scope-vars*))
         (loop for op in (cdr instr)
               for k from 0
               do (cond
                    ;; a local xsl:variable scopes over the following
                    ;; siblings, conditional ones included (on-empty-105)
                    ((and (consp op) (eq (car op) :variable)) (emit-instruction op))
                    ((and (consp op) (eq (car op) :on-non-empty))
                     (line "let cc_nne~d = || -> XdmResult<rt::Seq<'d>> { Ok(~a) };"
                           k (conditional-op-items op))
                     (line "if cc_flag { cc_result.extend(cc_nne~d()?); } else { cc_pending.push(&cc_nne~d); }" k k))
                    ((and (consp op) (eq (car op) :on-empty))
                     ;; "If F is true, the instruction is ignored.
                     ;; Otherwise, the existing contents of R are
                     ;; DISCARDED, the instruction is evaluated, and its
                     ;; results are appended to R."
                     (line "if !cc_flag { cc_result.clear(); cc_result.extend(~a); }"
                           (conditional-op-items op)))
                    (t
                     (line "rt::cc_ordinary(&mut cc_result, &mut cc_pending, &mut cc_flag, ~a)?;"
                           (sequence-body-expr (list op)))))))
       (line "rt::sequence(out, &cc_result);"))
     (line "}"))
    ;; xsl:sequence with no select: its content is only xsl:fallback,
    ;; which the engine compiles away — the body is what remains.
    (:sequence (emit-body (cdr instr)))
    (:xsl-element
     ;; (:xsl-element NAME-AVT NS-AVT BODY USE-SETS TYPE VALIDATION DEFAULT-NS PRESERVE BINDINGS
     ;;  ELEMENT-BASE INHERIT-NAMESPACES)
     (destructuring-bind (name-avt ns-avt body &optional use-sets type validation default-ns preserve bindings
                                element-base (inherit-namespaces t))
         (cdr instr)
       ;; a parentless element's base URI: nothing this crate reads
       (declare (ignore element-base))
       ;; INHERIT-NAMESPACES, the eleventh slot (XSLT 3.0 §11.7, default yes; the
       ;; engine's since 2026-10-05): until internal record of 2026-10-29 S3 not read, and every
       ;; stylesheet with an xsl:element was an ARG-COUNT-ERROR (623 cases,
       ;; Rust plan-0043 F4). Yes is what this arm prints; no is a door, as
       ;; on a literal result element and xsl:copy.
       (unless inherit-namespaces (door "xsl:element with inherit-namespaces=no"))

       (when type (door "xsl:element with a type"))
       (when validation (door "xsl:element with validation"))
       (when preserve (door "xsl:element under default-validation preserve"))
       (line "{")
       (with-indent
         (line "let name = ~a;" (avt-expr name-avt))
         (line "let ns = ~a;" (if ns-avt (format nil "Some(~a)" (avt-expr ns-avt)) "None::<String>"))
         ;; A prefix in the computed name resolves against the INSTRUCTION's
         ;; in-scope namespaces, which the IR carries (INSTRUCTION-BINDINGS-
         ;; EXPR) — a constant AVT has no expression stamp to read them from
         ;; (namespace-3135: `name="p1:foo"`). The default element namespace
         ;; is the fallback for an UNPREFIXED name (§11.2).
         (line "out.start_element(rt::element_name(&name, ns.as_deref(), ~a, ~a)?);"
               (instruction-bindings-expr bindings)
               (if (and default-ns (plusp (length default-ns))) (format nil "Some(~a)" (rs default-ns)) "None"))
         (attribute-set-call use-sets)
         (emit-body body)
         (line "out.end_element();"))
       (line "}")))
    (:copy
     ;; (:copy USE-SETS (COPY-NAMESPACES . INHERIT) SELECT TYPE VALIDATION BODY PRESERVE)
     (destructuring-bind (use-sets namespaces &optional select type validation body preserve)
         (cdr instr)

       (when select (door "xsl:copy with select"))
       (when type (door "xsl:copy with a type"))
       (when validation (door "xsl:copy with validation"))
       (when preserve (door "xsl:copy under default-validation preserve"))
       (unless (cdr namespaces) (door "xsl:copy with inherit-namespaces=no"))
       (line "{")
       (with-indent
         (line "let copied = focus.node()?;")
         ;; The CONTENT of xsl:copy is used only for an element or a
         ;; document node; for an attribute, text, comment or PI the node is
         ;; copied whole and the content is IGNORED (copy-0401).
         (line "let has_content = matches!(copied.kind(), NodeKind::Element | NodeKind::Document);")
         (line "let opened = rt::copy_shallow(out, copied, ~:[false~;true~]);" (car namespaces))
         ;; A document node copied as an ITEM of a sequence is a new
         ;; document node holding the content (copy-4302); in content it is
         ;; the content alone.
         (line "let new_document = copied.kind() == NodeKind::Document && out.start_document();")
         ;; A copied document node's content, written in place or into the
         ;; document node just begun: an attribute or namespace node at its
         ;; own level is XTDE0420 (XSLT 3.0 §5.7.1; copy-1210, error-0420a).
         (line "if copied.kind() == NodeKind::Document { out.begin_document_content(); }")
         (line "if has_content {")
         (with-indent
           ;; Attribute sets apply to an ELEMENT copy only, before its
           ;; content — a document node takes no attributes.
           (when use-sets
             (line "if copied.kind() == NodeKind::Element {")
             (with-indent (attribute-set-call use-sets))
             (line "}"))
           (emit-body body))
         (line "}")
         (line "if copied.kind() == NodeKind::Document { out.end_document_content(); }")
         (line "if new_document { out.end_document(); }")
         (line "if opened { out.end_element(); }"))
       (line "}")))
    (:source-document
     ;; (:source-document HREF-AVT STREAMABLE VALIDATION TYPE ACCUMULATORS
     ;; ALL-ACCUMULATORS-P BODY ELEMENT-BASE) — the engine's
     ;; COMPILE-XSL-INSTRUCTION, read by position as EXEC-SOURCE-DOCUMENT
     ;; reads it. BODY was taken as (car (last rest)) until internal record of 2026-10-29 S2, and
     ;; ELEMENT-BASE, appended behind it on 2026-10-06, was printed as the
     ;; body: every source-document module printed an empty body, silently
     ;; (Rust plan-0043 F2).
     (destructuring-bind (href-avt streamable validation type accumulators all-accumulators-p
                          body element-base)
         (cdr instr)
       (progn
         ;; streamable="yes" is not refused, for the streamable xsl:mode's
         ;; reason (2026-09-19): streaming decides how the document is read,
         ;; not what the body answers; a body the engine judges not
         ;; streamable is refused statically before the printer sees it;
         ;; accumulators keep their door below.
         streamable
         (when validation (door "xsl:source-document with validation"))
         (when type (door "xsl:source-document with a type"))
         ;; use-accumulators: the engine restricts applicability only for
         ;; the initial match selection's tree (INITIAL-SELECTION-
         ;; ACCUMULATORS), so here, as there, it changes nothing (step 45)
         accumulators
         ;; The href resolves against the STYLESHEET's base URI, which is a
         ;; compile-time fact — so a constant href becomes an absolute path
         ;; here, and a computed one is refused rather than guessed at.
         (let ((href (and (consp href-avt) (eq (car href-avt) :avt)
                          (= (length href-avt) 2) (stringp (second href-avt))
                          (second href-avt))))
           (unless href (door "xsl:source-document with a computed href" href-avt))
           (line "{")
           (with-indent
             ;; §4.3 whitespace stripping applies to EVERY source tree,
             ;; not just the principal one (si-lre-904 strips `*' and
             ;; reads its document through xsl:source-document).
             ;; *ARENA-EXPR* / *ACC-RESTRICT-EXPR*, not `g.': in a global's
             ;; initializer `globals()' has no `g' (accumulator-031, internal record of 2026-10-29 S4)
             (line "let loaded = strip_source(rt::load_document(~a, ~a)?, ~a);"
                   (path-literal (source-document-path (or href "") element-base))
                   *arena-expr* *arena-expr*)
             (line "let focus = rt::Focus::of_node(loaded.root_ref());")
             ;; §18.2.2: the accumulators applicable to this tree are those
             ;; use-accumulators names — none by default (error-3362a/b);
             ;; in force for the body, as the engine binds them
             (when *accumulators*
               (line "~a.borrow_mut().push((loaded as *const Document as usize, ~a));"
                     *acc-restrict-expr*
                     (if all-accumulators-p
                         "rt::AccApplicable::All"
                         (format nil "rt::AccApplicable::Only(&[~{~d~^, ~}])"
                                 (loop for name in accumulators
                                       for row = (find-if (lambda (r)
                                                            (and (symbolp name)
                                                                 (equal (first r) (or (cl-xml-vocabularies/eqname:name-uri name) ""))
                                                                 (equal (second r) (symbol-name name))))
                                                          *accumulators*)
                                       when row collect (third row))))))
             (let ((*current-rule* nil)) (emit-body body))
             (when *accumulators*
               (line "~a.borrow_mut().pop();" *acc-restrict-expr*)))
           (line "}")))))
    (:call-template
     ;; (:call-template NAME WITH-PARAMS) — each with-param
     ;; (NAME SOURCE TUNNEL-P AS), evaluated in the CALLER's focus and
     ;; scope (exec-call-template), then matched to the callee's declared
     ;; parameters by name; one it does not declare is evaluated and
     ;; dropped. The codes are the call site's: XTSE0650 for no such
     ;; template, XTSE0690 for a required parameter left out — raised
     ;; where the engine raises them, at the call.
     (destructuring-bind (tname with-params &rest rest) (cdr instr)
       (declare (ignore rest))
       (when *in-globals* (door "xsl:call-template in a global's body"))
       (let ((row (find tname *named-templates* :key #'first)))
         (line "{")
         (with-indent
           (loop for (wname source tunnel-p as) in with-params for k from 0
                 do (progn wname tunnel-p)
                    (line "let w~d: rt::Seq<'d> = ~a;" k
                          (as-convert-expr
                           (case (and (consp source) (car source))
                             (:xpath (expr (second source)))
                             ;; (:body . BODY): a temporary tree, or the
                             ;; constructed sequence when the with-param
                             ;; declares an `as`.
                             (:body (body-value-expr (cdr source) as))
                             (t (door "an xsl:with-param with a sequence constructor" wname)))
                           as "XTTE0590")))
           (cond
             ((null row)
              (line "return Err(XdmError::new(\"XTSE0650\", ~a));"
                    (rs (format nil "no template named ~a" (clark-name tname)))))
             (t
              (let* ((params (cl-xml-vocabularies/xslt::xslt-template-params (third row)))
                     ;; A TUNNEL with-param joins the tunnel set, not the
                     ;; callee's argument list; a tunnel PARAMETER of the
                     ;; callee reads that set rather than an argument
                     ;; (§10.1.3).
                     (tunnels (loop for (wname nil tunnel-p nil) in with-params for k from 0
                                    when tunnel-p
                                      collect (format nil "(~a, w~d)" (rs (clark-name wname)) k)))
                     (texpr (if tunnels
                                (format nil "&rt::overlay_params(tunnel, &[~{~a~^, ~}])" tunnels)
                                "tunnel"))
                     (args (loop for p in params
                                 for k = (position-if (lambda (w)
                                                        (and (eq (first w) (second p)) (not (third w))))
                                                      with-params)
                                 collect (cond ((sixth p) "None")
                                               (k (format nil "Some(w~d)" k))
                                               ((and (fourth p) (null (third p))) :missing)
                                               (t "None")))))
                (if (member :missing args)
                    (line "return Err(XdmError::new(\"XTSE0690\", \"a required parameter is not supplied\"));")
                    (line "n~d(g, ~a, &focus, out, ~a~{, ~a~})?;"
                          (second row) (current-mode-expr) texpr args))))))
         (line "}"))))
    (:xsl-number (emit-xsl-number instr))
    ;; (:for-each-group SELECT MODE SPEC SORTS BODY COLLATION COMPOSITE) —
    ;; XSLT 3.0 §14, the engine's FORM-GROUPS: the groups (rt::group_*),
    ;; then BODY once per group with its first item as the focus, the
    ;; group's position among the groups, and current-group() /
    ;; current-grouping-key() as the body's locals. A sort of the GROUPS
    ;; and a collation other than codepoint are doors.
    (:for-each-group
     (destructuring-bind (select mode spec sorts body &optional collation composite &rest rest) (cdr instr)
       (declare (ignore rest))
       (when sorts (door "xsl:for-each-group with xsl:sort"))
       (unless (or (null collation)
                   (equal collation "http://www.w3.org/2005/xpath-functions/collation/codepoint"))
         (door "xsl:for-each-group with a collation" collation))
       (when (and *in-globals* (member mode '(:group-starting-with :group-ending-with)))
         (door "xsl:for-each-group with a pattern in a global's body"))
       (line "{")
       (with-indent
         (line "let groups = ~a;"
               (let ((population (expr select)))
                 (ecase mode
                   ((:group-by :group-adjacent)
                    (format nil "rt::~(~a~)(~a, |focus: &rt::Focus<'d>| -> XdmResult<rt::Seq<'d>> { Ok(~a) }, ~:[false~;true~])?"
                            (if (eq mode :group-by) "group_by" "group_adjacent")
                            population (let ((*group-scope* nil)) (expr spec)) composite))
                   ((:group-starting-with :group-ending-with)
                    (format nil "rt::~a(~a, |i: &rt::Item<'d>| -> XdmResult<bool> { ~a(g, i) })?"
                            (if (eq mode :group-starting-with) "group_starting_with" "group_ending_with")
                            population (aux-matcher spec))))))
         (line "let size = groups.len();")
         (line "for (i, group) in groups.into_iter().enumerate() {")
         (with-indent
           (line "let current_group: rt::Seq<'d> = group.items;")
           (line "let current_grouping_key: rt::Seq<'d> = group.key;")
           (line "let _ = (&current_group, &current_grouping_key);")
           (line "let focus = rt::Focus { item: Some(current_group[0].clone()), position: i + 1, size };")
           (let ((*group-scope* (if (member mode '(:group-by :group-adjacent)) :keyed t))
                 (*current-rule* nil))
             (emit-body body)))
         (line "}"))
       (line "}")))
    ;; (:result-document HREF FORMAT METHOD BODY VALIDATION TYPE SER FORMAT-AVT
    ;; NAMESPACES CHARACTER-MAPS …) — XSLT 3.0 §25.1, the engine's
    ;; EXEC-RESULT-DOCUMENT: XTDE1480 in TEMPORARY output state (the
    ;; builder's own, §25.2) before anything; an empty href is the PRINCIPAL
    ;; result, the body written where it stands; any other href a SECONDARY
    ;; result — claimed (XTDE1490 for a second at one href), the body built
    ;; and checked, its tree not part of the principal output the tier
    ;; produces. An output definition of its own (format, method, any
    ;; serialization attribute), validation, a type or character maps are
    ;; doors.
    (:result-document
     ;; (:result-document HREF-AVT FORMAT METHOD BODY VALIDATION TYPE SER
     ;;  FORMAT-AVT NAMESPACES CHARACTER-MAPS PARAMETER-DOCUMENT-BASE). The
     ;; last, the instruction's base URI against which a relative
     ;; parameter-document resolves, went into an ignored &rest until
     ;; internal record of 2026-10-29 S3; it is named and set aside, since a parameter-document
     ;; in SER is a door (RESULT-DOCUMENT-PARAMS).
     (destructuring-bind (href-avt fmt method body &optional validation type ser format-avt ns cmaps
                                   parameter-document-base)
         (cdr instr)
       (declare (ignore ns parameter-document-base))
       (when (or fmt format-avt) (door "xsl:result-document with format" fmt))
       ;; Serialization attributes describe how THAT result document is
       ;; serialized. A SECONDARY result (a non-empty href) is built and
       ;; checked here and its tree goes no further — this tier writes no
       ;; files — so its own method, indent or declaration cannot change
       ;; what the transform produces. On the PRINCIPAL result (an empty
       ;; href) they override the stylesheet's xsl:output for the output
       ;; this crate's fixed OUTPUT constant describes, which the printer
       ;; cannot express: still a door.
       (let ((principal (or (null href-avt)
                            (and (every #'stringp (cdr href-avt))
                                 (string= (apply #'concatenate 'string (cdr href-avt)) "")))))
         (when (and (or method ser) principal)
           ;; …but on the PRINCIPAL result they ARE the output definition
           ;; for what this crate produces: the stylesheet's, overridden
           ;; (§25.1). The transform carries the effective parameters out
           ;; through `g.ser', which its caller serializes with — so the
           ;; override is expressible after all, for the parameters the
           ;; kernel's serializer has. The rest stay doors, by name.
           (line "*g.ser.borrow_mut() = ~a;" (result-document-params method ser))))
       (when (or validation type) (door "xsl:result-document with validation or a type"))
       (when cmaps (door "xsl:result-document with character maps"))
       (line "{")
       (with-indent
         (line "if out.is_temporary() { return Err(XdmError::new(\"XTDE1480\", \"xsl:result-document evaluated in temporary output state\")); }")
         (cond
           ;; A global's value is always temporary output state, and
           ;; globals() has no `g' to claim an href against.
           (*in-globals* nil)
           ((or (null href-avt)
                (and (every #'stringp (cdr href-avt))
                     (string= (apply #'concatenate 'string (cdr href-avt)) "")))
            ;; the result's document node: XTDE0420 at its own level, as the
            ;; engine's %EXEC-PRINCIPAL-RESULT-DOCUMENT binds it
            (line "out.begin_document_content();")
            (emit-body body)
            (line "out.end_document_content();"))
           (t
            (flet ((secondary ()
                     (line "rt::claim_href(&g.result_hrefs, &href)?;")
                     (line "let mut secondary = Builder::new();")
                     (line "{")
                     (with-indent
                       (line "let out = &mut secondary;")
                       (line "out.begin_document_content();")
                       (emit-body body))
                     (line "}")
                     (line "secondary.check()?;")))
              (line "let href: String = ~a;" (avt-expr href-avt))
              (if (every #'stringp (cdr href-avt))
                  (secondary)
                  (progn
                    (line "if href.is_empty() {")
                    (with-indent
                      (line "out.begin_document_content();")
                      (emit-body body)
                      (line "out.end_document_content();"))
                    (line "} else {")
                    (with-indent (secondary))
                    (line "}")))))))
       (line "}")))
    ;; (:xsl-message SELECT TERMINATE-AVT BODY ERROR-CODE) — XSLT 3.0 §23.1,
    ;; the engine's EXEC-XSL-MESSAGE: terminate first (yes/no, XTDE0030),
    ;; then the message — a new document whose content is SELECT copied then
    ;; BODY, so an error inside it is raised — written to stderr; the
    ;; result is empty. terminate=yes then raises XTMM9000. A named
    ;; error-code is a door: the kernel's errors carry a code string, not
    ;; the QName the engine raises.
    (:xsl-message
     (destructuring-bind (select terminate body &optional error-code) (cdr instr)
       (when error-code (door "xsl:message with error-code" error-code))
       (line "{")
       (with-indent
         (line "let terminate: bool = ~a;"
               (if terminate
                   (format nil "rt::yes_no(&~a, \"xsl:message terminate\")?" (avt-expr terminate))
                   "false"))
         (line "let message: rt::Seq<'d> = ~a;"
               (temp-tree-expr (if select (cons (list :copy-of select) body) body) nil nil))
         (line "let text = rt::simple_content(&message, \"\")?;")
         (line "eprintln!(\"[xsl:message] {}\", text);")
         (line "if terminate { return Err(XdmError::new(\"XTMM9000\", text)); }"))
       (line "}")))
    (t (door (format nil "the ~(~s~) instruction" (car instr)) instr))))

;;; ===================================================================
;;; Patterns and templates
;;; ===================================================================

(defun pattern-plist-get (step key) (getf step key))

(defun kind-test-rust (raw source)
  "The Rust `rt::KindTest` for a KIND TEST — `(:kind-test KIND ARG TYPE)` as
   the parser writes it, in a pattern, a path step or a sequence type
   alike. An element() or attribute() name is resolved as a name test is —
   the default element namespace for an element, none for an attribute.
   The TYPE annotation is honoured only where it cannot fail on the
   untyped trees the kernel holds: element(…, xs:untyped | xs:anyType),
   attribute(…, xs:untypedAtomic | xs:anySimpleType | xs:anyAtomicType).
   Any other type — which would match nothing here, or a schema's nodes —
   is refused by name; until 2026-09-19 a pattern ignored it and
   `element(*, xs:date)` matched every element. schema-element() and
   document-node(inner) are refused by name too."
  (labels ((name-test (uri local)
             (if (or (null uri) (string= uri ""))
                 (format nil "rt::NameTest::Local(~a)" (rs local))
                 (format nil "rt::NameTest::Q(~a, ~a)" (rs uri) (rs local))))
           (resolve (prefix)
             (or (cdr (assoc prefix *in-scope-namespaces* :test #'equal))
                 (and (equal prefix "xml") "http://www.w3.org/XML/1998/namespace")))
           (kind-name (name element-p)
             ;; NIL (element()), * (element(*)), ("local"), (:qname prefix local).
             (cond ((null name) "None")
                   ((and (symbolp name) (string= (symbol-name name) "*")) "Some(rt::NameTest::Any)")
                   ((and (consp name) (stringp (car name)) (null (cdr name)))
                    (format nil "Some(~a)" (name-test (if element-p *default-element-namespace* "") (car name))))
                   ((and (consp name) (eq (car name) :qname))
                    (let ((uri (resolve (second name))))
                      (unless uri (door "a kind test with an unbound prefix" name))
                      (format nil "Some(~a)" (name-test uri (third name)))))
                   (t (door "a kind test with a type name" name) "None")))
           (type-ok (type element-p)
             ;; TYPE: NIL or (:qname prefix local) — an XSD type that every
             ;; untyped node of this kind has.
             (or (null type)
                 (and (consp type) (eq (car type) :qname)
                      (equal (resolve (second type)) "http://www.w3.org/2001/XMLSchema")
                      (member (third type)
                              (if element-p '("untyped" "anyType")
                                  '("untypedAtomic" "anySimpleType" "anyAtomicType"))
                              :test #'string=)))))
    (let ((k (and (consp raw) (second raw)))
          (arg (and (consp raw) (third raw)))
          (type (and (consp raw) (fourth raw))))
      (case k
        (:node "rt::KindTest::AnyNode")
        (:text "rt::KindTest::Text")
        (:comment "rt::KindTest::Comment")
        (:processing-instruction
         (if arg (format nil "rt::KindTest::Pi(Some(~a))" (rs arg)) "rt::KindTest::Pi(None)"))
        ((:element :attribute)
         (unless (type-ok type (eq k :element))
           (door (format nil "~(~a~)() with the type ~a" k (if (consp type) (third type) type)) raw))
         (format nil "rt::KindTest::~:[Attribute~;Element~](~a)" (eq k :element) (kind-name arg (eq k :element))))
        (:document-node
         (when arg (door "document-node() with an inner test" raw))
         "rt::KindTest::DocumentNode")
        (t (door (format nil "a ~(~a~) kind test" k) source)
           "rt::KindTest::AnyNode")))))

(defun pattern-step-test (step source &optional (axis :child))
  "The Rust `rt::StepTest` for a pattern STEP: a name test (`a`, `*`,
   `p:*`, `*:a` — the compiler's :qname / :wildcard / :ns-wildcard) or a
   node KIND test (`text()`, `element(foo)`, …, KIND-TEST-RUST's)."
  (flet ((name-test (uri local)
           (if (or (null uri) (string= uri ""))
               (format nil "rt::NameTest::Local(~a)" (rs local))
               (format nil "rt::NameTest::Q(~a, ~a)" (rs uri) (rs local)))))
    (let ((kind (pattern-plist-get step :test-kind))
          (raw (pattern-plist-get step :raw-test))
          (resolved (pattern-plist-get step :resolved-name)))
      (case kind
        (:qname
         ;; An UNPREFIXED name on the ATTRIBUTE axis is in NO namespace,
         ;; whatever the default element namespace is — the step's
         ;; :resolved-name carries that default, and taking it made
         ;; `match="@test"` test `Q{the-default}test`, so the template
         ;; never fired and the built-in rule copied the value instead
         ;; (conflict-resolution-0703).
         (format nil "rt::StepTest::Name(~a)"
                 (if (and (eq axis :attribute) (stringp raw))
                     (name-test "" raw)
                     (name-test (car resolved) (cdr resolved)))))
        (:wildcard "rt::StepTest::Name(rt::NameTest::Any)")
        (:ns-wildcard
         (cond ((and (consp raw) (eq (car raw) :wildcard-local))
                ;; `*:local` — any namespace.
                (format nil "rt::StepTest::Name(rt::NameTest::LocalAny(~a))" (rs (second raw))))
               ((and (consp raw) (eq (car raw) :namespace))
                (let ((uri (or (cdr (assoc (second raw) *in-scope-namespaces* :test #'equal))
                               (and (equal (second raw) "xml") "http://www.w3.org/XML/1998/namespace"))))
                  (unless uri (door "a namespace wildcard with an unbound prefix" raw))
                  (format nil "rt::StepTest::Name(rt::NameTest::Namespace(~a))" (rs (or uri "")))))
               (t (door "a namespace wildcard" raw) "rt::StepTest::Name(rt::NameTest::Any)")))
        (:kind (format nil "rt::StepTest::Kind(~a)" (kind-test-rust raw source)))
        (t (door (format nil "a pattern step with test kind ~(~s~)" kind) source)
           "rt::StepTest::Name(rt::NameTest::Any)")))))

(defun emit-pattern-matcher (index pattern &optional (fn-name (format nil "t~d_matches" index)))
  "fn FN-NAME<'d>(g, node) -> XdmResult<bool> — tN_matches for template N,
   or a key's / xsl:number's pattern under its own name — from the pattern's
   DECLARED slots (axis, test kind, resolved name, connector, predicate
   IR) — never the compiled test closure.

   `/` is the document node. A path pattern — one step or many, relative
   or absolute, `//` between steps — prints one closure per step (its
   name test and predicates over a candidate node) and hands them to
   `rt::matches_path`, which walks them as the engine's
   MATCH-PATTERN-ON-NODE does. The innermost step keeps the single-step
   test the first printer used (`rt::matches_child_element`); an outer
   step's place is fixed by the walk, so it tests the element and name.
   Refused by name: a pattern the engine matches FORWARD (its
   FORWARD-IR — positional predicates below `//`, a mid-path self step,
   except/intersect), a step on any axis but child (the connector
   aside), a test that is not a name or `*`."
  ;; A pattern's predicates are NOT stamped as an expression's are: the
  ;; pattern carries its static context in a slot, (NAMESPACES . DEFAULT
  ;; ELEMENT NAMESPACE), which the engine binds around matching
  ;; (%CALL-IN-PATTERN-STATIC-CONTEXT) — NIL namespaces meaning the
  ;; stylesheet's, a pattern with no context keeping the one in force.
  ;; Bound here the same way, so a comparison in a predicate prints its
  ;; namespace table (STATIC-NS-REF; corpus/catalog.xsl's
  ;; `book[@price = 0]' found it, step 41).
  (let ((context (and (typep pattern 'cl-xml-vocabularies/xslt::pattern)
                      (cl-xml-vocabularies/xslt::pattern-static-context pattern))))
    (when (and context (not (eq context *pattern-static-context*)))
      (return-from emit-pattern-matcher
        (let ((*pattern-static-context* context)
              (*in-scope-namespaces* (or (car context) *stylesheet-static-namespaces*))
              (*namespaces-stamped* t)
              (*default-element-namespace* (cdr context)))
          (emit-pattern-matcher index pattern fn-name)))))
  ;; A union pattern (`a | b`) is a different struct; one door, and the
  ;; matcher still prints so the census keeps walking.
  ;; A union pattern (`a | b`, XSLT 3.0 §5.5.2): an item matches when
  ;; ANY branch does — the engine's PATTERN-MATCHES-P over PATTERN-UNION-
  ;; BRANCHES, which stops at the first. A TEMPLATE rule's top-level union
  ;; never arrives here whole: the compiler splits it into one rule per
  ;; alternative (EXPAND-UNION-TEMPLATE), because each alternative takes
  ;; its own default priority. What does arrive is an alternative that
  ;; compiled to a union by distribution — `(a|*)[@id]', `*/(a|b)', one
  ;; rule (XSLT 3.0 §6.5; internal record of 2026-12-01) — and the union a key's match=, xsl:number's
  ;; count= / from=, or an accumulator rule names — where priority means
  ;; nothing and `any branch' is the whole rule. Each branch prints as its
  ;; own matcher, so a branch the printer cannot carry is refused BY NAME
  ;; rather than the whole union by shape.
  (when (typep pattern 'cl-xml-vocabularies/xslt::pattern-union)
    (let* ((branches (cl-xml-vocabularies/xslt::pattern-union-branches pattern))
           (names (loop for k from 0 below (length branches)
                        collect (format nil "~a_u~d" fn-name k))))
      (line "fn ~a<'d>(g: &Globals<'d>, item: &Item<'d>) -> XdmResult<bool> {" fn-name)
      ;; `||' short-circuits as SOME does: a later branch is not asked
      (with-indent (line "Ok(~{~a(g, item)?~^ || ~})" names))
      (line "}")
      (line "")
      (loop for b in branches for nm in names
            do (emit-pattern-matcher index b nm)))
    (return-from emit-pattern-matcher nil))
  (unless (typep pattern 'cl-xml-vocabularies/xslt::pattern)
    (door (format nil "a pattern of kind ~(~a~)" (type-of pattern)) (type-of pattern))
    (line "fn ~a<'d>(g: &Globals<'d>, item: &Item<'d>) -> XdmResult<bool> { todo!(\"door\") }" fn-name)
    (line "")
    (return-from emit-pattern-matcher nil))
  (let* ((steps (cl-xml-vocabularies/xslt::pattern-steps pattern))
         (absolute (cl-xml-vocabularies/xslt::pattern-absolute-p pattern))
         (source (cl-xml-vocabularies/xslt::pattern-source pattern))
         ;; A pattern's predicate IR carries no stamp; the engine keeps
         ;; its static context on the pattern (STATIC-CONTEXT, bound at
         ;; match time), so the printer binds it here the same way.
         (context (cl-xml-vocabularies/xslt::pattern-static-context pattern))
         (*in-pattern* t)
         (*in-scope-namespaces* (if context (car context) *in-scope-namespaces*))
         (*default-element-namespace* (if context (cdr context) *default-element-namespace*)))
    ;; `.` and `.[p]` (XSLT 3.0 §5.5.2): matches ANY item satisfying the
    ;; predicates, each evaluated with that item as the context item at
    ;; position and size 1 — not among the siblings a step selected,
    ;; which is what makes the pattern applicable to an atomic value.
    ;; The dispatcher this printer emits carries NodeRef, so what
    ;; reaches here is always a node; an xsl:apply-templates over
    ;; non-nodes is a door of its own, upstream.
    (when (cl-xml-vocabularies/xslt::pattern-context-item-p pattern)
      (let ((preds (cl-xml-vocabularies/xslt::pattern-context-item-preds pattern)))
        (line "fn ~a<'d>(g: &Globals<'d>, item: &Item<'d>) -> XdmResult<bool> {" fn-name)
        (with-indent
          (emit-global-prelude)
          (cond
            ((null preds) (line "Ok(true)"))
            (t
             (line "let preds: [&dyn Fn(&rt::Focus<'d>) -> XdmResult<rt::Seq<'d>>; ~d] = [" (length preds))
             (with-indent
               (dolist (p preds)
                 (line "&|focus: &rt::Focus<'d>| -> XdmResult<rt::Seq<'d>> { Ok(~a) }," (expr p))))
             (line "];")
             (line "rt::context_item_predicates_match(item, &preds)"))))
        (line "}")
        (line ""))
      (return-from emit-pattern-matcher nil))
    ;; PATTERN-VARIABLE (`$v`), -ANCHORED (`doc(…)//a`) and -COMBINATION
    ;; (except / intersect) all :include PATTERN too, so TYPEP admitted
    ;; them — and an anchored pattern's STEPS would have been matched as a
    ;; plain path from any root. Each is its own door.
    (unless (eq (type-of pattern) 'cl-xml-vocabularies/xslt::pattern)
      (door (format nil "a ~(~a~)" (type-of pattern)) source))
    (when (cl-xml-vocabularies/xslt::pattern-forward-ir pattern)
      (door "a pattern the engine matches forward" source))
    (line "fn ~a<'d>(g: &Globals<'d>, item: &Item<'d>) -> XdmResult<bool> {" fn-name)
    (with-indent
      (emit-global-prelude)
      ;; Every pattern but `.` is a question about a NODE, and XSLT 3.0
      ;; §5.5.3 answers it for any other item with "does not match" —
      ;; not an error. One destructure here, so the step closures below
      ;; keep the NodeRef they were written for.
      (line "let node: NodeRef<'d> = match item { Item::Node(n) => *n, _ => return Ok(false) };")
      (cond
        ((and absolute (null steps))
         (line "Ok(node.kind() == NodeKind::Document)"))
        ((null steps)
         (door "a relative pattern with no steps" source)
         (line "Ok(false)"))
        (t
         (let ((names '()))
           (loop for step in steps for k from 0
                 for innermost = (= k (1- (length steps)))
                 do (if (pattern-plist-get step :connector)
                        (progn
                          (when (pattern-plist-get step :predicates)
                            (door "a `//` connector with predicates" source))
                          (push "rt::PatternStep::Connector" names))
                        (let* ((axis (pattern-plist-get step :axis))
                               (predicates (pattern-plist-get step :predicates))
                               (test (pattern-step-test step source (pattern-plist-get step :axis)))
                               (rust-axis (case axis
                                            (:child "rt::StepAxis::Child")
                                            (:attribute "rt::StepAxis::Attribute")
                                            (:self "rt::StepAxis::SelfAxis")
                                            (t (door (format nil "a pattern on the ~(~a~) axis" axis) source)
                                               "rt::StepAxis::Child"))))
                          (line "let s~d = |node: NodeRef<'d>| -> XdmResult<bool> {" k)
                          (with-indent
                            (line "if !~a {"
                                  (if innermost
                                      (format nil "rt::matches_step(node, ~a, ~a)" rust-axis test)
                                      (format nil "rt::matches_outer(node, ~a)" test)))
                            (with-indent (line "return Ok(false);"))
                            (line "}")
                            (when predicates
                              ;; Each predicate renumbers the survivors of the
                              ;; last (match-021), so the sibling walk and the
                              ;; filtering live in one runtime helper.
                              (line "let preds: [&dyn Fn(&rt::Focus<'d>) -> XdmResult<rt::Seq<'d>>; ~d] = [" (length predicates))
                              (with-indent
                                (dolist (p predicates)
                                  (line "&|focus: &rt::Focus<'d>| -> XdmResult<rt::Seq<'d>> { Ok(~a) }," (expr p))))
                              (line "];")
                              (line "return rt::pattern_predicates_match(node, ~a, ~a, &preds);" rust-axis test))
                            (line "Ok(true)"))
                          (line "};")
                          (push (format nil "rt::PatternStep::Step(&s~d)" k) names))))
           (line "rt::matches_path(node, &[~{~a~^, ~}], ~:[false~;true~])" (nreverse names) absolute)))))
    (line "}")
    (line "")))

(defun template-order (templates)
  "Templates in conflict-resolution order as (INDEX . TEMPLATE): the
   engine's own TEMPLATE-BETTER-P — import precedence, then priority,
   then document order (XSLT 3.0 §6.4). Until 2026-09-20 this was priority
   alone, the later list position winning a tie: invisible while no
   multi-module stylesheet reached the printer (the census and ratchet
   could not load one), wrong the moment an imported rule outranks by
   priority a rule of the importer's."
  (stable-sort (loop for tp in templates for i from 0 collect (cons i tp))
               #'cl-xml-vocabularies/xslt::template-better-p :key #'cdr))

(defun mode-rules (mode templates)
  "MODE's template rules — its own and those in mode #all — in
   conflict-resolution order, as (INDEX . TEMPLATE) with INDEX the rule's
   position in TEMPLATES (its `tN` function)."
  (mapcar (lambda (e) (cons (position (cdr e) templates) (cdr e)))
          (template-order
           (remove-if-not (lambda (tp)
                            (let ((m (cl-xml-vocabularies/xslt::xslt-template-mode tp)))
                              (or (eq m mode) (eq m :all))))
                          templates))))

(defun package-doors (compiled templates)
  "Refuse the parts of an xsl:package this printer cannot carry, and only
   those. A package that USES another package brings that package's
   components in — each carrying it as its HOME (a global its sixth
   element), which is how CHECK-VARIABLE-REFERENCES tells them apart — and
   with them xsl:override, xsl:original and per-package decimal formats,
   keys and accumulators: refused. An ABSTRACT component makes the package
   non-executable (XTSE3080). What remains — a named package with
   visibility declarations and xsl:expose, run on its own — is an ordinary
   stylesheet with a name, which is 85 of the 89 the blanket door held
   (2026-09-20)."
  (let ((visibility (slot-value compiled 'cl-xml-vocabularies/xslt::visibility))
        (fns (slot-value compiled 'cl-xml-vocabularies/xslt::user-functions)))
    (when (hash-table-p visibility)
      (maphash (lambda (k v)
                 (when (eq v :abstract)
                   (door (format nil "xsl:package with an abstract component") k)))
               visibility))
    (flet ((foreign (home) (and home (not (eq home :using-package-root)))))
      (when (or (some (lambda (tp) (foreign (cl-xml-vocabularies/xslt::xslt-template-home tp))) templates)
                (and (hash-table-p fns)
                     (block scan
                       (maphash (lambda (k fn) (declare (ignore k))
                                  (when (and (cl-xml-vocabularies/xslt::xslt-function-p fn)
                                             (foreign (cl-xml-vocabularies/xslt::xslt-function-home fn)))
                                    (return-from scan t)))
                                fns)
                       nil))
                (some #'sixth (slot-value compiled 'cl-xml-vocabularies/xslt::globals)))
        (door "xsl:package that uses another package")))))

(defun attribute-set-table (compiled)
  "*ATTRIBUTE-SETS* for COMPILED: each declared attribute-set name to the
   `asN' function that writes its attributes, in a stable order (the
   engine's table is a hash, and a printed crate must not depend on its
   iteration order)."
  (let ((table (slot-value compiled 'cl-xml-vocabularies/xslt::attribute-sets))
        (names '()))
    (when (hash-table-p table)
      (maphash (lambda (k v) (declare (ignore v)) (push k names)) table))
    (loop for name in (sort names #'string< :key #'clark-name)
          for i from 0
          collect (cons name (format nil "as~d" i)))))

(defun attribute-set-call (names)
  "The calls that apply NAMES' attribute sets to the element being built,
   in order — earlier sets first, so later ones override (§10.2). A name
   the table does not hold is XTSE0710, a static error the engine raises,
   so it is refused here rather than printed."
  ;; An attribute set's function takes `g' — its attributes may read a
  ;; global — and `globals()' runs before `g' exists, so a global's body
  ;; cannot call one: refused BY NAME, as apply-templates and fn:key are
  ;; there. Reached for the first time when xsl:document opened a global
  ;; `<xsl:variable as="document-node()"><xsl:document><a
  ;; xsl:use-attribute-sets=…>' (xsl-document-0604, 2026-09-23) — until
  ;; then the printer had never walked such a body, and the crate did not
  ;; build.
  (when (and names *in-globals*)
    (door "use-attribute-sets in a global's body")
    (return-from attribute-set-call nil))
  (dolist (n names)
    (let ((entry (assoc n *attribute-sets* :test #'eq)))
      (if entry
          (line "~a(g, &focus, out)?;" (cdr entry))
          (door "a use-attribute-sets naming an attribute set this stylesheet does not declare" n)))))

(defun emit-attribute-sets (compiled)
  "One function per attribute set: its use-attribute-sets chain first, then
   its own xsl:attribute instructions, and each DECLARATION of the name in
   the §10.2 merge order the engine's table already holds (increasing
   import precedence, then declaration order) — so a later declaration's
   attributes override an earlier one's. A cycle is no static error: the
   engine raises XSLT 3.0's circularity XTDE0640 when such a set is
   evaluated, whatever the declared version, and no XTSE0720 (decision
   2394, internal record of 2026-12-11; the port's route A the same, internal record of 2026-12-11); the printer
   refuses one rather than printing functions that recurse for ever."
  (let ((table (slot-value compiled 'cl-xml-vocabularies/xslt::attribute-sets)))
    (labels ((decls-of (n) (and (hash-table-p table) (gethash n table)))
             (reaches (from target seen)
               (dolist (d (decls-of from) nil)
                 (dolist (u (cl-xml-vocabularies/xslt::xslt-attribute-set-use-sets d))
                   (when (or (eq u target)
                             (and (not (member u seen :test #'eq))
                                  (reaches u target (cons u seen))))
                     (return-from reaches t))))))
      (dolist (entry *attribute-sets*)
        (destructuring-bind (name . ident) entry
          (when (reaches name name (list name))
            (door "a circular xsl:attribute-set" name))
          (setf *in-scope-vars* nil)      ; an attribute set sees the globals only
          (line "/// xsl:attribute-set `~a'." (clark-name name))
          (line "fn ~a<'d>(g: &Globals<'d>, focus: &rt::Focus<'d>, out: &mut Builder) -> XdmResult<()> {" ident)
          (with-indent
            ;; As a template body: the focus as a VALUE (every instruction
            ;; prints `&focus'), and the globals in scope — an attribute's
            ;; value is an expression like any other, and reaches them
            ;; (attribute-set-1802's `$foo').
            (line "let focus = focus.clone();")
            (line "let _ = (g, &focus);")
            ;; …and inside an attribute set (§10.1.3).
            (line "let tunnel: &rt::Params<'d> = &[];")
            (line "let _ = tunnel;")
            (emit-global-prelude)
            (dolist (d (decls-of name))
              (attribute-set-call (cl-xml-vocabularies/xslt::xslt-attribute-set-use-sets d))
              (dolist (a (cl-xml-vocabularies/xslt::xslt-attribute-set-attrs d))
                (emit-instruction a)))
            (line "Ok(())"))
          (line "}")
          (line ""))))))

;;; ===================================================================
;;; The crate
;;; ===================================================================

(defun clark-name (sym)
  "`Q{uri}local` for a component name symbol — the spelling the printed
   `call_template` entry point matches."
  (format nil "Q{~a}~a" (or (cl-xml-vocabularies/eqname:name-uri sym) "") (symbol-name sym)))

(defun template-param-args (params)
  "The Rust parameter list after `out` for a template declaring PARAMS:
   one `Option<rt::Seq<'d>>` per xsl:param, in declaration order — None
   is `not supplied`, which the callee turns into the default."
  (format nil "~{, p~d: Option<rt::Seq<'d>>~}" (loop for i from 0 below (length params) collect i)))

(defun sequence-body-expr (body)
  "A Rust `Seq<'d>` for a sequence constructor under an `as=`: SEQUENCE
   semantics (XSLT 3.0 §9.3) — the value is what the constructor
   PRODUCES, not a temporary tree wrapping it. The body is written into a
   fresh Builder as for a tree, but the ITEMS are the document's children,
   so `<xsl:variable as=\"text()\"><xsl:value-of …/>` binds the text node
   itself (select-2303) and `as=\"element()*\"` over three LREs binds three
   elements. The tree still lives in the arena: the items are nodes in it.
   An xsl:sequence at the top level keeps its items AS THEMSELVES — atomic
   values, and existing nodes by identity — which the builder records in
   order beside the nodes it makes (`finish_items`, 2026-09-19)."
  (let* ((pad (make-string (* 4 (1+ *indent*)) :initial-element #\Space))
         (lines (with-output-to-string (*out*)
                  (let ((*indent* (+ 2 *indent*))) (emit-body body)))))
    (concatenate 'string
                 "{" (string #\Newline)
                 pad "let mut tree = Builder::new();" (string #\Newline)
                 pad "tree.set_sequence_mode(true);" (string #\Newline)
                 pad "tree.set_temporary(" *temporary-state-expr* ");" (string #\Newline)
                 pad "{" (string #\Newline)
                 pad "    let out = &mut tree;" (string #\Newline)
                 lines
                 pad "}" (string #\Newline)
                 pad "tree.finish_items(" *arena-expr* ", " *source-expr* ")?" (string #\Newline)
                 (make-string (* 4 *indent*) :initial-element #\Space) "}")))

(defun body-value-expr (body as-type &optional base-uri)
  "The value a sequence constructor BODY binds: a TEMPORARY TREE when no
   `as` is declared, the constructed SEQUENCE when one is (XSLT 3.0 §9.3 —
   the two readings of the same body, which is why the choice lives in one
   place). BASE-URI, the binding element's static base URI where the IR
   carries one, becomes the tree's."
  ;; A variable / param / with-param / global / function value: TEMPORARY
  ;; output state (XSLT 3.0 §25.2).
  (let ((*temporary-state-expr* "true"))
    (cond
      (as-type (sequence-body-expr body))
      (t (temp-tree-expr body base-uri)))))

(defun function-type-arity (item-type)
  "For a function test spelled ITEM-TYPE — `function(*)', `function(A, B)
   as R', either parenthesized — :ANY or the number of parameters; NIL for
   any other item type."
  (let ((s (string-trim '(#\Space #\Tab #\Newline) item-type)))
    (loop while (and (> (length s) 1) (char= (char s 0) #\() (char= (char s (1- (length s))) #\)))
          do (setf s (string-trim '(#\Space #\Tab #\Newline) (subseq s 1 (1- (length s))))))
    (when (and (> (length s) 9) (string= "function(" s :end2 9))
      (let ((depth 0) (commas 0) (close nil))
        (loop for i from 9 below (length s)
              for c = (char s i)
              do (case c
                   (#\( (incf depth))
                   (#\) (if (zerop depth) (progn (setf close i) (return)) (decf depth)))
                   (#\, (when (zerop depth) (incf commas)))))
        (let ((inner (and close (string-trim " " (subseq s 9 close))))
              (after (and close (string-trim '(#\Space #\Tab #\Newline) (subseq s (1+ close))))))
          (cond ((null inner) nil)
                ((string= inner "*") :any)
                ;; a typed function test REQUIRES `as R': `function(xs:integer)'
                ;; alone is a syntax error, XPST0003 (higher-order-functions-057)
                ((not (and (>= (length after) 3) (string= "as" after :end2 2)))
                 :malformed)
                ((string= inner "") 0)
                (t (1+ commas))))))))

(defun as-convert-expr (value as-type code)
  "VALUE wrapped in the function conversion rules for AS-TYPE, reporting
   CODE — or VALUE itself when AS-TYPE is NIL. The sequence type is
   decomposed by the ENGINE's own PARSE-AS-SEQUENCE-TYPE (item type
   string + cardinality keyword), never re-parsed here; an item type
   outside the kernel's value space is refused BY NAME, so the census
   says which to add next."
  (if (null as-type)
      value
      (multiple-value-bind (item-type cardinality)
          (cl-xml-vocabularies/xslt::parse-as-sequence-type as-type)
        ;; The grammar allows space before the occurrence marker, and the
        ;; engine's split keeps it on the item type: `as="xs:date *"` came
        ;; back as "xs:date " and matched nothing (sequence-0132).
        (setf item-type (string-trim '(#\Space #\Tab #\Newline) (or item-type "")))
        (let ((item (cond ((search "empty-sequence()" (or item-type "")) "rt::AsItem::Item")
                          ;; a function test (step 44): any function item,
                          ;; or one of the declared ARITY — the parameter
                          ;; and result types are not checked
                          ((function-type-arity item-type)
                           (let ((n (function-type-arity item-type)))
                             (if (eq n :any)
                                 "rt::AsItem::Function"
                                 (format nil "rt::AsItem::FunctionArity(~d)" n))))
                          ;; a type derived from xs:string (step 47)
                          ((and (> (length item-type) 3) (string= "xs:" item-type :end2 3)
                                (derived-string-as-item (subseq item-type 3))))
                          (t (cdr (assoc item-type
                                         '(("item()" . "rt::AsItem::Item")
                                           ("xs:anyAtomicType" . "rt::AsItem::AnyAtomic")
                                           ("xs:string" . "rt::AsItem::Str")
                                           ("xs:boolean" . "rt::AsItem::Boolean")
                                           ("xs:integer" . "rt::AsItem::Integer")
                                           ("xs:decimal" . "rt::AsItem::Decimal")
                                           ("xs:double" . "rt::AsItem::Double")
                                           ("xs:date" . "rt::AsItem::Date")
                                           ("xs:time" . "rt::AsItem::Time")
                                           ("xs:dateTime" . "rt::AsItem::DateTime")
                                           ("xs:QName" . "rt::AsItem::QName")
                                           ("node()" . "rt::AsItem::Node")
                                           ("element()" . "rt::AsItem::Element")
                                           ("attribute()" . "rt::AsItem::Attribute")
                                           ("text()" . "rt::AsItem::Text")
                                           ("comment()" . "rt::AsItem::Comment")
                                           ("processing-instruction()" . "rt::AsItem::ProcessingInstruction")
                                           ("document-node()" . "rt::AsItem::DocumentNode"))
                                         :test #'equal)))))
              (card (ecase cardinality
                      (:exactly-zero "rt::AsCard::ExactlyZero")
                      (:exactly-one "rt::AsCard::ExactlyOne")
                      (:zero-or-one "rt::AsCard::ZeroOrOne")
                      (:zero-or-more "rt::AsCard::ZeroOrMore")
                      (:one-or-more "rt::AsCard::OneOrMore"))))
          ;; a malformed function type: the engine's XPST0003, raised where
          ;; the conversion would have run
          (when (eq (function-type-arity item-type) :malformed)
            (return-from as-convert-expr
              (format nil "{ let _ = ~a; rt::dynamic_error(\"XPST0003\", ~a)? }"
                      value (rs (format nil "a function test needs `as': ~a" as-type)))))
          (unless item
            (door (format nil "an as type ~a" item-type) as-type))
          (format nil "rt::as_convert(~a, ~a, ~a, ~a)?" value (or item "rt::AsItem::Item") card (rs code))))))

(defun temp-tree-expr (body &optional base-uri (document-content t))
  "A Rust `Seq<'d>` expression for a TEMPORARY TREE (XSLT 3.0 §9.3): the
   sequence constructor BODY written into a fresh Builder under the same
   focus, the finished document handed to the transform's TreeArena, and
   its document node the value. Lent from the arena for `'d`, its nodes are
   `NodeRef<'d>` like the source's. Measured against the engine 2026-09-17:
   `$v/x` navigates it, `string($v)` of two value-ofs is `12` (one merged
   text node), an EMPTY body is still a document node, and the source's
   nodes precede the tree's in document order."
  (let* ((pad (make-string (* 4 (1+ *indent*)) :initial-element #\Space))
         (lines (with-output-to-string (*out*)
                  (let ((*indent* (+ 2 *indent*))) (emit-body body)))))
    (concatenate 'string
                 "{" (string #\Newline)
                 pad "let mut tree = Builder::new();" (string #\Newline)
                 pad "tree.set_temporary(" *temporary-state-expr* ");" (string #\Newline)
                 ;; the tree's document node: an attribute or namespace node
                 ;; at its own level is XTDE0420 (XSLT 3.0 §5.7.1) — except
                 ;; in xsl:message content, where XSLT 3.0 has the
                 ;; transformation not fail (message-0001; the engine builds
                 ;; it outside EVALUATE-RTF for the same reason)
                 (if document-content
                     (concatenate 'string pad "tree.begin_document_content();" (string #\Newline))
                     "")
                 ;; BASE-URI: the variable-binding element's static base URI
                 ;; (XSLT 3.0 §9.10), which the engine stamps on the tree's
                 ;; document node (EVALUATE-RTF) and fn:base-uri reads.
                 (if base-uri
                     (concatenate 'string pad "tree.set_base_uri("
                                  (path-literal (if (pathnamep base-uri) base-uri (princ-to-string base-uri)))
                                  ");" (string #\Newline))
                     "")
                 pad "{" (string #\Newline)
                 pad "    let out = &mut tree;" (string #\Newline)
                 lines
                 pad "}" (string #\Newline)
                 ;; The build's own content errors (XTDE0410) surface here.
                 pad "tree.check()?;" (string #\Newline)
                 pad "vec![Item::Node(" *arena-expr* ".alloc(tree.finish()).root_ref())]" (string #\Newline)
                 (make-string (* 4 *indent*) :initial-element #\Space) "}")))

(defun emit-template-param-bindings (params supplied-p)
  "Bind each xsl:param in PARAMS as its `v_` local, in declaration order
   so a default may read an earlier parameter (XSLT 3.0 §9.2, the
   engine's BIND-TEMPLATE-PARAMS!). SUPPLIED-P true: argument `pK` holds
   the caller's value or None; false (a template rule reached by
   apply-templates, which passes none): the default directly.
   A (:template-param NAME DEFAULT REQUIRED AS-TYPE TUNNEL-P), from
   COMPILE-TEMPLATE-PARAM: a supplied value, else the select default,
   else XTDE0700 when required, else the empty sequence.

   A TUNNEL parameter reads the tunnel channel instead of its argument
   (§10.1.3): the set travels with the call rather than with the
   instruction, so `tunnel' is in scope in every template. `as'
   conversion and a sequence-constructor default are refused by name."
  (loop for param in params for k from 0
        do (destructuring-bind (tag pname default required as-type tunnel-p) param
             (declare (ignore tag))
             (let ((fallback
                     (cond ((and (consp default) (eq (car default) :xpath)) (expr (second default)))
                           ((and (consp default) (eq (car default) :rtf)) (body-value-expr (second default) as-type))
                           (default (door "a template parameter with a sequence-constructor default" pname))
                           (required (format nil "return Err(XdmError::new(\"XTDE0700\", ~a))"
                                             (rs (format nil "required parameter ~a not supplied"
                                                         (cl-xml-vocabularies/eqname:name-string pname)))))
                           (t "Vec::new()")))
                   ;; A tunnel parameter's supplied value is the channel's
                   ;; entry of that name; an ordinary one's is `pK'.
                   (supplied (if tunnel-p
                                 (format nil "rt::param(tunnel, ~a)" (rs (clark-name pname)))
                                 (format nil "p~d" k))))
               ;; A SUPPLIED value converts under XTTE0590, a DEFAULT under
               ;; XTTE0600 (BIND-TEMPLATE-PARAMS!' two doors).
               (if (or supplied-p tunnel-p)
                   (line "let ~a: rt::Seq<'d> = match ~a { Some(v) => ~a, None => ~a };"
                         (var-name pname) supplied
                         (as-convert-expr "v" as-type "XTTE0590")
                         (as-convert-expr fallback as-type "XTTE0600"))
                   (line "let ~a: rt::Seq<'d> = ~a;" (var-name pname)
                         (as-convert-expr fallback as-type "XTTE0600")))
               (line "let _ = &~a;" (var-name pname))
               (push (var-name pname) *in-scope-vars*)))))

(defun named-template-table (compiled)
  "COMPILED's named templates as *NAMED-TEMPLATES* rows, sorted by
   expanded name — the engine's table is a hash, and a printed crate
   must not depend on its iteration order."
  (let ((table (slot-value compiled 'cl-xml-vocabularies/xslt::named-templates))
        (rows '()))
    (when (hash-table-p table)
      (maphash (lambda (k v) (push (cons k v) rows)) table))
    (loop for (sym . tp) in (sort rows #'string< :key (lambda (r) (clark-name (car r))))
          for i from 0
          collect (list sym i tp))))

(defun emit-template-body (tp)
  "A template's body (named or rule) into `out'. With an `as' type (XSLT
   3.0 §10.1.1 / §6.1) the body is built as a SEQUENCE, converted to that
   type by the function conversion rules — XTTE0505 when it does not fit
   — and the converted items written where the body would have written
   its own; the output state is the caller's, as without `as'."
  (let ((body (cl-xml-vocabularies/xslt::xslt-template-body tp))
        (as-type (cl-xml-vocabularies/xslt::xslt-template-as-type tp)))
    (if (null as-type)
        (emit-body body)
        (progn
          (line "let tmpl_result: rt::Seq<'d> = ~a;" (sequence-body-expr body))
          (line "rt::sequence(out, &~a);" (as-convert-expr "tmpl_result" as-type "XTTE0505"))))))

(defun emit-named-templates ()
  "Each named template as `fn nI(focus, out, p0…)` — a function of the
   CALLER's focus (xsl:call-template leaves context item, position and
   size unchanged, XSLT 3.0 §10.1), escape class :binds: everything it
   touches lives in the frame — and `call_template`, the invocation
   entry point: the named template applied with the source's root as
   the focus, XTDE0040 for a name no template has, XTDE0700 for a
   required parameter an invocation cannot supply."
  (dolist (row *named-templates*)
    (setf *in-scope-vars* nil)          ; a named template sees its params only
    (destructuring-bind (sym i tp) row
      (let ((params (cl-xml-vocabularies/xslt::xslt-template-params tp)))
        (when (cl-xml-vocabularies/xslt::xslt-template-context-item-type tp)
          (door "xsl:context-item with a type" (cl-xml-vocabularies/xslt::xslt-template-context-item-type tp)))
        (unless (member (cl-xml-vocabularies/xslt::xslt-template-context-item-use tp) '(nil :optional :required))
          (door (format nil "xsl:context-item use=~(~a~)" (cl-xml-vocabularies/xslt::xslt-template-context-item-use tp))))
        (setf *current-mode* :dynamic)
        (line "// named template ~d: ~a" i (clark-name sym))
        (line "fn n~d<'d>(g: &Globals<'d>, mode: Mode, focus: &rt::Focus<'d>, out: &mut Builder, tunnel: &rt::Params<'d>~a) -> XdmResult<()> {" i (template-param-args params))
        (with-indent
          (line "let focus = focus.clone();")
          (line "let _ = mode;")
          (emit-global-prelude)
          (emit-template-param-bindings params t)
          (emit-template-body tp)
          (line "Ok(())"))
        (line "}")
        (line ""))))
  (line "/// Invoke the stylesheet by calling the named template NAME (`Q{uri}local`)")
  (line "/// with DOC's root as the focus — or, with no source, an ABSENT focus")
  (line "/// (XSLT 3.0 §2.3.4), which a body reading `.` meets as XPDY0002.")
  (line "pub fn call_template<'d>(name: &str, doc: Option<&'d Document>, out: &mut Builder, ser: &mut SerializationParams) -> XdmResult<()> {")
  (with-indent
    ;; The temporary trees' arena: declared before `g`, so it outlives it —
    ;; and before the focus, whose source is stripped INTO it (§4.4.2 applies
    ;; however the transform is started).
    (line "let arena = xdm::arena::TreeArena::new();")
    (line "let doc = doc.map(|d| strip_source(d, &arena));")
    (line "let focus = match doc { Some(d) => rt::Focus::of_node(d.root_ref()), None => rt::Focus::absent() };")
    (line "let g = globals(&focus, &arena)?;")
    (line "let called = match name {")
    (with-indent
      (dolist (row *named-templates*)
        (destructuring-bind (sym i tp) row
          (let ((params (cl-xml-vocabularies/xslt::xslt-template-params tp)))
            (cond
              ((some (lambda (p) (and (fourth p) (null (third p)))) params)
               (line "~a => Err(XdmError::new(\"XTDE0700\", \"the initial template has a required parameter\")),"
                     (rs (clark-name sym))))
              ;; xsl:context-item use="required" with no source to supply one.
              ((eq (cl-xml-vocabularies/xslt::xslt-template-context-item-use tp) :required)
               (line "~a if doc.is_none() => Err(XdmError::new(\"XTTE3090\", \"the initial template requires a context item\")),"
                     (rs (clark-name sym)))
               (line "~a => n~d(&g, ~a, &focus, out, &[]~{~a~}),"
                     (rs (clark-name sym)) i (mode-variant :default)
                     (make-list (length params) :initial-element ", None")))
              (t
               (line "~a => n~d(&g, ~a, &focus, out, &[]~{~a~}),"
                     (rs (clark-name sym)) i (mode-variant :default)
                     (make-list (length params) :initial-element ", None")))))))
      (line "_ => Err(XdmError::new(\"XTDE0040\", \"no named template matches the initial template name\")),"))
    (line "};")
    ;; The result tree's content errors (XTDE0410), recorded by the builder.
    (line "called?;")
    ;; …and the output definition the body may have overridden (§25.1).
    (line "*ser = g.ser.borrow().clone();")
    (emit-sepm0010-check)
    (line "out.check()"))
  (line "}")
  (line ""))

(defun emit-global-prelude ()
  "Bring every global into a generated function's scope as `v_NAME: &Seq`
   borrowed from `g`. Printed first, so a local xsl:variable or xsl:param
   of the same name is a later `let` and SHADOWS it, as XSLT scoping has
   it (a local may shadow a global; the engine's probe answers 2 for
   `$a` global 1, local 2)."
  (dolist (name *globals*)
    (line "let ~a: &rt::Seq<'d> = &g.~a;" (var-name name) (var-name name))))

(defun emit-globals (compiled)
  "The global variables and parameters as `struct Globals<'d>` and
   `fn globals(focus)`: EVERY global evaluated EAGERLY, once, before any
   template runs, in the engine's own dependency order
   (ORDER-GLOBALS-BY-DEPENDENCY with the exemptions EVALUATE-GLOBALS
   passes), the focus being the global context item — measured against
   the engine 2026-09-17: an unused global dividing by zero still raises
   FOAR0001, `$b` reading a later `$a` answers 2, and `name(*)` in a
   global names the source's element. Escape class :persists, but no Rc:
   the values borrow the source (`'d`) and live in the transform's frame,
   lent to every function as `g`.

   A stylesheet parameter takes its default here (the ratchet supplies no
   parameters yet). Refused by name: an `as' type, a sequence-constructor
   body (a temporary tree — the xsl:variable-with-a-body door), a
   component from another package, a name printed twice."
  (let* ((globals (slot-value compiled 'cl-xml-vocabularies/xslt::globals))
         (ordered (handler-case
                      (cl-xml-vocabularies/xslt::order-globals-by-dependency
                       globals
                       (cl-xml-vocabularies/xslt::cycle-exempt-global-names globals compiled)
                       (cl-xml-vocabularies/xslt::static-global-names compiled))
                    ;; The ordering IS where the engine finds a circular
                    ;; definition (XTDE0640) or a global reading itself
                    ;; (XPST0008), and it raises when the transform starts —
                    ;; so the compiled globals raise it there too (the
                    ;; census booked nine of these as printer crashes).
                    (error (e)
                      (let* ((text (substitute #\Space #\Newline (princ-to-string e)))
                             (code (or (loop for i from 0 to (- (length text) 8)
                                             for s = (subseq text i (+ i 8))
                                             when (and (every #'upper-case-p (subseq s 0 4))
                                                       (every #'digit-char-p (subseq s 4)))
                                               return s)
                                       "XTDE0640")))
                        ;; Every field still declared, so the functions that
                        ;; read the globals compile; none is ever built.
                        (setf *globals* (remove-duplicates (mapcar #'third globals)
                                                           :key #'var-name :test #'string=))
                        (line "/// The global variables and parameters: the engine refuses their ordering.")
                        (line "pub struct Globals<'d> {")
                        (with-indent
                          (dolist (name *globals*) (line "pub ~a: rt::Seq<'d>," (var-name name)))
                          (line "pub arena: &'d xdm::arena::TreeArena,")
                          (line "pub source: Option<&'d Document>,")
                          ;; The secondary result documents' hrefs, claimed as
                          ;; each is written (XTDE1490, rt::claim_href).
                          (line "pub result_hrefs: std::cell::RefCell<Vec<String>>,")
                          ;; fn:document's per-transformation pool: the
                          ;; same URI answers with the same node.
                          (line "pub documents: rt::DocumentPool<'d>,")
                          ;; the accumulators' tables (step 45), and the tree the
                          ;; initial match selection came from (§18.2.2)
                          (line "pub accs: rt::AccCache<'d>,")
                          (line "pub acc_restrict: std::cell::RefCell<Vec<(usize, rt::AccApplicable)>>,")
                          (line "pub ser: std::cell::RefCell<SerializationParams>,")
                          (line "_d: std::marker::PhantomData<&'d ()>,"))
                        (line "}")
                        (line "")
                        (line "fn globals<'d>(focus: &rt::Focus<'d>, arena: &'d xdm::arena::TreeArena) -> XdmResult<Globals<'d>> {")
                        (with-indent (line "Err(XdmError::new(~a, ~a))" (rs code) (rs text)))
                        (line "}")
                        (line "")
                        (return-from emit-globals nil)))))
         (names (mapcar #'third ordered)))
    (setf *globals* names)
    (when (/= (length (remove-duplicates (mapcar #'var-name names) :test #'string=)) (length names))
      (door "two globals printed under one name" names))
    (line "/// The global variables and parameters, evaluated once, eagerly.")
    (line "pub struct Globals<'d> {")
    (with-indent
      (dolist (name names) (line "pub ~a: rt::Seq<'d>," (var-name name)))
      (line "pub arena: &'d xdm::arena::TreeArena,")
                          (line "pub source: Option<&'d Document>,")
                          ;; The secondary result documents' hrefs, claimed as
                          ;; each is written (XTDE1490, rt::claim_href).
                          (line "pub result_hrefs: std::cell::RefCell<Vec<String>>,")
                          ;; fn:document's per-transformation pool: the
                          ;; same URI answers with the same node.
                          (line "pub documents: rt::DocumentPool<'d>,")
                          ;; the accumulators' tables (step 45), and the tree the
                          ;; initial match selection came from (§18.2.2)
                          (line "pub accs: rt::AccCache<'d>,")
                          (line "pub acc_restrict: std::cell::RefCell<Vec<(usize, rt::AccApplicable)>>,")
                          ;; §25.1: the output definition in force for the
                          ;; PRINCIPAL result — OUTPUT until an
                          ;; xsl:result-document with serialization
                          ;; attributes overrides it.
                          (line "pub ser: std::cell::RefCell<SerializationParams>,")
                          (line "_d: std::marker::PhantomData<&'d ()>,"))
    (line "}")
    (line "")
    (line "fn globals<'d>(focus: &rt::Focus<'d>, arena: &'d xdm::arena::TreeArena) -> XdmResult<Globals<'d>> {")
    (with-indent
      ;; The global context item's document is the source (or none, for
      ;; a transform started without one).
      (line "let source: Option<&'d Document> = focus.item.as_ref().and_then(|i| i.as_node()).map(|n| n.document());")
      ;; §10.1.3: a global's body has no enclosing template, so its base
      ;; tunnel set is empty.
      (line "let tunnel: &rt::Params<'d> = &[];")
      (line "let _ = tunnel;")
      ;; fn:document's pool exists BEFORE the globals: one of them may
      ;; retrieve a document, and the same URI must answer with the same
      ;; node there as in a template (F&O 3.1 §9.1.1).
      (line "let documents: rt::DocumentPool<'d> = Default::default();")
      ;; and the accumulator restrictions, for an xsl:source-document in a
      ;; global's initializer (accumulator-031)
      (line "let acc_restrict: std::cell::RefCell<Vec<(usize, rt::AccApplicable)>> = Default::default();")
      (dolist (g ordered)
        (destructuring-bind (tag kind name source &optional as-type home abstract) g
          (declare (ignore tag))
          (when home (door "a global from another package" name))
          ;; §3.5.3.2: never evaluated, a reference XTDE3052 — the engine's
          ;; ABSTRACT-VARIABLE, which this tier does not carry
          (when abstract (door "an abstract global variable" name))
          (let ((value (let ((*arena-expr* "arena") (*source-expr* "source")
                             (*documents-expr* "documents") (*acc-restrict-expr* "acc_restrict")
                             (*in-globals* t))
                         (cond ((and (consp source) (eq (car source) :xpath)) (expr (second source)))
                               ((and (consp source) (eq (car source) :rtf)) (body-value-expr (second source) as-type (third source)))
                               (t (door "a global with a sequence constructor" name))))))
            ;; A global VARIABLE's conversion is XTTE0570; a stylesheet
            ;; PARAMETER's default is XTTE0600 (EVALUATE-GLOBALS' codes).
            (line "let ~a: rt::Seq<'d> = ~a;" (var-name name)
                  (as-convert-expr value as-type (if (eq kind :param) "XTTE0600" "XTTE0570"))))))
      (line "Ok(Globals { ~{~a, ~}arena, source, result_hrefs: Default::default(), documents, accs: Default::default(), acc_restrict, ser: std::cell::RefCell::new(OUTPUT), _d: std::marker::PhantomData })" (mapcar #'var-name names)))
    (line "}")
    (line "")))

(defvar *modes* nil
  "The stylesheet's modes as (MODE . RUST-IDENT): every mode a template
   is in, every mode declared by xsl:mode, and :default — each one a
   dispatcher `apply_templates_IDENT`. A template in mode :ALL belongs to
   all of them (XSLT 3.0 §6.5).")

(defun mode-ident (mode)
  "The Rust identifier of MODE's dispatcher, or a door when nothing in the
   stylesheet puts a template or a declaration in it."
  (let ((row (assoc mode *modes*)))
    (cond (row (cdr row))
          (t (door (format nil "xsl:apply-templates to the undeclared mode ~a"
                           (if (symbolp mode) (clark-name mode) mode)))
             "default"))))

(defun mode-table (compiled templates)
  "*MODES* for COMPILED: :default first, then every other mode a template
   is in or xsl:mode declares, in a stable order (the engine's tables are
   hashes, and a printed crate must not depend on their iteration order)."
  (let ((names '()))
    (dolist (tp templates)
      (let ((m (cl-xml-vocabularies/xslt::xslt-template-mode tp)))
        (when (and (symbolp m) (not (member m '(:default :all))))
          (pushnew m names))))
    (let ((declared (slot-value compiled 'cl-xml-vocabularies/xslt::modes)))
      (when (hash-table-p declared)
        (maphash (lambda (k v) (declare (ignore v))
                   (when (and (symbolp k) (not (member k '(:default :all))))
                     (pushnew k names)))
                 declared)))
    (cons (cons :default "default")
          (loop for m in (sort names #'string< :key #'clark-name)
                for i from 0
                collect (cons m (format nil "m~d" i))))))

(defun mode-variant (mode)
  "The Rust `Mode` variant for MODE."
  (format nil "Mode::~:(~a~)" (cdr (assoc mode *modes*))))

(defun current-mode-expr ()
  "The Rust expression for the CURRENT mode where a body is being printed:
   a static variant inside a template rule (it has exactly one mode), and
   the `mode` parameter inside a NAMED template, whose current mode is the
   CALLER's — `#current` there is a runtime fact (conflict-resolution-0801:
   one named template reached from modes a and b)."
  (if (eq *current-mode* :dynamic) "mode" (mode-variant *current-mode*)))

(defun emit-mode-enum ()
  "The stylesheet's modes as a Rust value, so a named template can carry
   the caller's mode and `#current` can mean it."
  (line "/// The stylesheet's modes, carried into named templates so that")
  (line "/// `xsl:apply-templates mode=\"#current\"` can name the caller's.")
  (line "#[derive(Clone, Copy, PartialEq, Eq, Debug)]")
  (line "pub enum Mode {")
  (with-indent
    (dolist (row *modes*)
      (line "~:(~a~)," (cdr row))))
  (line "}")
  (line "")
  (line "fn apply_templates_by_mode<'d>(g: &Globals<'d>, mode: Mode, seq: &[Item<'d>], out: &mut Builder, params: &rt::Params<'d>, tunnel: &rt::Params<'d>) -> XdmResult<()> {")
  (with-indent
    (line "match mode {")
    (with-indent
      (dolist (row *modes*)
        (line "Mode::~:(~a~) => apply_templates_~a(g, seq, out, params, tunnel)," (cdr row) (cdr row))))
    (line "}"))
  (line "}")
  (line ""))

(defun emit-mode-dispatchers (compiled templates)
  "One `apply_templates_IDENT` per mode: the mode's templates in
   conflict-resolution order, then the built-in rules under that mode's
   `on-no-match` (XSLT 3.0 §6.6). A template in mode :ALL is in every
   mode's dispatcher. The aspects of an xsl:mode declaration the printer
   does not carry — typed, use-accumulators, the warning
   flags, on-multiple-match=fail — are refused by name."
  (let ((declared (slot-value compiled 'cl-xml-vocabularies/xslt::modes)))
    (dolist (row *modes*)
      (destructuring-bind (mode . ident) row
        (let* ((policy (and (hash-table-p declared) (gethash mode declared)))
               (on-no-match (if policy
                                (cl-xml-vocabularies/xslt::xslt-mode-policy-on-no-match policy)
                                :default)))
          (when policy
            ;; streamable="yes" is not refused: streaming decides HOW the
            ;; source is read, not what the result is (XSLT 3.0 §19 — a
            ;; streamed and an unstreamed transformation of one stylesheet
            ;; answer alike), and a stylesheet the engine judges not
            ;; streamable is refused statically (XTSE3430) before the
            ;; printer sees it. The compiled tier reads the source as a
            ;; tree. What streaming ADDS — accumulators, a streamable
            ;; xsl:source-document, xsl:fork — keeps its own door.
            (unless (eq (cl-xml-vocabularies/xslt::xslt-mode-policy-on-multiple-match policy) :use-last)
              (door "xsl:mode on-multiple-match=fail"))
            (unless (eq (cl-xml-vocabularies/xslt::xslt-mode-policy-typed policy) :unspecified)
              (door "xsl:mode typed"))
            ;; use-accumulators decides only which accumulators apply to
            ;; the initial match selection's tree (§18.2.2) — carried by
            ;; EMIT-ACCUMULATORS' INITIAL_ACCS (step 45)
            (when (or (cl-xml-vocabularies/xslt::xslt-mode-policy-warning-on-no-match policy)
                      (cl-xml-vocabularies/xslt::xslt-mode-policy-warning-on-multiple-match policy))
              (door "xsl:mode warning-on-no-match / warning-on-multiple-match")))
          (line "/// xsl:apply-templates in ~:[mode `~a`~;the default mode~*~]: the templates"
                (eq mode :default) (if (eq mode :default) "" (clark-name mode)))
          (line "/// in conflict-resolution order, then the built-in rules.")
          ;; PARAMS: the apply-templates' non-tunnel xsl:with-params, which
          ;; the matched template takes by name and a built-in rule passes on.
          (line "fn apply_templates_~a<'d>(g: &Globals<'d>, seq: &[Item<'d>], out: &mut Builder, params: &rt::Params<'d>, tunnel: &rt::Params<'d>) -> XdmResult<()> {" ident)
          (with-indent
            (line "let size = seq.len();")
            (line "for (i, item) in seq.iter().enumerate() {")
            (with-indent
              (line "let focus = rt::Focus { item: Some(item.clone()), position: i + 1, size };")
              (line "match_from_~a(g, &focus, out, params, tunnel, 0)?;" ident))
            (line "}")
            (line "Ok(())"))
          (line "}")
          (line "")
          ;; The rules from position START of the mode's order, then the
          ;; built-in rule: apply-templates starts at 0, and xsl:next-match
          ;; at the first rule strictly worse than the current one (§6.8,
          ;; the engine's SELECT-NEXT-MATCH) — rules tied with it skipped.
          (line "/// The rules of ~:[mode `~a`~;the default mode~*~] from position `start`, then the built-in rule."
                (eq mode :default) (if (eq mode :default) "" (clark-name mode)))
          (line "fn match_from_~a<'d>(g: &Globals<'d>, focus: &rt::Focus<'d>, out: &mut Builder, params: &rt::Params<'d>, tunnel: &rt::Params<'d>, start: usize) -> XdmResult<()> {" ident)
          (with-indent
            (line "let _ = start;")
            ;; Every ITEM, not every node: `.[p]' (XSLT 3.0 §5.5.2)
            ;; matches an atomic value too, and match-127 applies
            ;; templates to `1 to 10'. Each matcher destructures what it
            ;; needs and answers "no match" for the rest.
            (line "if let Some(item) = &focus.item {")
            (with-indent
              ;; `start <= POS' on EVERY rule, position 0 included: there it
              ;; reads `start == 0', not a tautology — omitting it let a
              ;; rule at position 0 with xsl:next-match match itself again
              ;; and recurse until the stack went (next-match-002).
              (loop for (index . nil) in (mode-rules mode templates)
                    for pos from 0
                    do (line "if start <= ~d && t~d_matches(g, item)? {" pos index)
                       (with-indent (line "return t~d(g, focus, out, params, tunnel);" index))
                       (line "}")))
            (line "}")
            (line "rt::builtin_rule(focus, out, rt::OnNoMatch::~a, |s, o| apply_templates_~a(g, s, o, params, tunnel))"
                  (ecase on-no-match
                    (:default "Default") (:shallow-skip "ShallowSkip") (:shallow-copy "ShallowCopy")
                    (:deep-copy "DeepCopy") (:text-only-copy "TextOnlyCopy") (:deep-skip "DeepSkip")
                    (:fail "Fail"))
                  ident))
          (line "}")
          (line ""))))))

(defun user-function-table (compiled)
  "*USER-FUNCTIONS* for COMPILED, read from the table's (NAME . ARITY)
   keys: the name is already an interned symbol carrying the function's
   own namespace, so no prefix is re-resolved here. Sorted by expanded
   name and arity — the engine's table is a hash, and its order must not
   reach the crate."
  (let ((table (slot-value compiled 'cl-xml-vocabularies/xslt::user-functions))
        (rows '()))
    (when (hash-table-p table)
      (maphash (lambda (k v)
                 (when (and (consp k) (symbolp (car k)) (integerp (cdr k)))
                   (push (list (or (cl-xml-vocabularies/eqname:name-uri (car k)) "")
                               (symbol-name (car k))
                               (cdr k)
                               v)
                         rows)))
               table))
    (loop for row in (sort rows #'string< :key (lambda (r) (format nil "~a}~a/~d" (first r) (second r) (third r))))
          for i from 0
          collect (list (first row) (second row) (third row) i (fourth row)))))

(defun strip-rule-test (test)
  "The element name test of an xsl:strip-space / preserve-space rule as a
   Rust NameTest, over PARSE-SPACE-TOKEN's shapes (prefixes already
   resolved at compile time): `:any', a bare string, `(:qname uri
   local)', `(:ns-wildcard uri)', `(:wildcard-local local)'. Until
   2026-09-19 this read `:qname-uri' / `:namespace-uri' / a symbol named
   `*' — shapes the engine never produced — so every rule but a bare
   name was a door (344 stylesheets)."
  (cond ((eq test :any) "rt::NameTest::Any")
        ((stringp test)
         ;; An unprefixed name in xsl:strip-space is in NO namespace — the
         ;; default element namespace does NOT apply here (strip-space-018
         ;; asserts it: with xmlns="http://foo.uri/" on the declaration,
         ;;  matches nothing).
         (format nil "rt::NameTest::Local(~a)" (rs test)))
        ((and (consp test) (eq (car test) :qname))
         (format nil "rt::NameTest::Q(~a, ~a)" (rs (second test)) (rs (third test))))
        ((and (consp test) (eq (car test) :wildcard-local))
         (format nil "rt::NameTest::LocalAny(~a)" (rs (second test))))
        ((and (consp test) (eq (car test) :ns-wildcard))
         (format nil "rt::NameTest::Namespace(~a)" (rs (second test))))
        (t (door "an xsl:strip-space element test" test)
           "rt::NameTest::Any")))

(defun emit-user-functions ()
  "Each xsl:function as `fI(g, a0, …) -> Seq`: its parameters converted by
   their `as` (XTTE0790), its body's value converted by the function's own
   (XTTE0780). A function has NO context item (XSLT 3.0 §10.3: the focus is
   absent inside one), so the body prints against an absent focus and any
   `.` in it meets XPDY0002 — the engine's answer too. Escape class
   :captures in the tables, but no Rc: the arguments and the result are
   ordinary frame values borrowing the source."
  (dolist (row *user-functions*)
    (setf *in-scope-vars* nil)          ; a function sees its params, not a caller's locals
    (destructuring-bind (uri local arity i fn) row
      (let* ((params (cl-xml-vocabularies/xslt::xslt-function-params fn))
             (body (cl-xml-vocabularies/xslt::xslt-function-body fn))
             (return-type (cl-xml-vocabularies/xslt::xslt-function-return-type fn))
             ;; A function has no current mode: a call-template from one
             ;; passes the default, and `#current` inside it is refused.
             (*current-mode* :default)
             (*in-function* t))
        (declare (ignorable arity))
        (when (cl-xml-vocabularies/xslt::xslt-function-streamability fn)
          (door "an xsl:function with a streamability declaration"))
        ;; A node-typed as= needs no door: the separator question it once
        ;; guarded was the KERNEL's — XSLT 3.0 §5.7.2 merges adjacent text
        ;; nodes before joining, so "ab" is right (engine = SaxonJ-HE 13.0,
        ;; 2026-09-18); rt::simple_content now does the same.
        (line "// xsl:function Q{~a}~a#~d" uri local arity)
        (line "fn f~d<'d>(g: &Globals<'d>~{, ~a: rt::Seq<'d>~}) -> XdmResult<rt::Seq<'d>> {"
              i (loop for k from 0 below (length params) collect (format nil "a~d" k)))
        (with-indent
          (line "let focus = rt::Focus::absent();")
          ;; XSLT 3.0 §17.2: the current captured substrings are EMPTY in a
          ;; stylesheet function's body, whatever the caller had.
          (line "let _captures = rt::captures_cleared();")
          ;; §10.1.3: inside a stylesheet function the base tunnel set is
          ;; EMPTY — the call's tunnel parameters do not reach it.
          (line "let tunnel: &rt::Params<'d> = &[];")
          (line "let _ = tunnel;")
          (emit-global-prelude)
          (loop for (pname . as-type) in params for k from 0
                do (line "let ~a: rt::Seq<'d> = ~a;" (var-name pname)
                         (as-convert-expr (format nil "a~d" k) as-type "XTTE0790"))
                   (line "let _ = &~a;" (var-name pname))
                   (push (var-name pname) *in-scope-vars*))
          ;; A function's body is a sequence constructor whose value IS the
          ;; result. The common shape is one xsl:sequence; anything else
          ;; builds nodes, which sequence semantics keep as items.
          ;; With no `as`, a function's body is a TEMPORARY TREE like a
          ;; variable's — `<xsl:function name="my:f"><xsl:value-of select="''"/>`
          ;; returns one document node, which is why count() of it is 1
          ;; (function-1009), not the constructed items.
          (let ((value (cond
                         ;; An EMPTY function body is the EMPTY SEQUENCE — the
                         ;; engine answers count() 0 for a function whose body
                         ;; is only a parameter (function-1007), where an empty
                         ;; VARIABLE body is a tree whose string value is ""
                         ;; (variable-1001: `$x = ''` is true).
                         ((null body) "Vec::new()")
                         ((and (= (length body) 1) (consp (first body))
                               (eq (car (first body)) :xsl-sequence))
                          (expr (second (first body))))
                         ;; With no `as`, a body that is SEQUENCE-FRIENDLY —
                         ;; xsl:sequence, local variables, xsl:attribute /
                         ;; xsl:namespace, if/choose over those — returns its
                         ;; ITEMS, not a tree (XSLT 3.0 §10.3; the engine's
                         ;; APPLY-USER-XSL-FUNCTION asks the same predicate,
                         ;; which is why it is asked here rather than
                         ;; restated). Only a lone xsl:sequence took this
                         ;; road until 2026-09-25, so `<xsl:variable/>
                         ;; <xsl:sequence select="$v"/>' came back as ONE
                         ;; document node (function-1101, reached once the
                         ;; axes opened).
                         ((and (null return-type)
                               (cl-xml-vocabularies/xslt::sequence-friendly-body-p body))
                          ;; a function's value is built in TEMPORARY output
                          ;; state (XSLT 3.0 §25.2), as BODY-VALUE-EXPR binds
                          ;; it — and there is no `out' in a function to ask
                          (let ((*temporary-state-expr* "true"))
                            (sequence-body-expr body)))
                         (t (body-value-expr body return-type)))))
            (line "Ok(~a)" (as-convert-expr value return-type "XTTE0780"))))
        (line "}")
        (line "")))))

(defvar *aux-matchers* nil
  "(FN-NAME . PATTERN) for every pattern an instruction needs as a
   function — xsl:number's count= and from= — printed after the
   templates by EMIT-AUX-MATCHERS.")

(defvar *keys* nil
  "(URI LOCAL INDEX KEY-DECL) per xsl:key declaration: its matcher is
   kINDEX_matches and its use expression kINDEX_use.")

(defun aux-matcher (pattern)
  "The name of a function matching PATTERN, registered for printing."
  (let ((name (format nil "aux~d_matches" (length *aux-matchers*))))
    (push (cons name pattern) *aux-matchers*)
    name))

(defun sort-key-doors (deferred collation case-order lang composite)
  "Refuse, by name, the xsl:sort settings the kernel's sort does not make:
   attribute value templates, any collation but the codepoint one,
   case-order and lang (which select the engine's UCA comparison), and
   COMPOSITE, the eighth slot (COMPOSITE-SORT-KEYS-P; internal record of 2026-10-29 S3) — an
   XSLT 4.0 key of several items compared item by item, where the
   kernel's key is one item (XTTE1020 beyond it)."
  (when deferred (door "xsl:sort with attribute value templates"))
  (when composite (door "an XSLT 4.0 composite sort key"))
  (when (and collation (not (equal collation "http://www.w3.org/2005/xpath-functions/collation/codepoint")))
    (door "xsl:sort with a collation" collation))
  (when case-order (door "xsl:sort with case-order"))
  (when lang (door "xsl:sort with lang")))

(defun sort-key-spec (sort k)
  "The Rust `rt::SortKey` literal for one (:sort KEY ORDER DATA-TYPE
   DEFERRED COLLATION CASE-ORDER LANG COMPOSITE), its key closure named sk~K. The
   comparison is the kernel's: §13.1.2 by type, or data-type text /
   number; the codepoint collation only — any other collation, and
   case-order / lang (which select the engine's UCA comparison), are
   refused by name, as are attribute value templates on xsl:sort."
  (destructuring-bind (key order data-type deferred &optional collation case-order lang composite)
      (cdr (check-consumed :operand sort))
    (sort-key-doors deferred collation case-order lang composite)
    (values
     (format nil "let sk~d = |focus: &rt::Focus<'d>| -> XdmResult<rt::Seq<'d>> { Ok(~a) };" k
             (if (and (consp key) (eq (car key) :sort-body))
                 (let ((*temporary-state-expr* "true") ; xsl:sort: temporary (§25.2)
                       (*current-rule* nil))           ; and a changed focus (§6.8)
                   (sequence-body-expr (cdr key)))
                 (expr key)))
     (format nil "rt::SortKey { key: &sk~d, descending: ~:[false~;true~], data_type: rt::SortDataType::~a, first_item: ~:[false~;true~] }"
             k (eq order :descending)
             (case data-type
               ((nil) "ByType") (:text "Text") (:number "Number")
               (t (door (format nil "xsl:sort data-type ~(~a~)" data-type)) "ByType"))
             (compat-stamped-p key)))))

(defun sorted-seq-expr (seq sorts)
  "SEQ (a Rust Seq expression) in the order xsl:sort SORTS give it."
  (let ((bindings '()) (specs '()))
    (loop for s in sorts for k from 0
          do (multiple-value-bind (binding spec) (sort-key-spec s k)
               (push binding bindings)
               (push spec specs)))
    (format nil "{ ~{~a ~}rt::sort_items(~a, &[~{~a~^, ~}])? }"
            (nreverse bindings) seq (nreverse specs))))

(defun key-call-expr (args)
  "`key(NAME, VALUES)` — NAME a string literal, resolved as an EQName
   against the expression's in-scope namespaces (unprefixed: no
   namespace), naming at least one xsl:key. A third argument, $top,
   narrows the answer to $top's subtree (§20.2.2; the engine since
   2026-09-18 — until then it searched the whole tree of $top and this
   was refused)."
  (unless (member (length args) '(2 3)) (door (format nil "fn:key with ~d arguments" (length args))))
  (when *in-globals* (door "fn:key in a global's body"))
  (let* ((lit (first args))
         (lit (loop while (static-context-p lit) do (setf lit (car (last lit))) finally (return lit)))
         (name (and (consp lit) (eq (car lit) :literal) (second lit))))
    (unless name (door "fn:key with a computed key name"))
    (multiple-value-bind (uri local)
        (let ((colon (position #\: (or name ""))))
          (cond ((null name) (values "" ""))
                ((and (> (length name) 2) (string= "Q{" name :end2 2))
                 (let ((close (position #\} name)))
                   (values (subseq name 2 close) (subseq name (1+ close)))))
                (colon (values (or (cdr (assoc (subseq name 0 colon) *in-scope-namespaces* :test #'equal))
                                   (door "fn:key with an unbound prefix" name))
                               (subseq name (1+ colon))))
                (t (values "" name))))
      (let ((rows (remove-if-not (lambda (r) (and (equal (first r) uri) (equal (second r) local))) *keys*)))
        ;; A name no xsl:key declares is XTDE1260 when the call is
        ;; EVALUATED — the engine's answer (BUILD-KEY-INDEX), so a module
        ;; whose keys live in its importer still compiles, and the error
        ;; tests (error-1260a/b/c) raise where the engine raises.
        (when (and name (null rows))
          (return-from key-call-expr
            (format nil "rt::no_such_key(~a)?" (rs (format nil "Q{~a}~a" uri local)))))
        ;; The key's EXPANDED NAME goes with the call: the kernel marks
        ;; (name, document) in flight while the match and use expressions
        ;; run, so a key whose use expression calls back raises XTDE0640
        ;; instead of recursing (rt::enter_key; the engine's
        ;; *KEYS-IN-FLIGHT* under the same rule).
        (format nil "rt::key_lookup(~a, &focus, &[~{rt::KeyDef { matches: &|n: NodeRef<'d>| k~d_matches(g, &Item::Node(n)), use_expr: &|f: &rt::Focus<'d>| k~:*~d_use(g, f) }~^, ~}], &~a, ~a)?"
                (rs (format nil "Q{~a}~a" uri local))
                (mapcar #'third rows) (expr (second args))
                (if (third args) (format nil "Some(&(~a)[..])" (expr (third args))) "None"))))))

(defun key-table (compiled)
  "*KEYS* rows for COMPILED's xsl:key declarations. A key with a
   collation is refused (the kernel compares codepoints)."
  (loop for decl in (slot-value compiled 'cl-xml-vocabularies/xslt::key-decls)
        for i from 0
        for sym = (cl-xml-vocabularies/xslt::xslt-key-name decl)
        do (when (cl-xml-vocabularies/xslt::xslt-key-collation decl)
             (door "xsl:key with a collation"))
        collect (list (or (cl-xml-vocabularies/eqname:name-uri sym) "") (symbol-name sym) i decl)))

(defun emit-keys ()
  "Each xsl:key as kI_matches (its pattern) and kI_use (its use
   expression over a node as the focus)."
  (dolist (row *keys*)
    (destructuring-bind (uri local i decl) row
      (line "// xsl:key Q{~a}~a" uri local)
      (emit-pattern-matcher i (cl-xml-vocabularies/xslt::xslt-key-match decl) (format nil "k~d_matches" i))
      (line "fn k~d_use<'d>(g: &Globals<'d>, focus: &rt::Focus<'d>) -> XdmResult<rt::Seq<'d>> {" i)
      (with-indent
        ;; A key body may apply templates (key-082, reached once its
        ;; template `as' opened): it is evaluated afresh, outside any
        ;; template, so its base tunnel set is EMPTY, as a function's is.
        (line "let tunnel: &rt::Params<'d> = &[];")
        (line "let _ = tunnel;")
        (emit-global-prelude)
        ;; The key specifier: the use expression, or (§20.2.1) the
        ;; sequence constructor, evaluated as a sequence — the engine's
        ;; EVALUATE-KEY-BODY.
        (line "Ok(~a)" (let ((body (cl-xml-vocabularies/xslt::xslt-key-body decl)))
                         (if body
                             (let ((*temporary-state-expr* "true")) ; xsl:key: temporary (§25.2)
                               (sequence-body-expr body))
                             (expr (cl-xml-vocabularies/xslt::xslt-key-use-ir decl))))))
      (line "}")
      (line ""))))

(defun accumulator-table (compiled)
  "*ACCUMULATORS* for COMPILED."
  (let ((table (slot-value compiled 'cl-xml-vocabularies/xslt::accumulators))
        (rows '()))
    (when (hash-table-p table)
      (maphash (lambda (k decl)
                 (push (list (or (and (symbolp k) (cl-xml-vocabularies/eqname:name-uri k)) "")
                             (if (symbolp k) (symbol-name k) (princ-to-string k))
                             decl)
                       rows))
               table))
    (loop for (uri local decl) in (sort rows #'string< :key (lambda (r) (format nil "~a}~a" (first r) (second r))))
          for i from 0
          collect (list uri local i decl))))

(defun accumulator-source-expr (source as-type)
  "An accumulator's initial-value or rule value — (:xpath IR) or (:rtf
   BODY), the variable shapes — converted to its AS-TYPE by the function
   conversion rules, whose failure is XPTY0004 (§18.2.1 names no XTTE
   code; the engine's ACCUMULATOR-RULE-VALUE)."
  (let ((value (cond ((and (consp source) (eq (car source) :xpath)) (expr (second source)))
                     ((and (consp source) (eq (car source) :rtf))
                      (body-value-expr (second source) as-type (third source)))
                     (t (door "an accumulator value of an unknown shape" source)))))
    (as-convert-expr value as-type "XPTY0004")))

(defun emit-accumulators (compiled)
  "Each xsl:accumulator (XSLT 3.0 §18.2) as its parts: aI_initial (the
   initial value, the transformation's context item as the focus), one
   matcher aI_rJ_matches and one value function aI_ruleJ per rule ($value
   bound, the node as the focus), and aI_value — the kernel's walk
   (rt::accumulator_value) over those, cached in `g.accs'. Then
   INITIAL_ACCS: the accumulators the initial mode applies to the initial
   match selection's tree (§18.2.2) — every one when its xsl:mode has no
   use-accumulators, none when there is no xsl:mode, else those it names."
  (when *accumulators*
    (dolist (row *accumulators*)
      (destructuring-bind (uri local i decl) row
        (let ((rules (cl-xml-vocabularies/xslt::xslt-accumulator-rules decl))
              (as-type (cl-xml-vocabularies/xslt::xslt-accumulator-as-type decl))
              (*current-mode* :default))
          (line "// xsl:accumulator Q{~a}~a" uri local)
          (loop for rule in rules for j from 0
                do (emit-pattern-matcher (+ 100000 (* 100 i) j) (first rule) (format nil "a~d_r~d_matches" i j)))
          (setf *in-scope-vars* nil)
          (line "fn a~d_initial<'d>(g: &Globals<'d>) -> XdmResult<rt::Seq<'d>> {" i)
          (with-indent
            (line "let focus = match g.source { Some(d) => rt::Focus::of_node(d.root_ref()), None => rt::Focus::absent() };")
            (line "let tunnel: &rt::Params<'d> = &[];")
            (line "let _ = tunnel;")
            (emit-global-prelude)
            (line "Ok(~a)" (accumulator-source-expr (cl-xml-vocabularies/xslt::xslt-accumulator-initial-value decl) as-type)))
          (line "}")
          (loop for rule in rules for j from 0
                do (setf *in-scope-vars* nil)
                   (line "fn a~d_rule~d<'d>(g: &Globals<'d>, focus: &rt::Focus<'d>, value: rt::Seq<'d>) -> XdmResult<rt::Seq<'d>> {" i j)
                   (with-indent
                     (line "let focus = focus.clone();")
                     (line "let tunnel: &rt::Params<'d> = &[];")
                     (line "let _ = tunnel;")
                     (emit-global-prelude)
                     (line "let ~a: rt::Seq<'d> = value;" (var-name "value"))
                     (let ((*in-scope-vars* (list (var-name "value"))))
                       (line "Ok(~a)" (accumulator-source-expr (third rule) as-type))))
                   (line "}"))
          (line "fn a~d_value<'d>(g: &Globals<'d>, focus: &rt::Focus<'d>, phase: rt::AccPhase, what: &str) -> XdmResult<rt::Seq<'d>> {" i)
          (with-indent
            (line "let initial = |_f: &rt::Focus<'d>| a~d_initial(g);" i)
            (loop for rule in rules for j from 0
                  do (line "let m~d = |n: NodeRef<'d>| a~d_r~d_matches(g, &Item::Node(n));" j i j)
                     (line "let v~d = |f: &rt::Focus<'d>, v: rt::Seq<'d>| a~d_rule~d(g, f, v);" j i j))
            (line "let rules = [~{~a~^, ~}];"
                  (loop for rule in rules for j from 0
                        collect (format nil "rt::AccRule { phase: rt::AccPhase::~a, matches: &m~d, value: &v~d }"
                                        (if (eq (second rule) :start) "Start" "End") j j)))
            (line "let def = rt::AccDef { initial: &initial, rules: &rules };")
            (line "let restrict = g.acc_restrict.borrow().clone();")
            (line "rt::accumulator_value(&g.accs, ~d, &def, focus, phase, &restrict, what)" i))
          (line "}")
          (line ""))))
    (let* ((modes (slot-value compiled 'cl-xml-vocabularies/xslt::modes))
           (start (or (slot-value compiled 'cl-xml-vocabularies/xslt::default-mode) :default))
           (policy (and (hash-table-p modes) (gethash start modes)))
           (declared (and policy (cl-xml-vocabularies/xslt::xslt-mode-policy-use-accumulators policy))))
      (line "/// The accumulators the initial mode applies to the initial match selection's tree (XSLT 3.0 §18.2.2).")
      (line "const INITIAL_ACCS: rt::AccApplicable = ~a;"
            (cond ((null policy) "rt::AccApplicable::Only(&[])")
                  ((eq declared :unspecified) "rt::AccApplicable::All")
                  ((eq declared :all) "rt::AccApplicable::All")
                  ((listp declared)
                   (format nil "rt::AccApplicable::Only(&[~{~d~^, ~}])"
                           (loop for name in declared
                                 for row = (find-if (lambda (r)
                                                      (and (symbolp name)
                                                           (equal (first r) (or (cl-xml-vocabularies/eqname:name-uri name) ""))
                                                           (equal (second r) (symbol-name name))))
                                                    *accumulators*)
                                 when row collect (third row))))
                  (t (door "xsl:mode use-accumulators of an unknown shape" declared)
                     "rt::AccApplicable::All")))
      (line ""))))

(defun emit-aux-matchers ()
  "Print every pattern function *AUX-MATCHERS* registered."
  (loop while *aux-matchers*
        do (destructuring-bind (name . pattern) (pop *aux-matchers*)
             (emit-pattern-matcher 0 pattern name))))

(defun number-format-segments (format-avt)
  "(values PREFIX SEGMENTS SUFFIX) of a CONSTANT xsl:number format,
   split by the engine's own PARSE-XSL-FORMAT; every token must be one
   the kernel formats (ASCII digits, a, A, i, I) — any other (w, W, Ww,
   a Unicode digit sequence, a multi-letter token) is refused by name,
   since the engine's own output for those is not the spec's (it prints
   `w` as digits)."
  (unless (and (consp format-avt) (eq (car format-avt) :avt)
               (every #'stringp (cdr format-avt)))
    (door "a computed xsl:number format"))
  (let ((fmt (apply #'concatenate 'string
                    (remove-if-not #'stringp (and (consp format-avt) (cdr format-avt))))))
    (multiple-value-bind (prefix segments suffix) (cl-xml-vocabularies/xslt::parse-xsl-format fmt)
      ;; No format token: the punctuation is prefix AND suffix around 1
      ;; (§12.4) — the engine's FORMAT-XSL-NUMBERS, split the same way here.
      (when (null segments)
        (setf prefix fmt suffix fmt segments '(("1" nil))))
      (dolist (seg segments)
        (let ((tok (first seg)))
          (unless (or (member tok '("a" "A" "i" "I" "w" "W" "Ww") :test #'string=)
                      (every (lambda (c) (char<= #\0 c #\9)) tok))
            (door (format nil "an xsl:number format token ~a" tok)))))
      (values (or prefix "") segments (or suffix "")))))

(defun emit-xsl-number (instr)
  "(:xsl-number VALUE SELECT COUNT FROM LEVEL FORMAT OPTIONS): the
   options (§12.1 start-at, §12.4 grouping, ordinal, lang, letter-value;
   attribute value templates) checked first, then §12.2's value= place
   markers or §12.3's counting over the selected node, re-based, then
   §12.4's formatting. Every language formats as English, as the engine
   and SaxonJ-HE 13.0 do."
  (destructuring-bind (value select count from level format &optional options) (cdr instr)
    (when *in-globals* (door "xsl:number in a global's body"))
    (multiple-value-bind (prefix segments suffix) (number-format-segments format)
      (line "{")
      (with-indent
        ;; §12.1 / §12.4's options FIRST, evaluated and checked as the
        ;; engine's XSL-NUMBER-OPTIONS does (XTDE0030 before any number).
        (line "let opts = rt::number_options(~{~a~^, ~})?;"
              (loop for key in '(:grouping-separator :grouping-size :ordinal :lang :letter-value :start-at)
                    for avt = (getf options key)
                    collect (if avt (format nil "Some(~a.as_str())" (avt-expr avt)) "None")))
        (cond
          (value
           (line "let markers = rt::number_value_markers(&~a, ~:[false~;true~])?;"
                 (expr value) (compat-stamped-p value)))
          (t
           (if select
               (progn
                 (line "let target = match ~a.as_slice() {" (expr select))
                 (with-indent
                   (line "[rt::Item::Node(n)] => *n,")
                   (line "_ => return Err(XdmError::new(\"XTTE1000\", \"xsl:number select= is not a single node\")),"))
                 (line "};"))
               (progn
                 (line "let target = match focus.context_item()? {")
                 (with-indent
                   (line "rt::Item::Node(n) => *n,")
                   (line "_ => return Err(XdmError::new(\"XTTE0990\", \"xsl:number: the context item is not a node\")),"))
                 (line "};")))
           (line "let count = |n: NodeRef<'d>| -> XdmResult<bool> { ~a };"
                 (if count
                     (format nil "~a(g, &Item::Node(n))" (aux-matcher count))
                     "Ok(rt::same_kind_and_name(n, target))"))
           (when from
             (line "let from = |n: NodeRef<'d>| -> XdmResult<bool> { ~a(g, &Item::Node(n)) };" (aux-matcher from)))
           (line "let markers = rt::number_~a(target, &count, ~a)?;"
                 (case level
                   (:single "single") (:multiple "multiple") (:any "any")
                   (t (door (format nil "xsl:number level ~(~a~)" level)) "single"))
                 (if from "Some(&from)" "None"))))
        (line "let markers = rt::number_rebase(markers, &opts.start_at);")
        (line "out.text(&rt::format_numbers(&markers, ~a, &[~{~a~^, ~}], ~a, &opts));"
              (rs prefix)
              (mapcar (lambda (seg)
                        (format nil "(~a, ~a)" (rs (first seg))
                                (if (second seg) (format nil "Some(~a)" (rs (second seg))) "None")))
                      segments)
              (rs suffix)))
      (line "}"))))

(defparameter +serialization-param-defaults+
  '(("omit_xml_declaration" . "false") ("indent" . "false") ("method" . "Method::Xml")
    ("escape_uri_attributes" . "true") ("standalone" . "None")
    ("include_content_type" . "true") ("media_type" . "None")
    ("undeclare_prefixes" . "false"))
  "Each SerializationParams field the printer reads off xsl:output, with the
   Rust text of its value when the stylesheet sets nothing: what the kernel's
   SerializationParams::DEFAULT holds (Serialization 3.1's defaults as the
   kernel writes them — escape-uri-attributes and include-content-type yes,
   standalone and media-type absent, the XML method). OUTPUT-CONSTANT names a
   field only when the stylesheet's value differs from this one (internal record of 2026-10-29
   S3).")

(defun output-constant (values)
  "The Rust expression for a module's OUTPUT: VALUES, (field . Rust text)
   for each field of +SERIALIZATION-PARAM-DEFAULTS+, as the stylesheet's
   xsl:output gives them; the result names only those that differ from the
   default, over `..SerializationParams::DEFAULT'.

   WHY THIS SHAPE (internal record of 2026-10-29 S3, Rust plan-0039 Q4). The literal used to name
   every field, so a field added to the kernel's struct was E0063 in every
   generated module. A struct update names what the stylesheet sets and
   takes the rest from the kernel, so a new field arrives with its default.
   The base is an ASSOCIATED CONST, not `SerializationParams::default()':
   OUTPUT is a `const' — the CASES registry and result-document's
   `..OUTPUT' read it in const position — and a const initializer cannot
   call a trait method on stable Rust (E0015). The kernel defines
   `SerializationParams::DEFAULT' and has `Default::default()' answer it, so
   the two spellings cannot disagree."
  (format nil "SerializationParams { ~{~a, ~}..SerializationParams::DEFAULT }"
          (loop for (field . default) in +serialization-param-defaults+
                for value = (or (cdr (assoc field values :test #'string=))
                                (error "output-constant: no value for ~a" field))
                unless (string= value default)
                  collect (format nil "~a: ~a" field value))))

(defun emit-lib (compiled name)
  (let ((templates (slot-value compiled 'cl-xml-vocabularies/xslt::templates))
        (globals (slot-value compiled 'cl-xml-vocabularies/xslt::globals))
        (spec (slot-value compiled 'cl-xml-vocabularies/xslt::output-spec))
        (*named-templates* (named-template-table compiled))
        (*globals* nil)
        (*modes* nil)
        (*current-mode* :default)
        (*current-rule* nil)
        (*attribute-sets* nil)
        (*user-functions* (user-function-table compiled))
        (*keys* (key-table compiled))
        (*decimal-formats* (slot-value compiled 'cl-xml-vocabularies/xslt::decimal-formats))
        (*aux-matchers* nil)
        (*static-ns-tables* (make-hash-table :test #'equal))
        (*accumulators* (accumulator-table compiled))
        (*fn-items* nil)
        ;; per module: the counter was the image's, so a module's names
        ;; (for_acc_N, try_result_N) depended on the modules printed before
        ;; it — a set-restricted emit renumbered 89 (Rust plan-0043 F5)
        (*for-counter* 0)
        (*fn-item-keys* (make-hash-table :test #'equal))
        (*fn-items-used* nil)
        (*imported-schema-uris*
          (mapcar #'cl-xml-vocabularies/xsd::xsd-vocabulary-uri
                  (slot-value compiled 'cl-xml-vocabularies/xslt::imported-schemas)))
        (*stylesheet-static-namespaces*
          (slot-value compiled 'cl-xml-vocabularies/xslt::static-namespaces)))
    ;; A slot may hold a list or an (empty) hash table; ask for CONTENT.
    (flet ((filled (x) (if (hash-table-p x) (plusp (hash-table-count x)) (not (null x)))))
      ;; A package has component visibility (abstract, private, final) and
      ;; its own executability rule (XTSE3080, error-3080a); the printer
      ;; knows none of it.
      (when (slot-value compiled 'cl-xml-vocabularies/xslt::package-name)
        (package-doors compiled templates))
      ;; xsl:accumulator: printed by EMIT-ACCUMULATORS (step 45)
      ;; The SILENT doors the first full ratchet exposed (2026-09-17: 248
      ;; DIFFs, 124 of them the output set): declarations the printer had
      ;; no arm for and simply did not print. Each is now a refusal.

      (when (filled (slot-value compiled 'cl-xml-vocabularies/xslt::character-maps)) (door "xsl:character-map"))
      (when (filled (slot-value compiled 'cl-xml-vocabularies/xslt::namespace-aliases)) (door "xsl:namespace-alias"))
      (when (filled (slot-value compiled 'cl-xml-vocabularies/xslt::named-output-specs)) (door "named xsl:output"))
      ;; Static parameters are not refused: their work is done at COMPILE
      ;; time (use-when, shadow attributes — already resolved in the IR),
      ;; and at run time each is also an ordinary global evaluated from its
      ;; default, which is the value this compile used: COMPILE-STYLESHEET-
      ;; TO-RUST supplies none (probe sp2/, 2026-09-19). A crate compiled
      ;; WITH supplied static values would have to print those values
      ;; instead — not a path the printer has.
      ;; No stylesheet-wide result-namespaces door: every LRE carries its
      ;; own namespace list, which is what the engine emits (2026-09-17).
      ;; xsl:mode declarations: on-no-match is printed per mode
      ;; (EMIT-MODE-DISPATCHERS → rt::builtin_rule), and every aspect it
      ;; does not carry is refused there BY NAME — streamable,
      ;; on-multiple-match=fail (match-082c: the engine's XTDE0540), typed,
      ;; use-accumulators, the warning flags. The blanket door this was
      ;; (543 stylesheets) predated those; removed 2026-09-19.
      (when spec
        ;; The kernel serializer does the XML method, UTF-8 spelled so, no
        ;; indent, with or without the declaration; every other parameter is
        ;; a door (position-7501: encoding="utf-8" is echoed as declared).
        (flet ((s (name) (slot-value spec (find-symbol name "CL-XML-VOCABULARIES/XSLT"))))
          ;; xml and xhtml. The xhtml method is the XML one plus
          ;; Serialization 3.1 §6: recognition by the XHTML NAMESPACE
          ;; (html-version is a door below, so the html-version-5.0
          ;; clause cannot hold), the EMPTY-content-model close ` />',
          ;; the Content-Type meta in a recognized head, the inline and
          ;; formatted indent rules, and URI-attribute escaping.
          ;; …and text: the result's string value, unescaped (§9).
          (unless (member (s "METHOD") '(:xml :xhtml :html :text))
            (door (format nil "output method ~(~a~)" (s "METHOD"))))
          (unless (member (s "ENCODING") '(nil "UTF-8") :test #'equal) (door (format nil "output encoding ~a" (s "ENCODING"))))
          ;; indent is carried in OUTPUT above (the slot is a boolean);
          ;; suppress-indentation, which refines it, stays a door.
          ;; version: the kernel writes XML 1.0, so `1.0' is what it
          ;; already does; any other value is its own door, by value —
          ;; 1.1 is XML 1.1 serialization, a real feature, and the rest
          ;; are the suite's error tests.
          (let ((v (s "VERSION")))
            (when (and v (not (equal v "1.0")))
              (door (format nil "output parameter version=~a" v))))
          (dolist (name '("DOCTYPE-PUBLIC" "DOCTYPE-SYSTEM"
                          "CDATA-SECTION-ELEMENTS" "USE-CHARACTER-MAPS" "ITEM-SEPARATOR" "BYTE-ORDER-MARK"
                          "NORMALIZATION-FORM" "SUPPRESS-INDENTATION" "HTML-VERSION"))
            (when (s name) (door (format nil "output parameter ~(~a~)" name)))))))
    (setf *modes* (mode-table compiled templates))
    (setf *attribute-sets* (attribute-set-table compiled))
    (format *out* "// ~a — compiled from ~a.xsl by tools/compile-stylesheet-rust.lisp~%" name name)
    (format *out* "//~%// GENERATED — DO NOT EDIT.~%//~%")
    (format *out* "//   engine revision : ~a~%" (engine-revision))
    (format *out* "//   ~a~%~%" (regenerate-line name))
    (format *out* "//! The stylesheet `~a.xsl`, compiled to Rust over the `xdm` kernel.~%" name)
    (format *out* "//!~%//! The signature of [`transform`] is the memory contract: the source~%")
    (format *out* "//! document is borrowed for `'d`, every focus and binding carries `'d`,~%")
    (format *out* "//! and the result is a separate owned tree written through the builder.~%")
    (format *out* "#![allow(clippy::all, unused_variables, unused_mut, unused_parens)]~%~%")
    (format *out* "use xdm::builder::Builder;~%use xdm::error::{XdmError, XdmResult};~%")
    (format *out* "use xdm::rt;~%use xdm::rt::Item;~%use xdm::serialize::{Method, SerializationParams};~%")
    (format *out* "use xdm::tree::{Document, NodeKind, NodeRef, QName};~%~%")
    (format *out* "/// The stylesheet's xsl:output, as far as the kernel's serializer goes.~%")
    ;; Only the fields the stylesheet sets, over the kernel's defaults
    ;; (OUTPUT-CONSTANT; internal record of 2026-10-29 S3): a field added to the kernel's
    ;; struct takes its default instead of breaking the module (E0063).
    (format *out* "pub const OUTPUT: SerializationParams = ~a;~%~%"
            (output-constant
             (list
              ;; No xsl:output at all leaves the slot NIL (measured: 150 of the
              ;; first 300 suite stylesheets); the defaults then apply.
              (cons "omit_xml_declaration"
                    (if (and spec (cl-xml-vocabularies/xslt::xslt-output-spec-omit-xml-declaration spec)) "true" "false"))
              ;; indent="yes": the kernel serializer indents element-only
              ;; content two spaces per level, as the engine does.
              (cons "indent"
                    (if (and spec (cl-xml-vocabularies/xslt::xslt-output-spec-indent spec)) "true" "false"))
              ;; the method, doored above to xml or xhtml
              (cons "method"
                    (case (and spec (cl-xml-vocabularies/xslt::xslt-output-spec-method spec))
                      (:xhtml "Method::Xhtml")
                      (:html "Method::Html")
                      (:text "Method::Text")
                      (t "Method::Xml")))
              ;; escape-uri-attributes (Serialization 3.1 §6.1.13), default
              ;; yes — the one html-family parameter the slot defaults to T,
              ;; so the door list above cannot carry it (output-0103 sets no).
              (cons "escape_uri_attributes"
                    (if (or (null spec) (cl-xml-vocabularies/xslt::xslt-output-spec-escape-uri-attributes spec))
                        "true"
                        "false"))
              ;; standalone (§5.1.1), include-content-type (§6.1.14 /
              ;; §7.4.13), media-type (§7.4.13) and undeclare-prefixes
              ;; (§5.1.8) — parameters the kernel's serializer now has, so
              ;; they are carried rather than doored.
              (cons "standalone"
                    (rust-standalone (and spec (cl-xml-vocabularies/xslt::xslt-output-spec-standalone spec))))
              (cons "include_content_type"
                    (if (or (null spec) (cl-xml-vocabularies/xslt::xslt-output-spec-include-content-type spec))
                        "true" "false"))
              (cons "media_type"
                    (rust-media-type (and spec (cl-xml-vocabularies/xslt::xslt-output-spec-media-type spec))))
              (cons "undeclare_prefixes"
                    (if (and spec (cl-xml-vocabularies/xslt::xslt-output-spec-undeclare-prefixes spec))
                        "true" "false")))))
    (emit-globals compiled)
    (line "/// Apply the stylesheet to DOC, writing the result into OUT.")
    (line "pub fn transform<'s>(doc: &'s Document, out: &mut Builder, ser: &mut SerializationParams) -> XdmResult<()> {")
    (with-indent
      ;; The arena outlives every value the transform makes, and the
      ;; stripped source lives IN it — so the work happens one call deeper,
      ;; where `'d` is the arena's own lifetime rather than the caller's.
      (line "let arena = xdm::arena::TreeArena::new();")
      ;; fn:generate-id numbers nodes per TRANSFORMATION, in the order
      ;; asked (the engine's %GENERATE-ID-NUMBER)
      (line "rt::generate_id_reset();")
      (line "rt::current_datetime_reset();")
      ;; …and xsl:attribute's invented `ns<n>' prefixes (the engine binds
      ;; *SYNTHESISED-NS-COUNTER* per transformation)
      (line "rt::synthesised_ns_reset();")
      (line "transform_in(doc, &arena, out, ser)"))
    (line "}")
    (line "")
    ;; xsl:strip-space / preserve-space strip the SOURCE before anything
    ;; reads it (XSLT 3.0 §4.4.2), the globals included — the engine strips
    ;; in TRANSFORM, before EVALUATE-GLOBALS. One function, which BOTH entry
    ;; points call: until 2026-09-19 only transform_in stripped, and a
    ;; stylesheet started at a named template read its source unstripped
    ;; (error-0260d, reached once the strip-space door opened).
    (line "/// The source as xsl:strip-space / xsl:preserve-space leave it.")
    (line "fn strip_source<'d>(doc: &'d Document, arena: &'d xdm::arena::TreeArena) -> &'d Document {")
    (with-indent
      (let ((rules (slot-value compiled 'cl-xml-vocabularies/xslt::strip-rules)))
        (unless rules (line "let _ = arena;") (line "doc"))
        (when rules
          (line "let strip_rules = [")
          (with-indent
            (dolist (rule rules)
              ;; The kernel ranks by one number and lets the LAST of equals
              ;; win (§4.4.2's declaration order); import precedence ranks
              ;; before specificity (0–2), so the number is
              ;; precedence·4 + specificity — the engine's lexicographic
              ;; (precedence, specificity) order, flattened.
              (destructuring-bind (action test &optional (spec 0) (precedence 0)) rule
                (line "rt::StripRule { strip: ~:[false~;true~], test: ~a, priority: ~,1f },"
                      (eq action :strip) (strip-rule-test test)
                      (float (+ (* 4 precedence) spec) 1.0)))))
          (line "];")
          (line "rt::strip_space(doc, &strip_rules, arena)"))))
    (line "}")
    (line "")
    (line "fn transform_in<'d>(doc: &'d Document, arena: &'d xdm::arena::TreeArena, out: &mut Builder, ser: &mut SerializationParams) -> XdmResult<()> {")
    (with-indent
      (line "let doc = strip_source(doc, arena);")
      (line "let root: rt::Seq<'d> = vec![Item::Node(doc.root_ref())];")
      ;; The globals, eagerly, with the source's root as the global context
      ;; item — the engine's EVALUATE-GLOBALS order and timing.
      (line "let g = globals(&rt::Focus::of_node(doc.root_ref()), arena)?;")
      ;; the initial match selection's tree, for accumulator applicability
      ;; (§18.2.2: the initial mode's use-accumulators decides there)
      (when *accumulators*
        (line "g.acc_restrict.borrow_mut().push((doc as *const Document as usize, INITIAL_ACCS));"))
      (line "apply_templates_~a(&g, &root, out, &[], &[])?;"
            (mode-ident (or (slot-value compiled 'cl-xml-vocabularies/xslt::default-mode) :default)))
      ;; §25.1: an xsl:result-document on the PRINCIPAL result carries its
      ;; own output definition, which the body wrote into `g.ser'. The
      ;; caller serializes with what the transform LEAVES.
      (line "*ser = g.ser.borrow().clone();")
      (emit-sepm0010-check)
      ;; The result tree's content errors (XTDE0410), recorded by the builder.
      (line "out.check()"))
    (line "}")
    (line "")
    (let ((ns (slot-value compiled 'cl-xml-vocabularies/xslt::static-namespaces)))
      ;; A namespace URI carrying a character that an attribute value must
      ;; escape: the engine writes it RAW (`xmlns:ouch="""`, malformed XML)
      ;; where this tier escapes it, and the suite marks the case "requires
      ;; manual inspection" rather than asserting either (namespace-3202).
      ;; Refused rather than mirrored.
      ;; (Until step 42 the union was also printed, as STYLESHEET_NAMESPACES,
      ;; for a computed name's prefix; that now resolves against the
      ;; INSTRUCTION's own bindings — INSTRUCTION-BINDINGS-EXPR.)
      (when (some (lambda (b) (and (cdr b) (find-if (lambda (c) (member c '(#\" #\< #\&))) (cdr b)))) ns)
        (door "a namespace URI that an attribute value must escape")))
    (emit-user-functions)
    (emit-mode-enum)
    (emit-mode-dispatchers compiled templates)
    (loop for tp in templates for i from 0
          do (setf *in-scope-vars* nil)  ; a template rule sees its params only
             (line "// template ~d: match=~a priority=~a"
                   i (let ((pat (cl-xml-vocabularies/xslt::xslt-template-pattern tp)))
                       (if (typep pat 'cl-xml-vocabularies/xslt::pattern)
                           (cl-xml-vocabularies/xslt::pattern-source pat)
                           (string-downcase (type-of pat))))
                   (cl-xml-vocabularies/xslt::xslt-template-priority tp))
             (emit-pattern-matcher i (cl-xml-vocabularies/xslt::xslt-template-pattern tp))
             ;; A template RULE's xsl:context-item type is checked against
             ;; the matched item (XTTE0590, context-item-912) — refused as for
             ;; a named template rather than silently not checked.
             (when (cl-xml-vocabularies/xslt::xslt-template-context-item-type tp)
               (door "xsl:context-item with a type" (cl-xml-vocabularies/xslt::xslt-template-context-item-type tp)))
             ;; …and its `as' (XTTE0505 on the result, choose-0104) is
             ;; EMIT-TEMPLATE-BODY's, as for a named template.
             (line "fn t~d<'d>(g: &Globals<'d>, focus: &rt::Focus<'d>, out: &mut Builder, params: &rt::Params<'d>, tunnel: &rt::Params<'d>) -> XdmResult<()> {" i)
             (with-indent
               (setf *current-mode* (cl-xml-vocabularies/xslt::xslt-template-mode tp))
               ;; Where xsl:next-match resumes: the first rule of this mode's
               ;; order STRICTLY worse than this one (SELECT-NEXT-MATCH skips
               ;; the rules tied with it too).
               (setf *current-rule*
                     (if (eq *current-mode* :all)
                         :all
                         (let ((order (mode-rules *current-mode* templates))
                               (precedence (cl-xml-vocabularies/xslt::xslt-template-import-precedence tp)))
                           (list (mode-ident *current-mode*)
                                 ;; xsl:next-match: the first rule strictly
                                 ;; worse than this one
                                 (or (position-if (lambda (e) (cl-xml-vocabularies/xslt::template-better-p tp (cdr e)))
                                                  order)
                                     (length order))
                                 ;; xsl:apply-imports: the first rule of
                                 ;; strictly lower import precedence
                                 ;; (SELECT-APPLY-IMPORTS' threshold)
                                 (or (position-if
                                      (lambda (e)
                                        (< (cl-xml-vocabularies/xslt::xslt-template-import-precedence (cdr e))
                                           precedence))
                                      order)
                                     (length order))))))
               (line "let focus = focus.clone();")
               (emit-global-prelude)
               ;; Each declared parameter from the dispatch's PARAMS by expanded
               ;; name — Some(value) or None — then bound as a named
               ;; template's are (a supplied value under XTTE0590, the
               ;; default under XTTE0600, XTDE0700 when required and absent).
               (let ((tparams (cl-xml-vocabularies/xslt::xslt-template-params tp)))
                 (loop for p in tparams for k from 0
                       do (line "let p~d: Option<rt::Seq<'d>> = rt::param(params, ~a);"
                                k (rs (clark-name (second p)))))
                 (when (null tparams) (line "let _ = params;"))
                 (emit-template-param-bindings tparams t))
               (emit-template-body tp)
               (line "Ok(())"))
             (line "}")
             (line ""))
    (setf *current-rule* nil)             ; no current template rule past here
    (emit-attribute-sets compiled)
    (emit-named-templates)
    ;; Every xsl:key's matcher and use function, and the pattern functions
    ;; the instructions registered (xsl:number's count= / from=).
    (emit-keys)
    (emit-accumulators compiled)
    (emit-aux-matchers)
    ;; The function items the expressions above made (and the ones their
    ;; bodies make), before the namespace tables their arms may add to.
    (emit-call-function)
    ;; The static namespace contexts the expressions above referred to
    ;; (STATIC-NS-REF), printed LAST because only now is the set known — a
    ;; Rust item may be declared after its uses.
    (let ((tables '()))
      (maphash (lambda (key n) (push (cons n key) tables)) *static-ns-tables*)
      (when tables
        (line "// The static namespace context of each expression that may cast to xs:QName.")
        (loop for (n bindings . default) in (sort tables #'< :key #'car)
              do (line "static NS_~d: rt::StaticNs = rt::StaticNs { bindings: &[~{~a~^, ~}], default_element: ~a };"
                       n
                       (loop for (prefix . uri) in bindings
                             collect (format nil "(~a, ~a)" (rs prefix) (rs uri)))
                       (if default (format nil "Some(~a)" (rs default)) "None")))
        (line "")))))

(defun write-text (path text)
  (ensure-directories-exist path)
  (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string text o))
  path)

(defun write-stylesheet-manifests (name crate)
  "Write the compiled stylesheet NAME's Cargo.toml and examples/run.rs into
   its crate directory CRATE — everything of the crate but src/lib.rs, so a
   rename of the kernel's crates (the workspace's prefix, CRATE-PREFIX)
   regenerates them without touching the module, a frozen input of the
   port (cl internal record of 2026-11-29). The crate is the workspace's, never published
   (publish = false: decision of 2026-11-29, R-S3 of cl internal record of 2026-11-29); its own name
   stays NAME-stylesheet. Returns CRATE."
  (let ((prefix (crate-prefix crate)))
    (write-text (merge-pathnames "Cargo.toml" crate)
                (format nil "# GENERATED by tools/compile-stylesheet-rust.lisp — do not edit.~%[package]~%name = \"~a-stylesheet\"~%description = \"The stylesheet ~a.xsl compiled to Rust over the xdm kernel.\"~%version.workspace = true~%edition.workspace = true~%license.workspace = true~%authors.workspace = true~%publish = false~%~%[dependencies]~%~a~%~a~%~%[dev-dependencies]~%~a~%"
                        name name
                        (kernel-dependency "xdm" "../../xdm" prefix)
                        (kernel-dependency "xdm-generated" "../../xdm-generated" prefix)
                        (kernel-dependency "xslt-runner" "../../xslt-runner" prefix)))
    (write-text (merge-pathnames "examples/run.rs" crate)
                (format nil "// GENERATED by tools/compile-stylesheet-rust.lisp — do not edit.~%//! `cargo run -q -p ~a-stylesheet --example run -- SOURCE.xml`~%fn main() -> std::process::ExitCode {~%    xslt_runner::main_for(~a_stylesheet::transform, ~a_stylesheet::OUTPUT)~%}~%"
                        name (rust-ident name) (rust-ident name)))
    crate))

(defun compile-stylesheet-to-rust (xsl-path &key name (root *default-stylesheets-root*))
  "Compile the stylesheet at XSL-PATH into the crate ROOT/NAME/: a
   generated Cargo.toml, src/lib.rs and examples/run.rs. Returns the
   crate directory. Signals UNSUPPORTED, naming the head, for anything
   the printer does not yet cover."
  (let* ((xsl-path (merge-pathnames xsl-path (asdf:system-source-directory "cl-xml-vocabularies")))
         (name (or name (pathname-name xsl-path)))
         (crate (merge-pathnames (format nil "~a/" name) (stylesheets-root root)))
         (doc (cl-xml-vocabularies/dom::parse-xml xsl-path))
         (compiled (cl-xml-vocabularies/xslt::compile-stylesheet
                    doc :base-uri (make-pathname :defaults xsl-path :name nil :type nil)))
         (lib (with-output-to-string (*out*)
                (let ((*indent* 0)
                      (*stylesheet-base* (make-pathname :defaults xsl-path :name nil :type nil))
                      (*stylesheet-path* xsl-path))
                  (emit-lib compiled name)))))
    (write-text (merge-pathnames "src/lib.rs" crate) lib)
    (write-stylesheet-manifests name crate)
    (format t "~&rust-stylesheet: ~a -> ~a (~d bytes of lib.rs)~%" (file-namestring xsl-path) (namestring crate) (length lib))
    crate))
