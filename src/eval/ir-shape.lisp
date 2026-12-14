;;;; ir-shape.lisp — the OPERAND SHAPE of every XPath IR head, declared,
;;;; and a validator total over an IR tree.
;;;;
;;;; WHY. src/eval/ir-manifest.lisp declares WHICH heads exist; nothing
;;;; declared what follows each head. An interpreter tolerates that (each
;;;; consumer destructures what it needs); an emitter cannot — it must
;;;; walk every operand of every head, and a shape it hardcodes is a
;;;; second copy that drifts. The 2026-09-16 result-document landing
;;;; measured the cost: dotted pairs in the IR broke the streamability
;;;; walker, and no manifest could have caught it because manifests
;;;; declared heads, not shapes. This file is the shape column, and the
;;;; step before the `(:call …)` head (client-delivery-compiler s.7,
;;;; step 0): the migration of ~25 call-head consumers needs a validator
;;;; that names every mismatch.
;;;;
;;;; THE SHAPE LANGUAGE, deliberately small:
;;;;
;;;;   (HEAD MIN MAX STRICT)
;;;;
;;;;   MIN, MAX    operand count bounds; MAX is an integer or :REST.
;;;;   STRICT      1-based operand positions that MUST hold an XPath IR
;;;;               node — a cons headed by an XPath head, or a
;;;;               string-headed cons (a function call, the manifest's
;;;;               open door until `(:call …)` lands). A position written
;;;;               (N :OPTIONAL) may also be NIL. The symbol :REST-IR in
;;;;               STRICT means every operand is a node.
;;;;
;;;; Every operand NOT strict is DEEP-WALKED: the validator descends the
;;;; structure (conses, dotted tails, plists) and validates any cons it
;;;; meets whose car is a known head. So a binding list, a predicate
;;;; list or a map entry needs no declaration of its own for the IR
;;;; INSIDE it to be checked; what it gives up is the arity of that
;;;; container, which a later `+operand-forms+` can add. Integers in
;;;; predicate position, node tests, `(:root :node)` and `(:lookup …)`
;;;; are data the walk passes through.
;;;;
;;;; THE CORPUS IS THE ORACLE. These rows were written from the parser's
;;;; constructors (src/parser/grammar.lisp) and then held against every
;;;; expression the QT3 driver compiles and every stylesheet the XSLT30
;;;; driver compiles (test/…-driver.lisp record what VALIDATE-IR-TREE
;;;; returns; the gate's `ir-shape-conformance` suite reads the
;;;; recording). A row that disagrees with the corpus is red with the
;;;; head, the position and the operand printed; the row is corrected,
;;;; never the corpus.
;;;;
;;;; CONTEXTS. XSLT instruction bodies contain XPath IR and XPath IR
;;;; never contains instructions, but three keywords are heads in BOTH
;;;; vocabularies with different shapes (:sequence :if :variable). So
;;;; the walk carries a CONTEXT — :xpath or :xslt — and a table set per
;;;; context; a strict position is always XPath; an XSLT operand form
;;;; such as (:xpath ir) switches context for its operand. The XSLT
;;;; tables live beside the XSLT manifest in src/xslt/ir-shapes.lisp and
;;;; are passed in; this file knows only XPath.

(in-package #:cl-xml-vocabularies/eval)

(defparameter +xpath-ir-shapes+
  '(;; --- Primary --------------------------------------------------
    (:literal        1 1 ())
    (:number         1 1 ())
    (:qname-literal  2 2 ())
    (:variable       1 1 ())
    (:context-item   0 0 ())
    ;; (:call NAME . ARGS): NAME is data (a string or (:qfunc …)); every
    ;; argument from position 2 is a node.
    (:call           1 :rest ((:rest-ir-from 2)))
    (:placeholder    0 0 ())
    ;; (:keyword-argument NAME EXPR): NAME is data, EXPR a node.
    (:keyword-argument 2 2 (2))
    (:sequence       0 :rest (:rest-ir))
    ;; --- Compile stamps: the wrapped IR is the LAST operand ---------
    (:xpath-1.0-compat         1 1 (1))
    (:in-scope-namespaces      2 2 (2))
    (:default-collation        2 2 (2))
    (:static-base-uri          2 2 (2))
    (:default-element-namespace 2 2 (2))
    (:xpath-language-version   2 2 (2))
    ;; --- Arithmetic --------------------------------------------------
    (:+ 2 2 (1 2)) (:- 2 2 (1 2)) (:* 2 2 (1 2))
    (:div 2 2 (1 2)) (:idiv 2 2 (1 2)) (:mod 2 2 (1 2))
    (:neg 1 1 (1)) (:pos 1 1 (1))
    ;; --- Comparisons -------------------------------------------------
    (:= 2 2 (1 2)) (:/= 2 2 (1 2)) (:< 2 2 (1 2)) (:<= 2 2 (1 2)) (:> 2 2 (1 2)) (:>= 2 2 (1 2))
    (:eq 2 2 (1 2)) (:ne 2 2 (1 2)) (:lt 2 2 (1 2)) (:le 2 2 (1 2)) (:gt 2 2 (1 2)) (:ge 2 2 (1 2))
    (:is 2 2 (1 2)) (:precedes 2 2 (1 2)) (:follows 2 2 (1 2))
    (:is-not 2 2 (1 2)) (:precedes-or-is 2 2 (1 2)) (:follows-or-is 2 2 (1 2))
    ;; --- Logical / control / range -----------------------------------
    (:and 2 2 (1 2)) (:or 2 2 (1 2))
    (:if 3 3 (1 2 3))
    (:to 2 2 (1 2))
    ;; --- Binding: (bindings body); bindings are deep-walked --------
    (:for 2 2 (2)) (:let 2 2 (2)) (:some 2 2 (2)) (:every 2 2 (2))
    ;; --- Types: (expr type) -------------------------------------------
    (:cast 2 2 (1)) (:castable 2 2 (1)) (:treat 2 2 (1)) (:instance-of 2 2 (1))
    (:coerce 2 2 (1))
    ;; --- Set operators ------------------------------------------------
    (:union 2 2 (1 2)) (:intersect 2 2 (1 2)) (:except 2 2 (1 2))
    ;; --- Paths: steps are axis forms or expressions, deep-walked ----
    (:path      0 :rest ())
    (:filter    1 :rest (1))
    (:attribute 1 :rest ())
    ;; --- Higher-order ------------------------------------------------
    ;; 5 with its annotations, `:annotations ANNOTATIONS' (afl-fa FA1); 7
    ;; with the XQUF walker's `:updating t' (internal record of 2026-11-18)
    (:inline-fn    3 7 (3))
    (:named-fn-ref 2 2 ())
    ;; --- Operators / constructors ------------------------------------
    (:string-concat 2 2 (1 2)) (:simple-map 2 2 (1 2))
    (:pipeline 2 2 (1 2))
    (:but-with 2 2 (1 2))
    (:map-ctor     0 :rest ())
    (:square-array 0 :rest (:rest-ir))
    (:curly-array  1 1 (1))
    ;; --- Axes: (test . predicates) ---------------------------------
    (:child 1 :rest ()) (:descendant 1 :rest ()) (:descendant-or-self 1 :rest ())
    (:parent 1 :rest ()) (:ancestor 1 :rest ()) (:ancestor-or-self 1 :rest ())
    (:following-sibling 1 :rest ()) (:preceding-sibling 1 :rest ())
    (:following 1 :rest ()) (:preceding 1 :rest ()) (:self 1 :rest ())
    (:namespace 1 :rest ()) (:item 1 :rest ()))
  "(HEAD MIN MAX STRICT) for every head of +XPATH-IR-HEADS+ — see the
   file header. tools/ir-manifest-conformance.lisp holds this total
   over the manifest; the corpus holds it true.")

;;; ===================================================================
;;; The validator
;;; ===================================================================

(defparameter +ir-opaque-forms+
  '(:seq-type :single-type :fn-param :atomic-type :kind-test)
  "Forms the walk does NOT descend: sequence types and their parts.
   A SequenceType is data to the evaluator — `(:seq-type item-type
   occurrence)`, `(:single-type atomic-type :optional)`, an inline
   function's `(:fn-param name type)` — and its occurrence markers are
   spelled with the keywords :+ :* :optional, which a deep walk that
   knew only heads would take for an arithmetic operator (measured
   2026-09-17: `(:+)` and `(:*)` reported as arity-under from inside
   types). Declared so an emitter knows the type sub-language begins
   here; the type grammar has its own manifest to come.")

(defun canonicalize-call-spelling (ir)
  "IR with every function call in the LEGACY spelling — a string or
   (:qfunc prefix local) head over a proper argument list — rewritten
   to (:call NAME . ARGS), recursively; everything else structurally
   copied, and the sequence-type sub-language (+IR-OPAQUE-FORMS+ above)
   left untouched, because a kind test's name form `(\"a\")` is a
   string-headed list that is not a call. For readers of IR recorded
   BEFORE 2026-09-17 (the fuzz ledger's findings); the parser has
   emitted :call since. Walks elements, never tails. Lives HERE, after
   the table it reads: in ir-manifest.lisp it was a forward reference
   to a special, the cold-compile guard's own class (gate 13)."
  (labels ((walk (x)
             (cond
               ((not (consp x)) x)
               ((and (keywordp (car x)) (member (car x) +ir-opaque-forms+)) x)
               ((and (not (eq (car x) :call)) (call-ir-p x))
                (list* :call (call-name x) (mapcar #'walk (call-args x))))
               (t (loop with tail = x
                        while (consp tail)
                        collect (walk (car tail)) into elements
                        do (setf tail (cdr tail))
                        finally (return (if tail (nconc elements tail) elements)))))))
    (walk ir)))

(defun %shape-row (head context xslt-shapes xslt-operand-forms)
  "The shape row for HEAD in CONTEXT, and the context its operands are
   in. In :xslt context an XSLT head or operand form wins; an XPath head
   found there switches to :xpath. Returns (values ROW CONTEXT) or NIL."
  (ecase context
    (:xpath (let ((row (assoc head +xpath-ir-shapes+)))
              (and row (values row :xpath))))
    (:xslt (let ((row (or (assoc head xslt-shapes) (assoc head xslt-operand-forms))))
             (if row
                 (values row :xslt)
                 (let ((xrow (assoc head +xpath-ir-shapes+)))
                   (and xrow (values xrow :xpath))))))))

(defun %ir-node-p (x context xslt-shapes xslt-operand-forms)
  "Is X something a strict position accepts: a cons headed by a known
   head, or a function CALL — whose head is a string (an unprefixed
   name) or a cons (a prefixed name, `(:qfunc prefix local)`; the
   corpus showed the second spelling on 2026-09-17: `xs:double(1)`).
   Both call spellings are the manifest's open door until `(:call …)`
   lands."
  (and (consp x)
       (or (stringp (car x))
           (and (consp (car x)) (eq (car (car x)) :qfunc))
           (and (keywordp (car x))
                (%shape-row (car x) context xslt-shapes xslt-operand-forms)))))

(defun %operands (form)
  "FORM's operands as a proper list, and whether the tail was dotted
   (a non-NIL atom in cdr position, or a cdr that is a cons chain
   ending in one). (:copy … select . body) is a proper list in
   practice — BODY is a list — but the walk must not assume it."
  (let ((ops '()) (dotted nil))
    (loop with x = (cdr form)
          while (consp x)
          do (push (car x) ops)
             (setf x (cdr x))
          finally (when x (setf dotted t) (push x ops)))
    (values (nreverse ops) dotted)))

(defun validate-ir-tree (form &key (context :xpath) xslt-shapes xslt-operand-forms)
  "Walk FORM totally and return (values VIOLATIONS HEADS-SEEN LEGACY-CALLS):
   VIOLATIONS a list of (HEAD KIND DETAIL) with KIND one of
   :arity-under :arity-over :dotted-tail :strict-not-node and DETAIL a
   short string naming the node and the form that held it — empty when
   every known-headed cons in FORM conforms to its row; HEADS-SEEN the
   list of heads the walk validated, so a corpus run can say which
   heads it never exercised; LEGACY-CALLS the number of function calls
   met in the pre-2026-09-17 spelling — a string or (:qfunc …) headed
   cons rather than (:call …) — the count the call-head migration
   ratchets to zero. CONTEXT is :xpath (the default) or :xslt;
   XSLT-SHAPES and XSLT-OPERAND-FORMS are the XSLT tables
   (src/xslt/ir-shapes.lisp), NIL when validating bare XPath. Forms
   headed by a member of +IR-OPAQUE-FORMS+ are not descended.

   STRICT specs: N (position N is a node), (N :optional) (a node or
   NIL), :rest-ir (every operand is a node), (:rest-ir-from N) (every
   operand from position N on is a node)."
  (let ((violations '())
        (heads-seen '())
        (legacy-calls 0)
        (seen (make-hash-table :test 'eq)))
    (labels ((short (x)
               (let ((*print-length* 5) (*print-level* 2) (*print-case* :downcase)
                     (*print-pretty* nil))
                 (let ((s (prin1-to-string x)))
                   (if (> (length s) 80) (concatenate 'string (subseq s 0 79) "…") s))))
             (note (head kind detail parent)
               (push (list head kind (if parent
                                         (format nil "~a — in ~a" detail (short parent))
                                         detail))
                     violations))
             (strict-spec (pos strict)
               "The spec governing operand POS, or NIL when it is deep-walked."
               (or (find pos strict :key (lambda (s) (if (consp s) (first s) s)))
                   (and (member :rest-ir strict) :rest-ir)
                   (let ((from (find :rest-ir-from strict :key (lambda (s) (and (consp s) (first s))))))
                     (and from (>= pos (second from)) :rest-ir))))
             (walk (x ctx parent)
               (cond
                 ((not (consp x)) nil)
                 ((gethash x seen) nil)
                 (t
                  (setf (gethash x seen) t)
                  (let ((head (car x)))
                    (cond
                      ((and (keywordp head) (member head +ir-opaque-forms+))
                       nil)
                      ((keywordp head)
                       (multiple-value-bind (row row-ctx)
                           (%shape-row head ctx xslt-shapes xslt-operand-forms)
                         (if row
                             (node x row row-ctx parent)
                             (walk-operands (cdr x) ctx x))))
                      ((and (or (stringp head)
                                (and (consp head) (eq (car head) :qfunc)))
                            ;; …with a PROPER argument list: a namespace
                            ;; alist entry ("xsl" . "uri") inside a stamp
                            ;; is a string-headed cons in XPath context
                            ;; and is not a call (380,428 of them on the
                            ;; first full-corpus count, 2026-09-17).
                            (listp (cdr x)) (null (cdr (last x))))
                       ;; A function call in the LEGACY spelling —
                       ;; string head or (:qfunc prefix local) head.
                       ;; Counted; arguments deep-walked. In XSLT
                       ;; context a string-headed cons may be a
                       ;; with-param row, which the same walk serves and
                       ;; the same count, conservatively, includes.
                       ;; Counted only where the reading is certain: a
                       ;; (:qfunc …) head anywhere, a string head in
                       ;; XPath context. In XSLT context a string-headed
                       ;; cons is usually a with-param row (11,776 of
                       ;; them on the first count, 2026-09-17).
                       ;; …and a (:qfunc …)-headed cons in XSLT context
                       ;; is a function-table entry keyed by name
                       ;; (23,274 on the second count). XPath context
                       ;; only: there every such cons is a call.
                       (when (eq ctx :xpath)
                         (incf legacy-calls))
                       (walk-operands (cdr x) ctx x))
                      (t (walk head ctx x) (walk-operands (cdr x) ctx x)))))))
             (walk-operands (ops ctx parent)
               (loop with x = ops
                     while (consp x)
                     do (walk (car x) ctx parent)
                        (setf x (cdr x))))
             (node (x row ctx parent)
               (destructuring-bind (head min max strict) row
                 (push head heads-seen)
                 (multiple-value-bind (ops dotted) (%operands x)
                   (let ((n (length ops)))
                     (when dotted
                       (note head :dotted-tail (short x) parent))
                     (when (< n min)
                       (note head :arity-under (format nil "~d operands, min ~d: ~a" n min (short x)) parent))
                     (when (and (integerp max) (> n max))
                       (note head :arity-over (format nil "~d operands, max ~d: ~a" n max (short x)) parent))
                     (loop for op in ops
                           for pos from 1
                           do (let* ((spec (strict-spec pos strict))
                                     (optional (and (consp spec) (member :optional spec))))
                                (cond
                                  ((and spec (null op) optional) nil)
                                  (spec
                                   (if (%ir-node-p op :xpath xslt-shapes xslt-operand-forms)
                                       (walk op :xpath x)
                                       (note head :strict-not-node
                                             (format nil "position ~d: ~a" pos (short op)) x)))
                                  (t (walk op ctx x))))))))))
      (walk form context nil))
    (values (nreverse violations) (remove-duplicates heads-seen) legacy-calls)))
