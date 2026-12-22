;;;; tools/typing-kernel-check.lisp — the typing kernel's law suite and
;;;; its oracle differentials.
;;;;
;;;; THREE TIERS, by what they need loaded and how long they take:
;;;;
;;;;   1. LAWS — the kernel alone, milliseconds. A lattice built from a
;;;;      table is a partial order whose join is a least upper bound;
;;;;      the occurrence algebra is an order with a hull join and an
;;;;      associative, monotone concatenation whose projection onto the
;;;;      four XPath indicators is a safe upper approximation; sequence
;;;;      types over an item order compose into an order with EMPTY and
;;;;      UNKNOWN where the conventions put them. Checked EXHAUSTIVELY
;;;;      over finite universes, not sampled. Two defects the second
;;;;      static-typing pass found by re-measuring a corpus score
;;;;      (docs/static-typing-scope.md §7) — an occurrence spelled two
;;;;      ways, the top type placed in the node set — are violations
;;;;      these laws would have named before any corpus ran.
;;;;
;;;;   2. PARITY — kernel vs the engine's own judgments, when the engine
;;;;      happens to be loaded (it is, in the gate): the kind lattice
;;;;      reified from src/types' table must agree with KIND-SUBTYPE-P
;;;;      on every pair; the atomic lattice from src/atomic-types' spine
;;;;      with SUBTYPE-OF-P; occurrence inclusion with
;;;;      OCCURRENCE-SUBTYPE-P; and sequence subsumption over kind tests
;;;;      with SEQUENCE-TYPE-SUBTYPE-P. This is the guard that lets
;;;;      static-type.lisp be re-based on the kernel without a
;;;;      behaviour change slipping through: projection ≡ instrument.
;;;;
;;;;   3. ORACLES — external, battle-tested deciders of the SAME
;;;;      judgment, reached by encoding: Z3's regular-expression theory
;;;;      decides sequence-type subsumption as language inclusion over
;;;;      an alphabet of item kinds; CDuce's semantic subtyping decides
;;;;      it over the same types written as CDuce sequence types of
;;;;      atoms. Both skip, and say so, when the tool is absent. They
;;;;      are the reason the kernel is trusted for the judgment rather
;;;;      than for agreeing with itself — and they are checked in BOTH
;;;;      directions, because an oracle that only sees under-resolution
;;;;      rewards a permissive leak (feedback_one_sided_oracle).
;;;;
;;;; Run cold:  tools/typing-kernel-check.sh          (laws + parity + oracles)
;;;;            tools/typing-kernel-check.sh --laws   (tier 1 only, ~1 s)

;; HARNESS-OS (internal record of 2026-12-15): the harness's operating-system needs, in Lisp
(eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp" #.(cl:or cl:*compile-file-truename* cl:*load-truename*)))
  (cl:funcall (cl:find-symbol "LOAD-WITHOUT-RELOAD" "LOAD-WITHOUT-RELOAD") "cl-xml-vocabularies/harness-os"))

(defpackage #:typing-kernel-check
  (:use #:cl)
  (:local-nicknames (#:tk #:cl-xml-vocabularies/typing-kernel))
  (:export #:check #:main))

(in-package #:typing-kernel-check)

;;; ---------------------------------------------------------------
;;; Fixtures — the two XML type tables AS DATA, copied here so tier 1
;;; needs nothing loaded. Tier 2 checks these copies against the
;;; live tables, so a drift between them is a failure, not a lie.
;;; ---------------------------------------------------------------

(defparameter +kind-edges+
  '((:document-node . :xnode) (:element . :xnode) (:attribute . :xnode)
    (:text . :xnode) (:comment . :xnode) (:processing-instruction . :xnode)
    (:namespace-node . :xnode) (:schema-element . :xnode) (:schema-attribute . :xnode)
    (:xnode . :node) (:jnode . :node)
    (:node . :item)
    (:map . :function) (:array . :function) (:function . :item)
    (:atomic-type . :item))
  "src/types/subtype-table.lisp's +ITEM-KIND-SUPERTYPE+, verbatim.")

(defparameter +abstract-kind-rows+
  '((:node :xnode :jnode)
    (:xnode :document-node :element :attribute :text :comment
     :processing-instruction :namespace-node)
    (:item :node :atomic-type :function))
  "src/types/subtype-table.lisp's +ABSTRACT-KIND-ALTERNATIVES+, verbatim:
   each abstract kind with the kinds a choice item type must cover for the
   abstract kind to be its subtype (2026-10-12).")

(defparameter +sweep-chain+ '(:motionless :consuming :free-ranging))
(defparameter +posture-chain+ '(:grounded :striding :climbing :roaming))

(defun kind-lattice () (tk:make-forest-lattice +kind-edges+))

(defun kind-type-system (l)
  (tk:make-type-system
   :name "item kinds"
   :item-leq (lambda (a b) (tk:lattice-leq l a b))
   :item-join (lambda (a b) (tk:lattice-join l a b))
   :item-top (tk:lattice-top l)))

;;; ---------------------------------------------------------------
;;; Reporting
;;; ---------------------------------------------------------------

(defvar *fails* '())
(defvar *n* 0)
(defvar *skips* '())

(defun chk (label ok)
  (incf *n*)
  (unless ok (push label *fails*)))

(defun skip (label reason)
  (push (format nil "~A: ~A" label reason) *skips*))

(defun %violations-ok (label violations)
  (chk (format nil "~A: ~D law violation~:P, first ~S"
               label (length violations) (first violations))
       (null violations)))

(defun %fn (name package)
  "The function named NAME in PACKAGE, or NIL when either is absent."
  (let ((p (find-package package)))
    (and p (let ((s (find-symbol name p))) (and s (fboundp s) (symbol-function s))))))

(defun %var (name package)
  "The value of the variable NAME in PACKAGE, or NIL when either is absent."
  (let ((p (find-package package)))
    (and p (let ((s (find-symbol name p))) (and s (boundp s) (symbol-value s))))))

;;; ---------------------------------------------------------------
;;; Tier 1 — laws
;;; ---------------------------------------------------------------

(defun check-laws ()
  (let ((kl (kind-lattice)))
    (%violations-ok "kind lattice" (tk:lattice-law-violations kl))
    (%violations-ok "sweep chain" (tk:lattice-law-violations (tk:make-chain-lattice +sweep-chain+)))
    (%violations-ok "posture chain" (tk:lattice-law-violations (tk:make-chain-lattice +posture-chain+)))
    ;; the atomic spine, when its zero-dep system is present
    (let ((spine (%var "*BUILTIN-SPINE*" "CL-XML-VOCABULARIES/ATOMIC-TYPES")))
      (if spine
          (%violations-ok "atomic lattice"
                          (tk:lattice-law-violations
                           (tk:make-forest-lattice
                            (loop for (name base) in spine
                                  when base collect (cons name base))
                            :top "anyAtomicType")))
          (skip "atomic lattice laws" "cl-xml-vocabularies/atomic-types not loaded")))
    ;; a chain's join is max, its meet is min
    (let ((c (tk:make-chain-lattice +sweep-chain+)))
      (chk "chain join is max" (eq (tk:lattice-join c :motionless :free-ranging) :free-ranging))
      (chk "chain meet is min" (eq (tk:lattice-meet c :consuming :free-ranging) :consuming)))
    ;; a tree order's meet of incomparable elements is NIL, not a guess
    (chk "incomparable meet is NIL" (null (tk:lattice-meet kl :element :attribute)))
    ;; their parent is xnode() since J2b (2026-10-15), node()'s child
    (chk "join of siblings is their parent" (eq (tk:lattice-join kl :element :attribute) :xnode))
    (chk "join across trees is top" (eq (tk:lattice-join kl :element :map) :item))
    ;; spec:xpath-40#id-generalized-node-types “Generalized Node Types”: `The type node() is equivalent to the choice type
    ;; jnode() | xnode()' (J2c, 2026-10-15)
    (chk "join of xnode() and jnode() is node()" (eq (tk:lattice-join kl :xnode :jnode) :node))
    (chk "join of element() and jnode() is node()" (eq (tk:lattice-join kl :element :jnode) :node))
    ;; an abstract kind's alternatives are kinds DIRECTLY under it, so the
    ;; join of any two of them is the abstract kind itself
    (loop for (kind . alternatives) in +abstract-kind-rows+
          do (chk (format nil "abstract ~(~a~): every alternative's parent is ~(~a~)" kind kind)
                  (every (lambda (a) (eq (cdr (assoc a +kind-edges+)) kind)) alternatives)))
    ;; constructors refuse what is not an order
    (chk "two parents refused"
         (handler-case (progn (tk:make-forest-lattice '((:a . :b) (:a . :c) (:b . :t) (:c . :t))) nil)
           (error () t)))
    (chk "cycle refused"
         (handler-case (progn (tk:make-forest-lattice '((:a . :b) (:b . :a)) :top :a) nil)
           (error () t)))
    (chk "two roots refused"
         (handler-case (progn (tk:make-forest-lattice '((:a . :b) (:c . :d))) nil)
           (error () t)))
    ;; occurrence
    (%violations-ok "occurrence algebra" (tk:occ-law-violations :bound 3))
    (chk "? ⊑ *" (tk:occ-leq tk:+occ-optional+ tk:+occ-star+))
    (chk "+ ⋢ ?" (not (tk:occ-leq tk:+occ-plus+ tk:+occ-optional+)))
    (chk "one ⊑ every indicator"
         (every (lambda (i) (tk:occ-leq tk:+occ-one+ (tk:indicator->occ i))) '(nil :? :* :+)))
    (chk "(2 . 3) projects to +" (eq (tk:occ->indicator (tk:occ 2 3)) :+))
    (chk "(0 . 2) projects to *" (eq (tk:occ->indicator (tk:occ 0 2)) :*))
    (chk "? , ? = (0 . 2)" (equal (tk:occ-concat tk:+occ-optional+ tk:+occ-optional+) (tk:occ 0 2)))
    (chk "one ∨ zero = ?" (equal (tk:occ-join tk:+occ-one+ tk:+occ-zero+) tk:+occ-optional+))
    ;; sequence types over the kind order
    (let ((ts (kind-type-system kl)))
      (%violations-ok "sequence types over kinds"
                      (tk:seq-law-violations ts (tk:lattice-elements kl) :bound 1))
      (chk "empty ⊑ element()*" (tk:seq-leq ts tk:+seq-empty+ (tk:seq :element tk:+occ-star+)))
      (chk "empty ⋢ element()" (not (tk:seq-leq ts tk:+seq-empty+ (tk:seq :element tk:+occ-one+))))
      (chk "element() ⋢ empty" (not (tk:seq-leq ts (tk:seq :element tk:+occ-one+) tk:+seq-empty+)))
      (chk "if-union of empty and element() is element()?"
           (equal (tk:seq-join ts tk:+seq-empty+ (tk:seq :element tk:+occ-one+))
                  (tk:seq :element tk:+occ-optional+)))
      ;; xnode()+ since J2b (2026-10-15): the XNode kinds' parent
      (chk "element() , attribute() is xnode()+ (2 . 2)"
           (equal (tk:seq-concat ts (tk:seq :element tk:+occ-one+) (tk:seq :attribute tk:+occ-one+))
                  (tk:seq :xnode (tk:occ 2 2))))
      (chk "unknown is refused by seq-leq"
           (handler-case (progn (tk:seq-leq ts tk:+unknown+ tk:+seq-empty+) nil)
             (error () t))))
    ;; rule tables
    (let ((rt (tk:make-rule-table
               :heads '((:a :cat-1 "") (:b :cat-1 "") (:c :cat-2 ""))
               :head-rules (list (cons :a (lambda (n) (declare (ignore n)) :typed)))
               :category-rules (list (cons :cat-1 (lambda (n) (declare (ignore n)) tk:+unknown+))))))
      (multiple-value-bind (total-p missing declining) (tk:rule-coverage rt)
        (chk "rule table: :c has no rule" (and (not total-p) (equal missing '(:c))))
        (chk "rule table: :b declines by category" (equal declining '(:b)))
        (chk "rule table: :a is its own rule" (eq (funcall (tk:rule-for rt :a) nil) :typed)))
      (chk "assert-rule-table-total signals"
           (handler-case (progn (tk:assert-rule-table-total rt "probe") nil)
             (error () t))))))

;;; ---------------------------------------------------------------
;;; Tier 2 — parity with the engine's own judgments, when loaded
;;; ---------------------------------------------------------------

(defun %engine-kind-test (kind)
  "The evaluator's ItemType IR for a bare kind. :item spells item();
   the :function family is a function-test with the wildcard; :jnode is
   jnode(), the JNode type's own IR (PARSER:JNODE-TYPE, J2c 2026-10-15)."
  (case kind
    (:function '(:function-test :wildcard))
    (:jnode '(:jnode-type :* nil))
    (:map '(:map-test))
    (:array '(:array-test))
    (t (list :kind-test kind))))

(defun check-parity ()
  (let ((kl (kind-lattice)))
    ;; the fixture IS the live table
    (let ((live (%var "+ITEM-KIND-SUPERTYPE+" "CL-XML-VOCABULARIES/TYPES")))
      (if live
          (chk "kind fixture equals src/types' table" (equal live +kind-edges+))
          (skip "kind fixture vs live table" "cl-xml-vocabularies/types not loaded")))
    (let ((live (%var "+ABSTRACT-KIND-ALTERNATIVES+" "CL-XML-VOCABULARIES/TYPES")))
      (if live
          (chk "abstract-kind fixture equals src/types' table" (equal live +abstract-kind-rows+))
          (skip "abstract-kind fixture vs live table" "cl-xml-vocabularies/types not loaded")))
    ;; kind-subtype-p on every pair
    (let ((ksp (%fn "KIND-SUBTYPE-P" "CL-XML-VOCABULARIES/TYPES")))
      (if ksp
          (let ((es (tk:lattice-elements kl)) (bad '()))
            (dolist (a es) (dolist (b es)
              (unless (eq (and (funcall ksp a b) t) (and (tk:lattice-leq kl a b) t))
                (push (list a b) bad))))
            (chk (format nil "kind lattice ≡ KIND-SUBTYPE-P (~D disagreements, first ~S)"
                         (length bad) (first bad))
                 (null bad)))
          (skip "kind lattice ≡ KIND-SUBTYPE-P" "cl-xml-vocabularies/types not loaded")))
    ;; atomic spine
    (let ((spine (%var "*BUILTIN-SPINE*" "CL-XML-VOCABULARIES/ATOMIC-TYPES"))
          (sop (%fn "SUBTYPE-OF-P" "CL-XML-VOCABULARIES/ATOMIC-TYPES")))
      (if (and spine sop)
          (let* ((al (tk:make-forest-lattice
                      (loop for (name base) in spine when base collect (cons name base))
                      :top "anyAtomicType"))
                 (names (mapcar #'first spine)) (bad '()))
            (dolist (a names) (dolist (b names)
              (unless (eq (and (funcall sop a b) t) (and (tk:lattice-leq al a b) t))
                (push (list a b) bad))))
            (chk (format nil "atomic lattice ≡ SUBTYPE-OF-P over ~D² pairs (~D disagreements, first ~S)"
                         (length names) (length bad) (first bad))
                 (null bad)))
          (skip "atomic lattice ≡ SUBTYPE-OF-P" "cl-xml-vocabularies/atomic-types not loaded")))
    ;; occurrence inclusion vs the evaluator's
    (let ((osp (%fn "OCCURRENCE-SUBTYPE-P" "CL-XML-VOCABULARIES/EVAL")))
      (if osp
          (let ((bad '()))
            (dolist (a '(nil :? :* :+)) (dolist (b '(nil :? :* :+))
              (unless (eq (and (funcall osp a b) t)
                          (tk:occ-leq (tk:indicator->occ a) (tk:indicator->occ b)))
                (push (list a b) bad))))
            (chk (format nil "occ-leq ≡ OCCURRENCE-SUBTYPE-P (~S)" bad) (null bad)))
          (skip "occ-leq ≡ OCCURRENCE-SUBTYPE-P" "cl-xml-vocabularies/eval not loaded")))
    ;; sequence subsumption over kind tests vs the evaluator's
    (let ((ssp (%fn "SEQUENCE-TYPE-SUBTYPE-P" "CL-XML-VOCABULARIES/EVAL")))
      (if ssp
          (let* ((ts (kind-type-system kl))
                 (kinds (remove :atomic-type (tk:lattice-elements kl)))
                 (types (cons (cons tk:+seq-empty+ '(:seq-type (:kind-test :empty-sequence)))
                              (loop for k in kinds
                                    append (loop for i in '(nil :? :* :+)
                                                 collect (cons (tk:seq k (tk:indicator->occ i))
                                                               (if i
                                                                   (list :seq-type (%engine-kind-test k) i)
                                                                   (list :seq-type (%engine-kind-test k))))))))
                 (bad '()))
            (dolist (a types) (dolist (b types)
              (let ((ours (tk:seq-leq ts (car a) (car b)))
                    (theirs (and (funcall ssp (cdr a) (cdr b)) t)))
                (unless (eq (and ours t) theirs)
                  (push (list (cdr a) (cdr b) :kernel ours :engine theirs) bad)))))
            (chk (format nil "seq-leq ≡ SEQUENCE-TYPE-SUBTYPE-P over ~D² kind types (~D disagreements, first ~S)"
                         (length types) (length bad) (first bad))
                 (null bad)))
          (skip "seq-leq ≡ SEQUENCE-TYPE-SUBTYPE-P" "cl-xml-vocabularies/eval not loaded")))))

;;; ---------------------------------------------------------------
;;; Tier 3 — oracles. One encoding, two deciders, both directions.
;;; ---------------------------------------------------------------

(defparameter +oracle-kinds+
  '(:item :node :element :attribute :text :function :map :array)
  "A slice of the kind lattice that spans both trees and all three
   depths. 8 kinds × 5 occurrences + empty = 41 types, 1,681 ordered
   pairs per oracle.")

(defparameter +oracle-occurrences+
  (list tk:+occ-one+ tk:+occ-optional+ tk:+occ-star+ tk:+occ-plus+ (tk:occ 2 3))
  "The four XPath spellings plus one bounded interval XPath cannot
   spell, so the oracle sees the kernel's algebra and not only its
   projection.")

(defun oracle-types ()
  (cons tk:+seq-empty+
        (loop for k in +oracle-kinds+
              append (loop for o in +oracle-occurrences+ collect (tk:seq k o)))))

(defun kind-letters (l kind)
  "The letters a kind test denotes: itself and every kind below it,
   read from the DECLARED EDGES, never from the kernel's order.

   ▶ Measured 2026-09-07: the first version asked LATTICE-LEQ, and a
   deliberately broken LATTICE-LEQ (denying the top) then broke the
   ENCODING in step with the judgment — every law went red and both
   oracles stayed green, because Z3 and CDuce were handed letter sets
   that already carried the defect. An oracle differential is only a
   differential if its encoding is derived from the data and not from
   the code under test."
  (declare (ignore l))
  (labels ((below-p (k)
             (loop for x = k then (cdr (assoc x +kind-edges+))
                   while x thereis (eq x kind))))
    (cons kind (remove-if-not (lambda (k) (and (not (eq k kind)) (below-p k)))
                              (remove-duplicates
                               (append (mapcar #'car +kind-edges+)
                                       (mapcar #'cdr +kind-edges+)))))))

(defun %run (program args input)
  (handler-case
      (multiple-value-bind (out err code)
          (uiop:run-program (cons program args)
                            :input (make-string-input-stream input)
                            :output :string :error-output :string
                            :ignore-error-status t)
        (values out err code))
    (error (e) (values "" (princ-to-string e) 127))))

(defun %which (name &rest extra-paths)
  "The first of EXTRA-PATHS that exists, else NAME found on PATH (in Lisp,
   HARNESS-OS:FIND-PROGRAM, internal record of 2026-12-15: it was which(1)), as a native
   namestring, or NIL."
  (or (some (lambda (p) (and (probe-file p) p)) extra-paths)
      (let ((p (harness-os:find-program name)))
        (and p (uiop:native-namestring p)))))

;;; --- Z3: sequence types as regular languages over kind letters ---

(defun z3-script (l types)
  "A python program that prints one `i j 0|1` line per ordered pair:
   1 iff L(A_i) ⊆ L(A_j), decided as unsat(x ∈ A_i ∧ x ∉ A_j)."
  (let ((letters (tk:lattice-elements l)))
    (with-output-to-string (s)
      (format s "from z3 import *~%S = SeqSort(IntSort())~%")
      (format s "def L(k): return Re(Unit(IntVal(k)))~%")
      (format s "def U(ks):~%  r = L(ks[0])~%  for k in ks[1:]: r = Union(r, L(k))~%  return r~%")
      (format s "def O(r, lo, hi):~%  return Loop(r, lo, hi) if hi is not None else (Star(r) if lo == 0 else Concat(Loop(r, lo, lo), Star(r)))~%")
      (format s "EMPTY = Re(Empty(S))~%")
      (format s "T = [~%")
      (dolist (ty types)
        (if (tk:seq-empty-p ty)
            (format s "  EMPTY,~%")
            (let ((ks (mapcar (lambda (k) (position k letters)) (kind-letters l (tk:seq-item ty))))
                  (o (tk:seq-occ ty)))
              (format s "  O(U([~{~D~^, ~}]), ~D, ~A),~%" ks (tk:occ-min o)
                      (if (eq (tk:occ-max o) :inf) "None" (tk:occ-max o))))))
      (format s "]~%")
      (format s "x = Const('x', S)~%")
      (format s "for i, a in enumerate(T):~%  for j, b in enumerate(T):~%")
      (format s "    s = Solver(); s.add(InRe(x, a), Not(InRe(x, b)))~%")
      (format s "    print(i, j, 1 if s.check() == unsat else 0)~%"))))

(defun check-z3 ()
  (let ((python (%which "python3")))
    (multiple-value-bind (out err code) (if python (%run python '("-c" "import z3; print(z3.get_version_string())") "") (values "" "" 127))
      (declare (ignore err))
      (if (not (zerop code))
          (skip "Z3 oracle" "python3 with the z3 module not available")
          (let* ((l (kind-lattice)) (ts (kind-type-system l)) (types (oracle-types))
                 (version (string-trim '(#\Newline) out)))
            (multiple-value-bind (out err code) (%run python '("-") (z3-script l types))
              (if (not (zerop code))
                  (chk (format nil "Z3 oracle ran (~A)" (subseq err 0 (min 200 (length err)))) nil)
                  (let ((bad '()) (rows 0))
                    (with-input-from-string (in out)
                      (loop for line = (read-line in nil) while line
                            do (let* ((parts (uiop:split-string line :separator " "))
                                      (i (parse-integer (first parts)))
                                      (j (parse-integer (second parts)))
                                      (z3 (string= (third parts) "1"))
                                      (ours (and (tk:seq-leq ts (nth i types) (nth j types)) t)))
                                 (incf rows)
                                 (unless (eq z3 ours)
                                   (push (list (nth i types) (nth j types) :kernel ours :z3 z3) bad)))))
                    (chk (format nil "Z3 ~A: ~D pairs read" version rows)
                         (= rows (* (length types) (length types))))
                    (chk (format nil "Z3 ~A ≡ seq-leq (~D disagreements, first ~S)"
                                 version (length bad) (first bad))
                         (null bad))))))))))

;;; --- CDuce: the same types as sequences of atoms ---

(defun cduce-type (l ty)
  (if (tk:seq-empty-p ty)
      "[]"
      (let* ((atoms (format nil "(~{`~(~A~)~^ | ~})"
                            (mapcar (lambda (k) (substitute #\_ #\- (symbol-name k)))
                                    (kind-letters l (tk:seq-item ty)))))
             (o (tk:seq-occ ty)) (lo (tk:occ-min o)) (hi (tk:occ-max o)))
        (with-output-to-string (s)
          (format s "[ ")
          (loop repeat lo do (format s "~A " atoms))
          (cond ((eq hi :inf) (format s "~A* " atoms))
                (t (loop repeat (- hi lo) do (format s "~A? " atoms))))
          (format s "]")))))

(defun check-cduce ()
  (let ((cduce (%which "cduce" (merge-pathnames ".opam/default/bin/cduce" (user-homedir-pathname)))))
    (if (not cduce)
        (skip "CDuce oracle" "cduce not found on PATH or under ~/.opam/default/bin")
        (let* ((l (kind-lattice)) (ts (kind-type-system l)) (types (oracle-types))
               (n (length types))
               (program (with-output-to-string (s)
                          (loop for i below n do
                            (loop for j below n do
                              ;; a coercion function type-checks iff A ⊑ B
                              (format s "let f_~D_~D (x : ~A) : ~A = x;;~%"
                                      i j (cduce-type l (nth i types)) (cduce-type l (nth j types))))))))
          (multiple-value-bind (out err code) (%run (namestring cduce) '() program)
            (declare (ignore err))
            (let ((version (multiple-value-bind (v) (%run (namestring cduce) '("--version") "")
                             ;; first line only: "CDuce, version <hash>"
                             (string-trim '(#\Newline #\Space)
                                          (subseq v 0 (or (position #\Newline v) (length v))))))
                  (verdicts (make-hash-table :test 'equal))
                  (bad '()))
              ;; each statement answers with `val f_i_j : …' or a Typing
              ;; error. The toplevel has no quiet mode (2026-09-07: `--quiet'
              ;; is not an option), so the banner and warnings ride along;
              ;; only the `val' lines are read.
              (with-input-from-string (in out)
                (loop for line = (read-line in nil) while line
                      do (let ((p (search "val f_" line)))
                           (when p
                             (let* ((name (subseq line (+ p 4) (position #\Space line :start (+ p 4))))
                                    (parts (uiop:split-string name :separator "_")))
                               (setf (gethash (list (parse-integer (second parts)) (parse-integer (third parts))) verdicts) t))))))
              (loop for i below n do
                (loop for j below n do
                  (let ((ours (and (tk:seq-leq ts (nth i types) (nth j types)) t))
                        (theirs (and (gethash (list i j) verdicts) t)))
                    (unless (eq ours theirs)
                      (push (list (nth i types) (nth j types) :kernel ours :cduce theirs) bad)))))
              (chk (format nil "CDuce ~A ran (exit ~D)" version code) (member code '(0 1 2)))
              (chk (format nil "CDuce ~A accepted the reflexive pairs (~D of ~D)"
                           version (loop for i below n count (gethash (list i i) verdicts)) n)
                   (loop for i below n always (gethash (list i i) verdicts)))
              (chk (format nil "CDuce ~A ≡ seq-leq (~D disagreements, first ~S)"
                           version (length bad) (first bad))
                   (null bad))))))))

;;; ---------------------------------------------------------------
;;; Entry points
;;; ---------------------------------------------------------------

(defun check (&key (parity t) (oracles t))
  "Returns (values PASS REPORT SKIPS)."
  (let ((*fails* '()) (*n* 0) (*skips* '()))
    (check-laws)
    (when parity (check-parity))
    (when oracles (check-z3) (check-cduce))
    (let ((report (if (null *fails*)
                      (format nil "typing-kernel-check: ~D checks, all pass~@[; skipped: ~{~A~^; ~}~]"
                              *n* (reverse *skips*))
                      (format nil "typing-kernel-check: ~D of ~D FAILED~%~{  - ~A~%~}~@[  skipped: ~{~A~^; ~}~%~]"
                              (length *fails*) *n* (reverse *fails*) (reverse *skips*)))))
      (values (null *fails*) report (length *skips*)))))

(defun main (&key (parity t) (oracles t))
  "Print the report and exit non-zero on failure — the shell runner's entry."
  (let ((start (get-internal-real-time)))
    (multiple-value-bind (pass report) (check :parity parity :oracles oracles)
      (format t "~&~A~%  (~,2F s)~%" report
              (/ (float (- (get-internal-real-time) start)) internal-time-units-per-second))
      (finish-output)
      (uiop:quit (if pass 0 1)))))
