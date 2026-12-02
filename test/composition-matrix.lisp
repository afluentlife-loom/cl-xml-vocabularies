;;;; composition-matrix.lisp — the declared-domain tables as a GRAPH.
;;;;
;;;; Every other matrix in this directory is SINGLE-NODE: cast-matrix
;;;; enumerates (source-kind × target-type), compare-matrix (type ×
;;;; type) — one table's own domain, predicted from engine data,
;;;; arbitrated against Saxon, frozen, with a generated divergence
;;;; ledger. That pattern is complete and it works.
;;;;
;;;; It also cannot see the defects this codebase actually produced.
;;;; The 2026-08-27 door-census arcs found five, and EVERY ONE was an
;;;; EDGE defect rather than a node defect:
;;;;
;;;;   apply-xs-constructor's "permissive arm"  a FALSE POSITIVE — the
;;;;                                           node read without the
;;;;                                           gate in front of it
;;;;   xsd-boolean-lexical's trim              a shared node given ONE
;;;;                                           caller's regime
;;;;   fn:filter EBV vs conversion rules       wrong edge wired
;;;;   the whiteSpace deferral note            blast radius estimated
;;;;                                           from the node alone
;;;;   SPARQL query-text vs data-borne literal two paths to one
;;;;                                           judgment, disagreeing
;;;;
;;;; None is "this table has a wrong row". Leak and starvation are
;;;; both WITHIN-table obligations, so a per-node guard is structurally
;;;; blind to all five — which is why `fn/filter.xml 17/17` and "the
;;;; gate could not see it" kept recurring in those arcs.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; The third proof obligation
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;;   LEAK        — too permeable: accepts what the spec refuses.
;;;;   STARVATION  — too impermeable: refuses what the spec admits.
;;;;   DIVERGENCE  — two PATHS to one judgment that disagree.        <—
;;;;
;;;; Leak and starvation are properties of a cell. Divergence is a
;;;; property of an EDGE PAIR, and it is the one this codebase keeps
;;;; producing.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Why it is checkable BEFORE anything runs
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; A shared judgment node has an implementation with its own regime
;;;; (does it collapse whitespace? is it case-sensitive?). Each in-edge
;;;; declares the regime ITS spec demands, and what the caller does
;;;; before delegating. So for every edge:
;;;;
;;;;     effective(edge) = preprocess(edge) ∘ regime(node)
;;;;     OBLIGATION: effective(edge) ≡ declared(edge)
;;;;
;;;; When two edges demand different regimes and neither preprocesses,
;;;; NO single implementation satisfies both — and that is a
;;;; contradiction in the DECLARATION, visible with no engine, no
;;;; corpus and no oracle. `check-composition` is that check.
;;;;
;;;; KILL FLOOR (the house rule: an instrument must rediscover a known
;;;; defect before its novel findings are trusted — the EBV census had
;;;; to recover op-logical-and first). This one must report the
;;;; d171e8d trim regression from the declaration alone.
;;;; `check-composition-kill-floor` runs exactly that, by re-declaring
;;;; the node with d171e8d's regime and requiring a contradiction.

(defpackage #:composition-matrix
  (:use #:cl)
  (:local-nicknames (#:xt #:cl-xml-vocabularies/types)
                    (#:xe #:cl-xml-vocabularies/eval))
  (:export #:judgments #:edges #:cells #:check #:check-composition
           #:check-composition-kill-floor #:check-node-regime #:check-observability
           #:*known-blind-spots* #:report))

(in-package #:composition-matrix)

;;; ===================================================================
;;; The judgment nodes — shared decisions with more than one caller
;;; ===================================================================

(defparameter *judgments*
  '((:xsd-boolean-lexical
     :impl "XT:XSD-BOOLEAN-LEXICAL"
     :spec "XSD 1.1 Part 2 §3.3.2.1"
     ;; The DECLARED LEXICAL SPACE — the whole of it. Anything else is
     ;; outside, and what "outside" COSTS is the edge's business.
     :domain ("true" "false" "1" "0")
     ;; What the implementation itself does. Deliberately :RAW — the
     ;; lexical space is the four strings and nothing more; whiteSpace
     ;; is a per-CONTEXT processing step, so it belongs on the edges.
     ;; This slot held :COLLAPSE for one day (d171e8d) and that is the
     ;; kill floor below.
     :regime (:whitespace :raw :case :sensitive)))
  "Judgments with more than one implementation path. One entry per
   SHARED node; single-caller decisions are not compositions and are
   the existing per-node matrices' business.")

;;; ===================================================================
;;; The edges — one per path INTO a judgment
;;; ===================================================================
;;;
;;; :REGIME     what the edge's own spec demands of the lexical form.
;;; :PREPROCESS what the CALLER does before delegating to the node.
;;; :PROBE      how to exercise this path end-to-end.
;;; :REFUSAL    what the path does with a form outside the space —
;;;             this is the "judgment shared, consequence not" finding
;;;             from the boolean census, made data.

(defparameter *edges*
  '((:xpath-cast
     :into :xsd-boolean-lexical
     :spec "F&O 3.0 §17 + §18.2 (casting collapses per the whiteSpace facet)"
     :regime (:whitespace :collapse :case :sensitive)
     :preprocess (:whitespace :collapse)
     :probe :xpath-cast
     :refusal :forg0001
     :observes (:true :false :outside))

    (:xpath-castable
     :into :xsd-boolean-lexical
     :spec "F&O 3.0 §18.2 — same regime, boolean answer"
     :regime (:whitespace :collapse :case :sensitive)
     :preprocess (:whitespace :collapse)
     :probe :xpath-castable
     :refusal :false
     :observes (:true :false :outside))

    (:sparql-cast-builtin
     :into :xsd-boolean-lexical
     :spec "SPARQL 1.1 §17.5 imports the XPath constructors → F&O 18.2"
     :regime (:whitespace :collapse :case :sensitive)
     :preprocess (:whitespace :collapse)
     :probe :sparql-cast
     ;; A cast FAILURE and a legitimate FALSE both drop the row, so the
     ;; direct surface is LOSSY; `!` is the separating context, and it
     ;; is implemented — the probe uses it. This is the one-sided
     ;; oracle from the boolean census, discharged.
     :refusal :drop-row
     :observes (:true :not-true)
     :separator "!(·) — negation re-splits false from type-error"
     :separator-status :implemented)

    ;; The edge that broke. RDF 1.1 Concepts §3.3 judges a literal by
    ;; its lexical form AS WRITTEN — a Turtle literal has no
    ;; facet-processing step — so this edge demands :RAW and does no
    ;; preprocessing. Under a node that collapses, it is unsatisfiable.
    (:sparql-literal
     :into :xsd-boolean-lexical
     :spec "RDF 1.1 Concepts §3.3 (raw lexical form) + SPARQL §17.2 (ill-typed ⇒ type error)"
     :regime (:whitespace :raw :case :sensitive)
     :preprocess ()
     :probe :sparql-literal
     :refusal :drop-row
     :observes (:true :not-true)
     :separator "!(·) — negation re-splits false from ill-typed"
     :separator-status :implemented)

    (:xsi-nil
     :into :xsd-boolean-lexical
     :spec "XSD: the xsi:nil attribute is declared xs:boolean (whiteSpace=collapse)"
     :regime (:whitespace :collapse :case :sensitive)
     :preprocess (:whitespace :collapse)
     :probe :xsi-nil
     ;; LOSSY, and the loss is INDIFFERENT — a stronger claim than
     ;; "no separator declared", because it is CHECKED rather than
     ;; assumed. The accessor is two-valued: anything not true/1 is
     ;; simply not nilled, so `false` and `outside the space` are
     ;; conflated. Enumerating its consumers (2026-08-27) shows every
     ;; one takes the BOOLEAN and nothing else —
     ;;
     ;;   nav:annotation-typed-value   nilled ⇒ empty typed value
     ;;   nav:%kind-test-type-ok-p     nilled excluded from element(*,T)
     ;;   xe:check-item-type           same judgment, XPath side
     ;;   fn:nilled                    returns it
     ;;
     ;; — so a value this accessor calls not-nilled behaves IDENTICALLY
     ;; whether it is `false` or `garbage`. A defect moving something
     ;; WITHIN that set has no observable consequence on this path; one
     ;; moving something INTO true is caught by the truthy cells. The
     ;; kernel is therefore sound to ignore HERE.
     ;;
     ;; This edge was briefly declared a MISSING EDGE, on the strength
     ;; of a real but SEPARATE finding: schema validity never checked
     ;; the xsi:nil attribute's own value, so `xsi:nil="garbage"`
     ;; validated. That was the wrong home for it — validity is a
     ;; DIFFERENT edge (declared below), and closing it does not make
     ;; THIS accessor any less two-valued. The blind-spot entry was
     ;; withdrawn and the gap left to stand on its own merits.
     ;;
     ;; It then did: a rough edge that is harmless still costs
     ;; ATTENTION every time someone trips over it, and re-deriving
     ;; "this is fine" is a recurring tax that documentation only
     ;; partly pays. Smoothed 2026-08-27 — and the smoothing found a
     ;; LIVE divergence the harmlessness argument had missed, because
     ;; the argument was about THIS edge and the defect was between
     ;; this edge and the validity one (see :XSI-NIL-VALIDITY).
     :refusal :false
     :observes (:true :not-true)
     :separator-status :indifferent)

    ;; The separating context for :XSI-NIL, now that it exists. XSD
    ;; declares the attribute type="xs:boolean", so cvc-attribute
    ;; applies and this door is EXACT where the accessor is
    ;; two-valued: it tells `false` (valid, not nilled) from `garbage`
    ;; (invalid) — the distinction the accessor cannot make and does
    ;; not need. Two doors on one attribute, agreeing, which is the
    ;; only reason two doors are allowed.
    (:xsi-nil-validity
     :into :xsd-boolean-lexical
     :spec "XSD 1.1: xsi:nil is declared type=\"xs:boolean\"; cvc-attribute"
     :regime (:whitespace :collapse :case :sensitive)
     :preprocess (:whitespace :collapse)
     :probe :xsi-nil-validity
     :refusal :invalid
     :observes (:true :false :outside))

    (:xsd-validation
     :into :xsd-boolean-lexical
     :spec "XSD 1.1 §4.3.6 whiteSpace, applied before the lexical mapping"
     :regime (:whitespace :collapse :case :sensitive)
     :preprocess (:whitespace :collapse)
     :probe :xsd-validate
     :refusal :invalid
     :observes (:true :false :outside)))
  "One entry per PATH into a judgment. The set is the artifact: an
   edge nobody declared is a path nobody checked, and that is exactly
   how the trim regression reached four callers unnoticed.")

(defun judgments () *judgments*)
(defun edges () *edges*)

(defun judgment (key) (cdr (assoc key *judgments*)))
(defun edges-into (key)
  (remove-if-not (lambda (e) (eq (getf (cdr e) :into) key)) *edges*))

;;; ===================================================================
;;; The regime lattice — the precondition the algebra needs
;;; ===================================================================
;;;
;;; Composition of normalisation regimes is JOIN in a lattice ordered
;;; by how much they normalise, and the whole static check depends on
;;; that lattice EXISTING. For whitespace it is a chain:
;;;
;;;     raw  ⊑  replace  ⊑  collapse
;;;
;;; so joins and meets are max and min. Independent axes are fine — a
;;; product of lattices, meet computed componentwise. What is NOT fine
;;; is regimes that CONFLICT rather than order (one edge wanting NFC,
;;; another NFD): there is no join, the semilattice breaks, and the
;;; word problem in the free monoid on transformations is undecidable
;;; in general.
;;;
;;; So lattice membership is a PRECONDITION, checked and refused rather
;;; than assumed. This is the closed-set discipline the whole
;;; instrument rests on: the check is decidable exactly to the extent
;;; that the regime algebra is closed and finite, and an axis that
;;; leaves the lattice must be REFUSED loudly rather than silently
;;; given a meaningless meet.

(defparameter *regime-lattice*
  '((:whitespace (:raw :replace :collapse))
    (:case       (:sensitive :fold)))
  "Axis → its chain, least-normalising first. Membership is checked;
   an axis or value outside this table makes the meet undefined and
   CHECK-COMPOSITION refuses instead of computing one.")

(defun regime-rank (axis value)
  (position value (second (assoc axis *regime-lattice*))))

(defun regime-lattice-ok-p (judgments edges)
  "(values OK FINDINGS) — every declared regime value lies in its
   axis's chain. The precondition for meet/join to mean anything."
  (let ((bad '()))
    (flet ((scan (where plist)
             (loop for axis in '(:whitespace :case)
                   for v = (getf plist axis)
                   when (and v (null (regime-rank axis v)))
                     do (push (list :where where :axis axis :value v) bad))))
      (dolist (j judgments) (scan (car j) (getf (cdr j) :regime)))
      (dolist (e edges)
        (scan (car e) (getf (cdr e) :regime))
        (scan (car e) (getf (cdr e) :preprocess))))
    (values (null bad) (nreverse bad))))

(defun meet-regime (axis values)
  "⋀ over an axis's chain. NIL if any value is off-lattice."
  (let ((ranks (mapcar (lambda (v) (regime-rank axis v)) values)))
    (when (every #'identity ranks)
      (nth (reduce #'min ranks) (second (assoc axis *regime-lattice*))))))

(defun join-regime (axis a b)
  (let ((ra (regime-rank axis a)) (rb (regime-rank axis b)))
    (when (and ra rb)
      (nth (max ra rb) (second (assoc axis *regime-lattice*))))))

;;; ===================================================================
;;; The STATIC obligation — divergence, with no engine
;;; ===================================================================

(defun compose-regime (preprocess node-regime)
  "effective(edge) = preprocess(edge) ⊔ regime(node), the JOIN in the
   regime lattice. A caller that normalises more than the node makes
   the node's own behaviour unobservable; a caller that does nothing
   inherits it. Absent preprocessing is the lattice bottom, not a
   missing value."
  (list :whitespace (join-regime :whitespace
                                 (or (getf preprocess :whitespace) :raw)
                                 (getf node-regime :whitespace))
        :case (join-regime :case
                           (or (getf preprocess :case) :sensitive)
                           (getf node-regime :case))))

(defun check-composition (&key verbose (judgments *judgments*) (edges *edges*))
  "The DIVERGENCE obligation, discharged statically. (values OK FINDINGS).

   THE THEOREM. Every edge must satisfy ρ̂_e ⊔ ν = ρ_e. Solving that
   system for the shared node's regime ν gives one inequality:

       ν  ⊑  ⋀_{e ∈ in(J)} ρ_e

   *the shared node's regime must be at most the MEET of its edges'
   regimes* — which is `a purer door serves more regimes` as something
   computable before the door is written. With a corollary: the edges
   permitted to delegate WITHOUT preprocessing are exactly those
   sitting AT the meet; anything above it must normalise up to its own
   regime first.

   Reported meet-first on purpose. The per-edge form says which
   squares fail to commute — symptoms, N of them. The meet says what ν
   must become — one finding that names the repair.

   Refuses rather than answers when a declared regime is off-lattice:
   with no meet the question is not merely unanswered, it is
   ill-posed."
  (let ((findings '()))
    (multiple-value-bind (lattice-ok bad) (regime-lattice-ok-p judgments edges)
      (unless lattice-ok
        (dolist (b bad)
          (push (list :kind :off-lattice :where (getf b :where)
                      :axis (getf b :axis) :value (getf b :value))
                findings))
        (when verbose
          (format t "~&  REFUSING: regime~P off the lattice — no meet exists~%"
                  (length bad)))
        (return-from check-composition (values nil (nreverse findings)))))
    (dolist (j judgments)
      (let* ((key (car j)) (node (cdr j))
             (node-regime (getf node :regime))
             (ins (remove-if-not (lambda (e) (eq (getf (cdr e) :into) key)) edges)))
        (when ins
          ;; THE THEOREM, per axis
          (loop for axis in '(:whitespace :case)
                for m = (meet-regime axis (mapcar (lambda (e)
                                                    (getf (getf (cdr e) :regime) axis))
                                                  ins))
                for nu = (getf node-regime axis)
                do (when (and m nu (> (regime-rank axis nu) (regime-rank axis m)))
                     (push (list :kind :above-meet :judgment key :axis axis
                                 :node nu :meet m
                                 :witnesses (mapcar #'car
                                              (remove-if-not
                                               (lambda (e) (eq (getf (getf (cdr e) :regime) axis) m))
                                               ins)))
                           findings))
                   ;; the corollary: raw-delegating edges must sit AT the meet
                   (dolist (e ins)
                     (let ((pre (or (getf (getf (cdr e) :preprocess) axis)
                                    (if (eq axis :whitespace) :raw :sensitive)))
                           (dec (getf (getf (cdr e) :regime) axis)))
                       (when (and m (eq pre (first (second (assoc axis *regime-lattice*))))
                                  (not (eq dec m)))
                         (push (list :kind :delegates-raw-above-meet
                                     :judgment key :edge (car e) :axis axis
                                     :declared dec :meet m)
                               findings)))))
          ;; per-edge detail — the squares, as secondary evidence
          (dolist (e ins)
            (let* ((edge (cdr e))
                   (effective (compose-regime (getf edge :preprocess) node-regime))
                   (declared (getf edge :regime)))
              (loop for axis in '(:whitespace :case)
                    unless (eq (getf effective axis) (getf declared axis))
                      do (push (list :kind :square :judgment key :edge (car e)
                                     :axis axis :declared (getf declared axis)
                                     :effective (getf effective axis)
                                     :spec (getf edge :spec))
                               findings)))))))
    (setf findings (nreverse findings))
    (when verbose
      (if (null findings)
          (format t "~&  composition: ~D edge~:P over ~D judgment~:P, ν ⊑ ⋀ρ_e holds~%"
                  (length edges) (length judgments))
          (dolist (f findings)
            (case (getf f :kind)
              (:above-meet
               (format t "~&  DIVERGENCE ~(~a~): ν must be ⊑ ⋀ρ_e = ~S on ~A, ~
                          declared ~S — witness~P ~S~%"
                       (getf f :judgment) (getf f :meet) (getf f :axis)
                       (getf f :node) (length (getf f :witnesses)) (getf f :witnesses)))
              (:delegates-raw-above-meet
               (format t "~&  DIVERGENCE ~(~a~) delegates unnormalised but declares ~S ~
                          above the meet ~S on ~A~%"
                       (getf f :edge) (getf f :declared) (getf f :meet) (getf f :axis)))
              (t
               (format t "~&  square ~(~a~) → ~(~a~): ~A declared ~S, effective ~S~%"
                       (getf f :edge) (getf f :judgment) (getf f :axis)
                       (getf f :declared) (getf f :effective)))))))
    (values (null findings) findings)))

(defun check-composition-kill-floor (&key verbose)
  "THE KILL FLOOR. Re-declare the node with d171e8d's regime — the
   one-day-old defect where XT:XSD-BOOLEAN-LEXICAL trimmed — and
   require the static check to report a contradiction on the RDF
   literal edge, which demands the raw form.

   An instrument that cannot rediscover a defect we already understand
   has not earned belief in the ones it finds next. Returns (values
   PASS FAIL)."
  (let* ((broken (list (cons :xsd-boolean-lexical
                             (list :impl "XT:XSD-BOOLEAN-LEXICAL (d171e8d)"
                                   :spec "XSD 1.1 Part 2 §3.3.2.1"
                                   :domain '("true" "false" "1" "0")
                                   :regime '(:whitespace :collapse :case :sensitive)))))
         (pass 0) (fail 0))
    (multiple-value-bind (ok findings) (check-composition :judgments broken)
      (let ((caught (or (find :above-meet findings :key (lambda (f) (getf f :kind)))
                        (find :sparql-literal findings :key (lambda (f) (getf f :edge))))))
        (cond
          ((and (not ok) caught)
           (incf pass)
           (when verbose
             (format t "~&  + kill floor: the d171e8d regime is REFUSED ~
                        statically — ν ⊑ ⋀ρ_e = ~S required, declared ~S ~
                        (witness ~S)~%"
                     (getf caught :meet) (getf caught :node)
                     (getf caught :witnesses))))
          (t
           (incf fail)
           (format t "~&  x kill floor: the d171e8d regime was NOT caught ~
                      (ok=~S findings=~S) — this instrument cannot see a ~
                      defect it was built from, so its other answers ~
                      are not evidence~%" ok findings)))))
    ;; ...and the converse: the CURRENT declaration must be clean, or
    ;; the kill floor above proves nothing but that the check always
    ;; fires (the uniform-answer tell).
    (multiple-value-bind (ok findings) (check-composition)
      (cond (ok (incf pass)
                (when verbose
                  (format t "~&  + kill floor converse: the shipped ~
                             declaration is clean~%")))
            (t (incf fail)
               (format t "~&  x kill floor converse: the SHIPPED ~
                          declaration contradicts: ~S~%" findings))))
    (values pass fail)))

;;; ===================================================================
;;; Cells — the generated data, one per (value × edge)
;;; ===================================================================

(defparameter *values*
  '(;; lexeme          in-space  padded-variant-too
    ("true"            t   t)
    ("false"           t   t)
    ("1"               t   t)
    ("0"               t   t)
    ("TRUE"            nil t)   ; case — outside the space
    ("True"            nil nil)
    ("yes"             nil nil)
    ("tr ue"           nil nil) ; internal whitespace — outside either way
    (""                nil nil))
  "Representatives: the whole declared space, plus the near-misses the
   census found. PADDED says whether to ALSO emit a whitespace-padded
   variant — that is the axis the edges disagree on, so it is where
   the composition cells live.")

(defun expected (value in-space padded edge)
  "The DECLARED answer for this cell — computed from the edge's regime
   and the node's domain, never from the engine."
  (let ((effective (if padded
                       (eq (getf (getf (cdr edge) :regime) :whitespace) :collapse)
                       t)))
    ;; A padded form is in-space only where the regime collapses.
    (if (and in-space effective)
        (if (member value '("true" "1") :test #'string=) :true :false)
        :outside)))

(defstruct cell id value padded edge expect)

(defun cells (&key (judgment :xsd-boolean-lexical))
  "(value × edge) for one judgment, with the expectation DERIVED from
   the declaration. Hand-written cells encode the author's belief
   about the composition — which was wrong twice in the arcs that
   motivated this file, and once CAUSED the defect. Generated cells
   encode the declaration, so a disagreement is a finding rather than
   a typo."
  (let ((out '()))
    (dolist (e (edges-into judgment))
      (dolist (v *values*)
        (destructuring-bind (lexeme in-space pad) v
          (dolist (padded (if pad '(nil t) '(nil)))
            (push (make-cell
                   :id (format nil "~(~a~)/~a~@[~*+ws~]" (car e) lexeme padded)
                   :value lexeme :padded padded :edge e
                   :expect (expected lexeme in-space padded e))
                  out)))))
    (nreverse out)))

;;; ===================================================================
;;; Probes — each edge exercised AT ITS OWN SURFACE
;;; ===================================================================
;;;
;;; Not by calling the shared node: that is the mistake the boolean
;;; census made and the review caught. A direct call measures the node;
;;; only the path measures the edge. Every probe below goes in the
;;; front door of its own language.

(defun %pad (s padded)
  (if padded (format nil "  ~A " s) s))

(defun %xpath (expr)
  (handler-case (cl-xml-vocabularies/eval:evaluate-xpath expr)
    (error (c) (list :err (princ-to-string c)))))

(defvar *nil-vocab* nil)
(defun nil-vocab ()
  "A nillable xs:STRING element — content type chosen deliberately so
   empty content is legal and the ONLY thing that can make the instance
   invalid is the xsi:nil attribute's own type. Written to a temp file
   because WALK-XSD-PATHNAME is the loader."
  (or *nil-vocab*
      (let ((path (merge-pathnames "composition-matrix-nil.xsd"
                                   (uiop:temporary-directory))))
        (with-open-file (o path :direction :output :if-exists :supersede)
          (write-string "<xs:schema xmlns:xs='http://www.w3.org/2001/XMLSchema'
 targetNamespace='http://e/nil' xmlns:t='http://e/nil' elementFormDefault='qualified'>
 <xs:element name='s' type='xs:string' nillable='true'/></xs:schema>" o))
        (setf *nil-vocab* (cl-xml-vocabularies/xsd:walk-xsd-pathname path)))))

(defvar *ds* nil)
(defun dataset ()
  (or *ds*
      (setf *ds* (cl-xml-vocabularies/rdf:make-dataset
                  :default-graph
                  (cl-xml-vocabularies/rdf:read-turtle-from-string
                   "<http://e/s> <http://e/p> <http://e/o> .")))))

(defun %filter-rows (expr)
  (handler-case
      (length (cl-xml-vocabularies/sparql:eval-s-sparql
               (cl-xml-vocabularies/sparql:parse-sparql
                (format nil "PREFIX xsd: <http://www.w3.org/2001/XMLSchema#>~%~
SELECT * WHERE { ?s ?p ?o FILTER(~A) }" expr))
               :dataset (dataset)))
    (error () :err)))

(defun %xml-escape (s)
  (with-output-to-string (o)
    (loop for c across s do (case c (#\& (write-string "&amp;" o))
                                    (#\< (write-string "&lt;" o))
                                    (#\" (write-string "&quot;" o))
                                    (t (write-char c o))))))

(defun observe (cell)
  "Run one cell's path. Returns :TRUE / :FALSE / :OUTSIDE — the same
   three-valued answer EXPECTED produces, so the comparison is direct.
   :OUTSIDE means the path refused, in whatever way its :REFUSAL says."
  (let* ((edge (cell-edge cell))
         (lex (%pad (cell-value cell) (cell-padded cell)))
         (probe (getf (cdr edge) :probe)))
    (ecase probe
      (:xpath-cast
       (let ((r (%xpath (format nil "xs:boolean('~A')" lex))))
         (cond ((eq r :true) :true) ((eq r :false) :false) (t :outside))))
      (:xpath-castable
       ;; castable answers a BOOLEAN, so it cannot distinguish
       ;; true-from-false; it distinguishes IN-SPACE from outside.
       (let ((r (%xpath (format nil "'~A' castable as xs:boolean" lex))))
         (cond ((eq r :true)
                (if (member (cell-value cell) '("true" "1") :test #'string=)
                    :true :false))
               (t :outside))))
      (:sparql-cast
       (let ((n (%filter-rows (format nil "xsd:boolean(\"~A\")" lex))))
         (cond ((eql n 1) :true)
               ;; a cast FAILURE and a legitimate FALSE both drop the
               ;; row, so `!` is the only shape that separates them —
               ;; the one-sided-oracle lesson, made mechanical
               ((eql n 0)
                (if (eql (%filter-rows (format nil "!(xsd:boolean(\"~A\"))" lex)) 1)
                    :false :outside))
               (t :outside))))
      (:sparql-literal
       (let ((n (%filter-rows (format nil "\"~A\"^^xsd:boolean" lex))))
         (cond ((eql n 1) :true)
               ((eql n 0)
                (if (eql (%filter-rows (format nil "!(\"~A\"^^xsd:boolean)" lex)) 1)
                    :false :outside))
               (t :outside))))
      (:xsi-nil
       (let* ((x (format nil "<e xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance' ~
xsi:nil='~A'/>" (%xml-escape lex)))
              (nilled (handler-case
                          (and (cl-xml-vocabularies/dom::node-xsi-nil-p
                                (cl-xml-vocabularies/dom:document-element
                                 (cl-xml-vocabularies/dom:parse-xml
                                  (coerce x '(simple-array character (*))))))
                               t)
                        (error () :err))))
         ;; two-valued: nilled = true; not-nilled covers both false and
         ;; outside, so this edge can only CONFIRM the truthy cells and
         ;; is scored accordingly (see CHECK).
         (if (eq nilled t) :true :false-or-outside)))
      (:xsi-nil-validity
       ;; Validity of the ATTRIBUTE, against a nillable xs:string
       ;; element — content chosen so empty is legal and ONLY the
       ;; attribute's own type can object.
       (let* ((doc-text (format nil "<t:s xmlns:t='http://e/nil' ~
xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance' xsi:nil='~A'/>"
                                (%xml-escape lex)))
              (errs (handler-case
                        (nth-value 0 (cl-xml-vocabularies/xsd:validate-instance
                                      (cl-xml-vocabularies/dom:parse-xml
                                       (coerce doc-text '(simple-array character (*))))
                                      (list (nil-vocab)) :mode :strict))
                      (error () :err))))
         (cond ((eq errs :err) :outside)
               (errs :outside)
               ((member (cell-value cell) '("true" "1") :test #'string=) :true)
               (t :false))))
      (:xsd-validate
       (let ((ty (cl-xml-vocabularies/xsd:find-type
                  cl-xml-vocabularies/xsd:*builtin-registry*
                  (cl-xml-vocabularies/xsd:xs-qname "boolean"))))
         (multiple-value-bind (ok kind)
             (handler-case (cl-xml-vocabularies/xsd:validate-value-against-type lex ty)
               (error () (values nil :raised)))
           (declare (ignore kind))
           ;; validity is two-valued too: it says in-space, not which.
           (if ok
               (if (member (cell-value cell) '("true" "1") :test #'string=)
                   :true :false)
               :outside)))))))

(defun agree-p (expect got)
  "EXPECT vs an observation, allowing for edges whose surface is
   two-valued. :FALSE-OR-OUTSIDE is what a two-valued edge returns
   when it says 'not true' — it satisfies either, and the cell is
   counted as WEAK rather than passing silently."
  (cond ((eq got :false-or-outside) (if (eq expect :true) nil :weak))
        (t (eq expect got))))

(defparameter *known-blind-spots*
  '()
  "Edges whose observation is LOSSY and whose separating context is
   ABSENT from the engine — a gap that HIDES something. A declaration
   in the house style: adding a line records a blind spot, deleting
   one claims it closed. Reported, not failed: a guard that reddens on
   a declared gap stops being read.

   Currently EMPTY, and the emptying is the finding. `xsi:nil` was
   listed here for a day on the strength of the xsi:nil-validity gap.
   Enumerating that edge's consumers showed all four take only the
   boolean, so its two conflated cases have identical downstream
   consequence — :INDIFFERENT, not blind. The validity gap is real and
   documented; it simply is not THIS edge's blind spot, and saying so
   was an overclaim.")

(defun check-observability (&key verbose)
  "(values PASS FAIL). What each edge's surface can SEE, and whether
   the distinctions it cannot make are recoverable.

   An edge's observation map has a kernel: `xsi:nil` cannot tell false
   from outside, and a SPARQL FILTER cannot tell false from a type
   error, because both drop the row. That is not automatically a
   weakness — it can mean the edge genuinely does not care. The
   question that makes it diagnostic is: *does a context exist that
   separates them, and do we implement it?*

     :IMPLEMENTED  the probe uses it — `!(·)` for FILTER; the loss is
                   recovered and the cells are exact.
     :ABSENT       the spec provides a separator and the engine does
                   not — which is not a measurement problem but a
                   MISSING EDGE, and is how the xsi:nil validity gap
                   was found.
     none declared the edge is genuinely indifferent.

   *A lossy edge is a question about the engine, not just about the
   probe.*"
  (let ((pass 0) (fail 0))
    (dolist (e *edges*)
      (let* ((obs (getf (cdr e) :observes))
             (lossy (and obs (not (member :outside obs))))
             (sep (getf (cdr e) :separator))
             (status (getf (cdr e) :separator-status))
             (known (assoc (car e) *known-blind-spots*)))
        (cond
          ((not lossy) (incf pass))
          ((eq status :implemented)
           (incf pass)
           (when verbose
             (format t "~&  + ~(~a~): lossy, separator implemented (~a)~%"
                     (car e) sep)))
          ((eq status :indifferent)
           (incf pass)
           (when verbose
             (format t "~&  + ~(~a~): lossy but INDIFFERENT — conflated cases ~
                        have identical downstream consequence (consumers ~
                        enumerated)~%" (car e))))
          ((and (eq status :absent) known)
           (incf pass)
           (when verbose
             (format t "~&  ! ~(~a~): lossy, separator ABSENT — declared blind spot~%     ~a~%"
                     (car e) sep)))
          ((eq status :absent)
           (incf fail)
           (format t "~&  x ~(~a~): lossy with an ABSENT separator and no ~
                      declaration — either implement ~a or declare the ~
                      blind spot~%" (car e) sep))
          (t (incf pass)
             (when verbose
               (format t "~&  + ~(~a~): lossy, no separator declared — ~
                          edge is indifferent~%" (car e)))))))
    (values pass fail)))

(defun check-node-regime (&key verbose)
  "Does the IMPLEMENTATION actually have the regime the node declares?
   (values PASS FAIL).

   The third leg, and the run against the d171e8d clone is what showed
   it was missing. CHECK-COMPOSITION compares the declaration against
   ITSELF — it catches two edges demanding incompatible regimes of one
   node, and it is blind to a node whose CODE has drifted from its
   declaration. The generated cells catch that drift, but only
   indirectly and only where an edge happens to expose it. This asks
   the implementation directly, so declaration-vs-code drift is named
   at its source rather than inferred from a downstream cell.

   Probed, not read: a padded member of the declared domain answers
   non-NIL iff the implementation collapses."
  (let ((pass 0) (fail 0))
    (dolist (j *judgments*)
      (let* ((key (car j)) (node (cdr j))
             (declared (getf (getf node :regime) :whitespace))
             (member-of-domain (first (getf node :domain)))
             (actual (ecase key
                       (:xsd-boolean-lexical
                        (if (xt:xsd-boolean-lexical
                             (format nil "  ~A " member-of-domain))
                            :collapse :raw)))))
        (cond ((eq declared actual)
               (incf pass)
               (when verbose
                 (format t "~&  + ~(~a~): implementation regime ~S matches ~
                            the declaration~%" key actual)))
              (t (incf fail)
                 (format t "~&  x ~(~a~): DECLARATION DRIFT — declared ~S, ~
                            implementation is ~S (~A)~%"
                         key declared actual (getf node :impl))))))
    (values pass fail)))

(defun check (&key verbose)
  "(values PASS FAIL). Runs the static obligation, the kill floor, and
   every generated cell."
  (let ((pass 0) (fail 0) (weak 0))
    (when verbose (format t "~%--- composition matrix: static obligation ---~%"))
    (multiple-value-bind (ok findings) (check-composition :verbose verbose)
      (if ok (incf pass)
          (progn (incf fail)
                 (format t "~&  x DIVERGENCE in the declaration: ~S~%" findings))))
    (multiple-value-bind (p f) (check-composition-kill-floor :verbose verbose)
      (incf pass p) (incf fail f))
    (multiple-value-bind (p f) (check-node-regime :verbose verbose)
      (incf pass p) (incf fail f))
    (multiple-value-bind (p f) (check-observability :verbose verbose)
      (incf pass p) (incf fail f))
    (when verbose (format t "~%--- composition matrix: generated cells ---~%"))
    (dolist (c (cells))
      (let* ((got (observe c))
             (r (agree-p (cell-expect c) got)))
        (cond ((eq r :weak) (incf weak) (incf pass))
              (r (incf pass))
              (t (incf fail)
                 (format t "~&  x ~A: want ~S got ~S~%" (cell-id c)
                         (cell-expect c) got)))))
    (when verbose
      (format t "~&  ~D cell~:P over ~D edge~:P (~D weak — two-valued surface)~%"
              (length (cells)) (length (edges-into :xsd-boolean-lexical)) weak))
    (values pass fail)))

(defun report ()
  (format t "~%========================================~%")
  (format t "  Composition matrix (paths, not nodes)~%")
  (format t "========================================~%")
  (multiple-value-bind (p f) (check :verbose t)
    (format t "~&~%  pass ~D, fail ~D~%" p f)
    (values p f)))
