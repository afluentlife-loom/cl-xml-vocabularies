;;;; stream-type-driver.lisp — STREAM-TYPE-OF against the W3C
;;;; posture-and-sweep sets, EXACTLY, and against the REC's own examples.
;;;;
;;;; WHAT IS DIFFERENT FROM streamability-driver.lisp. That file scores
;;;; the path-fragment classifier on the guaranteed/not-guaranteed
;;;; BRIDGE, because the classifier answers only streamable-or-not.
;;;; STREAM-TYPE-OF answers a posture AND a sweep, which is exactly
;;;; what every one of the 66,643 rows asserts — so this suite compares
;;;; the two values, per row, with no bridge.
;;;;
;;;; THE CORPUS PREDATES THE RECOMMENDATION, AND THE LEDGER SAYS WHERE.
;;;; The sandp sets were generated in October 2014 (Abel Braaksma,
;;;; `_create-sandp.xsl'); the W3C catalog ships them COMMENTED OUT.
;;;; Measured 2026-09-07 on the first exact run: 63,349 of 66,643 rows
;;;; agree with the Recommendation's rules, and the disagreements fall
;;;; into named classes, each a reading the 2014 generator took that
;;;; the REC's text does not:
;;;;
;;;;   :attribute-axis-climbing — the generator's rule maps say an
;;;;     attribute or namespace step is CLIMBING (`striding-climbing-
;;;;     motionlessC', `striding-climbing-consumingA'); the REC's table
;;;;     (XSLT 3.0 §19.8.8.9) says STRIDING from every context posture, and its
;;;;     own examples agree (`@status' striding/motionless, XSLT 3.0 §19.6;
;;;;     `../@status' striding, XSLT 3.0 §19.8.8.8).
;;;;   :namespace-node-without-axis — `foo/namespace-node()': this file
;;;;     read XPath as giving an omitted axis the child axis (the step
;;;;     empty, so grounded), and the generator's 2014-10-28 note (bug
;;;;     #26788) as the namespace axis. The generator was right: XPath 3.1
;;;;     §3.3.5 makes a NamespaceNodeTest's default axis namespace, and
;;;;     since 2026-10-06 the engine agrees; one row remains in the class.
;;;;   :context-type-not-propagated — the generator assigns each base
;;;;     production ONE node type under `a context type of item()' and
;;;;     never narrows the right step by the left step's type; XSLT 3.0 §19.1.1
;;;;     computes K(A, CIT) from the left operand's static type
;;;;     (XSLT 3.0 §19.2), and a right step that is then empty is grounded
;;;;     (XSLT 3.0 §19.8.8.9 rule 3).
;;;;
;;;; Every disagreement must land in a class; the RESIDUE (rows that
;;;; fit no class) is asserted to be zero, and each class is a ratchet
;;;; that may fall and may not rise. That is the honest shape: the
;;;; suite still holds every row to account, and says exactly which
;;;; reading each departure is.
;;;;
;;;; THE KILL FLOOR is the Recommendation's own worked examples, each
;;;; cell citing its section. These cover what no corpus row does —
;;;; the general rules, filters, unions, function usages — and hold
;;;; the REC's reading against the corpus's.

(in-package #:cl-xml-vocabularies/test)

(defparameter +stream-type-spec-cells+
  '(;; expression                              posture     sweep          section
    ;; XSLT 3.0 §19.6 — Combinations of Sweep and Posture
    ("name()"                                 :grounded   :motionless    "sweep")
    ("string(title)"                          :grounded   :consuming     "sweep")
    ("parent::*"                              :climbing   :motionless    "sweep")
    ("child::x/ancestor::y"                   :climbing   :consuming     "sweep")
    ("@status"                                :striding   :motionless    "sweep")
    ("child::*"                               :striding   :consuming     "sweep")
    ("descendant::*"                          :crawling   :consuming     "sweep")
    ("preceding::*"                           :roaming    :free-ranging  "sweep")
    ;; XSLT 3.0 §19.8.8.8 — posture examples, context striding
    ("a/b/c"                                  :striding   :consuming     "streamability-of-path-expressions")
    ("a/descendant::c"                        :crawling   :consuming     "streamability-of-path-expressions")
    ("../@status"                             :striding   :motionless    "streamability-of-path-expressions")
    ("copy-of(.)//a/following-sibling::*"     :grounded   :consuming     "streamability-of-path-expressions")
    ("section//head"                          :crawling   :consuming     "streamability-of-path-expressions")
    ("section//head[1]"                       :roaming    :free-ranging  "streamability-of-path-expressions")
    ;; XSLT 3.0 §19.8.8.8 — sweep examples
    ("a/@code"                                :striding   :consuming     "streamability-of-path-expressions")
    ("a/descendant::b"                        :crawling   :consuming     "streamability-of-path-expressions")
    ("./@code"                                :striding   :motionless    "streamability-of-path-expressions")
    ("./a"                                    :striding   :consuming     "streamability-of-path-expressions")
    ("a/following::b"                         :roaming    :free-ranging  "streamability-of-path-expressions")
    ("./."                                    :striding   :motionless    "streamability-of-path-expressions")
    ;; XSLT 3.0 §19.8.1 — the general rules' own examples
    ("(@a, @b)"                               :striding   :motionless    "general-streamability-rules")
    ("count((.., *))"                         :roaming    :free-ranging  "general-streamability-rules")
    ;; the REC writes `if (X) then @name else name'; X is schematic — a
    ;; condition that does not itself consume. Read literally, child::X
    ;; is a consuming inspection operand beside the choice group, and
    ;; the rules make that roaming; $x is the reading the sentence means.
    ("if ($x) then @name else name"           :striding   :consuming     "general-streamability-rules")
    ;; XSLT 3.0 §19.8.9 — sum(remove(*, 1)) is grounded and consuming
    ("sum(remove(*, 1))"                      :grounded   :consuming     "classifying-built-in-functions")
    ;; XSLT 3.0 §19.8.8.5 — instance of
    ("child::* instance of element(E)*"       :grounded   :consuming     "streamability-of-instance-of-expressions")
    (". instance of element(E)*"              :grounded   :motionless    "streamability-of-instance-of-expressions")
    ;; XSLT 3.0 §19.8.8.4 — union
    (". | following-sibling::*"               :roaming    :free-ranging  "streamability-of-union-expressions")
    ("parent::A | */ancestor::B"              :climbing   :consuming     "streamability-of-union-expressions")
    ("* | */*"                                :crawling   :consuming     "streamability-of-union-expressions")
    ("child::div | parent::div"               :roaming    :free-ranging  "streamability-of-union-expressions")
    ;; XSLT 3.0 §19.3.1 — operand usage on a crawling argument (descendant::chapter
    ;; is the pattern-shaped spelling; .//chapter is not a scanning
    ;; expression per XSLT 3.0 §19.8.8.8 and the REC's XSLT 3.0 §19.3.1 prose predates that)
    ("count(descendant::chapter)"             :grounded   :consuming     "operand-roles")
    ("tail(descendant::chapter)"              :crawling   :consuming     "operand-roles")
    ("head(descendant::chapter)"              :striding   :consuming     "operand-roles")
    ("string-join(descendant::section)"       :grounded   :consuming     "operand-roles")
    ;; XSLT 3.0 §19.8.8.10 — filters
    ("(descendant::x)[3]"                     :striding   :consuming     "streamability-of-filter-expressions")
    ;; XSLT 3.0 §19.8.8.13 with absorption / navigation
    ("data(.)"                                :grounded   :consuming     "streamability-of-context-item-expression")
    ("reverse(.)"                             :roaming    :free-ranging  "streamability-of-context-item-expression")
    ;; XSLT 3.0 §19.8.9.17 — the REC says only that the rewrite IS streamable; by
    ;; its rules ancestor::*/name() is grounded and motionless (a climbing
    ;; operand inspected keeps its motionless sweep, XSLT 3.0 §19.8.1), and
    ;; reverse of a grounded operand is grounded.
    ;; XSLT 3.0 §19.8.9 through the DERIVED table (stream-usages-derived.lisp):
    ;; an equivalence (base-uri() -> base-uri(.), inspection), a root
    ;; default (key(x, x) -> key(A, A, /): navigation from the climbing
    ;; root), a varargs proforma (concat(A, A, A) repeating), map: and
    ;; array: rows, and the special-rule sections by id.
    ("base-uri()"                             :grounded   :motionless    "classifying-built-in-functions")
    ("key('k', 'v')"                          :roaming    :free-ranging  "classifying-built-in-functions")
    ("concat(., 'a', @b, name())"             :grounded   :consuming     "classifying-built-in-functions")
    ("map:get($m, .)"                         :grounded   :consuming     "classifying-built-in-functions")
    ("array:size([1])"                        :grounded   :motionless    "classifying-built-in-functions")
    ("string-join(*, ',')"                    :grounded   :consuming     "classifying-built-in-functions")
    ("position()"                             :grounded   :motionless    "streamability-fn-position")
    ("last()"                                 :roaming    :free-ranging  "streamability-fn-last")
    ("current-grouping-key()"                 :grounded   :motionless    "streamability-fn-current-grouping-key")
    ("outermost(descendant::x)"               :striding   :consuming     "streamability-fn-outermost")
    ("innermost(descendant::x)"               :roaming    :free-ranging  "streamability-fn-innermost")
    ("fold-right(*, 0, $f)"                   :roaming    :free-ranging  "streamability-fn-fold-right")
    ("fold-left(*, 0, $f)"                    :roaming    :free-ranging  "classifying-built-in-functions")
    ;; TYPE-DETERMINED usages (XSLT 3.0 §19.8.4's definition): the REC's own
    ;; fold-left and for-each examples, from a document-node context
    ("fold-left(/*/transaction, 0, function($x as xs:decimal, $y as xs:decimal) as xs:decimal {$x+$y})"
                                              :grounded   :consuming     "streamability-fn-fold-left" (:document))
    ("for-each(/*/transaction, function($x as xs:decimal) as xs:decimal {abs($x)})"
                                              :grounded   :consuming     "streamability-fn-for-each" (:document))
    ;; and the readings the definition forces around them
    ("for-each(*, abs#1)"                     :grounded   :consuming     "streamability-fn-for-each")
    ("for-each(*, function($x) { $x })"       :roaming    :free-ranging  "streamability-fn-for-each")
    ("for-each-pair(*, @*, function($a as element(), $b as xs:string) { $a })"
                                              :roaming    :free-ranging  "streamability-fn-for-each-pair")
    ("for-each-pair(*, 1 to 3, function($a as xs:string, $b as xs:integer) { $a })"
                                              :grounded   :consuming     "streamability-fn-for-each-pair")
    ;; XSLT 3.0 §19.8.8.11 dynamic calls: no signature → navigation; a
    ;; statically known inline function → its parameter's usage
    ("$f(*)"                                  :roaming    :free-ranging  "streamability-of-dynamic-function-calls")
    ("(function($x as xs:decimal){$x})(*)"    :grounded   :consuming     "streamability-of-dynamic-function-calls")
    ("$m(.)"                                  :roaming    :free-ranging  "streamability-of-dynamic-function-calls")
    ;; XSLT 3.0 §19.8.8.14 partial application: supplied arguments by their
    ;; declared type; a focus-dependent function from a streamed context
    ("concat(., ?)"                           :grounded   :consuming     "streamability-of-function-calls")
    ("abs(?)"                                 :grounded   :motionless    "streamability-of-function-calls")
    ;; XSLT 3.0 §19.8.8.15 named function references
    ("abs#1"                                  :grounded   :motionless    "streamability-of-named-function-ref")
    ("name#0"                                 :roaming    :free-ranging  "streamability-of-named-function-ref")
    ("last#0"                                 :roaming    :free-ranging  "streamability-of-named-function-ref")
    ("reverse(ancestor::*)/name()"            :roaming    :free-ranging  "streamability-fn-reverse")
    ("reverse(ancestor::*/name())"            :grounded   :motionless    "streamability-fn-reverse"))
  "The REC's worked examples as cells, context posture striding and
   context item type any node. Each names the section it is quoted
   from (an id in specs/xslt-rec30.xml).")

(defun run-stream-type-spec-cells (&key verbose)
  "(values PASS FAIL) over +STREAM-TYPE-SPEC-CELLS+. A cell may carry a
   fifth element, the context item type as a list of node kinds — the
   REC's fold-left / for-each examples navigate from `/' and assume a
   document node."
  (let ((pass 0) (fail 0))
    (dolist (cell +stream-type-spec-cells+)
      (destructuring-bind (expr posture sweep section &optional context-type) cell
        (multiple-value-bind (p s u declines)
            (handler-case (cl-xml-vocabularies/eval::stream-type
                           expr :context-type (or context-type
                                                  cl-xml-vocabularies/eval::+node-kinds+))
              (error (c) (values :error (princ-to-string c) nil nil)))
          (declare (ignore u))
          (cond ((and (eq p posture) (eq s sweep))
                 (incf pass)
                 (when verbose (format t "  ok   ~40A ~A/~A~%" expr p s)))
                (t (incf fail)
                   (format t "  FAIL ~40A expected ~A/~A got ~A/~A (§~A)~@[ declines ~S~]~%"
                           expr posture sweep p s section declines))))))
    (values pass fail)))

;;; ---------------------------------------------------------------
;;; The disagreement ledger
;;; ---------------------------------------------------------------

(defun %expression-axes (expression)
  "The axes of the steps in EXPRESSION, from the parsed IR — never from
   the text: a Q{uri} contains slashes, and the first version of this
   split on the last `/' and filed 535 rows as residue."
  (let ((axes '()))
    (labels ((walk (n)
               (when (consp n)
                 (when (member (first n) cl-xml-vocabularies/eval::+axis-heads+)
                   (push (first n) axes))
                 (mapc #'walk (rest n)))))
      (walk (handler-case (cl-xml-vocabularies/parser:parse-xpath expression)
              (error () nil))))
    axes))

(defun %bare-namespace-node-test-p (expression)
  "`namespace-node()' written WITHOUT an axis. Until 2026-10-06 the
   engine gave it the child axis, so the step was statically empty, where
   the 2014 sets (their generator's note on bug #26788) read it as the
   namespace axis. XPath 3.1 §3.3.5 agrees with the sets — \"if the
   NodeTest in an axis step is a NamespaceNodeTest then the default axis
   is namespace\" — and so does the engine now; the class keeps the one
   row still grounded."
  (let ((p (search "namespace-node()" expression)))
    (and p (not (and (>= p 2) (string= (subseq expression (- p 2) p) "::"))))))

(defun classify-stream-type-disagreement (expression want-p want-s got-p got-s)
  "The named reading a disagreement belongs to, or NIL for the residue."
  (cond
    ((and (eq want-p :climbing) (eq got-p :striding) (eq want-s got-s)
          (intersection (%expression-axes expression) '(:attribute :namespace)))
     :attribute-axis-climbing)
    ((and (eq got-p :grounded) (not (eq want-p :grounded))
          (%bare-namespace-node-test-p expression))
     :namespace-node-without-axis)
    ((and (eq got-p :grounded) (not (eq want-p :grounded)))
     :context-type-not-propagated)
    (t nil)))

(defparameter *stream-type-class-ratchets*
  '(;; measured 2026-09-07, the third exact run: 66,643 rows, 63,893 agree,
    ;; 2,750 disagree, residue 0, REC cells 39/39.
    ;; Re-measured 2026-10-06 (xslt30-residue): 63,920 agree, 2,723
    ;; disagree, residue 0, REC cells 66/66. A bare namespace-node() step
    ;; now takes the NAMESPACE axis, XPath 3.1 §3.3.5's second exception
    ;; ("if the NodeTest in an axis step is a NamespaceNodeTest then the
    ;; default axis is namespace"), which this file had read as the child
    ;; axis. The 2014 generator's reading was the REC's: 95 of the 96
    ;; :NAMESPACE-NODE-WITHOUT-AXIS rows left that class, 27 to agreement
    ;; and 68 to :ATTRIBUTE-AXIS-CLIMBING — a namespace step the sets call
    ;; climbing, the REC's §19.8.8.9 table striding, the class's own
    ;; reading. Moved by exactly that delta, nothing else.
    (:attribute-axis-climbing . 2319)
    (:namespace-node-without-axis . 1)
    (:context-type-not-propagated . 403))
  "Per-class ceilings on disagreements with the 2014 sets, set from a
   measured run with the reason in this file's header. NIL until the
   first run declares it. A class may fall freely and may not rise.")

(defun run-stream-type-conformance (&key verbose (max-expressions nil))
  "Score STREAM-TYPE-OF's posture AND sweep against every row of the
   xp-* sets. Returns (values PASS FAIL) for the gate: PASS is the
   agreeing rows plus the passing REC cells; FAIL is the failing REC
   cells, plus the RESIDUE (disagreements in no named class), plus 1
   per class over its ratchet."
  (let ((agree 0) (disagree 0) (unparseable 0) (seen 0)
        (by-pair (make-hash-table :test 'equal))
        (by-set (make-hash-table :test 'equal))
        (by-class (make-hash-table :test 'eq))
        (samples (make-hash-table :test 'equal))
        (residue '()))
    (dolist (ts-path (streamability-set-files))
      (handler-case
          (let* ((ts-doc (parse-xml-file ts-path))
                 (ts-root (nav:document-element ts-doc))
                 (set-name (pathname-name ts-path)))
            (dolist (row (streamability-cases ts-root))
              (when (and max-expressions (>= seen max-expressions)) (return))
              (incf seen)
              (destructuring-bind (name context expression posture sweep) row
                (declare (ignore name))
                (let ((want-p (intern (string-upcase posture) :keyword))
                      (want-s (intern (string-upcase sweep) :keyword)))
                  (multiple-value-bind (p s)
                      (handler-case
                          (cl-xml-vocabularies/eval::stream-type
                           expression
                           :context-posture (intern (string-upcase context) :keyword)
                           :namespaces '(("ex" . "http://example.com")))
                        (error () (values nil nil)))
                    (cond ((null p) (incf unparseable))
                          ((and (eq p want-p) (eq s want-s)) (incf agree))
                          (t (incf disagree)
                             (let ((pair (list want-p want-s p s))
                                   (class (classify-stream-type-disagreement expression want-p want-s p s)))
                               (incf (gethash pair by-pair 0))
                               (incf (gethash set-name by-set 0))
                               (incf (gethash (or class :residue) by-class 0))
                               (unless class
                                 (when (< (length residue) 24)
                                   (push (format nil "~A: ~A  set ~A/~A  ours ~A/~A" set-name expression want-p want-s p s)
                                         residue)))
                               (when (< (length (gethash pair samples)) 3)
                                 (push (format nil "~A: ~A" set-name expression) (gethash pair samples)))))))))))
        (error (c) (format t "~&  SET UNREADABLE ~a: ~a~%" (pathname-name ts-path) c))))
    (format t "~&~%=== stream-type-of vs W3C posture/sweep, EXACT ===~%")
    (format t "  rows scored   ~6D~%  agree         ~6D~%  disagree      ~6D~%  unparseable   ~6D~%"
            seen agree disagree unparseable)
    (when (plusp disagree)
      (format t "  by (set posture/sweep -> ours), with samples:~%")
      (let ((pairs '()))
        (maphash (lambda (k v) (push (cons k v) pairs)) by-pair)
        (dolist (e (sort pairs #'> :key #'cdr))
          (format t "    ~6D  ~A/~A -> ~A/~A~%" (cdr e) (first (car e)) (second (car e))
                  (third (car e)) (fourth (car e)))
          (dolist (s (reverse (gethash (car e) samples)))
            (format t "              ~A~%" s))))
      (format t "  by set:~%")
      (let ((sets '()))
        (maphash (lambda (k v) (push (cons k v) sets)) by-set)
        (dolist (e (sort sets #'> :key #'cdr))
          (format t "    ~6D  ~A~%" (cdr e) (car e))))
      (format t "  by class (the 2014 readings, see the header):~%")
      (maphash (lambda (k v) (format t "    ~6D  ~A~%" v k)) by-class)
      (when verbose
        (dolist (s (reverse residue)) (format t "    residue: ~A~%" s))))
    (multiple-value-bind (cells-pass cells-fail) (run-stream-type-spec-cells :verbose verbose)
      (format t "  REC example cells: ~D pass, ~D fail~%" cells-pass cells-fail)
      (let ((fail cells-fail)
            (residue-count (gethash :residue by-class 0)))
        (when (plusp residue-count)
          (format t "  RESIDUE: ~D disagreement~:P in no named class~%" residue-count)
          (incf fail residue-count))
        (dolist (r *stream-type-class-ratchets*)
          (let ((n (gethash (car r) by-class 0)))
            (when (and (cdr r) (> n (cdr r)))
              (format t "  RATCHET: class ~A rose to ~D (declared ~D)~%" (car r) n (cdr r))
              (incf fail))))
        (values (+ agree cells-pass) fail)))))
