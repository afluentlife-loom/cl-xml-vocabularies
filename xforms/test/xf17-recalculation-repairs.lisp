;;;; xforms/test/xf17-recalculation-repairs.lisp — XF17 (internal record of 2026-12-15): the two
;;;; recalculation findings of the Lean model's differential (formal/lean/xforms/),
;;;; repaired and held.
;;;;
;;;;   (A) A change inside an element is a change to the element, by default
;;;;       (the reading switch :XFORMS-CHANGE-MARKING at :ANCESTORS): an
;;;;       expression that atomizes the element is recomputed, so incremental
;;;;       recalculation equals full. XForms 1.1's literal change marking is the
;;;;       opt-in :LITERAL, under which the note's string-length(/r/p) stays 2.
;;;;   (B) Where the bind-level graph has a cycle, the calculates are ordered
;;;;       over nodes: x[position() > 1] calculating ../x[1] + 1 loads, 1, 2, 2
;;;;       (the model's sibling_topo); a true cycle is still
;;;;       xforms-compute-exception.
;;;;
;;;; THE DIFFERENTIAL, STANDING. The generated streamed forms of seed 1115 (600
;;;; cases, xforms/data/recalculation-differential-1115.sexp, written by the Lean
;;;; executable xfdiff) run through the FormModel; the engine's incremental
;;;; answers are held, by SHA-256, to the model's: model-closed.txt under the
;;;; default, model-literal.txt under :LITERAL. The model's answers are not
;;;; committed — formal/lean/xforms/README.md regenerates them, and the lines
;;;; that differ, in 0.6 s. The driver below is the one that README runs.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +xf17-model-closed-sha256+
  "e07432b637c826b2cc13a4bf69c003e4161e82c37e277838f1bfa79a1777aa38"
  "SHA-256 of xfdiff 1115 600's model-closed.txt: the model's answers under the
   stated dependency rule (and, by incr_eq_full, full recalculation's).")

(defparameter +xf17-model-literal-sha256+
  "a893c4f1e7e26788813eb40f0d4921e7c8ffc1abdfcf1836d26fa849698f9d52"
  "SHA-256 of xfdiff 1115 600's model-literal.txt: the model's answers under
   XForms 1.1's literal reference rule, with the engine's own-node dirt.")

(defparameter *xfd-ns* "urn:xfdiff")

(defun xfd-parse (models)
  (nav:parse-xml
   (coerce (format nil "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms' xmlns:d='~a'><h:head>~a</h:head><h:body/></h:html>"
                   *xfd-ns* models)
           '(simple-array character (*)))))

(defun xfd-val (j) (format nil "sum(/d:r/d:x~d)" j))

(defun xfd-calc (e)
  (ecase (first e)
    (:const (format nil "~d" (second e)))
    (:plus1 (format nil "~a + 1" (xfd-val (second e))))
    (:sum (format nil "~a + ~a" (xfd-val (second e)) (xfd-val (third e))))
    (:strlen (format nil "string-length(/d:r/d:x~d)" (second e)))))

(defparameter +xfd-aspects+ #("relevant" "readonly" "required" "constraint"))

(defun xfd-form (case arrived current)
  "The form whose instance and binds are those of the ARRIVED nodes; an input
   already shown keeps its CURRENT value (an alist of node to string)."
  (destructuring-bind (&key nodes mips &allow-other-keys) (cddr case)
    (with-output-to-string (s)
      (format s "<xf:model><xf:instance><d:r>")
      (dolist (i arrived)
        (destructuring-bind (kind &optional a) (rest (assoc i nodes))
          (let ((v (or (cdr (assoc i current)) a)))
            (ecase kind
              (:input (format s "<d:x~d>~a</d:x~d>" i v i))
              (:group (format s "<d:x~d><d:c>~a</d:c></d:x~d>" i v i))
              (:calc (format s "<d:x~d/>" i))))))
      (format s "</d:r></xf:instance>")
      (dolist (i arrived)
        (destructuring-bind (kind &optional a) (rest (assoc i nodes))
          (format s "<xf:bind id='b~d' nodeset='/d:r/d:x~d~a'" i i (if (eq kind :group) "/d:c" ""))
          (when (eq kind :calc) (format s " calculate='~a'" (xfd-calc a)))
          (dolist (m mips)
            (destructuring-bind (node aspect ref k) m
              (when (= node i)
                (format s " ~a='~a ~a ~d'" (aref +xfd-aspects+ aspect) (xfd-val ref)
                        (if (= aspect 3) "&lt;" "&gt;") k))))
          (format s "/>")))
      (format s "</xf:model>"))))

(defun xfd-full (fm)
  (xf:form-model-dispatch fm "xforms-rebuild" nil)
  (xf:form-model-dispatch fm "xforms-recalculate" nil)
  (xf:form-model-dispatch fm "xforms-revalidate" nil))

(defun xfd-number (string)
  (let ((v (ignore-errors (parse-integer string))))
    (if v (format nil "~d" v) string)))

(defun xfd-line (case-id step ev fm arrived)
  (with-output-to-string (s)
    (format s "~d ~d ~a |" case-id step ev)
    (dolist (i arrived)
      (let* ((key (format nil "b~d" i))
             (st (xf::form-model-state fm key)))
        (format s " x~d=~a:~d~d~d~d" i (xfd-number (or (xf::form-model-value fm key) ""))
                (if (getf st :relevant) 1 0) (if (getf st :readonly) 1 0)
                (if (getf st :required) 1 0) (if (getf st :valid) 1 0))))))

(defmacro xfd-outcome (&body body)
  `(handler-case (progn ,@body)
     (xf:xforms-fatal (c) (list :fatal (xf:xforms-fatal-event c)))
     (error (e) (list :error (remove #\Newline (princ-to-string e))))))

(defun xfd-run-case (case forced-full)
  "One case's lines. FORCED-FULL: a full recalculation after every write too.
   An arrival loads the form so far (inputs already shown keep their values),
   then rebuild, recalculate, revalidate, as after an insert; a write goes
   through FORM-MODEL-SET-VALUE."
  (destructuring-bind (&key chunks events &allow-other-keys) (cddr case)
    (let ((id (second case)) (arrived '()) (fm nil) (lines '()) (step 0))
      (dolist (ev events (nreverse lines))
        (incf step)
        (let ((line
                (xfd-outcome
                  (ecase (first ev)
                    (:arrive
                     (let ((current (loop for i in arrived
                                          collect (cons i (xf::form-model-value fm (format nil "b~d" i))))))
                       (setf arrived (append arrived (nth (second ev) chunks)))
                       (setf fm (xf:make-form-model (xfd-parse (xfd-form case arrived current)))))
                     (xfd-full fm)
                     (xfd-line id step (format nil "arrive~d" (second ev)) fm arrived))
                    (:write
                     (let* ((key (format nil "b~d" (second ev)))
                            (value (format nil "~d" (third ev)))
                            (r (xf:form-model-set-value fm value key)))
                       (cond ((eq r :ignored-readonly)
                              (xfd-line id step (format nil "write~d:ignored" (second ev)) fm arrived))
                             (t (when forced-full (xfd-full fm))
                                (xfd-line id step (format nil "write~d" (second ev)) fm arrived)))))))))
          (push (if (stringp line) line (format nil "~d ~d ~(~a~) | ~s" id step (first ev) line)) lines)
          (unless (stringp line) (return (nreverse lines))))))))

(defun xfd-cases (path)
  "The generated cases in PATH (cases.sexp, written by xfdiff)."
  (with-open-file (in path :external-format :utf-8)
    (let ((*read-eval* nil) (*package* (find-package :keyword)))
      (loop for c = (read in nil) while c collect c))))

(defun xfd-text (cases forced-full)
  "The answers file of CASES as the engine gives it: one line per event,
   each ended by a newline, as xfd-run writes it."
  (with-output-to-string (out)
    (dolist (c cases)
      (dolist (l (xfd-run-case c forced-full)) (write-line l out)))))

(defun xfd-run (dir)
  "Read DIR/cases.sexp; write DIR/engine-inc.txt and DIR/engine-full.txt
   (formal/lean/xforms/README.md's re-run). The change marking is the reading
   in force: bind a profile (NAV:WITH-READINGS) for :LITERAL."
  (let ((cases (xfd-cases (format nil "~a/cases.sexp" dir))))
    (dolist (mode '(("engine-inc.txt" nil) ("engine-full.txt" t)))
      (with-open-file (out (format nil "~a/~a" dir (first mode)) :direction :output :if-exists :supersede)
        (write-string (xfd-text cases (second mode)) out)))
    (length cases)))

(defun xfd-sibling ()
  "The design note's sibling-dependency probe, beside the model's per-node answer
   1, 2, 2 (XForms.sibling_values)."
  (xfd-outcome
    (let ((fm (xf:make-form-model (xfd-parse "<xf:model><xf:instance><d:r><d:x>1</d:x><d:x/><d:x/></d:r></xf:instance><xf:bind id='bx' nodeset='/d:r/d:x[position() &gt; 1]' calculate='../d:x[1] + 1'/></xf:model>"))))
      (xf::form-model-eval fm "concat(/d:r/d:x[1],',',/d:r/d:x[2],',',/d:r/d:x[3])"))))

(defun xf17-sha256 (string)
  (string-downcase (ironclad:byte-array-to-hex-string
                    (ironclad:digest-sequence :sha256 (babel:string-to-octets string :encoding :utf-8)))))

(defun xf17-probe (model probe &key write (change-marking nil marking-p))
  "MODEL (an xf:model's text, prefix d: bound to urn:xfdiff) made a form model
   — with CHANGE-MARKING when given — WRITE, (BIND-KEY VALUE), set, and PROBE
   evaluated: its value, or (:FATAL EVENT) / (:ERROR TEXT)."
  (xfd-outcome
    (let ((fm (if marking-p
                  (xf:make-form-model (xfd-parse model) :change-marking change-marking)
                  (xf:make-form-model (xfd-parse model)))))
      (when write (xf:form-model-set-value fm (second write) (first write)))
      (xf::form-model-eval fm probe))))

(defparameter +xf17-stale+
  "<xf:model><xf:instance><d:r><d:p><d:c>ab</d:c></d:p><d:n/><d:m/></d:r></xf:instance><xf:bind id='bc' nodeset='/d:r/d:p/d:c'/><xf:bind id='bn' nodeset='/d:r/d:n' calculate='string-length(/d:r/d:p)'/><xf:bind id='bm' nodeset='/d:r/d:m' calculate='string-length(/d:r/d:p/d:c)'/></xf:model>"
  "The design note's stale probe: n atomizes p, whose value lives in its child c;
   m reads c, the control.")

(defparameter +xf17-calculated-below+
  "<xf:model><xf:instance><d:r><d:i>ab</d:i><d:p><d:c/></d:p><d:n/></d:r></xf:instance><xf:bind id='bi' nodeset='/d:r/d:i'/><xf:bind id='bc' nodeset='/d:r/d:p/d:c' calculate='string(/d:r/d:i)'/><xf:bind id='bn' nodeset='/d:r/d:n' calculate='string-length(/d:r/d:p)'/></xf:model>"
  "A calculate whose node lies below an element another calculate atomizes:
   the compiled edge via=\"ancestor\" (bc to bn).")

(defparameter +xf17-own-node+
  "<xf:model><xf:instance><d:r><d:p><d:c>ab</d:c></d:p></d:r></xf:instance><xf:bind id='bc' nodeset='/d:r/d:p/d:c'/><xf:bind id='bp' nodeset='/d:r/d:p' constraint='string-length(.) &lt; 4'/></xf:model>"
  "A constraint on an element that reads itself (a self read, out of every
   depList), its value made from a child written.")

(defparameter +xf17-sibling-chain+
  "<xf:model><xf:instance><d:r><d:x>1</d:x><d:x/><d:x/><d:t/></d:r></xf:instance><xf:bind id='b1' nodeset='/d:r/d:x[1]'/><xf:bind id='bx' nodeset='/d:r/d:x[position() &gt; 1]' calculate='../d:x[1] + 1'/><xf:bind id='bt' nodeset='/d:r/d:t' calculate='sum(../d:x)'/></xf:model>"
  "The sibling form, with a total downstream of it.")

(defun test-xquery-reader-xf17-recalculation-repairs ()
  "XF17 (internal record of 2026-12-15): a change inside an element is a change to the element,
   by default, and XForms 1.1's literal change marking opt-in; the calculate
   order over nodes where the bind-level graph has a cycle; the differential
   of formal/lean/xforms/ standing."
  (format t "~&--- XF17: recalculation, a change inside an element and the per-node order (internal record of 2026-12-15) ---~%")
  ;; (A) the reading switch
  (check "xf17 the switch :xforms-change-marking is :ancestors by default" :ancestors
         (nav:reading :xforms-change-marking))
  (check "xf17 the :strict-text bundle reads it :literal" :literal
         (nav:with-readings (:strict-text) (nav:reading :xforms-change-marking)))
  (check "xf17 a change marking that is neither is refused" :refused
         (handler-case (progn (xf:make-form-model (xfd-parse "<xf:model/>") :change-marking :parents) :made)
           (error () :refused)))
  ;; (A) the note's stale probe
  (check "xf17 A: string-length(/r/p) after c := 'abcde' is 5 incrementally (and the control 5)" "5,5"
         (xf17-probe +xf17-stale+ "concat(/d:r/d:n, ',', /d:r/d:m)" :write '("bc" "abcde")))
  (check "xf17 A (literal reading, opt-in): XForms 1.1's change marking leaves it 2" "2,5"
         (xf17-probe +xf17-stale+ "concat(/d:r/d:n, ',', /d:r/d:m)" :write '("bc" "abcde")
                     :change-marking :literal))
  (check "xf17 A (literal reading, by profile): the :strict-text bundle leaves it 2" "2,5"
         (nav:with-readings (:strict-text)
           (xf17-probe +xf17-stale+ "concat(/d:r/d:n, ',', /d:r/d:m)" :write '("bc" "abcde"))))
  (check "xf17 A: a calculate below an atomized element is an edge to it (via ancestor): 5" "5"
         (xf17-probe +xf17-calculated-below+ "string(/d:r/d:n)" :write '("bi" "abcde")))
  (check "xf17 A (literal reading): that edge is left out, n stale at 2" "2"
         (xf17-probe +xf17-calculated-below+ "string(/d:r/d:n)" :write '("bi" "abcde")
                     :change-marking :literal))
  (flet ((own-node (marking)
           (xfd-outcome
             (let* ((fm (xf:make-form-model (xfd-parse +xf17-own-node+) :change-marking marking))
                    (before (getf (xf::form-model-state fm "bp") :valid)))
               (xf:form-model-set-value fm "abcde" "bc")
               (list before (getf (xf::form-model-state fm "bp") :valid))))))
    (check "xf17 A: an element's own constraint, string-length(.) < 4, is recomputed when its child changes: valid, then not"
           '(t nil) (own-node :ancestors) :test #'equal)
    (check "xf17 A (literal reading): it is not, and stays valid" '(t t) (own-node :literal) :test #'equal))
  ;; (B) the per-node order
  (check "xf17 B: x[position() > 1] calculating ../x[1] + 1 loads: 1, 2, 2" "1,2,2" (xfd-sibling))
  (check "xf17 B: and recalculates, a total downstream: x1 := 7 gives 7, 8, 8 and 23" "7,8,8,23"
         (xf17-probe +xf17-sibling-chain+ "concat(/d:r/d:x[1],',',/d:r/d:x[2],',',/d:r/d:x[3],',',/d:r/d:t)"
                     :write '("b1" "7")))
  (check "xf17 B: a one-node bind reading its own nodeset's path loads (self excluded): 2" "2"
         (xf17-probe "<xf:model><xf:instance><d:r><d:x>1</d:x><d:x/></d:r></xf:instance><xf:bind id='bx' nodeset='/d:r/d:x[2]' calculate='../d:x[1] + 1'/></xf:model>"
                     "string(/d:r/d:x[2])"))
  (check "xf17 B: a true cycle, XForms 1.1 §4.3.2's A|B calculating ../A + ../B, is still xforms-compute-exception"
         '(:fatal "xforms-compute-exception")
         (xf17-probe "<xf:model><xf:instance><d:r><d:A>1</d:A><d:B>2</d:B></d:r></xf:instance><xf:bind id='ab' nodeset='/d:r/d:A | /d:r/d:B' calculate='../d:A + ../d:B'/></xf:model>" "1")
         :test #'equal)
  (check "xf17 B: a true cycle across two binds, a = b + 1 and b = a + 1, is still xforms-compute-exception"
         '(:fatal "xforms-compute-exception")
         (xf17-probe "<xf:model><xf:instance><d:r><d:a>1</d:a><d:b>2</d:b></d:r></xf:instance><xf:bind id='ba' nodeset='/d:r/d:a' calculate='../d:b + 1'/><xf:bind id='bb' nodeset='/d:r/d:b' calculate='../d:a + 1'/></xf:model>" "1")
         :test #'equal)
  (check "xf17 B (conservative): a predicate that reads a value keeps the bind-level edges, refused as before"
         '(:fatal "xforms-compute-exception")
         (xf17-probe "<xf:model><xf:instance><d:r><d:x>1</d:x><d:x/><d:x/></d:r></xf:instance><xf:bind id='bx' nodeset='/d:r/d:x[position() &gt; 1]' calculate='../d:x[. = 1] + 1'/></xf:model>" "1")
         :test #'equal)
  ;; the differential, standing: the engine's incremental path against the model's
  (let ((cases (xfd-cases (asdf:system-relative-pathname "cl-xml-vocabularies-xforms"
                                                         "data/recalculation-differential-1115.sexp"))))
    (check "xf17 the differential's cases: 600, seed 1115" 600 (length cases))
    (check "xf17 differential: the incremental path equals the model's stated rule (model-closed.txt, e07432b6…)"
           +xf17-model-closed-sha256+ (xf17-sha256 (xfd-text cases nil)) :test #'string=)
    (check "xf17 differential: under the literal reading, the model's literal rule (model-literal.txt, a893c4f1…)"
           +xf17-model-literal-sha256+
           (xf17-sha256 (nav:with-readings ('(:xforms-change-marking :literal)) (xfd-text cases nil)))
           :test #'string=)))

;;; A FILTER EXPRESSION'S PREDICATES ARE READ (internal record of 2026-12-15). XQueryX writes the
;;; predicates after a filter expression — (p)[q], $v[q], instance('i')[q],
;;; .[q] — as sibling xqx:predicate elements, not inside xqx:predicates as an
;;; axis step's; the depend pass walked only the latter, so q's reads were
;;; never recorded and a property over the filter went stale after a write to
;;; a node only q reads. A lookup after a filter (?k) is the floor (dynamic).
;;; Each shape is the relevant of a bind on /r/t; the write puts 3 in the node.
(defparameter +xf17-filter-shapes+
  '(("(/d:r/d:a)[. = /d:r/d:q]" "bq" "/r/q")
    ("(/d:r/d:a | /d:r/d:b)[. = /d:r/d:q]" "bq" "/r/q")
    ("(/d:r/d:a, /d:r/d:b)[. = /d:r/d:q]" "bq" "/r/q")
    ("let $v := /d:r/d:a return $v[. = /d:r/d:q]" "bq" "/r/q")
    ("for $v in /d:r/d:a return $v[. = /d:r/d:q]" "bq" "/r/q")
    ("instance('m')[d:a = /d:r/d:q]" "bq" "/r/q")
    ("../d:a/.[. = /d:r/d:q]" "bq" "/r/q")
    ("count((/d:r/d:a)[. = /d:r/d:q]) > 0" "bq" "/r/q")
    ("(/d:r/d:a)[. = /d:r/d:q]/../d:b" "bq" "/r/q")
    ("(/d:r/d:a)[1][. = /d:r/d:q]" "bq" "/r/q")
    ("(/d:r/d:a)[/d:r/d:q = 1][1]" "bq" "/r/q")
    ("(/d:r/d:a)[. = 1]" "ba" "/r/a")
    ("map:entry('1', true())?(string(/d:r/d:q))" "bq" "dynamic lookup"))
  "(shape written-bind recorded): RECORDED a read path the relevant must
   record, or \"dynamic WHY\".")

(defun xf17-filter-form (expr)
  (xfd-parse
   (format nil "<xf:model><xf:instance id='m'><d:r><d:a>1</d:a><d:b>2</d:b><d:q>1</d:q><d:t/></d:r></xf:instance><xf:bind id='ba' nodeset='/d:r/d:a'/><xf:bind id='bq' nodeset='/d:r/d:q'/><xf:bind id='bt' nodeset='/d:r/d:t' relevant=\"~a\"/></xf:model>"
           (cl-ppcre:regex-replace-all ">" expr "&gt;"))))

(defun xf17-filter-records (expr)
  "The relevant's reads (instance key and namespace dropped) and dynamics
   (\"dynamic WHY\"), as the compiler records them."
  (let* ((ir (xf:compile-form-to-string (xf17-filter-form expr)))
         (mip (nth-value 1 (cl-ppcre:scan-to-strings "<mip aspect=\"relevant\"[^>]*>(.*?)</mip>" ir)))
         (out '()))
    (when mip
      (cl-ppcre:do-register-groups (p) ("<read p=\"[^\"#]*#([^\"]*)\"" (aref mip 0))
        (push (cl-ppcre:regex-replace-all "Q\\{urn:xfdiff\\}" p "") out))
      (cl-ppcre:do-register-groups (why) ("<dynamic why=\"([^\"]*)\"" (aref mip 0))
        (push (format nil "dynamic ~a" why) out)))
    (nreverse out)))

(defun xf17-filter-differential (expr bind)
  "(incremental full): the relevant after the write of 3 through
   FORM-MODEL-SET-VALUE, and after a full rebuild, recalculate, revalidate."
  (xfd-outcome
    (let ((fm (xf:make-form-model (xf17-filter-form expr))))
      (xf:form-model-set-value fm "3" bind)
      (let ((inc (getf (xf::form-model-state fm "bt") :relevant)))
        (xfd-full fm)
        (list inc (getf (xf::form-model-state fm "bt") :relevant))))))

(defun test-xquery-reader-xf17-filter-reads ()
  "XF17 (internal record of 2026-12-15): a predicate after a filter expression is read; per
   shape, the read recorded, and the relevant after a write to the node the
   predicate reads the same incrementally as after a full recalculation."
  (format t "~&--- XF17: a filter expression's predicates are read (internal record of 2026-12-15) ---~%")
  (loop for (shape bind recorded) in +xf17-filter-shapes+
        do (check (format nil "xf17 filter: ~a records ~a" shape recorded) t
                  (and (member recorded (xf17-filter-records shape) :test #'string=) t))
           (check (format nil "xf17 filter: ~a, after a write to ~a, incremental equals full (not relevant)" shape bind)
                  '(nil nil) (xf17-filter-differential shape bind) :test #'equal)))
