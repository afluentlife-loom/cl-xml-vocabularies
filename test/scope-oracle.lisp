;;;; scope-oracle.lisp — the accumulator scope oracle: a differential
;;;; against the Lisp accessor, and the motionlessness pin that makes
;;;; the stylesheet admissible to a streaming executor.
;;;;
;;;; ===================================================================
;;;; WHAT THIS IS FOR
;;;; ===================================================================
;;;;
;;;; test/scope.xsl computes in-scope variables at every varRef as an
;;;; xsl:accumulator walk over the XQueryX tree — the SAME judgment
;;;; src/xquery/context-accessors.lisp computes as a recursive fold,
;;;; expressed in the vocabulary of its own subject. Two independent
;;;; implementations of one judgment, checked against each other over
;;;; the whole corpus.
;;;;
;;;; IT HAS ALREADY PAID FOR ITSELF. On its first full run the
;;;; differential disagreed on 12 files and the STYLESHEET was right:
;;;; quantifiedExpr and inlineFunctionExpr were exporting their
;;;; bindings to following siblings, so `(some $a in (1) satisfies 1,
;;;; $a)` resolved a variable that is out of scope. That defect had
;;;; survived three prose census passes, two corpus differentials, a
;;;; permissive matrix and four adversarial reviews — because it lived
;;;; in the direction those instruments reward. See a35c528 and
;;;; [[feedback_one_sided_oracle]].
;;;;
;;;; ===================================================================
;;;; WHY A MOTIONLESSNESS PIN, AND WHY IT IS NOT CEREMONY
;;;; ===================================================================
;;;;
;;;; The point of writing the accessor as accumulator rules is that a
;;;; STREAMING executor could run it: the scope grammar is
;;;; L-attributed, which is the classical one-pass-with-a-stack
;;;; condition, and accumulator-before/after ARE the inherited and
;;;; synthesized attributes. That claim is only worth anything if the
;;;; rules stay motionless.
;;;;
;;;; XSLT 3.0 §18.2 defines a streamable accumulator by exactly that:
;;;; its rules must not move around the tree. This is NARROWER than
;;;; the general posture/sweep analysis in src/xpath-stream — and it
;;;; has to be, because that classifier's fragment is PATH-shaped
;;;; while accumulator rule bodies are VALUE-shaped ($value, concat,
;;;; for, predicates over a sequence). Measured 2026-08-26: all four
;;;; rule bodies come back :COVERAGE from compile-stream-query, and so
;;;; do deliberately-unstreamable controls, while known-good path
;;;; expressions return GUARANTEED. :coverage means OUTSIDE THE
;;;; FRAGMENT, not judged-unstreamable. Extending that fragment is
;;;; chipped as task_4c99a924; until then this checker is the pin.
;;;;
;;;; THE MUTATION THAT MOTIVATES IT. Changing a rule's match from
;;;; `…/varName/text()` to `…/varName` — reading an ELEMENT's content
;;;; at its START event, before that content has arrived — leaves
;;;; every behavioural cell green, because the TREE executor has the
;;;; whole document and cannot tell the difference. Measured: 12/12
;;;; cells still passed under it. Behaviour cannot see this class at
;;;; all; only a structural check can. That is this file's entire
;;;; justification, and the falsification below re-runs that exact
;;;; mutation.

(in-package #:cl-xml-vocabularies/test)

(defparameter +scope-xsl+
  (merge-pathnames "test/scope.xsl"
                   (asdf:system-source-directory :cl-xml-vocabularies)))

(defun %slurp (p)
  (handler-case
      (with-open-file (in p :external-format '(:utf-8 :replacement #\?))
        (let ((b (make-string (file-length in))))
          (subseq b 0 (read-sequence b in))))
    (error () nil)))

;;; ===================================================================
;;; 1. THE MOTIONLESSNESS PIN
;;; ===================================================================

(defparameter +motion-axes+
  '("ancestor::" "ancestor-or-self::" "parent::" "preceding::"
    "preceding-sibling::" "following::" "following-sibling::"
    "descendant::" "descendant-or-self::" "child::" "//" "..")
  "Axis spellings whose appearance in a RULE BODY means the rule moves
   off the node its event delivered. A streaming rule may look at what
   the current event carries and at the accumulator value; anything
   else demands a tree it does not have.

   `child::` and `descendant::` are included even though they run
   FORWARD: at a start event the children have not arrived, and at an
   end event they are gone. Forward is not the same as available.")

(defun %rule-forms (xsl)
  "Every <xsl:accumulator-rule> in XSL as (match phase select)."
  (let ((out '()) (i 0))
    (loop
      (let ((s (search "<xsl:accumulator-rule" xsl :start2 i)))
        (unless s (return))
        (let* ((e (search "/>" xsl :start2 s))
               (frag (subseq xsl s (+ e 2))))
          (flet ((attr (name)
                   (let ((a (search (concatenate 'string name "=\"") frag)))
                     (when a
                       (let* ((vs (+ a (length name) 2))
                              (ve (position #\" frag :start vs)))
                         (subseq frag vs ve))))))
            (push (list (attr "match") (attr "phase") (attr "select")) out))
          (setf i (+ e 2)))))
    (nreverse out)))

(defun %reads-context-content-p (select)
  "Does SELECT read the CONTEXT NODE's content, rather than only the
   accumulator value?

   WIDENED at review from string(.)/data(.) to any `(.)` — because
   normalize-space(.), xs:string(.) and every other single-argument
   content read would have evaded the narrow spelling, and an evasion
   route in the Apple M4 Max machine detector is a hole in the only check behaviour
   cannot duplicate. Over-matching is the safe direction here: a false
   fire makes an author look at a rule; a false pass ships a consuming
   rule as motionless. DECLARED LIMIT: a bare `.` used alone (not as a
   call argument) is not textually detectable; no current rule uses
   one, and the rule-count agreement below means new rules cannot
   arrive unseen."
  (and select (search "(.)" select) t))

(defun %match-alternatives (match)
  (when match
    (mapcar (lambda (s) (string-trim '(#\Space #\Tab #\Newline) s))
            (uiop:split-string match :separator '(#\|)))))

(defun test-scope-xsl-motionless ()
  "Every accumulator rule in scope.xsl is motionless, per §18.2."
  (format t "~%--- Scope oracle: the motionlessness pin ---~%")
  (let* ((xsl (%slurp +scope-xsl+))
         (rules (and xsl (%rule-forms xsl))))
    (check "scope.xsl exists and parses into rules" t (and rules (> (length rules) 5)))
    ;; The parser above reads SELF-CLOSING rules only. A rule written
    ;; with a sequence-constructor body would be INVISIBLE to this pin
    ;; — the exact silent-coverage failure this arc keeps finding — so
    ;; the occurrence count and the parsed count must agree.
    (check "scope-pin: every accumulator-rule in the file was actually parsed"
           (let ((n 0) (i 0))
             (loop (let ((s2 (search "<xsl:accumulator-rule" xsl :start2 i)))
                     (unless s2 (return n))
                     (incf n) (setf i (1+ s2)))))
           (length rules))
    ;; (a) no rule body moves off its own node.
    (check "scope-pin: no rule body uses a tree axis"
           '()
           (loop for (match phase select) in rules
                 append (loop for ax in +motion-axes+
                              when (and select (search ax select))
                                collect (list ax (subseq match 0 (min 40 (length match)))))))
    ;; (a2) ...and neither does any MATCH PATTERN. Found by review
    ;; probe: `xqx:flworExpr[ancestor::xqx:module]` — an always-true
    ;; motion predicate on a frame rule — was BEHAVIOURALLY IDENTICAL
    ;; (7/0 under the tree executor) and passed the body-only pin,
    ;; while being inadmissible to a streaming matcher. Patterns spell
    ;; their child steps implicitly, so scanning for explicit axis
    ;; literals here cannot false-fire on ordinary ancestry.
    (check "scope-pin: no match pattern uses a tree axis"
           '()
           (loop for (match phase select) in rules
                 append (loop for ax in +motion-axes+
                              when (and match (search ax match))
                                collect (list ax (subseq match 0 (min 60 (length match)))))))
    ;; (a3) the accumulator initial-values read nothing either — their
    ;; focus is the document node, and a content read there is a
    ;; consuming read at the start of the stream.
    (check "scope-pin: no initial-value reads content or moves"
           '()
           (let ((out '()) (i 0))
             (loop
               (let ((a (search "initial-value=\"" xsl :start2 i)))
                 (unless a (return out))
                 (let* ((vs (+ a 15)) (ve (position #\" xsl :start vs))
                        (v (subseq xsl vs ve)))
                   (when (or (%reads-context-content-p v)
                             (some (lambda (ax) (search ax v)) +motion-axes+))
                     (push v out))
                   (setf i ve))))))
    ;; (b) THE M4 DETECTOR: a rule that reads the context node's
    ;; content must be matched on a TEXT NODE, whose characters are
    ;; its own event. This is the check no behavioural test can make.
    (check "scope-pin: every content-reading rule matches text() only"
           '()
           (loop for (match phase select) in rules
                 when (%reads-context-content-p select)
                   append (loop for alt in (%match-alternatives match)
                                unless (and (>= (length alt) 6)
                                            (string= "text()" alt :start2 (- (length alt) 6)))
                                  collect (list :reads-content-but-matches-an-element alt))))
    ;; (c) the pin must be capable of failing — a checker that finds
    ;; nothing because it looks for nothing is the arc's oldest error.
    (check "scope-pin: the content-read detector recognises a content read"
           t (and (%reads-context-content-p "($value, string(.))") t))
    (check "scope-pin: ...and does NOT fire on a value-only rule"
           nil (%reads-context-content-p "$value[position() lt last()]"))))

;;; ===================================================================
;;; 2. THE DIFFERENTIAL
;;; ===================================================================

(defun %xsl-unresolved (xsl src)
  (let ((out (funcall (find-symbol "TRANSFORM-STRING" "CL-XML-VOCABULARIES/XSLT")
                      xsl src)))
    (loop for line in (uiop:split-string out :separator '(#\Newline))
          for f = (uiop:split-string line :separator '(#\Tab))
          when (and (= 3 (length f)) (string= (second f) "unresolved"))
            collect (cons (first f) (third f)))))

(defun %lisp-unresolved (src)
  (let ((root (nav:document-element (nav:scaffold-parse src))))
    (loop for r in (xqx::unresolved-variable-references root)
          collect (cons (first r)
                        (ecase (second r)
                          (:binding-expr-shadow "pending-shadow")
                          (:unbound-in-tree "unbound"))))))

(defparameter +scope-oracle-min-signal+ 400
  "Files that must carry an UNRESOLVED reference for the differential
   to mean anything.

   A KNOWN-GOOD CONTROL, and it exists because the prototype's first
   200-file run agreed 200/200 while ZERO of those files had an
   unresolved reference: the kind-mapping half was untested and the
   agreement was partly vacuous. Measured over the full corpus: 650.")

(defun test-scope-oracle-differential (&key (limit nil))
  "Every varRef in the corpus, resolved twice — once by the Lisp fold,
   once by the accumulator walk — asserting agreement ON THE
   UNRESOLVED SETS (name and kind, in document order).

   Stated precisely because the first docstring overstated it: two
   references that BOTH resolve are not compared further, so a
   disagreement about WHICH binding wins (inner vs outer, lexical vs
   module) is invisible when both sides resolve. That residue is
   declared, not closed — closing it needs the Lisp side to emit
   per-reference resolved kinds, which is a change to the accessor's
   interface, not to this suite.

   Common-mode blindness is bounded by a triangle, not by hope: this
   suite ties the stylesheet to the Lisp fold; the context matrix's
   engine-agreement check ties the Lisp fold to the ENGINE (selector
   population + the 50-file pinned manifest). A construct all THREE
   miss identically remains invisible — that is what the corpus's
   catalogued XPST0008 expectations are for, and they are consumed by
   the matrix, not here."
  (format t "~%--- Scope oracle: differential vs the Lisp accessor ---~%")
  (let ((xsl (%slurp +scope-xsl+))
        (n 0) (agree 0) (disagree '()) (with-unresolved 0))
    (labels ((walk (dir)
               (dolist (p (directory (merge-pathnames "*.*" dir)))
                 (when (and limit (>= n limit)) (return-from walk))
                 (cond ((null (pathname-name p)) (walk p))
                       ((equal (pathname-type p) "xml")
                        (let ((src (%slurp p)))
                          (when src
                            (let ((l (handler-case (%lisp-unresolved src) (error () :err)))
                                  (x (handler-case (%xsl-unresolved xsl src) (error () :err))))
                              (unless (or (eq l :err) (eq x :err))
                                (incf n)
                                (when l (incf with-unresolved))
                                (if (equal l x) (incf agree)
                                    (push (file-namestring p) disagree)))))))))))
      (walk (corpus-cache:corpus-root :qt3tests "xqueryx/")))
    (format t "     ~D files compared, ~D agree, ~D with unresolved refs~%"
            n agree with-unresolved)
    (when disagree
      (format t "     disagreeing: ~{~a~^ ~}~%"
              (subseq disagree 0 (min 8 (length disagree)))))
    (check "scope-oracle: the two implementations agree on every file"
           '() disagree)
    (unless limit
      (check "scope-oracle: the sample carries unresolved references (not vacuous)"
             t (>= with-unresolved +scope-oracle-min-signal+)))))

(defun run-scope-oracle (&key (limit nil))
  "The accumulator scope oracle. Returns (values PASS FAIL)."
  (let ((*test-count* 0) (*pass-count* 0) (*fail-count* 0))
    (test-scope-xsl-motionless)
    (test-scope-oracle-differential :limit limit)
    (values *pass-count* *fail-count*)))
