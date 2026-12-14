;;;; tools/static-typing-probe.lisp — decision instrumentation for the
;;;; optional XPath 3.1 Static Typing Feature (docs/static-typing-scope.md).
;;;;
;;;; NOT a conformance suite and deliberately not in the gate: it
;;;; measures a feature this engine does NOT claim, so every "missing"
;;;; refusal it reports is correct behaviour today. It exists so the
;;;; build/defer decision is made against numbers that can be
;;;; re-measured rather than against a remembered estimate.
;;;;
;;;; TWO INSTRUMENTS, ANSWERING DIFFERENT QUESTIONS.
;;;;
;;;; 1. TRUTH-TABLE (this file, `report`) — what does THIS engine
;;;;    answer, today, for every XPath-applicable staticTyping case in
;;;;    the corpus? Runs them with the feature gate BYPASSED: they are
;;;;    skipped in the ordinary gate because "staticTyping" sits in
;;;;    *QT3-UNSUPPORTED-FEATURES*, which is the correct thing for the
;;;;    gate and useless for sizing the feature.
;;;;
;;;; 2. DIFFERENTIAL (`write-differential-harness`) — does any
;;;;    reachable processor implement the feature, i.e. is there an
;;;;    ORACLE? Emits a pure XSLT 3.0 harness, no vendor in it, that
;;;;    runs anywhere (Saxon CLI, oXygen, this engine) and classifies
;;;;    each expression STATIC / DYNAMIC / VALUE.
;;;;
;;;; WHY THE DIFFERENTIAL IS SHAPED THE WAY IT IS. `xsl:catch` catches
;;;; DYNAMIC errors only; a static error kills compilation before
;;;; xsl:try runs. XPath 3.1 §2.2.3.1 says that with the feature in
;;;; effect "all type errors are detected during static analysis",
;;;; so a processor claiming it makes these errors UNCATCHABLE. The
;;;; three outcomes are therefore a feature detector, not error
;;;; handling:
;;;;
;;;;   stylesheet will not compile  -> STATIC   (feature in effect)
;;;;   xsl:catch fires with a code  -> DYNAMIC  (feature not in effect)
;;;;   a value comes back           -> no error at all
;;;;
;;;; The `xsl:evaluate` variant compiles its XPath at RUN time (§10.4),
;;;; so that expression has no static phase and its static errors
;;;; surface as catchable dynamic ones. That loses the static/dynamic
;;;; discrimination and buys two things worth more in bulk: many
;;;; expressions per compile, and errors attributable to the
;;;; expression under test rather than to the surrounding stylesheet.
;;;;
;;;; ▶ CONTROLS ARE NOT OPTIONAL. Every run carries known-STATIC,
;;;; known-DYNAMIC and known-VALUE cells. Measured 2026-09-01: an
;;;; undeclared `fn:` prefix made ten of fourteen cells report a
;;;; static error for a reason that had nothing to do with the
;;;; expression under test, and only the four cells that still
;;;; answered correctly revealed it. A run whose controls do not land
;;;; on their expected outcomes has measured its own harness. See
;;;; [[feedback_uniform_probe_answer_is_harness]].
;;;;
;;;; MEASURED 2026-09-01 on cc0360e (this engine vs Saxon-EE 12):
;;;;   - All 9 former ledger rows: VALUE on BOTH. No oracle exists;
;;;;     Saxon's static leg fires on the controls with XPTY0004 and
;;;;     these do not trip it, and Saxon exposes no staticTyping switch.
;;;;   - Truth table over 48 XPath-applicable cases: 38 would be
;;;;     drained by the feature, 5 already raise the expected code,
;;;;     3 raise XTDE0000 where XPTY0004 is expected (an ordinary
;;;;     wrong-code gap, drainable WITHOUT static typing), 1 fails to
;;;;     parse (ST-Data001 / FOTY0012), 1 is already correct.

(defpackage #:static-typing-probe
  (:use #:cl)
  (:export #:report #:truth-table #:write-differential-harness))

(in-package #:static-typing-probe)

(defparameter *xpath-applicable-sets*
  '("fn/data.xml" "fn/filter.xml" "fn/for-each-pair.xml" "fn/function-arity.xml"
    "fn/function-lookup.xml" "fn/function-name.xml" "fn/has-children.xml"
    "fn/innermost.xml" "fn/outermost.xml" "fn/parse-xml-fragment.xml"
    "fn/unparsed-text.xml" "fn/unparsed-text-available.xml"
    "fn/unparsed-text-lines.xml" "prod/AxisStep.static-typing.xml")
  "Every corpus set carrying a staticTyping dependency that the XPath
   front end can reach. prod/FLWORExpr.static-typing.xml is
   deliberately absent: its 28 cases are XQuery FLWOR syntax, so they
   are not XPath-applicable and counting them inflated the feature's
   apparent prize from 48 to ~76 in the first scoping pass.

   AxisStep.static-typing declares the dependency at SET level, which
   is why TRUTH-TABLE reads set-level dependencies as well as
   case-level ones — `qt3-case-applicability` reads case-level only.")

(defun %static-typing-case-p (tc set-level-p)
  (or set-level-p
      (some (lambda (d)
              (equal (funcall (find-symbol "QT3-ATTR" "CL-XML-VOCABULARIES/TEST") d "value")
                     "staticTyping"))
            (funcall (find-symbol "QT3-CHILDREN" "CL-XML-VOCABULARIES/TEST") tc "dependency"))))

(defmacro %t (name &rest args)
  `(funcall (find-symbol ,(string-upcase name) "CL-XML-VOCABULARIES/TEST") ,@args))

(defun truth-table ()
  "Run every staticTyping case in *XPATH-APPLICABLE-SETS* with the
   feature gate bypassed. Returns a list of
   (SCOPE SET CASE EXPECTED-CODES OUTCOME), OUTCOME being
   (:value N) | (:error CODE) | (:parse-error) — CODE read by
   QT3-RAISED-CODE-OR, the reader bare (internal record of 2026-11-26), and for a raise naming
   no code its condition's type, the outcome (:error TYPE :fallback). A set
   that does not load is the row (:file-error SET MESSAGE NIL NIL); a
   failure that leaves a case's own handler (the reader's) leaves
   TRUTH-TABLE, never a set's row (internal record of 2026-11-27, decision of 2026-11-26)."
  (let ((rows '()))
    (dolist (f *xpath-applicable-sets* (nreverse rows))
      ;; the set's handler around its LOAD only
      (destructuring-bind (&optional root set-st envs base)
          (handler-case
              (let* ((doc (%t "parse-qt3-file" f))
                     ;; `nav:` in the driver is a package-local nickname; the
                     ;; symbol's home is CL-XML-VOCABULARIES/DOM (see CLAUDE.md
                     ;; on the two-faced DOM nickname). Resolved by search rather
                     ;; than hard-coded so a rename fails loudly here.
                     (root (funcall (or (find-symbol "DOCUMENT-ELEMENT" "CL-XML-VOCABULARIES/DOM")
                                        (error "static-typing-probe: cannot find DOCUMENT-ELEMENT"))
                                    doc)))
                (list root
                      (some (lambda (d) (equal (%t "qt3-attr" d "value") "staticTyping"))
                            (%t "qt3-children" root "dependency"))
                      (%t "collect-qt3-environments" root f)
                      (directory-namestring (%t "qt3-path" f))))
            (error (e) (push (list :file-error f (princ-to-string e) nil nil) rows) nil))
        (when root
          (dolist (tc (%t "qt3-children" root "test-case"))
            (when (%static-typing-case-p tc set-st)
              (let* ((name (%t "qt3-attr" tc "name"))
                     (te (%t "qt3-child" tc "test"))
                     (re (%t "qt3-child" tc "result"))
                     (expr (and te (string-trim '(#\Space #\Tab #\Newline #\Return)
                                                (%t "qt3-text" te))))
                     (env (%t "resolve-qt3-environment" tc envs base))
                     (expected (and re (%t "qt3-collect-error-codes" re)))
                     (outcome
                       (handler-case
                           (let ((r (%t "eval-qt3-test-expr" expr
                                        :context-item (getf env :context)
                                        :variables (getf env :params)
                                        :uri-map (getf env :uri-map)
                                        :base-dir base
                                        :namespaces (getf env :namespaces)
                                        :decimal-formats (getf env :decimal-formats)
                                        :schemas (getf env :schemas))))
                             (list :value (if (listp r) (length r) 1)))
                         ;; the reader bare (internal record of 2026-11-26): its failure
                         ;; raised; a raise naming no code its type, marked
                         (error (e)
                           (multiple-value-bind (code fallback) (%t "qt3-raised-code-or" e (type-of e))
                             (if fallback (list :error code :fallback) (list :error code)))))))
                (push (list (if set-st :set :case) f name expected outcome) rows)))))))))

(defun %classify (expected outcome)
  (cond ((eq (first outcome) :parse-error) :parse-gap)
        ((null expected) (if (eq (first outcome) :value) :already-correct :unexpected-raise))
        ((eq (first outcome) :value) :prize)
        ((member (second outcome) expected :test #'equal) :already-passing)
        (t :wrong-code)))

(defun report (&key (stream *standard-output*))
  "Print the truth table and the rollup the build/defer decision uses."
  (let* ((rows (truth-table))
         (tally (make-hash-table)))
    (format stream "~&=== XPath Static Typing — corpus truth table ===~%")
    (format stream "~&Feature gate BYPASSED. These cases skip in the ordinary gate~%")
    (format stream "~&(\"staticTyping\" is in *QT3-UNSUPPORTED-FEATURES*), which is correct~%")
    (format stream "~&there and useless here.~2%")
    (format stream "~&~12A ~34A ~20A ~A~%" "SCOPE" "CASE" "EXPECTED" "THIS ENGINE")
    (dolist (r rows)
      (destructuring-bind (scope set name expected outcome) r
        (declare (ignore set))
        (if (eq scope :file-error)
            (format stream "~&  !! set error: ~A~%" name)
            (let ((class (%classify expected outcome)))
              (incf (gethash class tally 0))
              (format stream "~&~12A ~34A ~20A ~A~@[  <-- ~A~]~%"
                      scope name
                      (or (format nil "~{~A~^|~}" expected) "(none)")
                      (if (eq (first outcome) :value)
                          (format nil "value[~D]" (second outcome))
                          ;; a raise naming no code: its type, so marked
                          (format nil "~A~:[~; (fallback)~]" (second outcome) (third outcome)))
                      (case class
                        (:prize "static typing would drain")
                        (:wrong-code "WRONG CODE - drainable now")
                        (:parse-gap "PARSE GAP - not static typing")
                        (t nil)))))))
    (format stream "~2&--- rollup ---~%")
    (dolist (k '(:prize :already-passing :wrong-code :parse-gap :already-correct :unexpected-raise))
      (let ((n (gethash k tally 0)))
        (when (plusp n)
          (format stream "~&  ~18A ~D~@[   ~A~]~%" k n
                  (case k
                    (:prize "the feature's actual prize")
                    (:wrong-code "ordinary gap, needs no feature")
                    (:parse-gap "parser gap, needs no feature")
                    (nil))))))
    (format stream "~&  ~18A ~D~%" :total (length rows))
    rows))

(defparameter +differential-stylesheet+
  "<xsl:stylesheet version=\"3.0\"
  xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\"
  xmlns:err=\"http://www.w3.org/2005/xqt-errors\"
  xmlns:fn=\"http://www.w3.org/2005/xpath-functions\"
  xmlns:xs=\"http://www.w3.org/2001/XMLSchema\">
  <xsl:output method=\"xml\" indent=\"yes\"/>
  <xsl:template match=\"/\">
    <probes>
      <xsl:for-each select=\"cases/case\">
        <xsl:variable name=\"e\" as=\"xs:string\" select=\"string(@expr)\"/>
        <xsl:variable name=\"n\" as=\"xs:string\" select=\"string(@n)\"/>
        <xsl:try>
          <xsl:variable name=\"r\" as=\"item()*\">
            <xsl:evaluate xpath=\"$e\" context-item=\".\"/>
          </xsl:variable>
          <probe n=\"{$n}\" outcome=\"value\" count=\"{count($r)}\"/>
          <xsl:catch>
            <probe n=\"{$n}\" outcome=\"error\" code=\"{$err:code}\"/>
          </xsl:catch>
        </xsl:try>
      </xsl:for-each>
    </probes>
  </xsl:template>
</xsl:stylesheet>
"
  "The licence-free differential. Pure XSLT 3.0 — no vendor, no jar,
   no licence — so it runs on Saxon's CLI, inside oXygen, or through
   this engine's own TRANSFORM-STRING. `fn:` is declared explicitly
   because XSLT does NOT predeclare it the way XQuery does; omitting
   it was the harness bug of 2026-09-01.

   Requires dynamic evaluation to be ENABLED (this engine defaults it
   off and correctly raises XTDE3175 when it is off — a uniform
   XTDE3175 across every cell means the flag, not the engine).")

(defun write-differential-harness (dir)
  "Write the differential stylesheet and its control-bearing case list
   into DIR. Run it through any XSLT 3.0 processor; read the CONTROLS
   first, then the cases."
  (ensure-directories-exist dir)
  (let ((cond-expr "if ( fn:current-dateTime() eq fn:dateTime( fn:current-date(), fn:current-time() ))"))
    (with-open-file (s (merge-pathnames "static-typing-cases.xml" dir)
                       :direction :output :if-exists :supersede)
      (format s "<cases>~%")
      ;; Controls first, and they must land on these outcomes or the
      ;; run has measured the harness rather than the processor.
      (format s "  <!-- CONTROLS: expect STATIC (inline) / caught XPTY0004 (via evaluate) -->~%")
      (format s "  <case n=\"CTL-static-literal-nonfn\" expr=\"fn:filter( 1 to 10, 1 )\"/>~%")
      (format s "  <case n=\"CTL-static-arith\" expr=\"fn:count(1) + xs:date(&quot;2020-01-01&quot;)\"/>~%")
      (format s "  <!-- CONTROLS: expect DYNAMIC, caught -->~%")
      (format s "  <case n=\"CTL-dyn-cast\" expr=\"xs:integer(&quot;abc&quot;)\"/>~%")
      (format s "  <case n=\"CTL-dyn-divzero\" expr=\"1 idiv 0\"/>~%")
      (format s "  <!-- CONTROL: expect a VALUE -->~%")
      (format s "  <case n=\"CTL-ok\" expr=\"1 + 1\"/>~%")
      (format s "  <!-- The nine former ledger rows: VALUE on this engine AND Saxon-EE -->~%")
      (dolist (c (list
                  (list "filter-007" (format nil "fn:filter( (), ~A then fn:exists#1 else 1 )" cond-expr))
                  (list "filter-016" "fn:filter( 1 to 10, function($arg) { if ($arg eq 100) then () else fn:true()})")
                  (list "filter-019" "fn:filter( 1 to 10, function($arg) { if ($arg eq 100) then 0 else fn:true()})")
                  (list "filter-022" "fn:filter( 1 to 10, function($arg) { if ($arg eq 100) then (fn:true(), fn:false()) else fn:true()})")
                  (list "foreachpair-032" (format nil "fn:for-each-pair( &quot;a&quot;, &quot;b&quot;, ~A then fn:concat#2 else () )" cond-expr))
                  (list "funarity-010" (format nil "fn:function-arity( ~A then fn:dateTime#2 else 1 )" cond-expr))
                  (list "funarity-012" (format nil "fn:function-arity( ~A then fn:dateTime#2 else () )" cond-expr))
                  (list "haschildren-012" (format nil "( ~A then . else 1 ) ! fn:has-children()" cond-expr))
                  (list "haschildren-013" (format nil "fn:has-children( ~A then . else 1 )" cond-expr))))
        (format s "  <case n=\"~A\" expr=\"~A\"/>~%" (first c) (second c)))
      (format s "</cases>~%"))
    (with-open-file (s (merge-pathnames "static-typing-differential.xsl" dir)
                       :direction :output :if-exists :supersede)
      (write-string +differential-stylesheet+ s)))
  (format t "~&Wrote static-typing-differential.xsl + static-typing-cases.xml to ~A~%" dir)
  dir)
