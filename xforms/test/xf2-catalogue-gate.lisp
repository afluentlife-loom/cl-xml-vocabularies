;;;; xforms/test/xf2-catalogue-gate.lisp — XF2 (2026-10-18): the Q5 catalogue
;;;; (xforms/data/xforms11-model-cases.xml) run on the in-process FormModel
;;;; (XF1) by xforms/tools/xforms11-runner.lisp, and gated as the 4.0 corpora
;;;; are (test/gate-40.lisp): each case's verdict is BOOKED in
;;;; xforms/data/xforms11-model-gate.sexp — measured, with a hand-written cause
;;;; for each case that does not pass — and a run that differs is red, a
;;;; booked failure that passes is STALE and red.
;;;;
;;;; Three parts: inline cells pinning the runner's judgements on the
;;;; FormModel (a step, message order and level, no-message, an exception, a
;;;; halted form, not run); the booking judge on synthetic outcomes, so the
;;;; ratchet is pinned without the corpus; and the ratchet itself, over the
;;;; whole catalogue, when the OPTIONAL corpus xforms11-tests is cached (a gate
;;;; host without it prints why the ratchet did not run).

(in-package #:cl-xml-vocabularies-xforms/test)

(defun xf2-form (models body)
  "An XForms document: MODELS in its head, BODY in its body; the test prefix
   d: is urn:intel-xf2-gate."
  (format nil "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms' xmlns:ev='http://www.w3.org/2001/xml-events' xmlns:d='urn:intel-xf2-gate'><h:head>~a</h:head><h:body>~a</h:body></h:html>"
          models body))

(defun xf2-outcomes (models body scenario)
  "Each check of SCENARIO on the form, as the runner judges it on the
   FormModel: :PASS, :FAIL or :NOT-RUN; (:ERROR MESSAGE) when the runner
   raised."
  (handler-case
      (mapcar (lambda (c) (first (second c)))
              (rest (uiop:symbol-call
                     :xforms11-runner :check-inline (xf2-form models body)
                     (format nil "<case id='t' path='t' section='4' title='t'><criterion>t</criterion><scenario>~a</scenario></case>"
                             scenario))))
    (error (e) (list :error (princ-to-string e)))))

(defparameter +xf2-model+
  "<xf:model id='m'><xf:instance><d:r><d:a>1</d:a><d:c/></d:r></xf:instance><xf:message ev:event='xforms-ready' level='modal'>first</xf:message><xf:message ev:event='xforms-ready' level='modeless'>second</xf:message><xf:message ev:event='ping' level='modal'>pong</xf:message></xf:model>"
  "XF2: a model showing two messages at xforms-ready, and one for a custom
   event.")

(defparameter +xf2-cells+
  `(("initialization's messages, in order (the catalogue grammar: \"in order among the scenario's message checks\")"
     ,+xf2-model+ "" "<message>first</message><message>second</message>" (:pass :pass))
    ("messages out of order fail"
     ,+xf2-model+ "" "<message>second</message><message>first</message>" (:pass :fail))
    ("a message at another level fails"
     ,+xf2-model+ "" "<message level='modal'>second</message>" (:fail))
    ("no-message: a message not shown holds, one shown fails; empty, any message fails"
     ,+xf2-model+ "" "<no-message>pong</no-message><no-message>first</no-message><no-message/>" (:pass :fail :fail))
    ("a step: activate a trigger by its label (XForms 1.1 §4.6.8), its write checked, only its messages counted"
     ,+xf2-model+ "<xf:trigger><xf:label>Go</xf:label><xf:action ev:event='DOMActivate'><xf:setvalue ref='d:c'>set</xf:setvalue><xf:message>went</xf:message></xf:action></xf:trigger>"
     "<activate trigger='Go'/><node ref='d:c' value='set'/><message>went</message><message>first</message>" (:pass :pass :fail))
    ("a step that names no control fails its scenario"
     ,+xf2-model+ "" "<activate trigger='Nothing'/><node ref='d:a' value='1'/>" (:fail))
    ("an input step: the user's text in the bound node (XForms 1.1 §4.6.1), a readonly node unchanged"
     "<xf:model><xf:instance><d:r><d:a/><d:b>keep</d:b></d:r></xf:instance><xf:bind nodeset='d:b' readonly='true()'/></xf:model>"
     "<xf:input ref='d:a'><xf:label>A</xf:label></xf:input><xf:input ref='d:b'><xf:label>B</xf:label></xf:input>"
     "<input ref='d:a'>typed</input><input ref='d:b'>no</input><node ref='d:a' value='typed'/><node ref='d:b' value='keep'/>" (:pass :pass))
    ("a dispatch step with no target goes to the default model"
     ,+xf2-model+ "" "<dispatch name='ping'/><message>pong</message>" (:pass))
    ("an exception: the event the form halted on (XForms 1.1 §4.5.1), and not another"
     "<xf:model><xf:instance><d:r><d:a/></d:r></xf:instance><xf:bind nodeset='d:a' required='true()'/><xf:bind nodeset='/d:r/d:a' required='true()'/></xf:model>"
     "" "<exception event='xforms-binding-exception'/><exception event='xforms-compute-exception'/>" (:pass :fail))
    ("a halted form shows nothing: \"no value\" holds, a value to see fails (XForms 1.1 §4.5)"
     "<xf:model><xf:instance><d:r><d:a/></d:r></xf:instance><xf:bind nodeset='d:a' calculate=\"property('reserved')\"/></xf:model>"
     "" "<exception event='xforms-compute-exception'/><value expr='1'/><value expr='1'>1</value>" (:pass :pass :fail))
    ("a submission is not run (the design note's section 1.5)"
     ,+xf2-model+ "<xf:submit submission='s'><xf:label>Send</xf:label></xf:submit>"
     "<activate trigger='Send'/><node ref='d:a' value='1'/>" (:not-run))
    ("a value through XPath 1.0's string(), the 1.1 profile's: an integer outside 1e6 has no exponent"
     ,+xf2-model+ "" "<value expr='31536000 * 1'>31536000</value><value expr='0.5 div 1'>0.5</value>" (:pass :pass)))
  "XF2: (LABEL MODELS BODY SCENARIO EXPECTED) — the runner's judgements on
   the FormModel, each with a twin that must fail.")

(defparameter +xf2-booking-cells+
  '(("a run equal to its booking is green"
     (("a" :pass) ("b" :fail)) (:cases (("a" :pass) ("b" :fail)) :causes (("b" :class :catalogue :reason "r")))
     ())
    ("a booked pass that fails is a regression"
     (("a" :fail)) (:cases (("a" :pass))) (:regression))
    ("a booked failure that passes is stale"
     (("b" :pass)) (:cases (("b" :fail)) :causes (("b" :class :catalogue :reason "r"))) (:stale))
    ("a cause for a case booked to pass is stale"
     (("a" :pass)) (:cases (("a" :pass)) :causes (("a" :class :catalogue :reason "r"))) (:stale-cause))
    ("a case with no row is unbooked; a row with no case is missing"
     (("a" :pass)) (:cases (("z" :pass))) (:unbooked :missing))
    ("a failure with no cause is unexplained"
     (("b" :fail)) (:cases (("b" :fail))) (:unexplained))
    ("another non-passing verdict is a change"
     (("b" :not-run)) (:cases (("b" :fail)) :causes (("b" :class :out-of-slice :reason "r"))) (:changed)))
  "XF2: (LABEL OUTCOMES BOOKING EXPECTED-KINDS) — JUDGE-BOOKING on synthetic
   outcomes: the ratchet's judgement, pinned without the corpus.")

(defun xf2-corpus-p ()
  "Is the optional corpus xforms11-tests cached here?"
  (ignore-errors (probe-file (uiop:symbol-call :xforms11-runner :suite-root))))

(defparameter +xf2-corpus-facility+ "cached corpus xforms11-tests (tools/corpus.sh fill)"
  "The facility a cell over the optional corpus is skipped for where it is
   not cached: SKIP-CHECK names it (intel-gh H1, 2026-10-22).")

(defun xf2-checks-rendering (checks)
  "A failing case's CHECKS, ((KIND (OUTCOME PROBLEMS…)) …) as CASE-OUTCOMES
   gives them, as the text the gate's case register digests (internal record of 2026-12-01): one
   line per check, its kind, outcome and problems, printed plainly."
  (let ((*print-pretty* nil) (*print-case* :downcase))
    (format nil "~{~a~%~}" (mapcar #'prin1-to-string checks))))

(defun test-xquery-reader-xf2-catalogue-gate ()
  "XF2 (2026-10-18): the catalogue on the FormModel — the runner's
   judgements on inline forms, the booking judge on synthetic outcomes, and
   the ratchet over the whole catalogue against
   xforms/data/xforms11-model-gate.sexp when the corpus is cached."
  (format t "~%--- XF2: the Q5 catalogue on the FormModel, as a ratchet ---~%")
  (xf5-runner)
  (loop for (label models body scenario expected) in +xf2-cells+
        do (check (format nil "xf2 runner: ~a" label) expected (xf2-outcomes models body scenario) :test #'equal))
  (loop for (label outcomes booking expected) in +xf2-booking-cells+
        do (check (format nil "xf2 booking judge: ~a" label) expected
                  (handler-case (mapcar #'first (uiop:symbol-call :xforms11-runner :judge-booking
                                                                  (mapcar (lambda (o) (append o (list nil))) outcomes)
                                                                  booking))
                    (error (e) (list :error (princ-to-string e))))
                  :test #'equal))
  (let ((booking (handler-case (uiop:symbol-call :xforms11-runner :read-booking)
                   (error (e) (list :error (princ-to-string e))))))
    (check "xf2 the booking reads, every cause has a known class and a reason" t
           (and (listp (getf booking :cases)) (plusp (length (getf booking :cases)))
                (every (lambda (c) (and (member (getf (rest c) :class)
                                                '(:form-model :compiler :xpath-compat :catalogue :renderer :out-of-slice))
                                        (stringp (getf (rest c) :reason))))
                       (getf booking :causes))))
    ;; Decision of 2026-11-22 (internal record of 2026-11-22): the booking ships, so its :measured names
    ;; the host it was measured on only by the placeholder.
    (check "xf2 the booking names its measuring host by the placeholder <host>" t
           (let ((m (getf booking :measured))) (and (stringp m) (search ", <host>, " m) t)))
    (if (not (xf2-corpus-p))
        (skip-check "xf2 the catalogue on the FormModel matches its booking (no regression, nothing stale, every failure explained)"
                    +xf2-corpus-facility+)
        (let* ((outcomes (handler-case (uiop:symbol-call :xforms11-runner :case-outcomes
                                                         (uiop:symbol-call :xforms11-runner :read-catalogue))
                           (error (e) (list (list "run" :error (princ-to-string e))))))
               (findings (uiop:symbol-call :xforms11-runner :judge-booking outcomes booking)))
          ;; every case recorded for the gate's case register (internal record of 2026-12-01,
          ;; decision of 2026-11-29): a pass by its id; any other verdict with the
          ;; exception its form halted on, a failure with a digest of its
          ;; checks, a check not run with why (the runner's NOT-RUN-CLASS),
          ;; so a booked failure whose exception or failing check moves is
          ;; red there, though its verdict here is the booked one
          (with-case-records ("xforms11" "xforms/data/xforms11-model-cases.xml")
            (loop for (id verdict detail code checks) in outcomes
                  do (cond ((eq verdict :pass) (note-case id :pass))
                           ((eq verdict :fail)
                            (note-case-value checks #'xf2-checks-rendering)
                            (note-case id :fail :code code))
                           (t (note-case id verdict :code code
                                         :reason (and (eq (first (second detail)) :not-run)
                                                      (uiop:symbol-call :xforms11-runner :not-run-class
                                                                        (second (second detail)))))))))
          (format t "~&  xf2 catalogue: ~d cases checkable, ~d pass, ~d fail, ~d not run (booking: ~a)~%"
                  (length outcomes) (count :pass outcomes :key #'second) (count :fail outcomes :key #'second)
                  (count :not-run outcomes :key #'second) (getf booking :measured))
          (check "xf2 the catalogue on the FormModel matches its booking (no regression, nothing stale, every failure explained)"
                 nil findings :test #'equal)))))
