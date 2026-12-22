;;;; scxml/test/cells.lisp — internal record of 2026-11-25's census charts and the core's own
;;;; cells, on this system (internal record of 2026-11-26 H2 b).
;;;;
;;;; K3 a to d are internal record of 2026-11-25's known-bad charts, the ones selvedge-scxml fails
;;;; (its loop guard a lifetime bound, a SIMPLE-ERROR): here (a) a terminating
;;;; macrostep of 2,100 eventless microsteps signals MACROSTEP-LIMIT-EXCEEDED
;;;; under the default cap, at exactly 2,000 microsteps every time, and
;;;; reaches pass when the host raises the cap; (b) three events of about 700
;;;; microsteps each pass, the cap being per macrostep; (c) transition content
;;;; runs in document order (SCXML 1.0 §3.13), in the logs and in the trace;
;;;; (d) a runaway eventless loop stops with the named condition, never a raw
;;;; error. Then the null data model (SCXML 1.0 Appendix B.1), the core
;;;; driven through its builder with no SCXML document at all, and a host
;;;; that lives in time (RUN-DUE-BY, internal record of 2026-11-27).

(in-package #:cl-xml-vocabularies-scxml/test)

(defun chart-text (body &key (initial "s") (data "") (datamodel "xpath"))
  (format nil "<scxml xmlns='http://www.w3.org/2005/07/scxml' version='1.0' datamodel='~a' initial='~a'><datamodel>~a</datamodel>~a</scxml>"
          datamodel initial data body))

(defparameter +count-to-2100+
  (chart-text "<state id='s'>
                 <transition cond='$n &lt; 2100' target='s'><assign location='$n' expr='$n + 1'/></transition>
                 <transition cond='$n &gt;= 2100' target='pass'/>
               </state>
               <final id='pass'/>"
              :data "<data id='n' expr='0'/>")
  "K3 a: one macrostep of 2,101 eventless microsteps that ends.")

(defparameter +three-rounds-of-700+
  (chart-text "<state id='idle'>
                 <transition cond='$rounds = 3' target='pass'/>
                 <transition event='go' target='spin'><assign location='$k' expr='0'/></transition>
               </state>
               <state id='spin'>
                 <transition cond='$k &lt; 700' target='spin'><assign location='$k' expr='$k + 1'/></transition>
                 <transition cond='$k &gt;= 700' target='idle'><assign location='$rounds' expr='$rounds + 1'/></transition>
               </state>
               <final id='pass'/>"
              :initial "idle" :data "<data id='k' expr='0'/><data id='rounds' expr='0'/>")
  "K3 b: three external events, each a macrostep of about 700 microsteps.")

(defparameter +content-order+
  (chart-text "<parallel id='p'>
                 <state id='a'><state id='a1'/></state>
                 <state id='b'><state id='b1'><transition event='e'><log label='b' expr='1'/></transition></state></state>
                 <transition event='e'><log label='p' expr='2'/></transition>
               </parallel>"
              :initial "p")
  "K3 c: a parallel state's targetless transition written after a region's
   that both take e: document order runs b's content first, SCXML 1.0
   Appendix D's selection order p's.")

(defparameter +runaway+
  (chart-text "<state id='s'><transition target='s'/></state>")
  "K3 d: eventless transitions that loop for ever.")

(defun run-chart (text &key events (limit 2000) (datamodel nil))
  "Start TEXT's session on a host whose cap is LIMIT, then send EVENTS one at
   a time, each run to idle. (values SESSION CONDITION EVENTS-DONE OTHER):
   CONDITION the MACROSTEP-LIMIT-EXCEEDED caught by its type, OTHER any
   other error."
  (let ((host (make-statechart-host :macrostep-limit limit))
        (session nil) (done 0))
    (handler-case
        (progn
          (setf session (start-scxml host (read-scxml text) :datamodel datamodel))
          (run-until-idle host)
          (dolist (e events)
            (send-event session e)
            (run-until-idle host)
            (incf done))
          (values session nil done nil))
      (macrostep-limit-exceeded (c)
        (values (or session (macrostep-limit-exceeded-session c)) c done nil))
      (error (e) (values session nil done e)))))

(defun limit-count (condition)
  (and condition (macrostep-limit-exceeded-microsteps condition)))

(defun test-census-charts ()
  (format t "~&  -- internal record of 2026-11-25's census charts (K3 a-d) --~%")
  ;; (a) under the default cap: the named condition, at 2,000, every time
  (multiple-value-bind (s c done other) (run-chart +count-to-2100+)
    (declare (ignore done))
    (check "K3a default cap: MACROSTEP-LIMIT-EXCEEDED caught by its type" t (and c t))
    (check "K3a default cap: no other error" nil (and other (princ-to-string other)))
    (check "K3a default cap: stopped at 2,000 microsteps" 2000 (limit-count c))
    (check "K3a default cap: the session stopped, :limit-exceeded" '(nil :limit-exceeded)
           (and s (list (session-running-p s) (session-status s)))))
  (multiple-value-bind (s c) (run-chart +count-to-2100+)
    (declare (ignore s))
    (check "K3a again: the same microstep" 2000 (limit-count c)))
  ;; (a) the host raises the cap
  (multiple-value-bind (s c done other) (run-chart +count-to-2100+ :limit 5000)
    (declare (ignore done))
    (check "K3a cap 5,000: reaches pass" "pass" (and s (session-outcome s)))
    (check "K3a cap 5,000: no condition" nil (or c (and other (princ-to-string other)))))
  ;; (b) the cap is per macrostep
  (multiple-value-bind (s c done other) (run-chart +three-rounds-of-700+ :events '("go" "go" "go"))
    (check "K3b default cap: three events of ~700 microsteps reach pass" '("pass" 3)
           (list (and s (session-outcome s)) done))
    (check "K3b default cap: no condition" nil (or (limit-count c) (and other (princ-to-string other)))))
  ;; (c) document order
  (multiple-value-bind (s c done other) (run-chart +content-order+ :events '("e"))
    (declare (ignore c done))
    (check "K3c: content in document order (SCXML 1.0 §3.13): logs b then p" '("b" "p")
           (and s (mapcar #'first (session-logs s))))
    (check "K3c: no error" nil (and other (princ-to-string other)))
    (let ((step (and s (find-if (lambda (e) (and (eq (trace-entry-kind e) :microstep) (trace-entry-event e)
                                                 (equal (event-name (trace-entry-event e)) "e")))
                                (session-trace s)))))
      (check "K3c: the trace's microstep lists b1's transition before p's" '("b1" "p")
             (and step (mapcar (lambda (tr) (state-id (transition-source tr))) (trace-entry-transitions step))))))
  ;; (d) the runaway loop
  (multiple-value-bind (s c done other) (run-chart +runaway+)
    (declare (ignore s done))
    (check "K3d: a runaway loop signals MACROSTEP-LIMIT-EXCEEDED" 2000 (limit-count c))
    (check "K3d: never a raw error" nil (and other (princ-to-string other))))
  (multiple-value-bind (s c) (run-chart +runaway+ :limit 10)
    (declare (ignore s))
    (check "K3d: the host's cap is the cap (10)" 10 (limit-count c))))

(defun long-session-run (n &key trace-limit (block 1000) (sub 100))
  "A session of a one-state chart sent N `tick' events, each run to idle, on
   a host whose TRACE-LIMIT is TRACE-LIMIT. (values SESSION FIRST LAST): the
   MEDIAN real seconds of the SUB-event runs that make up the first and the
   last BLOCK events — a median, so one collection landing in a block does
   not decide it."
  (let* ((host (make-statechart-host :trace-limit trace-limit))
         (session (start-scxml host (read-scxml (chart-text "<state id='s'><transition event='tick' target='s'/></state>"
                                                            :datamodel "null"))))
         (first '()) (last '()))
    (run-until-idle host)
    (flet ((median (xs)
             (let ((v (sort (coerce xs 'vector) #'<)))
               (if (zerop (length v)) 0 (/ (aref v (floor (length v) 2)) internal-time-units-per-second)))))
      (loop for i from 0 below n by sub
            for t0 = (get-internal-real-time)
            do (dotimes (j (min sub (- n i)))
                 (send-event session "tick")
                 (run-until-idle host))
               (let ((dt (- (get-internal-real-time) t0)))
                 (cond ((< i block) (push dt first))
                       ((>= i (- n block)) (push dt last)))))
      (values session (median first) (median last)))))

(defun test-long-session ()
  "internal record of 2026-12-17 S0 (plan-1156 Q5): a session's cost per event does not grow with
   its age, and a host's TRACE-LIMIT bounds the trace without renumbering it.
   Before S0 each step numbered its trace entry by the trace's LENGTH, O(n)
   per step (internal record of 2026-12-17's record has the measure before and after). The
   cell's threshold, 4, leaves room for a noisy host; H0's prediction is 2."
  (format t "~&  -- a long session (internal record of 2026-12-17 S0) --~%")
  ;; the cost, on an UNBOUNDED trace: a bound alone keeps the list short and
  ;; hides a length-counting step (found by running this cell on the old body)
  (multiple-value-bind (s first last) (long-session-run 20000)
    (declare (ignore s))
    (let ((ratio (/ last (max first 1/1000000))))
      (format t "~&    20,000 events, trace unbounded: median 100 events, first 1,000 ~,5f s, last 1,000 ~,5f s, ratio ~,2f~%"
              first last ratio)
      (check "S0: the last 1,000 events cost under 4x the first 1,000 (medians)" t (< ratio 4))))
  (let ((s (long-session-run 20000 :trace-limit 100)))
    (let ((trace (session-trace s)))
      (check "S0: a bound of 100 keeps 100 entries" 100 (length trace))
      (check "S0: they are the latest, numbered on from the first"
             (loop for i from (- (session-trace-count s) 99) to (session-trace-count s) collect i)
             (mapcar #'trace-entry-number trace))
      (check "S0: every entry was counted (initialize + 20,000 steps)" t (> (session-trace-count s) 20000))))
  (let ((bounded (long-session-run 300 :trace-limit 7))
        (unbounded (long-session-run 300)))
    (check "S0: a bounded trace numbers its entries as the unbounded one does"
           (last (mapcar #'trace-entry-number (session-trace unbounded)) 7)
           (mapcar #'trace-entry-number (session-trace bounded)))
    (check "S0: an unbounded trace keeps every entry" (session-trace-count unbounded)
           (length (session-trace unbounded)))))

(defun test-null-datamodel ()
  (format t "~&  -- the null data model (SCXML 1.0 Appendix B.1) --~%")
  (let ((in-chart (chart-text "<parallel id='p'>
                                 <state id='ps0'>
                                   <transition cond=\"In('s1')\" target='fail'/>
                                   <transition cond=\"In('ps1')\" target='pass'/>
                                   <transition target='fail'/>
                                 </state>
                                 <state id='ps1'/>
                               </parallel>
                               <state id='s1'/><final id='pass'/><final id='fail'/>"
                              :initial "p" :datamodel "null")))
    (multiple-value-bind (s c done other) (run-chart in-chart)
      (declare (ignore c done))
      (check "null: In() is the condition language" "pass" (and s (session-outcome s)))
      (check "null: no error" nil (and other (princ-to-string other)))
      (check "null: the session's data model is the null policy" "null"
             (and s (dm-name (session-datamodel s))))))
  (let ((other-expression (chart-text "<state id='s'>
                                         <transition cond='1 = 1' target='fail'/>
                                         <transition event='error.execution' target='pass'/>
                                       </state><final id='pass'/><final id='fail'/>"
                                      :datamodel "null")))
    (check "null: any other condition is false with error.execution" "pass"
           (session-outcome (run-chart other-expression))))
  (let ((assign (chart-text "<state id='s'>
                               <onentry><assign location='x' expr='1'/><raise event='after'/></onentry>
                               <transition event='error.execution' target='pass'/>
                               <transition event='after' target='fail'/>
                             </state><final id='pass'/><final id='fail'/>"
                            :datamodel "null")))
    (check "null: <assign> is error.execution, and ends its block" "pass"
           (session-outcome (run-chart assign))))
  (let ((spaced (chart-text "<state id='s'>
                               <transition cond=' In ( &quot;s&quot; ) ' target='pass'/>
                             </state><final id='pass'/>"
                            :datamodel "null"))
        (combined (chart-text "<state id='s'>
                                 <transition cond=\"In('s') or In('t')\" target='fail'/>
                                 <transition event='error.execution' target='pass'/>
                               </state><final id='pass'/><final id='fail'/>"
                              :datamodel "null")))
    (check "null: In(\"s\") with white space around its parts is read" "pass"
           (session-outcome (run-chart spaced)))
    (check "null: In() combined with another is not the null model's language" "pass"
           (session-outcome (run-chart combined)))))

(defun test-engine-state ()
  "internal record of 2026-11-26: the XPath data model binds the engine state it depends on.
   In an image where the XQuery Update Facility's system is loaded and its
   key is OFF in the global EVAL::*LOADED-EXTENSIONS* — what a QT4 suite's
   ENSURE-QT4-OPTIONAL-EXTENSIONS leaves, and what made the label 67/174 at
   i333 — a session still builds its document, binds its system variables
   and does each <assign> (update expressions, XQUF 3.0 §2.4), and leaves
   the key as it found it."
  (format t "~&  -- the engine state the XPath data model binds (internal record of 2026-11-26) --~%")
  (let ((chart (chart-text "<state id='s'>
                              <onentry><assign location='$n' expr='$n + 1'/>
                                       <assign location='$n' type='addattribute' attr='seen' expr='1'/></onentry>
                              <transition cond='$n = 1 and $n/@seen = 1' target='pass'/>
                              <transition target='fail'/>
                            </state><final id='pass'/><final id='fail'/>"
                           :data "<data id='n' expr='0'/>")))
    (dolist (state '(:off :on))
      (let ((eval::*loaded-extensions*
              (if (eq state :off)
                  (remove :xquery-update eval::*loaded-extensions*)
                  (adjoin :xquery-update eval::*loaded-extensions*))))
        (multiple-value-bind (s c done other) (run-chart chart)
          (declare (ignore c done))
          (check (format nil "internal record of 2026-11-26: the facility's key ~a in the image — a session's updates done, pass" state)
                 '("pass" nil) (list (and s (session-outcome s)) (and other (princ-to-string other))))
          (check (format nil "internal record of 2026-11-26: the facility's key ~a in the image — left ~:*~a by the session" state)
                 (eq state :on) (and (member :xquery-update eval::*loaded-extensions*) t)))))))

(defun test-host-in-time ()
  "internal record of 2026-11-27: RUN-DUE-BY, the core's call for a host that lives in time. A
   120 ms delayed send (SCXML 1.0 §6.2) set at 1000 is not fired by a sample
   at 1010 or 1119 and is fired at 1120; a send made when it fires is timed
   from 1120; a real clock's call at its own now fires nothing that is not
   due; RUN-UNTIL-IDLE still moves the clock to the timer (internal record of 2026-11-26 F9)."
  (format t "~&  -- a host that lives in time (internal record of 2026-11-27) --~%")
  (flet ((start (&key chained (clock (make-instance 'virtual-clock)) (at 1000))
           (advance-clock-to clock at)
           (let* ((host (make-statechart-host :clock clock))
                  (session (start-scxml host (read-scxml (chart-text (format nil "<state id='s'>
                               <onentry><send event='late' delay='120ms'/></onentry>
                               <transition event='late' target='~:[pass~;mid~]'/>
                             </state>
                             <state id='mid'>
                               <onentry><send event='later' delay='50ms'/></onentry>
                               <transition event='later' target='pass'/>
                             </state>
                             <final id='pass'/>" chained))))))
             (loop while (step-host host))
             (values host session)))
         (state (host session)
           (list (session-active-ids session) (clock-now (host-clock host))
                 (sort (mapcar #'first (host-timers host)) #'<))))
    (multiple-value-bind (host session) (start)
      (run-due-by host 1010)
      (check "internal record of 2026-11-27 D1: a 120 ms send set at 1000, sampled at 1010 — not fired, queued, the clock at 1010"
             '(("s") 1010 (1120)) (state host session))
      (run-due-by host 1119)
      (check "internal record of 2026-11-27 D1b: sampled at 1119 — not fired" '(("s") 1119 (1120)) (state host session))
      (run-due-by host 1120)
      (check "internal record of 2026-11-27 D3: sampled at 1120 — fired, the session in pass" '((() 1120 ()) "pass")
             (list (state host session) (session-outcome session))))
    (multiple-value-bind (host session) (start :chained t)
      (run-due-by host 1169)
      (check "internal record of 2026-11-27 D4a: a 50 ms send made when the first fires, at 1120 — queued for 1170"
             '(("mid") 1169 (1170)) (state host session))
      (run-due-by host 1200)
      (check "internal record of 2026-11-27 D4b: both fired by 1200" '((() 1200 ()) "pass")
             (list (state host session) (session-outcome session))))
    (multiple-value-bind (host session) (start :clock (make-instance 'real-clock) :at 0)
      (run-due-by host (clock-now (host-clock host)))
      (check "internal record of 2026-11-27 D5: a real clock's host, at its now — the 120 ms send not fired" '(("s") 1)
             (list (session-active-ids session) (length (host-timers host)))))
    (multiple-value-bind (host session) (start)
      (run-until-idle host)
      (check "internal record of 2026-11-27 D2: RUN-UNTIL-IDLE after the 1010 sample moves the clock to the timer, 1120"
             '((() 1120 ()) "pass") (list (state host session) (session-outcome session))))))

(defun test-core-builder ()
  "The core as an API of its own: a chart built through the builder, no
   SCXML document, content and conditions plain functions of a session."
  (format t "~&  -- the core through its builder --~%")
  (let* ((log '())
         (b (make-chart-builder))
         (root (builder-add-state b nil :root))
         (s1 (builder-add-state b root :state :id "s1"))
         (s2 (builder-add-state b root :state :id "s2"))
         (done (builder-add-state b root :final :id "done")))
    (declare (ignore s2 done))
    (builder-add-onentry b s1 (lambda (s) (declare (ignore s)) (push :entered-s1 log)))
    (builder-add-transition b s1 :events '("go") :target-ids '("s2")
                                 :content (lambda (s) (declare (ignore s)) (push :went log)))
    (builder-add-transition b (find-if (lambda (x) (equal (state-id x) "s2")) (state-children root))
                            :condition (lambda (s) (declare (ignore s)) t) :target-ids '("done"))
    (let* ((chart (finish-chart b :name "built"))
           (host (make-statechart-host))
           (session (start-session host chart (make-null-datamodel))))
      (send-external-event session (make-event "go" :type "external"))
      (run-until-idle host)
      (check "core: a built chart runs to its final state" '(:finished "done")
             (list (session-status session) (session-outcome session)))
      (check "core: content and conditions are functions of the session" '(:entered-s1 :went)
             (reverse log))))
  (check "core: two states with one id are a CHART-ERROR" t
         (handler-case (let ((b (make-chart-builder)))
                         (let ((r (builder-add-state b nil :root)))
                           (builder-add-state b r :state :id "x")
                           (builder-add-state b r :state :id "x")
                           nil))
           (chart-error () t)))
  (check "facade: a target that is no state is an SCXML-DOCUMENT-ERROR" t
         (handler-case (progn (read-scxml (chart-text "<state id='s'><transition target='nowhere'/></state>")) nil)
           (scxml-document-error () t)))
  (check "facade: an unknown data model is UNSUPPORTED-DATAMODEL" "ecmascript"
         (handler-case (progn (read-scxml (chart-text "<state id='s'/>" :datamodel "ecmascript")) nil)
           (unsupported-datamodel (e) (unsupported-datamodel-name e)))))
