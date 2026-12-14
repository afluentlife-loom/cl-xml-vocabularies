;;;; advice.lisp — symbol-function advice for ad-hoc engine debugging.
;;;;
;;;; (inspection-enhancements-2026-08, item 2.) A DEBUGGING tool,
;;;; deliberately not part of any production system's depends-on: it
;;;; instruments functions that have NO pre-placed hook, the case the
;;;; context-constructor arc's *FOCUS-OBSERVER* seam cannot cover by
;;;; design (a cast inside an XPath evaluation, a resolver, any
;;;; internal function — anything that is not a focus change).
;;;;
;;;; WHY THIS EXISTS. The castable-006 diagnosis (schema-aware-2026-08)
;;;; needed exactly this — advise CASTABLE-EXPRESSION-P, capture every
;;;; call's arguments and answer, read the log — and it was hand-
;;;; rolled in ten minutes. It also lost a full cold-process run to a
;;;; LET-scope slip: the restoring form closed over ORIGINAL from a
;;;; binding that had already gone out of scope by the time the
;;;; UNWIND-PROTECT cleanup ran. That failure mode — not a wrong
;;;; answer, a silently unbound variable at the worst possible
;;;; moment — is exactly what a tested, reusable macro removes.
;;;;
;;;; WHY (SETF (FDEFINITION ...)) AND NOT A CLOSURE-CHAINED SPECIAL.
;;;; The xpath-breakpoint arc's *FOCUS-OBSERVER* deliberately uses a
;;;; dynamic variable — thread-local, self-unwinding, and every
;;;; consumer (the compositor, the breakpoint, this codebase's other
;;;; instruments) already agrees to READ it at a chosen point. Advice
;;;; instruments functions that made no such agreement; there is no
;;;; special for it to read. Redefining the SYMBOL-FUNCTION is the
;;;; only way to reach a call site that was never written to be
;;;; observed — precisely the CL-native answer this project's own
;;;; xsd/install-classes.lisp already uses for the same primitive
;;;; ((SETF (FDEFINITION ...)) installing generated forwarders).
;;;;
;;;; THE COST OF THAT CHOICE, NAMED RATHER THAN DISCOVERED LATER:
;;;; PROCESS-GLOBAL. Unlike *FOCUS-OBSERVER* — and unlike every other
;;;; dynamic-variable instrument this codebase deliberately keeps
;;;; thread-local (*IN-SCOPE-SCHEMA-VOCABULARIES*'s own docstring says
;;;; so in as many words) — advice installed here is visible to EVERY
;;;; thread for as long as it is armed. One thread's advice fires
;;;; inside another thread's transform. Fine for the single-threaded
;;;; debugging sessions this tool serves; wrong for anything touching
;;;; backlog_map_concurrency's parallel-transform work, which must
;;;; never reach for this.
;;;;
;;;; THE OTHER NAMED HAZARD: a globally DECLAIMed INLINE function's
;;;; inlined call sites do not see a redefined SYMBOL-FUNCTION at all
;;;; — the call was compiled directly into the caller. WITH-ADVICE
;;;; WARNs when this is detectable (SB-INT:INFO), because it is
;;;; exactly the failure shape that degrades quietly: advice appears
;;;; to install, the out-of-line call sites see it, and any inlined
;;;; one silently does not.

(require :asdf)

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(load-without-reload:load-without-reload "cl-xml-vocabularies/impl")

(defpackage #:cl-xml-vocabularies/advice
  (:nicknames #:advice)
  (:use #:cl)
  (:export #:with-advice #:with-call-log))

(in-package #:cl-xml-vocabularies/advice)

(defun warn-if-inlined (name)
  "WARN (never error — the function is still advised; only inlined
   call sites compiled BEFORE this warning will miss it) when NAME is
   globally DECLAIMed INLINE. Checked via SB-INT:INFO rather than
   documented as a caveat and left for the user to remember, because
   the whole point of naming this hazard is that it is otherwise
   silent — nothing else would tell you."
  #+sbcl
  (when (eq (sb-int:info :function :inlinep name) 'cl:inline)
    (warn "ADVICE: ~S is globally declaimed INLINE. Advice on it is ~
           installed, but any call site the compiler already inlined ~
           (including, possibly, call sites inside this very image) ~
           will not see it — only OUT-OF-LINE calls to the symbol do."
          name)))

(defmacro with-advice (bindings &body body)
  "Run BODY with each NAME in BINDINGS — ((name wrapper) ...) —
   temporarily replaced by (WRAPPER original &rest args), ORIGINAL
   being NAME's function before this form ran. Restored by
   UNWIND-PROTECT, in REVERSE installation order, even on a non-local
   exit — advice left armed after an error is the hazard this macro
   exists to remove, the same class of bug the castable-006 diagnosis
   hit by hand.

   NESTS: an inner WITH-ADVICE on the same NAME sees the outer one's
   replacement as its own ORIGINAL, so wrappers compose front-to-back
   exactly like the *FOCUS-OBSERVER* chaining idiom
   (xpath-breakpoint-2026-08) — `(let ((prev *focus-observer*)) ...)`
   — applied to a symbol instead of a special.

   PROCESS-GLOBAL — see this file's header comment. Not for use
   alongside parallel-transform work."
  (let ((installs (mapcar
                    (lambda (b)
                      (destructuring-bind (name wrapper) b
                        (list `',name (gensym "ORIGINAL") wrapper)))
                    bindings)))
    `(let ,(mapcar (lambda (i) (list (second i) `(fdefinition ,(first i)))) installs)
       ,@(mapcar (lambda (i)
                   (destructuring-bind (name-form orig wrapper) i
                     `(progn
                        (warn-if-inlined ,name-form)
                        (setf (fdefinition ,name-form)
                              (let ((original ,orig))
                                (lambda (&rest args)
                                  (apply ,wrapper original args)))))))
                 installs)
       (unwind-protect
            (progn ,@body)
         ,@(mapcar (lambda (i)
                     `(setf (fdefinition ,(first i)) ,(second i)))
                   (reverse installs))))))

(defmacro with-call-log ((name &key (describe t)) &body body)
  "Run BODY with NAME's calls recorded, one per call NAME makes during
   BODY's dynamic extent. NAME's own behaviour is unchanged: this is
   WITH-ADVICE with a wrapper that only observes.

   Returns (values LOG BODY-RESULT). LOG is a list, most recent call
   LAST, of (:args ARGS :result RESULT :shape SHAPE) plists — capture
   the log with the ordinary Lisp idiom for a form's value outliving
   its own extent:
     (defparameter *log* (advice:with-call-log (some-function) ...))
   (An earlier draft tried to bind the log to a caller-named variable
   INSIDE the macro's own LET — which is exactly the trap it exists to
   remove: that variable is lexically scoped to the expansion, gone
   the moment the form returns, invisible to any LATER top-level form
   that wants to read it. Caught by trying it, not by reasoning about
   it — the same class of mistake as the castable-006 diagnosis's own
   LET-scope slip this tool was built to stop repeating.)

   The exact capture shape the castable-006 diagnosis hand-wrote
   (schema-aware-2026-08) — this macro is that pattern, packaged so
   the next diagnosis does not re-derive it.

   DESCRIBE, true by default, adds :SHAPE via
   CL-XML-VOCABULARIES/EVAL:DESCRIBE-XDM-VALUE applied to RESULT
   (inspection-enhancements-2026-08 item 3) — the exact question the
   castable-006 diagnosis needed answered (`items=1` vs `items=3`) and
   had to hand-compute. Pass :DESCRIBE NIL to skip it for a function
   whose result DESCRIBE-XDM-VALUE cannot usefully classify (a
   boolean, a CL condition) or when the extra work is not wanted."
  (let ((entries (gensym "ENTRIES")) (result (gensym "RESULT")))
    `(let ((,entries nil))
       (let ((,result
               (with-advice ((,name (lambda (original &rest args)
                                     (let ((call-result (apply original args)))
                                       (push (list :args args :result call-result
                                                   ,@(when describe
                                                       `(:shape (ignore-errors
                                                                 (cl-xml-vocabularies/eval:describe-xdm-value
                                                                  call-result)))))
                                             ,entries)
                                       call-result))))
                 ,@body)))
         (values (nreverse ,entries) ,result)))))
