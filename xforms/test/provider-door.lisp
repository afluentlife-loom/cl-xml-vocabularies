;;;; xforms/test/provider-door.lisp — XL2: the :XFC provider's one door.
;;;;
;;;; The engine keeps two provider channels as open registration points
;;;; (src/eval/eval.lisp): the declared-function channel, asked on every call
;;;; of every expression, and the optional-extension channel
;;;; (REGISTER-EXTENSION-FUNCTION-PROVIDER), asked only once a call has
;;;; resolved to no built-in. This system registers :XFC on the second when it
;;;; loads (since 2026-10-25; on the first before, which cost every built-in
;;;; call a turn — internal record of 2026-10-24 R2). The pins hold that place,
;;;; that a built-in call never asks the row, and that neither channel grows:
;;;; one row however often the door is taken, and no allocation per call.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +xl2-engine-provider-keys+ '(:xslt :xquery)
  "XL2 (2026-10-16): the declared-function providers the ENGINE registers,
   measured in a cold image with cl-xml-vocabularies/xquery and /test loaded
   and this system not — the declared channel's rows, which XForms leaves as
   they are since 2026-10-25 (its :XFC row is on the extension channel).")

(defun provider-keys (&optional (rows xeval:*declared-function-providers*))
  (mapcar #'first rows))

(defun resolver-bytes (name arity calls)
  "Bytes allocated by CALLS calls of the channel's resolution of NAME with
   ARITY — what every function call in every expression pays."
  (let ((resolve (symbol-function 'xeval:resolve-declared-function)))
    (funcall resolve name arity)
    (let ((before (sb-ext:get-bytes-consed)))
      (dotimes (i calls) (funcall resolve name arity))
      (- (sb-ext:get-bytes-consed) before))))

(defun test-xquery-reader-xl2-provider-door ()
  "XL2 (2026-10-16): the xfc provider lives in xforms/ and enters the
   engine by one door, REGISTER-XFC-FUNCTIONS, run once at load. Since
   2026-10-25 (afl-lead E5) that door is the OPTIONAL-EXTENSION channel
   (EVAL:*EXTENSION-FUNCTION-PROVIDERS*), not the declared-function one:
   EVAL-FUNCTION-CALL asks the declared channel on every evaluation of every
   call, so the :xfc row there made each built-in call pay a turn to serve
   xfc:xqueryx alone (internal record of 2026-10-24 R2, the cost fn:put's row
   had, moved in 65b73d6c). The pins hold the new place, that a built-in
   call never asks the row, and the door's effect through both hosts."
  (format t "~%--- XL2: the xfc provider's one door ---~%")
  (let ((row (assoc :xfc xeval:*extension-function-providers*)))
    (check "xl2 the declared channel holds the engine's providers and no :xfc"
           (append +xl2-engine-provider-keys+
                   ;; keyed by the optional extensions the engine KNOWS
                   ;; (+OPTIONAL-EXTENSIONS+), not by *LOADED-EXTENSIONS*:
                   ;; a system loaded inside a binding of that special
                   ;; registers its row while its push is lost (m15i, 2026-10-23)
                   (remove-if-not (lambda (k) (assoc k xeval::+optional-extensions+))
                                  (provider-keys)))
           (provider-keys) :test #'equal)
    (check "xl2 the extension channel holds one :xfc row" 1
           (count :xfc (provider-keys xeval:*extension-function-providers*)))
    (check "xl2 the :xfc row is this system's resolver, applier and item-maker"
           (list (symbol-function 'xf::xfc-resolver) (symbol-function 'xf::xfc-applier)
                 (symbol-function 'xf::xfc-function-item))
           ;; no row is one red cell, not the end of the suite (rule 9)
           (and row (subseq row 1 4)) :test #'equal)
    (check "xl2 the :xfc row's functions are defined in the XForms package" t
           (every (lambda (s) (eq (symbol-package s) (find-package "CL-XML-VOCABULARIES-XFORMS")))
                  '(xf::xfc-resolver xf::xfc-applier xf::xfc-function-item))))
  ;; the door taken again: replaced by key, never accumulated; and a stale
  ;; declared row (a warm image from before 2026-10-25) is taken off
  (let ((n (length xeval:*extension-function-providers*)))
    (xeval:register-declared-function-provider
     :xfc #'xf::xfc-resolver #'xf::xfc-applier #'xf::xfc-function-item)
    (xf:register-xfc-functions)
    (xf:register-xfc-functions)
    (check "xl2 the door taken twice more: the extension channel does not grow" n
           (length xeval:*extension-function-providers*))
    (check "xl2 the door taken twice more: still one :xfc row" 1
           (count :xfc (provider-keys xeval:*extension-function-providers*)))
    (check "xl2 the door takes a stale declared :xfc row off" 0
           (count :xfc (provider-keys))))
  ;; a BUILT-IN call never asks the :xfc row — the cost the move removes
  ;; (the :xfc row's resolver counted on WHICHEVER channel holds it, so a
  ;; row put back on the declared channel is seen)
  (let ((asked 0) (saved '()))
    (unwind-protect
         (progn
           (dolist (rows (list xeval:*declared-function-providers* xeval:*extension-function-providers*))
             (let ((r (assoc :xfc rows)))
               (when r
                 (let ((orig (second r)))
                   (push (cons r orig) saved)
                   (setf (second r) (lambda (name arity) (incf asked) (funcall orig name arity)))))))
           (dolist (cell '(("count((1, 2, 3))" 3) ("string-length(concat('a', 'b'))" 2)
                           ("sum(for $i in 1 to 10 return string-length(string($i)))" 11)))
             (destructuring-bind (text expected) cell
               (setf asked 0)
               (check (format nil "xl2 a built-in call asks the :xfc row nothing: ~a" text)
                      (list expected 0)
                      (list (handler-case (xq:evaluate-xquery text)
                              (error (e) (list :error (princ-to-string e))))
                            asked)
                      :test #'equal))))
      (loop for (r . orig) in saved do (setf (second r) orig))))
  ;; per call: no allocation on the declared channel, for the names that are
  ;; not xfc's — every built-in call — and for xfc's own
  (dolist (cell '(("count" 1) ("fn:count" 1) ("Q{http://www.w3.org/2005/xpath-functions}count" 1)
                  ("concat" 3) ("xqueryx" 3)))
    (destructuring-bind (name arity) cell
      (check (format nil "xl2 the channel allocates nothing per call: ~a#~a" name arity) 0
             (resolver-bytes name arity 100000))))
  ;; the door's effect, through both hosts: present, then hidden
  (dolist (nested '(nil t))
    (let ((where (if nested " (nested)" "")))
      (check (format nil "xl2 XSLT~a sees xfc:xqueryx#1 with this system loaded" where) "true"
             (xf3-xslt-outcome "a/b" "<xsl:value-of select=\"function-available('xfc:xqueryx', 1)\"/>"
                               :nested nested)
             :test #'equal)
      (check (format nil "xl2 XSLT~a without the :xfc row sees no xfc:xqueryx" where) "false"
             (xf3-without-xfc
              (lambda () (xf3-xslt-outcome "a/b" "<xsl:value-of select=\"function-available('xfc:xqueryx', 1)\"/>"
                                           :nested nested)))
             :test #'equal)
      (dolist (ir '(nil t))
        (check (format nil "xl2 XQuery ~:[text~;IR~]~a calls xfc:xqueryx with this system loaded" ir where) "a|b"
               (xf3-xquery-outcome "a/b" "string-join(xfc:xqueryx($e)//xqx:nameTest, '|')"
                                   :nested nested :ir ir)
               :test #'equal)))))
