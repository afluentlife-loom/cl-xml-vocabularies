;;;; inference.lisp — rule tables over a declared vocabulary of heads.
;;;;
;;;; An inference pass is a table: for each kind of node (its HEAD) a
;;;; rule that computes the node's type from its parts. The kernel
;;;; does not walk anything — what a node's children are, and whether
;;;; a rule recurses, belongs to the instantiation. What the kernel
;;;; owns is the discipline around the table, the part that was
;;;; measured to matter (docs/static-typing-scope.md §5.4, §6):
;;;;
;;;;   - rules are keyed by head, with a DEFAULT PER CATEGORY, so a
;;;;     head added to the manifest inherits its category's rule and
;;;;     the table cannot merely LOOK complete;
;;;;   - TOTALITY over a declared manifest is checked, and a missing
;;;;     rule is an error, because in every instantiation so far the
;;;;     absent answer (NIL) was read by the checker as "unjudgeable"
;;;;     and passed;
;;;;   - a rule may DECLINE by returning +UNKNOWN+, which is counted
;;;;     separately from a missing rule: coverage reports both, and
;;;;     they mean different things (a defect vs honest ignorance).

(in-package #:cl-xml-vocabularies/typing-kernel)

(defstruct (rule-table (:constructor %make-rule-table))
  (heads '() :read-only t)        ; ((HEAD CATEGORY . more) ...) — the manifest
  (by-head (make-hash-table :test 'eq) :read-only t)
  (by-category (make-hash-table :test 'eq) :read-only t))

(defun make-rule-table (&key heads head-rules category-rules)
  "HEADS is the manifest: a list whose entries start (HEAD CATEGORY …).
   HEAD-RULES and CATEGORY-RULES are alists of (KEY . FUNCTION)."
  (let ((rt (%make-rule-table :heads heads)))
    (dolist (r head-rules) (setf (gethash (car r) (rule-table-by-head rt)) (cdr r)))
    (dolist (r category-rules) (setf (gethash (car r) (rule-table-by-category rt)) (cdr r)))
    rt))

(defun %category-of (rt head)
  (second (assoc head (rule-table-heads rt))))

(defun rule-for (rt head)
  "The rule for HEAD: its own, else its category's, else NIL."
  (or (gethash head (rule-table-by-head rt))
      (let ((cat (%category-of rt head)))
        (and cat (gethash cat (rule-table-by-category rt))))))

(defun rule-coverage (rt &key (probe (lambda (rule head) (funcall rule (list head)))))
  "(values TOTAL-P MISSING DECLINING). MISSING heads have no rule at
   all; DECLINING heads have a CATEGORY rule that answers +UNKNOWN+ on
   a bare probe node. PROBE builds the node a rule is asked about, and
   defaults to a node with no parts; a rule that errors on such a node
   is counted as neither — it has a rule, and the probe was not a real
   node."
  (let ((missing '()) (declining '()))
    (dolist (entry (rule-table-heads rt))
      (let* ((head (first entry))
             (rule (rule-for rt head)))
        (cond ((null rule) (push head missing))
              ((gethash head (rule-table-by-head rt)) nil)
              (t (let ((r (ignore-errors (funcall probe rule head))))
                   (when (unknown-p r) (push head declining)))))))
    (values (null missing) (nreverse missing) (nreverse declining))))

(defun assert-rule-table-total (rt what)
  "Signal, naming the missing heads, unless RT covers its manifest."
  (multiple-value-bind (total-p missing) (rule-coverage rt)
    (unless total-p
      (error "~A: no inference rule for head(s) ~{~A~^ ~}.~@
              The rule table must be TOTAL over its manifest: a head with~@
              no rule would infer nothing, and a checker that reads an~@
              absent type as unconstrained would silently pass. Declining~@
              is spelled +UNKNOWN+, explicitly."
             what missing))
    rt))
