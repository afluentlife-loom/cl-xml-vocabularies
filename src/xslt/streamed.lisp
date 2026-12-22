;;;; streamed.lisp — the streamed doors.
;;;;
;;;; XSLT 3.0 §19 certifies (src/xslt/streamability.lisp, XTSE3430) that
;;;; a template over a streamed node has AT MOST ONE consuming operand,
;;;; that every other operand is motionless, and that the result is
;;;; grounded. This file is what makes that certificate worth having:
;;;; when the context item is a STREAM-NODE whose subtree is still
;;;; unread (src/dom/stream-source.lisp) and an operand's sweep is
;;;; consuming, the operand is evaluated by PULLING the subtree once,
;;;; through one of three doors —
;;;;
;;;;   transmission  the selected nodes, one at a time, each still open,
;;;;                 to an instruction that processes them in order
;;;;                 (apply-templates, for-each, iterate, copy-of,
;;;;                 sequence into a tree);
;;;;   inspection    the selected nodes, each with its subtree skipped,
;;;;                 to an expression that reads names, attributes,
;;;;                 existence (count, exists, name(x) ...);
;;;;   absorption    the selected nodes' atomized values (string(.),
;;;;                 sum(x), . = 'a', xsl:value-of ...).
;;;;
;;;; Which door is the USAGE the consuming sub-expression has in its
;;;; parent — XSLT 3.0 §19.8.9's own table (stream-type.lisp's derived
;;;; rows), or the instruction's declared usage. Everything around the
;;;; one consuming kernel is motionless and runs on the tree evaluator
;;;; unchanged, with the kernel's values spliced in as a variable.
;;;;
;;;; A shape this file does not stream yet does not materialise the
;;;; DOCUMENT: it materialises that SUBTREE (a snapshot, §18.4's shape)
;;;; and evaluates there — correct from day one, bounded by the subtree,
;;;; and COUNTED per reason in *STREAM-DEGRADES*. The counter is the
;;;; ratchet; a stylesheet the corpus says streams must read zero there.

(in-package #:cl-xml-vocabularies/xslt)

;;; ------------------------------------------------------------------
;;; Counters — what streamed, what degraded, and why
;;; ------------------------------------------------------------------

(defvar *stream-degrades* (host:make-hash-table* :test 'equal :synchronized t)
  "Reason string -> count of consuming operands evaluated on a subtree
   snapshot instead of the stream.")

(defvar *stream-door-counts* (host:make-hash-table* :test 'equal :synchronized t)
  "Door keyword -> count of consuming operands that streamed.")

(defun note-stream-degrade (reason)
  (incf (gethash reason *stream-degrades* 0)))

(defun note-stream-door (door)
  (incf (gethash door *stream-door-counts* 0)))

(defun reset-stream-counters ()
  (clrhash *stream-degrades*)
  (clrhash *stream-door-counts*))

(defun stream-counters ()
  "(:doors ((door . n) ...) :degrades ((reason . n) ...)), both sorted by count."
  (flet ((alist (table)
           (sort (loop for k being the hash-keys of table using (hash-value v)
                       collect (cons k v))
                 #'> :key #'cdr)))
    (list :doors (alist *stream-door-counts*)
          :degrades (alist *stream-degrades*))))

(defun ir-label (ir)
  "A short name for an IR node in a counter key: the head, with
   COMPILE-XPATH's stamps peeled first — a reason that said
   `default-element-namespace' named the stamp, not the shape, 56 times
   over the corpus (2026-09-10)."
  (let ((ir (if (consp ir) (%stream-unwrap ir) ir)))
    (cond ((not (consp ir)) (format nil "~a" ir))
          ;; A call, in either spelling (xeval:call-ir-p, 2026-09-17).
          ((xeval:call-ir-p ir)
           (let ((name (xeval:call-name ir)))
             (if (stringp name)
                 name
                 (format nil "~a:~a" (second name) (third name)))))
          (t (format nil "~(~a~)" (car ir))))))

;;; ------------------------------------------------------------------
;;; Classification at the door: the typing kernel, asked at runtime
;;; ------------------------------------------------------------------

(defvar *stream-user-functions* nil
  "The running stylesheet's user-function table while the door classifies
   an expression (STREAM-CLASSIFY) — the same table the compile state
   held, so SA-RESOLVE-FUNCTION (streamability.lisp) reads a stylesheet
   function's category at runtime exactly as the analysis did. Unbound,
   the typing kernel cannot resolve `f:pct(…)' and declines the call to
   free-ranging: every template calling a stylesheet function over an
   open node snapshotted, 56 times over the corpus, under a label that
   named the compiler's stamp (2026-09-10, found in a downstream stylesheet).
   Bound for the whole transform since G25 (2026-10-25, CALL-WITH-
   TRANSFORM-SCOPE), so a simple map's operands are typed with it too.")

(defvar *stream-user-function-rule-hook* nil
  "XSLT 3.0 §19.8.5's rule for a call on a stylesheet function, as
   streamability.lisp defines it (SA-USER-FUNCTION-CALL) — set there at
   load, since that file follows this one; STREAM-CLASSIFY binds it as
   XEVAL::*STREAM-USER-FUNCTION-RULE* for the door's question.")

(defvar *stream-sweep-memo* (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "IR object -> a plist, the context node's kind -> (POSTURE . SWEEP)
   under a striding context of that kind (STREAM-CLASSIFY). A property of
   the IR and the kind; compiled once per stylesheet.")

(defun %stream-context-kinds (ctx)
  "The context item type STREAM-CLASSIFY asks the typing kernel under: the
   kind of CTX's context node, a streamed document or element, as a
   one-kind type; any node kind when the context is no stream node. XSLT
   3.0 §19.9 Examples of Streamability Analysis: `The item type of the
   operand . is the context item type, which is the type established by
   the xsl:source-document instruction, namely document-node(). Under
   these conditions root(.) is rewritten as .' — until 2026-10-22 the door
   asked under ANY kind, so a rooted path over the document node read
   climbing and its simple map free-ranging, the analysis having certified
   it (G8: 51 cases under `free-ranging simple-map', 14 under
   `free-ranging path')."
  (let ((node (transform-context-context-node ctx)))
    (if (nav:stream-node-p node)
        (list (nav:stn-kind node))
        xeval::+node-kinds+)))

(defun stream-classify (ir ctx)
  "(values POSTURE SWEEP) of IR with a streamed element or document as
   the context item (XSLT 3.0 §19.8.3, the expression's own
   classification), from the typing kernel that the static analysis also
   uses — so the door and the certificate cannot disagree about what
   consumes. The context item type is the context node's own kind
   (%STREAM-CONTEXT-KINDS, G8). Memoised per IR object and kind.
   COMPILE-XPATH's stamps are peeled first — the kernel has no rule for
   them (the static analysis strips them too) — and the in-scope
   namespaces they carry bind the static context the name tests resolve
   in."
  (if (not (consp ir))
      (values :grounded :motionless)
      (let* ((kinds (%stream-context-kinds ctx))
             (key (if (cdr kinds) :any (first kinds)))
             (cell (or (getf (gethash ir *stream-sweep-memo*) key)
                       (let ((c (%stream-classify-1 ir ctx kinds)))
                         (setf (gethash ir *stream-sweep-memo*)
                               (list* key c (gethash ir *stream-sweep-memo*)))
                         c))))
        (values (car cell) (cdr cell)))))

(defun %stream-classify-1 (ir ctx kinds)
  "STREAM-CLASSIFY's question, unmemoised: (POSTURE . SWEEP) of IR under a
   striding context of the node kinds KINDS."
  (multiple-value-bind (inner default-ns namespaces) (%stream-unwrap ir)
    (declare (ignore default-ns))
    (let ((nav:*static-namespace-bindings*
            (or namespaces
                (xeval::environment-namespace-bindings (xpath-env-from-context ctx))
                nav:*static-namespace-bindings*))
          (xeval::*stream-type-declines* nil)
          (xeval::*stream-extensions* t)
          ;; the stylesheet's own functions resolve
          ;; here as they did for the analysis
          (*stream-user-functions*
            (let ((ss (transform-context-stylesheet ctx)))
              (and ss (xslt-stylesheet-user-functions ss))))
          (xeval::*stream-user-function-rule*
            (or xeval::*stream-user-function-rule*
                *stream-user-function-rule-hook*)))
      (handler-case
          (xeval::with-stream-context (:striding kinds)
            (multiple-value-bind (posture sweep) (xeval::stream-type-of inner)
              (cons (or posture :roaming) (or sweep :free-ranging))))
        (error () (cons :roaming :free-ranging))))))

(defun stream-sweep (ir ctx)
  "The sweep of IR over a streamed context: :motionless, :consuming or
   :free-ranging (see STREAM-CLASSIFY)."
  (nth-value 1 (stream-classify ir ctx)))

(defun stream-posture (ir ctx)
  "The posture of IR over a streamed context (see STREAM-CLASSIFY)."
  (nth-value 0 (stream-classify ir ctx)))

(defun %stream-last-as-size (ir)
  "IR with every fn:last() written as a number — the size it reads, known
   — made once per IR (kept in *STREAM-SWEEP-MEMO* beside its sweeps), so
   its classification is memoised too: the IR STREAM-FOCUS-SWEEP asks the
   typing kernel about (internal record of 2026-12-02 H9)."
  (let ((cached (getf (gethash ir *stream-sweep-memo*) :last-as-size :none)))
    (if (not (eq cached :none))
        cached
        (labels ((walk (x)
                   (cond ((not (consp x)) x)
                         ((xeval::%call-named-p x "last") '(:number 1))
                         (t (cons (walk (car x)) (walk (cdr x)))))))
          (let ((rewritten (walk ir)))
            (setf (gethash ir *stream-sweep-memo*)
                  (list* :last-as-size rewritten (gethash ir *stream-sweep-memo*)))
            rewritten)))))

(defun %stream-accumulator-calls-as-names (ir)
  "IR with every fn:accumulator-after call written as its argument, the
   accumulator's name — what is left to read once the drain has stepped
   the accumulators over the context node (internal record of 2026-12-03 H12). A list's
   elements are rewritten, a dotted tail kept as it is."
  (cond ((not (consp ir)) ir)
        ((and (xeval:call-ir-p ir) (%stream-call-named-p ir "accumulator-after"))
         (cons :sequence (mapcar #'%stream-accumulator-calls-as-names (xeval:call-args ir))))
        (t (let* ((elements '())
                  (tail (do ((rest ir (cdr rest)))
                            ((not (consp rest)) rest)
                          (push (%stream-accumulator-calls-as-names (car rest)) elements))))
             (let ((out (nreverse elements)))
               (setf (cdr (last out)) tail)
               out)))))

(defun stream-focus-sweep (ir ctx)
  "The sweep EVAL-XPATH-IN-CONTEXT takes its door by: STREAM-SWEEP's,
   except that a free-ranging IR whose fn:last() calls, read as the size
   they return, leave it motionless is motionless when CTX's context size
   is known (not the -1 a streamed delivery carries). F&O 3.1 §16.1.2
   fn:last `Returns the context size from the dynamic context' — a value
   the focus holds, which XSLT 3.0 §19.8.9.14 Streamability of the last
   Function makes free-ranging only because a striding selection's size
   is unknown until its end; an instruction iterating a list it holds (an
   xsl:for-each over ancestor-or-self::node(), climbing) knows it. Until
   internal record of 2026-12-02 H9 `position() != last()' there took the whole-document
   snapshot as `free-ranging /=' (streamable-137 -138 -139). And a
   free-ranging IR that consumes only through fn:accumulator-after calls
   (each written as its name, %STREAM-ACCUMULATOR-CALLS-AS-NAMES, it is
   motionless) is consuming: the door's drain answers it, one pass —
   XSLT 3.0 §19.8.9.1 makes a call after a consuming sibling motionless,
   which the typing kernel does not see (internal record of 2026-12-03 H12:
   accumulator-008s's `accumulator-after('sum') div
   accumulator-after('count')', `free-ranging accumulator-after')."
  (let ((sweep (stream-sweep ir ctx)))
    (cond ((and (eq sweep :free-ranging)
                (>= (transform-context-size ctx) 0)
                (%stream-ir-calls-p ir "last")
                (eq (stream-sweep (%stream-last-as-size ir) ctx) :motionless))
           :motionless)
          ;; consuming through fn:accumulator-after alone: one drain
          ;; (internal record of 2026-12-03 H12)
          ((and (eq sweep :free-ranging)
                (%stream-accumulator-after-p ir)
                (eq (stream-sweep (%stream-accumulator-calls-as-names ir) ctx) :motionless))
           :consuming)
          (t sweep))))

(defun streamed-context-p (ctx)
  "Is CTX's context item a stream-node whose subtree is still unread?"
  (and *stream-execution*
       (nav:stream-node-open-p (transform-context-context-node ctx))))

(defun streamed-open-node-p (node)
  "Is NODE a stream-node whose subtree is still unread, with streamed
   execution on? The one test the built-in rules make before taking
   their door."
  (and *stream-execution* (nav:stream-node-open-p node)))

(defun %stream-precomputed-p (ir)
  "Did a fan-out already compute IR's value (*STREAM-PRECOMPUTED*)? Then
   no door is taken for it: EVAL-XPATH-IN-CONTEXT answers from the table."
  (and *stream-precomputed*
       (nth-value 1 (gethash ir *stream-precomputed*))))

(defun consuming-select-p (select-ir ctx)
  "A streamed, open context and a SELECT that consumes it: the door's
   precondition, shared by every instruction that iterates a selection."
  (and (streamed-context-p ctx)
       (consp select-ir)
       (not (%stream-precomputed-p select-ir))
       (eq (stream-sweep select-ir ctx) :consuming)))

(defun streamed-nodes-select-p (select-ir ctx)
  "A streamed, open context and a SELECT whose VALUE is streamed nodes —
   consuming, or motionless but striding (`.', `@a', `self::x'): an
   instruction that COPIES its selection (xsl:copy-of, xsl:sequence into
   a tree) must take the door for these too, since the copy reads the
   node's subtree, where one that merely refocuses on the node
   (apply-templates, for-each) may not."
  (and (streamed-context-p ctx)
       (consp select-ir)
       (or (eq (stream-sweep select-ir ctx) :consuming)
           (member (stream-posture select-ir ctx) '(:striding :crawling)))))

;;; ------------------------------------------------------------------
;;; The kernel: the one consuming sub-expression, and its usage
;;; ------------------------------------------------------------------

(defparameter +stream-focus-absorbers+ '("string" "data" "normalize-space" "string-length" "number")
  "Zero-argument calls that read the context item by absorption
   (F&O: string() is string(.)). Written with the explicit argument so
   the kernel has a place to stand: f(.) for string, data and number,
   f(string(.)) for string-length and normalize-space
   (+STREAM-FOCUS-STRING-READERS+).")

(defparameter +stream-focus-string-readers+ '("normalize-space" "string-length")
  "The +STREAM-FOCUS-ABSORBERS+ whose zero-argument form reads the context
   item's STRING VALUE, not its typed value: F&O 3.1 §5.4.4 fn:string-length,
   `Calling the zero-argument version of the function is equivalent to
   calling fn:string-length(fn:string(.)).'; F&O 3.1 §5.4.5 fn:normalize-space,
   `If no argument is supplied, then $arg defaults to the string value
   (calculated using fn:string) of the context item (.).' Written f(.) until
   internal record of 2026-12-05, the one-argument form, which atomizes: a streamed
   `* ! string-length()' raised XPTY0004 at an xs:integer element, as F&O
   3.1 §5.4.4's own note says string-length(.) does.")

(defun %stream-opaque-ir-p (ir)
  "Is IR something %STREAM-NORMALIZE-FOCUS-CALLS must not look inside: an
   atom, or a sequence type or kind test, which holds names and no
   expression — `element(t)' is (:kind-test :element (\"t\")), and its
   (\"t\") reads as a legacy call. Found 2026-10-21 (G7): the normalizer
   wrote it (:call \"t\"), so `a/t instance of element(t)*' answered false
   once its rewritten IR was evaluated rather than the original over a
   snapshot."
  (or (not (consp ir))
      (member (car ir) '(:seq-type :kind-test))))

(defun %stream-merged-filter (ir)
  "IR, a filter (:filter BASE P…) whose BASE — parentheses peeled — is
   itself a filter (:filter B Q…), as the one filter (:filter B Q… P…);
   any other IR as it is. XPath 3.1 §3.2.1 Filter Expressions:
   `PostfixExpr ::= PrimaryExpr (Predicate | ArgumentList | Lookup)*' —
   each predicate filters `the items returned by the base expression …
   applying the predicate to each item in turn', so (E[q])[p] is E[q][p],
   predicates the walk decides one after another (G12, P3). A lookup among
   either's postfixes is left alone: it is no predicate. fn:head, fn:tail
   and fn:subsequence written as their filters made `head(P)[p]' one
   (internal record of 2026-12-02: until then `a filter of a filter', the whole-document
   snapshot)."
  (let ((base (and (consp ir) (eq (car ir) :filter) (second ir))))
    (loop while (and (consp base) (eq (car base) :paren) (= (length base) 2))
          do (setf base (second base)))
    (flet ((lookup-free-p (postfixes)
             (notany (lambda (p) (and (consp p) (eq (car p) :lookup-op))) postfixes)))
      (if (and (consp base) (eq (car base) :filter) (cddr base)
               (lookup-free-p (cddr base)) (lookup-free-p (cddr ir)))
          (%stream-merged-filter (list* :filter (second base) (append (cddr base) (cddr ir))))
          ir))))

(defun %stream-binding-map (ir)
  "The simple map IR equals when IR is `for $x in S return R', `some $x
   in S satisfies C' or `every $x in S satisfies C' with one binding, S
   GROUNDED over a streamed node (%STREAM-MAP-OPERAND-TYPE) and R or C
   reading nothing of the focus (%STREAM-OUTER-FOCUS-FREE-P) — else NIL. XPath 3.1 §3.9 For Expressions evaluates R once
   per item of S with $x bound to it and concatenates the results in
   order, as XPath 3.1 §3.15 Simple map operator (!) does `S ! (let $x :=
   . return R)', where R, reading no focus, cannot tell the two apart;
   XPath 3.1 §3.13 Quantified Expressions: `some' is true when C is for
   some item, `every' when it is for each — exists((S ! (let $x := .
   return boolean(C)))[.]) and empty((…)[not(.)]). XSLT 3.0 §19.8.8.1 and
   §19.8.8.2 type S under usage navigation and R or C as higher-order
   operands, so S must be grounded and R or C motionless: the cases this
   rewrite takes (internal record of 2026-12-02 H6: until then FIND-STREAM-KERNEL could not see
   into a binding, `no single consuming kernel under for …', the
   whole-document snapshot)."
  (when (and (consp ir) (member (car ir) '(:for :some :every))
             (= (length ir) 3) (consp (second ir)) (null (cdr (second ir))))
    (destructuring-bind (head (binding) body) ir
      (when (and (consp binding) (eq (car binding) :binding) (= (length binding) 3)
                 (consp (third binding))
                 (eq (%stream-map-operand-type (third binding)) :grounded)
                 (%stream-outer-focus-free-p body))
        (let* ((var (second binding))
               (map (list :simple-map (third binding)
                          (list :let (list (list :binding var '(:context-item)))
                                (if (eq head :for) body (xeval:make-call-ir "boolean" body))))))
          (ecase head
            (:for map)
            (:some (xeval:make-call-ir "exists" (list :filter map '(:context-item))))
            (:every (xeval:make-call-ir "empty"
                                        (list :filter map (xeval:make-call-ir "not" '(:context-item)))))))))))

(defvar *stream-normalize-stamps* '()
  "The static-context stamps %STREAM-NORMALIZE-FOCUS-CALLS has crossed on
   its way down to the form it is normalizing, innermost first, each
   (HEAD VALUE): an argument moved into an inlined function body is wrapped
   in them again, so its names resolve as they did at the call
   (%STREAM-INLINED-CALL, internal record of 2026-12-02 H7).")

(defparameter +stream-stamp-heads+
  '(:default-element-namespace :in-scope-namespaces :xpath-1.0-compat :default-collation
    :static-base-uri :xpath-language-version)
  "COMPILE-XPATH's stamps: a sub-form of an instruction with one of these
   heads IS an XPath operand, whole — the fan-out finds a branch's
   operands by them without knowing every instruction's shape.")

(defun %stream-at-outer-focus (ir replace)
  "IR with each sub-form X for which (REPLACE X) answers non-NIL replaced
   by that answer, wherever X's focus is IR's own: not inside a path's
   later steps, a map's right-hand operands, a filter's predicates, an
   axis step or an inline function, whose focus is another (internal record of 2026-12-02 H8,
   H11). Data that is no expression — a namespace alist, a name — is left
   as it is, and a stamp keeps its value."
  (labels ((walk (x)
             (cond ((%stream-opaque-ir-p x) x)
                   ((funcall replace x))
                   ((xeval:call-ir-p x)
                    (apply #'xeval:make-call-ir (xeval:call-name x) (mapcar #'walk (xeval:call-args x))))
                   ((not (keywordp (car x))) x)
                   ((eq (car x) :xpath-1.0-compat) (list (first x) (walk (second x))))
                   ((member (car x) +stream-stamp-heads+)
                    (list (first x) (second x) (walk (third x))))
                   ((or (eq (car x) :inline-fn) (member (car x) xeval::+axis-heads+)) x)
                   ((member (car x) '(:path :simple-map :filter))
                    (list* (car x) (walk (second x)) (cddr x)))
                   (t (cons (car x)
                            (loop for tail = (cdr x) then (cdr tail)
                                  while (consp tail)
                                  collect (walk (car tail)) into elements
                                  finally (return (if tail (nconc elements tail) elements))))))))
    (walk ir)))

(defun %stream-self-copies (ir)
  "IR with each fn:copy-of(.) and fn:snapshot(.) — or their zero-argument
   forms, which read `.' — written over self::node() wherever its focus is
   IR's own, the door's open streamed node: XPath 3.1 §3.3.2.1 Axes, `the
   self axis contains just the context node itself', so with a node as the
   context item the two are one value, and the walk takes a self step at
   its context where it cannot stand on `.' (internal record of 2026-12-02 H6) — fn:copy-of
   over a walked kernel (G13). Not inside a path's later steps, a map's
   right-hand operands, a filter's predicates or an inline function, whose
   focus may be an atomic value: there self::node() raises XPTY0020 where
   `.' does not (%STREAM-AT-OUTER-FOCUS; internal record of 2026-12-02 H8)."
  (%stream-at-outer-focus
   ir (lambda (x)
        (and (%stream-fn-copy-kind x)
             (let ((args (xeval:call-args x)))
               (or (null args)
                   (and (null (cdr args))
                        (equal (%stream-unwrap (first args)) '(:context-item)))))
             (xeval:make-call-ir (xeval:call-name x) '(:self :node))))))

(defun %stream-current-as-dot (ir ctx)
  "IR with each fn:current() at its outer focus written `.' when the
   current item IS CTX's context node — else IR. XSLT 3.0 §20.4.1
   fn:current: `For an outermost expression … the current item is always
   the same as the context item. Thus, <xsl:value-of select=\"current()\"/>
   means the same as <xsl:value-of select=\".\"/>'; the outer focus is
   where the expression's own focus is read (%STREAM-AT-OUTER-FOCUS).
   Asked of the runtime each time, never cached: an instruction's select
   meets it, the current item its context item (sf-current-003 -004,
   `shape current'; internal record of 2026-12-02 H11)."
  (if (and (%stream-ir-mentions-p ir (lambda (x) (xeval::%call-named-p x "current")))
           (eq (cl-xml-vocabularies/fn:xpath-runtime-xslt-current-node cl-xml-vocabularies/fn:*xpath-runtime*)
               (transform-context-context-node ctx)))
      (%stream-at-outer-focus ir (lambda (x) (and (xeval::%call-named-p x "current") '(:context-item))))
      ir))

(defun %stream-normalize-focus-calls (ir)
  "IR rewritten so its consuming kernel is a sub-expression the walk can
   stand on: each bare `string()'-family call given its `.' argument
   (F&O: string() is string(.)); fn:head, fn:tail and fn:subsequence
   with literal bounds written as the positional FILTER they are
   (F&O 3.1 §14.1: head($s) is $s[1], tail($s) is subsequence($s, 2),
   subsequence($s, a, n) is $s[position() >= a and position() < a + n]),
   which the walk evaluates by counting deliveries."
  ;; Calls are read through xeval:call-ir-p / call-name / call-args
  ;; and built with make-call-ir (2026-09-17): the (:call NAME . ARGS)
  ;; head and the legacy spelling are both accepted, one is produced.
  (let* ((call-p (xeval:call-ir-p ir))
         (name (and call-p (xeval:call-name ir)))
         (args (and call-p (xeval:call-args ir))))
    (cond ((%stream-opaque-ir-p ir) ir)
          ;; a stamp crossed, a stylesheet function inlined, a square
          ;; lookup, a binding as a map, `.' in a set operator
          ;; (%STREAM-NORMALIZED-REWRITE)
          ((%stream-normalized-rewrite ir call-p))
          ((and call-p (stringp name) (null args)
                (or (member name +stream-focus-absorbers+ :test #'string=)
                    ;; fn:copy-of() and fn:snapshot() read the context item too
                    ;; (F&O / XSLT 3.0 §18.4); their usage is :copy
                    (member name '("copy-of" "snapshot") :test #'string=)))
           (xeval:make-call-ir name (if (member name +stream-focus-string-readers+ :test #'string=)
                                        (xeval:make-call-ir "string" '(:context-item))
                                        '(:context-item))))
          ;; fn:head, fn:tail, fn:subsequence with literal bounds
          ((and call-p (%stream-position-filter-call name args)))
          (call-p
           (apply #'xeval:make-call-ir name
                  (mapcar #'%stream-normalize-focus-calls args)))
          ;; a conditional's branches are kernels themselves (G17, G19):
          ;; fn:data over one is the map it equals (D1)
          ((and (eq (car ir) :if) (= (length ir) 4))
           (list :if (%stream-normalize-focus-calls (second ir))
                 (%stream-normalize-kernel-operand (third ir))
                 (%stream-normalize-kernel-operand (fourth ir))))
          ;; Anything else: normalise the ELEMENTS, never a tail as if
          ;; it were a node — a name test's tail `("bullet")` is a
          ;; string-headed proper list and read as a legacy call,
          ;; which came back as (:child :call "bullet") and refused
          ;; every streamed kernel it touched (gate 11, 2026-09-17).
          ;; A path ending in an atomic step is then the map it equals
          ;; (%STREAM-PATH-AS-MAP, G4); a filter of a filter the one
          ;; filter it is (%STREAM-MERGED-FILTER, internal record of 2026-12-02).
          ;; An inlined body's path from `.' is spliced into the path that
          ;; holds it (%STREAM-SPLICED-DOT-PATHS, internal record of 2026-12-02 H15).
          (t (%stream-merged-filter
              (%stream-path-as-map
               (%stream-spliced-dot-paths
                (cons (%stream-normalize-focus-calls (car ir))
                      (loop with tail = (cdr ir)
                            while (consp tail)
                            collect (%stream-normalize-focus-calls (car tail)) into elements
                            do (setf tail (cdr tail))
                            finally (return (if tail (nconc elements tail) elements)))))))))))

(defun %stream-normalized-rewrite (ir call-p)
  "IR normalized by a rewrite that replaces the form whole — or NIL:
     a namespace stamp  crossed, its namespaces bound — a stylesheet
                        function's prefix resolves through them, and an
                        argument inlined into a body is wrapped in them
                        again (%STREAM-INLINED-CALL, internal record of 2026-12-02 H7);
     a call (CALL-P)    on a stylesheet function of one expression: its
                        body, the arguments substituted (internal record of 2026-12-02 H7);
     `[M1, …, Mn]?*'    the comma it equals (A1);
     for, some, every   over a grounded binding, the simple map it is
                        (internal record of 2026-12-02 H6);
     let                over a constant binding, its return expression
                        with the binding written in (internal record of 2026-12-02 H10);
     S ! copy-of(.)     fn:copy-of(S), and so for fn:snapshot (internal record of 2026-12-02
                        H14);
     a set operator     with `.' beside a branch the walk takes, `.' as
                        self::node() (%STREAM-SELF-SET, internal record of 2026-12-02 H6)."
  (cond ((member (car ir) '(:in-scope-namespaces :default-element-namespace))
         (let ((*stream-normalize-stamps* (cons (list (car ir) (second ir)) *stream-normalize-stamps*))
               (nav:*static-namespace-bindings* (if (eq (car ir) :in-scope-namespaces)
                                                    (second ir)
                                                    nav:*static-namespace-bindings*)))
           (list (car ir) (second ir) (%stream-normalize-focus-calls (third ir)))))
        ((and call-p (%stream-inlined-call ir)))
        ;; a conversion (internal record of 2026-12-03 H5): its operand, not its type
        ((eq (car ir) :xslt-convert)
         (list* :xslt-convert (%stream-normalize-focus-calls (second ir)) (cddr ir)))
        ((%stream-square-lookup-sequence ir)
         (%stream-normalize-focus-calls (%stream-square-lookup-sequence ir)))
        ((%stream-binding-map ir)
         (%stream-normalize-focus-calls (%stream-binding-map ir)))
        ((%stream-constant-let ir)
         (%stream-normalize-focus-calls (%stream-constant-let ir)))
        ((%stream-copy-map ir)
         (%stream-normalize-focus-calls (%stream-copy-map ir)))
        ((%stream-self-set ir))))

(defun %stream-self-set (ir)
  "IR, an intersect, except or union of `.' and an operand the walk takes
   as a branch of one walker (%STREAM-SET-BRANCH-STEPS), with `.' written
   `self::node()' — or NIL. The walk's context is a node, and XPath 3.1
   §3.3.2.1 Axes gives the self axis `the context node itself', the node
   `.' is; as a branch it is matched at the context like any other, so
   the set operator is two branches of one walker (G20), each node
   decided once by which branches select it (XPath 3.1 §3.4.2 Combining
   Node Sequences). Until internal record of 2026-12-02 H6 `(. | *) ! local-name()' was `usage
   navigation of a kernel under union', a snapshot of the context's
   subtree."
  (when (and (consp ir) (member (car ir) '(:intersect :except :union)) (= (length ir) 3))
    (flet ((dot-p (x) (equal (%stream-unwrap x) '(:context-item))))
      (let ((a (second ir)) (b (third ir)))
        (cond ((and (dot-p a) (not (dot-p b))
                    (%stream-set-branch-steps (%stream-normalize-focus-calls b)))
               (list (car ir) '(:self :node) (%stream-normalize-focus-calls b)))
              ((and (dot-p b) (not (dot-p a))
                    (%stream-set-branch-steps (%stream-normalize-focus-calls a)))
               (list (car ir) (%stream-normalize-focus-calls a) '(:self :node))))))))

(defparameter +stream-constant-functions+
  '("current-dateTime" "current-date" "current-time" "implicit-timezone"
    "string" "concat" "number" "string-join" "upper-case" "lower-case")
  "fn: functions a constant let binding may call (%STREAM-CONSTANT-P): each
   deterministic and focus-independent when given its arguments (F&O 3.1
   §15.3 fn:current-dateTime: `This function is ·deterministic·,
   ·context-dependent·, and ·focus-independent·'), building no node.")

(defun %stream-constant-p (x)
  "Is X an expression whose value is the same wherever it is evaluated in
   one execution and which builds no node: a literal, a variable reference,
   an arithmetic, comparison or concatenation of such, or a call on one of
   +STREAM-CONSTANT-FUNCTIONS+ with such arguments (internal record of 2026-12-02 H10)?"
  (and (consp x)
       (cond ((member (car x) '(:literal :number :variable)) t)
             ((xeval:call-ir-p x)
              (and (stringp (xeval:call-name x))
                   (member (xeval:call-name x) +stream-constant-functions+ :test #'string=)
                   ;; string() and number() alone read the focus
                   (or (xeval:call-args x)
                       (eql 0 (search "current-" (xeval:call-name x)))
                       (equal (xeval:call-name x) "implicit-timezone"))
                   (every #'%stream-constant-p (xeval:call-args x))))
             ((%stream-atomic-operator-p x) (every #'%stream-constant-p (cdr x)))
             (t nil))))

(defun %stream-constant-let (ir)
  "IR, `let $v := G return E' with G constant (%STREAM-CONSTANT-P) and E
   binding no variable, as E with every $v replaced by G — or NIL. XPath
   3.1 §3.10 Let Expressions binds $v to G's value and evaluates E; G's
   value is the same wherever it is evaluated (its functions deterministic
   and focus-independent, no node built, so no identity to tell apart), so
   E reading G where it read $v is the same value — and the walk takes E,
   where it cannot stand on the let (si-for-each-013: `let $y :=
   current-dateTime() return *[…]', `shape let'; internal record of 2026-12-02 H10). E binds
   nothing, so no variable of G is captured and $v is shadowed nowhere."
  (when (and (consp ir) (eq (car ir) :let) (= (length ir) 3)
             (consp (second ir)) (null (cdr (second ir))))
    (destructuring-bind (b) (second ir)
      (when (and (consp b) (eq (car b) :binding) (= (length b) 3)
                 (%stream-constant-p (third b))
                 (not (%stream-ir-mentions-p
                       (third ir) (lambda (x) (and (consp x) (member (car x) '(:for :let :some :every :inline-fn)))))))
        (let ((var (second b)) (g (third b)))
          (labels ((sub (x)
                     (cond ((equal x (list :variable var)) g)
                           ((consp x) (cons (sub (car x)) (sub (cdr x))))
                           (t x))))
            (sub (third ir))))))))

(defun %stream-copy-map (ir)
  "fn:copy-of(S) for IR, `S ! copy-of(.)' or `S ! copy-of()', and
   fn:snapshot(S) for the same over fn:snapshot — or NIL. XSLT 3.0 §18.3
   fn:copy-of: `copy-of($input) is equivalent to $input !
   internal:copy-item(.)', and XSLT 3.0 §18.4 fn:snapshot: `snapshot($input)
   is equivalent to $input ! internal:snapshot-item(.)' — read backwards,
   the map is the call, which the walk takes over a kernel (G13, S1) where
   it found two consuming operands under the map (si-group-064:
   `current-group()!copy-of()'; internal record of 2026-12-02 H14)."
  (when (and (consp ir) (eq (car ir) :simple-map) (= (length ir) 3))
    (let* ((rhs (%stream-unwrap (third ir)))
           (args (and (%stream-fn-copy-kind rhs) (xeval:call-args rhs))))
      (when (and (%stream-fn-copy-kind rhs)
                 (or (null args)
                     (and (null (cdr args)) (equal (%stream-unwrap (first args)) '(:context-item)))))
        (xeval:make-call-ir (xeval:call-name rhs) (second ir))))))

(defvar *stream-inlining* '()
  "The stylesheet functions whose bodies %STREAM-INLINED-CALL is inlining,
   innermost first: a call on one of them again is left a call, so a
   recursive function is never unfolded (internal record of 2026-12-02 H7).")

(defun %stream-bare-steps (ir)
  "The steps of IR, a bare path or axis step (no stamp), or NIL."
  (cond ((not (consp ir)) nil)
        ((eq (car ir) :path) (cdr ir))
        ((member (car ir) xeval::+axis-heads+) (list ir))))

(defun %stream-downward-steps-p (ir)
  "Is IR a bare path or axis step whose every step goes down from its
   context — child, descendant, descendant-or-self, self, attribute —
   none relative to the root?"
  (let ((steps (%stream-bare-steps ir)))
    (and steps
         (every (lambda (s)
                  (and (consp s) (member (car s) '(:child :descendant :descendant-or-self :self :attribute))))
                steps))))

(defun %stream-inline-collapse (x node-var node-arg dot-p)
  "Does X, met at an inlined body's outer focus, collapse when NODE-VAR is
   replaced by NODE-ARG? With `.' (DOT-P): `$p ! E' is E — E's focus the
   context item, its position 1 and size 1, which E reads not (XPath 3.1
   §3.15 Simple map operator). With a bare path: `$p/E' is one path —
   XPath 3.1 §3.3.1.1 Path operator, `(a/b)/c' is `a/b/c' — and so is
   `$p ! E' for E downward steps over items none inside another
   (%STREAM-STRIDING-KERNEL-P): the map's concatenation of each item's
   descendants is the path's document order, no node twice (internal record of 2026-12-02 H7)."
  (and (member (car x) '(:path :simple-map))
       (equal (%stream-unwrap (second x)) (list :variable node-var))
       (if dot-p
           (and (eq (car x) :simple-map) (= (length x) 3)
                (not (%stream-ir-calls-p (third x) "position"))
                (not (%stream-ir-calls-p (third x) "last")))
           (and (%stream-bare-steps node-arg)
                (or (eq (car x) :path)
                    (and (= (length x) 3)
                         (%stream-striding-kernel-p node-arg)
                         (%stream-downward-steps-p (third x))))))))

(defun %stream-inline-body (body node-var node-arg dot-p others)
  "BODY, an inlined function's select, with its parameters replaced: the
   streaming parameter NODE-VAR by NODE-ARG wherever BODY's own focus
   would be read (its outer focus — a path's first step, a map's or a
   filter's base, a call's argument) and nowhere else, once at most unless
   DOT-P (NODE-ARG is `.'); each of OTHERS, (VAR . LITERAL), by its
   literal. NIL when BODY binds a variable (for, let, a quantifier, an
   inline function), names a function item, or reads any variable that is
   not a parameter: then it is not E with its parameters substituted
   (internal record of 2026-12-02 H7)."
  (let ((uses 0))
    (labels ((no () (return-from %stream-inline-body nil))
             (sub-tail (tail outer)
               (cond ((consp tail) (cons (sub (car tail) outer) (sub-tail (cdr tail) outer)))
                     (t tail)))
             (sub (x outer)
               (cond ((%stream-opaque-ir-p x) x)
                     ((member (car x) '(:for :let :some :every :inline-fn :named-fn-ref :dynamic-call))
                      (no))
                     ((eq (car x) :xpath-1.0-compat) (list (first x) (sub (second x) outer)))
                     ((member (car x) +stream-stamp-heads+)
                      (list (first x) (second x) (sub (third x) outer)))
                     ((eq (car x) :variable)
                      (let ((o (assoc (second x) others)))
                        (cond (o (cdr o))
                              ((and outer (eq (second x) node-var)) (incf uses) node-arg)
                              (t (no)))))
                     ;; `$p ! E' with `.' for $p, and `$p/E' or `$p ! E' with
                     ;; a path for $p (%STREAM-INLINE-COLLAPSE)
                     ((and outer (%stream-inline-collapse x node-var node-arg dot-p))
                      (incf uses)
                      (if dot-p
                          (sub (third x) t)
                          (cons :path (append (%stream-bare-steps node-arg)
                                              (if (eq (car x) :path)
                                                  (mapcar (lambda (y) (sub y nil)) (cddr x))
                                                  (%stream-bare-steps (third x)))))))
                     ;; a path's later steps, a map's right-hand operands,
                     ;; a filter's predicates have a focus of their own
                     ((member (car x) '(:path :simple-map :filter))
                      (list* (car x) (sub (second x) outer)
                             (mapcar (lambda (y) (sub y nil)) (cddr x))))
                     ((member (car x) xeval::+axis-heads+)
                      (list* (car x) (second x) (mapcar (lambda (y) (sub y nil)) (cddr x))))
                     ((xeval:call-ir-p x)
                      (apply #'xeval:make-call-ir (xeval:call-name x)
                             (mapcar (lambda (y) (sub y outer)) (xeval:call-args x))))
                     (t (cons (if (consp (car x)) (sub (car x) outer) (car x))
                              (sub-tail (cdr x) outer))))))
      (let ((r (sub body t)))
        (and (or dot-p (<= uses 1)) r)))))

(defun %stream-leading-stamps (ir)
  "The namespace stamps IR is wrapped in, outermost first, each (HEAD
   VALUE) — as *STREAM-NORMALIZE-STAMPS* lists them, reversed."
  (loop while (and (consp ir) (member (car ir) '(:in-scope-namespaces :default-element-namespace)))
        collect (list (car ir) (second ir))
        do (setf ir (third ir))))

(defun %stream-name-test-path-kind (ir)
  ":ELEMENT or :ATTRIBUTE when IR is a path or an axis step whose last step
   is an axis step with a NAME test (a name or a wildcard, not a kind
   test), its predicates whatever they are — else NIL. XPath 3.1 §3.3.2.2
   Node Tests: `If the axis is the attribute axis, the principal node kind
   is attribute … Otherwise, the principal node kind is element' (the
   namespace axis's, namespace, is left out), and a name test selects
   nodes of that kind only; a predicate keeps or drops them (internal record of 2026-12-02
   H15)."
  (let ((step (cond ((not (consp ir)) nil)
                    ((eq (car ir) :path) (car (last ir)))
                    (t ir))))
    (when (and (consp step) (member (car step) xeval::+axis-heads+)
               (not (eq (car step) :namespace)))
      (let ((test (second step)))
        (when (or (stringp test) (eq test '*)
                  (and (consp test) (not (eq (car test) :kind-test))))
          (if (eq (car step) :attribute) :attribute :element))))))

(defun %stream-inline-static-type (ir)
  "IR's static type (XEVAL::STATIC-TYPE-OF, fn the default function
   namespace, as XSLT has it), a simple map's being its last operand's
   item type at any cardinality — XPath 3.1 §3.15 Simple map operator
   concatenates one evaluation per item — or :UNKNOWN (internal record of 2026-12-02 H7). A
   path ending in a name test is element()* or attribute()*
   (%STREAM-NAME-TEST-PATH-KIND, internal record of 2026-12-02 H15)."
  (let ((ir (%stream-unwrap ir)))
    ;; a conversion's value is of its declared type (internal record of 2026-12-03 H5)
    (when (and (consp ir) (eq (car ir) :xslt-convert))
      (return-from %stream-inline-static-type (third ir)))
    (when (%stream-name-test-path-kind ir)
      (return-from %stream-inline-static-type
        (xeval::fn-seq-type-ir (if (eq (%stream-name-test-path-kind ir) :attribute)
                                   "attribute()*"
                                   "element()*"))))
    (if (and (consp ir) (eq (car ir) :simple-map))
        (let ((last (%stream-inline-static-type (third ir))))
          (if (and (consp last) (not (xeval::st-unknown-p last)) (not (xeval::st-empty-p last)))
              (xeval::st-with-occ last :*)
              :unknown))
        (let ((xeval::*static-default-function-prefix* "fn"))
          (xeval::static-type-of ir)))))

(defun %stream-type-accepts-p (supplied declared)
  "Does DECLARED — a SequenceType string, or NIL for an absent as (item()*)
   — admit every value of SUPPLIED, a static type, unconverted? A type this
   cannot judge (:UNKNOWN) is not admitted (internal record of 2026-12-02 H7)."
  (or (null declared)
      (and (consp supplied) (not (xeval::st-unknown-p supplied))
           (xeval::sequence-type-subtype-p supplied (xeval::fn-seq-type-ir declared))
           t)))

(defun %stream-node-type-p (declared)
  "Is DECLARED, a SequenceType string, a type of nodes — its every value a
   node()* — but not empty-sequence()? The function conversion rules
   neither atomize nor promote for it (XPath 3.1 §3.1.5.2: atomization
   applies `If the expected type is a sequence of an atomic type'), so a
   value converted to it is the value itself when it matches, a type error
   when not (internal record of 2026-12-03 H5)."
  (and declared
       (let ((st (xeval::fn-seq-type-ir declared)))
         (and (xeval::sequence-type-subtype-p st (xeval::fn-seq-type-ir "node()*"))
              (not (xeval::sequence-type-subtype-p st (xeval::fn-seq-type-ir "empty-sequence()")))))))

(defun %stream-inlinable-function (ir)
  "The stylesheet function IR, a call, names when its body is ONE
   xsl:sequence select=E and it is the running package's, concrete and not
   being inlined already — else NIL (%STREAM-INLINED-CALL, internal record of 2026-12-02 H7)."
  (let* ((head (xeval:call-name ir))
         (fn (and (xeval::%qfunc-head-p head)
                  (sa-resolve-function head (length (xeval:call-args ir)))))
         (body (and fn (xslt-function-body fn))))
    (and fn (not (member fn *stream-inlining*))
         (member (xslt-function-home fn) '(nil :using-package-root))
         (not (equal (xslt-function-visibility fn) "abstract"))
         (= 1 (length body))
         (consp (first body)) (eq (car (first body)) :xsl-sequence)
         (= 2 (length (first body)))
         fn)))

(defun %stream-inline-arguments (fn args)
  "(values NODE-VAR NODE-ARG DOT-P OTHERS) for a call on FN with ARGS: each
   literal argument, of its parameter's type, in OTHERS as (VAR . LITERAL);
   the one other argument the streaming parameter NODE-VAR's, NODE-ARG —
   `.' (DOT-P, its parameter admitting node()) or a kernel (its parameter
   admitting node()*), wrapped in the call's stamps unless the body's own
   are the same, its names then resolving alike and the kernel standing
   bare. NIL when two arguments are not literals, or a type needs
   conversion (internal record of 2026-12-02 H7) — but a kernel for a parameter of a node
   type (%STREAM-NODE-TYPE-P) is wrapped in the conversion the walk makes
   (MAKE-XSLT-CONVERT-IR: XPath 3.1 §3.1.5.2 does not atomize for a node
   type, so the converted value is the value, checked; internal record of 2026-12-03 H5)."
  (let ((node-var nil) (node-arg nil) (dot-p nil) (others '())
        (stamps (%stream-leading-stamps (second (first (xslt-function-body fn))))))
    (loop for (name . type) in (xslt-function-params fn)
          for a in args
          for var = (xeval:name-symbol name)
          for literal-p = (member (car (%stream-unwrap a)) '(:literal :number))
          do (cond ((and literal-p (%stream-type-accepts-p (xeval::static-type-of (%stream-unwrap a)) type))
                    (push (cons var a) others))
                   ((or literal-p node-var) (return-from %stream-inline-arguments nil))
                   (t (setf node-var var
                            dot-p (equal (%stream-unwrap a) '(:context-item))
                            node-arg (cond (dot-p '(:context-item))
                                           ((equal (reverse *stream-normalize-stamps*) stamps) a)
                                           (t (let ((k a))
                                                (dolist (st *stream-normalize-stamps* k)
                                                  (setf k (list (first st) (second st) k)))))))
                      (unless (%stream-type-accepts-p (xeval::fn-seq-type-ir (if dot-p "node()" "node()*")) type)
                        ;; a kernel for a node type the conversion checks
                        ;; (internal record of 2026-12-03 H5)
                        (if (and (not dot-p) (%stream-node-type-p type))
                            (setf node-arg (make-xslt-convert-ir node-arg :argument (xslt-function-name fn)
                                                                 name type))
                            (return-from %stream-inline-arguments nil))))))
    (values node-var node-arg dot-p others)))

(defun %stream-converted-once-p (node-arg body)
  "Is NODE-ARG no conversion (MAKE-XSLT-CONVERT-IR), or one BODY, the
   inlined body, holds exactly once? The call converts its argument once,
   whether the body reads it or not (XPath 3.1 §3.1.5.1 Evaluating Static
   and Dynamic Function Calls); a body that never reads it would drop the
   check, one that read it twice would make it twice (internal record of 2026-12-03 H5)."
  (or (not (and (consp node-arg) (eq (car node-arg) :xslt-convert)))
      (let ((n 0))
        (labels ((walk (x)
                   (cond ((eq x node-arg) (incf n))
                         ((consp x) (walk (car x)) (walk (cdr x))))))
          (walk body))
        (= n 1))))

(defun %stream-inlined-call (ir)
  "IR, a call on a stylesheet function, as the function's body with its
   arguments substituted and normalized — or NIL. XSLT 3.0 §19.8.5
   Classifying Stylesheet Functions streams such a call by the function
   consuming its argument, and XPath 3.1 §3.1.5.1 Evaluating Static and
   Dynamic Function Calls binds each parameter to its argument's value
   and evaluates the body; for a body of ONE xsl:sequence select=E that is
   E with the parameters substituted, exactly when nothing else of the
   call can be told apart: the function is the running package's (its
   home's globals and functions are the caller's), concrete, and not
   being inlined already (no recursion; %STREAM-INLINABLE-FUNCTION); E
   reads no focus but through its parameters (%STREAM-OUTER-FOCUS-FREE-P:
   a body has none) and binds none (%STREAM-INLINE-BODY); one parameter
   takes the streamed argument — `.', or a kernel read once — and needs no
   conversion, every other argument a literal of its parameter's type
   (%STREAM-INLINE-ARGUMENTS); and the declared result type needs no
   conversion (absent, or E's static type, XPath 3.1 §2.2.3.1, a subtype
   of it). The function conversion rules, XPath 3.1 §3.1.5.2, change
   nothing a value already of the expected type (internal record of 2026-12-02 H7)."
  (let* ((fn (%stream-inlinable-function ir))
         (e (and fn (second (first (xslt-function-body fn))))))
    (when (and e (%stream-outer-focus-free-p e))
      (multiple-value-bind (node-var node-arg dot-p others) (%stream-inline-arguments fn (xeval:call-args ir))
        (let ((sub (and node-var (%stream-inline-body e node-var node-arg dot-p others)))
              (as (xslt-function-return-type fn)))
          ;; a converted argument is read exactly once, as the call reads it
          (when (and sub (%stream-converted-once-p node-arg sub))
            (let ((norm (let ((*stream-inlining* (cons fn *stream-inlining*)))
                          (%stream-normalize-focus-calls sub))))
              (cond ((%stream-type-accepts-p (%stream-inline-static-type norm) as) norm)
                    ;; a result of a node type the conversion checks
                    ;; (internal record of 2026-12-03 H5)
                    ((%stream-node-type-p as)
                     (make-xslt-convert-ir norm :result (xslt-function-name fn) nil as))))))))))

(defvar *stream-focus-bodies* (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "A stylesheet function -> an alist (INDEX . BODY), its focus body for its
   INDEX-th parameter (%STREAM-FOCUS-BODY), NIL where it has none. A
   property of the function; computed once.")

(defun %stream-focus-body (fn index)
  "FN's focus body for its INDEX-th parameter (0-based), or NIL: when FN's
   body is ONE xsl:sequence select=E, E reads no focus (XSLT 3.0 §10.3
   Stylesheet Functions: the body has none) and every reference to that
   parameter stands at E's outer focus — a path's first step, a map's or
   filter's base, a call's argument (%STREAM-INLINE-BODY with `.' for it,
   each other parameter left the variable it is) — E with `.' written for
   the parameter; and the parameter admits a node unconverted. Evaluated
   with the parameter's node as its context item, that is E: XPath 3.1
   §3.1.5.1 Evaluating Static and Dynamic Function Calls binds the
   parameter and evaluates the body, and `.' at the outer focus is the
   node the parameter holds (internal record of 2026-12-02 H5)."
  (let ((cell (assoc index (gethash fn *stream-focus-bodies*))))
    (if cell
        (cdr cell)
        (let* ((params (xslt-function-params fn))
               (param (nth index params))
               (body (xslt-function-body fn))
               (e (and (= 1 (length body)) (consp (first body))
                       (eq (car (first body)) :xsl-sequence) (= 2 (length (first body)))
                       (second (first body))))
               (focus (and e param (%stream-outer-focus-free-p e)
                           (%stream-type-accepts-p (xeval::fn-seq-type-ir "node()") (cdr param))
                           (%stream-inline-body
                            e (xeval:name-symbol (car param)) '(:context-item) t
                            (loop for p in params
                                  for i from 0
                                  unless (= i index)
                                    collect (let ((v (xeval:name-symbol (car p))))
                                              (cons v (list :variable v))))))))
          (push (cons index focus) (gethash fn *stream-focus-bodies*))
          focus))))

(defun stream-function-focus (fn vars select)
  "(values NODE BODY) for a call on FN, a function whose body is one
   xsl:sequence with SELECT, whose parameters VARS binds first, in order
   ((SYMBOL . VALUE) …, then the globals): when exactly one parameter holds
   an open streamed node and FN has a focus body for it
   (%STREAM-FOCUS-BODY), that node and that body — the call evaluates it
   with NODE as its context item, so through the streamed door; else NIL
   and SELECT, the body run focus-less as XSLT 3.0 §10.3 has it. Read by
   %APPLY-USER-XSL-FUNCTION-BODY (internal record of 2026-12-02 H5)."
  (let ((open (loop repeat (length (xslt-function-params fn))
                    for (nil . v) in vars
                    for i from 0
                    for node = (if (and (consp v) (null (cdr v))) (car v) v)
                    when (streamed-open-node-p node) collect (cons i node))))
    (let ((body (and open (null (cdr open)) (%stream-focus-body fn (car (first open))))))
      (if body
          (values (cdr (first open)) body)
          (values nil select)))))

(defun %stream-focus-call-p (ir ctx &optional outer-namespaces)
  "Is IR — stamps peeled — a call on a stylesheet function one of whose
   arguments is `.', the others motionless, and which has a focus body for
   that parameter (%STREAM-FOCUS-BODY)? Then the call itself is evaluated
   over the open context node, its body reading the node through the
   streamed door (internal record of 2026-12-02 H5). OUTER-NAMESPACES, the in-scope
   namespaces of stamps above IR, resolve its prefix when it has none of
   its own."
  (multiple-value-bind (call default-ns namespaces) (%stream-unwrap ir)
    (declare (ignore default-ns))
    (when (and (consp call) (xeval:call-ir-p call) (xeval::%qfunc-head-p (xeval:call-name call)))
      (let* ((args (xeval:call-args call))
             (dots (loop for a in args
                         for i from 0
                         when (equal (%stream-unwrap a) '(:context-item)) collect i))
             (fn (let ((nav:*static-namespace-bindings* (or namespaces outer-namespaces nav:*static-namespace-bindings*)))
                   (sa-resolve-function (xeval:call-name call) (length args)))))
        (and fn dots (null (cdr dots))
             (every (lambda (a)
                      (or (equal (%stream-unwrap a) '(:context-item))
                          (eq (stream-sweep a ctx) :motionless)))
                    args)
             (%stream-focus-body fn (first dots))
             t)))))

(defun %stream-focus-call-plan-p (plan ir ctx)
  "Is IR, whose PLAN the expression door would not stream, evaluated by
   the tree evaluator over the open context node because its one read of
   that node is a focus call (%STREAM-FOCUS-CALL-P): IR itself, or the
   parent of a kernel `.' — `1 + f(.)', the call the kernel's only reader
   and every other operand motionless (FIND-STREAM-KERNEL's one consuming
   operand)? The call then reads the node through its body (internal record of 2026-12-02
   H5)."
  (or (%stream-focus-call-p ir ctx)
      (and (equal (sk-kernel plan) '(:context-item))
           (sk-parent plan)
           (%stream-focus-call-p (sk-parent plan) ctx
                                 (second (find :in-scope-namespaces (sk-stamps plan) :key #'first)))
           t)))

(defun %stream-position-filter-call (name args)
  "The positional FILTER the call NAME(ARGS) is, its sequence operand
   normalized as a kernel (%STREAM-NORMALIZE-KERNEL-OPERAND) — fn:head,
   fn:tail, and fn:subsequence with literal bounds (F&O 3.1 §14.1: head($s)
   is $s[1], tail($s) is subsequence($s, 2), subsequence($s, a, n) is
   $s[position() >= a and position() < a + n]) — or NIL. Split out of
   %STREAM-NORMALIZE-FOCUS-CALLS to keep it under the CC ratchet (D1)."
  (let ((position-call (xeval:make-call-ir "position")))
    (cond ((and (equal name "head") (= (length args) 1))
           (list :filter (%stream-normalize-kernel-operand (first args)) '(:number 1)))
          ((and (equal name "tail") (= (length args) 1))
           (list :filter (%stream-normalize-kernel-operand (first args))
                 (list :> position-call '(:number 1))))
          ((and (equal name "subsequence") (member (length args) '(2 3))
                (every (lambda (a) (and (consp a) (eq (car a) :number) (integerp (second a))))
                       (rest args)))
           ;; two predicates, the second counting what the first kept
           ;; (XPath 3.1 §3.2.1; %STREAM-FILTERED-CONSUMER): the items from
           ;; position START on, then the first START + LEN - max(START, 1)
           ;; of them — those below START + LEN. Until internal record of 2026-12-02 the second
           ;; read `position() < START + LEN', right only while one count
           ;; served both
           (let ((start (second (second args)))
                 (len (and (third args) (second (third args)))))
             (list* :filter (%stream-normalize-kernel-operand (first args))
                    (list :>= position-call (list :number start))
                    (and len (list (list :<= position-call
                                         (list :number (- (+ start len) (max start 1))))))))))))

(defun %stream-square-lookup-sequence (ir)
  "The comma IR equals when IR is a filter whose base is a square array
   constructor and whose first postfix the wildcard lookup, `[M1, …,
   Mn]?*[p…]', as `(M1, …, Mn)[p…]' — else NIL. XPath 3.1 §3.11.2.1 Array
   Constructors: a SquareArrayConstructor `returns an array in which each
   member contains the value of the corresponding argument expression',
   and for an array XPath 3.1 §3.11.3.1 Unary Lookup: `If the
   KeySpecifier is a wildcard (\"*\"), the UnaryLookup operator is
   equivalent to the following expression: for $k in 1 to array:size(.)
   return .($k)' — each member's value in turn, which is the comma over
   the members (XPath 3.1 §3.4.1 Constructing Sequences: it `evaluates
   each of its operands and concatenates the resulting sequences, in
   order'). A member that is a node stays that node (`its node identity is
   preserved'). The comma is then G5's kernel and the predicates G12's
   (A1, 2026-10-25: until then `positional predicate on a filter', the
   lookup read as a predicate, the whole-document snapshot)."
  (when (and (consp ir) (eq (car ir) :filter) (cddr ir)
             (equal (third ir) '(:lookup-op *)))
    (let ((base (%stream-unwrap (second ir))))
      (when (and (consp base) (eq (car base) :square-array))
        (let* ((members (cdr base))
               (seq (if (and members (null (cdr members)))
                        (first members)
                        (cons :sequence members))))
          (if (cdddr ir) (list* :filter seq (cdddr ir)) seq))))))

(defun %stream-normalize-kernel-operand (ir)
  "IR normalized (%STREAM-NORMALIZE-FOCUS-CALLS) where the walk must take
   it as a kernel itself — the sequence fn:head, fn:tail and
   fn:subsequence filter, a conditional's branch — and there, fn:data(K)
   as the simple map `K ! data(.)' when K is no `.' and the walk admits
   the map (STREAM-KERNEL-UNSUPPORTED, which refuses one over a grounded
   K); else the call. F&O 3.1 §2.4 fn:data: `The
   result of fn:data is the sequence of atomic values produced by applying
   the following rules to each item in $arg' — each item atomized alone,
   in order, the map's value (XPath 3.1 §3.15 Simple map operator), G4's
   atomizing step. Elsewhere fn:data stays the call: under a fold or an
   array member the kernel finder already descends through it to K, and a
   path's last step `P/data(@a)' is G4's own (D1, 2026-10-24: until then
   `shape data', the whole-document snapshot)."
  (let ((ir (%stream-normalize-focus-calls ir)))
    (if (and (xeval:call-ir-p ir)
             (equal (xeval:call-name ir) "data")
             (= (length (xeval:call-args ir)) 1))
        (let ((arg (first (xeval:call-args ir))))
          (if (equal (%stream-unwrap arg) '(:context-item))
              ir
              (let ((map (list :simple-map arg (xeval:make-call-ir (xeval:call-name ir) '(:context-item)))))
                (if (stream-kernel-unsupported map) ir map))))
        ir)))

(defun %stream-atomic-step-p (step)
  "Is STEP — a path's last step, its filters peeled — a call whose value
   is atomic by declaration: an fn: function whose F&O return type, as
   the spec-derived signature table gives it (FN-DECLARED-RETURN-TYPE),
   is an xs: type, or an xs: constructor? fn:data, fn:number,
   fn:string-length, xs:decimal are; fn:copy-of (nodes) and a user
   function (no declared type here) are not. A comma whose every operand
   is atomic is (XPath 3.1 §3.4.1 Constructing Sequences concatenates its
   operands' values), and so is a path whose last step is (XPath 3.1
   §3.3.1.1 Path operator: non-nodes `concatenated, in order, and
   returned'): `chapter/(@nr/string(), chtitle/string())' (streamable-031,
   internal record of 2026-12-03 H6)."
  (loop while (and (consp step) (member (car step) '(:filter :paren)))
        do (setf step (second step)))
  (or (%stream-atomic-operator-p step)
      (and (consp step) (eq (car step) :sequence) (cdr step)
           (every #'%stream-atomic-step-p (cdr step)))
      ;; a path or a simple map (XPath 3.1 §3.15: the right-hand
      ;; operand's values concatenated) whose last step is atomic — an
      ;; inner `n/string()' is already its map when the outer path is read
      (and (consp step) (member (car step) '(:path :simple-map)) (cddr step)
           (%stream-atomic-step-p (car (last step))))
      (and (consp step) (xeval:call-ir-p step)
           (let ((head (xeval:call-name step)))
             (or (xeval::%xsd-constructor-head-p head)
                 (let* ((prefix (xeval::%usage-prefix head))
                        (type (and prefix
                                   (xeval::fn-declared-return-type
                                    prefix (xeval::%fn-local-name head)
                                    (length (xeval:call-args step))))))
                   (and (stringp type) (eql 0 (search "xs:" type)))))))))

(defun %stream-atomic-operator-p (step)
  "Is STEP an operator whose value is atomic whatever its operands — XPath
   3.1 §3.5 Arithmetic Expressions, XPath 3.1 §3.7 Comparison Expressions,
   the range of XPath 3.1 §3.4.1 Constructing Sequences, XPath 3.1 §3.6
   String Concatenation Expressions, XPath 3.1 §3.14.2 Cast, XPath 3.1
   §3.14.3 Castable, XPath 3.1 §3.14.1 Instance Of?
   `outermost(//TITLE)/(30 + string-length(.))' ends in one (G14,
   2026-10-22: `step outermost')."
  (and (consp step)
       (member (car step) '(:+ :- :* :div :idiv :mod :unary-minus :unary-plus :neg :pos
                            := :!= :/= :< :<= :> :>= :eq :ne :lt :le :gt :ge
                            :to :string-concat :concat :cast :castable :instance-of))
       t))

(defun %stream-dot-node-path (s)
  "S's bare path when S is a path `./X/…' from the context item, of two
   steps or more, whose last step is an axis step — wrapped in no stamps,
   or in exactly the namespace stamps crossed on the way down to it
   (*STREAM-NORMALIZE-STAMPS*), so its names resolve where it is spliced
   as they did inside them (an inlined body's own stamps,
   %STREAM-SPLICED-DOT-PATHS); else NIL."
  (let ((stamps (%stream-leading-stamps s))
        (bare s))
    (loop repeat (length stamps) do (setf bare (third bare)))
    (and (or (null stamps) (equal stamps (reverse *stream-normalize-stamps*)))
         (consp bare) (eq (car bare) :path) (cddr bare)
         (equal (second bare) '(:context-item))
         (consp (car (last bare)))
         (member (car (car (last bare))) xeval::+axis-heads+)
         bare)))

(defun %stream-spliced-dot-paths (ir)
  "IR, a path, with each step that is itself a path from `.' ending in an
   axis step — `A/(./B/C)/D', an inlined function body's (internal record of 2026-12-02 H7) —
   spliced into it, `A/B/C/D'; any other IR as it is. XPath 3.1 §3.3.1.1
   Path operator: each step's nodes `are combined, and duplicate nodes are
   eliminated based on node identity. The resulting node sequence is
   returned in document order', so a path of node steps is associative,
   and `./B' from a node is B from it (XPath 3.1 §3.3.2.1 Axes: the self
   axis `contains just the context node itself'). Only an inner path
   ending in an axis step: atomic values are concatenated per item, not
   sorted, and would not commute with the outer step's order (internal record of 2026-12-02
   H15)."
  (if (and (consp ir) (eq (car ir) :path)
           (some #'%stream-dot-node-path (cdr ir)))
      (cons :path (loop for s in (cdr ir)
                        for inner = (%stream-dot-node-path s)
                        append (if inner (cddr inner) (list s))))
      ir))

(defun %stream-path-as-map (ir)
  "IR, or — when IR is a path whose last step is atomic
   (%STREAM-ATOMIC-STEP-P) after at least one other — the simple map it
   equals, when the walk admits that map (%STREAM-MAP-UNSUPPORTED).
   XPath 3.1 §3.3.1.1 Path operator (/): `If every evaluation of E2
   returns a (possibly empty) sequence of non-nodes, these sequences are
   concatenated, in order, and returned' — the value of `P ! E2', XPath
   3.1 §3.15 Simple map operator (!), focus for focus. Until 2026-10-21
   (G4) the path took the whole-document snapshot as `a consuming
   expression step …': sum(PAGES/data()[. < 1000]) held the document. A
   path the walk already takes keeps its route; a map the walk would not
   admit stays a path, under the reason it had. A last step filtered by
   predicates none of which is positional (PATTERN-PREDICATE-NON-
   POSITIONAL-P) is split, `P/E[p]' as `P ! E ! .[p]': such a predicate
   keeps or drops each item alone (XPath 3.1 §3.2.1 Filter Expressions:
   `Those items for which the predicate truth value is true are
   retained'), and the map then reads each item through E, never through
   a filter over a consuming base, which takes a per-item snapshot."
  (if (and (consp ir) (eq (car ir) :path) (cddr ir)
           (stream-kernel-unsupported ir))
      (let ((map (%stream-path-map ir)))
        (if (or (null map) (stream-kernel-unsupported map)) ir map))
      ir))

(defun %stream-path-map (ir)
  "The simple map IR, a path of two steps or more, equals — or NIL.
   XPath 3.1 §3.3.1.1 Path operator (/): `If every evaluation of E2
   returns a (possibly empty) sequence of non-nodes, these sequences are
   concatenated, in order' — a last step atomic (%STREAM-ATOMIC-STEP-P,
   G4); `If every evaluation of E2 returns a (possibly empty) sequence of
   nodes, these sequences are combined, and duplicate nodes are eliminated
   based on node identity. The resulting node sequence is returned in
   document order' — which the concatenation already is when each
   evaluation's nodes are a new tree made in turn (a last step copying
   its context, %STREAM-FRESH-COPY-STEP-P, the order of distinct trees
   being creation order here, XDM 3.1 §2.4), or when the steps after a
   first-step kernel go down from items none of which lies inside
   another (%STREAM-HEAD-KERNEL-MAP). G14, 2026-10-22: until then each
   was `step filter', `step outermost' or `a consuming expression step
   filter', the whole-document snapshot. The steps before the last, a
   lone kernel step, are that kernel (%STREAM-PATH-PREFIX)."
  (let ((step (car (last ir)))
        (prefix (%stream-path-prefix (butlast ir))))
    (cond ((%stream-atomic-step-p step)
           ;; the predicates in the order they apply, innermost filter's first
           (let ((preds (let ((all '()))
                          (loop while (and (consp step) (eq (car step) :filter))
                                do (setf all (append (cddr step) all)
                                         step (second step)))
                          all)))
             (if (and preds (every #'pattern-predicate-non-positional-p preds))
                 (list :simple-map (list :simple-map prefix step)
                       (list* :filter '(:context-item) preds))
                 (list :simple-map prefix (car (last ir))))))
          ((%stream-fresh-copy-step-p step) (%stream-copy-step-kernel prefix step))
          ((%stream-union-head-path ir))
          ;; an expression step after a striding prefix (internal record of 2026-12-03 H6)
          (t (or (%stream-head-kernel-map ir) (%stream-expression-step-map ir))))))

(defun %stream-inserts-head-operands (k)
  "(values G K) for K, fn:insert-before(A, P, B) with P an xs:integer
   literal and exactly one of A and B %STREAM-GROUNDED-OPERAND-P — G that
   one, K the other — else NIL. As a path's first step its value is read
   only through the union of the path's nodes over its items (XPath 3.1
   §3.3.1.1 Path operator), which F&O 3.1 §14.1.5 fn:insert-before's
   reordering does not change; P is dropped, so only a P that cannot raise
   an error is (internal record of 2026-12-03 H2)."
  (when (equal (%stream-sequence-function k) "insert-before")
    (destructuring-bind (&optional a p b &rest more) (xeval:call-args k)
      (let ((p (%stream-unwrap p)))
        (when (and (null more) (consp p) (eq (car p) :number) (integerp (second p)))
          (let ((ga (%stream-grounded-operand-p a))
                (gb (%stream-grounded-operand-p b)))
            (cond ((and ga (not gb)) (values a b))
                  ((and gb (not ga)) (values b a)))))))))

(defun %stream-union-head-path (ir)
  "`(G)/R union K/R' for IR, a path whose first step is a union beside a
   grounded operand G (%STREAM-SET-KERNEL-INDEX) or a comma around one
   kernel K, its other operands G (%STREAM-COMMA-KERNEL-INDEX), and whose
   steps R are axis steps — else NIL. XPath 3.1 §3.3.1.1 Path operator
   (/): `If every evaluation of E2 returns a (possibly empty) sequence of
   nodes, these sequences are combined, and duplicate nodes are eliminated
   based on node identity. The resulting node sequence is returned in
   document order' — the union of R's nodes over the first step's items,
   whatever their order, which is G/R's union K/R's (XPath 3.1 §3.4.2),
   G16's shape. The map `(G | K) ! R' (G14's head-kernel map) would not
   do: G's items may lie inside one another (U1, 2026-10-24: until then
   `step union' or `step sequence', the whole-document snapshot). A first
   step fn:insert-before(A, P, B) is A's and B's union the same way
   (%STREAM-INSERTS-HEAD-OPERANDS; internal record of 2026-12-03 H2: until then `step
   insert-before')."
  (let* ((steps (%stream-path-steps ir))
         (k (%stream-unwrap (first steps)))
         (rest (rest steps)))
    (when (and rest (consp k) (every #'%stream-axis-step-p rest))
      (multiple-value-bind (grounded kernel)
          (cond ((and (eq (car k) :union) (%stream-set-kernel-index k))
                 (let ((i (%stream-set-kernel-index k)))
                   (values (nth (- 2 i) k) (nth (1+ i) k))))
                ((%stream-comma-kernel-index k)
                 (let* ((i (%stream-comma-kernel-index k))
                        (ops (cdr k))
                        (others (append (subseq ops 0 i) (nthcdr (1+ i) ops))))
                   (values (if (cdr others) (cons :sequence others) (first others))
                           (nth i ops))))
                ;; fn:insert-before(A, P, B), one of A and B grounded
                ;; (internal record of 2026-12-03 H2)
                (t (%stream-inserts-head-operands k)))
        ;; K's own steps spliced in: the walk takes no path as a step
        (when kernel
          (list :union
                (list* :path grounded rest)
                (if (and (consp kernel) (eq (car kernel) :path))
                    (append kernel rest)
                    (list* :path kernel rest))))))))

(defun %stream-copy-step-kernel (prefix step)
  "`P/copy-of()[p…]' as the kernel it equals: `copy-of(P)[p…]' when every
   predicate is non-positional (PATTERN-PREDICATE-NON-POSITIONAL-P) — XSLT
   3.0 §18.3 fn:copy-of: `copy-of($input) is equivalent to $input !
   internal:copy-item(.)', and a predicate that keeps or drops each copy
   alone (XPath 3.1 §3.2.1 Filter Expressions) keeps the same ones over
   the concatenation — which the walk takes whole (G13); else the map
   `P ! copy-of()[p…]', the step evaluated over each item. G14,
   2026-10-22."
  (let ((call step) (preds '()))
    (loop while (and (consp call) (eq (car call) :filter))
          do (setf preds (append (cddr call) preds)
                   call (second call)))
    (if (every #'pattern-predicate-non-positional-p preds)
        (let ((copy (xeval:make-call-ir (xeval:call-name call) prefix)))
          (if preds (list* :filter copy preds) copy))
        (list :simple-map prefix step))))

(defun %stream-path-steps (path)
  "PATH's steps, a leading `.' dropped."
  (if (equal (second path) '(:context-item)) (cddr path) (cdr path)))

(defun %stream-path-prefix (path)
  "PATH, a path's steps before its last, as the kernel it is: when its one
   step is no axis step — a filter, a filter-category call — that step,
   since `./E' and E deliver the same nodes from a walk in document order
   (G14, 2026-10-22: `tail(PAGES)/number()' had `(tail(PAGES))' as its
   base, a path whose step was the filter, `step filter'); else PATH."
  (let ((steps (%stream-path-steps path)))
    (if (and steps (null (cdr steps)) (consp (car steps))
             (not (member (car (car steps)) xeval::+axis-heads+))
             (not (equal (car steps) '(:root :node))))
        (car steps)
        path)))

(defun %stream-fresh-copy-step-p (step)
  "Is STEP — a path's last step, its filters peeled — fn:copy-of(.), each
   evaluation a new tree (XSLT 3.0 §18.3)? `PAGES/copy-of()[. lt 1000]'
   (G14, 2026-10-22: `a consuming expression step filter'), or
   fn:snapshot(.), whose rule is the same map (XSLT 3.0 §18.4; S1,
   2026-10-24: `employee/snapshot(.)')."
  (loop while (and (consp step) (eq (car step) :filter))
        do (setf step (second step)))
  (and (member (%stream-fn-copy-kind step) '(:copy-of :snapshot))
       (= 1 (length (xeval:call-args step)))
       (equal (%stream-unwrap (first (xeval:call-args step))) '(:context-item))))

(defun %stream-downward-step-p (step)
  "Is STEP an axis step that only goes down from its context — child,
   descendant, descendant-or-self, self or attribute — so that from items
   none of which lies inside another it selects nodes none of which is
   selected twice, in document order?"
  (and (consp step)
       (member (car step) '(:child :descendant :descendant-or-self :self :attribute))
       t))

(defun %stream-axis-step-p (step)
  "Is STEP an axis step, on any axis — so that, from one context node, it
   selects distinct nodes in document order?"
  (and (consp step) (member (car step) xeval::+axis-heads+) t))

(defun %stream-node-kernel-p (k)
  "Does K, a path's first step, deliver nodes only, from the walk: a
   filter or a filter-category call (not fn:insert-before, whose inserted
   items may be atomic) over a path ending in an axis step, an axis step,
   or fn:copy-of over one (G13), or a treat or an XSLT conversion over
   one (internal record of 2026-12-03 H5) — or to a node type over anything, `.' included:
   XPath 3.1 §3.14.5 Treat and §3.1.5.2 raise at a non-node, so either
   spelling of a later step meets nodes only (H7b)?"
  (let ((k (%stream-unwrap k)))
    (cond ((not (consp k)) nil)
          ((eq (car k) :filter) (%stream-node-kernel-p (second k)))
          ;; treat as, or the XSLT conversion, delivers its operand's items
          ;; or raises (XPath 3.1 §3.14.5; internal record of 2026-12-03 H5)
          ((%stream-treat-operand k t)
           (or (%stream-node-kernel-p (second k))
               ;; to a node type, whatever its operand: a non-node raises
               ;; there, before any later step reads it (internal record of 2026-12-03 H7b)
               (let ((item (second (third k))))
                 (and (consp item) (eq (car item) :kind-test)
                      (member (second item) '(:node :element :attribute :text :comment
                                              :processing-instruction :document-node
                                              :schema-element :schema-attribute :namespace-node))
                      t))))
          ((%stream-copy-of-arg k) (%stream-node-kernel-p (%stream-copy-of-arg k)))
          ((%stream-sequence-function k)
           (and (not (equal (%stream-sequence-function k) "insert-before"))
                (%stream-node-kernel-p (first (xeval:call-args k)))))
          ((eq (car k) :path)
           (let ((last (car (last k))))
             (and (consp last) (member (car last) xeval::+axis-heads+) t)))
          (t (and (member (car k) xeval::+axis-heads+) t)))))

(defun %stream-head-kernel-map (ir)
  "`K ! E' for IR, a path `K/E…' whose first step K is a kernel delivering
   nodes (%STREAM-NODE-KERNEL-P) — when the path and the map are the same
   value: E one atomic step (concatenation, XPath 3.1 §3.3.1.1), or K's
   items none inside another (%STREAM-STRIDING-KERNEL-P; fn:outermost's
   always) and every step of E going down (%STREAM-DOWNWARD-STEP-P), its
   last downward or atomic, so that each `/' of the path, sorting and
   removing duplicates, finds them sorted and distinct already. Else NIL.
   `outermost(//section/section)/head' (G14, 2026-10-22: `step
   outermost'). Or K is fn:copy-of or fn:snapshot over a walked argument
   (%STREAM-COPY-OF-ARG) and E axis steps, its last an axis or atomic
   step, in any direction: each item of K is a new tree, made as it is
   delivered, so E's nodes from one item precede the next's in the order
   of distinct trees (creation order here, XDM 3.1 §2.4) and none is
   another's (S1, 2026-10-24: `snapshot(//x)/self::x/ancestor::node()',
   `step snapshot')."
  (let* ((steps (%stream-path-steps ir))
         (k (first steps))
         (rest (rest steps))
         (last (car (last rest))))
    (when (and rest (consp k)
               (not (member (car k) xeval::+axis-heads+))
               (%stream-node-kernel-p k)
               (or (and (null (cdr rest)) (%stream-atomic-step-p last))
                   (and (%stream-striding-kernel-p k)
                        (every #'%stream-downward-step-p (butlast rest))
                        (or (%stream-downward-step-p last) (%stream-atomic-step-p last)))
                   (and (%stream-copy-of-arg k)
                        (every #'%stream-axis-step-p (butlast rest))
                        (or (%stream-axis-step-p last) (%stream-atomic-step-p last)))))
      (list :simple-map k (if (cdr rest) (cons :path rest) last)))))

(defun %stream-downward-expression-p (x)
  "Does X return, from its context item, only nodes of that item's
   subtree, in document order and once each: `.', a child, self or
   attribute step, a path of such steps from `.', a filter, a treat or an
   XSLT conversion (MAKE-XSLT-CONVERT-IR) over one, a filter-category call
   keeping its first argument's order (not fn:insert-before, fn:unordered
   or fn:outermost) over one, or a simple map of one over one? A filter,
   a treat, a conversion and such a call keep or drop their operand's
   items in order (XPath 3.1 §3.2.1, XPath 3.1 §3.14.5, F&O 3.1 §14.1); a
   map of child steps over child steps concatenates subtrees in document
   order (internal record of 2026-12-03 H6)."
  (let ((x (%stream-unwrap x)))
    (cond ((not (consp x)) nil)
          ((equal x '(:context-item)) t)
          ((member (car x) '(:child :self :attribute)) t)
          ((eq (car x) :path)
           (let ((steps (%stream-path-steps x)))
             (and steps
                  (every (lambda (s) (and (consp s) (member (car s) '(:child :self :attribute)))) steps))))
          ((eq (car x) :filter) (%stream-downward-expression-p (second x)))
          ((member (car x) '(:treat :xslt-convert)) (%stream-downward-expression-p (second x)))
          ((eq (car x) :simple-map)
           (and (= (length x) 3)
                (%stream-downward-expression-p (second x))
                (%stream-downward-expression-p (third x))))
          ((%stream-sequence-function x)
           (and (not (member (%stream-sequence-function x) '("insert-before" "unordered" "outermost")
                             :test #'string=))
                (%stream-downward-expression-p (first (xeval:call-args x)))))
          (t nil))))

(defun %stream-expression-step-map (ir)
  "`P ! (X/R…)' for IR, a path P/X/R… whose first step after the first
   that is no axis step, X, follows a prefix P delivering nodes none of
   which lies inside another (%STREAM-NODE-KERNEL-P,
   %STREAM-STRIDING-KERNEL-P), X returning nodes of its context's subtree
   in order (%STREAM-DOWNWARD-EXPRESSION-P) and every step of R going
   down, an axis step or such an expression — else NIL; X/R… rewritten
   the same way (%STREAM-EXPRESSION-TAIL). XPath 3.1 §3.3.1.1 Path
   operator: E1/E2 is the union of E2's nodes over E1's items in document
   order, which is then their concatenation, the simple map E1 ! E2 (XPath
   3.1 §3.15). internal record of 2026-12-03 H6: until then `step xslt-convert', `step
   simple-map', the whole-document snapshot (function-5004 -5005 -5014)."
  (let* ((steps (%stream-path-steps ir))
         (i (position-if-not #'%stream-axis-step-p steps :start 1)))
    (when i
      (let* ((before (subseq steps 0 i))
             (prefix (if (cdr before) (cons :path before) (first before)))
             (x (nth i steps))
             (rest (nthcdr (1+ i) steps)))
        (when (and (%stream-node-kernel-p prefix)
                   (%stream-striding-kernel-p prefix)
                   (%stream-downward-expression-p x)
                   (every (lambda (s) (or (%stream-downward-step-p s) (%stream-downward-expression-p s)))
                          rest))
          (list :simple-map prefix (%stream-expression-tail x rest)))))))

(defun %stream-expression-tail (x rest)
  "X/R… for %STREAM-EXPRESSION-STEP-MAP's right-hand operand: X alone
   when R… is empty; for X a simple map A ! B, A ! (B/R…) — A's items
   none inside another, B's nodes in each one's subtree, so the path's
   union is again the concatenation (XPath 3.1 §3.3.1.1, XPath 3.1
   §3.15); else the path X/R…, itself rewritten (%STREAM-PATH-AS-MAP)
   (internal record of 2026-12-03 H6)."
  (let ((x* (%stream-unwrap x)))
    (cond ((null rest) x)
          ((and (consp x*) (eq (car x*) :simple-map) (= (length x*) 3))
           (list :simple-map (second x*) (%stream-expression-tail (third x*) rest)))
          (t (%stream-path-as-map (list* :path x rest))))))

(defun %stream-unwrap (ir)
  "IR with COMPILE-XPATH's stamps peeled — (:xpath-1.0-compat IR),
   (:in-scope-namespaces NS IR), (:default-element-namespace URI IR),
   (:default-collation C IR), (:static-base-uri U IR) — as (values INNER
   DEFAULT-NS NAMESPACES):
   the two static facts a name test's matching reads, or NIL when the
   stamp is absent."
  (let ((default-ns nil) (namespaces nil))
    (loop
      (cond ((not (consp ir)) (return))
            ((eq (car ir) :xpath-1.0-compat) (setf ir (second ir)))
            ((eq (car ir) :in-scope-namespaces)
             (setf namespaces (second ir) ir (third ir)))
            ((eq (car ir) :default-element-namespace)
             (setf default-ns (second ir) ir (third ir)))
            ((member (car ir) '(:default-collation :static-base-uri :xpath-language-version))
             (setf ir (third ir)))
            ;; parentheses are the expression they enclose
            ((and (eq (car ir) :paren) (= (length ir) 2)) (setf ir (second ir)))
            (t (return))))
    (values ir default-ns namespaces)))

(defvar *stream-kernel-head-extra* nil
  "NIL, or a predicate on IR naming one more kernel head for FIND-STREAM-
   KERNEL — fn:current-group() while a group body is planned.")

(defun %stream-kernel-head-p (ir)
  "IR is itself a path-shaped consumer — descend no further: `.', a
   path, a filter, a bare axis step, a simple map the walk evaluates
   (%STREAM-MAP-UNSUPPORTED; one it does not keeps its kernel below it,
   as before 2026-10-21), a comma around one kernel
   (%STREAM-COMMA-KERNEL-INDEX, G5). Under a streamed xsl:for-each-group
   body, fn:current-group() is one too (*STREAM-KERNEL-HEAD-EXTRA*): the
   population, walked per item."
  (and (consp ir)
       (or (equal ir '(:context-item))
           (member (car ir) '(:path :filter))
           (member (car ir) xeval::+axis-heads+)
           ;; with CLIMBING-OK, as G21's climbing sets below: the plan
           ;; judges the kernel under its parent's usage (G26)
           (and (eq (car ir) :simple-map) (null (%stream-map-unsupported ir t)))
           (and (%stream-sequence-function ir) (null (%stream-sequence-unsupported ir)))
           (%stream-comma-kernel-index ir)
           ;; a set operator beside a grounded operand (G11)
           (%stream-set-kernel-index ir)
           ;; a set operator over two kernels, one walker (G20)
           (%stream-set-kernels-p ir)
           ;; over two climbing operands (G21)
           (%stream-climbing-set-p ir t)
           ;; a conditional with one kernel branch (G17)
           (%stream-if-kernel-index ir)
           ;; a conditional with two kernel branches (G19)
           (%stream-if-kernels-p ir)
           ;; fn:insert-before(G, P, K) (G18)
           (%stream-inserts-kernel ir)
           ;; treat as over a kernel the walk takes (G15), with
           ;; CLIMBING-OK as the map above (G26)
           (%stream-treat-operand ir t)
           (and *stream-kernel-head-extra* (funcall *stream-kernel-head-extra* ir)))))

(defun %stream-focus-operand-index (node)
  "The 1-based index of NODE's one operand that is the context item `.'
   (stamps peeled), or NIL when none or more than one is. A consuming
   expression none of whose operands consumes reads its focus through
   that operand: XSLT 3.0 §19.8.9 classifies the operand by the usage the
   function gives it (absorption for fn:string, a copy for fn:copy-of), so
   `.' is the kernel and the usage decides the door. Until 2026-10-21 such
   an expression had no kernel and took the snapshot (`no single
   consuming kernel under copy-of (copy-of context-item)')."
  (let* ((args (if (xeval:call-ir-p node) (xeval:call-args node) (cdr node)))
         (hits (loop for a in args
                     for i from 1
                     when (and (consp a) (equal (%stream-unwrap a) '(:context-item)))
                       collect i)))
    (and hits (null (cdr hits)) (first hits))))

(defun %stream-search-operands (node ctx)
  "The operands of NODE that FIND-STREAM-KERNEL searches for the one that
   consumes, in operand order (indexed from 1): a call's arguments, any
   other node's operands — except that a simple map `S ! E' whose S is
   grounded offers S alone. XPath 3.1 §3.15 Simple map operator (!): `Each
   item in the sequence obtained by evaluating E1 is used as the context
   item in evaluating E2', and XSLT 3.0 §19.8.8.7 types E `with a context
   posture and type set to the posture and type of the left-hand
   operand': over grounded items E reads nothing streamed, whatever it
   would read under the instruction's own focus. Until G24 (2026-10-25)
   `(if (K) then 0 else 1) ! (.+1)' counted E as a second consuming
   operand and took the whole-document snapshot (sx-if-223)."
  (cond ((xeval:call-ir-p node) (xeval:call-args node))
        ;; a let's operands are its bindings' expressions and its return
        ;; expression — XSLT 3.0 §19.8.8 Classifying Expressions, the
        ;; operand roles: `let $var := N return T' — not the list of
        ;; bindings (internal record of 2026-12-02 H10)
        ((and (eq (car node) :let) (= (length node) 3) (listp (second node)))
         (append (mapcar #'third (second node)) (list (third node))))
        ((and (eq (car node) :simple-map)
              (consp (second node))
              (eq (stream-posture (second node) ctx) :grounded))
         (list (second node)))
        (t (cdr node))))

(defun %stream-grounded-head-p (node ctx)
  "Is NODE a path `H/…' or a filter `H[…]' the walk refuses
   (STREAM-KERNEL-UNSUPPORTED), whose head H is an expression that
   consumes and is grounded, and whose other operands read nothing
   streamed from outside their own focus (each variable and fn:current()
   among them grounded)? Then H is the one operand FIND-STREAM-KERNEL
   searches: what follows H has H's items as its focus. XSLT 3.0
   §19.8.8.8 Streamability of Path Expressions: `The provisional posture
   of the expression is the posture of the right-hand operand, assessed
   with a context posture and type set to the posture and type of the
   left-hand operand'; XSLT 3.0 §19.8.8.9 Streamability of Axis Steps:
   `If the context posture is grounded, then the sweep is motionless and
   the posture is grounded'; XSLT 3.0 §19.8.8.10 Streamability of Filter
   Expressions: `If P is motionless, then the posture and sweep of B'.
   Until T2 (2026-10-25) the path or filter was taken as the kernel and
   refused, a snapshot per item: `S ! parse-xml(… || . || …)/*' as `step
   parse-xml' (sf-count-104), `tokenize(., ' ')[…]' as `shape tokenize'
   (streamable-112)."
  (and (consp node)
       (member (car node) '(:path :filter))
       (consp (second node))
       (not (member (car (second node)) xeval::+axis-heads+))
       (not (member (second node) '((:context-item) (:root :node)) :test #'equal))
       (stream-kernel-unsupported node)
       (eq (stream-sweep (second node) ctx) :consuming)
       (eq (stream-posture (second node) ctx) :grounded)
       (labels ((outside-grounded-p (x)
                  (cond ((not (consp x)) t)
                        ((or (eq (car x) :variable) (xeval::%call-named-p x "current"))
                         (eq (stream-posture x ctx) :grounded))
                        (t (loop for tail on x
                                 always (or (not (consp tail)) (outside-grounded-p (car tail))))))))
         (every #'outside-grounded-p (cddr node)))))

(defun %stream-lone-function-argument-p (parent index)
  "Is PARENT a call on a stylesheet (or extension) function — no fn:,
   math:, map:, array: or xs: name — whose every argument but the
   INDEX-th is a literal or a variable reference? Such a call builds no
   node beside its INDEX-th argument, so a copy made there by the walk
   is the one the tree evaluator would make, in the same order among
   trees (internal record of 2026-12-02 H7)."
  (and (consp parent) (xeval:call-ir-p parent)
       (xeval::%qfunc-head-p (xeval:call-name parent))
       (null (xeval::%usage-prefix (xeval:call-name parent)))
       (not (xeval::%xsd-constructor-head-p (xeval:call-name parent)))
       (loop for a in (xeval:call-args parent)
             for i from 1
             always (or (= i index)
                        (and (consp a)
                             (member (car (%stream-unwrap a)) '(:literal :number :variable)))))))

(defun %stream-copy-of-kernel-p (node parent index)
  "Is NODE, fn:copy-of or fn:snapshot over a kernel the walk takes, itself
   FIND-STREAM-KERNEL's kernel as PARENT's INDEX-th operand: as the whole
   expression, under a parent that absorbs, inspects or copies it (G13,
   G14), or as a path's or filter's grounded head (T2), where what follows
   reads the copies — `snapshot(K)/..' the ancestors fn:snapshot keeps
   (XSLT 3.0 §18.4), which K's own copies lack. Split out of its caller
   to keep that under the CC ratchet (T2, 2026-10-25). Or as a square
   array constructor's member, which keeps the value whole (XPath 3.1
   §3.11.2.1 Array Constructors: `each member contains the value of the
   corresponding argument expression'), sorting nothing across operands:
   walked as K, then copied, fn:snapshot's copies lost their ancestors
   (internal record of 2026-12-02 H7, sx-square-array-019). Or as the one argument of a
   stylesheet function call that builds nodes (%STREAM-LONE-FUNCTION-
   ARGUMENT-P): the function receives the copies (internal record of 2026-12-02 H7)."
  (and (%stream-copy-of-arg node)
       (null (stream-kernel-unsupported node))
       (or (null parent)
           (and (member (car parent) '(:path :filter)) (eql index 1))
           (eq (car parent) :square-array)
           ;; the lone node-building argument of a stylesheet
           ;; function (internal record of 2026-12-02 H7)
           (%stream-lone-function-argument-p parent index)
           (member (stream-kernel-usage parent index) '(:absorption :inspection :copy)))
       t))

(defun find-stream-kernel (ir ctx)
  "(values KERNEL PARENT INDEX): the smallest consuming sub-expression of
   IR reached by descending through operands exactly one of which
   consumes, with the operand's PARENT node and 1-based INDEX in it;
   NIL when some node has no consuming operand or more than one (the
   analysis should have refused the second case; the first is a
   function consuming through its focus this file does not know)."
  (let ((crossed '()))
  (labels ((consuming-p (x) (and (consp x) (eq (stream-sweep x ctx) :consuming)))
           (stamp-p (node)
             (or (member (car node) '(:xpath-1.0-compat :in-scope-namespaces
                                      :default-element-namespace :default-collation
                                      :static-base-uri :xpath-language-version))
                 (and (eq (car node) :paren) (= (length node) 2))))
           (walk (node parent index)
             (cond
               ;; COMPILE-XPATH's stamps are transparent: the operand
               ;; inside keeps the parent OUTSIDE them, so a kernel that is
               ;; the whole stamped expression still has no parent. The
               ;; two a NAME TEST reads are REMEMBERED (the 4th value):
               ;; dropped, a kernel found under count(…) walked with no
               ;; default element namespace — si-iterate-096 under
               ;; xpath-default-namespace, 2026-09-28, which bare XPath's
               ;; any-namespace leniency had been answering.
               ((stamp-p node)
                (when (member (car node) '(:in-scope-namespaces :default-element-namespace))
                  (push (list (car node) (second node)) crossed))
                (walk (car (last node)) parent index))
               ;; a path or filter over a grounded head the walk would
               ;; refuse: the head is the operand searched (T2)
               ((%stream-grounded-head-p node ctx)
                (walk (second node) node 1))
               ((%stream-kernel-head-p node)
                (values node parent index))
               ;; fn:copy-of over a kernel the walk takes is one (G13) as
               ;; the WHOLE expression, or under a parent that absorbs,
               ;; inspects or copies it (G14: deep-equal(P/copy-of(.), $e)).
               ;; Under one that takes it by navigation — a set operator, a
               ;; stylesheet function — it is not: the parent takes the
               ;; kernel inside it, copy-of applied by the tree evaluator when
               ;; the parent is, so the copies are made when the parent's
               ;; other operands are, and the order of distinct trees — XDM
               ;; 3.1 §2.4 Document Order: `The relative order of nodes in
               ;; distinct trees is stable but implementation-dependent',
               ;; creation order here — is the one it was (sx-union-102:
               ;; `$insertion union copy-of(…)'; su-absorbing-013). A
               ;; stylesheet function whose other arguments build no node
               ;; takes the copy as made (internal record of 2026-12-02 H7).
               ((%stream-copy-of-kernel-p node parent index)
                (values node parent index))
               (t
                ;; A call's operands are its ARGUMENTS, indexed from 1 —
                ;; not its NAME (the (:call NAME . ARGS) head, 2026-09-17:
                ;; counting from the cdr put the kernel one position to
                ;; the right and every usage row was read off by one).
                (let ((kids (loop for k in (%stream-search-operands node ctx)
                                  for i from 1
                                  when (consuming-p k) collect (cons i k))))
                  (cond ((and kids (null (cdr kids)))
                         (walk (cdr (first kids)) node (car (first kids))))
                        ;; no operand consumes, one is the focus itself:
                        ;; `copy-of(.)', `string(.)', `tokenize(., …)' consume
                        ;; the context item through their usage of `.'
                        ;; (%STREAM-FOCUS-OPERAND-INDEX)
                        ((and (null kids) (%stream-focus-operand-index node))
                         (let ((i (%stream-focus-operand-index node)))
                           (walk (nth (1- i) (if (xeval:call-ir-p node)
                                                 (xeval:call-args node)
                                                 (cdr node)))
                                 node i)))
                        (t (values nil node nil))))))))
    (multiple-value-bind (kernel parent index) (walk ir nil nil)
      (values kernel parent index (reverse crossed))))))

(defun %stream-usage-row (prefix local n)
  "The XSLT 3.0 §19.8.9 proforma row for PREFIX:LOCAL at arity N: exact,
   else the shortest longer, else the longest shorter (last usage
   repeating) — %APPLY-USAGE-ROW's own order."
  (let* ((rows (xeval::stream-usage-rows prefix local))
         (proformas (remove-if-not (lambda (r) (eq (first r) :proforma)) rows))
         (exact (find n proformas :key #'fourth))
         (longer (remove-if-not (lambda (r) (> (fourth r) n)) proformas))
         (shorter (remove-if-not (lambda (r) (< (fourth r) n)) proformas)))
    (or exact
        (and longer (reduce (lambda (a b) (if (< (fourth a) (fourth b)) a b)) longer))
        (and shorter (reduce (lambda (a b) (if (> (fourth a) (fourth b)) a b)) shorter))
        ;; an :equivalent or :special row carries no positional usage
        ;; this file can read; NAVIGATION is the safe answer (a counted
        ;; snapshot), never absorption — fn:outermost's argument, handed
        ;; an atomized value, raised XPTY0004 where the tree path passed
        (and (find-if (lambda (r) (member (first r) '(:equivalent :special))) rows)
             :navigation))))

(defun %fn-param-keeps-nodes-p (prefix local arity index)
  "Does F&O 3.1 declare the INDEX-th parameter of PREFIX:LOCAL#ARITY with
   a NODE type — node(), element(), attribute(), document-node()? Asked
   of FN-DECLARED-ARG-TYPE-STRING, the engine's reader of F&O's own
   signatures. fn:xml-to-json's node()? is absorbed in XSLT 3.0
   §19.8.9's table; the stream walker delivered it atomized and the
   call raised XPTY0004 (sf-xml-to-json-003/005, 2026-10-05).

   NODE types only: item() (fn:data, fn:string, deep-equal, serialize)
   is absorbed by atomizing as often as not, and the two that want
   nodes are named in STREAM-KERNEL-USAGE's list."
  (let ((type (xeval::fn-declared-arg-type-string prefix local arity index)))
    (and (stringp type)
         (or (search "node(" type) (search "element(" type)
             (search "attribute(" type))
         t)))

(defun %stream-user-function-usage (parent index)
  ":ABSORPTION when PARENT is a call on a stylesheet function whose
   INDEX-th parameter is declared with an atomic or union item type, else
   NIL. XSLT 3.0 §19.8.5.1 Streamability Category: unclassified: `the
   operand usage of each operand being the type-determined usage based on
   the declared type of the corresponding parameter', and XSLT 3.0 §19
   Streamability: `if the required type (ignoring occurrence indicator) is
   an atomic or union type, then absorption' (the later categories give
   every argument after the first the same usage, and an atomic streaming
   parameter atomizes whatever its category). The door's absorption
   delivers the atomized values the call receives anyway: XPath 3.1
   §3.1.5.2 Function Conversion Rules, `Atomization is applied to the given
   value', then the untyped values cast as they would have been. Any other
   parameter keeps navigation. Until internal record of 2026-12-02 H2 every argument of a
   stylesheet function was navigation — `f:avg(/BOOKLIST/BOOKS/ITEM/PRICE)'
   with $in as xs:decimal* took the whole-document snapshot as `shape
   f:f-002' (su-unclassified-002)."
  (let* ((fn (and (xeval:call-ir-p parent)
                  (xeval::%qfunc-head-p (xeval:call-name parent))
                  (sa-resolve-function (xeval:call-name parent) (length (xeval:call-args parent)))))
         (param (and fn (nth (1- index) (xslt-function-params fn)))))
    (and param (eq (sa-type-usage (cdr param)) :absorption) :absorption)))

(defun %stream-row-usage (head parent index)
  "The usage the XSLT 3.0 §19.8.9 proforma row of HEAD, PARENT's function
   name, gives its INDEX-th argument (%STREAM-USAGE-ROW); navigation where
   it has none. Split out of STREAM-KERNEL-USAGE to keep that under the CC
   ratchet (internal record of 2026-12-02 H2)."
  (let ((prefix (xeval::%usage-prefix head))
        (local (xeval::%fn-local-name head)))
    (if (null prefix)
        :navigation
        (let ((row (%stream-usage-row prefix local (length (xeval:call-args parent)))))
          (cond ((null row) :navigation)
                ((keywordp row) row)
                (t (let* ((usages (fifth row))
                          (usage (or (nth (1- index) usages) (car (last usages))
                                     :navigation)))
                     ;; an ABSORBED operand whose declared
                     ;; type keeps nodes wants the NODE,
                     ;; grounded — a copy, never its atomized
                     ;; value (the rule STREAM-KERNEL-USAGE
                     ;; states for the XSLT functions, read
                     ;; here off F&O's own signatures)
                     (if (and (eq usage :absorption)
                              (%fn-param-keeps-nodes-p
                               prefix local (length (xeval:call-args parent)) index))
                         :copy
                         usage))))))))

(defun stream-kernel-usage (parent index)
  "The usage PARENT gives its INDEX-th operand (1-based): from the
   derived XSLT 3.0 §19.8.9 @derived-table table for a function call, by the operator's
   nature otherwise — comparisons, arithmetic and casts absorb; EBV
   positions inspect; anything that keeps the nodes (set operations,
   bindings, instance of) navigates, which this file answers with a
   snapshot."
  ;; HEAD is the call's NAME when PARENT is a call in either spelling
  ;; (2026-09-17), else the parent's head keyword.
  (let ((head (if (xeval:call-ir-p parent) (xeval:call-name parent) (car parent))))
    (cond
      ((or (stringp head) (xeval::%qfunc-head-p head))
       (cond ((xeval::%xsd-constructor-head-p head) :absorption)
             ;; fn:copy-of, fn:snapshot, fn:deep-equal and fn:serialize
             ;; ABSORB in XSLT 3.0 §19.8.9's @usage-table table — the subtree is read —
             ;; but what they want is the NODE, grounded: a copy, not an
             ;; atomized value. deep-equal of an atomized text node
             ;; against a text node is false (sf-deep-equal-009/018/056).
             ;; (fn:string absorbs, for the node's string value: the walk
             ;; is told so by %STREAM-WALK-USAGE, internal record of 2026-12-05)
             ((and (equal (xeval::%usage-prefix head) "fn")
                   (member (xeval::%fn-local-name head)
                           '("copy-of" "snapshot" "deep-equal" "serialize") :test #'string=))
              :copy)
             ;; a stylesheet function's argument whose parameter is
             ;; atomic: absorption (internal record of 2026-12-02 H2)
             ((%stream-user-function-usage parent index))
             (t (%stream-row-usage head parent index))))
      ((eq head :if) (if (= index 1) :inspection :navigation))
      ;; XSLT 3.0 §19.8.8.5 Streamability of instance of Expressions:
      ;; inspection, but absorption for a document test holding an element
      ;; test — the processor reading the document to decide it, which is
      ;; not the atomized value this file's absorption delivers, so that
      ;; one keeps navigation (the snapshot); until G7 (2026-10-21) every
      ;; instance of was navigation
      ((eq head :instance-of)
       (if (%stream-document-element-test-p (third parent)) :navigation :inspection))
      ((member head '(:and :or)) :inspection)
      ;; comparisons, arithmetic, ranges, casts and string concatenation
      ;; atomize their operands (XPath 3.1 §3.7, §3.4, §3.14)
      ;; (the parser spells `!=' as :/= — sx-GeneralComp-ne degraded 14
      ;; times on "usage navigation of a kernel under /=" before it was
      ;; listed, 2026-09-09)
      ((member head '(:= :!= :/= :< :<= :> :>= :eq :ne :lt :le :gt :ge
                      :+ :- :* :div :idiv :mod :unary-minus :unary-plus :neg :pos
                      :to :cast :castable :string-concat :concat))
       :absorption)
      ;; anything else KEEPS its operand as it is — nodes stay nodes —
      ;; and a snapshot is the only safe answer; absorption by default
      ;; atomized the nodes an xsl:perform-sort wanted whole (2026-09-09)
      (t :navigation))))

(defun %stream-reads-string-value-p (parent)
  "Does PARENT absorb its operand for the node's STRING VALUE rather than its
   typed value — fn:string, one argument? XSLT 3.0 §19.3 Operand Roles names
   both absorptions, `Examples are constructs that atomize their operands, or
   that obtain the string value of a supplied node, or that copy the supplied
   node to a new tree.'; F&O 3.1 §2.3 fn:string wants the second: `If $arg is
   a node, the function returns the string value of the node, as obtained
   using the dm:string-value accessor', the [schema normalized value] of a
   validated element (XDM 3.1 §6.2.4 Construction from a PSVI). The zero-
   argument string(), string-length() and normalize-space() reach it through
   %STREAM-NORMALIZE-FOCUS-CALLS. The one place the walk asks (internal record of 2026-12-05:
   until then a streamed string(.) of a list-typed element raised XPTY0004,
   and of a decimal written 1.50 answered 1.5)."
  (and (consp parent) (xeval:call-ir-p parent)
       (equal (xeval::%usage-prefix (xeval:call-name parent)) "fn")
       (string= (xeval::%fn-local-name (xeval:call-name parent)) "string")
       (= 1 (length (xeval:call-args parent)))))

(defun %stream-walk-usage (plan usage)
  "The usage PLAN's kernel is WALKED under, USAGE the one the doors judge it
   by: :STRING-VALUE for an absorption whose parent reads the string value
   (%STREAM-READS-STRING-VALUE-P), else USAGE. :STRING-VALUE is the walk's
   alone — MAKE-STREAM-WALKER makes it an absorption that delivers string
   values (SW-STRINGS, %SW-ABSORBED), %STREAM-USAGE-CONSUMER the same; every
   door's check and the static analysis keep :ABSORPTION."
  (if (and (eq usage :absorption) (%stream-reads-string-value-p (sk-parent plan)))
      :string-value
      usage))

(defun %stream-expression-step-p (step)
  "A path step that is an expression rather than an axis step (XPath
   3.1 §3.3: `E1/E2' with E2 any expression) — the SEQUENCE-monad arrow
   EVAL-PATH dispatches to EVAL-EXPRESSION-STEP."
  (and (consp step)
       (not (member (first step) xeval::+axis-heads+))
       (not (equal step '(:context-item)))
       (not (equal step '(:root :node)))))

(defun %stream-step-sweep (step)
  "The sweep of an expression step evaluated with a streamed element as
   its context (the node the preceding step selected)."
  (let ((xeval::*stream-type-declines* nil)
        (xeval::*stream-extensions* t))
    (handler-case
        (xeval::with-stream-context (:striding xeval::+node-kinds+)
          (multiple-value-bind (posture sweep) (xeval::stream-type-of step)
            (declare (ignore posture))
            (or sweep :free-ranging)))
      (error () :free-ranging))))

(defun %stream-map-split (ir)
  "IR, a simple map `S ! E1 ! … ! En', as (values S (E1 … En)) — XPath
   3.1 §3.15 Simple map operator (!) is left-associative, (S ! E1) ! E2,
   so the right-hand operands come out in evaluation order; IR itself and
   NIL when it is no simple map."
  (let ((maps '()))
    (loop while (and (consp ir) (eq (car ir) :simple-map))
          do (push (third ir) maps)
             (setf ir (%stream-unwrap (second ir))))
    (values ir maps)))

(defun %stream-map-operand-type (e &optional (posture :striding) (kinds xeval::+node-kinds+))
  "(values POSTURE SWEEP U-TYPE) of E, a simple map's right-hand operand,
   with a streamed node as its context item: the typing kernel under a
   context of POSTURE and the node KINDS, as XSLT 3.0 §19.8.8.7
   Streamability of Simple Mapping Expressions assesses it (`with a
   context posture and type set to the posture and type of the left-hand
   operand'). POSTURE :GROUNDED types an operand whose left-hand side is
   grounded — E2 … En of a map whose E1 is (G4, 2026-10-21); KINDS the
   left-hand side's U-type, so an attribute's atomization is inspection
   (XSLT 3.0 §19.8.1's adjusted usage, G22). A call on a stylesheet
   function is typed by its category (XSLT 3.0 §19.8.5), the rule
   STREAM-CLASSIFY binds too, over the running stylesheet's table
   (*STREAM-USER-FUNCTIONS*, bound per transform; G25: until 2026-10-25
   unresolved, so declined). (values :ROAMING :FREE-RANGING NIL) when
   the kernel has no rule for it."
  (let ((xeval::*stream-type-declines* nil)
        (xeval::*stream-extensions* t)
        (xeval::*stream-user-function-rule*
          (or xeval::*stream-user-function-rule* *stream-user-function-rule-hook*)))
    (handler-case
        (xeval::with-stream-context (posture kinds)
          (multiple-value-bind (posture sweep u) (xeval::stream-type-of e)
            (values posture (or sweep :free-ranging) u)))
      (error () (values :roaming :free-ranging nil)))))

(defun %stream-ir-calls-p (ir name)
  "Does IR call the unprefixed function NAME, with no arguments, anywhere?
   NAME a keyword: does IR take that axis step anywhere?"
  (labels ((walk (x)
             (and (consp x)
                  (or (if (keywordp name)
                          (eq (car x) name)
                          (xeval::%call-named-p x name))
                      (loop for tail on x
                            thereis (and (consp tail) (walk (car tail))))))))
    (walk ir)))

(defun %stream-reads-context-size-p (ir)
  "Does IR call fn:last with IR's own focus — anywhere but where an
   operator gives its operand a focus of its own: a path's steps after
   the first, the right-hand operand of `!', a predicate (of an axis
   step or a filter)? XPath 3.1 §3.2.1 Filter Expressions: in a
   predicate `The context size is the number of items in the input
   sequence', as in XPath 3.1 §3.3.3 Predicates within Steps; XPath 3.1
   §3.3.1.1 Path operator (/) and XPath 3.1 §3.15 Simple map operator
   (!) evaluate E2 once per item of E1, with that focus. Conservative
   elsewhere, as %STREAM-IR-CALLS-P is: `ancestor::node()[last()]' reads
   its predicate's size, which a map over a walk knows, not the walk's
   (S1, 2026-10-24)."
  (cond ((not (consp ir)) nil)
        ((xeval::%call-named-p ir "last") t)
        ((member (car ir) xeval::+axis-heads+) nil)
        ((member (car ir) '(:path :simple-map :filter)) (%stream-reads-context-size-p (second ir)))
        (t (loop for tail on ir
                 thereis (and (consp tail) (%stream-reads-context-size-p (car tail)))))))

(defun %stream-striding-kernel-p (kernel)
  "Is KERNEL (a path, a filter over one, an axis step, `.') free of a
   descendant step — every item it selects a child, attribute or self of
   the one before, so nothing it selects lies inside another? A
   filter-category call is its first argument; fn:outermost is striding
   whatever its argument (XSLT 3.0 §19.8.9.15: `if the posture of the
   argument is crawling, then the posture of the result is striding')."
  (notany (lambda (s) (and (consp s) (member (car s) '(:descendant :descendant-or-self))))
          (%stream-kernel-steps kernel)))

(defun %stream-kernel-steps (kernel)
  "The steps whose matches KERNEL (a path, a filter over one, an axis step,
   `.', a filter-category call, a comma around one kernel) delivers: a
   filter's or a filter-category call's are its base's, a comma's its
   kernel's (G5); fn:outermost has none to judge, being striding whatever
   its argument. Read by %STREAM-STRIDING-KERNEL-P and
   %STREAM-LEAF-KERNEL-P (split out of the first, G10, 2026-10-22)."
  (setf kernel (%stream-unwrap kernel))
  (cond ((equal kernel '(:context-item)) '())
        ((eq (car kernel) :filter) (%stream-kernel-steps (second kernel)))
        ;; insert-before(G, P, K) strides as K (G18)
        ((%stream-inserts-kernel kernel) (%stream-kernel-steps (%stream-inserts-kernel kernel)))
        ((%stream-sequence-function kernel)
         (if (string= (%stream-sequence-function kernel) "outermost")
             '()
             (%stream-kernel-steps (first (xeval:call-args kernel)))))
        ;; a comma around one kernel strides as its kernel (G5), and so
        ;; does a set operator beside a grounded operand (G11)
        ((%stream-comma-kernel-index kernel)
         (%stream-kernel-steps (nth (%stream-comma-kernel-index kernel) (cdr kernel))))
        ((%stream-set-kernel-index kernel)
         (%stream-kernel-steps (nth (1+ (%stream-set-kernel-index kernel)) kernel)))
        ;; a set operator over two kernels (G20)
        ((%stream-set-kernels-p kernel) (%stream-set-kernels-steps kernel))
        ;; over two climbing operands (G21): both operands' steps, one that
        ;; delivers no leaves LAST, as G19's two branches
        ((%stream-climbing-set-p kernel t)
         (let ((a (%stream-kernel-steps (second kernel)))
               (b (%stream-kernel-steps (third kernel))))
           (if (%stream-leaf-kernel-p (third kernel)) (append b a) (append a b))))
        ;; a conditional delivers its kernel branch's items or none (G17)
        ((%stream-if-kernel-index kernel)
         (%stream-kernel-steps (nth (+ 2 (%stream-if-kernel-index kernel)) kernel)))
        ;; two kernel branches (G19): both branches' steps, a branch that is
        ;; no leaf LAST — so a descendant step in either says not striding,
        ;; and the last step is a leaf's only when both branches are leaves
        ((%stream-if-kernels-p kernel t)
         (let ((a (%stream-kernel-steps (third kernel)))
               (b (%stream-kernel-steps (fourth kernel))))
           (if (%stream-leaf-kernel-p (fourth kernel)) (append b a) (append a b))))
        ;; treat as delivers its operand's items (G15), climbing ones
        ;; once admitted (G26)
        ((%stream-treat-operand kernel t) (%stream-kernel-steps (%stream-treat-operand kernel t)))
        ((eq (car kernel) :path) (cdr kernel))
        (t (list kernel))))

(defun %stream-set-kernels-steps (ir)
  "%STREAM-KERNEL-STEPS for IR, a set operator over two kernels
   (%STREAM-SET-KERNELS-P), shaped for the two questions asked of it.
   Intersect and except select among the first operand's items, so they
   are its steps. A union's items lie inside none of its items only when
   both operands deliver leaves, or when both are child steps of one count
   (all its items at one depth). Otherwise two striding operands can nest
   — XSLT 3.0 §19.8.8.4: `In general, however, the combination of two
   striding operands may produce a sequence of nodes that have nested
   subtrees' — and a descendant step is put first to say so. In every case
   the last step is a leaf's only when both operands' are (G20)."
  (let* ((a (second ir)) (b (third ir))
         (sa (%stream-kernel-steps a)) (sb (%stream-kernel-steps b))
         (la (%stream-leaf-kernel-p a)) (lb (%stream-leaf-kernel-p b))
         (ba (%stream-set-branch-steps a)) (bb (%stream-set-branch-steps b)))
    (flet ((child-only-p (steps) (every (lambda (s) (eq (car s) :child)) steps)))
      (cond ((not (eq (car ir) :union)) sa)
            ((and la lb) (append sa sb))
            ((and (child-only-p ba) (child-only-p bb) (= (length ba) (length bb)))
             (if la sb sa))
            (t (cons '(:descendant) (if lb (append sb sa) (append sa sb))))))))

(defun %stream-leaf-kernel-p (kernel)
  "Does every item KERNEL delivers have no children — its last step's node
   test selecting only text, attribute, comment, processing-instruction or
   namespace nodes? XDM 3.1 §6.2.1 Overview: `The children must consist
   exclusively of Element, Processing Instruction, Comment, and Text Nodes
   if it is not empty. Attribute, Namespace, and Document Nodes can never
   appear as children' — only documents and elements have children, so no
   item of such a kernel lies inside another, crawling or not (G10,
   2026-10-22: `(//PRICE/text())[1] ! (.+1)')."
  (let ((last (car (last (%stream-kernel-steps kernel)))))
    (and (consp last) (member (car last) xeval::+axis-heads+)
         (let ((kinds (xeval::node-test-kinds (first last) (second last))))
           (and kinds (subsetp kinds '(:text :comment :pi :attribute :namespace)))))))

(defun %stream-sequence-function (ir)
  "The local name when IR calls one of the functions the walk evaluates
   over its first argument — XSLT 3.0 §19.8.9's filter category, whose
   `first argument has operand usage transmission', at the arities F&O
   gives them, and fn:outermost (XSLT 3.0 §19.8.9.15) — else NIL. fn:innermost
   is navigational there (`it needs to look ahead') and is not one.
   fn:filter is one over copies only — fn:copy-of or fn:snapshot over a
   walked kernel (%STREAM-COPY-OF-ARG): its function item may navigate
   anywhere from a streamed node (internal record of 2026-12-03 H14)."
  (and (consp ir) (xeval:call-ir-p ir)
       (let* ((head (xeval:call-name ir))
              (local (and (equal (xeval::%usage-prefix head) "fn")
                          (xeval::%fn-local-name head))))
         (and local
              (member (length (xeval:call-args ir))
                      (cdr (assoc local '(("head" 1) ("tail" 1) ("subsequence" 2 3) ("remove" 2)
                                          ("insert-before" 3) ("unordered" 1) ("one-or-more" 1)
                                          ("zero-or-one" 1) ("exactly-one" 1) ("trace" 1 2)
                                          ("outermost" 1) ("filter" 2))
                                  :test #'string=)))
              (or (string/= local "filter")
                  (%stream-copy-of-arg (%stream-unwrap (first (xeval:call-args ir)))))
              local))))

(defun %stream-sequence-unsupported (ir &optional climbing-ok)
  "NIL when IR, a call %STREAM-SEQUENCE-FUNCTION names, is one the walk
   evaluates: its first argument a kernel the walk takes (CLIMBING-OK
   passed on: the call keeps or drops its argument's items as they are,
   G6), each further argument motionless, grounded and free of fn:last
   (evaluated once, before the walk). Else `shape NAME', the reason it
   had before 2026-10-21."
  (let ((args (xeval:call-args ir)))
    (unless (and (null (stream-kernel-unsupported (first args) climbing-ok))
                 (every #'%stream-grounded-operand-p (rest args)))
      (format nil "shape ~a" (ir-label ir)))))

(defun %stream-copy-of-arg (ir)
  "The argument of IR when IR calls fn:copy-of with one argument other
   than `.', else NIL. XSLT 3.0 §18.3 fn:copy-of: `copy-of($input) is
   equivalent to $input ! internal:copy-item(.)', each item copied `with
   copy-namespaces set to yes, copy-accumulators set to yes, and
   validation set to preserve' — so the walk takes it as its argument
   walked under :COPY, each delivery made the copy fn:copy-of returns
   (%STREAM-COPY-OF-CONSUMER). Until G13 (2026-10-22) it was `shape
   copy-of': `xsl:for-each select=\"copy-of(/*/*)\"' held the whole
   document. `copy-of(.)' keeps its route: copying the context node whole
   is the snapshot STREAM-WALK makes at the root.
   fn:snapshot is taken the same way (S1, 2026-10-24): XSLT 3.0 §18.4
   fn:snapshot, `snapshot($input) is equivalent to $input !
   internal:snapshot-item(.)', each item's snapshot a copy as fn:copy-of
   makes it `with the additional property that for every ancestor of N,
   the copy also has a corresponding ancestor' — the walk's copy, grafted
   under its origin's ancestors when it is delivered
   (%STREAM-SNAPSHOT-ITEM). Until S1 it was `shape snapshot'."
  (and (member (%stream-fn-copy-kind ir) '(:copy-of :snapshot))
       (= 1 (length (xeval:call-args ir)))
       (let ((arg (first (xeval:call-args ir))))
         (and (not (equal (%stream-unwrap arg) '(:context-item))) arg))))

(defun %stream-treat-operand (ir &optional climbing-ok)
  "The operand of IR when IR is `E treat as T' the walk takes as a kernel
   shape (G15, 2026-10-22), else NIL — CLIMBING-OK passed on to E, whose
   posture the treat's is (XSLT 3.0 §19.8.8.6: `There is a single operand
   X, whose operand usage is transmission'; G26): T neither empty-sequence() nor a
   document test holding an element test (whose check reads ahead, the
   typing kernel's roaming case), and E a kernel the walk takes whose
   items lie inside no other (%STREAM-STRIDING-KERNEL-P) or have no
   children (%STREAM-LEAF-KERNEL-P) — each item is handed over open to be
   checked, which hides what a crawling kernel would match inside it.
   XPath 3.1 §3.14.5 Treat: `If expr1 matches type1, using the rules for
   SequenceType matching, the treat expression returns the value of
   expr1; otherwise, it raises a dynamic error [err:XPDY0050]. If the
   value of expr1 is returned, the identity of any nodes in the value is
   preserved' — the items as the walk delivers them, each checked; XSLT
   3.0 §19.8.8.6 Streamability of treat as Expressions. An XSLT function
   conversion (:XSLT-CONVERT E SEQ-TYPE …, MAKE-XSLT-CONVERT-IR) is taken
   the same way: for a node type it is the same check under its owner's
   code (internal record of 2026-12-03 H5)."
  (when (and (consp ir) (member (car ir) '(:treat :xslt-convert))
             (consp (third ir)) (eq (car (third ir)) :seq-type)
             (not (equal (second (third ir)) '(:kind-test :empty-sequence)))
             (not (%stream-document-element-test-p (third ir))))
    (let ((e (second ir)))
      (and (null (stream-kernel-unsupported e climbing-ok))
           (or (%stream-striding-kernel-p e) (%stream-leaf-kernel-p e)
               ;; nesting is harmless when an item with children fails
               ;; as it arrives (T1)
               (%stream-childless-item-type-p (third ir)))
           e))))

(defun %stream-childless-item-type-p (seq-type)
  "Does SEQ-TYPE's item type match no node that has children — a kind test
   for text, comment, processing-instruction, attribute, schema-attribute
   or namespace nodes, or an atomic type, which no node matches under treat
   as? Then `E treat as SEQ-TYPE' raises at an element or document item of
   E the moment it arrives, open, before anything reads inside it — XPath
   3.1 §3.14.5 Treat: `otherwise, it raises a dynamic error
   [err:XPDY0050]' — and every item that passes has no children: an E
   whose items nest hides nothing (T1, 2026-10-24: until then `usage
   navigation of a kernel under treat', the whole-document snapshot)."
  (let ((item (second seq-type)))
    (and (consp item)
         (or (eq (car item) :atomic-type)
             (and (eq (car item) :kind-test)
                  (member (second item) '(:text :comment :processing-instruction :attribute
                                          :schema-attribute :namespace-node))))
         t)))

(defun %xslt-convert-value (value kind fn-name param as)
  "VALUE converted to AS by the function conversion rules through their
   owner: an argument's (KIND :ARGUMENT, COERCE-FUNCTION-ARG-FOR-AS, a
   failure XPTY0004: XPath 3.1 §3.1.5.2 Function Conversion Rules) or a
   result's (KIND :RESULT, COERCE-FUNCTION-RESULT-FOR-AS, XTTE0780: XSLT
   3.0 §10.3.3 Function Result) — of the stylesheet function FN-NAME, its
   parameter PARAM (internal record of 2026-12-03 H5)."
  (if (eq kind :result)
      (coerce-function-result-for-as value as fn-name)
      (coerce-function-arg-for-as value as fn-name param)))

(defun make-xslt-convert-ir (e kind fn-name param as)
  "(:XSLT-CONVERT E SEQ-TYPE KIND FN-NAME PARAM AS): E's value converted
   to AS, the declared type of FN-NAME's parameter PARAM (KIND :ARGUMENT)
   or result (KIND :RESULT), SEQ-TYPE AS's parsed form, which the walk
   reads as treat's (%STREAM-TREAT-OPERAND). The streaming inliner writes
   it where a node argument or a result needs the conversion's check
   (%STREAM-INLINED-CALL, internal record of 2026-12-03 H5); the tree evaluates it by
   %XSLT-CONVERT-VALUE (its IR extension, below)."
  (list :xslt-convert e (xeval::fn-seq-type-ir as) kind fn-name param as))

(xeval:register-ir-extension
 :xslt-convert
 (lambda (ir env)
   (destructuring-bind (e seq-type kind fn-name param as) (rest ir)
     (declare (ignore seq-type))
     (%xslt-convert-value (xeval:eval-xpath-ir e env) kind fn-name param as))))

(defun %stream-treat-consumer (seq-type fn &optional form)
  "(values CONSUMER FINISH) for `E treat as SEQ-TYPE' over E's walk: each
   item checked against SEQ-TYPE's item type as it arrives, open, and
   passed to FN; FINISH judges the count against the occurrence. The
   check is the evaluator's own (XEVAL::APPLY-TREAT-EXPRESSION), so a
   mismatch raises its XPDY0050, as XPath 3.1 §3.14.5 Treat has it; a
   count outside the occurrence raises the same code (XPath 3.1 §2.5.5
   SequenceType Matching: the value matches only when its items and its
   cardinality do). When FORM, the walked form, is an (:XSLT-CONVERT …)
   the walk takes as treat (internal record of 2026-12-03 H5), a mismatch is raised by the
   conversion's owner instead (%XSLT-CONVERT-VALUE), handed a value that
   fails it alike: the item that did not match, or the count's worth of
   the first item."
  (let ((item-type (list :seq-type (second seq-type)))
        (convert (and (consp form) (eq (car form) :xslt-convert) form))
        (count 0) (first-item nil))
    (flet ((refuse (value)
             (if convert
                 (destructuring-bind (kind fn-name param as) (cdddr convert)
                   (%xslt-convert-value value kind fn-name param as))
                 (xeval::eval-error :XPDY0050
                                    "treat as: ~d item~:p do not match the occurrence of the declared type"
                                    count))))
      (values (lambda (item pos)
                (dolist (i (select-items-list item))
                  (when (zerop count) (setf first-item i))
                  (incf count)
                  (if convert
                      (handler-case (xeval::apply-treat-expression i item-type)
                        (error () (refuse (list i))))
                      (xeval::apply-treat-expression i item-type)))
                (funcall fn item pos))
              (lambda ()
                (unless (%stream-occurrence-fits-p (third seq-type) count)
                  (refuse (make-list count :initial-element first-item))))))))

(defun %stream-copy-of-item (item)
  "ITEM as fn:copy-of delivers it (XSLT 3.0 §18.3): an element the walk
   captured under fn:copy-of — already a parentless copy paired with its
   streamed origin (%SW-NEW-CAPTURE) — as it is; any other node (a leaf
   the walk passed as it stands, a grounded operand's node) copied by
   the tree route's own owner; an atomic value unchanged."
  (cond ((not (nav:node-p item)) item)
        ((nav:stream-node-p (gethash item cl-xml-vocabularies/fn::*snapshot-origins*)) item)
        (t (cl-xml-vocabularies/fn::%copy-of-node item))))

(defun %stream-snapshot-streamed (origin copy)
  "XSLT 3.0 §18.4's snapshot of ORIGIN, a streamed node or attribute the
   walk delivered — COPY its captured copy when it is an element (paired
   node by node with ORIGIN's subtree, %SW-PAIR-COPY), else NIL: a piece
   tree whose ancestors are copies of ORIGIN's element ancestors, each
   with its name, attributes and namespaces and no child but the next
   (%STREAM-SINK-OPEN as a snapshot's ANCESTOR, as STREAM-SNAPSHOT's
   degrade builds them), holding ORIGIN's copy — for an attribute, the
   attribute of that name on its parent's copy. Read when delivered: an
   ancestor keeps its name, attributes and namespaces once its subtree has
   passed. Every copy is paired with its origin in *SNAPSHOT-ORIGINS*
   (`copy-accumulators set to yes')."
  (let* ((builder (nav:make-piece-builder))
         (attribute-p (nav:stream-attribute-p origin))
         (ancestors (reverse (loop for a = (nav:parent-node origin) then (nav:parent-node a)
                                   while (and a (eq (nav:node-type a) :element))
                                   collect a)))
         (origins cl-xml-vocabularies/fn::*snapshot-origins*))
    (let ((nav:*sink* builder)
          (nav:*copy-strips-annotations* nil)
          (nav:*construction-strips-annotations* nil))
      (dolist (a ancestors) (%stream-sink-open a (nav:stn-namespaces a) t))
      (cond (attribute-p)
            (copy (nav:sink-copy copy :copy-namespaces t))
            (t (ecase (nav:stn-kind origin)
                 (:text (nav:sink-text (nav:string-value origin)))
                 (:comment (nav:sink-comment (nav:string-value origin)))
                 (:processing-instruction
                  (nav:sink-processing-instruction (nav:local-name origin) (nav:string-value origin))))))
      (dolist (a ancestors) (declare (ignore a)) (nav:sink-end-element)))
    (nav:carry-unparsed-entities origin (nav:piece-builder-root builder))
    (let ((cursor (nav:piece-builder-root builder)))
      (dolist (a ancestors)
        (setf cursor (find :element (nav:child-nodes cursor) :key #'nav:node-type))
        (setf (gethash cursor origins) a))
      ;; an attribute's copy is the one at its place: %STREAM-SINK-OPEN
      ;; wrote its parent's attributes in NAV:ATTRIBUTES order
      (let ((snap (if attribute-p
                      (nth (position origin (nav:attributes (nav:parent-node origin)))
                           (nav:axis-attribute cursor))
                      (first (nav:child-nodes cursor)))))
        (if copy
            ;; the copy's pairs are to COPY's nodes: carried through to
            ;; theirs, the streamed origins
            (let ((pairs (make-hash-table :test 'eq)))
              (let ((cl-xml-vocabularies/fn::*snapshot-origins* pairs))
                (cl-xml-vocabularies/fn::%snapshot-record-origins snap copy))
              (maphash (lambda (k v) (setf (gethash k origins) (gethash v origins v))) pairs))
            (setf (gethash snap origins) origin))
        snap))))

(defun %stream-snapshot-item (item)
  "ITEM as fn:snapshot delivers it (XSLT 3.0 §18.4 internal:snapshot-item):
   an atomic value unchanged; a streamed node — an element the walk
   captured (its copy's origin streamed), a leaf or an attribute the walk
   passed as it stands — grafted under its ancestors
   (%STREAM-SNAPSHOT-STREAMED); any other node, a grounded operand's,
   snapshotted by the tree route's own owner."
  (if (not (nav:node-p item))
      item
      (let ((origin (gethash item cl-xml-vocabularies/fn::*snapshot-origins*)))
        (cond ((nav:stream-node-p origin) (%stream-snapshot-streamed origin item))
              ((or (nav:stream-node-p item) (nav:stream-attribute-p item))
               (%stream-snapshot-streamed item nil))
              (t (cl-xml-vocabularies/fn::%snapshot-node item))))))

(defun %stream-copy-of-consumer (fn &optional (kind :copy-of))
  "FN behind fn:copy-of (or, KIND :SNAPSHOT, fn:snapshot) over a walked
   argument: each delivery made its copy (%STREAM-COPY-OF-ITEM) or its
   snapshot (%STREAM-SNAPSHOT-ITEM)."
  (if (eq kind :snapshot)
      (lambda (item pos) (funcall fn (%stream-snapshot-item item) pos))
      (lambda (item pos) (funcall fn (%stream-copy-of-item item) pos))))

(defun %stream-grounded-operand-p (a)
  "Is A, an operand evaluated once before the walk with the streamed
   node as its focus, motionless, grounded and free of fn:last? The
   further arguments of a walked filter-category call
   (%STREAM-SEQUENCE-UNSUPPORTED) and the other operands of a walked
   comma (%STREAM-COMMA-KERNEL-INDEX, G5) — one test for both."
  (and (not (%stream-ir-calls-p a "last"))
       (multiple-value-bind (posture sweep) (%stream-map-operand-type a)
         (and (eq posture :grounded) (eq sweep :motionless)))))

(defun %stream-comma-kernel-index (ir &optional climbing-ok)
  "The 0-based index of the one operand of IR, a comma, that the walk
   takes as its kernel — when exactly one operand is not
   %STREAM-GROUNDED-OPERAND-P and the walk takes it
   (STREAM-KERNEL-UNSUPPORTED is NIL, CLIMBING-OK passed on) — else NIL.
   XPath 3.1 §3.4.1 Constructing Sequences: the comma `evaluates each of
   its operands and concatenates the resulting sequences, in order', so
   (A, K, B) is K's items with A's before and B's after (G5, 2026-10-21).
   A climbing K is taken where its results are only inspected (a simple
   map's left operand, C1 2026-10-24): XSLT 3.0 §19.8.2 Examples of the
   General Streamability Rules: `Exactly one operand is consuming;
   it has usage transmission, so the result has the posture and sweep of
   that operand' — climbing, as K is."
  (when (and (consp ir) (eq (car ir) :sequence) (cddr ir))
    (let ((others (loop for op in (cdr ir)
                        for i from 0
                        unless (%stream-grounded-operand-p op) collect i)))
      (and others (null (cdr others))
           (null (stream-kernel-unsupported (nth (first others) (cdr ir)) climbing-ok))
           (first others)))))

(defparameter +stream-focus-reading-functions+
  '("lang" "id" "idref" "element-with-id" "key" "accumulator-before"
    "accumulator-after" "current" "generate-id")
  "Functions that read the focus at any arity (F&O 3.1: fn:lang($t) and
   fn:id($a) test the context node; XSLT 3.0: key($k, $v) searches its
   tree, the accumulator functions read the context node).
   %STREAM-FOCUS-FREE-P refuses a call on one of them (G12, 2026-10-22).")

(defun %stream-stylesheet-function-call-p (ir)
  "Is IR a call on a stylesheet function — no fn:, math:, map:, array: or
   xs: name, resolved as the analysis resolves it (SA-RESOLVE-FUNCTION)?
   Its body reads no focus of the caller's: XSLT 3.0 §10.3.3 Function
   Result, `Within the sequence constructor, the focus is initially
   absent'; XSLT 3.0 §5.3.3.1 Maintaining Position: the Focus, `When a
   stylesheet function is called, the focus within the body of the
   function is initially absent'. So such a call reads the caller's focus
   only through its arguments (internal record of 2026-12-03 H2: `ITEM[position() ne
   f:f-001()]' took the whole-document snapshot as `positional predicate',
   su-unclassified-001)."
  (and (consp ir) (xeval:call-ir-p ir)
       (xeval::%qfunc-head-p (xeval:call-name ir))
       (null (xeval::%usage-prefix (xeval:call-name ir)))
       (not (xeval::%xsd-constructor-head-p (xeval:call-name ir)))
       (sa-resolve-function (xeval:call-name ir) (length (xeval:call-args ir)))
       t))

(defun %stream-focus-free-p (ir)
  "Does IR read nothing of the focus but its position: no `.', no axis
   step, no leading `/', no named function reference (which may capture
   the focus), no zero-argument call but fn:position, fn:true and
   fn:false (a zero-argument call is where an implicit `.' hides:
   name(), string()), no call on +STREAM-FOCUS-READING-FUNCTIONS+?
   A call on a stylesheet function reads the focus only through its
   arguments, at any arity (%STREAM-STYLESHEET-FUNCTION-CALL-P, internal record of 2026-12-03
   H2). Conservative: a NO may be wrong, a YES is sound. Read through
   %STREAM-OPAQUE-IR-P: a sequence type holds names, no expression."
  (cond ((%stream-opaque-ir-p ir) t)
        ((not (consp ir)) t)
        ((or (equal ir '(:context-item))
             (member (car ir) xeval::+axis-heads+)
             (member (car ir) '(:root :named-fn-ref)))
         nil)
        ((xeval:call-ir-p ir)
         (let ((name (xeval:call-name ir)) (args (xeval:call-args ir)))
           (and (not (and (stringp name) (member name +stream-focus-reading-functions+ :test #'string=)))
                (or args (and (stringp name) (member name '("position" "true" "false") :test #'string=))
                    (%stream-stylesheet-function-call-p ir))
                (every #'%stream-focus-free-p args))))
        (t (every #'%stream-focus-free-p (cdr ir)))))

(defun %stream-outer-focus-free-p (ir)
  "Does IR read nothing of the focus it is evaluated under — no `.', axis
   step, `/', named function reference, zero-argument call but fn:true and
   fn:false (fn:position and fn:last read it too), no call on
   +STREAM-FOCUS-READING-FUNCTIONS+ — looking only where that focus
   reaches? A simple map's later operands, a filter's predicates and a
   path's later steps have their own focus (XPath 3.1 §3.15 Simple map
   operator, XPath 3.1 §3.2.1 Filter Expressions, XPath 3.1 §3.3.1.1 Path
   operator), so only the first operand, the base, the first step is read
   (`tokenize($x) ! xs:decimal(.)' reads none of it). Conservative as
   %STREAM-FOCUS-FREE-P: a NO may be wrong, a YES is sound."
  (cond ((%stream-opaque-ir-p ir) t)
        ((not (consp ir)) t)
        ((member (car ir) '(:simple-map :filter :path)) (%stream-outer-focus-free-p (second ir)))
        ((or (equal ir '(:context-item))
             (member (car ir) xeval::+axis-heads+)
             (member (car ir) '(:root :named-fn-ref)))
         nil)
        ((xeval:call-ir-p ir)
         (let ((name (xeval:call-name ir)) (args (xeval:call-args ir)))
           (and (not (and (stringp name) (member name +stream-focus-reading-functions+ :test #'string=)))
                (or args (and (stringp name) (member name '("true" "false") :test #'string=)))
                (every #'%stream-outer-focus-free-p args))))
        (t (every #'%stream-outer-focus-free-p (cdr ir)))))

(defun %stream-position-only-predicate-p (pred)
  "Is PRED, a predicate of a filter over a walked kernel, one whose value
   depends on the focus only through its position — reading no item
   (%STREAM-FOCUS-FREE-P), grounded and motionless by the typing kernel
   and free of fn:last (%STREAM-GROUNDED-OPERAND-P), and no postfix
   lookup? Then the filter's consumer decides it with the delivery count
   as the position (%STREAM-FILTERED-CONSUMER), whatever the delivered
   item has become under its usage, the context size unknown: XPath 3.1
   §3.2.1 Filter Expressions gives the inner focus `The context position
   is the position of the context item within the input sequence'.
   `(K, $x)[position() mod 2 = 0]' was `positional predicate on a
   filter', the whole-document snapshot (G12, 2026-10-22)."
  (and (consp pred)
       (not (eq (car pred) :lookup-op))
       (%stream-focus-free-p pred)
       (%stream-grounded-operand-p pred)))

(defun %stream-set-kernel-index (ir &optional climbing-ok)
  "The 0-based index of the operand of IR, an intersect, an except or a
   union, that the walk takes as its kernel, when the OTHER operand is
   %STREAM-GROUNDED-OPERAND-P and the walk takes this one
   (STREAM-KERNEL-UNSUPPORTED is NIL, CLIMBING-OK passed on); else NIL.
   XSLT 3.0 §19.8.8.4 Streamability of union, intersect, and except
   Expressions: `If either of the two operands is grounded and motionless,
   then the posture and sweep of the other operand' (G11, 2026-10-22;
   the union, G16). %STREAM-SET-CONSUMER says what the walk delivers."
  (when (and (consp ir) (member (car ir) '(:intersect :except :union)) (= (length ir) 3))
    (let ((k (cond ((%stream-grounded-operand-p (third ir)) 0)
                   ((%stream-grounded-operand-p (second ir)) 1))))
      (and k
           (null (stream-kernel-unsupported (nth (1+ k) ir) climbing-ok))
           k))))

(defun %stream-set-branch-steps (b)
  "The axis steps of B, one operand of a set operator over two kernels,
   when the walk takes it as a BRANCH of one walker (%STREAM-SET-KERNELS-P):
   a path or an axis step, stamps peeled, that STREAM-KERNEL-UNSUPPORTED
   admits, with at least one step after a leading `.' or `/' and every step
   a child, descendant, descendant-or-self, self or attribute step — no
   climbing step, no expression step; else NIL."
  (let ((b (%stream-unwrap b)))
    (when (and (consp b)
               (or (eq (car b) :path) (member (car b) xeval::+axis-heads+))
               (null (stream-kernel-unsupported b)))
      (let ((steps (if (eq (car b) :path) (cdr b) (list b))))
        (when (member (first steps) '((:context-item) (:root :node)) :test #'equal)
          (pop steps))
        (and steps
             (every (lambda (s)
                      (and (consp s)
                           (member (car s) '(:child :descendant :descendant-or-self :self :attribute))))
                    steps)
             steps)))))

(defun %stream-set-kernels-p (ir)
  "Is IR, an intersect, an except or a union, one whose BOTH operands are
   kernels the walk takes as branches of ONE walker
   (%STREAM-SET-BRANCH-STEPS)? XSLT 3.0 §19.8.8.4 Streamability of union,
   intersect, and except Expressions: `If the left-hand operand is striding
   or crawling and the right-hand operand is also striding or crawling,
   then crawling and the wider of the sweeps of the two operands', the note
   assuming `an evaluation strategy where both operands are evaluated
   during the same pass of the streamed input document, and the results
   merged'. The walker runs both operands' steps over the one pass and
   decides each node once, by which operands select it (%SW-FINAL): XPath
   3.1 §3.4.2 Combining Node Sequences — the union `all the nodes that
   occur in either of the operands', intersect `all the nodes that occur
   in both operands', except `all the nodes that occur in the first
   operand but not in the second operand'. A node selected by both is one
   node, delivered once, in document order (G20, 2026-10-24: until then
   `shape union' or `no single consuming kernel under union (path*
   path*)', the whole-document snapshot)."
  (and (consp ir) (member (car ir) '(:intersect :except :union)) (= (length ir) 3)
       (%stream-set-branch-steps (second ir))
       (%stream-set-branch-steps (third ir))
       t))

(defun %stream-climbing-set-p (ir &optional climbing-ok)
  "Is IR, an intersect, an except or a union, one whose BOTH operands are
   climbing paths P / C [/ @A] (%STREAM-CLIMB-SPLIT) with each prefix P a
   branch the walker takes (%STREAM-SET-BRANCH-STEPS), and each operand
   ending in an attribute step or CLIMBING-OK (its open ancestors only
   inspected where they stand)? XSLT 3.0 §19.8.8.4 Streamability of union,
   intersect, and except Expressions: `If both operands are climbing, then
   climbing and and the wider of the sweeps of the two operands'; an
   attribute step after the climb is striding (XSLT 3.0 §19.8.8.8). The
   prefixes are one walker's two branches, the climbs one consumer's
   (%STREAM-CLIMBING-SET-CONSUMER, G21, 2026-10-24: until then `no single
   consuming kernel under union (path* path*)' and its kin, or `shape
   simple-map', the whole-document snapshot)."
  (and (consp ir) (member (car ir) '(:intersect :except :union)) (= (length ir) 3)
       (every (lambda (o)
                (multiple-value-bind (prefix climb tail) (%stream-climb-split (%stream-unwrap o))
                  (declare (ignore climb))
                  (and prefix (or tail climbing-ok)
                       (%stream-set-branch-steps prefix))))
              (cdr ir))
       t))

(defun %stream-if-kernel-index (ir &optional climbing-ok)
  "The 0-based index of the branch of IR, `if (C) then A else B', that the
   walk takes as its kernel — 0 for A, 1 for B — when C and the OTHER
   branch are %STREAM-GROUNDED-OPERAND-P, this one is not, and the walk
   takes it (STREAM-KERNEL-UNSUPPORTED is NIL, CLIMBING-OK passed on);
   else NIL. XPath 3.1 §3.12 Conditional Expressions: `If the effective
   boolean value of the test expression is true, the value of the then-
   expression is returned. If the effective boolean value of the test
   expression is false, the value of the else-expression is returned.'
   XSLT 3.0 §19.8.8.3 Streamability of if expressions: `The usage of C is
   inspection, while the usage of T and E is transmission. Operands T and
   E form a choice operand group' — a grounded, motionless C decided once
   before the walk, and a grounded other branch, leave the posture and
   sweep to the kernel branch. %STREAM-IF-CONSUMER says what the walk delivers
   (G17, 2026-10-23: until then `shape if' or `usage navigation of a
   kernel under if', the whole-document snapshot)."
  (when (and (consp ir) (eq (car ir) :if) (= (length ir) 4)
             (%stream-grounded-operand-p (second ir)))
    (let ((k (cond ((and (%stream-grounded-operand-p (fourth ir))
                         (not (%stream-grounded-operand-p (third ir))))
                    0)
                   ((and (%stream-grounded-operand-p (third ir))
                         (not (%stream-grounded-operand-p (fourth ir))))
                    1))))
      (and k
           (null (stream-kernel-unsupported (nth (+ 2 k) ir) climbing-ok))
           k))))

(defun %stream-if-kernels-p (ir &optional climbing-ok)
  "Is IR, `if (C) then A else B', a conditional whose BOTH branches are
   kernels the walk takes (neither %STREAM-GROUNDED-OPERAND-P,
   STREAM-KERNEL-UNSUPPORTED NIL for each, CLIMBING-OK passed on) under a
   grounded, motionless C? XSLT 3.0 §19.8.8.3 Streamability of if
   expressions: `Operands T and E form a choice operand group, meaning that
   they can both consume the input stream, provided they have consistent
   posture.' C is decided once before the walk (%STREAM-IF-TEST) and only
   the branch it chooses is walked (%STREAM-BESIDE-CHAIN); what the walk's
   analysis asks of a kernel — striding, a leaf, transmitting, copying —
   holds of the conditional when it holds of both branches (G19,
   2026-10-24: until then `shape if' or `no single consuming kernel under
   if', the whole-document snapshot)."
  (and (consp ir) (eq (car ir) :if) (= (length ir) 4)
       (%stream-grounded-operand-p (second ir))
       (notany #'%stream-grounded-operand-p (cddr ir))
       (every (lambda (b) (null (stream-kernel-unsupported b climbing-ok))) (cddr ir))
       t))

(defun %stream-if-test (condition ctx)
  "CONDITION's effective boolean value in CTX, decided by the evaluator's
   own (`if (C) then 1 else ()', so FORG0006 is its own): once, before the
   walk (G17, G19)."
  (and (select-items-list (eval-xpath-in-context (list :if condition '(:number 1) '(:sequence)) ctx))
       t))

(defun %stream-if-consumer (condition index other fn ctx)
  "(values CONSUMER FINISH USAGE-P) for a walked conditional
   (%STREAM-IF-KERNEL-INDEX) whose kernel is branch INDEX: CONDITION is
   decided once in CTX now, by the evaluator's own effective boolean value
   (`if (C) then 1 else ()', so FORG0006 is its own). When it chooses the
   kernel, each delivery goes to FN (USAGE-P true: the kernel is walked
   under its parent's usage); else the kernel is only inspected and
   dropped, and OTHER, the grounded branch, evaluated now, delivered after
   the walk (G17, 2026-10-23)."
  (let* ((test (%stream-if-test condition ctx))
         (keep (if test (zerop index) (= index 1)))
         (gs (and (not keep) (select-items-list (eval-xpath-in-context other ctx))))
         (out 0))
    (values (if keep
                (lambda (item pos) (declare (ignore pos)) (funcall fn item (incf out)))
                (lambda (item pos) (declare (ignore item pos)) nil))
            (lambda () (dolist (g gs) (funcall fn g (incf out))))
            keep)))

(defun %stream-union-consumer (grounded fn ctx copies-p)
  "(values CONSUMER FINISH) for a walked K union G or G union K
   (%STREAM-SET-KERNEL-INDEX): GROUNDED, G, evaluated once in CTX now as
   `() union G' — its nodes deduplicated in document order, and its
   XPTY0004 for an item that is no node the evaluator's own. XPath 3.1
   §3.4.2 Combining Node Sequences: `The union and | operators are
   equivalent. They take two node sequences as operands and return a
   sequence containing all the nodes that occur in either of the
   operands.' No node of G is in the streamed document (XSLT 3.0 §19.7),
   so none is one of K's; G's nodes go to FN on either side of K's
   deliveries by the order of distinct trees the engine keeps everywhere
   (NAV:DOCUMENT-ORDER-LESSP against the streamed context node: creation
   order, XDM 3.1 §2.4 Document Order: `The relative order of nodes in
   distinct trees is stable but implementation-dependent') — those before
   the streamed document before K's first delivery (or at the end when K
   delivers none), the rest after its last, renumbered with K's. When K
   delivers fn:copy-of's copies (COPIES-P, %STREAM-KERNEL-COPIES-P) each is
   a tree made during the walk, after G was evaluated, so all of G comes
   first (sx-union-102: `copy-of(…) union $insertion'). G16, 2026-10-23:
   until then `shape union' or `usage navigation of a kernel under
   union', the whole-document snapshot."
  (let* ((gs (select-items-list (eval-xpath-in-context (list :union '(:sequence) grounded) ctx)))
         (node (transform-context-context-node ctx))
         (pre (if copies-p gs (remove-if-not (lambda (g) (nav:document-order-lessp g node)) gs)))
         (post (if copies-p '() (remove-if (lambda (g) (nav:document-order-lessp g node)) gs)))
         (out 0) (started nil))
    (flet ((pass (item) (funcall fn item (incf out)))
           (start () (unless started (setf started t) (mapc (lambda (g) (funcall fn g (incf out))) pre))))
      (values (lambda (item pos) (declare (ignore pos)) (start) (pass item))
              (lambda () (start) (mapc #'pass post))))))

(defun %stream-set-consumer (op index grounded fn ctx &optional copies-p)
  "(values CONSUMER FINISH USAGE-P) for a walked intersect or except
   (%STREAM-SET-KERNEL-INDEX) whose kernel is operand INDEX and whose other
   operand GROUNDED is evaluated once in CTX now. XPath 3.1 §3.4.2
   Combining Node Sequences: `The intersect operator takes two node
   sequences as operands and returns a sequence containing all the nodes
   that occur in both operands. The except operator takes two node
   sequences as operands and returns a sequence containing all the nodes
   that occur in the first operand but not in the second operand.' A
   grounded operand holds no node of the streamed document (XSLT 3.0
   §19.7 Grounded Consuming Constructs: `A construct is grounded if the
   items it delivers do not include nodes from a streamed document'), so
   no node is in both: K except G is K's deliveries, each passed to FN
   as it comes (USAGE-P true: the kernel is walked under its parent's
   usage); K intersect G and G intersect K are empty and G except K is G
   — G's nodes deduplicated in document order, delivered after the walk.
   GROUNDED is evaluated through the tree evaluator as `G except ()' (or
   `() except G'), so its type error, XPTY0004 for an item that is no
   node, is the evaluator's own (G11, 2026-10-22). K union G and G union
   K are K's deliveries with G's nodes around them (%STREAM-UNION-CONSUMER,
   G16)."
  (when (eq op :union)
    (return-from %stream-set-consumer
      (multiple-value-bind (consumer finish) (%stream-union-consumer grounded fn ctx copies-p)
        (values consumer finish t))))
  (let* ((kernel-first (zerop index))
         (keep (and (eq op :except) kernel-first))
         (gs (select-items-list
              (eval-xpath-in-context (if (and (eq op :except) (not kernel-first))
                                         (list :except grounded '(:sequence))
                                         (list op '(:sequence) grounded))
                                     ctx)))
         (out 0))
    (values (if keep
                (lambda (item pos) (declare (ignore pos)) (funcall fn item (incf out)))
                (lambda (item pos) (declare (ignore item pos)) nil))
            (lambda () (dolist (g gs) (funcall fn g (incf out))))
            keep)))

(defun %stream-map-kernel-operand-p (s maps)
  "Is MAPS, the right-hand operands of a simple map over S, ONE operand E1
   that is itself a kernel over each item — striding and consuming by the
   typing kernel (XSLT 3.0 §19.8.8.7 Streamability of Simple Mapping
   Expressions: `The posture of the expression is the posture of the
   right-hand operand, assessed with a context posture and type set to the
   posture and type of the left-hand operand'), a shape the walk takes,
   free of fn:last and the namespace axis — with S and E1 both free of a
   descendant step, since each is walked under transmission and a
   transmitted item's nested matches would be hidden? Then E1 is walked
   over each open item of S (%STREAM-NESTED-MAP-CONSUMER, G9, 2026-10-22);
   until then such a map was `shape simple-map', the whole-document
   snapshot (`ITEM[1] ! (*, $insertion)')."
  (and maps (null (rest maps))
       (let ((e (first maps)))
         (and (not (%stream-ir-calls-p e "last"))
              (not (%stream-ir-calls-p e :namespace))
              ;; typed crawling too: a union of child paths of one length
              ;; the typing kernel calls crawling (XSLT 3.0 §19.8.8.4) is
              ;; striding by the walk's own analysis, required below (M1)
              (multiple-value-bind (posture sweep) (%stream-map-operand-type e :striding)
                (and (member posture '(:striding :crawling)) (eq sweep :consuming)))
              (%stream-striding-kernel-p s)
              (%stream-striding-kernel-p e)
              (null (stream-kernel-unsupported e))))))

(defun %stream-typed-value-call-p (e)
  "Is E, a simple map's first right-hand operand, a function of its
   context item's TYPED VALUE alone — fn:data(.), fn:number(.) or an
   xs: constructor function on `.' (the zero-argument data() and number()
   written so by %STREAM-NORMALIZE-FOCUS-CALLS)? Each atomizes its
   argument: XPath 3.1 §3.1.5.2 Function Conversion Rules (`Atomization is
   applied to the given value') for fn:number and a constructor, whose
   parameter is atomic; F&O 3.1 §2.4 fn:data returns `the result of
   atomizing a sequence'. So E1 on the item equals E1 on the item's
   atomized value, which the walk delivers under :ABSORPTION for nested
   matches too (internal record of 2026-12-02 H5)."
  (let ((e (%stream-unwrap e)))
    (and (consp e) (xeval:call-ir-p e)
         (= 1 (length (xeval:call-args e)))
         (equal (mapcar #'%stream-unwrap (xeval:call-args e)) '((:context-item)))
         (or (xeval::%call-named-p e "data" :arity 1)
             (xeval::%call-named-p e "number" :arity 1)
             (xeval::%xsd-constructor-head-p (xeval:call-name e)))
         t)))

(defun %stream-absorbed-map-p (s maps)
  "Is `S ! E1 ! … ! En' a map whose E1 reads only its item's typed value
   (%STREAM-TYPED-VALUE-CALL-P) over an S whose items may nest — neither
   striding nor leaves? S is then walked under :ABSORPTION and E1 applied
   to each atomized item (%STREAM-ABSORBED-MAP-CONSUMER), where handing
   each item over open would hide the matches inside it. Until internal record of 2026-12-02
   H5 `//PRICE/data(.)' was `a consuming expression step data', the
   whole-document snapshot."
  (and maps (%stream-typed-value-call-p (first maps))
       (not (%stream-striding-kernel-p s))
       (not (%stream-leaf-kernel-p s))))

(defun %stream-map-unsupported (ir &optional climbing-ok)
  "NIL when IR, a simple map `S ! E1 ! … ! En', is one the walk evaluates
   (%STREAM-MAPPED-CONSUMER); else `shape simple-map', the reason it had
   when no map was walked (2026-10-21). S must be a kernel the walk takes;
   every Ei grounded, and free of fn:last at its own focus
   (%STREAM-READS-CONTEXT-SIZE-P, S1) — XPath 3.1 §3.15 Simple map
   operator (!) gives Ei `the length of S as the context size', which a
   stream knows only at its end; E1 motionless, or consuming when S is
   striding (%STREAM-STRIDING-KERNEL-P: a consumer reading an item's
   subtree would hide a crawling S's nested matches) or its items are
   leaves, which nest nothing (%STREAM-LEAF-KERNEL-P, G10); E2 … En motionless,
   being evaluated over E1's grounded results — and so typed under a
   GROUNDED context, the posture of their left-hand operand (XSLT 3.0
   §19.8.8.7; until G4, 2026-10-21, under a striding one, which called
   `. < 1000' after `data(.)' consuming). An Ei may take the namespace
   axis since G23 (2026-10-25). One E1 that is
   itself a kernel over each item is walked too
   (%STREAM-MAP-KERNEL-OPERAND-P, G9). E1 is typed under a grounded
   context too when S delivers copies (%STREAM-KERNEL-COPIES-P: fn:copy-of,
   fn:snapshot), its items being no streamed nodes (XSLT 3.0 §19.7) — so
   `snapshot(K) ! ancestor::node()' navigates the snapshot (S1,
   2026-10-24). Each operand is typed under the posture and type of the
   one before it, and may deliver streamed nodes where they stand
   (%STREAM-MAP-OPERANDS-OK-P, G22) — under CLIMBING-OK, nodes with
   children too (G26)."
  (multiple-value-bind (s maps) (%stream-map-split ir)
    (unless (and maps
                 ;; a motionless E1 reads each item where it stands (S
                 ;; walked under inspection): S may climb (G6)
                 (null (stream-kernel-unsupported
                        s (eq (nth-value 1 (%stream-map-operand-type (first maps))) :motionless)))
                 (or (%stream-map-kernel-operand-p s maps)
                     (%stream-map-operands-ok-p s maps climbing-ok)))
      "shape simple-map")))

(defun %stream-map-operands-ok-p (s maps &optional climbing-ok)
  "Are MAPS, the right-hand operands E1 … En of a simple map over the
   kernel S, ones %STREAM-MAPPED-CONSUMER evaluates at each open item?
   XSLT 3.0 §19.8.8.7 Streamability of Simple Mapping Expressions: `The
   posture of the expression is the posture of the right-hand operand,
   assessed with a context posture and type set to the posture and type
   of the left-hand operand' — so E1 is typed under S's posture and
   U-type (grounded when S delivers copies or atomic values), each later
   Ei under the one before it (until G22, 2026-10-25, E1 under a striding
   context of any kind and every later Ei under a grounded one). Each Ei
   free of fn:last at its own focus (%STREAM-READS-CONTEXT-SIZE-P, S1),
   and either motionless — grounded, or
   streamed nodes reached where the item stands (climbing: its ancestors;
   striding: its or their attributes) — or, as E1, consuming and grounded
   over a striding S or one whose items are leaves (G10). The map's
   result is grounded, or nodes with no children (XSLT 3.0 §19.8.1: `the
   entire subtree of nodes such as text nodes is available without
   reading further data from the input stream'), never an open ancestor
   read after the item has moved on — unless CLIMBING-OK says the parent
   only inspects each item where it stands (XSLT 3.0 §19.8.1's table: a
   climbing operand under inspection keeps its sweep; G26). The namespace axis is read from the
   start tag: refused here until G23 (2026-10-25), from when a streamed
   element's namespace nodes had no order key and sorting those of two
   elements asked the root for its children (sf-count-006 raised,
   2026-10-21; the key is DOM::%STREAM-NAMESPACE-ORDER-KEY since intel-sf
   S2, XDM 3.1 §2.4 Document Order)."
  (multiple-value-bind (s-posture s-sweep s-u) (%stream-map-operand-type s)
    (declare (ignore s-sweep))
    (let* ((grounded-s (or (%stream-kernel-copies-p s) (eq s-posture :grounded)))
           (posture (if grounded-s :grounded :striding))
           (kinds (if (and s-u (not grounded-s)) s-u xeval::+node-kinds+))
           (first-p t) (last :grounded) (last-u nil))
      (dolist (e maps (or (eq last :grounded) climbing-ok
                          (and last-u (not (xeval::u-has-children-p last-u)))))
        (multiple-value-bind (p sweep u) (%stream-map-operand-type e posture kinds)
          (unless (and (not (%stream-reads-context-size-p e))
                       (or (and (eq sweep :motionless) (member p '(:grounded :climbing :striding)))
                           (and first-p (eq p :grounded) (eq sweep :consuming)
                                (or (%stream-striding-kernel-p s) (%stream-leaf-kernel-p s)
                                    ;; read from the atomized item, S walked
                                    ;; under absorption, nested matches and
                                    ;; all (internal record of 2026-12-02 H5)
                                    (%stream-typed-value-call-p e)))))
            (return nil))
          (setf first-p nil last p last-u u
                posture p
                kinds (if (or (eq p :grounded) (null u)) xeval::+node-kinds+ u)))))))

(defun %stream-kernel-transmits-p (kernel usage)
  "Does KERNEL, its results used under USAGE, read an item's subtree in
   its own consumer (%STREAM-WALKER-CHAIN) — a simple map whose first
   right-hand operand consumes, an fn:outermost under any usage but
   :INSPECTION? Such a kernel needs its pass to itself: a second walker
   in the same pass could not see what that consumer read."
  (let ((k (%stream-unwrap kernel)))
    (cond ((not (consp k)) nil)
          ;; fn:copy-of's copies, mapped or not, are grounded: nothing is
          ;; handed over open (internal record of 2026-12-02 H2)
          ((%stream-kernel-copies-p k) nil)
          ((eq (car k) :filter) (%stream-kernel-transmits-p (second k) usage))
          ;; S absorbed, E1 on the atomized items (internal record of 2026-12-02 H5)
          ((and (eq (car k) :simple-map)
                (multiple-value-call #'%stream-absorbed-map-p (%stream-map-split k)))
           nil)
          ((eq (car k) :simple-map)
           (multiple-value-bind (s maps) (%stream-map-split k)
             (declare (ignore s))
             (eq (nth-value 1 (%stream-map-operand-type (first maps))) :consuming)))
          ((equal (%stream-sequence-function k) "outermost") (not (eq usage :inspection)))
          ((%stream-inserts-kernel k) (%stream-kernel-transmits-p (%stream-inserts-kernel k) usage))
          ((%stream-sequence-function k)
           (%stream-kernel-transmits-p (first (xeval:call-args k)) usage))
          ((%stream-comma-kernel-index k)
           (%stream-kernel-transmits-p (nth (%stream-comma-kernel-index k) (cdr k)) usage))
          ((%stream-set-kernel-index k)
           (%stream-kernel-transmits-p (nth (1+ (%stream-set-kernel-index k)) k) usage))
          ((%stream-if-kernel-index k)
           (%stream-kernel-transmits-p (nth (+ 2 (%stream-if-kernel-index k)) k) usage))
          ;; two kernel branches (G19): when either might
          ((%stream-if-kernels-p k t)
           (or (%stream-kernel-transmits-p (third k) usage) (%stream-kernel-transmits-p (fourth k) usage)))
          ;; treat as hands each item over open but under :INSPECTION (G15)
          ((%stream-treat-operand k t) (not (eq usage :inspection)))
          (t nil))))

(defparameter +stream-beyond-subtree-functions+
  '("root" "path" "generate-id" "base-uri" "document-uri" "lang" "id" "idref"
    "element-with-id" "accumulator-before" "accumulator-after" "position" "last"
    "copy-of" "snapshot" "unparsed-entity-uri" "unparsed-entity-public-id" "current"
    "current-group" "current-grouping-key" "current-merge-group" "current-merge-key")
  "fn: functions whose answer on a node is not a function of the node's
   subtree alone — they read its ancestors, its document, its identity,
   its accumulator values or the focus's position — or that copy it
   (a copy of a copy answers accumulator-before through two origins).
   %STREAM-SUBTREE-ONLY-P refuses them (internal record of 2026-12-02 H2).")

(defun %stream-subtree-only-p (e)
  "Does E, a simple map's right-hand operand, read its context item only
   DOWNWARD — child, descendant, descendant-or-self, self, attribute and
   namespace steps, `.', variables, and fn: or xs: calls on those, none of
   +STREAM-BEYOND-SUBTREE-FUNCTIONS+ — with no `/', no upward or sideways
   axis, no node identity or order comparison (is, <<, >>, union,
   intersect, except), no stylesheet function, function item or dynamic
   call? E then answers on a copy of the item what it answers on the item:
   XSLT 3.0 §18.3 fn:copy-of copies `with copy-namespaces set to yes,
   copy-accumulators set to yes, and validation set to preserve', so the
   subtree, its in-scope namespaces and its type annotations are the
   original's (internal record of 2026-12-02 H2, the tee)."
  (labels ((ok (x)
             (cond ((not (consp x)) t)
                   ((member (car x) '(:parent :ancestor :ancestor-or-self :following-sibling
                                      :preceding-sibling :following :preceding :root
                                      :is :precedes :follows :union :intersect :except
                                      :named-fn-ref :inline-fn :dynamic-call))
                    nil)
                   ((xeval:call-ir-p x)
                    (let ((head (xeval:call-name x)))
                      (and (or (xeval::%xsd-constructor-head-p head)
                               (and (equal (xeval::%usage-prefix head) "fn")
                                    (not (member (xeval::%fn-local-name head)
                                                 +stream-beyond-subtree-functions+
                                                 :test #'string=))))
                           (every #'ok (xeval:call-args x)))))
                   (t (loop for tail on x
                            always (or (not (consp tail)) (ok (car tail))))))))
    (ok (%stream-unwrap e))))

(defun %stream-plain-path-p (s)
  "Is S, stamps peeled, an axis step or a path of axis steps (a leading
   `/' allowed): every predicate decided in a step as its node is matched,
   no filter after the steps? (internal record of 2026-12-02 H2)"
  (let ((s (%stream-unwrap s)))
    (and (consp s)
         (if (eq (car s) :path)
             (loop for step in (cdr s)
                   for first = t then nil
                   always (and (consp step)
                               (or (member (car step) xeval::+axis-heads+)
                                   (and first (eq (car step) :root)))))
             (member (car s) xeval::+axis-heads+))
         t)))

(defun %stream-tee-outermost (s usage)
  "(:STREAM-OUTERMOST P) for S, fn:outermost(P) under absorption or copy
   with P a plain path (%STREAM-PLAIN-PATH-P), else NIL — see
   %STREAM-TEE-KERNEL (internal record of 2026-12-02 H2)."
  (and (member usage '(:absorption :copy))
       (equal (%stream-sequence-function s) "outermost")
       (%stream-plain-path-p (first (xeval:call-args s)))
       (list :stream-outermost (first (xeval:call-args s)))))

(defun %stream-tee-copied-map (k)
  "copy-of(S) ! E1 … ! En for K, the simple map S ! E1 … ! En whose Ei
   each read their item only downward (%STREAM-SUBTREE-ONLY-P), a leading
   `! copy-of()' folded into the copy-of and an fn:outermost S walked as
   %STREAM-TEE-OUTERMOST under :COPY — else NIL. See %STREAM-TEE-KERNEL
   (internal record of 2026-12-02 H2)."
  (multiple-value-bind (s maps) (%stream-map-split k)
    (let* ((e1 (%stream-unwrap (first maps)))
           (rest (if (and (eq (%stream-fn-copy-kind e1) :copy-of)
                          (or (null (xeval:call-args e1))
                              (equal (mapcar #'%stream-unwrap (xeval:call-args e1)) '((:context-item)))))
                     (rest maps)
                     maps)))
      (when (every #'%stream-subtree-only-p rest)
        (let ((acc (xeval:make-call-ir "copy-of" (or (%stream-tee-outermost s :copy) s))))
          (dolist (e rest acc)
            (setf acc (list :simple-map acc e))))))))

(defun %stream-tee-kernel (kernel usage)
  "A kernel equal in value to KERNEL, its results used under USAGE, that
   does not transmit (%STREAM-KERNEL-TRANSMITS-P), so that it can share
   one pass with other kernels (STREAM-PRECOMPUTE) — or NIL. Two
   identities (internal record of 2026-12-02 H2, the tee):
     S ! copy-of()  is copy-of(S): XSLT 3.0 §18.3 fn:copy-of, `copy-of($input)
                    is equivalent to $input ! internal:copy-item(.)';
     S ! E1 … ! En  each Ei reading its item only downward
                    (%STREAM-SUBTREE-ONLY-P) is copy-of(S) ! E1 … ! En:
                    XPath 3.1 §3.15 Simple map operator applies E1 to each
                    item of S in order, and E1 answers on fn:copy-of's copy
                    what it answers on the item;
     outermost(S)   under absorption or copy, S a path whose predicates are
                    decided in its steps, is (:STREAM-OUTERMOST S): S walked
                    under that usage, a match below an open match of the
                    same walker not delivered (%SW-ENTER) — F&O 3.1 §13.9
                    fn:outermost returns
                    `every node within the sequence that does not have
                    another node within the sequence as an ancestor', and
                    in document order a walker's open captures are its
                    matches above the node.
   An fn:outermost at a map's base is rewritten under :COPY, the usage
   fn:copy-of's walk gives it."
  (let* ((k (%stream-unwrap kernel))
         (new (if (and (consp k) (eq (car k) :simple-map))
                  (%stream-tee-copied-map k)
                  (%stream-tee-outermost k usage))))
    (and new (not (%stream-kernel-transmits-p new usage)) new)))

(defun %stream-kernel-shape-reason (kernel &optional climbing-ok)
  "STREAM-KERNEL-UNSUPPORTED's answer for a KERNEL that is no path,
   filter or step: a simple map is walked item by item when
   %STREAM-MAP-UNSUPPORTED admits it, a filter-category call or
   fn:outermost when %STREAM-SEQUENCE-UNSUPPORTED does (2026-10-21); any
   other shape is `shape HEAD'. Its own function to keep the caller under
   the CC ratchet."
  (cond ((and (consp kernel) (eq (car kernel) :simple-map))
         (%stream-map-unsupported kernel climbing-ok))
        ;; insert-before(G, P, K) (G18)
        ((%stream-inserts-kernel kernel climbing-ok) nil)
        ((%stream-sequence-function kernel)
         (%stream-sequence-unsupported kernel climbing-ok))
        ;; a comma around one kernel (G5); a set operator beside a
        ;; grounded operand (G11)
        ((%stream-comma-kernel-index kernel climbing-ok) nil)
        ((%stream-set-kernel-index kernel climbing-ok) nil)
        ;; a set operator over two kernels, one walker (G20)
        ((%stream-set-kernels-p kernel) nil)
        ;; over two climbing operands (G21)
        ((%stream-climbing-set-p kernel climbing-ok) nil)
        ;; a conditional with one kernel branch (G17)
        ((%stream-if-kernel-index kernel climbing-ok) nil)
        ;; a conditional with two kernel branches (G19)
        ((%stream-if-kernels-p kernel climbing-ok) nil)
        ;; fn:copy-of over a kernel the walk takes (G13): its argument's
        ;; reason, never a climbing one — an open ancestor cannot be copied
        ((%stream-copy-of-arg kernel)
         (stream-kernel-unsupported (%stream-copy-of-arg kernel)))
        ;; treat as over a kernel the walk takes (G15)
        ((%stream-treat-operand kernel climbing-ok) nil)
        (t (format nil "shape ~a" (ir-label kernel)))))

(defun stream-kernel-unsupported (kernel &optional climbing-ok)
  "NIL when KERNEL is a shape STREAM-WALK evaluates; else the reason.
   CLIMBING-OK: KERNEL's results are only inspected where they stand (a
   simple map's left operand under a motionless first operand), so a
   path ending in a climbing step may deliver the open ancestors
   themselves (%STREAM-CLIMBING-PATH-P, G6)."
  (labels ((step-reason (step &optional last-p nested-p)
             (cond ((and last-p (%stream-expression-step-p step))
                    ;; a trailing EXPRESSION step — `x/(if … then @a else @b)',
                    ;; `x/string(@a)' — is evaluated per selected node by
                    ;; the tree evaluator, so it must not move
                    (unless (eq (%stream-step-sweep step) :motionless)
                      (format nil "a consuming expression step ~a" (ir-label step))))
                   ((not (and (consp step) (member (first step) xeval::+axis-heads+)))
                    (format nil "step ~a" (ir-label step)))
                   ((not (member (first step) '(:child :descendant :descendant-or-self
                                                :self :attribute)))
                    (format nil "~(~a~) axis" (first step)))
                   ((and (eq (first step) :attribute) (not last-p))
                    "steps after an attribute step")
                   ((notevery (lambda (p) (%stream-step-predicate-ok-p step p nested-p)) (cddr step))
                    "positional predicate")
                   (t nil))))
    (setf kernel (%stream-unwrap kernel))
    (cond ((equal kernel '(:context-item)) nil)
          ((and (consp kernel) (eq (car kernel) :filter))
           (%stream-filter-unsupported kernel climbing-ok))
          ((and (consp kernel) (member (car kernel) xeval::+axis-heads+))
           (step-reason kernel t))
          ((and (consp kernel) (eq (car kernel) :path))
           (%stream-path-unsupported kernel #'step-reason climbing-ok))
          (t (%stream-kernel-shape-reason kernel climbing-ok)))))

(defun %stream-filter-unsupported (filter climbing-ok)
  "STREAM-KERNEL-UNSUPPORTED's answer for FILTER: its base's, when its
   predicates are positional-by-count, non-positional or position-only
   (G12); a filter of a filter is not walked. A postfix lookup among the
   postfixes is no predicate and is named as itself — the normalizer
   rewrites `[…]?*' (%STREAM-SQUARE-LOOKUP-SEQUENCE), so what reaches here
   is a lookup by key or over another base (A1, 2026-10-25: until then
   `positional predicate on a filter'). Split out of its caller to keep
   that under the CC ratchet."
  (let ((base (%stream-unwrap (second filter))))
    (cond ((and (consp base) (eq (car base) :filter)) "a filter of a filter")
          ((some (lambda (p) (and (consp p) (eq (car p) :lookup-op))) (cddr filter))
           "a postfix lookup on a filter")
          ((some (lambda (p) (not (or (not (eq (%stream-position-predicate-value p 1) :unknown))
                                      (pattern-predicate-non-positional-p p)
                                      (%stream-position-only-predicate-p p))))
                 (cddr filter))
           "positional predicate on a filter")
          (t (stream-kernel-unsupported base climbing-ok)))))

(defun %stream-path-unsupported (path step-reason climbing-ok)
  "STREAM-KERNEL-UNSUPPORTED's answer for PATH: NIL for a climbing path
   the walk takes (%STREAM-CLIMBING-PATH-P, G6), else each step's
   STEP-REASON, the last one's as the last. Split out of its caller to
   keep that under the CC ratchet (G6, 2026-10-21)."
  (if (%stream-climbing-path-p path climbing-ok)
      nil
      (let ((steps (cdr path)))
        (when (equal (first steps) '(:context-item)) (pop steps))
        ;; A ROOTED path is admitted here: STREAM-WALK answers it from
        ;; the document node when that IS the context, and refuses it
        ;; by name otherwise — a subtree snapshot could not evaluate
        ;; it, so it must never reach the degrade.
        (when (equal (first steps) '(:root :node)) (pop steps))
        ;; NESTED-P: a descendant step came before (P3)
        (cond ((null steps) nil)
              (t (loop for (step . more) on steps
                       for nested-p = nil then (or nested-p (%stream-descendant-step-p prev))
                       for prev = step
                       thereis (funcall step-reason step (null more) nested-p)))))))

(defun %stream-climb-split (path)
  "(values PREFIX CLIMB TAIL) when PATH is P / C [/ @A]: ONE climbing step
   C — parent, ancestor or ancestor-or-self — with no predicate, after a
   prefix P holding at least one axis step and ending in no attribute
   step, and then nothing or ONE attribute step with no predicate (TAIL,
   or NIL); else NIL. XSLT 3.0 §19.4 Determining the Posture of a
   Construct: climbing `streamed nodes … reached by navigating the parent,
   ancestor[-or-self], attribute, and/or namespace axes from the node at
   the current streaming position' (G6, 2026-10-21)."
  (when (and (consp path) (eq (car path) :path))
    (let* ((steps (cdr path))
           (j (position-if (lambda (s) (and (consp s) (member (car s) '(:parent :ancestor :ancestor-or-self))))
                           steps))
           (prefix (and j (subseq steps 0 j)))
           (climb (and j (nth j steps)))
           (tail (and j (nthcdr (1+ j) steps)))
           (axis-steps (remove-if (lambda (s) (member s '((:context-item) (:root :node)) :test #'equal))
                                  prefix)))
      (when (and climb (= (length climb) 2)
                 axis-steps
                 (every (lambda (s) (and (consp s) (member (car s) xeval::+axis-heads+)
                                         (not (member (car s) '(:parent :ancestor :ancestor-or-self)))))
                        axis-steps)
                 (not (eq (car (car (last prefix))) :attribute))
                 (or (null tail)
                     (and (null (cdr tail)) (consp (car tail))
                          (eq (car (car tail)) :attribute) (= (length (car tail)) 2))))
        (values (cons :path prefix) climb (car tail))))))

(defun %stream-climbing-path-p (path climbing-ok)
  "Does the walk take PATH as a climbing path (%STREAM-CLIMB-SPLIT): its
   prefix a path the walk takes, and an attribute step after the climb —
   so what it delivers are attributes, read where they stand — or none
   when CLIMBING-OK says its results are only inspected? XSLT 3.0
   §19.8.8.8 Streamability of Path Expressions: `../@status is striding,
   because a parent axis step evaluated with striding context posture
   creates a new climbing posture, and an attribute axis step evaluated
   with climbing context posture creates a new striding posture'."
  (multiple-value-bind (prefix climb tail) (%stream-climb-split path)
    (declare (ignore climb))
    (and prefix (or tail climbing-ok)
         (null (stream-kernel-unsupported prefix))
         t)))

(defstruct (stream-kernel-plan (:conc-name sk-))
  "FOLD: how the parent takes the kernel's values as they arrive
   (%STREAM-KERNEL-FOLD), FOLDED the parent with the kernel replaced by
   VAR, in the stamps above it (what a :COMPACT fold evaluates per
   chunk; %STREAM-RESTAMPED-NODE) — for an :INSTANCE-OF fold, `$VAR
   instance of T' for one item (G7) — OUTER the whole
   expression with the PARENT replaced by VAR (what a :COUNT or :AVG fold
   binds its value to) — G2, 2026-10-21. For a :FOLD-LEFT fold (L1,
   2026-10-25) FOLDED is the parent with the kernel replaced by VAR and
   $zero by ACCUMULATOR, ZERO the $zero argument in the parent's stamps.
   PEEKS: the expression calls fn:has-children, which the door asks of the
   context node before the walk (internal record of 2026-12-02 H6)."
  kernel parent index usage rewritten var reason stamps fold folded outer
  accumulator zero peeks)

(defun %sk-walk-kernel (plan)
  "PLAN's kernel as the WALKER must see it: re-wrapped in the static-
   context stamps FIND-STREAM-KERNEL crossed on the way down to it
   (outermost first), which MAKE-STREAM-WALKER peels and binds. The bare
   SK-KERNEL stays the EQ identity %STREAM-REWRITE-IR splices by."
  (let ((k (sk-kernel plan)))
    (dolist (st (reverse (sk-stamps plan)) k)
      (setf k (list (first st) (second st) k)))))

(defvar *stream-kernel-plans* (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "IR object -> its STREAM-KERNEL-PLAN. A property of the IR.")

(defun %stream-rewrite-ir (ir kernel var)
  "IR with the (EQ) KERNEL replaced by a reference to VAR."
  (labels ((rw (x) (cond ((eq x kernel) (list :variable var))
                         ((consp x) (cons (rw (car x)) (rw (cdr x))))
                         (t x))))
    (rw ir)))

(defun %stream-restamped-node (ir node expr)
  "EXPR wrapped in the static-context stamps (+STREAM-STAMP-HEADS+) found
   on the path from IR down to its (EQ) sub-form NODE, outermost first:
   what NODE's static context is, for EXPR evaluated without the rest of
   IR — a :COMPACT fold's parent (%STREAM-KERNEL-FOLD), whose default
   collation decides fn:min and fn:max over strings (G2, 2026-10-21)."
  (labels ((path (x stamps)
             (cond ((eq x node) (return-from %stream-restamped-node
                                  (reduce (lambda (stamp inner) (append (butlast stamp) (list inner)))
                                          (reverse stamps) :from-end t :initial-value expr)))
                   ((consp x)
                    (let ((stamps (if (member (car x) +stream-stamp-heads+) (cons x stamps) stamps)))
                      (loop for k on (cdr x) while (consp k) do (path (car k) stamps)))))))
    (path ir '())
    expr))

(defun %stream-accumulator-after-p (ir)
  "Does IR call fn:accumulator-after anywhere? The one built-in whose
   consumption is of the focus rather than of an operand."
  (labels ((call-p (head)
             (or (and (stringp head) (string= head "accumulator-after"))
                 (and (consp head) (eq (car head) :qfunc)
                      (equal (third head) "accumulator-after"))))
           (walk (x)
             (and (consp x)
                  (or (and (xeval:call-ir-p x) (call-p (xeval:call-name x)))
                      (some #'walk (cdr x))))))
    (walk ir)))

(defun %stream-kernel-fold (parent index)
  "How PARENT, a call whose INDEX-th argument is the kernel, takes the
   kernel's values AS THEY ARRIVE rather than collected (G2, 2026-10-21;
   XSLT 3.0 §19.10 Streamability Guarantees: memory \"for practical
   purposes independent of the size of the source document\"), or NIL:
     :COMPACT  fn:sum, fn:min, fn:max, fn:string-join — F(S) is F((F(S1),
               S2)) for any non-empty prefix S1: F&O 3.1 §14.4.5 fn:sum
               adds the values together, F&O 3.1 §14.4.3 fn:max and
               F&O 3.1 §14.4.4 fn:min take the greatest and least after one
               type promotion (the promoted type of a prefix's winner joins
               the rest's), and F&O 3.1 §5.4.2 fn:string-join puts the
               separator between adjacent items, so a prefix's joined
               string is one item of the rest;
     :FIRST    fn:exists, fn:empty — only the first item decides (F&O 3.1
               §14.1.2 fn:exists, F&O 3.1 §14.1.1 fn:empty);
     :COUNT    fn:count — the number of items (F&O 3.1 §14.4.1 fn:count);
     :AVG      fn:avg — F&O 3.1 §14.4.2 fn:avg: \"sum($arg) div
               count($arg)\", a running total and a count
               (FN::AVG-FOLD, FN::AVG-OF-TOTAL: fn:avg's own owners);
     :FOLD-LEFT fn:fold-left — F&O 3.1 §16.2.3 fn:fold-left: `if
               (fn:empty($seq)) then $zero else fn:fold-left(fn:tail($seq),
               $f($zero, fn:head($seq)), $f)', so fold-left((S1, S2), $zero,
               $f) is fold-left(S2, fold-left(S1, $zero, $f), $f): each
               chunk folded into one accumulator, bound in $zero's place
               (L1, 2026-10-25). Only when $zero and $f read no variable
               (%STREAM-CLOSED-ARGUMENT-P): a chunk is the parent evaluated
               alone, as for :COMPACT.
   The kernel is the call's FIRST argument; any other is motionless (the
   kernel is the one consuming operand). And one that is no call:
     :INSTANCE-OF  `X instance of T occ' — every item matches T, the count
               fits occ (%STREAM-INSTANCE-OF-FOLD-P; G7)."
  (when (%stream-instance-of-fold-p parent index)
    (return-from %stream-kernel-fold :instance-of))
  (when (and parent (eql index 1) (xeval:call-ir-p parent))
    (let* ((head (xeval:call-name parent))
           (local (xeval::%fn-local-name head))
           (arity (length (xeval:call-args parent))))
      (when (equal (xeval::%usage-prefix head) "fn")
        (cond ((and (member local '("sum" "min" "max" "string-join") :test #'equal)
                    (<= 1 arity 2)
                    ;; a :COMPACT chunk is the PARENT evaluated alone: an
                    ;; argument read from a binding around it (`let $sep
                    ;; := … return string-join(…, $sep)') would be unbound
                    ;; there, so only a literal second argument compacts
                    (every (lambda (a) (and (consp a) (member (car a) '(:literal :number))))
                           (rest (xeval:call-args parent))))
               :compact)
              ((and (equal local "fold-left") (= arity 3)
                    (every #'%stream-closed-argument-p (rest (xeval:call-args parent))))
               :fold-left)
              ((/= arity 1) nil)
              ((member local '("exists" "empty") :test #'equal) :first)
              ((equal local "count") :count)
              ((equal local "avg") :avg))))))

(defun %stream-closed-argument-p (a)
  "Is A, a further argument of a folded call, one that reads no variable
   — a string or numeric literal, or a named function reference (XPath
   3.1 §3.1.6 Named Function References: the function is found in the
   static context)? Such an argument has the same value when its call is
   evaluated alone, without the bindings around it (L1)."
  (and (consp a) (member (car a) '(:literal :number :named-fn-ref)) t))

(defun %stream-document-element-test-p (seq-type)
  "Is SEQ-TYPE's item type a document test holding an element or
   schema-element test — `document-node(element(x))'? XSLT 3.0 §19.8.8.5
   gives `X instance of' such a type absorption: the processor reads the
   document to decide it."
  (let ((item (second seq-type)))
    (and (consp item) (eq (car item) :kind-test) (eq (second item) :document-node)
         (consp (third item)) (eq (car (third item)) :kind-test)
         (member (second (third item)) '(:element :schema-element))
         t)))

(defun %stream-instance-of-fold-p (parent index)
  "Does PARENT, `X instance of T occ' with the kernel X (INDEX 1), fold —
   T neither empty-sequence() nor a document test holding an element test
   (G7, 2026-10-21)? XSLT 3.0 §19.8.8.5 Streamability of instance of
   Expressions gives X inspection usage; the value is true when every
   item matches T and the count fits occ, so each item is checked as it
   arrives and the count judged at the end."
  (and (consp parent) (eq (car parent) :instance-of) (eql index 1)
       (consp (third parent)) (eq (car (third parent)) :seq-type)
       (not (equal (second (third parent)) '(:kind-test :empty-sequence)))
       (not (%stream-document-element-test-p (third parent)))))

(defun %stream-occurrence-fits-p (occ count)
  "Does COUNT items fit the occurrence indicator OCC — `*', `+', `?', or
   none (exactly one)? XPath 3.1 §2.5.5 SequenceType Matching."
  (case occ
    (:* t)
    (:+ (>= count 1))
    (:? (<= count 1))
    (t (= count 1))))

(defconstant +stream-fold-chunk+ 1024
  "The deliveries a :COMPACT or :AVG fold (%STREAM-SPLICE-CONSUMER) holds
   before it folds them: a constant, so what the fold holds is bounded,
   and large enough that a sequence of fewer items is evaluated exactly
   as it was collected (G2, 2026-10-21).")

(defun %stream-delivery-count (item)
  "The number of items one delivery carries: an absorbed list-typed node
   delivers its atomized values as a list."
  (if (or (listp item) (seq:xpath-range-p item))
      (length (select-items-list item))
      1))

(defun %stream-splice-consumer (plan node ctx)
  "(values CONSUMER FINISH) for PLAN's kernel over NODE: CONSUMER takes
   each delivery (ITEM POSITION) as the walk produces it, FINISH answers
   the expression's value — %STREAM-SPLICE's, through the fold PLAN's
   parent admits (%STREAM-KERNEL-FOLD), so what is held is a chunk, a
   count or a total rather than every value. No fold: the values are
   collected and spliced, as before G2 (2026-10-21). The one owner of
   how a kernel's values reach its parent, for the expression door and
   the fan-out."
  (let ((acc '()) (n 0) (total nil) (count 0)
        (var (sk-var plan)))
    (labels ((push-item (item pos)
               (declare (ignore pos))
               (push item acc)
               (incf n))
             (spliced () (%stream-splice plan (nreverse acc) node ctx))
             (outer (value) (%stream-splice-eval (sk-outer plan) var value node ctx))
             (avg-step ()
               ;; flattened: an absorbed list-typed node delivers its
               ;; values as one list (XSLT30TS streamable-038)
               (when acc
                 (multiple-value-bind (tl c)
                     (cl-xml-vocabularies/fn::avg-fold (mapcan #'select-items-list (nreverse acc)) total)
                   (setf total tl acc '() n 0)
                   (incf count c)))))
      (ecase (sk-fold plan)
        ((nil) (values #'push-item #'spliced))
        (:compact
         (values (lambda (item pos)
                   (push-item item pos)
                   (when (>= n +stream-fold-chunk+)
                     (setf acc (list (%stream-splice-eval (sk-folded plan) var
                                                          (%stream-items-value (nreverse acc))
                                                          node ctx))
                           n 1)))
                 #'spliced))
        (:first
         (values (lambda (item pos)
                   (when (and (null acc) (plusp (%stream-delivery-count item)))
                     (push-item item pos)))
                 #'spliced))
        (:count
         (values (lambda (item pos)
                   (declare (ignore pos))
                   (incf count (%stream-delivery-count item)))
                 (lambda () (outer count))))
        (:instance-of
         ;; each item checked against T alone (SK-FOLDED: `$v instance of
         ;; T', in the stamps above the parent) as it arrives; the count
         ;; judged against the occurrence at the end (G7)
         (let ((ok t))
           (values (lambda (item pos)
                     (declare (ignore pos))
                     (dolist (i (select-items-list item))
                       (incf count)
                       (when (and ok (not (xpath-truthy-p
                                           (%stream-splice-eval (sk-folded plan) var i node ctx))))
                         (setf ok nil))))
                   (lambda ()
                     (outer (xt:xpath-bool
                             (and ok (%stream-occurrence-fits-p
                                      (third (third (sk-parent plan))) count))))))))
        (:fold-left
         ;; one accumulator, $zero's value first; each full chunk folded
         ;; into it by the parent alone (SK-FOLDED), the rest at the end
         ;; — an empty kernel leaves $zero (L1)
         (let* ((so-far (%stream-splice-eval (sk-zero plan) var nil node ctx))
                (fold-chunk (lambda ()
                              (setf so-far (%stream-splice-eval
                                            (sk-folded plan) var (%stream-items-value (nreverse acc))
                                            node ctx (list (cons (sk-accumulator plan) so-far)))
                                    acc '() n 0))))
           (values (lambda (item pos)
                     (push-item item pos)
                     (when (>= n +stream-fold-chunk+) (funcall fold-chunk)))
                   (lambda ()
                     (when acc (funcall fold-chunk))
                     (outer so-far)))))
        (:avg
         (values (lambda (item pos)
                   (push-item item pos)
                   (when (>= n +stream-fold-chunk+) (avg-step)))
                 (lambda ()
                   (avg-step)
                   (outer (and (plusp count)
                               (cl-xml-vocabularies/fn::avg-of-total total count))))))))))

(defun %stream-inspects-in-place-p (parent index)
  "Does PARENT take its INDEX-th operand's items where they stand — so the
   kernel there may deliver open ancestors, CLIMBING-OK (G6)? A fold that
   reads each item as it arrives (%STREAM-KERNEL-FOLD: instance of,
   fn:count, fn:exists, fn:empty), or an if's condition, whose effective
   boolean value for a node reads nothing of it (XPath 3.1 §2.4.3: `If its
   operand is a sequence whose first item is a node, fn:boolean returns
   true'). XSLT 3.0 §19.8.1's table gives a climbing operand under
   inspection usage its own sweep (G26, 2026-10-25). Any other inspecting
   parent keeps the snapshot: fn:has-children, read after the walk, would
   ask a node that has moved on."
  (or (and (member (%stream-kernel-fold parent index) '(:instance-of :count :first)) t)
      (and (consp parent) (eq (car parent) :if) (eql index 1))))

(defun %stream-plan-usage (kernel parent index ctx)
  "The usage the expression door walks KERNEL under, PARENT's INDEX-th
   operand: the usage PARENT gives it (STREAM-KERNEL-USAGE), unless that
   is one the door does not stream and KERNEL's posture is grounded —
   then :COPY, whose effect (%STREAM-USAGE-CONSUMER) touches only an open
   streamed node, which a grounded kernel never delivers, so its atomic
   values and copies reach PARENT as they are. XSLT 3.0 §19.8.1 General
   Rules for Streamability: `If P is grounded, then S′ is S' — the usage
   is read only for an operand that is not grounded; and XSLT 3.0 §19.7
   Grounded Consuming Constructs: `A construct is grounded if the items
   it delivers do not include nodes from a streamed document'. Until L1
   (2026-10-25) `fold-left(PAGES/data(), 0, f:add#2)' took the
   whole-document snapshot as `usage navigation of a kernel under
   fold-left' (XSLT 3.0 §19.8.9's row fn:fold-left(N, A, I))."
  (let ((usage (stream-kernel-usage parent index)))
    (if (and (not (member usage '(:absorption :inspection :copy)))
             (eq (stream-posture kernel ctx) :grounded))
        :copy
        usage)))

(defun stream-kernel-plan (ir ctx)
  (or (gethash ir *stream-kernel-plans*)
      (setf (gethash ir *stream-kernel-plans*)
            (let ((ir* (%stream-normalize-focus-calls (%stream-self-copies ir))))
              (multiple-value-bind (kernel parent index stamps) (find-stream-kernel ir* ctx)
                (let ((reason (and kernel (stream-kernel-unsupported
                                           kernel (%stream-inspects-in-place-p parent index)))))
                  (cond ((and (null kernel) (%stream-accumulator-after-p ir*))
                         ;; fn:accumulator-after consumes through the FOCUS
                         ;; (§19.8.9.1): no operand is the kernel; the door
                         ;; drains the context node (its tap steps the
                         ;; accumulator) and the tree evaluator reads the value
                         (make-stream-kernel-plan :kernel :drain))
                        ((null kernel)
                         (make-stream-kernel-plan
                          :reason (format nil "no single consuming kernel under ~a ~a"
                                          (ir-label (%stream-unwrap ir))
                                          ;; the operands' heads: which of them consume
                                          (let ((inner (%stream-unwrap ir)))
                                            (if (consp inner)
                                                (mapcar (lambda (k)
                                                          (format nil "~a~:[~;*~]" (ir-label k)
                                                                  (and (consp k) (eq (stream-sweep k ctx) :consuming))))
                                                        (cdr inner))
                                                "")))))
                        (reason (make-stream-kernel-plan :reason reason))
                        (t (let ((var (make-symbol "STREAM-KERNEL"))
                                 (acc (make-symbol "STREAM-ACCUMULATOR"))
                                 (fold (%stream-kernel-fold parent index)))
                             (make-stream-kernel-plan
                              :kernel kernel :parent parent :index index :stamps stamps
                              :peeks (%stream-ir-mentions-p
                                      ir* (lambda (x) (%stream-call-named-p x "has-children")))
                              :usage (and parent (%stream-plan-usage kernel parent index ctx))
                              :rewritten (and parent (%stream-rewrite-ir ir* kernel var))
                              :var var :fold fold :accumulator (and (eq fold :fold-left) acc)
                              :zero (and (eq fold :fold-left)
                                         (%stream-restamped-node ir* parent (second (xeval:call-args parent))))
                              :folded (case fold
                                        (:compact
                                         (%stream-restamped-node ir* parent
                                                                 (%stream-rewrite-ir parent kernel var)))
                                        ;; the kernel's chunk, the accumulator as $zero (L1)
                                        (:fold-left
                                         (%stream-restamped-node
                                          ir* parent
                                          (xeval:make-call-ir (xeval:call-name parent)
                                                              (list :variable var)
                                                              (list :variable acc)
                                                              (third (xeval:call-args parent)))))
                                        ;; one item against the type alone (G7)
                                        (:instance-of
                                         (%stream-restamped-node
                                          ir* parent
                                          (list :instance-of (list :variable var)
                                                (list :seq-type (second (third parent)))))))
                              :outer (and (member fold '(:count :avg :instance-of :fold-left))
                                          (%stream-rewrite-ir ir* parent var))))))))))))

(defun %stream-counted-range (p)
  "(A . B) when P is `position() = a to b' for INTEGER literals a and b —
   the range %STREAM-POSITION-PREDICATE-VALUE decides by count as a
   membership test (XPath 3.1 §3.7.2 General Comparisons) — else NIL.
   Only integer bounds: `to' converts each operand as an argument of type
   xs:integer? (XPath 3.1 §3.4.1 Constructing Sequences), so 1.5 or 1e0
   is XPTY0004 there, and the evaluator, which owns that judgment (and
   the coercion of spec:xpath-40#id-range-expressions “Range
   Expressions”), is asked. Only `=': under `eq' a range of more than one
   item is XPTY0004 (XPath 3.1 §3.7.1 Value Comparisons), not a
   membership. Until internal record of 2026-11-22 the door took any CL number, and `eq', and
   a streamed `*[position() = 1.5 to 3]' selected two elements."
  (let ((range (and (consp p) (= (length p) 3) (eq (car p) :=)
                    (xeval::%call-named-p (second p) "position")
                    (third p))))
    (and (consp range) (eq (car range) :to) (= (length range) 3)
         (consp (second range)) (eq (car (second range)) :number) (integerp (second (second range)))
         (consp (third range)) (eq (car (third range)) :number) (integerp (second (third range)))
         (cons (second (second range)) (second (third range))))))

;;; ------------------------------------------------------------------
;;; The walk: a path over the stream, delivering in document order
;;; ------------------------------------------------------------------

(defun %stream-position-predicate-value (pred count)
  "PRED's truth at position COUNT when PRED is a positional shape the
   walk decides by counting — a numeric literal, `position() OP n', `n OP
   position()', `position() = a to b' for integer literals a and b,
   `and'/`or' over those — else :UNKNOWN (the caller then evaluates it on
   the candidate with the count as its position, so the evaluator judges
   every shape this does not take)."
  (labels ((position-p (x) (xeval::%call-named-p x "position"))
           (num (x) (and (consp x) (eq (car x) :number) (numberp (second x)) (second x)))
           (cmp (op a b)
             (case op
               ((:= :eq) (= a b)) ((:!= :ne) (/= a b))
               ((:< :lt) (< a b)) ((:<= :le) (<= a b))
               ((:> :gt) (> a b)) ((:>= :ge) (>= a b))
               (t :unknown)))
           (walk (p)
             (cond ((num p) (= count (num p)))
                   ((not (consp p)) :unknown)
                   ((and (member (car p) '(:and :or)) (= (length p) 3))
                    (let ((a (walk (second p))) (b (walk (third p))))
                      (cond ((or (eq a :unknown) (eq b :unknown)) :unknown)
                            ((eq (car p) :and) (and a b))
                            (t (or a b)))))
                   ;; `position() = a to b' for integer literals — a
                   ;; membership test (%STREAM-COUNTED-RANGE, internal record of 2026-11-22)
                   ((%stream-counted-range p)
                    (let ((range (%stream-counted-range p)))
                      (<= (car range) count (cdr range))))
                   ((and (= (length p) 3) (position-p (second p)) (num (third p)))
                    (cmp (car p) count (num (third p))))
                   ((and (= (length p) 3) (num (second p)) (position-p (third p)))
                    (cmp (car p) (num (second p)) count))
                   (t :unknown))))
    (walk pred)))

(defun %stream-descendant-step-p (step)
  (and (consp step) (member (first step) '(:descendant :descendant-or-self)) t))

(defun %stream-step-counted-p (step nested-p)
  "Are STEP's positions ones the walker counts — a child or an attribute
   step's per parent, a self step's (its one node is position 1), or a
   descendant step's per activation (%SW-ADVANCE resets its counters) when
   no descendant step comes before it (NESTED-P NIL), so its contexts lie
   at one depth, disjoint subtrees read one after another? After one they
   may nest (`//t/descendant::t[1]'), which the walker's merged fronts
   cannot tell apart (P3, 2026-10-24: until then a descendant step counted
   per parent, and `a/descendant::t[2]' streamed the second t of ITS
   parent)."
  (and (consp step)
       (or (member (first step) '(:child :attribute :self))
           (and (%stream-descendant-step-p step) (not nested-p)))
       t))

(defun %stream-step-position-only-p (step pred &optional nested-p)
  "Is PRED, a predicate of STEP, one whose value depends on the focus only
   through its position (%STREAM-POSITION-ONLY-PREDICATE-P: no item read,
   grounded, motionless, no fn:last), on a step whose positions the walker
   counts (%STREAM-STEP-COUNTED-P)? The walker then decides it with its
   own counter as the position, the size unknown (%SW-PREDS-OK). XPath 3.1
   §3.3.3 Predicates within Steps: `For the purpose of evaluating the
   context position within a predicate, the input sequence is considered
   to be sorted as follows: into document order if the predicate is in a
   forward-axis step' (P2, 2026-10-24: until then `positional predicate',
   the whole-document snapshot; P3 took a later predicate too, once each
   predicate kept its own count)."
  (and (%stream-step-counted-p step nested-p)
       (%stream-position-only-predicate-p pred)))

(defun %stream-motionless-positional-predicate-p (pred)
  "Is PRED, a predicate of a counted step, one the walker decides on the
   open candidate with its own count as the position: a call on
   fn:position in it (so %STREAM-STEP-POSITIONAL-P gives the step the
   counters it reads; a predicate positional only by its numeric value
   keeps the refusal), typed motionless
   with a streamed element as its focus (%STREAM-STEP-SWEEP, the typing
   kernel), free of fn:last (the size is not known) and no postfix
   lookup? XSLT 3.0 §19.8.8.9 Streamability of Axis Steps asks a
   predicate to be motionless, not position-free, and XPath 3.1 §3.3.3
   Predicates within Steps gives it the candidate and its position in the
   step's input — what %SW-PREDS-OK hands %STREAM-EVAL-PREDICATE.
   `section[position() = 1 and sf:inspection(.) = false()]' was
   `positional predicate', the whole-document snapshot (function-5013,
   internal record of 2026-12-03 H5)."
  (and (consp pred)
       (not (eq (car pred) :lookup-op))
       (%stream-ir-calls-p pred "position")
       (not (%stream-ir-calls-p pred "last"))
       (eq (%stream-step-sweep pred) :motionless)))

(defun %stream-step-predicate-ok-p (step pred nested-p)
  "Does the walk decide PRED, a predicate of the axis step STEP: one that
   cannot read the position, or one that reads it — a value known from the
   position alone, a position-only shape, or a motionless predicate that
   reads the candidate too (%STREAM-MOTIONLESS-POSITIONAL-PREDICATE-P,
   internal record of 2026-12-03 H5) — on a step whose positions the walker counts
   (%STREAM-STEP-COUNTED-P, NESTED-P passed on, P3)?"
  (or (pattern-predicate-non-positional-p pred)
      (and (%stream-step-counted-p step nested-p)
           (or (not (eq (%stream-position-predicate-value pred 1) :unknown))
               (%stream-position-only-predicate-p pred)
               (%stream-motionless-positional-predicate-p pred)))))

(defun %stream-step-positional-p (step)
  (and (not (%stream-expression-step-p step))
       (some (lambda (p) (or (not (eq (%stream-position-predicate-value p 1) :unknown))
                             (%stream-step-position-only-p step p)
                             ;; its counters are what the predicate reads
                             ;; as its position (internal record of 2026-12-03 H5)
                             (%stream-motionless-positional-predicate-p p)))
             (cddr step))))

(defun %stream-eval-predicate (pred item env position size)
  "A non-positional predicate of the kernel, evaluated on ITEM by the
   tree evaluator. fn:current() inside a select expression's predicate
   is the INSTRUCTION's current item (XSLT 3.0 §20.4.1) — the pinned
   one — where the pattern matcher's EVAL-PREDICATE-ON-NODE defaults to
   the node under test; `*[.. is current()]' was false for every child
   until the pin was passed through (sf-current-002, 2026-09-09).
   A dynamic error RAISES: this is an expression's predicate, not a
   pattern's. EVAL-PREDICATE-ON-NODE, the pattern matcher's, makes one `no
   match' (XSLT 3.0 §5.5.4 Errors in Patterns), and through it
   `count(a/t[@v le 3])' over untyped attributes streamed to 0 where the
   tree route raised XPTY0004 (P1, 2026-10-24). The truth decision is the
   evaluator's (XEVAL:PREDICATE-VALUE-SELECTS-P), as there."
  (let ((current (or (cl-xml-vocabularies/fn:xpath-runtime-xslt-current-node
                      cl-xml-vocabularies/fn:*xpath-runtime*)
                     *matching-item*)))
    (cl-xml-vocabularies/fn:with-xpath-context
        (:context-item item
         :context-position position
         :context-size size
         :xslt-current-node (or current item))
      (xeval:predicate-value-selects-p
       (xeval:eval-xpath-ir pred (if env
                                     (xeval:env-with-context-item env item)
                                     (xeval:make-environment :context-item item)))
       position))))

(defun %stream-filtered-consumer (fn filter-preds env)
  "FN behind a FILTER's predicates, over every delivery in order: a
   positional predicate decides by its own count, any other on the item
   (motionless, by the tree evaluator); what passes is renumbered for FN.
   `(E)[p1][p2]' — the base is walked, this sees each result. Each
   predicate's position is the count of the deliveries the predicates
   before it kept, as %SW-PREDS-OK counts a step's (P3): XPath 3.1 §3.2.1
   Filter Expressions filters `the items returned by the base expression
   … applying the predicate to each item in turn', each predicate over
   the one before's result. Until internal record of 2026-12-02 one count, the base's, served
   every predicate, and `tail(P)[position() mod 2 = 0]' — merged into one
   filter (%STREAM-MERGED-FILTER) — kept the base's even positions."
  (let ((counts (make-array (length filter-preds) :initial-element 0)) (passed 0))
    (lambda (item pos)
      (declare (ignore pos))
      (when (loop for p in filter-preds
                  for j from 0
                  always (let* ((n (incf (aref counts j)))
                                (v (%stream-position-predicate-value p n)))
                           (if (eq v :unknown)
                               (%stream-eval-predicate p item env n -1)
                               v)))
        (funcall fn item (incf passed))))))

(defun %stream-mapped-consumer (fn maps ctx)
  "FN behind a simple map's right-hand operands MAPS, (E1 … En) — XPath
   3.1 §3.15 Simple map operator (!): each item of S `serves in turn to
   provide an inner focus (the item as the context item, its position in
   S as the context position …)' for E1, and the results are concatenated
   in order. Each delivery is E1's focus, its delivery count the position
   — on the OPEN node, so a consuming E1 reads the item's subtree through
   the doors (EVAL-XPATH-IN-CONTEXT), a motionless one answers from the
   open frame; each of E1's items is then in turn E2's focus, and so on,
   every stage numbering its own results for the next. The context size is
   the stream's, unknown (-1): fn:last was refused (%STREAM-MAP-UNSUPPORTED)."
  (if (null maps)
      fn
      (let ((next (%stream-mapped-consumer fn (rest maps) ctx))
            (e (first maps))
            (n 0))
        (lambda (item pos)
          (dolist (v (select-items-list
                      (eval-xpath-in-context e (establish-focus ctx item :position pos :size -1))))
            (funcall next v (incf n)))))))

(defun %stream-nested-map-consumer (e fn ctx)
  "FN behind `S ! E', E one right-hand operand that is itself a kernel over
   each item (%STREAM-MAP-KERNEL-OPERAND-P): each item of S arrives OPEN
   and E is walked over it as a kernel of its own (STREAM-WALK under
   :TRANSMISSION, the item as E's focus and its delivery count the
   position), E's deliveries handed to FN open, numbered across the items.
   XPath 3.1 §3.15 Simple map operator (!): `These sequences are
   concatenated and returned. The returned sequence preserves the
   orderings within and among the subsequences generated by the
   evaluations of E2' — one walk per item, in S's order. An item that is
   no open node (read already) has E evaluated over it as before
   (G9, 2026-10-22)."
  (let ((n 0))
    (flet ((pass (v pos)
             (declare (ignore pos))
             (funcall fn v (incf n))))
      (lambda (item pos)
        (let ((focus (establish-focus ctx item :position pos :size -1)))
          (if (nav:stream-node-open-p item)
              (stream-walk e item focus :transmission #'pass)
              (dolist (v (select-items-list (eval-xpath-in-context e focus)))
                (pass v nil))))))))

(defun %stream-map-chain-consumer (s maps fn ctx restamp)
  "The consumer S's walk feeds in a simple map `S ! E1 ! … ! En'
   (%STREAM-WALKER-CHAIN): E1 walked over each item when it is itself a
   kernel (%STREAM-NESTED-MAP-CONSUMER, G9), else E1 … En evaluated over
   each (%STREAM-MAPPED-CONSUMER); each operand re-stamped by RESTAMP."
  (if (%stream-map-kernel-operand-p s maps)
      (%stream-nested-map-consumer (funcall restamp (first maps)) fn ctx)
      (%stream-mapped-consumer fn (mapcar restamp maps) ctx)))

(defun %stream-absorbed-map-consumer (maps fn ctx restamp)
  "The consumer an absorbed map's S feeds (%STREAM-ABSORBED-MAP-P): each
   delivery is an item's atomized value; E1 — f(.) for f a function of
   the typed value — is evaluated as f($v) with $v that value, its
   results numbered for E2 … En (%STREAM-MAPPED-CONSUMER), as XPath 3.1
   §3.15 Simple map operator (!) numbers each stage (internal record of 2026-12-02 H5)."
  (let* ((var (make-symbol "STREAM-TYPED-VALUE"))
         (e1 (funcall restamp (xeval:make-call-ir (xeval:call-name (%stream-unwrap (first maps)))
                                                  (list :variable var))))
         (next (%stream-mapped-consumer fn (mapcar restamp (rest maps)) ctx))
         (n 0))
    (lambda (value pos)
      (declare (ignore pos))
      (dolist (v (select-items-list
                  (%stream-splice-eval e1 var value (transform-context-context-node ctx) ctx)))
        (funcall next v (incf n))))))

(defun %stream-piece-copy (node)
  "A grounded piece copy of the OPEN streamed element NODE, its subtree
   read once into it (no ancestors: xsl:copy-of's copy, not fn:snapshot's)."
  (let ((builder (nav:make-piece-builder)))
    (let ((nav:*sink* builder))
      (%stream-sink-open node (nav:in-scope-namespace-bindings node))
      (%stream-sink-subtree node)
      (nav:sink-end-element))
    (find :element (nav:child-nodes (nav:piece-builder-root builder)) :key #'nav:node-type)))

(defun %stream-usage-consumer (fn usage)
  "FN behind USAGE's effect on an item delivered as it is: atomized under
   :ABSORPTION, its string value under :STRING-VALUE (fn:string's operand,
   %STREAM-WALK-USAGE; internal record of 2026-12-05), an open streamed element copied under
   :COPY (each reads its subtree, once), anything else passed on."
  (case usage
    (:absorption (lambda (item pos) (funcall fn (xeval::atomize item) pos)))
    (:string-value (lambda (item pos) (funcall fn (%stream-string-value item) pos)))
    (:copy (lambda (item pos)
             (funcall fn (if (nav:stream-node-open-p item) (%stream-piece-copy item) item) pos)))
    (t fn)))

(defun %stream-outermost-consumer (fn)
  "FN behind fn:outermost (XSLT 3.0 §19.8.9.15 Streamability of the
   outermost Function): an item whose ancestor is the last item passed is
   skipped. Exact over a walk in document order, since the items passed
   are disjoint subtrees and each later one starts after the one before;
   an open node's ancestors are motionless. The ancestor test is
   NAV:ANCESTOR-OR-SELF-P's, the one owner of that walk (a second walk of
   the parent axis is what the M1 derivation-clone audit counts as a
   second ROOT)."
  (let ((last nil) (out 0))
    (lambda (item pos)
      (declare (ignore pos))
      (unless (and last
                   (let ((parent (nav:parent-node item)))
                     (and parent (nav:ancestor-or-self-p parent last))))
        (setf last item)
        (funcall fn item (incf out))))))

(defun %stream-real (ir ctx)
  "IR's value, evaluated once in CTX (motionless), as a Lisp real — an
   xs:decimal or a typed value through XNUM's owners (XNUM-UNWRAP,
   XNUM-REAL-OPERAND), and
   ±INF as the double infinities — or NIL when it is NaN or no number.
   (A decimal read as no number kept nothing for `subsequence(a/t,
   1.5)', 2026-10-21, before the unwrap.)"
  (let ((v (cl-xml-vocabularies/xnum::xnum-real-operand
            (cl-xml-vocabularies/xnum::xnum-unwrap
             (xeval::atomize (first (select-items-list (eval-xpath-in-context ir ctx))))))))
    (case v
      (:+inf host:double-float-positive-infinity)
      (:-inf host:double-float-negative-infinity)
      (t (and (realp v) (not (and (floatp v) (host:float-nan-p v))) v)))))

(defun %stream-position-test (local args ctx)
  "The test on S's delivery count for LOCAL, a function that keeps items
   by position: head 1, tail from 2, remove all but one, unordered and
   outermost's caller all; subsequence F&O's own bounds, `round($start) le
   position() and position() lt round($start) + round($length)' (round by
   fn:round; NaN keeps nothing)."
  (cond
    ((string= local "head") (lambda (pos) (= pos 1)))
    ((string= local "tail") (lambda (pos) (> pos 1)))
    ((string= local "remove")
     (let ((k (%stream-real (first args) ctx))) (lambda (pos) (not (eql pos k)))))
    ((string= local "subsequence")
     (let ((lo (%stream-real (list :call "round" (first args)) ctx))
           (len (and (second args) (%stream-real (list :call "round" (second args)) ctx))))
       (if (or (null lo) (and (second args) (null len)))
           (constantly nil)
           (lambda (pos) (and (>= pos lo) (or (null len) (< pos (+ lo len))))))))
    (t (constantly t))))

(defun %stream-insert-before-consumer (args pass ctx)
  "(values CONSUMER FINISH) for fn:insert-before(S, $position, $inserts):
   the grounded inserts go before the item at $position, before the first
   when it is below 1, after the last (FINISH) when it is past the end."
  (let ((k (or (%stream-real (first args) ctx) 1))
        (inserts (select-items-list (eval-xpath-in-context (second args) ctx)))
        (done nil))
    (flet ((insert () (unless done (setf done t) (mapc pass inserts))))
      (values (lambda (item pos) (when (>= pos k) (insert)) (funcall pass item))
              #'insert))))

(defun %stream-inserts-kernel (ir &optional climbing-ok)
  "K when IR is fn:insert-before(G, P, K) with G and P
   %STREAM-GROUNDED-OPERAND-P and K a kernel the walk takes
   (STREAM-KERNEL-UNSUPPORTED is NIL, CLIMBING-OK passed on); else NIL.
   F&O 3.1 §14.1.5 fn:insert-before: `The value returned by the function
   consists of all items of $target whose index is less than $position,
   followed by all items of $inserts, followed by the remaining elements
   of $target, in that order.' — G's items around K's, as a comma
   puts them (%STREAM-INSERTS-CONSUMER, G18, 2026-10-23: until then `shape
   insert-before' or `usage transmission of a kernel under insert-before',
   the whole-document snapshot; insert-before(K, P, G) is the
   filter-category call, %STREAM-INSERT-BEFORE-CONSUMER)."
  (when (and (equal (%stream-sequence-function ir) "insert-before")
             (%stream-grounded-operand-p (first (xeval:call-args ir)))
             (%stream-grounded-operand-p (second (xeval:call-args ir))))
    (let ((k (third (xeval:call-args ir))))
      (and (not (%stream-grounded-operand-p k))
           (null (stream-kernel-unsupported k climbing-ok))
           k))))

(defun %stream-inserts-consumer (target position fn ctx)
  "(values CONSUMER FINISH) for a walked fn:insert-before(G, P, K)
   (%STREAM-INSERTS-KERNEL): TARGET, G, and POSITION, P, evaluated once in
   CTX now; G's items before P go to FN before K's first delivery (or at
   the end when K delivers none), the rest after its last, renumbered with
   K's. F&O 3.1 §14.1.5's notes: `If $position is less than one (1), the first
   position, the effective value of $position is one (1). If $position is
   greater than the number of items in $target, then the effective value
   of $position is equal to the number of items in $target plus 1.' (G18)"
  (let* ((gs (select-items-list (eval-xpath-in-context target ctx)))
         (p (or (%stream-real position ctx) 1))
         (n (max 0 (min (length gs) (1- (ceiling p)))))
         (pre (subseq gs 0 n))
         (post (nthcdr n gs))
         (out 0) (started nil))
    (flet ((pass (item) (funcall fn item (incf out)))
           (start () (unless started (setf started t) (mapc (lambda (i) (funcall fn i (incf out))) pre))))
      (values (lambda (item pos) (declare (ignore pos)) (start) (pass item))
              (lambda () (start) (mapc #'pass post))))))

(defun %stream-comma-consumer (before after fn ctx)
  "(values CONSUMER FINISH) for a walked comma (A…, K, B…)
   (%STREAM-COMMA-KERNEL-INDEX): BEFORE and AFTER, the grounded operands,
   evaluated once in CTX now; their items go to FN before K's first
   delivery (or at the end when K delivers none) and after its last, in
   operand order, renumbered with K's — XPath 3.1 §3.4.1's concatenation
   `in order' (G5, 2026-10-21)."
  (let ((pre (loop for a in before append (select-items-list (eval-xpath-in-context a ctx))))
        (post (loop for a in after append (select-items-list (eval-xpath-in-context a ctx))))
        (out 0) (started nil))
    (flet ((pass (item) (funcall fn item (incf out)))
           (start () (unless started (setf started t) (mapc (lambda (i) (funcall fn i (incf out))) pre))))
      (values (lambda (item pos) (declare (ignore pos)) (start) (pass item))
              (lambda () (start) (mapc #'pass post))))))

(defun %stream-climb-consumer (climb tail fn ctx restamp)
  "The consumer for a climbing path's prefix matches (%STREAM-CLIMB-SPLIT;
   the node test and TAIL wrapped by RESTAMP in the stamps their name tests
   read): each match M arrives OPEN at its start; the
   nodes CLIMB selects from it — its parent, its ancestors, or those and M
   — that pass CLIMB's node test go to FN outermost first, or with TAIL
   their attributes in their place, each node once. The delivered set is
   pruned to M's own chain at every match: a node no longer open is never
   an ancestor of a later match, so it holds O(depth); and a new ancestor
   of a later match starts after the earlier match, so the results come
   in document order (G6, 2026-10-21). The node test and TAIL are read by
   the tree evaluator on the open node: names and attributes, motionless."
  (let ((test (funcall restamp (list :self (second climb))))
        (tail (and tail (funcall restamp tail)))
        (delivered '()) (out 0))
    (flet ((read-at (ir node)
             (select-items-list (eval-xpath-in-context ir (establish-focus ctx node :position 1 :size -1)))))
      (lambda (m pos)
        (declare (ignore pos))
        (let ((chain (let ((c '()))
                       (loop for a = (nav:parent-node m) then (nav:parent-node a)
                             while a do (push a c))
                       c)))
          (setf delivered (remove-if-not (lambda (d) (or (eq d m) (member d chain :test #'eq)))
                                         delivered))
          (dolist (a (ecase (car climb)
                       (:parent (last chain))
                       (:ancestor chain)
                       (:ancestor-or-self (append chain (list m)))))
            (unless (member a delivered :test #'eq)
              (push a delivered)
              (when (read-at test a)
                (if tail
                    (dolist (att (read-at tail a)) (funcall fn att (incf out)))
                    (funcall fn a (incf out)))))))))))

(defun %stream-set-mask-decision (op flags possible closed)
  "One item of a set operator over two climbing operands: :IN or :OUT once
   every final mask still reachable gives the same answer, else NIL. FLAGS:
   the operands (bit 1 the first, bit 2 the second) whose climbs selected
   it; POSSIBLE: those whose tests admit it, which may still; CLOSED: its
   node has closed, so FLAGS is final. XPath 3.1 §3.4.2 Combining Node
   Sequences: `The union and | operators are equivalent. They take two node
   sequences as operands and return a sequence containing all the nodes
   that occur in either of the operands. The intersect operator takes two
   node sequences as operands and returns a sequence containing all the
   nodes that occur in both operands. The except operator takes two node
   sequences as operands and returns a sequence containing all the nodes
   that occur in the first operand but not in the second operand.' (G21)"
  (let ((answers (loop for f from 0 to 3
                       when (and (= (logand f flags) flags)
                                 (zerop (logandc2 f (logior flags possible)))
                                 (or (not closed) (= f flags)))
                         collect (ecase op
                                   (:union (/= f 0))
                                   (:intersect (= f 3))
                                   (:except (= f 1))))))
    (cond ((every #'identity answers) :in)
          ((notany #'identity answers) :out))))

(defun %stream-climbing-set-consumer (ir fn ctx restamp)
  "(values CONSUMER FINISH) for IR, a set operator over two climbing
   operands (%STREAM-CLIMBING-SET-P), its prefixes one walker's tagged
   branches: CONSUMER takes each match M open at its start with the
   branches that matched it. Every open node of M's chain, and M, is an
   ENTRY #(NODE CLOSED ITEMS), its items #(ITEM POSSIBLE FLAGS DECIDED) —
   the node when an operand without an attribute step admits it by its
   climb's node test, then its attributes an operand's attribute step
   selects, in attribute order, read while it is open (RESTAMP re-wraps
   the tests in the stamps their names read). An operand's climb from M
   (its parent, its ancestors, or those and M) sets its bit on the items
   it admits. An entry no later match's chain holds has closed: its FLAGS
   are final. Items go to FN in start order (no entry starts before one
   kept from an earlier match: an open node that did was on that match's
   chain), up to the first undecided (%STREAM-SET-MASK-DECISION), so the
   result is in document order and each node delivered once. Open entries
   are O(depth); a decided item behind an undecided open one waits for it
   (G21, 2026-10-24). FINISH closes every entry."
  (let ((op (car ir))
        (sides (mapcar (lambda (o)
                         (multiple-value-bind (prefix climb tail) (%stream-climb-split (%stream-unwrap o))
                           (declare (ignore prefix))
                           (list (car climb)
                                 (funcall restamp (list :self (second climb)))
                                 (and tail (funcall restamp tail)))))
                       (cdr ir)))
        (entries '()) (out 0))
    (flet ((emit (item) (funcall fn item (incf out))))
      (values
       (lambda (m pos tags)
         (declare (ignore pos))
         (setf entries (%stream-climbing-set-release
                        op (%stream-climbing-set-match m tags entries sides ctx) #'emit)))
       (lambda ()
         (dolist (e entries) (setf (svref e 1) t))
         (setf entries (%stream-climbing-set-release op entries #'emit)))))))

(defun %stream-climbing-set-items (node sides ctx)
  "NODE's items as %STREAM-CLIMBING-SET-CONSUMER holds them, #(ITEM
   POSSIBLE 0 NIL): NODE itself when an operand without an attribute step
   admits it by its climb's node test, then the attributes an operand's
   attribute step selects, in NODE's attribute order — POSSIBLE the bits (1
   the first operand, 2 the second) of the operands that admit it. SIDES:
   each operand's (CLIMB-AXIS TEST TAIL), read on the open NODE by the
   tree evaluator in CTX (G21)."
  (let ((self 0) (attrs '()))
    (flet ((read-at (e)
             (select-items-list (eval-xpath-in-context e (establish-focus ctx node :position 1 :size -1)))))
      (loop for (nil test tail) in sides
            for bit in '(1 2)
            when (read-at test)
              do (if tail
                     (dolist (a (read-at tail))
                       (let ((x (assoc a attrs :test #'eq)))
                         (if x (setf (cdr x) (logior (cdr x) bit)) (push (cons a bit) attrs))))
                     (setf self (logior self bit)))))
    (append (and (plusp self) (list (vector node self 0 nil)))
            (and attrs
                 (loop for a in (nav:attributes node)
                       for x = (assoc a attrs :test #'eq)
                       when x collect (vector a (cdr x) 0 nil))))))

(defun %stream-climbing-set-match (m tags entries sides ctx)
  "ENTRIES after the match M of the branches TAGS (0 the first operand, 1
   the second): an entry M's chain no longer holds has closed; each node of
   the chain, and M, has an entry, a new one appended (it starts after
   every entry kept); each tagged operand's climb from M sets its bit on
   the items it admits (G21)."
  (let* ((chain (let ((c '()))
                  (loop for a = (nav:parent-node m) then (nav:parent-node a)
                        while a do (push a c))
                  c))
         (path (append chain (list m))))
    (flet ((entry (node) (find node entries :key (lambda (e) (svref e 0)) :test #'eq)))
      (dolist (e entries)
        (unless (member (svref e 0) path :test #'eq) (setf (svref e 1) t)))
      (dolist (n path)
        (unless (entry n)
          (setf entries (nconc entries (list (vector n nil (%stream-climbing-set-items n sides ctx)))))))
      (dolist (tag tags)
        (let ((bit (ash 1 tag)))
          (dolist (n (ecase (first (nth tag sides))
                       (:parent (last chain))
                       (:ancestor chain)
                       (:ancestor-or-self path)))
            (dolist (it (svref (entry n) 2))
              (when (logtest bit (svref it 1))
                (setf (svref it 2) (logior bit (svref it 2))))))))
      entries)))

(defun %stream-climbing-set-release (op entries emit)
  "ENTRIES after their items are decided in start order, each one IN given
   to EMIT, up to the first undecided (%STREAM-SET-MASK-DECISION); a closed
   entry before it is dropped, an open one kept as its node's marker (G21)."
  (let ((keep '()))
    (loop for tail on entries
          for e = (car tail)
          do (dolist (it (svref e 2))
               (unless (svref it 3)
                 (case (%stream-set-mask-decision op (svref it 2) (svref it 1) (svref e 1))
                   (:in (setf (svref it 3) t) (funcall emit (svref it 0)))
                   (:out (setf (svref it 3) t))
                   (t (return-from %stream-climbing-set-release (nreconc keep tail))))))
             (unless (svref e 1) (push e keep)))
    (nreverse keep)))

(defun %stream-cardinality-consumer (local pass)
  "(values CONSUMER FINISH) for fn:one-or-more, fn:zero-or-one or
   fn:exactly-one: every item passes; FINISH judges the count and, when it
   is wrong, raises through the fn: function itself (the one owner of
   FORG0004 / FORG0003 / FORG0005), given a sequence of S's length."
  (let ((n 0))
    (values (lambda (item pos) (declare (ignore pos)) (incf n) (funcall pass item))
            (lambda ()
              (when (cond ((string= local "one-or-more") (zerop n))
                          ((string= local "zero-or-one") (> n 1))
                          (t (/= n 1)))
                (funcall (find-symbol local (cl-xml-vocabularies/eqname:fn-home))
                         (make-list n :initial-element 0)))))))

(defun %stream-trace-consumer (args pass ctx)
  "(values CONSUMER FINISH) for fn:trace(S, $label?): every item passes and
   is kept; FINISH traces them through fn:trace itself (F&O leaves the
   format implementation-dependent)."
  (let ((label (and args (eval-xpath-in-context (first args) ctx)))
        (acc '()))
    (values (lambda (item pos) (declare (ignore pos)) (push item acc) (funcall pass item))
            (lambda ()
              (apply (find-symbol "trace" (cl-xml-vocabularies/eqname:fn-home))
                     (reverse acc) (and args (list label)))))))

(defun %stream-filter-consumer (args pass ctx)
  "(values CONSUMER NIL) for fn:filter(S, $f) over S's walk: $f, the one
   further argument in ARGS, evaluated once in CTX and coerced as
   FN:|filter| coerces it (FN::COERCE-TO-VERSIONED-CALLBACK: a boolean
   result, the 4.0 arity-2 form given the position); each delivery
   passed when $f is true of it. F&O 3.1 §16.2.2 fn:filter: `Returns
   those items from the sequence $seq for which the supplied function $f
   returns true' (internal record of 2026-12-03 H14)."
  (let ((f (first (select-items-list (eval-xpath-in-context (first args) ctx)))))
    (multiple-value-bind (keep pos-p)
        (cl-xml-vocabularies/fn::coerce-to-versioned-callback f 1 2 :boolean :boolean?)
      (values (lambda (item pos)
                (when (if pos-p (funcall keep item pos) (funcall keep item))
                  (funcall pass item)))
              nil))))

(defun %stream-sequence-consumer (local args fn ctx)
  "(values CONSUMER FINISH) for the filter-category function LOCAL (XSLT
   3.0 §19.8.9) over a walked first argument: CONSUMER takes S's items
   with their delivery count and passes what LOCAL keeps to FN,
   renumbered; FINISH, or NIL, runs after S's last item. ARGS, the further
   arguments, motionless, are evaluated once, in CTX. A function that only
   keeps positions answers through %STREAM-POSITION-TEST; insert-before,
   the cardinality checks and trace have their own."
  (let ((out 0))
    (flet ((pass (item) (funcall fn item (incf out))))
      (cond
        ((string= local "insert-before") (%stream-insert-before-consumer args #'pass ctx))
        ((member local '("one-or-more" "zero-or-one" "exactly-one") :test #'string=)
         (%stream-cardinality-consumer local #'pass))
        ((string= local "trace") (%stream-trace-consumer args #'pass ctx))
        ((string= local "filter") (%stream-filter-consumer args #'pass ctx))
        (t (let ((keep (%stream-position-test local args ctx)))
             (values (lambda (item pos) (when (funcall keep pos) (pass item))) nil)))))))

(defun %stream-raw-steps (ir node)
  "The kernel IR (stamps peeled) as the list of steps the walk runs from
   NODE: a bare step is one; `.' is none; a path's leading `.' is
   dropped. `/a/b' from the DOCUMENT node is a relative path from it.
   From any other streamed node it would mean re-reading the document
   from its root, which the stream cannot do; XSLT 3.0 §19.8.8
   classifies it crawling, and a template the analysis certified reaches
   it only at the root — anywhere else is refused by name."
  (cond ((equal ir '(:context-item)) '())
        ;; a set operator over two kernels (G20): the first operand's
        ;; steps, :END, the second's — two branches of one walker
        ((%stream-set-kernels-p ir)
         (append (%stream-raw-steps (%stream-unwrap (second ir)) node)
                 (list :end)
                 (%stream-raw-steps (%stream-unwrap (third ir)) node)))
        ;; two climbing operands' prefixes (G21; %STREAM-WALKER-CHAIN's
        ;; (:CLIMBING P1 P2)): the same two branches, tagged, not decided
        ((eq (car ir) :climbing)
         (append (%stream-raw-steps (second ir) node)
                 (list :end)
                 (%stream-raw-steps (third ir) node)))
        ((eq (car ir) :path)
         (let ((s (cdr ir)))
           (cond ((equal (first s) '(:context-item)) (rest s))
                 ((equal (first s) '(:root :node))
                  (unless (eq (nav:stn-kind node) :document)
                    (error 'nav:stream-navigation-error
                           :node node :operation "a rooted path"))
                  (rest s))
                 (t s))))
        (t (list ir))))

(defstruct (stream-walker (:conc-name sw-) (:constructor %make-stream-walker))
  "One kernel's state in a walk (STREAM-WALK*): its STEPS as a vector
   with the name tests resolved, N of them, whether any is POSITIONAL
   (same-step siblings are then counted per parent), its USAGE, the
   consumer FN — behind the filter's predicates when the kernel is a
   filter — DEFERRED (absorption and copy deliver after the walk), the
   ENV the predicates evaluate in, POS (deliveries so far) and RESULTS
   (the deferred ones, in document order).

   The steps run as fronts over the open-element frames (the fold
   src/xpath-stream's RUN-STREAM-QUERY made with bitmasks, here as a
   list per frame): a child step matched at one level activates the
   next step for the children; a descendant step stays active below.
   Predicates: a numeric literal or a `position() OP n' shape counts
   same-step siblings; any other is non-positional (STREAM-KERNEL-
   UNSUPPORTED refused the rest) and is evaluated on the candidate by
   the tree evaluator — motionless, so the candidate's frame answers it.
   FINISHES: thunks run after the last delivery (%STREAM-WALKER-CHAIN's —
   insert-before's tail, the cardinality checks; 2026-10-21). FLUSHED:
   how many of RESULTS have been delivered (%SW-FLUSH) — a deferred
   result is delivered as soon as every result before it is complete,
   not after the walk (G2, 2026-10-21). ORIGINS: its :COPY captures are
   fn:copy-of's (%STREAM-WALKER-CHAIN's fifth value, G13). COMBINE: NIL,
   or :UNION, :INTERSECT or :EXCEPT when STEPS are two operands' branches
   split at :END (%STREAM-SET-KERNELS-P), each node decided by which
   branches select it (%SW-FINAL), or :CLIMBING when they are two
   climbing operands' prefixes, the node delivered with the branches that
   matched it, their climbs decided by the consumer (G21); ATTRS: the
   attributes the branches select at the node being entered, decided and
   delivered after it (%SW-DELIVER-ATTRIBUTES, G20). DCOUNTS: when
   POSITIONAL, each step's counters per predicate held by the walker, a
   descendant step's restarted when it is activated (%SW-ACTIVATE, P3).
   OUTERMOST: the kernel was (:STREAM-OUTERMOST S) (%STREAM-TEE-KERNEL):
   a match below one of the walker's own open captures is not a result
   (%SW-ENTER; internal record of 2026-12-02 H2). STRINGS: its absorption delivers each node's
   string value, not its typed value — the kernel is fn:string's operand
   (%STREAM-WALK-USAGE, %SW-ABSORBED; internal record of 2026-12-05)."
  steps n positional usage fn deferred env (pos 0) results finishes (flushed 0) origins
  combine attrs dcounts outermost strings)

(defun %stream-restamp (e namespaces default-ns)
  "E wrapped again in the two static facts its name tests read — the
   in-scope NAMESPACES and the DEFAULT-NS a kernel's stamps carried — for
   an operand the walk evaluates after MAKE-STREAM-WALKER has unbound them."
  (let ((e (if default-ns (list :default-element-namespace default-ns e) e)))
    (if namespaces (list :in-scope-namespaces namespaces e) e)))

(defun %stream-beside-kernel-p (ir)
  "Is IR one kernel the walk takes beside grounded operands — a comma
   (%STREAM-COMMA-KERNEL-INDEX, G5), a set operator
   (%STREAM-SET-KERNEL-INDEX, G11, G16), a conditional
   (%STREAM-IF-KERNEL-INDEX, G17; or a kernel in each branch, one of which
   is walked, %STREAM-IF-KERNELS-P, G19) or fn:insert-before(G, P, K)
   (%STREAM-INSERTS-KERNEL, G18), climbing passed on? %STREAM-BESIDE-CHAIN
   walks it."
  (or (%stream-comma-kernel-index ir t)
      (%stream-set-kernel-index ir t)
      (%stream-if-kernel-index ir t)
      (%stream-if-kernels-p ir t)
      (%stream-inserts-kernel ir t)))

(defun %stream-beside-chain (ir usage fn ctx restamp)
  "(values KERNEL USAGE CONSUMER FINISH) for IR, one kernel beside grounded
   operands (%STREAM-BESIDE-KERNEL-P): the kernel %STREAM-WALKER-CHAIN
   walks next, the usage it walks it under, and the consumer and finish
   that put the grounded operands' items around its deliveries (FN their
   destination; RESTAMP re-wraps an operand in the stamps its names read).
   A kernel whose items are dropped — an intersect, an except with the
   kernel second, a conditional choosing its grounded branch — is only
   inspected. A conditional with two kernel branches is the branch its
   condition chooses, decided now (G19). Its own function to keep the
   walker chain under the CC ratchet (G18, 2026-10-23)."
  (cond ((%stream-comma-kernel-index ir t)
         (let ((i (%stream-comma-kernel-index ir t)) (ops (cdr ir)))
           (multiple-value-bind (consumer finish)
               (%stream-comma-consumer (mapcar restamp (subseq ops 0 i))
                                       (mapcar restamp (nthcdr (1+ i) ops))
                                       fn ctx)
             (values (nth i ops) usage consumer finish))))
        ((%stream-set-kernel-index ir t)
         (let ((i (%stream-set-kernel-index ir t)))
           (multiple-value-bind (consumer finish usage-p)
               (%stream-set-consumer (car ir) i (funcall restamp (nth (- 2 i) ir)) fn ctx
                                     (%stream-kernel-copies-p (nth (1+ i) ir)))
             (values (nth (1+ i) ir) (if usage-p usage :inspection) consumer finish))))
        ;; if (C) then K else G: C decided now (G17)
        ((%stream-if-kernel-index ir t)
         (let ((i (%stream-if-kernel-index ir t)))
           (multiple-value-bind (consumer finish usage-p)
               (%stream-if-consumer (funcall restamp (second ir)) i (funcall restamp (nth (- 3 i) ir)) fn ctx)
             (values (nth (+ 2 i) ir) (if usage-p usage :inspection) consumer finish))))
        ;; if (C) then K1 else K2: C decided now, the branch it chooses
        ;; walked under USAGE, the other never read (G19)
        ((%stream-if-kernels-p ir t)
         (values (if (%stream-if-test (funcall restamp (second ir)) ctx) (third ir) (fourth ir))
                 usage fn nil))
        ;; insert-before(G, P, K): G's items around K's (G18)
        (t
         (let ((args (xeval:call-args ir)))
           (multiple-value-bind (consumer finish)
               (%stream-inserts-consumer (funcall restamp (first args)) (funcall restamp (second args)) fn ctx)
             (values (third args) usage consumer finish))))))

(defun %stream-walker-chain (ir usage fn env ctx namespaces default-ns &optional preds)
  "(values BASE USAGE FN FINISHES ORIGINS): what a walker walks (a path, an axis
   step, `.'), under which usage, the consumer its deliveries go to, the
   thunks to run after its last delivery, innermost first, and whether
   its copies are fn:copy-of's (G13: parentless, each copied node paired
   with its streamed origin, XSLT 3.0 §18.3). FN takes
   IR's results as USAGE delivers them; PREDS, the predicates of a filter
   over IR, decide on those results (positionally by their count).
   Recursive over the shapes the walk takes around a path:
     a filter     its predicates, over its base's results;
     a simple map S walked so each item arrives OPEN — :TRANSMISSION when
                  E1 consumes it, :INSPECTION when motionless — then E1 …
                  En (%STREAM-MAPPED-CONSUMER, each re-stamped), or E1
                  walked over the item when it is a kernel itself
                  (%STREAM-NESTED-MAP-CONSUMER, G9), then
                  PREDS on the map's results, then USAGE's effect on each;
     F(S, A…)     a filter-category call: S walked under USAGE, F deciding
                  by S's count (%STREAM-SEQUENCE-CONSUMER), then PREDS;
     outermost(S) S walked handing each item over open (inspected under
                  :INSPECTION), the nested ones skipped
                  (%STREAM-OUTERMOST-CONSUMER), PREDS, then USAGE's effect;
     (A, K, B)    a comma around one kernel: K walked under USAGE, the
                  grounded operands' items around its deliveries
                  (%STREAM-COMMA-CONSUMER, G5), then PREDS;
     K except G, K intersect G, G intersect K, G except K
                  a set operator beside a grounded operand: K walked
                  under USAGE and passed on, or inspected and dropped
                  with G's side delivered after (%STREAM-SET-CONSUMER,
                  G11), then PREDS;
     K union G, G union K
                  K walked under USAGE and passed on, G's nodes before or
                  after it by the order of distinct trees
                  (%STREAM-UNION-CONSUMER, G16), then PREDS;
     if (C) then K else G, if (C) then G else K
                  C decided once; K walked under USAGE and passed on, or
                  inspected and dropped with G delivered after
                  (%STREAM-IF-CONSUMER, G17), then PREDS;
     if (C) then K1 else K2
                  C decided once; the branch it chooses walked under
                  USAGE, the other never read (G19), then PREDS;
     insert-before(G, P, K)
                  K walked under USAGE, G's items before P ahead of its
                  deliveries and the rest after (%STREAM-INSERTS-CONSUMER,
                  G18), then PREDS;
     copy-of(K)   K walked under :COPY, each delivery made fn:copy-of's
                  copy (%STREAM-COPY-OF-CONSUMER, G13), PREDS, then
                  USAGE's effect;
     E treat as T E walked handing each item over open (inspected under
                  :INSPECTION), each checked against T and the count at
                  the end (%STREAM-TREAT-CONSUMER, G15), PREDS, then
                  USAGE's effect;
     P/C[/@A]     a climbing path: P walked under :INSPECTION, each
                  match's open ancestors (or their attributes) delivered
                  once each (%STREAM-CLIMB-CONSUMER, G6), PREDS, then
                  USAGE's effect;
     P1/C1[/@A1] union, intersect or except P2/C2[/@A2]
                  two climbing operands: P1 and P2 one walker's tagged
                  branches under :INSPECTION, the climbs' nodes decided
                  and delivered in start order (%STREAM-CLIMBING-SET-
                  CONSUMER, G21), PREDS, then USAGE's effect."
  (let ((ir (%stream-unwrap ir)))
    (flet ((inner (base usage fn &optional finish)
             (multiple-value-bind (b u f fs origins)
                 (%stream-walker-chain base usage fn env ctx namespaces default-ns)
               (values b u f (append fs (and finish (list finish))) origins)))
           (filtered (fn) (if preds (%stream-filtered-consumer fn preds env) fn))
           (restamp (e) (%stream-restamp e namespaces default-ns)))
      (cond
        ((and (consp ir) (eq (car ir) :filter))
         (%stream-walker-chain (second ir) usage fn env ctx namespaces default-ns (cddr ir)))
        ;; a map reading each item's typed value over an S whose items may
        ;; nest: S absorbed, E1 on each atomized item (internal record of 2026-12-02 H5)
        ((and (consp ir) (eq (car ir) :simple-map)
              (multiple-value-call #'%stream-absorbed-map-p (%stream-map-split ir)))
         (multiple-value-bind (s maps) (%stream-map-split ir)
           (inner s :absorption
                  (%stream-absorbed-map-consumer maps (filtered (%stream-usage-consumer fn usage))
                                                 ctx #'restamp))))
        ((and (consp ir) (eq (car ir) :simple-map))
         (multiple-value-bind (s maps) (%stream-map-split ir)
           (inner s
                  (if (eq (nth-value 1 (%stream-map-operand-type (first maps))) :consuming)
                      :transmission
                      :inspection)
                  (%stream-map-chain-consumer s maps (filtered (%stream-usage-consumer fn usage))
                                              ctx #'restamp))))
        ((equal (%stream-sequence-function ir) "outermost")
         (inner (first (xeval:call-args ir))
                (if (eq usage :inspection) :inspection :transmission)
                (%stream-outermost-consumer (filtered (%stream-usage-consumer fn usage)))))
        ;; one kernel beside grounded operands: a comma (G5), a set
        ;; operator (G11, G16), a conditional (G17), insert-before(G, P, K)
        ;; (G18) — %STREAM-BESIDE-CHAIN
        ((%stream-beside-kernel-p ir)
         (multiple-value-bind (k u consumer finish)
             (%stream-beside-chain ir usage (filtered fn) ctx #'restamp)
           (inner k u consumer finish)))
        ;; two climbing operands (G21): their prefixes one walker's
        ;; tagged branches under :INSPECTION, the climbs decided here
        ((%stream-climbing-set-p ir t)
         (multiple-value-bind (consumer finish)
             (%stream-climbing-set-consumer ir (filtered (%stream-usage-consumer fn usage)) ctx #'restamp)
           (values (list :climbing
                         (%stream-climb-split (%stream-unwrap (second ir)))
                         (%stream-climb-split (%stream-unwrap (third ir))))
                   :inspection consumer (list finish) nil)))
        ((%stream-sequence-function ir)
         (multiple-value-bind (consumer finish)
             (%stream-sequence-consumer (%stream-sequence-function ir)
                                        (mapcar #'restamp (rest (xeval:call-args ir)))
                                        (filtered fn) ctx)
           (inner (first (xeval:call-args ir)) usage consumer finish)))
        ((%stream-climb-split ir)
         (multiple-value-bind (prefix climb tail) (%stream-climb-split ir)
           (inner prefix :inspection
                  (%stream-climb-consumer climb tail
                                          (filtered (%stream-usage-consumer fn usage)) ctx
                                          #'restamp))))
        ;; E treat as T: E walked handing each item over open (inspected
        ;; under :INSPECTION), each checked against T, PREDS, then USAGE's
        ;; effect; the count judged after the last (G15)
        ;; (the chain sees only admitted kernels: CLIMBING-OK, G26)
        ((%stream-treat-operand ir t)
         (multiple-value-bind (consumer finish)
             (%stream-treat-consumer (third ir) (filtered (%stream-usage-consumer fn usage)) ir)
           (inner (%stream-treat-operand ir t) (if (eq usage :inspection) :inspection :transmission)
                  consumer finish)))
        ;; fn:copy-of(K): K walked under :COPY, its captures fn:copy-of's
        ;; copies (the fifth value, ORIGINS), PREDS and USAGE on the copies;
        ;; fn:snapshot(K) the same, each copy grafted under its ancestors (S1)
        ((%stream-copy-of-arg ir)
         (multiple-value-bind (b u f fs)
             (inner (%stream-copy-of-arg ir) :copy
                    (%stream-copy-of-consumer (filtered (%stream-usage-consumer fn usage))
                                              (%stream-fn-copy-kind ir)))
           (values b u f fs t)))
        (t (values ir usage (filtered fn) nil nil))))))

(defun make-stream-walker (ir node ctx usage fn)
  "The walker for the kernel IR from NODE. COMPILE-XPATH's stamps are
   peeled first and their two static facts bound as the evaluator binds
   them for the same expression while the name tests resolve: prefixes
   against the stylesheet element, an unprefixed element test against
   its xpath-default-namespace. `(E)[p1][p2]' — a FILTER over the whole
   result: the base is walked, each delivery counted, and the predicates
   decide by that count (positional) or on the item (non-positional)."
  (multiple-value-bind (ir default-ns namespaces) (%stream-unwrap ir)
    (let* ((env (xpath-env-from-context ctx))
           (nav:*static-namespace-bindings*
             (or namespaces (xeval::environment-namespace-bindings env)
                 nav:*static-namespace-bindings*))
           (nav:*default-element-namespace*
             (or default-ns nav:*default-element-namespace*))
           ;; a filter, a simple map, a filter-category call: the path
           ;; at their base is walked, the rest a chain of consumers
           ;; (%STREAM-WALKER-CHAIN)
           (chain (multiple-value-list
                   (%stream-walker-chain ir usage fn env ctx namespaces default-ns)))
           ;; the tee's fn:outermost (%STREAM-TEE-KERNEL): its path
           ;; walked, the walker told to keep the outermost matches
           (outermost (and (consp (first chain)) (eq (car (first chain)) :stream-outermost)))
           (ir (if outermost (%stream-unwrap (second (first chain))) (first chain)))
           ;; :STRING-VALUE, the walk's own usage for fn:string's operand
           ;; (%STREAM-WALK-USAGE), is an absorption delivering string values
           (strings (eq (second chain) :string-value))
           (usage (if strings :absorption (second chain)))
           (fn (third chain))
           (steps (coerce
                   (mapcar (lambda (s)
                             (if (or (eq s :end) (%stream-expression-step-p s))
                                 s
                                 (multiple-value-bind (resolved unresolved)
                                     (nav:resolve-node-test (second s) node)
                                   (when unresolved
                                     (xeval::xpath-type-error
                                      "XPST0081"
                                      "namespace prefix `~A' in a name test is not bound in the static context"
                                      unresolved))
                                   ;; RESOLVED HERE, while the stamp's default is
                                   ;; bound: the walk (%SW-MATCHES) runs after this
                                   ;; LET* has returned, so an unprefixed element test
                                   ;; left a string met no default at all and fell to
                                   ;; bare XPath's any-namespace leniency
                                   ;; (si-iterate-096, 2026-09-28). An attribute test
                                   ;; is never affected by a default.
                                   (list* (first s)
                                          (if (and (stringp resolved)
                                                   nav:*default-element-namespace*
                                                   (not (member (first s) '(:attribute :namespace))))
                                              (list :qname-uri nav:*default-element-namespace* resolved)
                                              resolved)
                                          (cddr s)))))
                           (%stream-raw-steps ir node))
                   'vector))
           (deferred (member usage '(:absorption :copy))))
      (%make-stream-walker
       :steps steps :n (length steps)
       :positional (some (lambda (s) (and (consp s) (%stream-step-positional-p s))) steps)
       :dcounts (and (some (lambda (s) (and (consp s) (%stream-step-positional-p s))) steps)
                     (map 'vector #'%sw-counters steps))
       :combine (cond ((eq (car ir) :climbing) :climbing)
                      ((%stream-set-kernels-p ir) (car ir)))
       :usage usage :strings strings :env env
       :fn fn
       :finishes (fourth chain)
       :origins (fifth chain)
       :outermost outermost
       :deferred (and deferred t)
       :results (when deferred (make-array 0 :adjustable t :fill-pointer t))))))

(defun %sw-flush (w)
  "Deliver W's deferred RESULTS that are complete, in document order, up to
   the first still :PENDING — an absorbed or copied ancestor whose subtree
   is being read, which must come first (STREAM-WALK) — and reuse the
   vector once every slot is delivered. Until G2 (2026-10-21) every
   deferred result was held to the end of the walk: `sum(account/t/@v)'
   kept one atomized value per row however large the document, where
   what must wait is only what an open capture precedes."
  (let ((results (sw-results w)))
    (loop while (< (sw-flushed w) (fill-pointer results))
          for v = (aref results (sw-flushed w))
          until (eq v :pending)
          do (setf (aref results (sw-flushed w)) nil)
             (incf (sw-flushed w))
             (funcall (sw-fn w) v (incf (sw-pos w))))
    (when (= (sw-flushed w) (fill-pointer results))
      (setf (fill-pointer results) 0
            (sw-flushed w) 0))))

(defun %stream-string-value (item)
  "ITEM as fn:string reads it: a node's string value (NAV:STRING-VALUE), an
   atomic value as it is, which fn:string casts itself."
  (if (nav:node-p item) (nav:string-value item) item))

(defun %sw-absorbed (w x &optional (text nil text-p))
  "What W's absorption delivers for X, every absorption of the walker's
   asking here: X's string value when W reads string values (SW-STRINGS,
   fn:string's operand; TEXT, given, being X's captured text, which is
   that string value), else its atomized typed value — through its
   annotation from TEXT when given (NAV:ANNOTATION-TYPED-VALUE), as
   TYPED-VALUE-OF would answer had X not been consumed (W3a). XSLT 3.0
   §19.3 Operand Roles: `Examples are constructs that atomize their
   operands, or that obtain the string value of a supplied node'
   (internal record of 2026-12-05)."
  (cond ((sw-strings w) (if text-p text (%stream-string-value x)))
        (text-p (xeval::atomize-typed-value x (or (nav:annotation-typed-value x text) text)))
        (t (xeval::atomize x))))

(defun %sw-absorb (w value)
  (vector-push-extend value (sw-results w))
  (%sw-flush w))

(defun %sw-deliver-now (w x &optional final)
  "A node delivered at its start: transmission, inspection. Under
   :CLIMBING, FINAL, the branches that matched it, goes along (G21)."
  (if (eq (sw-combine w) :climbing)
      (funcall (sw-fn w) x (incf (sw-pos w)) final)
      (funcall (sw-fn w) x (incf (sw-pos w)))))

(defun %sw-deliver-leaf (w x)
  "An attribute, or a text/comment/pi node matched as the final step:
   nothing to consume, every usage is immediate."
  (case (sw-usage w)
    (:absorption (%sw-absorb w (%sw-absorbed w x)))
    (:copy (%sw-absorb w x))
    (t (%sw-deliver-now w x))))

(defun %sw-counters (step)
  "A fresh counter per predicate of STEP, or NIL when it has none."
  (and (consp step) (cddr step) (make-array (length (cddr step)) :initial-element 0)))

(defun %sw-preds-ok (w step c counters)
  "Does C pass STEP's predicates in order? COUNTERS: one per predicate,
   or NIL (every position 1, the step being non-positional). A
   predicate's position is the count of the candidates the predicates
   before it kept, so its counter rises only for those — XPath 3.1 §3.3.3
   Predicates within Steps: `A predicate within a Step has similar syntax
   and semantics to a predicate within a filter expression' (P3,
   2026-10-24: until then one count, the node-test matches, served every
   predicate, and `a/t[@v > 1][1]' streamed to nothing)."
  (loop for p in (cddr step)
        for j from 0
        always (let* ((pos (if counters (incf (svref counters j)) 1))
                      (v (%stream-position-predicate-value p pos)))
                 (if (eq v :unknown)
                     (%stream-eval-predicate p c (sw-env w) pos -1)
                     v))))

(defun %sw-matches (w i c counts)
  (let ((step (aref (sw-steps w) i)))
    (and (nav:node-test-matches-p c (second step) (first step))
         ;; a descendant step's positions are the walker's, per
         ;; activation; the others' per parent (P3)
         (%sw-preds-ok w step c (cond ((%stream-descendant-step-p step)
                                       (and (sw-dcounts w) (aref (sw-dcounts w) i)))
                                      (counts (aref counts i)))))))

(defun %sw-activate (w j)
  "Step J of W becomes active from a new context: a descendant step's
   counters restart, its positions running over that context's subtree in
   document order (P3; %STREAM-STEP-COUNTED-P admits it only where its
   contexts cannot nest)."
  (let ((v (and (sw-dcounts w) (aref (sw-dcounts w) j))))
    (when (and v (%stream-descendant-step-p (aref (sw-steps w) j)))
      (fill v 0))))

(defun %sw-attribute-step (w i c)
  (let* ((step (aref (sw-steps w) i)) (counters (%sw-counters step)))
    (when (eq (nav:node-type c) :element)
      (dolist (a (nav:attributes c))
        (when (and (nav:node-test-matches-p a (second step) :attribute)
                   (%sw-preds-ok w step a counters))
          ;; under a set operator (G20) the branch ending here (an
          ;; attribute step is a branch's last) is noted, the attribute
          ;; decided after C (%SW-DELIVER-ATTRIBUTES)
          (if (sw-combine w)
              (push (cons a (1+ i)) (sw-attrs w))
              (%sw-deliver-leaf w a)))))))

(defun %sw-end-p (w j)
  "Does step index J end a branch of W — past its last step, or at the
   :END that ends a set operator's first operand (G20)?"
  (or (= j (sw-n w)) (eq (aref (sw-steps w) j) :end)))

(defun %sw-final (w finals)
  "Is a node a result of W when FINALS are the ends (step indices,
   %SW-END-P) of the branches that select it? Any for a plain kernel and a
   union; the first operand's and the second's for an intersect; the first
   operand's and not the second's for an except — XPath 3.1 §3.4.2
   Combining Node Sequences (G20). Under :CLIMBING the branches that select
   it, 0 the first and 1 the second, for the consumer to decide (G21)."
  (let ((second-p (member (sw-n w) finals))
        (first-p (some (lambda (e) (/= e (sw-n w))) finals)))
    (case (sw-combine w)
      (:intersect (and first-p second-p t))
      (:except (and first-p (not second-p)))
      (:climbing (append (and first-p '(0)) (and second-p '(1))))
      (t (and finals t)))))

(defun %sw-deliver-attributes (w c)
  "Deliver the attributes of C that W's branches selected while C was
   entered (ATTRS), each once, those %SW-FINAL keeps, in C's attribute
   order (G20)."
  (let ((hits (sw-attrs w)))
    (setf (sw-attrs w) nil)
    (dolist (a (nav:attributes c))
      (let ((finals (loop for (x . e) in hits when (eq x a) collect e)))
        (when (and finals (%sw-final w finals))
          (%sw-deliver-leaf w a))))))

(defun %sw-advance (w c i child-fronts ctx)
  "C matched step I (I = -1: C is the context). Returns (values
   CHILD-FRONTS FINAL-P): the steps to test against C's children, and
   whether C is a result. A trailing EXPRESSION step is evaluated on C
   by the tree evaluator (motionless — STREAM-KERNEL-UNSUPPORTED
   checked), its items delivered in place of C."
  (let ((j (1+ i)) (steps (sw-steps w)))
    (cond
      ;; FINAL-P is the branch's end, for %SW-FINAL (G20)
      ((%sw-end-p w j) (values child-fronts j))
      ((%stream-expression-step-p (aref steps j))
       (dolist (v (select-items-list
                   (eval-xpath-in-context (aref steps j)
                                          (establish-focus ctx c :position 1 :size 1))))
         (if (sw-deferred w)
             (%sw-absorb w (if (eq (sw-usage w) :absorption) (%sw-absorbed w v) v))
             (%sw-deliver-now w v)))
       (values child-fronts nil))
      (t
       (%sw-activate w j)
       (case (first (aref steps j))
         (:attribute (%sw-attribute-step w j c) (values child-fronts nil))
         (:self (if (%sw-matches w j c nil)
                    (%sw-advance w c j child-fronts ctx)
                    (values child-fronts nil)))
         (:descendant-or-self
          (let ((cf (adjoin j child-fronts)))
            (if (%sw-matches w j c nil) (%sw-advance w c j cf ctx) (values cf nil))))
         (t (values (adjoin j child-fronts) nil)))))))

(defun %sw-match (w c fronts counts root-p ctx)
  "(values CHILD-FRONTS FINAL-P) for walker W at node C: from the
   context node (ROOT-P) the kernel's first step is tried; below it the
   FRONTS active at this level are, a descendant front staying active
   for the children whether or not it matched. FINAL-P is %SW-FINAL's
   decision over the branch ends reached (one branch, or a set operator's
   two, G20)."
  (let ((child-fronts '()) (finals '()) (steps (sw-steps w)))
    (if root-p
        ;; each branch's first step from the context: a set operator's
        ;; second operand starts after its :END (G20)
        (dolist (start (if (sw-combine w) (list -1 (position :end steps)) '(-1)))
          (multiple-value-bind (cf f) (%sw-advance w c start child-fronts ctx)
            (setf child-fronts cf)
            (when f (pushnew f finals))))
        (dolist (i fronts)
          (when (member (first (aref steps i)) '(:descendant :descendant-or-self))
            (pushnew i child-fronts))
          (when (%sw-matches w i c counts)
            (multiple-value-bind (cf f) (%sw-advance w c i child-fronts ctx)
              (setf child-fronts cf)
              (when f (pushnew f finals))))))
    (values child-fronts (%sw-final w finals))))

(defun %sw-pair-copy (cap origin element-p)
  "Under a (:copy-of . piece-builder) capture CAP, pair the node just
   written for ORIGIN — the element just opened (ELEMENT-P), else the
   node last appended — with ORIGIN in the copy → origin table the
   accumulator door resolves through: XSLT 3.0 §18.3 fn:copy-of copies
   `with copy-accumulators set to yes' (G13). Read while ORIGIN is still
   open: once its subtree has passed, the stream cannot pair it."
  (when (eq (car cap) :copy-of)
    (let* ((b (cdr cap))
           (copy (if element-p
                     (nav::piece-node-at (nav:pb-document b) (nav::pb-current b))
                     (nav:pb-last-appended-node b))))
      (when copy
        (setf (gethash copy cl-xml-vocabularies/fn::*snapshot-origins*) origin)))))

(defun %sw-feed-leaf (c captures)
  "CAPTURES: (:text . string-stream) for an absorbed ancestor, (:copy .
   piece-builder) for a copied one, (:copy-of . piece-builder) for one
   fn:copy-of copies (each node paired with its origin, %SW-PAIR-COPY);
   every leaf read below feeds all of them."
  (let ((kind (nav:stn-kind c)))
    (dolist (cap captures)
      (ecase (car cap)
        (:text (when (eq kind :text)
                 (write-string (nav:string-value c) (cdr cap))))
        ((:copy :copy-of)
         (let ((nav:*sink* (cdr cap)))
           (ecase kind
             (:text (nav:sink-text (nav:string-value c)))
             (:comment (nav:sink-comment (nav:string-value c)))
             (:processing-instruction
              (nav:sink-processing-instruction
               (nav:local-name c) (nav:string-value c)))))
         (%sw-pair-copy cap c nil))))))

(defun %sw-open-in-copies (c captures)
  (dolist (cap captures)
    (when (member (car cap) '(:copy :copy-of))
      (let ((nav:*sink* (cdr cap)))
        (%stream-sink-open c (nav:stn-namespaces c)))
      (%sw-pair-copy cap c t))))

(defun %sw-close-in-copies (captures)
  (dolist (cap captures)
    (when (member (car cap) '(:copy :copy-of))
      (let ((nav:*sink* (cdr cap)))
        (nav:sink-end-element)))))

(defun %sw-new-capture (w c)
  "C is a deferred result of W (absorbed or copied) AND the walk goes on
   below it: its slot is reserved now, in document order, and filled
   (%SW-FINISH-CAPTURE) when its subtree has been read. Returns (values
   SLOT CAPTURE)."
  (let ((slot (vector-push-extend :pending (sw-results w)))
        (cap (cond ((eq (sw-usage w) :absorption) (cons :text (make-string-output-stream)))
                   ((sw-origins w) (cons :copy-of (nav:make-piece-builder)))
                   (t (cons :copy (nav:make-piece-builder))))))
    (when (eq (sw-usage w) :copy)
      (let ((nav:*sink* (cdr cap)))
        (%stream-sink-open c (nav:in-scope-namespace-bindings c)))
      (%sw-pair-copy cap c t))
    (values slot cap)))

(defun %sw-finish-capture (w slot cap node)
  "NODE's subtree has been read: its capture CAP fills SLOT. An absorbed
   NODE is given what %SW-ABSORBED makes of the text captured: its typed
   value through its annotation (NAV:ANNOTATION-TYPED-VALUE given that
   text), as TYPED-VALUE-OF would answer had the node not been consumed, or
   the text itself, its string value, for fn:string (internal record of 2026-12-05). Until
   2026-10-21 (W3a) it was xs:untypedAtomic whatever a validating stream
   had annotated: atomization from text events, `sum(.//g:value)' over a
   validated list of decimals failed FORG0001."
  (setf (aref (sw-results w) slot)
        (if (eq (sw-usage w) :absorption)
            (%sw-absorbed w node (get-output-stream-string (cdr cap)))
            (let ((nav:*sink* (cdr cap)))
              (nav:sink-end-element)
              ;; fn:copy-of's copy of an element is PARENTLESS (XSLT 3.0
              ;; §18.3; %COPY-OF-NODE marks its builder the same way, G13)
              (when (eq (car cap) :copy-of)
                (setf (nav:pd-detached-top-p (nav:pb-document (cdr cap))) t))
              (find :element (nav:child-nodes (nav:piece-builder-root (cdr cap)))
                    :key #'nav:node-type))))
  (%sw-flush w))

(defun %sw-match-kept (w c fronts counts root-p captures ctx)
  "%SW-MATCH's (values CHILD-FRONTS FINAL), FINAL cleared for a match below
   one of an OUTERMOST walker's own open CAPTURES (%STREAM-TEE-KERNEL): F&O
   3.1 §13.9 fn:outermost keeps no node with another of its nodes as an
   ancestor. The node's text and events still reach that capture, and its
   subtree is still read (internal record of 2026-12-02 H2)."
  (multiple-value-bind (child-fronts final) (%sw-match w c fronts counts root-p ctx)
    (values child-fronts (if (and (sw-outermost w) captures) nil final))))

(defun %sw-whole-at-root-p (w c root-p final child-fronts)
  "Does W take C, the context node (ROOT-P), whole — a final match with
   nothing to walk below it — rather than capture it? Not an element
   under fn:copy-of or fn:snapshot (SW-ORIGINS): that is captured as any
   match is, its copy paired with it (internal record of 2026-12-02 H8). Split out of
   %SW-ENTER to keep it under the CC ratchet."
  (and root-p final (null child-fronts)
       (not (and (eq (nav:stn-kind c) :element) (sw-origins w)))))

(defun %sw-enter (c states root-p ctx)
  "Node C arrives; STATES are the walkers with their (FRONTS CAPTURES
   COUNTS) at this level. Each decides what C is to it — a result to
   deliver now, to capture while walking on below, or a level to pass —
   and the subtree is read ONCE for all of them, when any wants it.
   From the context node (ROOT-P) a kernel that is `.' takes the node
   whole: absorbed as its atomized value, copied as a REGISTERED
   snapshot (a later read of the node answers from it), or handed over —
   except an element under fn:copy-of or fn:snapshot (SW-ORIGINS), which
   is captured as any match is, its copy paired node by node with it, so
   its accumulator values are its own (XSLT 3.0 §18.3; internal record of 2026-12-02 H8)."
  (let ((element-p (eq (nav:stn-kind c) :element))
        (child-states '()) (pending '()))
    (dolist (st states)
      (destructuring-bind (w fronts captures counts) st
        (multiple-value-bind (child-fronts final) (%sw-match-kept w c fronts counts root-p captures ctx)
          (if element-p (%sw-open-in-copies c captures) (%sw-feed-leaf c captures))
          (let ((caps captures))
            (cond
              ;; ... but an element fn:copy-of or fn:snapshot copies is
              ;; captured as any other, its copy paired with it
              ;; (copy-accumulators=yes; internal record of 2026-12-02 H8)
              ((%sw-whole-at-root-p w c root-p final child-fronts)
               (case (sw-usage w)
                 (:absorption (%sw-absorb w (%sw-absorbed w c)))
                 (:copy (%sw-absorb w (if (nav:stream-node-open-p c)
                                          (stream-snapshot c (transform-context-stylesheet ctx))
                                          c)))
                 (t (%sw-deliver-now w c final))))
              ((and final (sw-deferred w))
               (if (nav:stream-node-open-p c)
                   (multiple-value-bind (slot cap) (%sw-new-capture w c)
                     (push (list w slot cap c) pending)
                     (setf caps (cons cap captures)))
                   (%sw-deliver-leaf w c)))
              (final (%sw-deliver-now w c final)))
            ;; a set operator's attributes of C, after C (G20)
            (when (sw-attrs w) (%sw-deliver-attributes w c))
            (push (list w child-fronts caps) child-states)))))
    (setf child-states (nreverse child-states))
    (when (and (nav:stream-node-open-p c)
               (some (lambda (cs) (or (second cs) (third cs))) child-states))
      (%sw-descend c child-states ctx))
    (dolist (p pending)
      (apply #'%sw-finish-capture p))
    (when element-p
      (dolist (st states) (%sw-close-in-copies (third st))))))

(defun %sw-descend (c states ctx)
  "Read C's children once; STATES are (walker child-fronts captures),
   each given a fresh sibling count for its positional steps."
  (let ((states (mapcar (lambda (cs)
                          (destructuring-bind (w fronts captures) cs
                            (list w fronts captures
                                  ;; each step's counters per predicate (P3)
                                  (when (sw-positional w)
                                    (map 'vector #'%sw-counters (sw-steps w))))))
                        states)))
    (nav:stream-map-children c (lambda (k) (%sw-enter k states nil ctx)))))

(defun stream-walk* (specs node ctx)
  "SPECS, a list of (IR USAGE FN), evaluated over the open stream node
   NODE in ONE pass — the fan-out: every kernel's fronts advance on the
   same visit of each frame, and the subtree is read once for all. Each
   walker's deferred results are delivered to its FN in document order as
   soon as they are complete (%SW-FLUSH), what an open capture still holds
   back at the walk's end. Returns the walkers' delivery counts, in SPECS
   order.
   Transmission belongs to a single walker: it hands the open node to
   its consumer, which the others could not then read."
  (let ((walkers (mapcar (lambda (spec)
                           (destructuring-bind (ir usage fn) spec
                             (make-stream-walker ir node ctx usage fn)))
                         specs)))
    (%sw-enter node (mapcar (lambda (w) (list w '() '() nil)) walkers) t ctx)
    (dolist (w walkers)
      (when (sw-results w) (%sw-flush w))
      (mapc #'funcall (sw-finishes w)))
    (mapcar #'sw-pos walkers)))

(defun stream-walk (ir node ctx usage fn)
  "Evaluate the path-shaped kernel IR over the open stream node NODE,
   calling FN with (ITEM POSITION) for each result in document order.
   USAGE decides what ITEM is: :transmission the node, open, handed over
   as its start is read (FN may consume its subtree; what it leaves is
   skipped); :inspection the node, its subtree skipped after FN returns;
   :absorption the node's atomized value; :copy a grounded piece copy of
   the node. The last two are delivered when complete, a nested match
   held back while the ancestor absorbed or copied around it is still
   open, so that the ancestor still comes first (%SW-FLUSH; until G2,
   2026-10-21, all of them after the walk) — and the nested match is
   still delivered, because the walk goes on
   BELOW a captured node, feeding its text (and, for a copy, its events)
   to every capture still open.

   One kernel of STREAM-WALK*, which runs any number over ONE pass —
   the fan-out (narrative/streamed-fan-out-2026-09). Returns the number
   of deliveries."
  (first (stream-walk* (list (list ir usage fn)) node ctx)))

(defun stream-collect (kernel node ctx usage)
  "The kernel's results as a list, in document order."
  (let ((acc '()))
    (stream-walk kernel node ctx usage (lambda (item pos) (declare (ignore pos)) (push item acc)))
    (nreverse acc)))

(defun %stream-sink-id-kind (attribute &optional (kind (nav:node-id-kind attribute)))
  "Mark the copy of the streamed ATTRIBUTE, just written to NAV:*SINK*'s open element, with
   its is-id / is-idrefs KIND (by default NAV:NODE-ID-KIND: a DTD ID, internal record of 2026-12-08; from
   %STREAM-SINK-ANNOTATIONS, what %COPIED-ATTRIBUTE-CARRY says the copy keeps — a validated
   stream's xs:ID under strip, internal record of 2026-12-09), when the sink builds a piece tree — the walker's
   :COPY / :COPY-OF captures and an element snapshot. None under XQuery's strip, as
   %COPIED-ATTRIBUTE-CARRY keeps none.
   spec:xslt-30#validating-using-validation-attribute “25.4.1.1”, preserve: `In the case of
   xsl:copy-of, all the nodes that are copied will retain their type annotations unchanged.
   The values of their nilled, is-id and is-idrefs properties are also unchanged.'"
  (let ((pb (nav:open-piece-builder nav:*sink*)))
    (when (and pb kind (not (eq nav:*construction-strips-annotations* :xquery)))
      (nav:mark-current-attribute-id-kind pb (nav:namespace-uri attribute)
                                          (nav:local-name attribute)
                                          kind))))

;;; ------------------------------------------------------------------
;;; The snapshot: the degrade, bounded by the subtree and counted
;;; ------------------------------------------------------------------

(defun %stream-sink-annotations (node attributes ancestor)
  "The annotations of the streamed element NODE and its ATTRIBUTES, just
   opened in NAV:*SINK*, through the sink's annotation channel
   (NAV:SINK-ANNOTATION; W3a, 2026-10-21): what a validating stream gave
   them provisionally (XSLT 3.0 §2.12 Streamed Validation), which no event
   carries. Until then every copy of a streamed element — a degrade's
   snapshot, a walker's :COPY capture — answered xs:untyped, and min(.) on
   a validated list of decimals cast untypedAtomic \"13.24 8.12\"
   (XSLT30TS streamable-054). An annotation that is its kind's unvalidated
   default (the shared pair NAV:DEFAULT-TYPE-ANNOTATION answers, so an EQ
   test) is not said: an unvalidated stream's copies are unchanged. A
   snapshot's ANCESTOR is said as xs:anyType — XSLT 3.0 §18.4 fn:snapshot:
   `the ancestor has a type annotation of xs:anyType' — and its
   attributes as they are, being `copies of the attributes'."
  (flet ((validated (n)
           (let ((ann (nav:type-annotation n)))
             (and ann (not (eq ann (nav:default-type-annotation n))) ann))))
    (when (validated node)
      (nav:sink-annotation (if ancestor
                               (load-time-value (cons "http://www.w3.org/2001/XMLSchema" "anyType") t)
                               (validated node))))
    ;; each attribute as %COPIED-ATTRIBUTE-CARRY, the tree's rule, says: its annotation
    ;; where the copy preserves, else the is-id / is-idrefs a DTD or its annotation gives
    ;; (internal record of 2026-12-09: under strip a validated xs:ID was no ID)
    (dolist (a attributes)
      (multiple-value-bind (ann kind) (%copied-attribute-carry a (not nav:*copy-strips-annotations*))
        (cond (ann
               (nav:sink-annotation ann (cons (nav:namespace-uri a) (nav:local-name a))))
              (kind
               (%stream-sink-id-kind a kind)))))))

(defun %stream-attribute-parts (attribute)
  "(values URI LOCAL PREFIX VALUE) of ATTRIBUTE, one of a streamed element's: a
   stream attribute, or one its schema gives by default, which a validated
   stream's element has among them (DOM:*DEFAULT-ATTRIBUTE-MATERIALIZER*) and no
   event carried. Each copy of a streamed element asked every attribute for a
   stream attribute's slots until internal record of 2026-12-04, and raised a TYPE-ERROR on the
   second kind."
  (if (nav:stream-attribute-p attribute)
      (values (nav:namespace-uri attribute) (nav:local-name attribute)
              (nav:sta-prefix attribute) (nav:sta-value attribute))
      (values (nav:namespace-uri attribute) (nav:local-name attribute)
              (extract-prefix (nav:qualified-name attribute)) (nav:string-value attribute))))

(defun %stream-sink-open (node bindings &optional ancestor)
  "Open a copy of the streamed element NODE in NAV:*SINK*, declaring
   BINDINGS except the one NODE's own name declares — the sink's
   :SKIP-PREFIX. Passed explicitly: a NIL skip-prefix reads to the sink
   as the DEFAULT prefix, and a prefixed element copied with its in-scope
   bindings lost its `xmlns=\"…\"' (si-copy-of-021: 7 in-scope prefixes
   of 8, 2026-09-09). Then its annotations (%STREAM-SINK-ANNOTATIONS),
   ANCESTOR when NODE is a snapshot's invented ancestor."
  (nav:sink-start-element (nav:stn-uri node) (nav:stn-local node) (nav:stn-prefix node))
  (when bindings
    (nav:sink-namespaces bindings :skip-prefix (or (nav:stn-prefix node) "")))
  (let ((attributes (nav:attributes node)))
    (dolist (a attributes)
      (multiple-value-call #'nav:sink-attribute (%stream-attribute-parts a)))
    (%stream-sink-annotations node attributes ancestor)))

(defun %stream-sink-subtree (node)
  "NODE's subtree into NAV:*SINK*, consuming it."
  (nav:stream-map-events
   node
   (lambda (kind &rest args)
     (ecase kind
       (:start (%stream-sink-open (first args) (nav:stn-namespaces (first args))))
       (:end (nav:sink-end-element))
       (:text (nav:sink-text (first args)))
       (:comment (nav:sink-comment (first args)))
       (:pi (nav:sink-processing-instruction (first args) (second args)))))))

(defun stream-snapshot (node &optional stylesheet)
  "A tree copy of NODE with its subtree (read ONCE here; NODE ends :done).

   An ELEMENT: a piece tree under copies of its element ancestors
   carrying their names, attributes and namespaces but no other
   children — XSLT 3.0 §18.4's shape, as FN:SNAPSHOT builds it for a
   tree, minus accumulator values.

   The DOCUMENT: the source octets parsed into a SCAFFOLD (the
   representation the non-streaming path always used, whitespace
   stripped per STYLESHEET), with the stream drained. Measured
   2026-09-09: one expression over 100,000 transactions took 342 ms on
   the scaffold and did not finish in 40 s on a piece copy of the same
   document — so a whole-document degrade is the old path, not a new
   representation of it.

   Returns the copy of NODE, and REGISTERS it (NAV:STREAM-SNAPSHOT-OF):
   the stream node is :done after this, and the instructions that follow
   the degrading one in the same body still hold it as their context
   item — they read the copy through it (function-5003: an xsl:if test
   degraded, the copy-of after it asked CHILD-NODES of a :done node)."
  (let ((copy (%stream-snapshot-1 node stylesheet)))
    (setf (nav:stream-snapshot-of node) copy)
    copy))

(defun %stream-snapshot-1 (node stylesheet)
  "STREAM-SNAPSHOT's copy, by node kind."
  (ecase (nav:stn-kind node)
    (:document
     (let* ((src (nav:stn-source node))
            ;; at the stream's own LOCATION: without it a relative
            ;; external entity the producer read could not be read here
            ;; (XML 1.0 §4.2.2; X12, 2026-10-15)
            ;; the whole document: a bounded source's octets are only its
            ;; head, so it is read again (G1, 2026-10-21)
            (doc (nav:scaffold-parse (nav:stream-source-document-octets src)
                                     :location (nav:ss-location src))))
       (nav:stream-skip node)
       (let ((base (nav:base-uri node)))
         (when base (setf (nav:base-uri doc) base)))
       ;; The streamed document's unparsed entities, resolved when it was
       ;; opened — not the re-parse's own, which saw octets and no
       ;; location, so its system identifiers are as written.
       (setf (nav:unparsed-entities doc) (nav:unparsed-entities node))
       ;; stripped only where the STREAM was: a principal source (the
       ;; tree path strips it) yes, an xsl:source-document no (the tree
       ;; path reads it through fn:doc, unstripped — parity first)
       (let ((tree (if (and stylesheet (nav:ss-strip-decision src))
                       (strip-source-tree doc stylesheet)
                       doc))
             (validate (nav:ss-snapshot-validator src)))
         ;; a VALIDATED stream's snapshot is the tree route's validated
         ;; copy (STREAMED-SNAPSHOT-VALIDATOR), judged after the drain
         ;; above, so what the stream finds is raised first; until
         ;; 2026-10-21 (W3b) it was the unvalidated re-parse, and
         ;; `//PRICE instance of element(*, xs:decimal)+' answered false
         ;; (XSLT30TS stream-101)
         (if validate (funcall validate tree) tree))))
    (:element
     (let* ((builder (nav:make-piece-builder))
            (ancestors (reverse (loop for a = (nav:parent-node node) then (nav:parent-node a)
                                      while (and a (eq (nav:node-type a) :element))
                                      collect a))))
       ;; a snapshot is a READING of the source, a copy under preserve
       ;; (XSLT 3.0 §18.4 fn:snapshot), whatever instruction degraded: a
       ;; literal result element's strip must not take the annotations its
       ;; copy carries (streamable-148; W3a, 2026-10-21)
       (let ((nav:*sink* builder)
             (nav:*copy-strips-annotations* nil)
             (nav:*construction-strips-annotations* nil))
         (dolist (a ancestors) (%stream-sink-open a (nav:stn-namespaces a) t))
         (%stream-sink-open node (nav:in-scope-namespace-bindings node))
         (%stream-sink-subtree node)
         (nav:sink-end-element)
         (dolist (a ancestors) (declare (ignore a)) (nav:sink-end-element)))
       ;; The snapshot's document is a copy of the stream's, so it has its
       ;; unparsed entities (XSLT30TS sf-unparsed-entity-03/04 ask of
       ;; `snapshot(.)' on the element).
       (nav:carry-unparsed-entities node (nav:piece-builder-root builder))
       (let ((cursor (nav:piece-builder-root builder)))
         (dolist (a ancestors)
           (declare (ignore a))
           (setf cursor (find :element (nav:child-nodes cursor) :key #'nav:node-type)))
         (find :element (nav:child-nodes cursor) :key #'nav:node-type))))))

(defun stream-degrade-context (ctx reason)
  "CTX refocused on a snapshot of its streamed context node, REASON
   counted. The tree evaluator takes it from here.

   fn:current(), when it IS that node, moves to the snapshot with it.
   The pin lives in the xpath-runtime, a copy per focus (WITH-XPATH-
   CONTEXT at the for-each / template boundary), so the rest of THIS
   focus's body sees the copy and nothing outside does. Without this the
   original stayed pinned, :done — `copy-of select=\"current()\"' copied
   an empty element and `current()/PRICE' was the second read the
   stream refuses (sf-current-003/004, 2026-09-09)."
  (note-stream-degrade reason)
  (let* ((node (transform-context-context-node ctx))
         (copy (stream-snapshot node (transform-context-stylesheet ctx)))
         (sub (copy-transform-context ctx))
         (rt cl-xml-vocabularies/fn:*xpath-runtime*))
    (setf (transform-context-context-node sub) copy)
    (when (eq (cl-xml-vocabularies/fn:xpath-runtime-xslt-current-node rt) node)
      (setf (cl-xml-vocabularies/fn:xpath-runtime-xslt-current-node rt) copy))
    ;; §18.2.2: the initial mode's use-accumulators restricts the TREE
    ;; the initial match selection came from; the copy is that tree,
    ;; so it carries the restriction (mode-1107b: `use-accumulators=""'
    ;; then accumulator-after() must be XTDE3362, and the copy's root
    ;; answered unrestricted, 2026-09-09)
    (let ((entry (assoc (nav:root node) *initial-selection-accumulators* :test #'eq)))
      (when entry
        (push (cons (nav:root copy) (cdr entry)) *initial-selection-accumulators*)))
    sub))

(defun stream-degrade-eval (ir ctx reason)
  (eval-xpath-in-context ir (stream-degrade-context ctx reason)))

;;; ------------------------------------------------------------------
;;; The expression door — EVAL-XPATH-IN-CONTEXT's streamed arm
;;; ------------------------------------------------------------------

(defun %stream-items-value (items)
  (cond ((null items) nil)
        ((null (cdr items)) (car items))
        (t items)))

(defun %stream-splice-eval (ir var value node ctx &optional more)
  "IR evaluated by the tree evaluator with VAR bound to VALUE — NODE as
   the context item, the instruction's own position, size and pinned
   current. MORE, an alist (VAR . VALUE), binds further variables (a
   :FOLD-LEFT chunk's accumulator, L1)."
  (let* ((env (reduce (lambda (env b) (xeval::env-bind-variable env (car b) (cdr b)))
                      more
                      :initial-value (xeval::env-bind-variable (xpath-env-from-context ctx) var value)))
         (rt cl-xml-vocabularies/fn:*xpath-runtime*))
    (cl-xml-vocabularies/fn:with-xpath-context
        (:context-item node
         :context-position (transform-context-position ctx)
         :context-size (transform-context-size ctx)
         :xslt-current-node
           (or (cl-xml-vocabularies/fn:xpath-runtime-xslt-current-node rt) node))
      (xeval:eval-xpath-ir ir env))))

(defun %stream-splice (plan items node ctx)
  "The value of PLAN's expression given its kernel's ITEMS: the items
   themselves when the kernel is the whole expression, else the rest of
   the expression evaluated by the tree evaluator with the kernel's
   value bound to the plan's variable (%STREAM-SPLICE-EVAL)."
  (if (null (sk-parent plan))
      (%stream-items-value items)
      (%stream-splice-eval (sk-rewritten plan) (sk-var plan) (%stream-items-value items) node ctx)))

(defun %stream-map-ctor-parts (ir ctx)
  "(values OPS PARTS) when IR is a map constructor whose keys and values
   are each motionless, or consuming and — a value — grounded: OPS the
   consuming ones as operands, (IR . USAGE) each restamped, a key
   absorbed and a value copied (XSLT 3.0 §19.8.4.24 Streamability of
   xsl:map-entry), PARTS the same sub-forms bare, in order. NIL when IR
   is no such constructor or none of its parts consumes. The one owner of
   that reading, for the expression door (%STREAM-MAP-CTOR-DOOR) and a
   group body (%STREAM-GROUP-MAP-CTOR-EXPANSION, internal record of 2026-12-02 H8)."
  (let ((m (%stream-unwrap ir)) (consuming '()))
    (when (and (consp m) (eq (car m) :map-ctor) (cdr m) (every #'consp (cdr m)))
      (loop for (k . v) in (cdr m)
            do (loop for (part . usage) in (list (cons k :absorption) (cons v :copy))
                     do (case (stream-sweep part ctx)
                          (:motionless)
                          (:consuming
                           (if (or (eq usage :absorption) (eq (stream-posture part ctx) :grounded))
                               (push (cons part usage) consuming)
                               (return-from %stream-map-ctor-parts nil)))
                          (t (return-from %stream-map-ctor-parts nil)))))
      (when consuming
        (values (mapcar (lambda (p) (cons (%stream-restamped-node ir (car p) (car p)) (cdr p)))
                        (reverse consuming))
                (mapcar #'car (reverse consuming)))))))

(defun %stream-map-ctor-rewritten (ir parts vars)
  "IR with each of PARTS (EQ sub-forms) replaced by a reference to the
   variable of VARS at its position. One pass: %STREAM-REWRITE-IR copies
   every cons, so a second would find no part EQ to its original."
  (labels ((rw (x)
             (let ((i (position x parts :test #'eq)))
               (cond (i (list :variable (nth i vars)))
                     ((consp x) (cons (rw (car x)) (rw (cdr x))))
                     (t x)))))
    (rw ir)))

(defun %stream-map-ctor-door (ir ctx)
  "(values VALUE T) when IR is a map constructor whose keys and values are
   each motionless, or consuming and — a value — grounded, and the
   consuming ones can be computed in one pass (STREAM-PRECOMPUTE, the
   fan-out's): the constructor evaluated with each of those bound to its
   value. Else NIL, and the ordinary door decides. XSLT 3.0 §19.8.8.17
   Streamability of Map Constructors: the posture and sweep of `the
   equivalent xsl:map instruction'; XSLT 3.0 §19.8.4.23 Streamability of
   xsl:map: `grounded and the widest sweep of the xsl:map-entry children'
   — `it is possible to compute multiple map entries in a single pass of
   the streamed input document'; XSLT 3.0 §19.8.4.24 Streamability of
   xsl:map-entry: the key's usage absorption, the select's navigation, so
   a consuming value must be grounded. Until internal record of 2026-12-02 H8 a constructor
   with more than one consuming entry had no single consuming kernel: the
   whole-document snapshot."
  (multiple-value-bind (ops parts) (%stream-map-ctor-parts ir ctx)
    (when ops
      (multiple-value-bind (table reason) (stream-precompute ops ctx)
        (unless reason
          (note-stream-door :map-ctor)
          (let* ((vars (mapcar (lambda (p) (declare (ignore p)) (make-symbol "STREAM-MAP-ENTRY")) parts))
                 (rewritten (%stream-map-ctor-rewritten ir parts vars))
                 (bindings (mapcar (lambda (op var) (cons var (%stream-precomputed-value (gethash (car op) table)))) ops vars)))
            (values (%stream-splice-eval rewritten (car (first bindings)) (cdr (first bindings))
                                         (transform-context-context-node ctx) ctx (rest bindings))
                    t)))))))

(defun %stream-decided-if-p (ir ctx)
  "Is IR — stamps peeled — a conditional `if (C) then T else E' whose test
   C is motionless? Then the door decides C where the node stands (XSLT
   3.0 §19.8.8.3 Streamability of if expressions: C's usage inspection)
   and evaluates only the chosen branch, an expression of its own, through
   the door (%STREAM-UNSNAPSHOTTED-VALUE): XPath 3.1 §3.12 Conditional
   Expressions returns the chosen branch's value and evaluates no other
   (internal record of 2026-12-02 H16)."
  (let ((inner (%stream-unwrap ir)))
    (and (consp inner) (eq (car inner) :if) (= (length inner) 4)
         (eq (stream-sweep (%stream-restamped-node ir (second inner) (second inner)) ctx)
             :motionless))))

(defun %stream-unsnapshotted-value (plan ir node ctx)
  "IR's value over NODE where PLAN would take the snapshot but IR is a
   call on a stylesheet function over the context node (%STREAM-FOCUS-
   CALL-PLAN-P: the call evaluated with the node, its body's focus;
   internal record of 2026-12-02 H5) or a conditional with a motionless test
   (%STREAM-DECIDED-IF-P: the test decided by the evaluator's own effective
   boolean value, then the chosen branch, restamped, through the door;
   internal record of 2026-12-02 H16)."
  (if (%stream-focus-call-plan-p plan ir ctx)
      (progn (note-stream-door :function-focus)
             (%stream-splice-eval ir 'stream-focus-call nil node ctx))
      (let* ((inner (%stream-unwrap ir))
             (test (%stream-if-test (%stream-restamped-node ir (second inner) (second inner)) ctx))
             (branch (if test (third inner) (fourth inner))))
        (note-stream-door :decided-if)
        (eval-xpath-in-context (%stream-restamped-node ir branch branch) ctx))))

(defun streamed-eval-xpath (ir ctx)
  "IR, whose sweep is consuming, over CTX's open streamed context node:
   the kernel's values through the usage its parent gives them, spliced
   into the rest of the expression as a variable; a kernel that IS the
   whole expression answers through the caller's declared usage
   (*STREAM-USAGE*). Any shape or usage this file does not stream takes
   the counted snapshot. A map constructor whose consuming entries are
   computed in one pass answers first (%STREAM-MAP-CTOR-DOOR, internal record of 2026-12-02)."
  (multiple-value-bind (value ok) (%stream-map-ctor-door ir ctx)
    (when ok (return-from streamed-eval-xpath value)))
  (let* ((node (transform-context-context-node ctx))
         (plan (stream-kernel-plan ir ctx))
         (usage (cond ((sk-parent plan) (sk-usage plan))
                      ;; fn:copy-of's copies are grounded: kept as they are
                      ;; under any declared usage but absorption (G13)
                      ((%stream-kernel-copies-p (sk-kernel plan))
                       (if (eq *stream-usage* :absorption) :absorption :copy))
                      (t *stream-usage*))))
    (cond
      ((eq (sk-kernel plan) :drain)
       ;; accumulator-after: the subtree passes (the tap steps the
       ;; accumulator), then the tree evaluator reads the after-value
       (note-stream-door :drain)
       (nav:stream-skip node)
       (eval-xpath-in-context ir ctx))
      ;; a stylesheet function called on the context node, a conditional
      ;; decided first: what the plan would snapshot, evaluated otherwise
      ;; (internal record of 2026-12-02 H5, H16)
      ((and (or (sk-reason plan) (not (member usage '(:absorption :inspection :copy))))
            (or (%stream-focus-call-plan-p plan ir ctx) (%stream-decided-if-p ir ctx)))
       (%stream-unsnapshotted-value plan ir node ctx))
      ((sk-reason plan) (stream-degrade-eval ir ctx (sk-reason plan)))
      ((not (member usage '(:absorption :inspection :copy)))
       (stream-degrade-eval ir ctx (format nil "usage ~(~a~) of a kernel under ~a~@[ in ~a~]"
                                           (or usage "no declared usage")
                                           (ir-label (or (sk-parent plan) (%stream-unwrap ir)))
                                           ;; the instruction whose select it is — where a
                                           ;; missing usage declaration would go
                                           (and (null (sk-parent plan)) (boundp '*current-instruction*)
                                                (consp *current-instruction*)
                                                (ir-label *current-instruction*)))))
      (t
       (note-stream-door (if (sk-parent plan) :splice :kernel))
       ;; fn:has-children of the node, asked by the rest of the
       ;; expression after the walk, decided now (internal record of 2026-12-02 H6)
       (when (sk-peeks plan) (nav:stream-has-children-p node))
       (multiple-value-bind (consume finish) (%stream-splice-consumer plan node ctx)
         (stream-walk (%sk-walk-kernel plan) node ctx (%stream-walk-usage plan usage) consume)
         (funcall finish))))))

;;; ------------------------------------------------------------------
;;; The transmission door — instructions that iterate a selection
;;; ------------------------------------------------------------------

(defun select-items-list (val)
  "An XPath value as a proper list of items."
  (cl-xml-vocabularies/eval::flatten-xpath-sequence val))

(defun %stream-copy-returning-parent-p (plan)
  "Is PLAN's parent fn:copy-of or fn:snapshot — a call whose value is the
   kernel's COPIES themselves? The walker's copy is xsl:copy-of's piece
   copy: under a document, no ancestors, no accumulator values. XSLT 3.0
   §18.4 fn:snapshot copies `with copy-namespaces set to yes,
   copy-accumulators set to yes' and gives the copy `a corresponding
   ancestor' for every ancestor of N; XSLT 3.0 §18.3 fn:copy-of copies with
   copy-accumulators set to yes too. Measured 2026-10-21 (G3): handed the
   piece copy, accumulator-046s/047s lost their accumulator values and
   sf-snapshot-0102/0202/0209 and si-for-each-807 their ancestors."
  (and (%stream-fn-copy-kind (sk-parent plan)) t))

(defun %stream-fn-copy-kind (ir)
  ":COPY-OF or :SNAPSHOT when IR calls fn:copy-of or fn:snapshot — the two
   fn: calls whose value is copies of their argument's nodes (XSLT 3.0
   §18.3, XSLT 3.0 §18.4) — else NIL. The one place their names are read,
   by the call's RESOLVED prefix and local name (G3's key shape; G13
   reads it too, 2026-10-22)."
  (and (consp ir) (xeval:call-ir-p ir)
       (equal (xeval::%usage-prefix (xeval:call-name ir)) "fn")
       (cdr (assoc (xeval::%fn-local-name (xeval:call-name ir))
                   '(("copy-of" . :copy-of) ("snapshot" . :snapshot))
                   :test #'string=))))

(defvar *stream-snapshot-irs* (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "A select's IR → its snapshot(select) IR (%STREAM-SNAPSHOT-IR), one per
   select, so the kernel plan cached by IR identity is made once.")

(defun %stream-snapshot-ir (ir)
  "fn:snapshot(IR), the call inside IR's static-context stamps (those
   %STREAM-UNWRAP peels), so the walk takes it as fn:snapshot over a
   walked kernel (%STREAM-COPY-OF-ARG; S1). XSLT 3.0 §18.4 fn:snapshot:
   `snapshot($input) is equivalent to $input ! internal:snapshot-item(.)'
   (internal record of 2026-12-02 H5)."
  (or (gethash ir *stream-snapshot-irs*)
      (setf (gethash ir *stream-snapshot-irs*)
            (labels ((wrap (x)
                       (cond ((and (consp x) (eq (car x) :xpath-1.0-compat))
                              (list (first x) (wrap (second x))))
                             ((and (consp x) (member (car x) +stream-stamp-heads+))
                              (list (first x) (second x) (wrap (third x))))
                             (t (xeval:make-call-ir "snapshot" x)))))
              (wrap ir)))))

(defun stream-snapshot-walkable-p (select-ir ctx)
  "Does the walk take fn:snapshot(SELECT-IR) whole, over CTX's open
   streamed node — a kernel with no parent, no reason against it? Then
   the snapshot a collected selection keeps (XSLT 3.0 §18.4) is the
   walk's own, grafted item by item (S1), not the context's (internal record of 2026-12-02
   H13; internal record of 2026-12-02 R2's `xsl:sequence of streamed nodes collected')."
  (let ((plan (stream-kernel-plan (%stream-snapshot-ir select-ir) ctx)))
    (and (sk-kernel plan) (not (eq (sk-kernel plan) :drain))
         (null (sk-reason plan)) (null (sk-parent plan))
         t)))

(defun stream-grounded-select-p (select-ir ctx)
  "Is SELECT-IR, a selection the walk does not take as a whole, an
   expression over one kernel whose value the expression door computes —
   a kernel under a parent, no reason, a usage the door streams
   (absorption, inspection, copy) — and which delivers no streamed node?
   XSLT 3.0 §19.7 Grounded Consuming Constructs: `A construct is grounded
   if the items it delivers do not include nodes from a streamed
   document'. A parent that absorbs or inspects its kernel delivers
   atomic values or new nodes; one that copies it delivers what it builds
   from the copies, except fn:copy-of and fn:snapshot, which deliver the
   copies (%STREAM-COPY-RETURNING-PARENT-P). Any other parent — one that
   navigates, as a square array constructor's member does (XSLT 3.0
   §19.8.1's table, `[N, N, …]') — is answered by the select's own posture:
   grounded, the typing kernel's (STREAM-POSTURE), when what it delivers
   holds no streamed node, so a member's copies kept in an array are
   (internal record of 2026-12-02 H7: until then `shape square-array', the whole-document
   snapshot)."
  (let ((plan (stream-kernel-plan select-ir ctx)))
    (and (null (sk-reason plan))
         (if (sk-parent plan)
             ;; the usage the PARENT gives: a grounded kernel's own
             ;; (%STREAM-PLAN-USAGE, L1) says nothing of what a parent
             ;; that navigates delivers — its other operands' nodes
             (and (not (%stream-copy-returning-parent-p plan))
                  (or (member (stream-kernel-usage (sk-parent plan) (sk-index plan))
                              '(:absorption :inspection :copy))
                      ;; ... which the select's own posture answers (H7)
                      (and (member (sk-usage plan) '(:absorption :inspection :copy))
                           (eq (stream-posture select-ir ctx) :grounded))))
             ;; the whole selection a kernel delivering fn:copy-of's
             ;; copies (G13)
             (%stream-kernel-copies-p (sk-kernel plan)))
         ;; a boolean, not MEMBER's tail (G3's pins read T)
         t)))

(defun %stream-kernel-copies-p (kernel)
  "Does KERNEL, one the walk takes, deliver fn:copy-of's copies and
   grounded operands' items only — fn:copy-of over a walked kernel (G13),
   or a filter, a filter-category call, a comma or a set operator around
   one? Such a kernel is grounded (XSLT 3.0 §19.7: `A construct is
   grounded if the items it delivers do not include nodes from a streamed
   document'): the operands beside it were admitted grounded and
   motionless."
  (let ((k (and (consp kernel) (%stream-unwrap kernel))))
    (cond ((not (consp k)) nil)
          ((%stream-copy-of-arg k) t)
          ((eq (car k) :filter) (%stream-kernel-copies-p (second k)))
          ;; a map over copies whose operands read only the copy (internal record of 2026-12-02 H2)
          ((eq (car k) :simple-map)
           (multiple-value-bind (s maps) (%stream-map-split k)
             (and (%stream-kernel-copies-p s) (every #'%stream-subtree-only-p maps))))
          ((%stream-inserts-kernel k) (%stream-kernel-copies-p (%stream-inserts-kernel k)))
          ((%stream-sequence-function k) (%stream-kernel-copies-p (first (xeval:call-args k))))
          ((%stream-comma-kernel-index k)
           (%stream-kernel-copies-p (nth (%stream-comma-kernel-index k) (cdr k))))
          ((%stream-set-kernel-index k)
           (%stream-kernel-copies-p (nth (1+ (%stream-set-kernel-index k)) k)))
          ((%stream-if-kernel-index k)
           (%stream-kernel-copies-p (nth (+ 2 (%stream-if-kernel-index k)) k)))
          ;; two kernel branches (G19): when both do
          ((%stream-if-kernels-p k t)
           (and (%stream-kernel-copies-p (third k)) (%stream-kernel-copies-p (fourth k))))
          (t nil))))

(defun streamed-nodes-kept-p (select-ir ctx)
  "Does SELECT-IR's VALUE, kept whole, hold streamed nodes — a selection
   STREAMED-NODES-SELECT-P names that is not grounded
   (STREAM-GROUNDED-SELECT-P)? An instruction that keeps its selection's
   value whole — collected into a sequence, validated, typed — takes the
   counted snapshot for such a selection only; a grounded one is the
   expression door's value, read by EVAL-XPATH-IN-CONTEXT on the stream
   (G3, 2026-10-21: until then `count(a/t)' under xsl:copy-of inside a
   function snapshotted the document)."
  (and (streamed-nodes-select-p select-ir ctx)
       (not (stream-grounded-select-p select-ir ctx))))

(defun %stream-unwalked-items (select-ir ctx reason)
  "The items of SELECT-IR, a selection the walk does not take as a whole
   (REASON): the expression door's value when the selection is grounded
   (STREAM-GROUNDED-SELECT-P) — `count(head(//PRICE))' under xsl:copy-of
   streams as it does under xsl:value-of — else the counted snapshot's.
   Until 2026-10-21 (G3) every such selection took the snapshot: an
   xsl:copy-of, xsl:sequence or xsl:for-each over a count, a sum or a
   comparison of the document's rows held the whole document."
  (select-items-list
   (if (stream-grounded-select-p select-ir ctx)
       (streamed-eval-xpath select-ir ctx)
       (eval-xpath-in-context select-ir (stream-degrade-context ctx reason)))))

(defun stream-select-items (select-ir ctx fn &key (usage :transmission) climbing-ok)
  "SELECT-IR, consuming, over CTX's open streamed context node: FN is
   called with (ITEM POSITION SIZE) per selected node as it arrives,
   SIZE -1 because a stream's size is known only at its end (FN:LAST
   refuses it). USAGE :transmission hands the open node over;
   :copy (xsl:copy-of, xsl:sequence into a tree) hands a grounded piece
   copy over, nested matches of a crawling selection included (see
   STREAM-WALK). A shape the walk does not evaluate is the expression
   door's value when it is grounded, else the subtree snapshot's, counted
   (%STREAM-UNWALKED-ITEMS)."
  ;; fn:current() at the select's outer focus is `.' (internal record of 2026-12-02 H11)
  (setf select-ir (%stream-current-as-dot select-ir ctx))
  ;; A COMMA SEQUENCE with one consuming operand — `x/@v, $extra/@v',
  ;; `$extra, /a/b' — delivers its operands in order: a motionless one
  ;; from the tree evaluator (it reads nothing below the context), the
  ;; consuming one from the walk (XPath 3.1 §3.4.1: concatenation keeps
  ;; the operands' order, no sorting).
  (let ((inner (%stream-unwrap select-ir)))
    (when (and (consp inner) (eq (car inner) :sequence)
               (= 1 (count :consuming (cdr inner)
                           :key (lambda (op) (stream-sweep op ctx))))
               (every (lambda (op) (member (stream-sweep op ctx) '(:motionless :consuming)))
                      (cdr inner)))
      (let ((pos 0))
        (dolist (op (cdr inner))
          (if (eq (stream-sweep op ctx) :consuming)
              ;; the consuming operand: walked when its shape is one the
              ;; walk evaluates, else the counted snapshot — checked
              ;; BEFORE anything is read, as for a lone select
              (let* ((norm (%stream-normalize-focus-calls (%stream-self-copies op)))
                     (reason (stream-kernel-unsupported norm)))
                (if reason
                    (dolist (item (%stream-unwalked-items op ctx reason))
                      (funcall fn item (incf pos) -1))
                    (progn
                      (note-stream-door :transmission)
                      (stream-walk norm (transform-context-context-node ctx) ctx usage
                                   (lambda (item p) (declare (ignore p))
                                     (funcall fn item (incf pos) -1))))))
              (dolist (item (select-items-list (eval-xpath-in-context op ctx)))
                (funcall fn item (incf pos) -1)))))
      (return-from stream-select-items nil)))
  ;; CLIMBING-OK: the caller reads each item where it stands (internal record of 2026-12-03 H11)
  (let* ((normalized (%stream-normalize-focus-calls (%stream-self-copies select-ir)))
         (reason (stream-kernel-unsupported normalized climbing-ok)))
    (if reason
        (let* ((items (%stream-unwalked-items select-ir ctx reason))
               (size (length items)))
          (loop for item in items
                for pos from 1
                do (funcall fn item pos size)))
        (progn
          (note-stream-door :transmission)
          (stream-walk normalized (transform-context-context-node ctx) ctx usage
                       (lambda (item pos) (funcall fn item pos -1)))))))

(defun %stream-motionless-body-p (body ctx)
  "Is BODY, xsl:for-each's sequence constructor read as a fan-out branch
   (STREAM-BRANCH-OPERANDS), free of any consuming operand and of any
   instruction the fan-out refuses? It then reads each item where it
   stands, so a climbing select may hand its open ancestors over: XSLT
   3.0 §19.8.4.18 Streamability of xsl:for-each, `The sweep of the
   instruction is the wider of the sweep of the select expression and the
   sweep of the contained sequence constructor' (internal record of 2026-12-03 H11)."
  (multiple-value-bind (operands reason) (stream-branch-operands body ctx)
    (and (null reason) (null operands))))

(defun map-selected-items (select-ir ctx fn &optional body)
  "Evaluate SELECT-IR in CTX and call FN with (ITEM POSITION SIZE) per
   item — streamed when the context is an open stream-node the select
   consumes, from the materialised list otherwise. A select a streamed
   group body's per-member instruction already ran over (its output in
   *STREAM-PRECOMPUTED*, %STREAM-GROUP-RUN) emits that output instead.
   BODY, xsl:for-each's sequence constructor: when it is motionless
   (%STREAM-MOTIONLESS-BODY-P) a climbing select is walked, each item
   read where it stands (XSLT 3.0 §19.8.4.18; internal record of 2026-12-03 H11)."
  (let ((out (and *stream-precomputed* (gethash select-ir *stream-precomputed*))))
    (when (stream-group-output-p out)
      (return-from map-selected-items (%stream-emit-group-output out))))
  (if (consuming-select-p select-ir ctx)
      (stream-select-items select-ir ctx fn
                           :climbing-ok (and body (%stream-motionless-body-p body ctx)))
      (let* ((items (select-items-list (eval-xpath-in-context select-ir ctx)))
             (size (length items)))
        (loop for item in items
              for pos from 1
              do (funcall fn item pos size)))))

(defun %stream-append-attribute (builder attribute)
  "The deep copy of ATTRIBUTE, one of a streamed element's (or a streamed attribute copied
   alone), into BUILDER. One that answers is-id or is-idrefs (NAV:NODE-ID-KIND: a DTD ID,
   internal record of 2026-12-08) or carries a validated stream's annotation (an xs:ID's is-id is its annotation's,
   internal record of 2026-12-09) is copied by APPEND-COPIED-ATTRIBUTE, the tree's door, so it keeps what
   %COPIED-ATTRIBUTE-CARRY says a copy does — the annotation where the copy preserves
   (NAV:*COPY-STRIPS-ANNOTATIONS* unset), else the is-id / is-idrefs the annotation implies;
   every other attribute, nearly all of them, goes by its parts (%STREAM-ATTRIBUTE-PARTS), with
   no string made of its name.
   spec:xslt-30#copy-of “11.9.2 Deep Copy”: `The values of the is-id, is-idrefs, and nilled
   properties of the new element depend on the values of the validation and type attributes, as
   defined in 25.4 Validation.'; spec:xslt-30#validating-using-validation-attribute “25.4.1.1”,
   preserve: `In the case of xsl:copy-of, all the nodes that are copied will retain their type
   annotations unchanged. The values of their nilled, is-id and is-idrefs properties are also
   unchanged.'; spec:xslt-30#stripping-annotations, strip: `The values of the is-id and
   is-idrefs properties are not changed.' Until internal record of 2026-12-08 STREAM-COPY-ITEM and
   %STREAM-OPEN-ELEMENT-COPY wrote the name and value only, and a streamed DTD ID copied by
   xsl:copy-of was no ID (internal record of 2026-12-08); until internal record of 2026-12-09 a validated stream's xs:ID was no ID
   after it, nor kept its annotation under preserve (internal record of 2026-12-09 s1/table.md)."
  (if (or (nav:node-id-kind attribute)
          (let ((ann (nav:type-annotation attribute)))
            (and ann (not (eq ann (nav:default-type-annotation attribute))))))
      (append-copied-attribute builder attribute (not nav:*copy-strips-annotations*))
      (multiple-value-call #'append-attribute builder (%stream-attribute-parts attribute))))

(defun %stream-carry-element-annotation (node builder)
  "The copy of the streamed element NODE, just opened in BUILDER by %STREAM-OPEN-ELEMENT-COPY,
   takes NODE's validated annotation when the copy preserves — no NAV:*COPY-STRIPS-ANNOTATIONS*,
   no enclosing NAV:*CONSTRUCTION-STRIPS-ANNOTATIONS* — on the piece sink, as door 2's sink
   (%STREAM-SINK-ANNOTATIONS) says it and the tree's deep copy (%PB-CARRY-ANNOTATION) keeps it;
   an annotation that is its kind's unvalidated default (an EQ test) is not said, so an
   unvalidated stream's copy is unchanged. An xs:ID-typed element then has is-id by it.
   spec:xslt-30#validating-using-validation-attribute “25.4.1.1”, preserve: `In the case of
   xsl:copy-of, all the nodes that are copied will retain their type annotations unchanged. The
   values of their nilled, is-id and is-idrefs properties are also unchanged.'
   spec:xslt-30#built-in-templates-deep-copy “6.7.2”: the rule is `<xsl:copy-of select=\".\"
   validation=\"preserve\"/>'. Until internal record of 2026-12-09 (decision of 2026-12-09) door 1 wrote the element by name
   alone, so the streamed deep-copy rule's copy of a validated element was xs:untyped and an
   xs:ID-typed element no ID. Under strip nothing is said here: the is-id a stripped element
   keeps is internal record of 2026-12-09's question, not this rule."
  (unless (or nav:*copy-strips-annotations* nav:*construction-strips-annotations*)
    (let ((ann (nav:type-annotation node)))
      (when (and ann (not (eq ann (nav:default-type-annotation node))))
        (let ((pb (nav:open-piece-builder builder)))
          (when pb
            (nav:annotate-current-element pb (car ann) (cdr ann))))))))

;;; ------------------------------------------------------------------
;;; Copying a streamed node into a result builder
;;; ------------------------------------------------------------------

(defun %stream-open-element-copy (node builder top-p)
  (let ((prefix (nav:stn-prefix node)))
    (append-element builder (nav:stn-uri node) (nav:stn-local node) prefix)
    (%stream-carry-element-annotation node builder)
    (if top-p
        (when *copy-namespaces*
          (copy-namespace-nodes builder (nav:in-scope-namespace-bindings node) prefix))
        (loop for (p . u) in (nav:stn-namespaces node)
              unless (and (zerop (length u)) (%stream-no-default-around-p node))
                do (append-namespace builder p u)))
    (dolist (a (nav:attributes node))
      (%stream-append-attribute builder a))))

(defun %stream-no-default-around-p (node)
  "Has the parent of the streamed element NODE no default namespace? An
   xmlns=\"\" on NODE then undoes nothing, and its copy below the copied node
   records none: it is no namespace node, and would stop the default the copy's
   new parent hands down (NAV:*STYLESHEET-NAMESPACE-NODES*)."
  (zerop (length (nav:namespace-uri-for-prefix (nav:parent-node node) ""))))

(defun stream-copy-element (node builder)
  "A deep copy of the open streamed element NODE into BUILDER, as the
   events arrive; NODE ends :done."
  (%stream-open-element-copy node builder t)
  (unwind-protect
       (when (nav:stream-node-open-p node)
         (nav:stream-map-events
          node
          (lambda (kind &rest args)
            (ecase kind
              (:start (%stream-open-element-copy (first args) builder nil))
              (:end (pop-element builder))
              (:text (append-text builder (first args)))
              (:comment (append-comment builder (first args)))
              (:pi (append-processing-instruction builder (first args) (second args)))))))
    (pop-element builder)))

(defun stream-copy-item (item builder)
  "xsl:copy-of's deep copy of one selected ITEM into BUILDER, for a
   streamed node by transduction; anything else as EMIT-RESULT-SEQUENCE
   would."
  (cond ((nav:stream-node-p item)
         (ecase (nav:stn-kind item)
           (:document
            (nav:stream-map-children item (lambda (c) (stream-copy-item c builder))))
           (:element (stream-copy-element item builder))
           (:text (append-text builder (nav:string-value item)))
           (:comment (append-comment builder (nav:string-value item)))
           (:processing-instruction
            (append-processing-instruction builder (nav:local-name item)
                                           (nav:string-value item)))))
        ((nav:stream-attribute-p item)
         (%stream-append-attribute builder item))
        (t (emit-result-sequence builder (list item)))))

;;; ------------------------------------------------------------------
;;; The built-in rules over a streamed node (XSLT 3.0 §6.7)
;;; ------------------------------------------------------------------

(defparameter +stream-fan-out-refused-heads+
  '(:for-each :for-each-group :iterate :apply-templates :call-template :next-match
    :apply-imports :perform-sort :merge :source-document :analyze-string :evaluate
    :fork :map :copy)
  "Instructions a fan-out branch cannot carry: they change the focus or
   run a body written elsewhere, so their consuming operands are not the
   fan-out's context node's to compute. A branch holding one takes the
   counted snapshot.")

(defparameter +stream-fan-out-usages+
  '((:value-of . :absorption) (:avt . :absorption) (:expr . :absorption) (:tvt . :absorption)
    (:xsl-attribute . :absorption) (:xsl-comment . :absorption) (:xsl-pi . :absorption)
    (:xsl-message . :absorption) (:xsl-namespace . :absorption) (:xsl-element . :absorption)
    (:if . :inspection) (:when . :inspection) (:xsl-assert . :inspection)
    (:copy-of . :copy)
    ;; xsl:sequence of streamed nodes into a fan-out's result is a COPY:
    ;; the nodes cannot outlive the pass (§19.8.4.20 — no branch returns
    ;; streamed nodes), and the tree path emits copies into the result
    ;; tree too (si-group-016: `xsl:sequence select="."' in a group body)
    (:xsl-sequence . :copy) (:map-entry . :navigation)
    ;; xsl:array / xsl:array-member retain what they select, as a map
    ;; entry's value does (spec:xslt-40#array-construction “Array Construction”, X40b)
    (:array . :navigation) (:array-member . :navigation))
  "The usage an instruction gives an operand that is its whole
   expression (XSLT 3.0 §19.8.4's operand usages, the ones the
   executor's doors declare through *STREAM-USAGE*); a kernel under an
   operator inside the operand takes the operator's usage instead
   (STREAM-KERNEL-USAGE). A variable's is type-determined.")

(defun %stream-variable-usage (form)
  "The type-determined usage of a variable binding's operand: (:variable
   name source as-type …) — absorption for an atomic type, navigation
   (kept as nodes) for none (XSLT 3.0 §19.8.4, as SA-TYPE-USAGE reads it
   for the analysis)."
  (let ((as (fourth form)))
    (if (stringp as)
        (or (ignore-errors (xeval::type-determined-usage (xeval::fn-seq-type-ir as)))
            :navigation)
        :navigation)))

;;; ------------------------------------------------------------------
;;; A group body's iterating instructions (internal record of 2026-10-26 S2)
;;; ------------------------------------------------------------------
;;;
;;; Two of the refused heads can join a streamed group body after all.
;;; XSLT 3.0 §19.8.4.19 gives a group body's call on current-group() the
;;; posture and sweep of the population (§19.8.9.4: `the sweep and
;;; posture of C are the sweep and posture of the select expression of
;;; F'), so an xsl:for-each or xsl:apply-templates over current-group()
;;; consumes the members, striding, once — and in a declared-streamable
;;; construct an invocation `sets the current group to absent' (XSLT 3.0
;;; §14.2.1), so the templates it reaches cannot ask for the group. Such
;;; an instruction is run on each member AS IT PASSES, its output kept as
;;; the group's content until the body reaches it (%STREAM-GROUP-FEED,
;;; %STREAM-GROUP-RUN, MAP-SELECTED-ITEMS). One whose select is GROUNDED
;;; iterates no streamed node at all (XSLT 3.0 §19.7): its select and
;;; with-params are operands like any other.

(defun %stream-ir-mentions-p (form pred)
  "Does FORM, an IR tree, hold a sub-form satisfying PRED?"
  (labels ((walk (x)
             (or (funcall pred x)
                 (and (consp x) (or (walk (car x)) (walk (cdr x)))))))
    (walk form)))

(defun %stream-call-named-p (x name)
  "Is X the IR of a call on the function whose local name is NAME?"
  (and (consp x) (xeval:call-ir-p x)
       (let ((h (xeval:call-name x)))
         (or (and (stringp h) (string= h name))
             (and (consp h) (eq (car h) :qfunc) (equal (third h) name))))))

(defun %stream-member-unsafe-p (x)
  "Would X, read while ONE member passes, need the group or its size —
   fn:current-group() (the group is not yet whole) or fn:last()?"
  (or (%stream-current-group-call-p x) (%stream-call-named-p x "last")))

(defun %stream-group-except-first-p (k)
  "Is K, stamps peeled, `current-group() except .'? In a group body XSLT
   3.0 §14.1 makes `.' the group's initial item, and the current group is
   in population order — document order for a streamed population — so
   the except (XPath 3.1 §3.4.2: the first operand's nodes not in the
   second, in document order) is every member but the first:
   current-group()[position() gt 1] (internal record of 2026-12-02 H16)."
  (and (consp k) (eq (car k) :except) (= (length k) 3)
       (%stream-current-group-call-p (%stream-unwrap (second k)))
       (equal (%stream-unwrap (third k)) '(:context-item))))

(defun %stream-group-striding-select-p (select ctx)
  "Is SELECT fn:current-group() itself, or current-group()[P] with ONE
   predicate P decidable per member (no fn:last, no current-group), and
   striding — the members, as a group body's §19.8.9.4 call reads them?"
  (let ((k (%stream-unwrap select)))
    (or (%stream-group-except-first-p k)
        (and (consp k)
             (or (%stream-current-group-call-p k)
                 (and (eq (car k) :filter) (= (length k) 3)
                      (%stream-current-group-call-p (%stream-unwrap (second k)))
                      (not (%stream-ir-mentions-p (third k) #'%stream-member-unsafe-p))))
             (eq (stream-posture select ctx) :striding)))))

(defun %stream-group-instruction-p (form content ctx)
  "Is FORM, met in a streamed group body (XEVAL::*STREAM-CURRENT-GROUP*
   bound) in a node constructor's content (CONTENT), an xsl:for-each or
   xsl:apply-templates over the members (%STREAM-GROUP-STRIDING-SELECT-P),
   unsorted, with no xsl:with-param, whose for-each body asks neither for
   the group nor for its size? It is then run per member. CONTENT
   matters because the member's output is kept as CONTENT: merged as a
   node's content is, which a sequence-valued parent would not do."
  (and content xeval::*stream-current-group*
       (member (car form) '(:for-each :apply-templates))
       (consp (second form))
       (if (eq (car form) :for-each)
           ;; (:for-each select sorts body)
           (and (null (third form))
                (not (%stream-ir-mentions-p (fourth form) #'%stream-member-unsafe-p)))
           ;; (:apply-templates select mode sorts with-params)
           (and (null (fourth form)) (null (fifth form))))
       (%stream-group-striding-select-p (second form) ctx)))

(defun %stream-grounded-instruction-p (form ctx)
  "Is FORM an xsl:for-each, xsl:apply-templates or xsl:for-each-group
   whose select is GROUNDED (XSLT 3.0 §19.7: `A construct is grounded if
   the items it delivers do not include nodes from a streamed document'),
   not free-ranging, and — a for-each — whose sort keys and body do not
   ask for the group? What it iterates is then no streamed node; an
   xsl:for-each-group's own current-group() is its grounded members
   (XSLT 3.0 §19.8.4.19's first rule)."
  (and (member (car form) '(:for-each :apply-templates :for-each-group))
       (consp (second form))
       (eq (stream-posture (second form) ctx) :grounded)
       (member (stream-sweep (second form) ctx) '(:motionless :consuming))
       (or (not (eq (car form) :for-each))
           (not (%stream-ir-mentions-p (cddr form) #'%stream-current-group-call-p)))))

(defun %stream-content-position (head content)
  "Whether a form headed HEAD, met where CONTENT says, keeps its children
   in a node constructor's content: a literal result element, xsl:element,
   xsl:result-document, xsl:document set it; a plain list (a body) and the
   branching instructions keep it; every other instruction clears it."
  (cond ((not (keywordp head)) content)
        ;; an xsl:copy's body is its copy's content too (internal record of 2026-12-02 H12)
        ((member head '(:literal-result-element :xsl-element :result-document :document :copy)) t)
        ;; a fork's branches too: its result is their concatenation
        ;; (internal record of 2026-12-02 H13)
        ((member head '(:choose :when :otherwise :if :sequence :fork)) content)
        (t nil)))

(defstruct (stream-group-capture (:conc-name sgc-) (:constructor %make-stream-group-capture))
  "A per-member instruction's state in one group: the members SEEN so
   far (the predicate's position), the COUNT selected (the instruction's
   position), the BUILDER their output went to, inside one wrapper
   element so that attributes have somewhere to go."
  (seen 0) (count 0) (builder nil))

(defstruct (stream-group-output (:conc-name sgo-) (:constructor %make-stream-group-output (node)))
  "A per-member instruction's output for one group, the wrapper NODE
   whose attributes and children it is; what *STREAM-PRECOMPUTED* holds
   for the instruction's select when the body reaches it."
  node)

(defun %stream-group-member-selected-p (select item gpos ctx)
  "Does SELECT — current-group() or current-group()[P] — select ITEM, the
   group's member at GPOS? P is decided on the open member, position GPOS
   (XPath 3.1 §3.3.2: the predicate's focus is the group's sequence)."
  (let ((k (%stream-unwrap select)))
    (cond ((%stream-group-except-first-p k)
           ;; every member but the group's initial item (internal record of 2026-12-02 H16)
           (> gpos 1))
          ((not (eq (car k) :filter)) t)
          (t (let ((sub (establish-focus ctx item :position gpos :size -1)))
               (xeval::predicate-value-selects-p
                (let ((*stream-usage* :inspection))
                  ;; the predicate under the select's own stamps
                  (eval-xpath-in-context (subst (third k) k select :test #'eq) sub))
                gpos))))))

(defun %stream-run-instruction-on-item (instr item pos key ctx)
  "INSTR — a per-member xsl:for-each or xsl:apply-templates — on ITEM at
   POS, the group's key KEY current, through the instruction's own
   per-item step (FOR-EACH-RUN-ITEM, APPLY-TEMPLATE-TO-NODE)."
  (cl-xml-vocabularies/fn:with-xpath-context (:current-grouping-key key)
    (ecase (car instr)
      (:for-each (for-each-run-item (fourth instr) item pos -1 ctx))
      (:apply-templates
       ;; the template sees the group absent when the instruction is a
       ;; group-clearing invocation, as EXEC-INVOCATION arranges
       (let ((*clear-group-at-entry* (invocation-clears-group-p instr ctx)))
         (multiple-value-bind (regular tunnel) (resolve-with-params nil ctx)
           (apply-template-to-node item ctx
                                   :mode (apply-templates-dispatch-mode (third instr) ctx)
                                   :position pos :size -1
                                   :with-params regular :tunnel-params tunnel)))))))

(defun %stream-group-instruction-feed (instr cells i group item ctx)
  "ITEM, one member of GROUP, through the per-member instruction INSTR
   whose state is CELLS[I]: counted, selected or not, and when selected
   run with its output going to the group's capture."
  (let ((st (or (aref cells i)
                (setf (aref cells i)
                      ;; the builder calls write to NAV:*SINK*
                      (let* ((b (make-rtf-builder)) (nav:*sink* b))
                        (append-element b "" "group-content" nil)
                        (%make-stream-group-capture :builder b))))))
    (when (%stream-group-member-selected-p (second instr) item (incf (sgc-seen st)) ctx)
      (let ((nav:*sink* (sgc-builder st)))
        (%stream-run-instruction-on-item instr item (incf (sgc-count st)) (sg-binding group) ctx)))))

(defun %stream-group-capture-output (st)
  "The group's output of a per-member instruction whose state is ST (NIL:
   no member reached it)."
  (%make-stream-group-output
   (and st (let* ((b (sgc-builder st)) (nav:*sink* b))
             (pop-element b)
             (first (nav:child-nodes (rtf-result b)))))))

(defun %stream-emit-group-output (out)
  "OUT's content into the current sink, as the instruction would have
   produced it there: the wrapper's attributes, then its children."
  (let ((w (sgo-node out)))
    (when w
      (emit-sequence-items nav:*sink* (append (nav:attributes w) (nav:child-nodes w))))))

(defun %stream-group-body-binds-p (body operands)
  "Does BODY bind a variable (an xsl:variable or xsl:param instruction)
   outside the per-member instructions among OPERANDS? Such an
   instruction runs before the body does, where no binding of the body's
   is in scope yet."
  (let ((instrs (loop for (f . u) in operands when (eq u :instruction) collect f)))
    (labels ((walk (x)
               (cond ((not (consp x)) nil)
                     ((member x instrs :test #'eq) nil)
                     ((and (member (car x) '(:variable :param)) (consp (cdr x)) (cddr x)) t)
                     (t (or (walk (car x)) (walk (cdr x)))))))
      (walk body))))

(defun %stream-focus-keeping-copy-p (form)
  "Is FORM, met in a streamed group body (XEVAL::*STREAM-CURRENT-GROUP*
   bound), an xsl:copy with no select — (:copy use-sets namespaces NIL .
   body)? XSLT 3.0 §11.9.1 Shallow Copy: `The selected item is the item
   selected by evaluating the expression in the select attribute if
   present, or the context item otherwise', its attributes and children
   `not automatically copied', and the sequence constructor keeps the
   instruction's focus; XSLT 3.0 §19.8.4.12 Streamability of xsl:copy gives
   that item usage inspection. It changes no focus, so the walk goes
   through it, its body a node constructor's content (internal record of 2026-12-02 H12)."
  (and xeval::*stream-current-group*
       (eq (car form) :copy)
       (consp (cdr form)) (consp (cddr form)) (consp (cdddr form))
       (null (fourth form))))

(defun %stream-leaf-apply-p (form ctx)
  "Is FORM, met in a streamed group body, an xsl:apply-templates with no
   sort over a select that is motionless and delivers only childless items
   (`@*': %STREAM-LEAF-KERNEL-P)? It reads the group's context item where
   it stands and its items have no subtree (XSLT 3.0 §19.8.1: `the entire
   subtree of nodes such as text nodes is available without reading further
   data'), so it consumes nothing: no operand, run when the body is; its
   with-params are walked as operands (internal record of 2026-12-02 H16)."
  (and xeval::*stream-current-group*
       (eq (car form) :apply-templates)
       (consp (second form))
       (null (fourth form))
       (eq (stream-sweep (second form) ctx) :motionless)
       (%stream-leaf-kernel-p (second form))))

(defun %stream-absent-focus-call-p (form ctx)
  "Is FORM an xsl:call-template whose target (CALLED-TEMPLATE, as
   EXEC-CALL-TEMPLATE finds it) declares xsl:context-item use=\"absent\"?
   XSLT 3.0 §19.8.4.9 Streamability of xsl:call-template counts the
   implicit context item an operand `unless the called template has an
   xsl:context-item element specifying use=\"absent\"', and inside such a
   template current-group() and current-grouping-key() are absent too
   (XSLT 3.0 §14.2, §14.3): the call reads nothing streamed but its
   with-params, which the fan-out walks as operands; it runs where its
   instruction runs (internal record of 2026-12-03 H8: until then `a fan-out branch with
   call-template', si-fork-113 -114)."
  (and (eq (car form) :call-template)
       (let ((tmpl (called-template (second form) (transform-context-stylesheet ctx))))
         (and tmpl (eq (xslt-template-context-item-use tmpl) :absent)))))

(defun %stream-entries-map-p (form)
  "Is FORM, met in a streamed group body (XEVAL::*STREAM-CURRENT-GROUP*
   bound), an xsl:map — (:map BODY [DUPLICATES]) — whose sequence
   constructor is xsl:map-entry instructions only? XSLT 3.0 §19.8.4.23
   Streamability of xsl:map: `If the sequence constructor within the
   instruction consists exclusively of xsl:map-entry instructions …
   grounded and the widest sweep of the xsl:map-entry children' — each
   entry a branch, as an xsl:fork's are (XSLT 3.0 §19.8.4.20), so the
   group body's walk goes through it, its entries' operands the body's
   own (internal record of 2026-12-03 H9; xsl:fork's walk-through, internal record of 2026-12-02 H13)."
  (and xeval::*stream-current-group*
       (eq (car form) :map)
       (consp (cdr form)) (listp (second form)) (second form)
       (every (lambda (f) (and (consp f) (eq (car f) :map-entry))) (second form))))

(defun %stream-group-walk-through-p (form ctx)
  "Is FORM, one of +STREAM-FAN-OUT-REFUSED-HEADS+, one a streamed group
   body walks through rather than refuses: an xsl:copy with no select
   (%STREAM-FOCUS-KEEPING-COPY-P, internal record of 2026-12-02 H12), an xsl:fork, whose
   operands are the body's own (XSLT 3.0 §19.8.4.20, internal record of 2026-12-02 H13), an
   xsl:apply-templates over the context item's childless items
   (%STREAM-LEAF-APPLY-P, internal record of 2026-12-02 H16)? Or, in any branch, an
   xsl:call-template on a template whose focus is absent
   (%STREAM-ABSENT-FOCUS-CALL-P, internal record of 2026-12-03 H8)."
  (or (%stream-focus-keeping-copy-p form)
      (and xeval::*stream-current-group* (eq (car form) :fork))
      (%stream-entries-map-p form)
      (%stream-leaf-apply-p form ctx)
      (%stream-absent-focus-call-p form ctx)))

(defun %stream-branch-operand-usage (head index usage)
  "The usage the instruction HEAD gives its INDEX-th operand (0-based,
   after the head), USAGE — the instruction's own — unless the
   specification gives that operand another: XSLT 3.0 §19.8.4.24
   Streamability of xsl:map-entry, `The key expression (usage absorption)
   The select expression (usage navigation)'. (:map-entry KEY SELECT
   BODY): the key is converted to xs:anyAtomicType by the function
   conversion rules (XSLT 3.0 §21.3 Map Instructions), so the door's
   atomized values are what it receives; until internal record of 2026-12-03 H7 the key was
   navigation, a snapshot of the item (si-map-006)."
  (if (and (eq head :map-entry) (= index 0)) :absorption usage))

(defun stream-branch-operands (branch ctx &optional content)
  "(values OPERANDS REASON): the CONSUMING XPath operands of a fan-out
   branch's instructions, each with the usage its instruction gives it —
   (IR . USAGE), in order — or the REASON the branch cannot join the
   fan-out (+STREAM-FAN-OUT-REFUSED-HEADS+). Found by the compiler's
   stamps: every operand is one; the walk never enters one. Two refused
   heads join (internal record of 2026-10-26 S2): an instruction over a GROUNDED select
   (%STREAM-GROUNDED-INSTRUCTION-P), whose consuming select (usage
   :copy) and with-params are operands; and, in a group body, one over
   the members (%STREAM-GROUP-INSTRUCTION-P), an operand of usage
   :INSTRUCTION run per member."
  (let ((operands '()) (reason nil))
    (labels ((walk (form usage content)
               (when (and (consp form) (not reason))
                 (let ((head (car form)))
                   (cond ((member head +stream-stamp-heads+)
                          ;; consuming; or motionless but YIELDING streamed
                          ;; nodes that a copy would then read — `copy-of
                          ;; select="."' (si-group-015a) — the copy door's
                          ;; own test (STREAMED-NODES-SELECT-P)
                          (when (or (eq (stream-sweep form ctx) :consuming)
                                    (and (eq usage :copy)
                                         (member (stream-posture form ctx) '(:striding :crawling))))
                            (push (cons form usage) operands)))
                         ((%stream-group-instruction-p form content ctx)
                          (push (cons form :instruction) operands))
                         ((%stream-grounded-instruction-p form ctx)
                          (when (eq (stream-sweep (second form) ctx) :consuming)
                            (push (cons (second form) :copy) operands))
                          ;; apply-templates' with-params, in this focus
                          (when (eq head :apply-templates)
                            (walk (fifth form) :navigation nil)))
                         ((and (member head +stream-fan-out-refused-heads+)
                               (not (%stream-group-walk-through-p form ctx)))
                          (setf reason (format nil "a fan-out branch with ~(~a~)" head)))
                         ;; an instruction: its operands and body, under its
                         ;; usage; a plain LIST of forms (a body, an
                         ;; attribute list): every element
                         (t (let ((u (cond ((member head '(:variable :param :with-param))
                                            (%stream-variable-usage form))
                                           ((keywordp head)
                                            (or (cdr (assoc head +stream-fan-out-usages+)) usage))
                                           (t usage)))
                                  (c (%stream-content-position head content)))
                              ;; a dotted tail is no form: a literal result
                              ;; element's namespace alist holds ("xs" . uri)
                              ;; pairs, reached once the walk no longer stops
                              ;; at the body's first refused head
                              (do ((tail (if (keywordp head) (cdr form) form) (cdr tail))
                                   (i 0 (1+ i)))
                                  ((not (consp tail)))
                                (walk (car tail) (%stream-branch-operand-usage head i u) c)))))))))
      ;; CONTENT: the branch's own result is a node's content (internal record of 2026-12-02 H14)
      (walk branch :navigation content))
    (values (nreverse operands) reason)))

(defstruct (stream-deferred-error (:constructor %make-stream-deferred-error (condition)))
  "A fan-out operand's dynamic error, raised while the one pass computed
   it (STREAM-PRECOMPUTE) and kept as its value, to be raised where its
   instruction reads it (%STREAM-PRECOMPUTED-VALUE): XSLT 3.0 §8.3
   Try/Catch, `The xsl:try instruction can be used to trap dynamic errors
   occurring within the expression it wraps', and a branch's xsl:try
   wraps its operand, which the pass evaluated before the branch ran
   (si-fork-007, internal record of 2026-12-02 H2)."
  condition)

(defun %stream-precomputed-value (value)
  "VALUE, a fan-out operand's entry in *STREAM-PRECOMPUTED*, as its
   reader receives it: a STREAM-DEFERRED-ERROR raised now, where the
   instruction reads the operand, anything else returned."
  (if (stream-deferred-error-p value)
      (error (stream-deferred-error-condition value))
      value))

(defun %stream-tee-plan (plan op-usage shared)
  "PLAN, or — when the kernel SHARED a pass with others, would transmit
   under its usage (the plan's, else OP-USAGE) and has an equal kernel
   that does not (%STREAM-TEE-KERNEL) — a copy of PLAN walking that
   kernel instead. Only the kernel the walker walks changes: the plan's
   splice (SK-REWRITTEN), fold and variable read the kernel's values,
   which are the same. A kernel alone keeps its transmission (internal record of 2026-12-02
   H2, the tee)."
  (let ((k (sk-kernel plan))
        (usage (if (sk-parent plan) (sk-usage plan) op-usage)))
    (or (and shared (consp k) (null (sk-reason plan))
             (%stream-kernel-transmits-p k usage)
             (let ((k2 (%stream-tee-kernel k usage)))
               (and k2
                    (let ((p (copy-stream-kernel-plan plan)))
                      (setf (sk-kernel p) k2)
                      p))))
        plan)))

(defun %stream-atomic-operand (op)
  "OP, a fan-out or group body operand (IR . USAGE), with USAGE :NAVIGATION
   made :ABSORPTION when IR's value is atomic — a path, map or comma
   ending in atomic steps (%STREAM-ATOMIC-STEP-P). XSLT 3.0 §19.3 Operand
   Roles: `The usage of an operand role is relevant only when the value of
   an operand supplied in that role is a node, or a sequence that contains
   nodes'; the door's absorption atomizes, the identity on atomic values
   (internal record of 2026-12-03 H9: an xsl:variable's or xsl:map-entry's select over
   current-group() was `usage navigation of a kernel under path in a
   group body', si-group-049, si-fork-812 -813)."
  (if (and (eq (cdr op) :navigation) (%stream-atomic-step-p (%stream-unwrap (car op))))
      (cons (car op) :absorption)
      op))

(defun %stream-precompute-usage (op plan)
  "The usage a fan-out operand OP's kernel is walked under: its parent's,
   else the operand's own — and fn:copy-of's copies, which navigation
   would refuse, kept as they are under :COPY (G13), as the expression door
   keeps them (STREAMED-EVAL-XPATH; internal record of 2026-12-02 H2)."
  (let ((u (if (sk-parent plan) (sk-usage plan) (cdr op))))
    (if (and (eq u :navigation) (%stream-kernel-copies-p (sk-kernel plan)))
        :copy
        u)))

(defun %stream-deferring-fold (plan node ctx)
  "(CONSUMER FINISH) for a fan-out operand's PLAN over NODE, as
   %STREAM-SPLICE-CONSUMER's, but a dynamic error is kept as the value —
   a STREAM-DEFERRED-ERROR, raised where the operand's instruction reads it
   — not raised in the one pass: the consumer stops at the first, the
   other kernels walk on (internal record of 2026-12-02 H2)."
  (multiple-value-bind (consume finish) (%stream-splice-consumer plan node ctx)
    (let ((err nil))
      (list (lambda (item pos)
              (unless err
                (handler-case (funcall consume item pos)
                  (error (e) (setf err (%make-stream-deferred-error e))))))
            (lambda ()
              (or err
                  (handler-case (funcall finish)
                    (error (e) (%make-stream-deferred-error e)))))))))

(defun stream-precompute (operands ctx)
  "(values TABLE REASON): every (IR . USAGE) in OPERANDS evaluated over
   CTX's open streamed context node in ONE pass (STREAM-WALK*), TABLE
   mapping each IR to its value; or the REASON one of them cannot be —
   a shape the walk does not evaluate, a usage that would hand the node
   over (transmission, navigation), fn:accumulator-after."
  (let* ((node (transform-context-context-node ctx))
         ;; an atomic operand's navigation is its absorption (internal record of 2026-12-03 H9)
         (operands (mapcar #'%stream-atomic-operand operands))
         (plans (mapcar (lambda (op)
                          (cons op (%stream-tee-plan (stream-kernel-plan (car op) ctx) (cdr op)
                                                     (cdr operands))))
                        operands))
         (usage-of #'%stream-precompute-usage)
         (reason (loop for (op . plan) in plans
                       thereis (cond ((eq (sk-kernel plan) :drain) "accumulator-after in a fan-out")
                                     ((sk-reason plan) (sk-reason plan))
                                     ((and (cdr plans) (%stream-kernel-transmits-p (sk-kernel plan) (funcall usage-of op plan)))
                                      "a kernel consuming its items beside another kernel")
                                     ((not (member (funcall usage-of op plan)
                                                   '(:absorption :inspection :copy)))
                                      (format nil "usage ~(~a~) of a kernel under ~a in a fan-out"
                                              (funcall usage-of op plan)
                                              (ir-label (or (sk-parent plan)
                                                            (%stream-unwrap (car op))))))))))
    (if reason
        (values nil reason)
        ;; each kernel's values reach its parent as they are produced
        ;; (%STREAM-SPLICE-CONSUMER; G2, 2026-10-21)
        ;; an operand's dynamic error is kept as its value, raised where
        ;; its instruction reads it (%STREAM-DEFERRING-FOLD)
        (let ((folds (mapcar (lambda (p) (%stream-deferring-fold (cdr p) node ctx)) plans)))
          (stream-walk* (loop for (op . plan) in plans
                              for fold in folds
                              collect (list (%sk-walk-kernel plan)
                                            (%stream-walk-usage plan (funcall usage-of op plan))
                                            (first fold)))
                        node ctx)
          (let ((table (make-hash-table :test 'eq)))
            (loop for (op . nil) in plans
                  for fold in folds
                  do (setf (gethash (car op) table) (funcall (second fold))))
            (values table nil))))))

(defun stream-fan-out (branches ctx body-fn label)
  "The fan-out door, shared by xsl:fork and xsl:map: BRANCHES' consuming
   operands (STREAM-BRANCH-OPERANDS) computed in one pass over CTX's open
   streamed node (STREAM-PRECOMPUTE), then BODY-FN run on CTX with the
   answers in *STREAM-PRECOMPUTED*, the door counted as LABEL. One
   consuming branch or none needs no fan-out — the ordinary doors serve
   it, a branch the fan-out could not carry included (an xsl:for-each-
   group branch alone in its fork takes its own streamed door); two or
   more with one the fan-out cannot carry take the counted snapshot."
  (let ((operands '()) (consuming 0) (blocked nil))
    (dolist (b branches)
      (multiple-value-bind (ops r) (stream-branch-operands b ctx)
        (cond (r (incf consuming) (setf blocked (or blocked r)))
              (ops (incf consuming)
                   (setf operands (append operands ops))))))
    (let ((reason (and (> consuming 1) blocked)))
      (unless (or reason (<= consuming 1))
        (multiple-value-bind (table r) (stream-precompute operands ctx)
          (if r
              (setf reason r)
              (progn (note-stream-door label)
                     (return-from stream-fan-out
                       (let ((*stream-precomputed* table))
                         (funcall body-fn ctx)))))))
      (if reason
          (progn (note-stream-degrade reason)
                 (funcall body-fn (stream-degrade-context ctx reason)))
          (funcall body-fn ctx)))))

(defun exec-fork (instr ctx)
  "xsl:fork (XSLT 3.0 §16.1) is, unstreamed, the concatenation of its
   branches' results — the content as the sequence constructor it also
   is. STREAMED, its branches each consume the SAME subtree, which a
   pull source reads once: the fan-out door (STREAM-FAN-OUT) computes
   every branch's consuming operand in one pass and the branches then
   run over the answers. §19.8.4.20: no branch returns streamed nodes,
   so every such operand has a grounded value to keep."
  (if (streamed-context-p ctx)
      (stream-fan-out (cdr instr) ctx (lambda (c) (execute-body (cdr instr) c)) :fork)
      (execute-body (cdr instr) ctx)))

(defun %stream-group-context-call (thunk)
  "Call THUNK with the typing kernel reading fn:current-group() as the
   population of a STREAMED xsl:for-each-group — striding, consuming
   (XSLT 3.0 §19.8.9.4) — the higher-order token being this call's own,
   as SA-BODY binds it for the analysis of the same body."
  (let ((token (list :group)))
    (let ((xeval::*stream-under-higher-order* token)
          (xeval::*stream-current-group* (list :striding :consuming xeval::+node-kinds+ token))
          (*stream-kernel-head-extra* #'%stream-current-group-call-p))
      (funcall thunk))))

(defvar *stream-group-plans*
  (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "A group body's operand IR → (PLAN . GROUP-ROOTED-P), see
   %STREAM-GROUP-PLAN.")

(defun %stream-current-group-call-p (x)
  "Is X the IR of fn:current-group()?"
  (and (xeval:call-ir-p x) (null (xeval:call-args x))
       (let ((h (xeval:call-name x)))
         (or (and (stringp h) (string= h "current-group"))
             (and (consp h) (eq (car h) :qfunc) (equal (third h) "current-group"))))))

(defun %stream-group-item-kernel (ir kernel var)
  "(values ITEM-KERNEL REWRITTEN GROUP-ROOTED-P FILTERED-P) for a group
   body's operand IR whose consuming KERNEL was found with
   fn:current-group() read as the population. A kernel rooted at
   current-group() is walked from EACH item: the call alone delivers the
   item; `current-group()/steps' delivers the path's results below it;
   `current-group()[p]' delivers the item and keeps the predicates for
   the group's whole sequence (FILTERED-P) — they count across the
   group, not within one item (si-group-042: `current-group()[2]' found
   nothing per item; si-group-015: `[1]' copied every item). Any other
   kernel is walked from the group's first item — the body's context
   item — alone."
  (let ((k (%stream-unwrap kernel)))
    (cond ((%stream-current-group-call-p k)
           (values '(:context-item) (%stream-rewrite-ir ir kernel var) t nil))
          ((and (consp k) (eq (car k) :path) (%stream-current-group-call-p (first (cdr k))))
           (values (list* :path '(:context-item) (cddr k))
                   (%stream-rewrite-ir ir kernel var) t nil))
          ((and (consp k) (eq (car k) :filter)
                (%stream-current-group-call-p (%stream-unwrap (second k))))
           (values '(:context-item)
                   (%stream-rewrite-ir ir (second k) var) t t))
          (t (values kernel (%stream-rewrite-ir ir kernel var) nil nil)))))

(defun %stream-group-climb-path-p (path)
  "Is PATH, stamps peeled, `current-group()/C…[/@a]' — fn:current-group()
   its first step, then one or more parent or ancestor steps with no
   predicate, then at most one attribute step with none? From each member
   it reaches the member's ancestors, open when the member arrives, and
   their attributes, read at their start tags: XSLT 3.0 §19.8.8.9
   Streamability of Axis Steps and §19.4 Determining the Posture of a
   Construct, a parent step from a striding posture climbing, an attribute
   step after it striding (internal record of 2026-12-03 H10)."
  (let ((p (%stream-unwrap path)))
    (and (consp p) (eq (car p) :path)
         (%stream-current-group-call-p (%stream-unwrap (second p)))
         (let* ((steps (cddr p))
                (climb (loop for s in steps
                             while (and (consp s) (member (car s) '(:parent :ancestor :ancestor-or-self))
                                        (= (length s) 2))
                             count t))
                (tail (nthcdr climb steps)))
           (and (plusp climb)
                (or (null tail)
                    (and (null (cdr tail)) (consp (car tail))
                         (eq (car (car tail)) :attribute) (= (length (car tail)) 2))))))))

(defun %stream-group-kernel-usage (parent index usage)
  "The usage of a group operand's kernel, operand INDEX of PARENT (NIL: the
   kernel is the operand, of USAGE): the parent's (STREAM-KERNEL-USAGE) —
   but under a comma every other operand of which is grounded
   (%STREAM-GROUNDED-OPERAND-P), USAGE itself. XSLT 3.0 §19.8.2 Examples
   of the General Streamability Rules: of a comma with one consuming
   operand, `it has usage transmission, so the result has the posture and
   sweep of that operand' — its items go where the comma's go, the others
   spliced around them (G5; internal record of 2026-12-02 H11)."
  (cond ((null parent) usage)
        ;; a climb from each member: the member inspected where it
        ;; stands (internal record of 2026-12-03 H10)
        ((and (eql index 1) (%stream-group-climb-path-p parent)) :inspection)
        ((and (consp parent) (eq (car parent) :sequence)
              (loop for op in (cdr parent)
                    for i from 1
                    always (or (= i index) (%stream-grounded-operand-p op))))
         usage)
        (t (stream-kernel-usage parent index))))

(defun %stream-atomic-kernel-usage (usage item-kernel parent)
  "USAGE, a group kernel's, or :COPY when it is one the group door would
   refuse, ITEM-KERNEL delivers atomic values only — a path, map or comma
   ending in atomic steps (%STREAM-ATOMIC-STEP-P) — and PARENT is a
   function call. XSLT 3.0 §19.3 Operand Roles: `The usage of an operand
   role is relevant only when the value of an operand supplied in that
   role is a node, or a sequence that contains nodes'; :COPY touches only
   an open streamed node, so the kernel's atomic values reach its parent
   as they are — the usage %STREAM-PLAN-USAGE gives a grounded kernel
   (internal record of 2026-12-02 L1). Under a constructor the map kernel beside another is
   tee'd to `copy-of(S) ! E' (%STREAM-TEE-PLAN), whose deliveries under
   :COPY are S's copies, E dropped — xslt40 array-007, `array
   {current-group()/@name/string()}' beside `sum(current-group()/@pop)',
   the bands at H13's first cut; recorded in internal record of 2026-12-03, not admitted.
   internal record of 2026-12-03 H13: `insert-before(current-group()/string(@value), …)',
   si-group-028."
  (if (and (not (member usage '(:absorption :inspection :copy)))
           parent (xeval:call-ir-p (%stream-unwrap parent))
           (%stream-atomic-step-p (%stream-unwrap item-kernel)))
      :copy
      usage))

(defun %stream-group-plan (op ctx)
  "(values PLAN GROUP-ROOTED-P) for a group body's operand OP — (IR .
   USAGE) — planned with fn:current-group() read as the population and
   the kernel made walkable from one item (%STREAM-GROUP-ITEM-KERNEL).
   Cached by IR identity."
  (let ((hit (gethash (car op) *stream-group-plans*)))
    (if hit
        (values (car hit) (cdr hit))
        (let* ((ir* (%stream-normalize-focus-calls (car op)))
               (result
                 (%stream-group-context-call
                  (lambda ()
                    (multiple-value-bind (kernel parent index stamps) (find-stream-kernel ir* ctx)
                      ;; a climb from each member: current-group() under
                      ;; the path, the operand rewritten whole over its
                      ;; values whatever holds the path (internal record of 2026-12-03 H10)
                      (when (and kernel (%stream-group-climb-path-p kernel))
                        (setf parent (%stream-unwrap kernel)
                              kernel (second parent)
                              index 1))
                      (if (null kernel)
                          (cons (make-stream-kernel-plan
                                 :reason (format nil "no single consuming kernel under ~a in a group body"
                                                 (ir-label (%stream-unwrap ir*))))
                                nil)
                          (let ((var (make-symbol "STREAM-KERNEL")))
                            (multiple-value-bind (item-kernel rewritten grouped filtered)
                                (%stream-group-item-kernel ir* kernel var)
                              ;; `./@a/f(.)' the walk refuses is the map it
                              ;; equals, `./@a ! f(.)' (G4; internal record of 2026-12-02 H10)
                              (let* ((item-kernel (%stream-path-as-map item-kernel))
                                     (reason (stream-kernel-unsupported item-kernel)))
                                (cons (if reason
                                          (make-stream-kernel-plan :reason reason)
                                          ;; a filter over current-group() keeps its
                                          ;; predicates in the splice, over the group's
                                          ;; sequence: a parent for the splice's sake,
                                          ;; the operand's own usage
                                          (make-stream-kernel-plan
                                           :kernel item-kernel :stamps stamps
                                           :parent (or parent (and filtered :group-filter))
                                           :index index
                                           ;; atomic deliveries under a call: :copy
                                           ;; (internal record of 2026-12-03 H13)
                                           :usage (%stream-atomic-kernel-usage
                                                   (%stream-group-kernel-usage parent index (cdr op))
                                                   item-kernel parent)
                                           :rewritten (and (or parent filtered) rewritten)
                                           :var var))
                                      grouped))))))))))
          (setf (gethash (car op) *stream-group-plans*) result)
          (values (car result) (cdr result))))))

(defvar *stream-group-map-ctors* (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "A group body's map-constructor operand IR → (PART-OPS PARTS), its
   consuming entries as operands (%STREAM-MAP-CTOR-PARTS), made once so the
   parts' plans are cached by identity as every group operand's is
   (*STREAM-GROUP-PLANS*; internal record of 2026-12-02 H8).")

(defun %stream-group-map-ctor-expansion (operands ctx)
  "OPERANDS, a streamed group body's (IR . USAGE) list, with each map
   constructor that would not stream as one operand — its plan has a
   reason — and whose keys and values %STREAM-MAP-CTOR-PARTS reads, written
   as its consuming entries, each an operand of the group's pass, then
   (IR . :MAP-CTOR): when the group closes the constructor is evaluated
   with each bound to its value (%STREAM-GROUP-RUN). XSLT 3.0 §19.8.4.23
   Streamability of xsl:map: `it is possible to compute multiple map
   entries in a single pass of the streamed input document' — in a group
   body, the pass over its members (internal record of 2026-12-02 H8). Called with
   fn:current-group() read as the population (%STREAM-GROUP-CONTEXT-CALL)."
  (loop for op in operands
        append (let ((hit (and (not (eq (cdr op) :instruction))
                               (or (gethash (car op) *stream-group-map-ctors*)
                                   (and (sk-reason (%stream-group-plan op ctx))
                                        (multiple-value-bind (part-ops parts) (%stream-map-ctor-parts (car op) ctx)
                                          (and part-ops
                                               (setf (gethash (car op) *stream-group-map-ctors*)
                                                     (list part-ops parts)))))))))
                 (if hit
                     (append (first hit) (list (cons (car op) :map-ctor)))
                     (list op)))))

(defun %stream-operand-guards (body forms)
  "A table: each of FORMS (operand forms of BODY, EQ) that lies in a branch
   of an xsl:choose or the body of an xsl:if → its GUARD, the tests of
   those branches as (TEST . WANT) — WANT T for the branch's own test, NIL
   for each earlier xsl:when's, which XSLT 3.0 §8.2 tests `in turn … until
   one of the xsl:when elements is satisfied' (internal record of 2026-12-02 H15)."
  (let ((table (make-hash-table :test 'eq)))
    (labels ((walk (x guard)
               (cond ((not (consp x)) nil)
                     ((member x forms :test #'eq)
                      (when guard (setf (gethash x table) guard)))
                     ((eq (car x) :choose)
                      (let ((earlier '()))
                        (dolist (br (cdr x))
                          (when (consp br)
                            (if (eq (car br) :when)
                                (progn (walk (third br) (append (list (cons (second br) t)) earlier guard))
                                       (push (cons (second br) nil) earlier))
                                (walk (second br) (append earlier guard)))))))
                     ((eq (car x) :if) (walk (third x) (cons (cons (second x) t) guard)))
                     (t (loop for tail on x
                              while (consp tail)
                              do (walk (car tail) guard))))))
      (walk body '()))
    table))

(defun %stream-guard-test (test item group ctx)
  "TEST's truth for GROUP whose first member ITEM has just arrived, or
   :UNKNOWN: decided only when TEST reads its focus where it stands
   (motionless) and asks neither for the group, its position nor its size
   — the group's context item is its first member (XSLT 3.0 §14.1), its
   current grouping key known (internal record of 2026-12-02 H15)."
  (if (and (eq (stream-sweep test ctx) :motionless)
           (not (%stream-ir-mentions-p test #'%stream-current-group-call-p))
           (not (%stream-ir-calls-p test "position"))
           (not (%stream-ir-calls-p test "last")))
      (cl-xml-vocabularies/fn:with-xpath-context (:current-grouping-key (sg-binding group))
        (and (xpath-truthy-p (let ((*stream-usage* :inspection))
                               (eval-xpath-in-context test (establish-focus ctx item :position 1 :size -1))))
             t))
      :unknown))

(defun %stream-group-skips (plans item group ctx)
  "The indices of PLANS (entries (OP PLAN GROUPED GUARD)) whose GUARD a
   decidable test contradicts for GROUP, ITEM its first member: operands
   of branches the body will not evaluate, which read nothing of the group
   (XSLT 3.0 §19.8.4.10: consuming xsl:choose branches are `a choice
   operand group'; internal record of 2026-12-02 H15)."
  (let ((memo '()))
    (flet ((value (test)
             (let ((hit (assoc test memo :test #'eq)))
               (if hit
                   (cdr hit)
                   (let ((v (%stream-guard-test test item group ctx)))
                     (push (cons test v) memo)
                     v)))))
      (loop for entry in plans
            for i from 0
            when (some (lambda (gc)
                         (let ((v (value (car gc))))
                           (and (not (eq v :unknown)) (not (eq v (cdr gc))))))
                       (fourth entry))
              collect i))))

(defun %stream-guarded-plans (plans body)
  "PLANS, a group body's (OP PLAN GROUPED) entries, each with its GUARD
   appended (%STREAM-OPERAND-GUARDS over BODY; internal record of 2026-12-02 H15)."
  (let ((guards (%stream-operand-guards body (mapcar (lambda (p) (car (first p))) plans))))
    (mapcar (lambda (p) (append p (list (gethash (car (first p)) guards)))) plans)))

(defun %stream-tree-content-p (ctx)
  "Does an instruction evaluated in CTX write into a tree — its builder
   neither a text builder nor one collecting items? Its result is then
   merged as a node's content (XSLT 3.0 §5.7.1 Constructing Complex
   Content), as a group body's per-member instruction keeps its output
   (%STREAM-GROUP-INSTRUCTION-P; internal record of 2026-12-02 H14)."
  (let ((b (transform-context-builder ctx)))
    (and b (not (text-builder-p b)) (not (nav:sink-collecting-items-p b)) t)))

(defun %stream-group-plans (body ctx)
  "(values PLANS REASON) for a streamed xsl:for-each-group BODY: one
   (OPERAND PLAN GROUP-ROOTED-P) per consuming operand of the body,
   each planned over ONE population item (%STREAM-GROUP-PLAN), or the
   REASON the body cannot stream — a focus-changing instruction, a
   shape the walk does not evaluate, an operand that would hand the
   items over. A per-member instruction (usage :INSTRUCTION, see
   STREAM-BRANCH-OPERANDS) has the plan :INSTRUCTION, group-rooted: it
   is run on each member (%STREAM-GROUP-FEED), not walked."
  (multiple-value-bind (operands reason)
      (%stream-group-context-call
       (lambda ()
         (multiple-value-bind (ops r) (stream-branch-operands body ctx (%stream-tree-content-p ctx))
           ;; a map constructor's consuming entries, each an operand
           ;; (internal record of 2026-12-02 H8)
           ;; (internal record of 2026-12-03 H9: an atomic operand's navigation, absorption)
           (values (if r ops (%stream-group-map-ctor-expansion (mapcar #'%stream-atomic-operand ops) ctx))
                   r))))
    (cond
      (reason (values nil reason))
      ((and (find :instruction operands :key #'cdr)
            (%stream-group-body-binds-p body operands))
       (values nil "a group body's variable beside an instruction over its members"))
      (t
       (let* ((shared (< 1 (count-if-not (lambda (u) (member u '(:instruction :map-ctor)))
                                         operands :key #'cdr)))
              (plans (mapcar (lambda (op)
                               (case (cdr op)
                                 (:instruction (list op :instruction t))
                                 ;; evaluated from its entries' values (internal record of 2026-12-02 H8)
                                 (:map-ctor (list op :map-ctor t))
                                 (t (multiple-value-bind (plan grouped) (%stream-group-plan op ctx)
                                      ;; beside another kernel, one that hands its
                                      ;; items over open walked as the equal one that
                                      ;; does not (internal record of 2026-12-02 H2, H8)
                                      (list op (%stream-tee-plan plan (cdr op) shared) grouped)))))
                             operands))
              ;; a member read by a kernel beside an instruction is read
              ;; from a snapshot of the member (%STREAM-GROUP-FEED)
              (kernels (remove-if (lambda (p) (member (second p) '(:instruction :map-ctor))) plans)))
         ;; each entry with the choice it lies in (internal record of 2026-12-02 H15)
         (values (%stream-guarded-plans plans body)
                 (loop for (op plan) in kernels
                       for usage = (if (sk-parent plan) (sk-usage plan) (cdr op))
                       thereis (cond ((eq (sk-kernel plan) :drain)
                                      "accumulator-after in a group body")
                                     ((sk-reason plan) (sk-reason plan))
                                     ((and (cdr kernels) (%stream-kernel-transmits-p (sk-kernel plan) usage))
                                      "a kernel consuming its items beside another kernel")
                                     ((not (member usage '(:absorption :inspection :copy)))
                                      (format nil "usage ~(~a~) of a kernel under ~a in a group body"
                                              usage
                                              (ir-label (or (sk-parent plan)
                                                            (%stream-unwrap (car op))))))))))))))

(defun %stream-kernels-over-item (specs item ctx)
  "SPECS — (KERNEL USAGE FN) each — over one population ITEM: an OPEN
   stream node is walked once for all of them (STREAM-WALK*); anything
   else — a grounded copy (`transaction/copy-of()', si-group-026), an
   atomic value (`data(…)', si-group-A04) — is what the tree evaluator
   already reads, so each kernel is evaluated on it there."
  (if (nav:stream-node-open-p item)
      (stream-walk* specs item ctx)
      (let ((sub (establish-focus ctx item :position 1 :size 1)))
        (dolist (spec specs)
          (destructuring-bind (kernel usage fn) spec
            (loop for v in (select-items-list (eval-xpath-in-context kernel sub))
                  for i from 1
                  do (funcall fn (case usage
                                   (:absorption (xeval::atomize v))
                                   (:string-value (%stream-string-value v))
                                   (t v))
                              i)))))))

(defun %stream-group-collation (collation ctx)
  "The grouping collation in force for the walk: the instruction's,
   an AVT evaluated and checked (XTDE1110), else the default."
  (let ((uri (if (and (consp collation) (eq (car collation) :avt))
                 (let ((u (evaluate-avt (cdr collation) ctx)))
                   (require-recognised-collation u "XTDE1110" "xsl:for-each-group")
                   u)
                 collation)))
    (if uri
        (cl-xml-vocabularies/collation:resolve-collation uri)
        cl-xml-vocabularies/collation:*default-collation*)))

(defstruct (stream-group (:conc-name sg-) (:constructor %make-stream-group))
  "One group of a streamed xsl:for-each-group: its KEY and HASH, the
   current grouping key its body sees (BINDING: the KEY, or a composite
   key as the tree path binds it, %GROUPING-KEY-BINDING), its ITEMS
   (pushed, so reversed) and CELLS — one list per body operand
   (STREAM-FOR-EACH-GROUP's plans, in order), each the operand's
   deliveries so far, pushed. SKIPS: the indices of the operands in the
   branches of an xsl:choose or xsl:if its first member decided against
   (%STREAM-GROUP-SKIPS; internal record of 2026-12-02 H15)."
  key hash binding (items '()) (cells nil) (skips '()))

(defun %stream-path-kernel-p (plan)
  "Is PLAN's kernel a path — `current-group()/steps' walked from each
   item? Its deliveries are tagged with their member by
   %STREAM-GROUP-FEED and ordered by %STREAM-GROUP-PATH-ITEMS."
  (let ((k (sk-kernel plan)))
    (and (consp k) (eq (car k) :path))))

(defun %stream-spec-inspects-item-p (spec)
  "Does SPEC, a group member's walk spec (KERNEL USAGE FN), only INSPECT
   the member itself — the kernel `.' under :INSPECTION, the node delivered
   where it stands and its subtree not read (XSLT 3.0 §19.8.1: a motionless
   read)? Beside a per-member instruction it then needs no snapshot of the
   member: the instruction consumes the subtree the walk left (internal record of 2026-12-02
   H13)."
  (and (eq (second spec) :inspection)
       (equal (%stream-unwrap (first spec)) '(:context-item))))

(defun %stream-group-feed (item plans groups first-groups ctx)
  "ITEM joins each of GROUPS, being the first item of each of
   FIRST-GROUPS: its subtree is walked ONCE for every operand in PLANS
   (%STREAM-KERNELS-OVER-ITEM) — a group-rooted operand's deliveries
   into every group's cell, an item-rooted one's into the cells of the
   groups it opens. A per-member instruction (plan :INSTRUCTION) is run
   on ITEM for each of GROUPS (%STREAM-GROUP-INSTRUCTION-FEED); when the
   item has more than one reader so, it is read from a snapshot of
   itself, bounded by the item (XSLT 3.0 §19.8.4.10: consuming xsl:choose
   branches `form a choice operand group', and each may be the reader)."
  ;; FIRST-GROUPS are among GROUPS: every target's cells exist from here
  ;; a group's choices decided at its first member (internal record of 2026-12-02 H15)
  (dolist (g first-groups)
    (setf (sg-skips g) (%stream-group-skips plans item g ctx)))
  (dolist (g groups)
    (push item (sg-items g))
    (unless (sg-cells g) (setf (sg-cells g) (make-array (length plans) :initial-element '()))))
  (let* ((specs (%stream-group-feed-specs item plans groups first-groups))
         (runs (loop for (op plan) in plans
                     for i from 0
                     when (eq plan :instruction)
                       nconc (loop for g in groups
                                   unless (member i (sg-skips g))
                                     collect (list (car op) i g))))
         ;; a kernel that only inspects the member where it stands leaves
         ;; its subtree to the instruction (internal record of 2026-12-02 H13)
         (item (if (and runs (or (notevery #'%stream-spec-inspects-item-p specs) (cdr runs))
                        (nav:stream-node-open-p item))
                   (%stream-member-snapshot item ctx)
                   item)))
    (when specs (%stream-kernels-over-item specs item ctx))
    (loop for (instr i g) in runs
          do (%stream-group-instruction-feed instr (sg-cells g) i g item ctx))))

(defun %stream-group-feed-specs (item plans groups first-groups)
  "%STREAM-GROUP-FEED's walk specs — (KERNEL USAGE FN) — for ITEM: one per
   walked operand of PLANS with targets, a group-rooted one's GROUPS, an
   item-rooted one's FIRST-GROUPS, FN pushing each delivery into the
   targets' cells."
  (loop for (op plan grouped) in plans
        for i from 0
        ;; not a group whose choice skips the operand (internal record of 2026-12-02 H15)
        for targets = (remove-if (lambda (g) (member i (sg-skips g)))
                                 (if grouped groups first-groups))
        when (and targets (not (member plan '(:instruction :map-ctor))))
          collect (let ((i i) (targets targets)
                        ;; a PATH kernel's deliveries carry their
                        ;; MEMBER, for document order at close
                        ;; (%STREAM-GROUP-PATH-ITEMS)
                        (tag (%stream-path-kernel-p plan)))
                    (list (%sk-walk-kernel plan)
                          (if (sk-parent plan) (%stream-walk-usage plan (sk-usage plan)) (cdr op))
                          (lambda (x pos)
                            (declare (ignore pos))
                            (dolist (g targets)
                              (push (if tag (cons item x) x) (aref (sg-cells g) i))))))))

(defun %stream-member-snapshot (item ctx)
  "A snapshot of ITEM, an open group member with more than one reader,
   counted (STREAM-DEGRADE-CONTEXT, the one owner of a counted snapshot):
   bounded by the member, as fn:snapshot is (XSLT 3.0 §18.4)."
  (let ((sub (copy-transform-context ctx)))
    (setf (transform-context-context-node sub) item)
    (transform-context-context-node
     (stream-degrade-context sub "a group member read by more than one consumer, a snapshot per member"))))

(defun %stream-group-path-items (plan items)
  "ITEMS, a group operand's cells in arrival order, as its value needs
   them: a kernel that is a PATH rooted at current-group()
   (%STREAM-GROUP-ITEM-KERNEL's `current-group()/steps') yields nodes in
   DOCUMENT ORDER, as every path does (XPath 3.1 §3.3.1.1) — the members'
   contributions are not merely concatenated. A group holding a global
   variable's item ahead of the source's answered that item's TITLE first
   (XSLT30TS si-fork-118, 2026-10-06). Any other kernel — current-group()
   itself, whose order is the group's — keeps arrival order."
  ;; A path kernel's cells are (MEMBER . delivery) — %STREAM-GROUP-FEED
  ;; tags them, because the delivery may already be ATOMIZED (value-of's
  ;; absorption) and carry no order of its own. The members are not
  ;; nested (each is one group item), so ordering by member, stably,
  ;; is document order across the group's trees.
  (if (%stream-path-kernel-p plan)
      (mapcar #'cdr (stable-sort (copy-list items) #'nav:document-order-lessp :key #'car))
      items))

(defun %stream-group-run (group plans body index ctx)
  "GROUP closes: the body runs once, its operands (PLANS, in order)
   answered from the group's cells through *STREAM-PRECOMPUTED*, the
   first item its context item at position INDEX, the items its
   current-group."
  (let* ((items (reverse (sg-items group)))
         (first (first items))
         (sub (establish-focus ctx first :position index :size -1
                               :clear-current-template t
                               :kind :for-each-group))
         (table (make-hash-table :test 'eq))
         (cells (sg-cells group)))
    ;; the group's focus binds the splices too: the rest of an operand
    ;; around its kernel (`current-grouping-key(), avg(current-group()/@p)')
    ;; reads it, and computed outside it read the key as absent, XTDE1071
    ;; (internal record of 2026-12-02, si-group-060)
    (cl-xml-vocabularies/fn:with-xpath-context
        (:xslt-current-node first
         :current-group items
         :current-grouping-key (sg-binding group))
      (loop for (op plan) in plans
            for i from 0
            unless (member i (sg-skips group))   ; a branch not taken (H15)
            do (case plan
                 ;; a per-member instruction's output, keyed by its select,
                 ;; which MAP-SELECTED-ITEMS answers with it
                 (:instruction
                  (note-stream-door :group-member-instruction)
                  (setf (gethash (second (car op)) table)
                        (%stream-group-capture-output (and cells (aref cells i)))))
                 ;; a map constructor from its entries' values, computed
                 ;; above (internal record of 2026-12-02 H8)
                 (:map-ctor
                  (note-stream-door :group-map-ctor)
                  (destructuring-bind (part-ops parts) (gethash (car op) *stream-group-map-ctors*)
                    (let* ((vars (mapcar (lambda (p) (declare (ignore p)) (make-symbol "STREAM-MAP-ENTRY")) parts))
                           (bindings (mapcar (lambda (o v) (cons v (gethash (car o) table))) part-ops vars)))
                      (setf (gethash (car op) table)
                            (%stream-splice-eval (%stream-map-ctor-rewritten (car op) parts vars)
                                                 (car (first bindings)) (cdr (first bindings))
                                                 first sub (rest bindings))))))
                 (t
                  (setf (gethash (car op) table)
                        (%stream-splice plan
                                        (%stream-group-path-items
                                         plan (and cells (reverse (aref cells i))))
                                        first sub)))))
      (let ((*stream-precomputed* table))
        (execute-body body sub)))))

(defstruct (stream-grouping (:conc-name sgs-) (:constructor %make-stream-grouping))
  "The state of one streamed xsl:for-each-group: its MODE and grouping
   SPEC (key expression or pattern), whether its key is COMPOSITE, the
   body's PLANS, the BODY, the instruction's CTX and ENV, the open GROUPS
   (pushed; the current one first), the INDEX of the last group run, and
   under group-adjacent the PREV-KEY, the preceding item's key, which the
   next item's is compared with (XSLT 3.0 §14.1, internal record of 2026-12-09)."
  mode spec composite plans body ctx env (groups '()) (index 0) (prev-key nil))

(defun %sgs-open (st key hash)
  "A new group with KEY and HASH, now the current one; a composite KEY
   bound for its body as the tree path binds it."
  (let ((g (%make-stream-group :key key :hash hash
                               :binding (if (sgs-composite st)
                                            (%grouping-key-binding (sgs-mode st) key)
                                            key))))
    (push g (sgs-groups st))
    g))

(defun %sgs-run (st group)
  "GROUP closes: the body runs (%STREAM-GROUP-RUN) at the next index."
  (%stream-group-run group (sgs-plans st) (sgs-body st) (incf (sgs-index st)) (sgs-ctx st)))

(defun %sgs-join-or-open (st item joins-p key hash)
  "ITEM joins the current group when JOINS-P, else the current group
   closes (its body runs) and ITEM opens the next, whose first it is.
   The item's subtree is read once either way (%STREAM-GROUP-FEED). A
   closed group is let go: until internal record of 2026-10-26 S2 every one stayed on GROUPS,
   its members and cells with it, and a group-adjacent over 50 MB held
   220 MB."
  (let ((current (first (sgs-groups st))))
    (if (and current joins-p)
        (%stream-group-feed item (sgs-plans st) (list current) '() (sgs-ctx st))
        (progn
          (when current
            (%sgs-run st current)
            (setf (sgs-groups st) '()))
          (let ((g (%sgs-open st key hash)))
            (%stream-group-feed item (sgs-plans st) (list g) (list g) (sgs-ctx st)))))))

(defun %stream-group-by-keys (raw)
  "group-by's key value as the list of keys ITEM belongs under: each
   key of a sequence puts it in that key's group (§14.1's 'for each
   DISTINCT value'); an empty sequence puts it nowhere."
  (cond ((null raw) '())
        ((and (consp raw) (cdr raw)) raw)
        (t (list raw))))

(defun %stream-group-arrival (st item pos)
  "One population ITEM, open, at position POS: where it goes by the
   grouping's MODE. group-adjacent compares its key with the preceding
   item's; group-starting-with opens a group at a pattern match;
   group-ending-with closes one after it; group-by puts it in every
   group its keys name, opening the new ones — the subtree read once,
   its deliveries into every one of them. A COMPOSITE key is one key, the
   whole atomized sequence (COMPOSITE-GROUPING-KEY), compared by
   fn:deep-equal (COMPOSITE-KEYS-SAME-P) — XSLT 3.0 §14.1, as the tree path
   groups it (internal record of 2026-12-02)."
  (let* ((spec (sgs-spec st)) (ctx (sgs-ctx st)) (env (sgs-env st))
         (composite (sgs-composite st))
         (same-p (if composite #'composite-keys-same-p #'grouping-keys-same-p)))
    (flet ((key-of ()
             (if composite
                 (composite-grouping-key spec item ctx :position pos :size -1)
                 (eval-grouping-key spec item ctx :position pos :size -1))))
      (ecase (sgs-mode st)
        (:group-adjacent
         (let* ((k (key-of))
                (h (and (not composite) (key-to-hash-key k)))
                (current (first (sgs-groups st))))
           ;; Same key = §14.1's deep-equal through the bucket
           ;; (GROUPING-KEYS-SAME-P), as the tree path decides it, with
           ;; the PRECEDING item's key, not the group's first (§14.1:
           ;; `the same value for the grouping key as its preceding
           ;; item', internal record of 2026-12-09); the group keeps its first item's key.
           (%sgs-join-or-open st item (and current (funcall same-p k (sgs-prev-key st))) k h)
           (setf (sgs-prev-key st) k)))
        (:group-starting-with
         (%sgs-join-or-open st item (not (pattern-matches-p spec item env)) nil nil))
        (:group-ending-with
         (%sgs-join-or-open st item t nil nil)
         (when (pattern-matches-p spec item env)
           (%sgs-run st (first (sgs-groups st)))
           (setf (sgs-groups st) '())))
        (:group-by
         (let ((mine '()) (new '()))
           (dolist (k (if composite (list (key-of)) (%stream-group-by-keys (key-of))))
             (let* ((h (and (not composite) (key-to-hash-key k)))
                    ;; the groups are pushed: from the end is order of first
                    ;; appearance, and the FIRST the key meets is its group
                    ;; (XSLT 3.0 §14.5, decision of 2026-12-08)
                    (g (find-if (lambda (g) (funcall same-p k (sg-key g)))
                                (sgs-groups st) :from-end t)))
               (unless g (setf g (%sgs-open st k h)) (push g new))
               (unless (member g mine) (push g mine))))
           (%stream-group-feed item (sgs-plans st) (nreverse mine) (nreverse new) ctx)))))))

(defun %stream-population-grounded-p (select ctx)
  "Is a streamed xsl:for-each-group's SELECT grounded (XSLT 3.0 §19.7) —
   members that are copies or atomic values, no streamed node among them?"
  (eq (stream-posture select ctx) :grounded))

(defun stream-for-each-group (select mode spec body collation ctx tree-fn &optional composite)
  "xsl:for-each-group over a STREAMED population (XSLT 3.0 §19.8.4.19):
   the population arrives open, one item at a time, through the
   transmission door; the grouping key or pattern is decided on the OPEN
   item (motionless, the analysis saw to it); the body's one consuming
   operand — over current-group() or over the group's first item — is
   computed per item as its subtree passes (STREAM-WALK*, the operand
   planned over one item by %STREAM-GROUP-PLANS) into the group's
   bucket; when the group closes, the body runs once over the bucket's
   spliced value (*STREAM-PRECOMPUTED*), its context item the first
   item, now :done, its current-group the items, position the group's
   index, size unknown (-1: fn:last refuses). group-adjacent /
   -starting-with / -ending-with close each group as the next opens
   (%STREAM-GROUP-ARRIVAL); group-by (streamable inside xsl:fork only —
   the analysis refused it elsewhere) keeps every group open and runs
   them all, in order of first appearance, when the population ends. A
   body the door cannot carry takes TREE-FN over the counted snapshot.
   A GROUNDED population (`copy-of(book)', `//Item/copy-of()') delivers
   no streamed node, so the body has none to read: it is not planned,
   and runs over the members as the tree path would — XSLT 3.0
   §19.8.4.19: `If the select expression is grounded, then the posture
   and sweep of the xsl:for-each-group instruction follow the general
   streamability rules' (internal record of 2026-10-26 S2, H6)."
  (multiple-value-bind (plans reason)
      (if (%stream-population-grounded-p select ctx)
          (values nil nil)
          (%stream-group-plans body ctx))
    (when reason
      (note-stream-degrade reason)
      (return-from stream-for-each-group
        (funcall tree-fn (stream-degrade-context ctx reason))))
    (note-stream-door :for-each-group)
    (let ((cl-xml-vocabularies/collation:*default-collation* (%stream-group-collation collation ctx))
          (st (%make-stream-grouping :mode mode :spec spec :composite composite
                                     :plans plans :body body :ctx ctx
                                     :env (xpath-env-from-context ctx))))
      (stream-select-items
       select ctx
       (lambda (item pos size)
         (declare (ignore size))
         (%stream-group-arrival st item pos))
       :usage :transmission)
      (if (eq mode :group-by)
          (dolist (g (reverse (sgs-groups st))) (%sgs-run st g))
          (when (sgs-groups st) (%sgs-run st (first (sgs-groups st))))))))

(defun exec-sequence-or-fork (instr ctx)
  "The dispatcher's one arm for xsl:sequence and xsl:fork — unstreamed
   they are the same concatenation, and keeping them in one CASE arm is
   what keeps %EXECUTE-INSTRUCTION at its complexity ceiling."
  (if (eq (car instr) :fork)
      (exec-fork instr ctx)
      (execute-body (cdr instr) ctx)))

(defun streamed-on-no-match (node ctx mode action &optional (copy-namespaces t))
  "The mode's on-no-match rule for an open streamed NODE: the same
   rules as APPLY-ON-NO-MATCH's tree arms, with the children read once
   through the door and positions counted as they arrive. COPY-NAMESPACES
   is MODE-POLICY-COPIES-NAMESPACES-P's answer, as for the tree arms."
  (let ((builder (transform-context-builder ctx))
        (kind (nav:stn-kind node)))
    (flet ((apply-children ()
             (let ((pos 0))
               (nav:stream-map-children
                node (lambda (c) (apply-template-to-node c ctx :mode mode
                                                           :position (incf pos) :size -1)))))
           (apply-attributes ()
             (let* ((atts (if (eq kind :element) (nav:attributes node) '()))
                    (n (length atts)))
               (loop for a in atts
                     for pos from 1
                     do (apply-template-to-node a ctx :mode mode :position pos :size n)))))
      (note-stream-door :on-no-match)
      ;; shallow-skip and shallow-copy: the attributes, then the children, each
      ;; its own position() sequence from 1 (spec:xslt-30#built-in-templates-shallow-copy
      ;; “6.7.3”, the two apply-templates of 6.7.5 the same; internal record of 2026-12-09, decision of 2026-12-09 —
      ;; until then the children were numbered on from the attribute count)
      (ecase action
        ((:default :text-only-copy) (apply-children))
        (:shallow-skip (apply-attributes) (apply-children))
        ((:shallow-copy :shallow-copy-all)
         (if (eq kind :document)
             (apply-children)
             (let ((prefix (nav:stn-prefix node)))
               ;; xsl:copy validation="preserve" of an element: xs:anyType (internal record plan-1001, internal record of 2026-12-09)
               (%built-in-open-element-copy builder (nav:stn-uri node) (nav:stn-local node) prefix
                                            (nav:in-scope-namespace-bindings node) copy-namespaces)
               (unwind-protect (progn (apply-attributes) (apply-children))
                 (pop-element builder)))))
        (:deep-copy (let ((*copy-namespaces* (and copy-namespaces *copy-namespaces*)))
                      (stream-copy-item node builder)))
        (:deep-skip (if (eq kind :document) (apply-children) (nav:stream-skip node)))
        (:fail
         (xslt-error "XTDE0555 — xsl:mode on-no-match='fail': no template matched ~S in mode ~S"
                     (or (nav:stn-local node) kind) mode))))))

;;; ------------------------------------------------------------------
;;; Opening a streamed source document
;;; ------------------------------------------------------------------

(defun stream-source-for-href (href)
  "The pathname a streamed xsl:source-document reads, or NIL when HREF
   cannot be streamed from a file (a scheme this processor hands to a
   handler, an absent file) — the caller then takes the tree path, which
   FN:DOC's full resolution chain serves. *STREAM-SOURCE-RESOLVER* is
   asked first, the way FN:DOC asks the document resolver."
  (or (and *stream-source-resolver* (funcall *stream-source-resolver* href))
      (ignore-errors
        (let* ((base (cl-xml-vocabularies/fn:static-base-local-path))
               ;; the FILE a file: URI names — FN::PARSE-FILE-URI (RFC
               ;; 8089). URI-TO-PATHNAME answers its DIRECTORY (it is for
               ;; base resolution), so an absolute file: href streamed from
               ;; the directory and failed — found 2026-09-28 by a cell
               ;; that, unlike the suite, wrote its href absolute.
               ;; …on this machine (FN::%FILE-HANDLER-PATH); a file: URI on
               ;; another host, or a network-path reference //host/p, is
               ;; not streamed, and the tree path's fn:doc refuses it
               (path (cond ((and (> (length href) 5) (string-equal "file:" href :end2 5))
                            (cl-xml-vocabularies/fn::%file-handler-path href))
                           ((cl-xml-vocabularies/fn::network-path-reference-p href) nil)
                           ((search ":" href) nil)
                           ((and base (plusp (length href)) (not (char= (char href 0) #\/)))
                            (merge-pathnames href base))
                           (t (pathname href)))))
          ;; a path the read cell refuses is not streamed: the tree path's
          ;; fn:doc then refuses it, FODC0016 (DOM:*TRUST-LOCAL-FILES*;
          ;; internal record of 2026-11-09)
          (and path
               (cl-xml-vocabularies/dom:trust-admits-path-p cl-xml-vocabularies/dom:*trust-local-files* path)
               (probe-file path))))))

(defun stream-strip-decision (stylesheet)
  "The xsl:strip-space judgment as the stream source asks it: a function
   of an element stream-node, T when its whitespace-only text children
   are stripped — the parent's rule, unless an ancestor-or-self carries
   xml:space=\"preserve\" (§4.4.2, the same predicate STRIP-SOURCE-TREE
   applies to a tree). NIL when the stylesheet declares no rules."
  (let ((rules (and stylesheet (xslt-stylesheet-strip-rules stylesheet))))
    (and rules
         (lambda (elem)
           ;; the ancestor axis is the navigator's, not a parent walk of
           ;; this file's own (the M1 derivation-clone audit); a stream
           ;; node's ancestors are its frames, motionless
           (and (not (xml-space-preserving-p elem))
                (element-strip-decision elem rules))))))

(defun stream-applicable-accumulators (compiled names all-p)
  "(values DECLS HOLD-BACK): the accumulator declarations a streamed
   document's use-accumulators makes applicable — NAMES the resolved
   name symbols, or every declaration when ALL-P — and the reason the
   document must take the tree path instead: one of them is not
   streamable (§18.2.9; its rules may read the subtree, which the tap
   cannot hand them). Neither → (values NIL NIL): no tap."
  (let* ((table (xslt-stylesheet-accumulators compiled))
         (decls (cond ((null table) '())
                      (all-p (let ((acc '()))
                               (maphash (lambda (k d) (declare (ignore k)) (push d acc)) table)
                               (nreverse acc)))
                      (t (loop for name in names
                               for d = (gethash name table)
                               when d collect d))))
         (unstreamable (find-if-not #'xslt-accumulator-streamable decls))
         ;; spec:xslt-40#capturing-accumulators “Capturing Accumulators”'s capture="yes": the phase="end" rule reads a
         ;; snapshot of the matched element's whole subtree, which the tap
         ;; has let pass by the time the end event arrives; this processor
         ;; takes the tree path for it rather than buffer the subtree
         ;; (X47c, a limit of ours: Streaming 4.0 §11 makes the rule
         ;; guaranteed-streamable)
         (capturing (find-if (lambda (d)
                               (some (lambda (rule) (fourth rule)) (xslt-accumulator-rules d)))
                             decls)))
    (cond (unstreamable
           (values nil (format nil "accumulator ~a is not streamable"
                               (xslt-accumulator-name unstreamable))))
          (capturing
           (values nil (format nil "accumulator ~a has a capture=\"yes\" rule"
                               (xslt-accumulator-name capturing))))
          (t (values decls nil)))))

(defun call-with-streamed-source-document (source href ctx body-fn &key accumulators validator)
  "Open SOURCE (a pathname) as a stream, install the ACCUMULATORS (the
   applicable declarations, every one streamable) as a tap on its
   cursor, run BODY-FN on a context focused on its document node, close
   the stream whatever happens. VALIDATOR, when given, is a function of
   the stream document called FIRST — it installs a validating tap ahead
   of every other, so the accumulators and the body see each node only
   after it has been judged and provisionally annotated (XSLT 3.0 §2.12
   Streamed Validation) — and returns a function called after BODY-FN
   returns, which judges what the body did not read (W3d, 2026-10-21).

   A fetch the parse trust refuses (DOM:EXTERNAL-RESOURCE-UNTRUSTED, a
   SERIOUS-CONDITION the producer hands the cursor) is this door's
   err:FODC0016, as the tree route's fn:doc door makes it: an ERROR the
   stylesheet's xsl:try and the host's handler see. Escaping as itself it
   passed every handler that catches errors — reachable by default once
   the trust's default was closed (decision of 2026-11-21, internal record of 2026-11-21)."
  (note-stream-door :source-document)
  (handler-case
      (let ((doc (nav:open-stream-document
                  source
                  :base-uri (namestring (merge-pathnames source))
                  ;; Stripped per the stylesheet, as the principal source is
                  ;; in %OPEN-INITIAL-STREAM. XSLT 3.0 §4.4 lists "any document
                  ;; read using xsl:source-document" among the trees §4.4.2's
                  ;; stripping applies to, and 5d261c3 (2026-09-14) made the
                  ;; TREE path do so; this door was opened unstripped "for
                  ;; parity" with the tree path as it was before that, and
                  ;; the disparity read `/BOOKLIST/BOOKS/ITEM[1]//text()' as
                  ;; 23 nodes streamed against 11 in a tree (sx-comma-021 and
                  ;; the -021/-022 cases of fifteen streaming sets, 2026-09-15,
                  ;; narrative sx-streamability-regression).
                  :strip-decision (stream-strip-decision (transform-context-stylesheet ctx))
                  :name href)))
        (unwind-protect
             (let* ((finish (and validator (funcall validator doc)))
                    (sub (establish-focus ctx doc :position 1 :size 1
                                          :clear-current-template t
                                          :kind :source-document)))
               (when accumulators
                 (note-stream-door :accumulator-tap)
                 (install-streamed-accumulators doc accumulators ctx))
               (multiple-value-prog1
                   (cl-xml-vocabularies/fn:with-xpath-context
                       (:xslt-current-node doc)
                     (funcall body-fn sub))
                 (when finish (funcall finish))))
          (nav:close-stream-document doc)))
    (cl-xml-vocabularies/dom:external-resource-untrusted (c)
      ;; under 3.1 fn:doc's FODC0002, as the tree route's door raises it
      ;; (FN::EXTERNAL-REFUSAL-CODE; internal record of 2026-12-01)
      (error "err:~a — xsl:source-document: ~a"
             (cl-xml-vocabularies/fn::external-refusal-code c "FODC0002") c))))
