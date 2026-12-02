;;;; xpath-stream.lisp — streaming XPath evaluation over an event log.
;;;;
;;;; Narrative: memory/narrative/streamable-xpath-2026-08.md
;;;; Lab precursor: experiments/streaming-lab.lisp (oracle-verified
;;;; before this module existed; the lab stays as the pedagogical
;;;; artifact, this module is the engineered form over real IR).
;;;;
;;;; THE ARCHITECTURAL EQUATION this module makes literal:
;;;;
;;;;     full architecture = f(streaming architecture,
;;;;                           static conveniences)
;;;;
;;;; The event log is the truth; the tree is a materialized
;;;; convenience. Queries whose Kleisli composition reassociates into
;;;; a single bounded-state fold over the log run on the STREAMING
;;;; side (see `compile-stream-query`); queries that need the
;;;; node-set monad's normalization to do real work (reverse axes,
;;;; predicates — for now) are answered by the STATIC side after
;;;; materializing (`evaluate-hybrid` is f). `:snapshot` delivery is
;;;; the seam between them: stream-select an island, materialize just
;;;; that island, run arbitrary static XPath within it.
;;;;
;;;; SPEC-STATUS DISCIPLINE (safely-more-permissive, communicated):
;;;; the classifier derives streamability from the algebraic shape of
;;;; the composition, not from the XSLT 3.0 posture/sweep tables.
;;;; Where it accepts MORE than the W3C guaranteed-streamable class
;;;; (e.g. multiple descendant sweeps — the automaton's set-valued
;;;; state stays single-pass and bounded), the query carries
;;;; :spec-status :extended, `explain-query` says so in prose, and
;;;; compilation signals a `streamability-note` (a SIGNAL, not an
;;;; error — ignorable by default, catchable by developers who want
;;;; to hold the guaranteed-streamable line).

(in-package :cl-xml-vocabularies/xpath-stream)

;;; ---------------------------------------------------------------
;;; Events — the log record vocabulary.
;;;
;;; Each record is self-describing: a start-element record carries
;;; its attributes (a consumer must never need to look ahead or back
;;; to interpret a record). This is the property that generalizes to
;;; a Loom log entry; see the narrative's Loom-log findings.

(defstruct (xevent (:constructor %make-xevent (kind name attrs text &optional sym uri)))
  (kind nil :type (member :start-element :end-element :text))
  (name nil :type (or null string))
  (attrs nil :type list)                ; alist local-name -> value
  ;; TEXT is a string for the materialised sources (list, tree) and a
  ;; BORROWED DOM:TEXT-RUN for the scanner source. The run is only
  ;; valid for the duration of the callback that delivered it — the
  ;; fold copies out of it immediately (bytes to bytes, no decode) and
  ;; any consumer that RETAINS events must materialise it first. See
  ;; EVENT-RETAINABLE and the :events / :snapshot delivery paths.
  (text nil :type (or null string dom:text-run))
  ;; SYM/URI are set on a :start-element event ONLY (nothing in the
  ;; fold reads them off an :end-element). SYM is the element's NAME,
  ;; the expanded name's symbol, and the ONE thing RUN-STREAM-QUERY's
  ;; matcher compares (internal record plan-0385): a tree source reads the node's stored
  ;; NAME (DOM:NODE-NAME-SYMBOL), the scanner source the scan's own
  ;; %EVENT-SYMBOL, one INTERN per distinct name (3.4% on a 4.8 MB drain,
  ;; internal record plan-0385 S1; backlog_scan_performance CLOSED-2 had measured an
  ;; INTERN per element), START-EVENT the symbol of the URI and name it is
  ;; given. URI is the namespace URI ("" for none, NIL when unknown to the
  ;; source); an event with no URI and no symbol satisfies no name test
  ;; rather than a silent no-namespace guess.
  (sym nil)
  (uri nil :type (or null string)))

(defun start-event (name &optional attrs sym uri)
  (%make-xevent :start-element name attrs nil
                (or sym (and uri name (dom:slice-name-test-symbol uri name)))
                uri))

(defun end-event (name) (%make-xevent :end-element name nil nil))
(defun text-event (string) (%make-xevent :text nil nil string))
(defun run-event (run) (%make-xevent :text nil nil run))

(defun xevent-text-string (ev)
  "EV's text as a string, decoding a borrowed run if that is what it
   carries. Every consumer that needs characters rather than bytes
   goes through here, so the two source flavours stay interchangeable
   everywhere except the fast path that exists to avoid this call."
  (let ((tx (xevent-text ev)))
    (if (dom:text-run-p tx) (dom:run-string tx) tx)))

(defun event-retainable (ev)
  "EV, guaranteed safe to keep past the current callback. A borrowed
   run is copied into a string; anything else is already owned.
   Retaining an event without this is the one way to misuse a scanner
   source, so the safe form has a name."
  (if (dom:text-run-p (xevent-text ev))
      (text-event (dom:run-string (xevent-text ev)))
      ev))

;;; ---------------------------------------------------------------
;;; Sources — anything that can replay a log, oldest record first.
;;;
;;; The protocol is one generic function; a Loom log becomes a
;;; source by adding a method. A `function` source is a closure
;;; that pushes events at FN itself (live/incremental feeds).

(defgeneric map-events (source fn)
  (:documentation "Call FN once per xevent of SOURCE, in log order."))

(defmethod map-events ((source list) fn)
  (dolist (ev source) (funcall fn ev)))

(defmethod map-events ((source function) fn)
  (funcall source fn))

(defstruct (tree-event-source (:constructor %make-tree-event-source (document root)))
  document root)

(defun make-tree-event-source (document-or-element)
  "Adapt a materialized tree into an event source (the inverse
   projection: recover the log from the tree). Accepts a document or
   an element node."
  (let* ((root (if (eq (dom:node-type document-or-element) :element)
                   document-or-element
                   (dom:document-element document-or-element))))
    (%make-tree-event-source document-or-element root)))

(defmethod map-events ((source tree-event-source) fn)
  (labels ((walk (n)
             (case (dom:node-type n)
               (:element
                (funcall fn (start-event
                             (dom:local-name n)
                             (mapcar (lambda (a)
                                       (cons (dom:local-name a)
                                             (dom:string-value a)))
                                     (dom:attributes n))
                             ;; the stored NAME (internal record plan-0385; until then
                             ;; NODE-NAME-SYMBOL-IF-SUNK, NIL but on a
                             ;; slice or a piece)
                             (dom:node-name-symbol n)
                             (dom:namespace-uri n)))
                (dolist (c (dom:child-nodes n)) (walk c))
                (funcall fn (end-event (dom:local-name n))))
               (:text
                (funcall fn (text-event (dom:string-value n)))))))
    (walk (tree-event-source-root source))))

;;; ---------------------------------------------------------------
;;; Log slice -> XML text (for :snapshot island materialization and
;;; for materializing a whole non-tree source on the static side).

(defun escape-xml (string attribute-p)
  (with-output-to-string (out)
    (loop for ch across string
          do (case ch
               (#\& (write-string "&amp;" out))
               (#\< (write-string "&lt;" out))
               (#\> (write-string "&gt;" out))
               (#\" (if attribute-p
                        (write-string "&quot;" out)
                        (write-char ch out)))
               (t (write-char ch out))))))

(defun events->xml (events)
  "Serialize a well-nested event slice back to XML text."
  (with-output-to-string (out)
    (dolist (ev events)
      (ecase (xevent-kind ev)
        (:start-element
         (format out "<~A" (xevent-name ev))
         (loop for (name . value) in (xevent-attrs ev)
               do (format out " ~A=\"~A\"" name (escape-xml value t)))
         (write-char #\> out))
        (:text (write-string (escape-xml (xevent-text-string ev) nil) out))
        (:end-element (format out "</~A>" (xevent-name ev)))))))

;;; ---------------------------------------------------------------
;;; Classification — fragment membership derived from the shape of
;;; the Kleisli composition (see eval.lisp `eval-path` for the tree
;;; side's two arrows). A step list is streamable when the node-set
;;; monad's normalization (dedupe + doc-order sort) is the identity
;;; over it: forward, downward, single-pass.

(define-condition streamability-note (simple-condition) ()
  (:documentation
   "Signaled (not errored) when a query is accepted as streamable
    BEYOND the W3C guaranteed-streamability class. Ignorable by
    default; handle it to enforce the stricter spec line:
      (handler-case (compile-stream-query s)
        (streamability-note () ...reject or log...))"))

(defstruct (sstep (:constructor make-sstep (closure-p name &optional uri symbol)))
  closure-p                             ; t = descendant semantics
  name                                  ; string, or :any for *
  ;; URI/SYMBOL: NIL for :any only. Every NAME test is STRICT — a
  ;; Q{uri}local form, a resolved prefix:local, or a bare name in the
  ;; default element namespace ("" when none is declared). A bare name
  ;; was LENIENT until 2026-09-28 (any namespace), the fold mirroring
  ;; NODE-TEST-MATCHES-P's rule of the time (symbol-identity-node-tests).
  ;; SYMBOL is precomputed once via SLICE-NAME-TEST-SYMBOL — the same
  ;; door APPLY-STEP's fast path uses (eval.lisp:5820-5854) — so a
  ;; slice/piece-backed event source matches with one EQ.
  uri
  symbol)

(defun classify-step-test (test)
  "Classify TEST (a parser IR node test) for a stream-fold step.
   Returns (values KIND NAME URI):
     :any             — wildcard *
     :strict NAME URI  — a name: a bare one in the default element
                         namespace, \"\" when none is declared
     :unresolved-prefix NAME nil — a prefix:local form REJECT-CODE
     :unsupported TEST nil — a shape this fragment does not cover

   Mirrors NODE-TEST-MATCHES-P's string-test rule: a bare name is the
   name in the default element namespace — NIL included, as \"\" (no
   namespace); there is no :lenient kind since 2026-09-28. A
   prefix:local form resolves through DOM:RESOLVE-NAME-TEST-PREFIX,
   the SAME function APPLY-STEP's own resolve-node-test call uses, so
   a prefix resolves identically on both sides of evaluate-hybrid."
  (cond
    ((eq test '*) (values :any nil nil))
    ((stringp test)
     (values :strict test (or dom:*default-element-namespace* "")))
    ((and (consp test) (eq (car test) :qname-uri))
     (values :strict (third test) (second test)))
    ((and (consp test) (eq (car test) :qname))
     (let ((uri (dom:resolve-name-test-prefix (second test) nil)))
       (if uri
           (values :strict (third test) uri)
           (values :unresolved-prefix (second test) nil))))
    (t (values :unsupported test nil))))

(defun build-sstep (kind closure-p name uri reject)
  "An SSTEP for one CLASSIFY-STEP-TEST result, or a call to REJECT (a
   function of one reason string — the caller's :COVERAGE REJECT
   closure) for a kind this fragment does not turn into a step."
  (ecase kind
    (:any (make-sstep closure-p :any))
    (:strict (make-sstep closure-p name uri (dom:slice-name-test-symbol uri name)))
    (:unresolved-prefix
     (funcall reject (format nil "XPST0081 — namespace prefix ~S in a name test is not bound in the static context" name)))
    (:unsupported (funcall reject (format nil "unsupported node test ~S" name)))))

(defstruct stream-query
  source-text ir verdict spec-status notes reason
  ;; :JUDGMENT — the composition genuinely does not reassociate into a
  ;;             stream fold. A claim about the EXPRESSION.
  ;; :COVERAGE — this fragment does not classify that shape yet. A
  ;;             claim about THIS MODULE.
  ;;
  ;; The two were distinguishable only by reading the message, which
  ;; makes any consumer that cares string-match prose. They are not
  ;; the same fact: a judgment can be checked against the W3C
  ;; posture/sweep sets and can be WRONG; a coverage limit cannot be
  ;; wrong, only narrow.
  reason-kind
  steps                                 ; vector of sstep (element steps)
  attr-name                             ; string/:any if final step is @
  ;; :PATH  — a step machine RUN-STREAM-QUERY can execute.
  ;; :VALUE — a value-shaped expression (a fold over variables and
  ;;          literals) that is CLASSIFIED but not executable here: it
  ;;          has no steps, and RUN-STREAM-QUERY refuses it rather than
  ;;          quietly selecting nothing, which is what an empty step
  ;;          vector would otherwise look like.
  (shape :path)
  ;; XSLT 3.0 §19 posture and sweep, carried explicitly because the two
  ;; consumers ask DIFFERENT questions of the same verdict:
  ;;   - the W3C posture/sweep sets ask "guaranteed-streamable?",
  ;;     which is (not roaming) and (not free-ranging) — CONSUMING
  ;;     passes;
  ;;   - an xsl:accumulator with streamable="yes" asks §18.2's
  ;;     narrower question, MOTIONLESS, where consuming does not.
  ;; A single boolean cannot answer both, and collapsing them is how a
  ;; consuming rule body gets accepted as a motionless one.
  posture                               ; :grounded :striding :climbing :roaming
  sweep)                                ; :motionless :consuming :free-ranging

(defun query-source-text (q) (stream-query-source-text q))
(defun query-verdict (q) (stream-query-verdict q))
(defun query-spec-status (q) (stream-query-spec-status q))
(defun query-notes (q) (stream-query-notes q))
(defun query-reason (q) (stream-query-reason q))
(defun query-reason-kind (q) (stream-query-reason-kind q))
(defun query-streamable-p (q) (eq (stream-query-verdict q) :streamable))
(defun query-shape (q) (stream-query-shape q))
(defun query-posture (q) (stream-query-posture q))
(defun query-sweep (q) (stream-query-sweep q))

(defun query-motionless-p (q)
  "Does Q satisfy XSLT 3.0 §18.2 @accumulator-criterion — the criterion an xsl:accumulator
   rule must meet for streamable=\"yes\"?

   STRICTLY STRONGER than QUERY-STREAMABLE-P, and the two must not be
   confused. `string(.)` on an element is grounded/CONSUMING: inside
   the guaranteed-streamable class the W3C sets score, and outside
   §18.2 @consumer-contract. A consumer that asked QUERY-STREAMABLE-P and accepted the
   answer as motionless would admit exactly that expression."
  (and (query-streamable-p q) (eq (stream-query-sweep q) :motionless)))

(defun step-name-form (test)
  "Normalize an IR node test to :any / a local-name string, or NIL
   if it is a form this fragment does not cover."
  (cond ((eq test '*) :any)
        ((stringp test) test)
        (t nil)))

;;;; ---------------------------------------------------------------
;;;; Value-shaped classification (v0.2)
;;;;
;;;; The v0.1 fragment is PATH-shaped, and `:coverage` on everything
;;;; else means OUTSIDE THE FRAGMENT — not judged-unstreamable.
;;;; Measured 2026-08-26 (accumulator-scope-oracle S0): the four
;;;; accumulator-rule bodies of the scope stylesheet came back
;;;; :COVERAGE, and so did `ancestor::`, `preceding::` and `//` — a
;;;; UNIFORM answer, therefore evidence about the probe rather than
;;;; about the expressions. The controls settled it: `child::a/child::b`
;;;; and `child::a/descendant::b` return STREAMABLE, so the probe works
;;;; and the fragment simply had no opinion on value shape.
;;;;
;;;; Value-shaped = a fold over variables and literals rather than tree
;;;; axes. Those touch no axis at all, so posture is grounded and sweep
;;;; motionless BY CONSTRUCTION — which is exactly XSLT 3.0 §18.2's
;;;; criterion for an xsl:accumulator rule to be streamable="yes".
;;;;
;;;; DEFAULT-DENY. Every table below is a whitelist and every
;;;; unrecognized IR head falls through to a :coverage rejection. The
;;;; suite's failure direction is UNSOUNDNESS — accepting something the
;;;; spec analyses as roaming/free-ranging — and narrowness is the safe
;;;; side to err on, so an unknown shape is never given the benefit of
;;;; the doubt.

(defparameter +value-structural-functions+
  '(;; cardinality and sequence surgery: items are counted, kept,
    ;; dropped or reordered -- never OPENED. A node passing through
    ;; these is a value in a sequence, not a subtree read.
    "count" "empty" "exists" "reverse" "subsequence" "remove"
    "insert-before" "head" "tail"
    ;; the effective boolean value of a node is EXISTENCE (XPath 2.0
    ;; 2.4.3): boolean(<e/>) is true with the subtree unread.
    "boolean" "not" "true" "false"
    ;; focus scalars: the POSITION, not the tree
    "position" "last"
    ;; a node's NAME is in hand at its start event
    "local-name" "name" "namespace-uri")
  "Functions that never read a node argument's VALUE. Their sweep is
   the strongest sweep among their arguments and nothing more -- a
   striding argument stays a counted or named node.

   The split from +VALUE-MOTIONLESS-FUNCTIONS+ is load-bearing, and it
   was a REVIEW catch (2026-08-26), not part of the original build:
   count(.) on an element is motionless, sum(.) on the same element is
   not, and the first version had them in one table -- so concat(., 'x')
   was accepted as a motionless accumulator body while reading the
   element's whole string value.")

(defparameter +value-motionless-functions+
  '(;; string manipulation over atomics
    "concat" "string-join" "substring" "substring-before" "substring-after"
    "string-length" "starts-with" "ends-with" "contains" "normalize-space"
    "upper-case" "lower-case" "translate" "codepoints-to-string"
    "string-to-codepoints" "compare" "matches" "replace" "tokenize"
    ;; atomization itself
    "string" "data"
    ;; value comparison over sequences
    "index-of" "distinct-values"
    ;; numeric
    "abs" "floor" "ceiling" "round" "number" "sum" "min" "max" "avg")
  "Functions that are motionless GIVEN ATOMIC arguments -- and that
   ATOMIZE a node argument to get one.

   The atomization is priced, not assumed away: a node's typed value is
   a subtree read, complete only at the end event, so a node-postured
   argument adds exactly the sweep string(.) itself costs -- motionless
   over a text node, consuming otherwise. `string` and `data` are not
   special: string(.) and concat(., 'x') read the same value through
   the same door.")

(defparameter +value-implicit-context-value-functions+
  '("string" "data" "normalize-space" "string-length" "number")
  "Zero-argument forms that default to the CONTEXT ITEM'S VALUE:
   string() is string(.). The 2026-08-26 review found the same
   implicit default unpriced in normalize-space(), string-length() and
   number() -- each was motionless with zero arguments while being a
   subtree read on an element. A zero-arg call to one of these
   atomizes the context item exactly as the explicit form does.")

(defparameter +value-moving-functions+
  '("root" "id" "idref" "key" "doc" "doc-available" "document"
    "collection" "unparsed-entity-uri" "generate-id")
  "Functions whose result may sit anywhere in the tree.

   Rejected as :JUDGMENT, not :COVERAGE -- the distinction the
   STREAM-QUERY struct exists to preserve. This is a claim ABOUT THE
   EXPRESSION that can be checked against the W3C tables and could be
   wrong, not a statement that this module has not got to it yet.")

(defparameter +value-structural-operators+
  '(:and :or :instance-of :treat)
  "Operators that take a node operand WITHOUT reading its value:
   and/or take the effective boolean value, which for a node is
   existence; instance-of asks its TYPE; treat asserts and passes it
   through unread.")

(defparameter +value-atomizing-operators+
  '(:+ :- :* :div :idiv :mod :neg
    := :/= :< :<= :> :>= :eq :ne :lt :le :gt :ge
    :to :cast :castable)
  "Operators whose operands are atomized: arithmetic, value and
   general comparison, range, cast. A node operand costs its own
   atomization -- `. lt 3` on an element is a subtree read, and the
   2026-08-26 review measured the first version accepting it as
   motionless.")

(defun %sweep-max (&rest sweeps)
  "Strongest sweep wins: motionless < consuming < free-ranging."
  (let ((rank '((:motionless . 0) (:consuming . 1) (:free-ranging . 2))))
    (car (first (last (sort (mapcar (lambda (s) (cons s (cdr (assoc s rank))))
                                    (remove nil sweeps))
                            #'< :key #'cdr))))))

(defun %posture-join (&rest postures)
  "A sequence containing nodes is only as settled as its worst member."
  (let ((ps (remove nil postures)))
    (cond ((member :roaming ps) :roaming)
          ((member :climbing ps) :climbing)
          ((member :striding ps) :striding)
          (t :grounded))))

(defun %node-posture-p (posture)
  (member posture '(:striding :climbing :roaming)))

(defun %value-atomization-sweep (context-kind)
  "The sweep cost of reading a node's typed value.

   A text node's characters are in hand at its own event; anything
   else is a subtree read, complete only at the end event. Absent
   knowledge of the context (NIL), the answer is CONSUMING -- the
   sound side: still inside the guaranteed-streamable class the W3C
   sets score, outside the motionless class an accumulator needs, so
   a consumer declines rather than accepting a body that must read a
   subtree."
  (if (eq context-kind :text) :motionless :consuming))

(defun %value-type-designator-p (form)
  "Type syntax under :cast/:instance-of/:treat -- not an expression,
   carries no motion."
  (and (consp form)
       (member (first form) '(:seq-type :single-type :atomic-type))))

(defun %fold-value-args (args walk context-kind atomize-p)
  "Fold WALK over ARGS. Returns (values POSTURES SWEEP): each
   argument's posture, and the strongest sweep seen -- including,
   when ATOMIZE-P, the atomization cost of any node-postured
   argument. ATOMIZE-P is the whole difference between count(.) and
   sum(.) on an element."
  (let ((postures '()) (sweep :motionless))
    (dolist (a args (values (nreverse postures) sweep))
      (multiple-value-bind (p s) (funcall walk a)
        (push p postures)
        (setf sweep (%sweep-max sweep s))
        (when (and atomize-p (%node-posture-p p))
          (setf sweep (%sweep-max sweep (%value-atomization-sweep context-kind))))))))

(defun %classify-value-call (name args walk context-kind reject-fn)
  "Classify one function call in the value fragment.

   Dispatch is over DECLARED tables and the default arm REJECTS --
   the whitelist discipline the suite's default-deny cell pins. Every
   table's classification rule is in its own docstring."
  (cond
    ((member name +value-moving-functions+ :test #'equal)
     (funcall reject-fn :judgment
              (format nil "fn:~a may return nodes anywhere in the tree; a bounded single pass cannot reach them" name)))
    ((member name +value-structural-functions+ :test #'equal)
     (multiple-value-bind (ps sweep) (%fold-value-args args walk context-kind nil)
       (declare (ignore ps))
       (values :grounded sweep)))
    ((member name +value-motionless-functions+ :test #'equal)
     (multiple-value-bind (ps sweep) (%fold-value-args args walk context-kind t)
       (declare (ignore ps))
       (when (and (null args)
                  (member name +value-implicit-context-value-functions+ :test #'equal))
         (setf sweep (%sweep-max sweep (%value-atomization-sweep context-kind))))
       (values :grounded sweep)))
    (t
     (funcall reject-fn :coverage
              (format nil "fn:~a is not in the v0.2 value fragment's declared function tables" name)))))

(defun classify-value-ir (ir context-kind reject-fn)
  "Classify a value-shaped IR node. Returns (values POSTURE SWEEP).

   REJECT-FN is called with (kind reason) and does not return.
   CONTEXT-KIND is :text, :element, or NIL (unknown) -- it decides
   what ATOMIZING the context item costs, which is the one fact
   string(.) needs and does not contain. See
   %VALUE-ATOMIZATION-SWEEP; NIL answers consuming, the sound side."
  (labels ((walk (node)
             (cond
               ((not (consp node))
                (funcall reject-fn :coverage
                         (format nil "unrecognized atom in value expression: ~S" node)))
               ((member (first node) '(:literal :number :string-literal))
                (values :grounded :motionless))
               ;; a variable names a value already bound; binding a
               ;; STREAMED node to a variable is what XSLT 3.0 forbids,
               ;; so a reference is grounded by the rules that let it
               ;; exist at all
               ((eq (first node) :variable) (values :grounded :motionless))
               ;; the context item ITSELF: a node (striding), but
               ;; naming it descends nowhere. Reading its VALUE is
               ;; priced at the atomization sites, not here.
               ((eq (first node) :context-item) (values :striding :motionless))
               ((eq (first node) :parent)
                (funcall reject-fn :judgment
                         "`..` climbs; a downward stream fold has no parent in hand"))
               ;; Deliberately NOT reclassified here: the path fragment
               ;; is scored against 66,643 W3C rows and this extension
               ;; must leave every one untouched.
               ((eq (first node) :path)
                (funcall reject-fn :coverage
                         "nested path inside a value expression: not classified in v0.2"))
               ((member (first node) +value-structural-operators+)
                (multiple-value-bind (ps sweep)
                    (%fold-value-args (remove-if #'%value-type-designator-p (rest node))
                                      #'walk context-kind nil)
                  (declare (ignore ps))
                  (values :grounded sweep)))
               ((member (first node) +value-atomizing-operators+)
                (multiple-value-bind (ps sweep)
                    (%fold-value-args (remove-if #'%value-type-designator-p (rest node))
                                      #'walk context-kind t)
                  (declare (ignore ps))
                  (values :grounded sweep)))
               ;; sequence construction keeps its members AS THEY ARE --
               ;; no value is read by (a, b)
               ((member (first node) '(:sequence :union))
                (multiple-value-bind (ps sweep)
                    (%fold-value-args (rest node) #'walk context-kind nil)
                  (values (apply #'%posture-join ps) sweep)))
               ;; a predicate is an EBV or positional test over the
               ;; item; any value READ happens inside the predicate
               ;; expression and is priced there
               ((eq (first node) :filter)
                (destructuring-bind (base &rest preds) (rest node)
                  (multiple-value-bind (bp bs) (walk base)
                    (multiple-value-bind (ps sweep)
                        (%fold-value-args preds #'walk context-kind nil)
                      (declare (ignore ps))
                      (values bp (%sweep-max bs sweep))))))
               ((eq (first node) :if)
                (destructuring-bind (test then else) (rest node)
                  (multiple-value-bind (tp ts) (walk test)
                    (declare (ignore tp))
                    (multiple-value-bind (np ns) (walk then)
                      (multiple-value-bind (ep es) (walk else)
                        (values (%posture-join np ep) (%sweep-max ts ns es)))))))
               ((member (first node) '(:for :let :some :every))
                (destructuring-bind (bindings body) (rest node)
                  (multiple-value-bind (ps sweep)
                      (%fold-value-args (mapcar #'third bindings)
                                        #'walk context-kind nil)
                    (declare (ignore ps))
                    (multiple-value-bind (bp bs) (walk body)
                      (values (if (member (first node) '(:some :every)) :grounded bp)
                              (%sweep-max sweep bs))))))
               ;; An unprefixed call, in either spelling (2026-09-17).
               ((and (cl-xml-vocabularies/eval:call-ir-p node)
                     (stringp (cl-xml-vocabularies/eval:call-name node)))
                (%classify-value-call (cl-xml-vocabularies/eval:call-name node)
                                      (cl-xml-vocabularies/eval:call-args node)
                                      #'walk context-kind reject-fn))
               (t
                (funcall reject-fn :coverage
                         (format nil "unrecognized value-expression form ~S" (first node)))))))
    (walk ir)))

(defun compile-stream-query (xpath-string &key namespaces context-kind)
  "Parse XPATH-STRING and classify it against the streamable
   fragment. Always returns a STREAM-QUERY whose verdict, spec-status
   and notes COMMUNICATE what was decided and why; `explain-query`
   renders that for humans. Signals `streamability-note` when the
   verdict exceeds the W3C guaranteed-streamable class.

   CONTEXT-KIND (:text, :element, or NIL) tells the value-shaped
   classifier what the context item IS, which is the one fact
   `string(.)` needs and does not contain: motionless on a text node,
   consuming on an element. NIL answers consuming, the sound side.

   NAMESPACES is a prefix->URI alist for resolving a `prefix:local`
   node test — the SAME shape and role as
   DOM:*STATIC-NAMESPACE-BINDINGS*, which this dynamically binds
   around compilation. Omit it to fall back on whatever a host
   already has bound (an XSLT compile scope, a test environment),
   exactly as APPLY-STEP does for the tree side."
  (let ((dom:*static-namespace-bindings* (or namespaces dom:*static-namespace-bindings*))
        (ir (parser:parse-xpath xpath-string))
        (notes '()))
    (labels ((reject (kind reason)
               (check-type kind (member :judgment :coverage))
               (return-from compile-stream-query
                 (make-stream-query
                  :source-text xpath-string :ir ir
                  :verdict :not-streamable :reason reason :reason-kind kind
                  :notes (reverse notes)))))
      (unless (and (consp ir) (eq (first ir) :path))
        ;; v0.2: value-shaped expressions are classified rather than
        ;; waved through as :coverage. A verdict here carries NO steps —
        ;; there is no path automaton to build — so the shape marker is
        ;; what stops RUN-STREAM-QUERY treating an empty step vector as
        ;; "selects nothing".
        (multiple-value-bind (posture sweep)
            (classify-value-ir ir context-kind #'reject)
          (return-from compile-stream-query
            (make-stream-query
             :source-text xpath-string :ir ir
             :verdict :streamable
             ;; The W3C guaranteed class is (not roaming) and (not
             ;; free-ranging); CLASSIFY-VALUE-IR rejects both outright,
             ;; so anything reaching here is inside it.
             :spec-status :guaranteed
             :shape :value :posture posture :sweep sweep
             :steps (coerce '() 'vector)
             :notes (reverse notes)))))
      (let ((raw (rest ir))
            (steps '())
            (attr-name nil)
            (pending-closure nil))
        ;; leading context
        (cond ((equal (first raw) '(:root :node)) (pop raw))
              (t (push "relative path: stream evaluation takes the log root as context"
                       notes)))
        (loop while raw
              for step = (pop raw)
              when (equal step '(:context-item))
                do (push "explicit context item: stream evaluation takes the log root as context" notes)
              else unless (and (consp step) (consp (cdr step)))
                do (reject :coverage (format nil "unrecognized step form ~S" step))
              else
              do (destructuring-bind (axis test &rest predicates) step
                   (when predicates
                     (reject :coverage (format nil "step ~S carries predicates; predicate streamability (positional counters, windowed last()) is an open thread — materialize for now" step)))
                   (case axis
                     (:descendant-or-self
                      (unless (eq test :node)
                        (reject :coverage (format nil "descendant-or-self with non-:node test ~S" test)))
                      (when (null raw)
                        (reject :coverage "trailing descendant-or-self::node() selects every node; out of v0.1 fragment"))
                      (setf pending-closure t))
                     (:child
                      (multiple-value-bind (kind name uri) (classify-step-test test)
                        (push (build-sstep kind pending-closure name uri
                                           (lambda (r) (reject :coverage r)))
                              steps)
                        (setf pending-closure nil)))
                     (:descendant
                      (multiple-value-bind (kind name uri) (classify-step-test test)
                        (push (build-sstep kind t name uri
                                           (lambda (r) (reject :coverage r)))
                              steps)
                        (setf pending-closure nil)))
                     (:attribute
                      (unless (null raw)
                        (reject :coverage "attribute step in non-final position"))
                      (when pending-closure
                        (reject :coverage "//@x (descendant attribute) not in v0.1 fragment"))
                      (let ((name (step-name-form test)))
                        (unless name (reject :coverage (format nil "unsupported attribute test ~S" test)))
                        (setf attr-name name)))
                     (t
                      (reject :judgment (format nil "axis ~A is not forward-downward; the node-set normalization (dedupe/doc-order sort) is non-trivial there, so the composition does not reassociate into a stream fold — materialize" axis))))))
        (when pending-closure
          (reject :coverage "dangling descendant-or-self at end of path"))
        (setf steps (coerce (nreverse steps) 'vector))
        (when (zerop (length steps))
          (reject :coverage (if attr-name
                      "bare attribute step without element steps; out of v0.1 fragment"
                      "empty step list after normalization")))
        ;; spec-status: heuristic approximation of the W3C guaranteed-
        ;; streamability line — one downward sweep is guaranteed;
        ;; multiple sweeps exceed it (our set-state automaton remains
        ;; single-pass + bounded there: safe, more permissive).
        ;; Refinement against the real posture/sweep tables is an
        ;; open oracle-comparison thread in the narrative.
        (let* ((sweeps (count-if #'sstep-closure-p steps))
               (spec-status (if (<= sweeps 1) :guaranteed :extended)))
          (when (eq spec-status :extended)
            (push (format nil "~D descendant sweeps: beyond the W3C guaranteed-streamable class; accepted because the automaton's set-valued state stays single-pass and bounded (state = depth x steps, duplicates unrepresentable)" sweeps)
                  notes)
            (signal 'streamability-note
                    :format-control "query ~S is streamable-extended (beyond W3C guaranteed class)"
                    :format-arguments (list xpath-string)))
          (make-stream-query
           :source-text xpath-string :ir ir
           :verdict :streamable :spec-status spec-status
           :notes (reverse notes)
           ;; A selected path yields nodes (striding) and reads their
           ;; subtrees to deliver a value (consuming). Recorded so the
           ;; §18.2 question can be asked of a path too, and correctly
           ;; answered NO — a path body is not a motionless accumulator
           ;; rule however streamable it is.
           :shape :path :posture :striding :sweep :consuming
           :steps steps :attr-name attr-name))))))

(defun explain-query (q)
  "Human-readable account of the classification — the developer-
   facing communication channel for the safely-more-permissive
   discipline."
  (with-output-to-string (s)
    (format s "~A~%  verdict: ~A" (stream-query-source-text q) (stream-query-verdict q))
    (case (stream-query-verdict q)
      (:streamable
       (cond
         ;; A value-shaped query has no automaton to describe — its
         ;; "state bound: depth x 0 steps" would be a path account of
         ;; something that is not a path. What a reader wants here is
         ;; the §18.2 answer: posture, sweep, and whether it clears
         ;; the motionless line an accumulator needs.
         ((eq (stream-query-shape q) :value)
          (format s " (spec-status: ~A)~%  shape: value — classified, not executable (no path to run)~%  posture/sweep: ~A/~A~A"
                  (stream-query-spec-status q)
                  (stream-query-posture q) (stream-query-sweep q)
                  (if (query-motionless-p q)
                      " — MOTIONLESS: admissible as a streamable accumulator rule (XSLT 3.0 §18.2)"
                      " — not motionless: inside the guaranteed-streamable class, outside §18.2")))
         (t
          (format s " (spec-status: ~A)~%  state bound: depth x ~D step~:P~@[ + attribute test~]"
                  (stream-query-spec-status q)
                  (length (stream-query-steps q))
                  (stream-query-attr-name q))))
       (when (eq (stream-query-spec-status q) :extended)
         (format s "~%  NOTE: accepted beyond the W3C guaranteed-streamable class — see notes")))
      (:not-streamable
       (format s "~%  reason: ~A~%  route: static side of evaluate-hybrid (materialize)"
               (stream-query-reason q))))
    (dolist (n (stream-query-notes q))
      (format s "~%  note: ~A" n))))

;;; ---------------------------------------------------------------
;;; The stream fold — stack automaton over the event log.
;;;
;;; State: one bitmask per open element (the set of live composition
;;; fronts at that depth) — the transducer form of the composed
;;; Kleisli arrows. Bounded by depth x steps regardless of log
;;; length; buffering happens only inside a SELECTED subtree
;;; (string-value / slice / snapshot capture — the spec's "grounded"
;;; allowance, and the composition seam with the static side).

;;; A capture accumulates the text of ONE selected subtree. It holds
;;; bytes while every text event it has seen was a borrowed run, and
;;; degrades permanently to characters the moment a string event
;;; arrives (flushing what it had). Two consequences worth stating:
;;;
;;;   - a scanner source never builds a string for :string-value
;;;     either — it decodes ONCE at completion instead of per event
;;;     into a stream;
;;;   - a tree or list source behaves exactly as it did before, taking
;;;     the character branch from the first event onward. This is why
;;;     the change carries no regression risk for existing callers.
(defstruct (capture (:constructor make-capture (depth index)))
  depth index
  (bytes nil)                           ; (unsigned-byte 8) vector, or NIL
  (text nil)                            ; string-output-stream once degraded
  (events '()))                         ; reversed slice

(defun capture-ensure-bytes (c)
  (or (capture-bytes c)
      (setf (capture-bytes c)
            (make-array 64 :element-type '(unsigned-byte 8)
                           :adjustable t :fill-pointer 0))))

(defun capture-degrade (c)
  "Switch C to characters for good, carrying over any bytes it holds."
  (or (capture-text c)
      (let ((out (make-string-output-stream)))
        (let ((b (capture-bytes c)))
          (when (and b (plusp (fill-pointer b)))
            (write-string (bytes->string b 0 (fill-pointer b)) out)))
        (setf (capture-bytes c) nil)
        (setf (capture-text c) out))))

(defun bytes->string (vector start end)
  (sb-ext:octets-to-string
   (coerce (subseq vector start end) '(simple-array (unsigned-byte 8) (*)))
   :external-format :utf-8))

(defun capture-append (c ev)
  (let ((tx (xevent-text ev)))
    (cond
      ((dom:text-run-p tx)
       (if (capture-text c)
           (write-string (dom:run-string tx) (capture-text c))
           (multiple-value-bind (buf a b) (dom:run-bytes tx)
             (let ((dst (capture-ensure-bytes c)))
               ;; bytes to bytes — the copy the borrowed contract
               ;; requires, and the only one on this path.
               (loop for i of-type fixnum from a below b
                     do (vector-push-extend (aref buf i) dst))))))
      ((null tx))
      (t (write-string tx (capture-degrade c))))))

(defun capture-string (c)
  (cond ((capture-text c) (get-output-stream-string (capture-text c)))
        ((capture-bytes c) (bytes->string (capture-bytes c) 0
                                          (fill-pointer (capture-bytes c))))
        (t "")))

(defun capture-typed (c as)
  "The demand applied to the capture. Bytes go straight to the value;
   anything else, or a decline, takes the ordinary decode-and-parse —
   UNLESS the decline is DEFINITIVE (DEFINITELY-NOT-P, stage C of
   docs/reject-machine-scope.md), in which case the ordinary path is
   skipped too: no CAPTURE-STRING, no STRING->ATOMIC. Returns (values
   value okp) — okp NIL means neither path could produce the demanded
   type, which the caller reports as the empty result rather than
   inventing a value.

   This is the mechanism the typed-delivery arc's own headline
   prediction needed and did not have: BYTES->ATOMIC is SOUND (its
   accept implies the slow path would also accept, so its decline only
   ever means unsure, never no), which is why that arc's miss-cost
   collapse could not be reached from the accept side alone.
   DEFINITELY-NOT-P is COMPLETE in the opposite direction (slow accepts
   => machine accepts), so ITS rejection is what turns a miss into a
   true no-op rather than a slow decode-then-fail."
  (let ((b (capture-bytes c)))
    (if (and b (null (capture-text c)))
        (multiple-value-bind (v ok) (bytes->atomic b 0 (fill-pointer b) as)
          (cond
            (ok (values v ok))
            ((definitely-not-p b 0 (fill-pointer b) as) (values nil nil))
            (t (string->atomic (capture-string c) as))))
        (string->atomic (capture-string c) as))))

(defun %check-stream-query-runnable (query)
  "Refuse QUERY unless RUN-STREAM-QUERY can execute it.

   Two refusals, both load-bearing. A non-streamable query has no
   automaton. A VALUE-shaped query is streamable AND not executable:
   its step vector is legitimately empty, so run as a path it would
   match nothing and return an empty selection -- a wrong answer
   wearing the shape of a right one. Classifying an expression and
   EXECUTING it are different services; RUN-STREAM-QUERY only offers
   the second."
  (unless (query-streamable-p query)
    (error "query ~S is not streamable (~A); use evaluate-hybrid"
           (stream-query-source-text query) (stream-query-reason query)))
  (when (eq (stream-query-shape query) :value)
    (error "query ~S is value-shaped (~A/~A): classified, but it selects no nodes and has no path to run. Evaluate it with the ordinary XPath evaluator; RUN-STREAM-QUERY executes path shape only."
           (stream-query-source-text query)
           (stream-query-posture query) (stream-query-sweep query))))

(defun run-stream-query (query source &key (deliver :string-value) as on-match)
  "Run a streamable QUERY over SOURCE's event log in one pass.

     A :VALUE-shaped query is REFUSED here, with an error. It carries
     no steps because there is no path to walk, and an empty step
     vector run as a path would deliver an empty selection — a wrong
     answer indistinguishable from a correct one. Classifying such an
     expression and EXECUTING it are different services; this function
     only offers the second.

   DELIVER (element selections):
     :string-value — concatenated descendant text (bounded by item)
     :typed        — the value CONVERTED to the demanded type AS,
                     taken from the bytes directly when the source is
                     byte-backed (see typed-delivery.lisp). Items for
                     which neither path can produce the type are
                     omitted — a type mismatch is an absence, not an
                     invented value.
     :events       — the sub-log slice (list of xevents)
     :snapshot     — the slice materialized as a DOM island: the
                     static-composition seam — run any non-streamable
                     XPath *within* the island afterwards.
   Attribute selections deliver the attribute's string value, or its
   typed value under :typed.

   AS is the consumer's DEMAND — xs:integer, xs:double, xs:boolean as
   type-name strings, or NIL to infer. Consulted only for :typed, where it
   becomes the classifier's prior, so the pass that would INFER a type
   instead VALIDATES the declared one.

   :events and :snapshot RETAIN events past the callback that produced
   them, so with a byte-backed source their text is materialised
   through EVENT-RETAINABLE as it is captured. Those two modes pay the
   string cost by necessity; :string-value and :typed do not.

   ON-MATCH, if given, is called with each delivered value as its
   subtree COMPLETES (attribute matches: immediately). Completion
   order differs from document order for nested matches; collected
   results (the return value) are always in document order.

   Returns (values results stats-plist); stats carry :max-state-bits
   / :max-depth / :events — the measured Ashby bound."
  (%check-stream-query-runnable query)
  (let* ((retain-events (member deliver '(:events :snapshot)))
         (svec (stream-query-steps query))
         (n (length svec))
         (attr-name (stream-query-attr-name query))
         (stack (list 1))
         (captures '())
         (results (make-array 0 :adjustable t :fill-pointer t))
         (depth 0) (max-bits 0) (max-depth 0) (nevents 0))
    (labels ((emit (value index)
               (if index
                   (setf (aref results index) value)
                   (vector-push-extend value results))
               (when on-match (funcall on-match value)))
             (step-matches-p (step ev)
               "STEP matches EV. APPLY-STEP's rule, so the fold and the
                tree evaluator agree on every query form: a wildcard
                (:any) unconditionally; a NAME by EQ of the step's
                precomputed symbol on the event's (XEVENT-SYM) — the one
                name matcher's comparison (NAV:NAMED-NODE-P, internal record plan-0385).
                Every source hands the symbol: a tree source the node's
                stored NAME, the scanner its own; an event with none
                matches no name. Until internal record plan-0385 an event without one
                took local STRING= and a last-URI-object memo."
               (let ((sname (sstep-name step)))
                 (or (eq sname :any)
                     (eq (sstep-symbol step) (xevent-sym ev)))))
             (frame-bits (mask ev)
               "Child frame's live fronts + whether this element is
                a selection front's completion."
               (let ((next 0) (selected nil))
                 (dotimes (i n)
                   (when (logbitp i mask)
                     (let ((step (aref svec i)))
                       (when (sstep-closure-p step)
                         (setf next (logior next (ash 1 i))))
                       (when (step-matches-p step ev)
                         (cond ((< (1+ i) n)
                                (setf next (logior next (ash 1 (1+ i)))))
                               (attr-name
                                ;; final element step done; the
                                ;; attribute lives on THIS record —
                                ;; self-describing events pay off here
                                (loop for (aname . value) in (xevent-attrs ev)
                                      when (or (eq attr-name :any)
                                               (string= attr-name aname))
                                        do (if (eq deliver :typed)
                                               (multiple-value-bind (v ok)
                                                   (string->atomic value as)
                                                 (when ok (emit v nil)))
                                               (emit value nil))))
                               (t (setf selected t)))))))
                 (values next selected))))
      (map-events
       source
       (lambda (ev)
         (incf nevents)
         (ecase (xevent-kind ev)
           (:start-element
            (incf depth)
            (setf max-depth (max max-depth depth))
            (when retain-events
              (dolist (c captures) (push (event-retainable ev) (capture-events c))))
            (multiple-value-bind (bits selected) (frame-bits (first stack) ev)
              (push bits stack)
              (when selected
                (vector-push-extend nil results)
                (let ((c (make-capture depth (1- (fill-pointer results)))))
                  (when retain-events (push (event-retainable ev) (capture-events c)))
                  (push c captures)))
              (setf max-bits (max max-bits (reduce #'+ stack :key #'logcount)))))
           (:text
            (dolist (c captures)
              (capture-append c ev)
              (when retain-events
                (push (event-retainable ev) (capture-events c)))))
           (:end-element
            (when retain-events
              (dolist (c captures) (push (event-retainable ev) (capture-events c))))
            (when (and captures (= (capture-depth (first captures)) depth))
              (let ((c (pop captures)))
                (ecase deliver
                  (:string-value (emit (capture-string c) (capture-index c)))
                  (:typed
                   (multiple-value-bind (v ok) (capture-typed c as)
                     ;; A capture whose text cannot BE the demanded type
                     ;; yields nothing. Leaving the placeholder would put
                     ;; a NIL in the results indistinguishable from a
                     ;; genuine xs:boolean false.
                     (if ok
                         (emit v (capture-index c))
                         (setf (aref results (capture-index c)) :%dropped))))
                  (:events (emit (nreverse (capture-events c)) (capture-index c)))
                  (:snapshot
                   (emit (dom:document-element
                          (dom:parse-xml (events->xml (nreverse (capture-events c)))))
                         (capture-index c))))))
            (pop stack)
            (decf depth))))))
    (values (remove :%dropped (coerce results 'list))
            (list :max-state-bits max-bits :max-depth max-depth :events nevents))))

;;; ---------------------------------------------------------------
;;; The composition itself.

(defun materialize-source (source)
  "Static convenience: turn an event source back into a document.
   A tree source already IS one (zero cost); any other source is
   serialized and parsed — the log's materialization, made explicit."
  (if (tree-event-source-p source)
      (tree-event-source-document source)
      (let ((events '()))
        (map-events source (lambda (ev) (push ev events)))
        (dom:parse-xml (events->xml (nreverse events))))))

(defun evaluate-hybrid (xpath-string source &key (deliver :string-value) on-match)
  "full architecture = f(streaming architecture, static conveniences)

   Compile XPATH-STRING; if its composition lives in the streamable
   fragment, answer from the log in one bounded-state pass; otherwise
   materialize SOURCE and answer with the tree evaluator. Either way
   the second return value REPORTS which side answered and why:
     (:mode :streaming :spec-status ... :notes ... <stats>)
     (:mode :materialized :reason ...)
   so the routing is never silent — the Deming/Goldratt discrimination
   surfaced as data."
  (let ((query (compile-stream-query xpath-string)))
    (if (query-streamable-p query)
        (multiple-value-bind (results stats)
            (run-stream-query query source :deliver deliver :on-match on-match)
          (values results (list* :mode :streaming
                                 :spec-status (stream-query-spec-status query)
                                 :notes (stream-query-notes query)
                                 stats)))
        (let* ((doc (materialize-source source))
               (raw (xpath:evaluate xpath-string doc))
               (results (if (xpath:node-set-p raw)
                            (xpath:map-node-set->list
                             (lambda (node)
                               (ecase deliver
                                 (:string-value (dom:string-value node))
                                 ((:events :snapshot) node)))
                             raw)
                            raw)))
          (when on-match
            (if (listp results)
                (mapc on-match results)
                (funcall on-match results)))
          (values results (list :mode :materialized
                                :reason (stream-query-reason query)
                                :notes (stream-query-notes query)))))))
