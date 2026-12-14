;;;; tools/navigator-conformance.lisp — the navigator IS the contract.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Why this exists
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; A tree built from a CHARACTER STREAM and a tree built from an
;;;; EVENT STREAM have genuinely different requirements, and the more
;;;; each is optimised the more they diverge internally. The one thing
;;;; they owe each other is that NOTHING ABOVE THE NAVIGATOR CAN TELL
;;;; THEM APART: a stylesheet, an XQuery and an XPath must get the same
;;;; answers whichever route built the tree.
;;;;
;;;; That is a checkable property, and this is the check. Every
;;;; existing differential in this project compares a PAIR of
;;;; implementations (scaffold-differential, piece-differential,
;;;; mutation-differential, saxon-differential). This one compares them
;;;; through the SURFACE, which is the thing consumers actually see,
;;;; and it takes a new backend as one more row rather than a new file.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; The case that motivated it
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; 2026-08-18: the XQuery element constructor was ported onto piece
;;;; documents. It was correct on names, values, children, attributes
;;;; and serialisation — and wrong on two things nothing was asserting:
;;;;
;;;;   - a constructed element acquired a piece DOCUMENT as its root,
;;;;     so `fn:root($e)` returned a node XDM says is not there and
;;;;     `//` counted one node too many;
;;;;   - a constructed attribute reported its holder element as parent,
;;;;     where XDM requires a constructed node to be parentless.
;;;;
;;;; It surfaced as three AxisStep sets quietly leaving the clean QT3
;;;; band — a day later and two removes from the cause. The assertions
;;;; that would have named it immediately are ROOT-OF-A-CONSTRUCTED-NODE
;;;; and PARENT-OF-A-CONSTRUCTED-NODE, and they are below.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; The oracle
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; cxml-stp. Not because it is where we are going — it is what we are
;;;; removing — but because its observable behaviour is the contract
;;;; every consumer was written against, and a specification with an
;;;; executable form beats one written down. When STP finally goes, the
;;;; oracle becomes whichever backend is then canonical; the suite does
;;;; not change shape.
;;;;
;;;; Usage (cold image):
;;;;   sbcl --non-interactive --load ~/quicklisp/setup.lisp \
;;;;        --eval '(load "tools/navigator-conformance.lisp")' \
;;;;        --eval '(cl-xml-vocabularies/navigator-conformance:run)'

(unless (find-package "CL-XML-VOCABULARIES/DOM")
  (asdf:load-system "cl-xml-vocabularies/impl"))

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

;;; The navigator backend for cxml-stp trees. /impl carries neither: not
;;; dom-stp since 2026-08-19, when /xslt dropped it in favour of the piece
;;; result tree, and not the cxml-stp library since 2026-10-02 (until then
;;; `cxml-stp:make-builder` read and parsed fine in an /impl image with no
;;; STP backend). Loading dom-stp brings both. The gap is invisible until the
;;; first nav: generic reaches an stp: node, which is why this is a
;;; separate, unconditional load rather than a clause inside the
;;; find-package guard above: a warm image holding /impl and not
;;; dom-stp is exactly the broken case.
(load-without-reload:load-without-reload "cl-xml-vocabularies/dom-stp")

(defpackage #:cl-xml-vocabularies/navigator-conformance
  (:nicknames #:navigator-conformance)
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom))
  (:export #:run #:*fixtures*))

(in-package #:cl-xml-vocabularies/navigator-conformance)

;;; ===================================================================
;;; Fixtures
;;; ===================================================================
;;;
;;; Chosen for the SHAPES that distinguish representations, not for
;;; coverage of XML. Each one is here because some backend could
;;; plausibly get it wrong in a way names-and-values comparison would
;;; miss.

(defparameter *fixtures*
  `(("bare element"            "<a/>")
    ("nested elements"         "<a><b><c/></b></a>")
    ("mixed content"           "<a>t1<b/>t2<c/>t3</a>")
    ("attributes"              "<a x='1' y='2'/>")
    ("namespaced"              "<p:a xmlns:p='http://x/' p:k='v'><p:b/></p:a>")
    ("default namespace"       "<a xmlns='http://d/'><b/></a>")
    ("nested redeclaration"    "<a xmlns:p='http://1/'><p:b xmlns:p='http://2/'/></a>")
    ("comment and PI"          "<a><!--c--><?pi data?><b/></a>")
    ("adjacent text"           "<a>one two three</a>")
    ("deep chain"              "<a><b><c><d><e/></d></c></b></a>")
    ;; The shape whose axis behaviour caught the 2026-08-18 defect:
    ;; several siblings at two depths, so following:: and preceding::
    ;; have non-trivial answers at every node.
    ("axis fan"                "<root><c1/><c2/><c3><g1><l1/></g1></c3></root>")
    ("empty text edges"        "<a><b/><c/></a>")
    ("entity-ish text"         "<a>&lt;not markup&gt; &amp; more</a>")
    ;; internal record of 2026-11-14: line ends (XML 1.0 §2.11) in text and an attribute —
    ;; what a cxml oracle reading STRINGS reported as a difference
    ("line ends 1.0"           ,(format nil "<a x='1~a~a2~a3'>t~a~au~av</a>"
                                        #\Return #\Newline #\Return #\Return #\Newline #\Return))
    ("line ends 1.1, CR only"  ,(format nil "<?xml version='1.1'?><a x='1~a~a2'>t~au</a>"
                                        #\Return #\Newline #\Return))
    ("NEL and LS in 1.0"       ,(format nil "<a x='1~a2'>t~au</a>" (code-char #x85) (code-char #x2028))))
  "(label . xml-string). Kept small and shape-driven — this suite is
   about representational agreement, not XML coverage.")

;;; ===================================================================
;;; Comparison through the surface
;;; ===================================================================

(defvar *failures* nil)

(defun fail (fixture route path fmt &rest args)
  (push (list fixture route path (apply #'format nil fmt args)) *failures*))

(defun node-signature (node)
  "Everything the navigator says about NODE ITSELF, as comparable data.

   Deliberately NOT including the node's identity or its position in
   any host structure — two representations agree when they answer the
   same questions the same way, not when they are built alike.

   ▶ A DOCUMENT node's NAME is excluded, and the exclusion is a
   finding rather than a convenience. XDM gives a document node no
   name at all, so there is nothing for the three backends to agree
   ON — and measured 2026-08-18 they duly disagree three ways:

       cxml-stp   local-name NIL   qualified-name \"\"
       scaffold   local-name \"\"    qualified-name \"\"
       piece      local-name NIL   qualified-name NIL

   All three are defensible spellings of \"no name\"; none is wrong;
   nothing above the navigator should be asking. Asserting on it would
   make this suite fail for a reason it is not about, and normalising
   it silently would erase a real inconsistency. It is recorded here
   and left as a small, named piece of drift to settle deliberately —
   see docs/constructed-nodes-spec.md."
  (let* ((kind (nav:node-type node))
         ;; XDM gives a name to elements, attributes and PIs (whose
         ;; name is its target). Documents, text and comments have
         ;; none, and that is where the backends diverge.
         (named-p (member kind '(:element :attribute :processing-instruction))))
    (list :type kind
          :local (if named-p (nav:local-name node) :no-name)
          :uri (if named-p (or (nav:namespace-uri node) "") :no-name)
          ;; A PI's qualified name is its target and the backends spell
          ;; the ABSENCE of a prefix differently there too; local-name
          ;; already pins the target, so this asserts qualified-name
          ;; only where a prefix can actually appear.
          :qname (if (member kind '(:element :attribute))
                     (nav:qualified-name node)
                     :no-name)
          :value (nav:string-value node))))

(defun attribute-set (node)
  "NODE's attributes as an order-independent set.

   ORDER IS DELIBERATELY NOT COMPARED. The Infoset says attribute
   order is insignificant, and the two builders genuinely disagree
   about it — STP's add-attribute moves a re-set attribute to the end
   while the piece builder replaces in place. That disagreement is
   recorded in xslt/builder.lisp's ADD-OR-REPLACE-ATTRIBUTE and is a
   SERIALISATION concern, not a navigator one. Asserting order here
   would make this suite fail for a reason it is not about."
  (sort (mapcar (lambda (a)
                  (list (nav:local-name a)
                        (or (nav:namespace-uri a) "")
                        (nav:string-value a)))
                (nav:axis-attribute node))
        #'string< :key (lambda (e) (format nil "~a|~a" (second e) (first e)))))

(defun namespace-set (node)
  (sort (copy-list (nav:in-scope-namespace-bindings node))
        #'string< :key (lambda (b) (or (car b) ""))))

(defparameter *known-divergences*
  '(("entity-ish text"
     . "cxml-stp splits text at every entity reference; the scaffold and
        piece readers give one merged text node. XDM requires that a tree
        contain NO two adjacent text nodes, so OUR readers are conformant
        here and the oracle is a parse tree that kept its own boundaries.
        Measured 2026-08-18 on `<a>&lt;not markup&gt; &amp; more</a>`:
        six text children against one, identical string values.
        `count(//text())` genuinely differs and a query can see it.

        Recorded rather than engineered around. Comparing a merged view
        would have meant three separate adjustments — children, axis
        counts, and the signature of a merged run — to accommodate one
        fixture, and every one of them would have made the suite less
        able to say what it checks. A named divergence with its
        DIRECTION written down is worth more than a comparison bent
        until it passes.

        ▶ When STP goes and the oracle becomes one of ours, this entry
        should disappear. Its removal is the evidence."))
  "Fixtures where the backends legitimately disagree, with which side
   is right. Compared for nothing; reported as divergences.")

(defun compare-nodes (fixture route path a b)
  "Compare A and B — the same logical node reached by two routes —
   through every navigator question a consumer can ask, then recurse."
  ;; A signature mismatch is reported and the walk CONTINUES. Aborting
  ;; the subtree was the first version's behaviour and it hid the whole
  ;; suite behind one disagreement at the root: 26 failures, all of
  ;; them the document node, and not a single child ever compared.
  ;; A harness that stops at the first difference reports the first
  ;; difference, not the differences.
  (let ((sa (node-signature a)) (sb (node-signature b)))
    (unless (equal sa sb)
      (fail fixture route path "signature ~s vs ~s" sa sb)))
  (unless (equal (attribute-set a) (attribute-set b))
    (fail fixture route path "attributes ~s vs ~s" (attribute-set a) (attribute-set b)))
  (unless (equal (namespace-set a) (namespace-set b))
    (fail fixture route path "in-scope namespaces ~s vs ~s"
          (namespace-set a) (namespace-set b)))
  ;; PARENT — presence and identity-by-name, not the object.
  (let ((pa (nav:parent-node a)) (pb (nav:parent-node b)))
    (unless (eq (null pa) (null pb))
      (fail fixture route path "parent presence ~a vs ~a" (and pa t) (and pb t)))
    (when (and pa pb)
      ;; By KIND, and by name only when the parent is an element. A
      ;; document parent has no name to compare — see NODE-SIGNATURE.
      (unless (eq (nav:node-type pa) (nav:node-type pb))
        (fail fixture route path "parent kind ~a vs ~a"
              (nav:node-type pa) (nav:node-type pb)))
      (when (and (eq :element (nav:node-type pa)) (eq :element (nav:node-type pb)))
        (unless (equal (nav:local-name pa) (nav:local-name pb))
          (fail fixture route path "parent ~a vs ~a"
                (nav:local-name pa) (nav:local-name pb))))))
  ;; ROOT — the assertion that would have caught the constructed-node
  ;; defect. A tree's root must be the same KIND by either route.
  (let ((ra (ignore-errors (nav:root a))) (rb (ignore-errors (nav:root b))))
    (when (and ra rb)
      (unless (eq (nav:node-type ra) (nav:node-type rb))
        (fail fixture route path "root kind ~a vs ~a"
              (nav:node-type ra) (nav:node-type rb)))))
  ;; AXES — counts only. The identities differ by construction; the
  ;; COUNT is what a query observes and is what diverged in 2026-08-18.
  (dolist (axis '(("following" . nav:axis-following)
                  ("preceding" . nav:axis-preceding)
                  ("following-sibling" . nav:axis-following-sibling)
                  ("preceding-sibling" . nav:axis-preceding-sibling)
                  ("descendant" . nav:axis-descendant)
                  ("ancestor" . nav:axis-ancestor)))
    (let ((ca (length (ignore-errors (funcall (cdr axis) a))))
          (cb (length (ignore-errors (funcall (cdr axis) b)))))
      (unless (eql ca cb)
        (fail fixture route path "~a:: count ~d vs ~d" (car axis) ca cb))))
  ;; CHILDREN — same count, then pairwise.
  (let ((ka (nav:child-nodes a)) (kb (nav:child-nodes b)))
    (if (/= (length ka) (length kb))
        (fail fixture route path "child count ~d vs ~d" (length ka) (length kb))
        (loop for x in ka for y in kb for i from 0
              do (compare-nodes fixture route (format nil "~a/~d" path i) x y)))))

;;; ===================================================================
;;; Routes
;;; ===================================================================
;;;
;;; Each route is (label . builder-of-a-document-node-from-a-string).
;;; A new representation joins by adding one line.

(defun route-stp (xml)
  ;; From the UTF-8 octets, as a file is read (internal record of 2026-11-14): cxml's parse
  ;; of a Lisp string skips end-of-line handling (XML 1.0 §2.11) and keeps
  ;; a CR LF, which the scaffold — reading a string as its octets — makes
  ;; a LF; the line-end fixtures would fail on the oracle's side.
  (cxml:parse (sb-ext:string-to-octets xml :external-format :utf-8)
              (cxml-stp:make-builder)))

(defun route-scaffold (xml)
  (nav:parse-xml xml))

(defun route-piece-from-scaffold (xml)
  (nav:pd-from-scaffold (nav:parse-xml xml)))

(defparameter *routes*
  '(("scaffold" . route-scaffold)
    ("piece-from-scaffold" . route-piece-from-scaffold))
  "Routes held against the STP oracle. The oracle itself is not a row.")

;;; ===================================================================
;;; Constructed-node invariants
;;; ===================================================================
;;;
;;; Not a comparison — a direct assertion of what XDM requires of a
;;; node a QUERY built, as opposed to one a PARSER built. These are the
;;; two facts the 2026-08-18 piece-constructor port got wrong, and they
;;; are stated here so any future constructed-node representation meets
;;; them before it meets anything else.

(defun check-constructed-invariants ()
  (let ((n 0))
    (flet ((expect (label thunk)
             (incf n)
             (handler-case
                 (multiple-value-bind (ok detail) (funcall thunk)
                   (unless ok (fail "constructed-node invariants" "xquery" label
                                    "~a" detail)))
               (error (e)
                 (fail "constructed-node invariants" "xquery" label
                       "signalled ~a" (type-of e))))))
      (expect "a constructed element is its own root"
              (lambda ()
                (let* ((r (cl-xml-vocabularies/xquery:eval-s-xquery
                           '(:element :name "e" :attrs nil :content nil)))
                       (node (if (listp r) (first r) r))
                       (root (nav:root node)))
                  (values (eq (nav:node-type root) :element)
                          (format nil "root is ~a, expected :ELEMENT — a node the ~
                                       query built has no document above it"
                                  (nav:node-type root))))))
      (expect "a constructed element has no parent"
              (lambda ()
                (let* ((r (cl-xml-vocabularies/xquery:eval-s-xquery
                           '(:element :name "e" :attrs nil :content nil)))
                       (node (if (listp r) (first r) r)))
                  (values (null (nav:parent-node node))
                          (format nil "parent is ~a, expected NIL"
                                  (and (nav:parent-node node)
                                       (nav:local-name (nav:parent-node node))))))))
      (expect "a constructed attribute has no parent"
              (lambda ()
                (let* ((r (cl-xml-vocabularies/xquery:eval-s-xquery
                           '(:attribute :name "a" :value (:literal "v"))))
                       (node (if (listp r) (first r) r)))
                  (values (null (nav:parent-node node))
                          (format nil "parent is ~a, expected NIL — an attribute ~
                                       the query built is not on an element"
                                  (and (nav:parent-node node)
                                       (nav:local-name (nav:parent-node node))))))))
      (expect "a constructed document may hold several element children"
              (lambda ()
                (let* ((r (cl-xml-vocabularies/xquery:eval-s-xquery
                           '(:document :content ((:element :name "a" :attrs nil :content nil)
                                                 (:element :name "b" :attrs nil :content nil)))))
                       (node (if (listp r) (first r) r))
                       (kids (remove :element (nav:child-nodes node)
                                     :key #'nav:node-type :test-not #'eq)))
                  (values (= 2 (length kids))
                          (format nil "~d element children, expected 2" (length kids)))))))
    n))

;;; ===================================================================
;;; Driver
;;; ===================================================================

(defun run ()
  "Returns (values pass fail)."
  (let ((*failures* nil) (checks 0))
    (dolist (fixture *fixtures*)
      (destructuring-bind (label xml) fixture
        (let ((oracle (handler-case (route-stp xml)
                        (error (e)
                          (fail label "oracle" "/" "oracle failed to parse: ~a" e)
                          nil))))
          (when (and oracle (not (assoc label *known-divergences* :test #'equal)))
            (dolist (route *routes*)
              (incf checks)
              (handler-case
                  (let ((actual (funcall (cdr route) xml)))
                    (compare-nodes label (car route) "/" oracle actual))
                (error (e)
                  (fail label (car route) "/" "route signalled ~a: ~a"
                        (type-of e)
                        (let ((s (princ-to-string e))) (subseq s 0 (min 90 (length s))))))))))))
    (incf checks (check-constructed-invariants))
    (when *known-divergences*
      (format t "~&  navigator-conformance: ~d declared divergence~:P not compared~%"
              (length *known-divergences*))
      (dolist (d *known-divergences*)
        (format t "    ~a~%" (car d))))
    (let ((failed (length *failures*)))
      (when *failures*
        (format t "~&  navigator-conformance failures:~%")
        (dolist (f (reverse *failures*))
          (destructuring-bind (fixture route path detail) f
            (format t "    [~a / ~a] ~a: ~a~%" fixture route path detail))))
      (values (max 0 (- checks failed)) failed))))
