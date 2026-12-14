;;;; xlink.lisp — element-type classification, attribute accessors,
;;;; and the six statically-checkable XLink 1.1 constraints. Each
;;;; function below cites its own anchor id from src/xlink/rules.xml
;;;; and specs/xlink-rec11.xml individually.
;;;;
;;;; THE SEVEN CONSTRAINTS, and why one is out of scope. XLink 1.1
;;;; states seven normative constraints in its own boxed markup
;;;; (xlink-11-rules-extraction-2026-09 lifted all seven into
;;;; src/xlink/rules.xml): cn-type-value, cn-show-value,
;;;; cn-actuate-value, cn-locator-atts, cn-arc-duplicates,
;;;; cn-fromto-values, and require-xls-xml. The first six are
;;;; STRUCTURAL — answerable from the document's own markup — and
;;;; each has a CHECK-* function below. require-xls-xml ("any
;;;; linkbase specified as the ending resource of an arc with this
;;;; special value must be an XML document") is about a REMOTE
;;;; resource's content type: checking it means fetching the resource,
;;;; so it has no CHECK-* function — it is reported by LOAD-LINKBASES
;;;; (internal record of 2026-10-30 S4), which fetches only what the host trusts it to.
;;;;
;;;; VIOLATIONS ARE COLLECTED, NOT SIGNALLED — matching this engine's
;;;; other validators (src/xsd/instance-validator.lisp's
;;;; VALIDATE-INSTANCE returns a violations list rather than
;;;; signalling per defect): a conformance checker that throws on the
;;;; first bad xlink:type in a large document is useless for finding
;;;; the second one.

(in-package #:cl-xml-vocabularies/xlink)

;; DEFPARAMETER, not DEFCONSTANT — a string constant redefined on
;; reload trips SBCL's DEFCONSTANT-UNEQL (strings are never EQL across
;; reloads), the same reason +XS-URI+/+XSI-URI+ elsewhere in this
;; codebase use DEFPARAMETER.
(defparameter +xlink-namespace-uri+ "http://www.w3.org/1999/xlink")

(defun xlink-attribute (node local-name)
  "The string-value of NODE's attribute LOCAL-NAME in the XLink
   namespace, or NIL if absent. The one primitive every accessor below
   goes through."
  (dolist (a (dom:attributes node))
    (when (and (equal (dom:namespace-uri a) +xlink-namespace-uri+)
               (string= (dom:local-name a) local-name))
      (return (dom:string-value a)))))

(defun xlink-type (node)
  "NODE's raw xlink:type attribute value, or NIL if absent —
   unvalidated. See XLINK-ELEMENT-TYPE for the classification that
   applies spec:xlink-11#cn-type-value's own defaulting."
  (xlink-attribute node "type"))

(defparameter +xlink-element-types+
  '("simple" "extended" "locator" "arc" "resource" "title" "none"))

(defun xlink-element-type (node)
  "NODE's classified XLink element type: a keyword, one of :SIMPLE
   :EXTENDED :LOCATOR :ARC :RESOURCE :TITLE :NONE — or NIL if NODE
   carries no XLink typing at all — or :INVALID if xlink:type is
   present but names none of the seven (CHECK-TYPE-VALUE is what
   turns :INVALID into a reported violation; this function never
   signals, so a caller classifying every element in a large document
   is not stopped by the first malformed one).

   spec:xlink-11#cn-type-value (implements) \"must be supplied unless
   the element is a simple link and an href attribute in the XLink
   namespace is supplied. In the latter case, the value \\\"simple\\\"
   is implied\"."
  (let ((raw (xlink-type node)))
    (cond
      ((null raw) (if (xlink-attribute node "href") :simple nil))
      ((member raw +xlink-element-types+ :test #'string=)
       (intern (string-upcase raw) :keyword))
      (t :invalid))))

;;; Attribute accessors --------------------------------------------------
;;; Applicability per spec:xlink-11#link-locators / #link-semantics /
;;; #link-behaviors / #traversal-atts — documented per accessor, not
;;; enforced: the REC only constrains VALUES, never which type NAMES
;;; an attribute (#link-semantics's own "may be used on ...-type
;;; elements" is permissive, not exclusive), so nothing here refuses
;;; to answer for the "wrong" type.

(defun xlink-href (node)
  "spec:xlink-11#link-locators — locator and simple types."
  (xlink-attribute node "href"))

(defun xlink-role (node)
  "spec:xlink-11#link-semantics — extended, simple, locator, and
   resource types."
  (xlink-attribute node "role"))

(defun xlink-arcrole (node)
  "spec:xlink-11#link-semantics — arc and simple types."
  (xlink-attribute node "arcrole"))

(defun xlink-title-attribute (node)
  "spec:xlink-11#link-semantics — any XLink type. Distinct from the
   title-TYPE CHILD ELEMENT (spec:xlink-11#title-element), which
   supplies a title as content rather than an attribute value; the
   spec gives the two no XLink-specified relationship to each other."
  (xlink-attribute node "title"))

(defun xlink-show (node)
  "spec:xlink-11#link-behaviors / #cn-show-value — arc and simple
   types. NIL means absent, not defaulted: spec:xlink-11#defaulting
   is about DTD/schema-level attribute-value defaults an author may
   supply, not a processing-level default for this function to
   synthesise — an absent show/actuate leaves traversal behavior
   entirely unconstrained by the specification (cn-show-value's own
   \"if a value is supplied\" phrasing)."
  (xlink-attribute node "show"))

(defun xlink-actuate (node)
  "spec:xlink-11#link-behaviors / #cn-actuate-value — arc and simple
   types. See XLINK-SHOW's docstring on why absence is not defaulted."
  (xlink-attribute node "actuate"))

(defun xlink-label (node)
  "spec:xlink-11#traversal-atts — locator and resource types."
  (xlink-attribute node "label"))

(defun xlink-from (node)
  "spec:xlink-11#traversal-atts — arc type only."
  (xlink-attribute node "from"))

(defun xlink-to (node)
  "spec:xlink-11#traversal-atts — arc type only."
  (xlink-attribute node "to"))

;;; XLink 1.1 §5.4 — href, absolute ---------------------------------------

(define-condition xlink-href-warning (warning)
  ((node :initarg :node :reader xlink-href-warning-node)
   (href :initarg :href :reader xlink-href-warning-href)
   (problem :initarg :problem :reader xlink-href-warning-problem))
  (:report (lambda (c s)
             (format s "xlink:href ~S has no absolute version: ~A"
                     (xlink-href-warning-href c) (xlink-href-warning-problem c))))
  (:documentation "Signalled (WARN, so a host may muffle it or escalate it
   with HANDLER-BIND) when XLINK-HREF-ABSOLUTE cannot compute an href's
   absolute version: the engine's URI check refused the reference, or no
   base URI is available for a relative one. A warning and not a
   violation: §5.4 imposes no syntax testing on applications, but one
   whose library does detect a violation is not to pass it silently.
   spec:xlink-11#link-locators (implements) “should not recover silently”"))

(defun xlink-href-absolute (node)
  "NODE's xlink:href as an absolute IRI, or NIL when it has none.
   Returns (values IRI NIL), or (values NIL PROBLEM) after signalling an
   XLINK-HREF-WARNING.

   §5.4 says the value is a LEIRI, and that a relative reference — given,
   or left after escaping — has \"its absolute version must be computed by
   the method of [XML Base] before use\". Every step is the engine's,
   none is written here:
   1. the LEIRI is escaped to an IRI reference by FN::%LEIRI-CHECK-FORM —
      space and <>\"{}|\\^` percent-encoded, non-ASCII KEPT (an IRI, not
      a URI; fn:iri-to-uri is the step to a URI);
   2. the base is fn:base-uri of NODE — XDM's walk, which is XML Base's:
      xml:base on NODE and its ancestors, nearest first, each relative one
      resolved against the next, then the document's base URI and an
      external entity's (FN::%EFFECTIVE-BASE-URI);
   3. the reference is resolved by fn:resolve-uri — RFC 3986 §5.2,
      \"treating the characters additionally allowed in LEIRIs in the same
      way that unreserved characters are\" since step 1 has escaped them.
   An absolute href comes back unchanged and needs no base.

   NOT SILENT: fn:resolve-uri's two refusals of a reference — err:FORG0002
   (no URI reference: two #, a % not followed by two hex digits) and
   err:FONS0005 (relative, and no base anywhere) — become an
   XLINK-HREF-WARNING and the value NIL. Anything else it raises
   propagates: only those two are an answer about this href.

   KNOWN GAPS of the reused steps (internal record of 2026-10-30 H2): %LEIRI-CHECK-FORM does
   not escape the C0/C1 controls the LEIRI Note also excludes from IRIs,
   so a tab (written &#9;) is refused with a warning rather than escaped
   to %09; and the engine's URI check accepts a malformed IP literal
   (http://[::1/x). Neither occurs in the REC.
   spec:xlink-11#link-locators (implements) “its absolute version must be computed by the method of [XML Base] before use”"
  (let ((href (xlink-href node)))
    (when href
      (let ((iri (cl-xml-vocabularies/fn::%leiri-check-form href))
            (base (let ((b (fn-ns:|base-uri| node)))
                    (and b (cl-xml-vocabularies/types:unwrap b)))))
        (block resolved
          (handler-bind
              ((simple-error
                 (lambda (c)
                   (let ((problem (princ-to-string c)))
                     (when (or (eql 0 (search "err:FORG0002" problem))
                               (eql 0 (search "err:FONS0005" problem)))
                       (warn 'xlink-href-warning :node node :href href :problem problem)
                       (return-from resolved (values nil problem)))))))
            (values (cl-xml-vocabularies/types:unwrap
                     (fn-ns:|resolve-uri| iri base))
                    nil)))))))

;;; XLink 1.1 §4.2 element type relationships ---------------------------------------

(defparameter +xlink-significant-child-types+
  '((:simple)
    (:extended :locator :arc :resource :title)
    (:locator :title)
    (:arc :title)
    (:resource)
    (:title))
  "spec:xlink-11#elementtyperel's own summary table, copied verbatim
   by structure: the significant child types for each parent type.
   \"(Other combinations are not conformant.)\" is the REC's own
   parenthetical, not this file's addition.")

(defun xlink-significant-child-types (type)
  "The list of XLink child types TYPE (a keyword) treats as
   significant, per spec:xlink-11#elementtyperel — NIL for a type
   with none (simple, resource, title)."
  (cdr (assoc type +xlink-significant-child-types+)))

;;; The six statically-checkable constraints -------------------------------

(defstruct xlink-violation
  "CONSTRAINT is an id in src/xlink/rules.xml (e.g. \"cn-type-value\"),
   so a violation and its extracted rule text are one lookup apart."
  constraint node message)

(defun %violation (constraint node format &rest args)
  (make-xlink-violation :constraint constraint :node node
                         :message (apply #'format nil format args)))

(defun check-type-value (node)
  "spec:xlink-11#cn-type-value."
  (let ((raw (xlink-type node)))
    (when (and raw (not (member raw +xlink-element-types+ :test #'string=)))
      (%violation "cn-type-value" node
                  "xlink:type ~S is none of simple, extended, locator, arc, resource, title, or none"
                  raw))))

(defun check-show-value (node)
  "spec:xlink-11#cn-show-value."
  (let ((v (xlink-show node)))
    (when (and v (not (member v '("new" "replace" "embed" "other" "none") :test #'string=)))
      (%violation "cn-show-value" node
                  "xlink:show ~S is none of new, replace, embed, other, none" v))))

(defun check-actuate-value (node)
  "spec:xlink-11#cn-actuate-value."
  (let ((v (xlink-actuate node)))
    (when (and v (not (member v '("onLoad" "onRequest" "other" "none") :test #'string=)))
      (%violation "cn-actuate-value" node
                  "xlink:actuate ~S is none of onLoad, onRequest, other, none" v))))

(defun check-locator-atts (locator-node)
  "spec:xlink-11#cn-locator-atts, for one element already classified
   :LOCATOR."
  (let ((href (xlink-href locator-node)))
    (unless (and href (plusp (length href)))
      (%violation "cn-locator-atts" locator-node
                  "locator-type element has no value supplied for its href attribute"))))

(defun %type-children (node type)
  (remove-if-not (lambda (c) (and (eq (dom:node-type c) :element)
                                  (eq (xlink-element-type c) type)))
                 (dom:child-nodes node)))

(defun check-arc-duplicates (extended-node)
  "spec:xlink-11#cn-arc-duplicates, over one element already
   classified :EXTENDED — each (from . to) pair among its direct
   arc-type children must be unique."
  (let (seen violations)
    (dolist (arc (%type-children extended-node :arc))
      (let ((pair (cons (xlink-from arc) (xlink-to arc))))
        (if (member pair seen :test #'equal)
            (push (%violation "cn-arc-duplicates" arc
                              "from=~S to=~S repeats another arc-type element in the same extended link"
                              (car pair) (cdr pair))
                  violations)
            (push pair seen))))
    (nreverse violations)))

(defun check-fromto-values (extended-node)
  "spec:xlink-11#cn-fromto-values, over one element already
   classified :EXTENDED — each arc child's from/to, when supplied,
   must be an NCName matching some label on a direct locator- or
   resource-type sibling."
  (let* ((labelled (append (%type-children extended-node :locator)
                           (%type-children extended-node :resource)))
         (labels (remove nil (mapcar #'xlink-label labelled)))
         violations)
    ;; the constraint's FIRST sentence — `The value of a label, from,
    ;; or to attribute must be an NCName' — covers label too; until
    ;; 2026-09-05 only from/to were checked (the conformance suite's
    ;; label cell found it)
    (dolist (child labelled)
      (let ((label (xlink-label child)))
        (when (and label (not (xn:ncname-p label)))
          (push (%violation "cn-fromto-values" child "label=~S is not an NCName" label)
                violations))))
    (dolist (arc (%type-children extended-node :arc))
      (dolist (attr (list (cons "from" (xlink-from arc))
                          (cons "to" (xlink-to arc))))
        (let ((value (cdr attr)))
          (when value
            (cond
              ((not (xn:ncname-p value))
               (push (%violation "cn-fromto-values" arc
                                 "~A=~S is not an NCName" (car attr) value)
                     violations))
              ((not (member value labels :test #'equal))
               (push (%violation "cn-fromto-values" arc
                                 "~A=~S names no label on a sibling locator- or resource-type element"
                                 (car attr) value)
                     violations)))))))
    (nreverse violations)))

(defparameter +xlink-attribute-names+
  '("type" "href" "role" "arcrole" "title" "show" "actuate" "label" "from" "to")
  "The ten attribute names XLink 1.1 defines in its namespace — §3.2's
   closed list. spec:xlink-11#markup-reqs (implements) “It does not have any attributes in the XLink namespace other than type, href, role, arcrole, title, show, actuate, label, from, and to”")

(defun check-xlink-attributes (node)
  "XLink 1.1 §3.2 Markup Conformance, second clause: an element conforms only if
   every attribute it carries in the XLink namespace is one of the ten
   XLink defines. Not one of the seven boxed constraints — a
   conformance clause stated in the conformance section itself — so
   its id is the section's anchor. One violation per offending
   attribute.
   spec:xlink-11#markup-reqs (implements) “It does not have any attributes in the XLink namespace other than type, href, role, arcrole, title, show, actuate, label, from, and to”"
  (let (violations)
    (dolist (a (dom:attributes node))
      (when (and (equal (dom:namespace-uri a) +xlink-namespace-uri+)
                 (not (member (dom:local-name a) +xlink-attribute-names+ :test #'string=)))
        (push (%violation "markup-reqs" node
                          "xlink:~A is not an attribute XLink defines (type, href, role, arcrole, title, show, actuate, label, from, to)"
                          (dom:local-name a))
              violations)))
    (nreverse violations)))

(defun check-semantic-identifiers (node)
  "XLink 1.1 §5.5 Semantic Attributes: the value of role or arcrole is a
   LEIRI naming a property, and the identifier may not be relative — a
   value with no scheme (a relative path, a fragment-only reference, the
   empty string) is a violation, one per offending attribute. Not one of
   the seven boxed constraints, so its id is the section's anchor, as
   markup-reqs and elementtyperel are. Checked wherever the attribute is
   written, as CHECK-SHOW-VALUE is: the REC constrains the VALUE, and its
   \"may be used on\" lists are permissive. Absoluteness is the engine's
   own reading of RFC 3986's scheme production (FN::PARSE-URI-SCHEME, the
   test fn:resolve-uri's archive and base doors use), not a second one.
   spec:xlink-11#link-semantics (implements) “The identifier must not be relative”"
  (loop for name in '("role" "arcrole")
        for value = (xlink-attribute node name)
        when (and value (null (cl-xml-vocabularies/fn::parse-uri-scheme value)))
          collect (%violation "link-semantics" node
                              "xlink:~A ~S is a relative identifier; a role or arcrole must not be relative"
                              name value)))

(defun check-placement (node)
  "XLink 1.1 §4.2 XLink Element Type Relationships: a locator-, arc-, resource-
   or title-type element is significant only as a child of the types
   the table names — extended for the first three, extended/locator/
   arc for title — and `Other combinations are not conformant.' A
   simple-type element takes no significant children at all, and an
   extended link inside an extended link is such a combination too.
   Read against the PARENT's XLink type, so a locator directly under
   a host element that is not an XLink element is reported — the
   REC's studentlink/courseload examples all put them under an
   extended-type element.
   spec:xlink-11#elementtyperel (implements) “Other combinations are not conformant”"
  (let* ((type (xlink-element-type node))
         (parent (dom:parent-node node))
         (parent-type (and parent (eq (dom:node-type parent) :element)
                           (xlink-element-type parent))))
    (when (and (member type '(:locator :arc :resource :title :extended))
               (not (case type
                      ((:locator :arc :resource) (eq parent-type :extended))
                      (:title (member parent-type '(:extended :locator :arc)))
                      (:extended (not (member parent-type '(:simple :extended :locator :arc :resource :title)))))))
      (%violation "elementtyperel" node
                  "a ~(~A~)-type element is not a significant child of ~A"
                  type (if parent-type (format nil "a ~(~A~)-type element" parent-type) "a non-XLink element")))))

(defun xlink-violations (node)
  "Every statically-checkable constraint violation NODE itself is
   responsible for: its own type/show/actuate checks always, plus —
   when NODE classifies :LOCATOR or :EXTENDED — the constraints that
   only make sense read against a locator's own attributes or an
   extended link's family of children. Does not descend into
   children; XLINK-VIOLATIONS-IN-TREE is the whole-document walk."
  (let (violations)
    (flet ((add1 (v) (when v (push v violations)))
           (addn (vs) (setf violations (append (reverse vs) violations))))
      (add1 (check-type-value node))
      (add1 (check-show-value node))
      (add1 (check-actuate-value node))
      (addn (check-xlink-attributes node))
      (addn (check-semantic-identifiers node))
      (add1 (check-placement node))
      (case (xlink-element-type node)
        (:locator (add1 (check-locator-atts node)))
        (:extended (addn (check-arc-duplicates node))
                   (addn (check-fromto-values node)))))
    (nreverse violations)))

(defun xlink-violations-in-tree (root)
  "XLINK-VIOLATIONS at ROOT and every descendant element — the
   traversal a conformance suite needs. XLINK-VIOLATIONS itself stays
   scoped to one element plus its own extended-link machinery, the
   unit a caller already walking a tree its own way would want
   instead."
  (let (violations)
    (labels ((walk (n)
               (when (eq (dom:node-type n) :element)
                 (setf violations (nconc violations (xlink-violations n))))
               (dolist (c (dom:child-nodes n)) (walk c))))
      (walk root))
    violations))

;;; XLink 1.1 §5.1.3 — the traversal model ---------------------------------
;;;
;;; What a link's arcs DEFINE, as data: every (starting resource, ending
;;; resource) pair, the arc that defines it, and the arc's semantic and
;;; behavior attributes, with XLink 1.1 §2.3's outbound / inbound /
;;; third-party classification. Read-only like everything above: it
;;; presents nothing and fetches nothing.
(defstruct xlink-traversal
  "One traversal an XLink link defines. START and END are the
   participating elements: a resource-type element (a LOCAL resource,
   XLink 1.1 §2.3, specified by value), a locator-type element standing for the
   REMOTE resource its href addresses, or — for a simple link — the
   simple-type element itself, local as the start and remote (its href)
   as the end. START-LOCALITY / END-LOCALITY are :LOCAL or :REMOTE. ARC is
   the arc-type element that defines the pair, the simple-type element
   for a simple link's one hardwired arc, or NIL for the implicit arc of
   an extended link with no arc-type element. DIRECTION is XLink 1.1 §2.3's
   :OUTBOUND, :INBOUND or :THIRD-PARTY, or :UNCLASSIFIED for local to
   local, which none of its three definitions covers. ARCROLE, TITLE,
   SHOW and ACTUATE are the arc's own values as written (NIL when
   absent)."
  start end arc start-locality end-locality direction arcrole title show actuate)

(defun %direction (start-locality end-locality)
  "XLink 1.1 §2.3's three arc kinds, from where each end of the arc lives. Local to
   local is none of them — the REC defines no fourth — so :UNCLASSIFIED.
   spec:xlink-11#reltophysloc (implements) “An arc that has a local starting resource and a remote ending resource goes outbound”
   spec:xlink-11#reltophysloc (implements) “If an arc's ending resource is local but its starting resource is remote, then the arc goes inbound”
   spec:xlink-11#reltophysloc (implements) “If neither the starting resource nor the ending resource is local, then the arc is a third-party arc”"
  (cond ((and (eq start-locality :local) (eq end-locality :remote)) :outbound)
        ((and (eq start-locality :remote) (eq end-locality :local)) :inbound)
        ((and (eq start-locality :remote) (eq end-locality :remote)) :third-party)
        (t :unclassified)))

(defun %participant-traversal (start end arc)
  "The traversal from participant START to participant END that ARC (an
   arc-type element, or NIL for the implicit arc) defines. A
   resource-type participant is local (its parent is the linking
   element), a locator-type one remote (it addresses its resource by an
   IRI reference):
   spec:xlink-11#reltophysloc (implements) “A local resource is an XML element that participates in a link by virtue of having as its parent, or being itself, a linking element”"
  (flet ((locality (participant)
           (if (eq (xlink-element-type participant) :resource) :local :remote)))
    (let ((from (locality start)) (to (locality end)))
      (make-xlink-traversal :start start :end end :arc arc
                            :start-locality from :end-locality to
                            :direction (%direction from to)
                            :arcrole (and arc (xlink-arcrole arc))
                            :title (and arc (xlink-title-attribute arc))
                            :show (and arc (xlink-show arc))
                            :actuate (and arc (xlink-actuate arc))))))

(defun %nonconformant-nodes (extended-node)
  "Every element of EXTENDED-NODE's link — the extended-type element and
   its direct children — to which a constraint violation is attributed.
   XLink 1.1 §3.3.1: a fully conformant application \"applies XLink
   semantics only to those elements which satisfy the markup conformance
   criteria\", so these take no part in a traversal.
   spec:xlink-11#app-reqs-full (implements) “It applies XLink semantics only to those elements which satisfy the markup conformance criteria”"
  (let ((nodes '()))
    (dolist (n (cons extended-node (dom:child-nodes extended-node)) nodes)
      (when (eq (dom:node-type n) :element)
        (dolist (v (xlink-violations n))
          (pushnew (xlink-violation-node v) nodes))))))

(defun extended-link-arcs (extended-node &key (conformant-only t))
  "Every traversal EXTENDED-NODE (an extended-type element) defines, as
   XLINK-TRAVERSAL structures: per arc-type child in document order, each
   participant (a direct locator- or resource-type child) whose label is
   in the arc's from, crossed with each whose label is in its to, in
   document order. A label shared by several participants names each of
   them — \"the set of locators with the same label are to be understood
   as individual locators\".

   OMITTED from / to, read as the sentence says: the locator-type labels
   only, not every label (internal record of 2026-10-30 H3 — no REC example tells the two
   readings apart; the suite's traversal-017 does).
   spec:xlink-11#xlink-arcs (implements) “If no value is supplied for a from or to attribute, the missing value is interpreted as standing for all the labels supplied on locator-type elements in that extended-type element”

   NO arc-type child at all: one implicit arc (ARC NIL) from every
   labelled participant to every labelled participant, itself included.
   spec:xlink-11#xlink-arcs (implements) “If no arc-type elements are provided in an extended link, then by extension the missing from and to values are interpreted as standing for all the labels in that link”

   A pair no arc names gets no traversal: \"XLink defines no traversal
   for these pairs\". With CONFORMANT-ONLY (the default) an element a
   violation is attributed to takes no part (XLink 1.1 §3.3.1, %NONCONFORMANT-NODES):
   a non-conformant extended link defines nothing, and a non-conformant
   arc defines nothing — while still being an arc-type element, so it
   does not make the link one with no arcs."
  (let ((excluded (and conformant-only (%nonconformant-nodes extended-node))))
    (unless (member extended-node excluded)
      (let* ((participants (remove-if-not (lambda (c)
                                            (and (eq (dom:node-type c) :element)
                                                 (member (xlink-element-type c) '(:locator :resource))
                                                 (not (member c excluded))))
                                          (dom:child-nodes extended-node)))
             (arcs (%type-children extended-node :arc))
             (all-labels (remove nil (mapcar #'xlink-label participants)))
             (locator-labels (remove nil (mapcar (lambda (p) (and (eq (xlink-element-type p) :locator)
                                                                  (xlink-label p)))
                                                 participants))))
        (labels ((labelled (labels)
                   (remove-if-not (lambda (p) (member (xlink-label p) labels :test #'equal))
                                  participants))
                 (pairs (arc from-labels to-labels)
                   (loop for start in (labelled from-labels)
                         nconc (loop for end in (labelled to-labels)
                                     collect (%participant-traversal start end arc))))
                 (named (value) (if value (list value) locator-labels)))
          (if arcs
              (loop for arc in arcs
                    unless (member arc excluded)
                      nconc (pairs arc (named (xlink-from arc)) (named (xlink-to arc))))
              (pairs nil all-labels all-labels)))))))

(defun simple-link-arcs (simple-node &key (conformant-only t))
  "The one traversal a simple-type element defines, as a list: from the
   element itself (its local resource) to the remote resource its href
   addresses, outbound — or NIL when it has no href, \"the link is simply
   untraversable\", or (CONFORMANT-ONLY, the default) when a violation is
   attributed to it. Its arcrole, show and actuate are the arc's; its
   title is not, since the simple link takes title \"from the
   locator-type element\" and cannot title the hardwired arc.
   spec:xlink-11#simple-links (implements) “A simple link is a link that associates exactly two resources, one local and one remote, with an arc going from the former to the latter”"
  (when (and (xlink-href simple-node)
             (not (and conformant-only (xlink-violations simple-node))))
    (list (make-xlink-traversal :start simple-node :end simple-node :arc simple-node
                                :start-locality :local :end-locality :remote
                                :direction (%direction :local :remote)
                                :arcrole (xlink-arcrole simple-node)
                                :show (xlink-show simple-node)
                                :actuate (xlink-actuate simple-node)))))

(defun link-traversals (node &key (conformant-only t))
  "The traversals NODE defines when it is a linking element — an
   extended-type one (EXTENDED-LINK-ARCS) or a simple-type one
   (SIMPLE-LINK-ARCS) — else NIL: the other four types only describe a
   link, they do not assert one.
   spec:xlink-11#linksandresources (implements) “There are six XLink elements; only two of them are considered linking elements”"
  (case (xlink-element-type node)
    (:extended (extended-link-arcs node :conformant-only conformant-only))
    (:simple (simple-link-arcs node :conformant-only conformant-only))))

;;; XLink 1.1 §5.1.5 — linkbases -------------------------------------------
;;;
;;; A linkbase arc's traversal LOADS its ending resource, to extract the
;;; extended links in it, rather than presenting it. This is the one
;;; place this system fetches anything, and it fetches nothing unless the
;;; host says so (*LINKBASE-TRUST*, NIL by default).
(defparameter +linkbase-arcrole+ "http://www.w3.org/1999/xlink/properties/linkbase"
  "The special arcrole that makes an arc a linkbase arc — explicit in an
   extended link, or implicit in a simple link.
   spec:xlink-11#xlg (implements) “has the following value for its arcrole attribute”")

(defun linkbase-traversal-p (traversal)
  "Is TRAVERSAL defined by a linkbase arc — its arcrole the linkbase
   value?"
  (equal (xlink-traversal-arcrole traversal) +linkbase-arcrole+))

(defun traversal-effective-show (traversal)
  "The show behavior an application is to apply to TRAVERSAL: its arc's
   own value, except on a linkbase arc, where any value is ignored and
   the arc is treated as show=\"none\" — traversal there loads, it does
   not present.
   spec:xlink-11#xlg (implements) “Any show attribute value on a linkbase arc must be ignored”
   spec:xlink-11#link-behaviors (implements) “Applications encountering arc-type elements in linkbase lists must treat the behavior attributes as if they were specified as”"
  (if (linkbase-traversal-p traversal) "none" (xlink-traversal-show traversal)))

(defun traversal-effective-actuate (traversal)
  "The actuate behavior an application is to apply to TRAVERSAL: its
   arc's own value, except on a linkbase arc, which XLink 1.1 §5.6 says
   to treat as actuate=\"onLoad\" \"even if other values were specified\".
   THE REC DISAGREES WITH ITSELF HERE (internal record of 2026-10-30): XLink 1.1 §5.1.5 says \"The
   timing of linkbase arc traversal depends on the value of the actuate
   attribute on the arc\" and shows an onRequest linkbase arc. This
   follows XLink 1.1 §5.6, which is the stronger word (must) and the one David's
   brief names; the declared value stays readable as
   XLINK-TRAVERSAL-ACTUATE for a host that reads XLink 1.1 §5.1.5
   instead.
   spec:xlink-11#link-behaviors (implements) “must treat the behavior attributes as if they were specified as”
   spec:xlink-11#xlg (cites) “The timing of linkbase arc traversal depends on the value of the actuate attribute on the arc”"
  (if (linkbase-traversal-p traversal) "onLoad" (xlink-traversal-actuate traversal)))

(defvar *linkbase-trust* nil
  "Whether LOAD-LINKBASES may retrieve a linkbase, in the shape of the
   engine's EXPath File policy (DOM:*TRUST-EXPATH-FILE*): NIL — the
   DEFAULT — refuses every retrieval, nothing is fetched; T trusts every
   URI the loader can reach (with the http system loaded, the network);
   a DIRECTORY trusts file: URIs within it, the sandbox root, and refuses
   every other URI, so a sandboxed host never touches the network. A
   loaded linkbase's own external entities are fetched only under T
   (DOM:*TRUST-EXTERNAL*, bound by FN::%WITH-EXTERNAL-TRUST: an inner
   scope may make trust stricter, never looser).")

(defvar *linkbase-loader* nil
  "The host's hook for supplying linkbases, or NIL for the engine's shared
   resolver (FN:RETRIEVE-RESOURCE: a harness's URI overrides first, then
   the scheme handlers). A function of one absolute IRI, without its
   fragment, returning (values CONTENT MEDIA-TYPE): CONTENT a parsed
   document node, a string or an octet vector of XML text, or NIL when
   the resource is unavailable; MEDIA-TYPE when the host knows one. Called
   only for a URI *LINKBASE-TRUST* admits.")

(defvar *suspend-linkbase-traversal* nil
  "True: LOAD-LINKBASES traverses no linkbase arc, recording each as
   :SUSPENDED — the user's option the REC requires an application to
   offer.
   spec:xlink-11#xlg (implements) “XLink applications must suspend traversal of linkbase arcs at user option”")

(defstruct linkbase-load
  "One linkbase arc's traversal, as LOAD-LINKBASES met it. TRAVERSAL is
   the arc's (its START is the starting resource the REC asks an
   application to keep track of); URI the ending resource's absolute IRI
   (NIL when it has none); DEPTH 1 for an arc in the document given, n+1
   for one in a linkbase loaded at depth n; STATUS one of
   :LOADED        retrieved, XML, its extended links in LINKS
   :DUPLICATE     a resource already retrieved — not retrieved again
   :REFUSED       *LINKBASE-TRUST* does not admit the URI (or, under a
                  loaded linkbase, an external entity it needs)
   :SUSPENDED     *SUSPEND-LINKBASE-TRAVERSAL*
   :DEPTH-LIMIT   beyond MAX-DEPTH
   :UNAVAILABLE   nothing could retrieve it (no violation: unknown)
   :NOT-XML       retrieved, and not an XML document — require-xls-xml
   :UNRESOLVABLE  the href has no absolute version (XLINK-HREF-WARNING)
   :LOCAL         the ending resource is a local resource-type element
   :PORTION-UNSUPPORTED  the IRI has a fragment: the REC makes only the
                  links COMPLETELY CONTAINED in the portion available,
                  and this system does not extract portions (internal record of 2026-10-30)."
  traversal uri depth status document links)

(defun %linkbase-trusted-p (iri trust)
  "Does TRUST (*LINKBASE-TRUST*'s shape) admit retrieving IRI (absolute,
   no fragment)? A directory admits a file: IRI whose file lies within it
   by the engine's ONE reading of a NIL / T / directory cell,
   DOM:TRUST-ADMITS-PATH-P: the whole path canonical, `..' and links
   resolved along its longest existing prefix, so a link inside the root
   leading out is refused and a missing file inside it is admitted (to be
   reported :UNAVAILABLE) — and nothing that is not a file: IRI. Until
   decision of 2026-11-10 (internal record of 2026-11-09) only the file's DIRECTORY was resolved, which
   admitted a file link leading out of the root."
  (cond ((null trust) nil)
        ((eq trust t) t)
        (t (and (equal (cl-xml-vocabularies/fn::parse-uri-scheme iri) "file")
                (dom:trust-admits-path-p trust (cl-xml-vocabularies/fn::parse-file-uri iri))
                t))))

(defun %parse-linkbase (content iri trust)
  "CONTENT (a string or octets) parsed as XML, its base URI IRI so the
   linkbase's own hrefs resolve against where it came from; :UNTRUSTED
   when the parse needed an external entity TRUST does not extend to; NIL
   when CONTENT is not well-formed XML. The parse runs under the engine's
   trust-external door, FN::%WITH-EXTERNAL-TRUST. Its one handler is
   around the parse of a retrieved text — a malformed document is the
   answer NIL, which the caller reports as require-xls-xml — and does not
   wrap any evaluation; a refused entity is a SERIOUS-CONDITION, not an
   ERROR, and reaches the trust door as itself."
  (let ((doc (cl-xml-vocabularies/fn::%with-external-trust
              (list :trust-external (eq trust t)) "xlink linkbase"
              (lambda ()
                (handler-case (dom:parse-xml (if (stringp content)
                                                 (coerce content '(simple-array character (*)))
                                                 content))
                  (error () nil)))
              :refused :untrusted)))
    (when (dom:node-p doc)
      (setf (dom:base-uri doc) iri))
    doc))

(defun %fetch-linkbase (iri trust loader)
  "(values DOCUMENT STATUS) for the linkbase at IRI (absolute, no
   fragment): retrieved by LOADER, or by the engine's shared resolver,
   then parsed. STATUS :LOADED, :UNAVAILABLE, :REFUSED (an entity the
   trust does not extend to) or :NOT-XML — a media type the host or
   transport reports that is not an XML one, or text that does not parse.
   The constraint's id, require-xls-xml, anchors only its heading in the
   tracked REC, so the sentence is cited through its section:
   spec:xlink-11#xlg (implements) “Any linkbase specified as the ending resource of an arc with this special value must be an XML document”"
  (multiple-value-bind (content media-type)
      (if loader
          (funcall loader iri)
          (let ((r (cl-xml-vocabularies/fn:retrieve-resource iri)))
            (and r (values (cl-xml-vocabularies/fn:resource-octets r)
                           (cl-xml-vocabularies/fn:resource-media-type r)))))
    (cond ((null content) (values nil :unavailable))
          ((and media-type (not (cl-xml-vocabularies/fn::%xml-media-type-p media-type)))
           (values nil :not-xml))
          ((dom:node-p content) (values content :loaded))
          (t (let ((doc (%parse-linkbase content iri trust)))
               (case doc
                 ((nil) (values nil :not-xml))
                 (:untrusted (values nil :refused))
                 (t (values doc :loaded))))))))

(defun %elements-in (root)
  "ROOT (a document or element) and every element below it, in document
   order, as a list."
  (let ((elements '()))
    (labels ((walk (n)
               (when (eq (dom:node-type n) :element) (push n elements))
               (dolist (c (dom:child-nodes n)) (walk c))))
      (walk root))
    (nreverse elements)))

(defun %load-one (traversal depth seen trust loader suspend max-depth)
  "The LINKBASE-LOAD for one linkbase TRAVERSAL met at DEPTH: its status
   decided in the order a refusal must come — suspended or not traversable
   before anything is resolved, a duplicate or an over-deep chain before
   trust is asked, and nothing fetched unless trust admits it. SEEN holds
   every resource already retrieved, keyed by its IRI without fragment.
   spec:xlink-11#xlg (implements) “should not retrieve duplicate resources or links in the case where a cyclic dependency exists”"
  (let* ((remote (eq (xlink-traversal-end-locality traversal) :remote))
         (iri (and remote (not suspend) (xlink-href-absolute (xlink-traversal-end traversal))))
         (resource (and iri (subseq iri 0 (position #\# iri))))
         (load (make-linkbase-load :traversal traversal :uri iri :depth depth)))
    (setf (linkbase-load-status load)
          (cond (suspend :suspended)
                ((not remote) :local)
                ((null iri) :unresolvable)
                ((gethash resource seen) :duplicate)
                ((and max-depth (> depth max-depth)) :depth-limit)
                ((not (%linkbase-trusted-p resource trust)) :refused)
                ((position #\# iri) :portion-unsupported)
                (t (setf (gethash resource seen) t)
                   (multiple-value-bind (doc status) (%fetch-linkbase resource trust loader)
                     (setf (linkbase-load-document load) doc
                           (linkbase-load-links load)
                           (and doc (remove-if-not (lambda (e) (eq (xlink-element-type e) :extended))
                                                   (%elements-in doc))))
                     status))))
    load))

(defun load-linkbases (root &key (trust *linkbase-trust*) (loader *linkbase-loader*)
                                 (suspend *suspend-linkbase-traversal*) max-depth)
  "Traverse every linkbase arc in ROOT (a document or element) — an
   extended link's arc or a simple link's, LINK-TRAVERSALS with the
   linkbase arcrole — loading each ending resource to extract the
   extended links in it, then the linkbase arcs of each linkbase loaded,
   breadth first: \"Linkbases may be chained by virtue of serving as the
   starting resource of yet another linkbase arc\". MAX-DEPTH, when
   given, limits the chain (\"may choose to limit the number of steps\").
   A resource is retrieved at most once, so a cycle ends.

   Returns (values LOADS VIOLATIONS): a LINKBASE-LOAD per linkbase
   traversal met, in order, and a require-xls-xml XLINK-VIOLATION on the
   arc (or simple link) of each one whose resource is not XML. TRUST,
   LOADER and SUSPEND default to *LINKBASE-TRUST* (NIL: nothing is
   fetched), *LINKBASE-LOADER* and *SUSPEND-LINKBASE-TRAVERSAL*.
   spec:xlink-11#xlg (implements) “traversal entails loading the ending resource (the linkbase) to extract its links for later use”"
  (let ((seen (make-hash-table :test 'equal))
        (queue (list (cons root 1)))
        (loads '())
        (violations '()))
    (loop while queue
          do (destructuring-bind (tree . depth) (pop queue)
               (dolist (traversal (mapcan (lambda (e) (remove-if-not #'linkbase-traversal-p (link-traversals e)))
                                          (%elements-in tree)))
                 (let ((load (%load-one traversal depth seen trust loader suspend max-depth)))
                   (push load loads)
                   (when (eq (linkbase-load-status load) :not-xml)
                     (push (%violation "require-xls-xml" (xlink-traversal-arc traversal)
                                       "the linkbase ~A is not an XML document" (linkbase-load-uri load))
                           violations))
                   (when (linkbase-load-document load)
                     (setf queue (append queue (list (cons (linkbase-load-document load) (1+ depth))))))))))
    (values (nreverse loads) (nreverse violations))))
