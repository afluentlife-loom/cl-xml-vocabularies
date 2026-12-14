;;;; sxml-navigator.lisp — Navigator protocol backend for s-xml-form.
;;;;
;;;; s-xml-form is the symbol-keyed Lisp-list representation of an XML
;;;; tree per cl-xml-xmlns conventions:
;;;;
;;;;   (NAME-SYMBOL ATTRS-ALIST . CHILDREN)
;;;;
;;;; where NAME-SYMBOL identifies the element via its symbol package
;;;; (= namespace), ATTRS-ALIST is `((NAME-SYM . VALUE-STRING) ...)`
;;;; or NIL, and CHILDREN are nested s-xml-forms or strings (for
;;;; text nodes).
;;;;
;;;; This backend lets walker code use nav:* generics uniformly
;;;; across input shapes — cxml-stp DOM (stp-navigator.lisp), rune-
;;;; dom DOM (cxml-navigator.lisp), and s-xml-form (this file).
;;;; Walker code becomes tree-shape-agnostic at the cost of a thin
;;;; wrapping step at the entry point.
;;;;
;;;; Why a wrapper struct rather than methods on raw cons / string:
;;;;
;;;;   - Cons cells are ubiquitous in Lisp; making every cons
;;;;     answer T to nav:node-p would conflict with non-XML contexts
;;;;     where the same cons is just data.
;;;;   - The wrapping step IS the deliberate boundary: "this Lisp
;;;;     data should now be treated as an XML tree per the protocol."
;;;;     Before wrapping you have homoiconic Lisp data; after, you
;;;;     have a navigator-traversable node graph.
;;;;
;;;; Caveat: parent-node returns NIL for a freshly-wrapped tree
;;;; because s-xml-form has no parent pointers. When parent-tracking
;;;; is needed (axis-ancestor, document-order comparisons, etc.),
;;;; the wrapper carries the parent explicitly, set during downward
;;;; navigation. Top-down walker traversals don't need this; full
;;;; XPath evaluation (which uses parent / ancestor axes) does.

(in-package #:cl-xml-vocabularies/dom)

;;; ===================================================================
;;; sxml-node — wrapper carrying the form + parent
;;; ===================================================================

(defstruct (sxml-node (:conc-name sxml-node-)
                      (:print-function print-sxml-node))
  "Lightweight wrapper marking an s-xml-form for navigator-protocol
   access. FORM is the underlying cons-or-string; PARENT is the
   wrapping sxml-node of the parent element (NIL for the root).

   Built up during downward navigation: child-nodes returns
   sxml-node wrappers that record their parent, so axis-ancestor
   etc. work even though the underlying s-xml cons-cells have no
   back-references."
  (form nil)
  (parent nil :type (or null sxml-node)))

(defun print-sxml-node (node stream depth)
  (declare (ignore depth))
  (let ((form (sxml-node-form node)))
    (cond
      ((stringp form)
       (format stream "#<sxml-text ~S>" form))
      ((consp form)
       (format stream "#<sxml-element ~A>" (car form)))
      (t (format stream "#<sxml-node ~S>" form)))))

(define-condition sxml-name-refused (error)
  ((name :initarg :name :reader sxml-name-refused-name))
  (:documentation
   "An s-xml tree handed to WRAP-SXML-TREE names an element or attribute by
    a symbol the registry gives no namespace: a keyword, or a symbol whose
    home package no namespace is registered for (EQNAME:NAMESPACE-HOME-P).
    Such a NAME would answer NAV:NAME with a symbol homed nowhere a
    namespace is (internal record of 2026-11-18 H1's one NAME violation), and the registry
    cannot say which namespace its author meant, so it is refused, not
    guessed (internal record of 2026-11-19 S1's census: no caller hands one in). An engine
    condition, not a W3C error: no code.")
  (:report
   (lambda (c stream)
     (let ((name (sxml-name-refused-name c)))
       (format stream "WRAP-SXML-TREE: the s-xml name ~S is ~:[a symbol homed in ~A, a ~
                       package no namespace is registered for~;~*a keyword~]. An s-xml ~
                       name is a symbol of the package registered for its namespace, a ~
                       string (no namespace), or a (URI . LOCAL) cons (a namespace no ~
                       package is registered for)."
               name (keywordp name)
               (let ((home (symbol-package name)))
                 (if home (package-name home) "no package")))))))

(defun %refuse-unhomed-sxml-names (form)
  "Signal SXML-NAME-REFUSED for the first element or attribute name of the
   s-xml FORM that is a symbol homed in no namespace home — a keyword
   included — walking the whole tree once. Strings, (URI . LOCAL) conses
   and the xmlns package's declaration keys pass."
  (flet ((check (name)
           (when (and (symbolp name)
                      (not (cl-xml-xmlns:declaration-key-p name))
                      (or (keywordp name)
                          (null (symbol-package name))
                          (not (cl-xml-vocabularies/eqname:namespace-home-p
                                (symbol-package name)))))
             (error 'sxml-name-refused :name name))))
    (labels ((walk (form)
               (when (sxml-element-form-p form)
                 (check (car form))
                 (dolist (pair (sxml-attrs-of form))
                   (check (car pair)))
                 (mapc #'walk (sxml-children-of form)))))
      (walk form))))

(defun wrap-sxml-tree (form &optional parent)
  "Wrap an s-xml-form for navigator access. Call once at the
   navigation entry point; subsequent child-nodes calls return
   pre-wrapped children.

   The entry point is the DOOR: a tree naming an element or attribute by a
   keyword, or by a symbol homed in a package no namespace is registered
   for, is refused here (SXML-NAME-REFUSED), so NAV:NAME is never asked of
   one (internal record of 2026-11-19)."
  (%refuse-unhomed-sxml-names form)
  (make-sxml-node :form form :parent parent))

(defun sxml-form-of (node)
  "Return the underlying s-xml-form from a wrapping sxml-node.
   Inverse of wrap-sxml-tree."
  (sxml-node-form node))

;;; ===================================================================
;;; Helpers — shape predicates over the underlying form
;;; ===================================================================

(defun sxml-name-string (name)
  "Local-name string for an s-xml NAME (the car of an element or attribute
   form): a symbol (namespaced) → its symbol-name; a string (unqualified /
   unregistered namespace, as emit-sexp produces) → itself.

   Coerced to a (VECTOR CHARACTER): emit-sexp / symbol-name can yield
   BASE-STRINGs, but the cxml-stp result-tree builder type-checks element
   names as (VECTOR CHARACTER) and rejects base-strings."
  ;; a (URI . LOCAL) cons (an unregistered namespace, internal record of 2026-11-10) → LOCAL
  (let ((s (cond ((symbolp name) (symbol-name name))
                 ((sxml-uri-local-name-p name) (cdr name))
                 (t name))))
    (if (typep s '(simple-array character (*)))
        s
        (coerce s '(simple-array character (*))))))

(defun sxml-uri-local-name-p (name)
  "True if NAME is a (URI . LOCAL) cons of two strings: cl-xml-xmlns's
   EMIT-SEXP names an element or attribute in a namespace no vocabulary
   package is registered for so, keeping its namespace (internal record of 2026-11-10)."
  (and (consp name) (stringp (car name)) (stringp (cdr name))))

(defun sxml-name-uri (name)
  "Namespace URI for an s-xml NAME: the package's registered URI for a
   symbol, or \"\" for a string (unqualified / unregistered namespace).

   Symbols in the xmlns package (xmlns / xmlns:prefix attribute keys)
   report the spec's xmlns namespace URI — the package itself has no
   registered URI (it's the meta-namespace), but the cxml-stp backend
   reports this URI for xmlns declarations, and backend agreement is
   the navigator contract. Consumers like the XSD walker's
   extract-xmlns-bindings recognise xmlns declarations BY this URI
   (2026-06-12: its node branch never fired for s-xml-form roots,
   so same-schema prefixed type refs — itemType='demo:Score' —
   silently failed to resolve). Since internal record of 2026-11-09 ATTRIBUTES leaves
   declaration keys out and IN-SCOPE-NAMESPACE-BINDINGS answers them, as
   the FXML and STP backends do, so that walker reads them on that path;
   this URI is what a declaration pair wrapped by hand still reports."
  (cond
    ;; a (URI . LOCAL) cons: its URI, unregistered (internal record of 2026-11-10)
    ((sxml-uri-local-name-p name) (car name))
    ((not (symbolp name)) "")
    ((eq (symbol-package name) (find-package "com.afluentlife.xmlns"))
     "http://www.w3.org/2000/xmlns/")
    (t (or (cl-xml-xmlns:find-namespace-uri (symbol-package name)) ""))))

(defun sxml-element-form-p (form)
  "True if FORM is an s-xml element: a cons whose car is a NAME (symbol OR
   string) and whose cdr is a LIST (attrs + children). The cdr-is-list test
   distinguishes an element from an attribute pair, whose cdr is the value
   atom. (Result-literal elements in an unregistered namespace carry STRING
   names, so symbol-only recognition made them invisible.) A (URI . LOCAL)
   cons of two strings is a name too: EMIT-SEXP's name in an unregistered
   namespace (internal record of 2026-11-10; until then such an element was :unknown)."
  (and (consp form)
       (or (symbolp (car form)) (stringp (car form)) (sxml-uri-local-name-p (car form)))
       (listp (cdr form))))

(defun sxml-attribute-form-p (form)
  "True if FORM is an s-xml attribute pair (NAME . VALUE): a dotted pair
   whose cdr (value) is a non-nil atom. NAME may be a symbol (namespaced)
   or a string (unqualified). Test BEFORE element where both could match."
  (and (consp form) (cdr form) (not (consp (cdr form)))))

(defun sxml-attrs-of (form)
  "Return the attrs alist of an s-xml element form, or NIL.
   Detects whether the second element is an attribute list per
   cl-xml-xmlns:attribute-list-p."
  (when (sxml-element-form-p form)
    (let ((rest (cdr form)))
      (when (and (consp rest)
                 (cl-xml-xmlns:attribute-list-p (car rest)))
        (car rest)))))

(defun sxml-children-of (form)
  "Return the children of an s-xml element form, skipping the
   optional attrs-alist. Returns a list of cons-or-string values."
  (when (sxml-element-form-p form)
    (let ((rest (cdr form)))
      (cond
        ((null rest) nil)
        ;; NIL in the attribute place is the empty attribute list: EMIT-SEXP
        ;; writes it before a first child named by a (URI . LOCAL) cons,
        ;; and the symbol-tree builder always writes the place (internal record of 2026-11-10;
        ;; no child is NIL)
        ((and (consp rest)
              (or (null (car rest))
                  (cl-xml-xmlns:attribute-list-p (car rest))))
         (cdr rest))
        (t rest)))))

;;; ===================================================================
;;; Protocol method implementations
;;; ===================================================================

(defmethod node-p ((n sxml-node)) t)

(defmethod node-type ((n sxml-node))
  (let ((form (sxml-node-form n)))
    (cond
      ((stringp form) :text)
      ((sxml-attribute-form-p form) :attribute)   ; test before element
      ((sxml-element-form-p form) :element)
      (t :unknown))))

(defmethod local-name ((n sxml-node))
  (let ((form (sxml-node-form n)))
    (if (or (sxml-attribute-form-p form) (sxml-element-form-p form))
        (sxml-name-string (car form))
        nil)))

(defmethod namespace-uri ((n sxml-node))
  (let ((form (sxml-node-form n)))
    (if (or (sxml-attribute-form-p form) (sxml-element-form-p form))
        (sxml-name-uri (car form))
        "")))

(defmethod name ((n sxml-node))
  ;; The s-xml form's car IS the name already, for a namespaced tag —
  ;; the format's whole point (cl-xml-namespaces skill: element/
  ;; attribute names are symbols interned in packages named by their
  ;; URI). Using it directly skips the symbol->string->re-intern round
  ;; trip the default method would pay. A bare-string car (unqualified,
  ;; or an unregistered namespace per SXML-ELEMENT-FORM-P's docstring)
  ;; falls back to the same *NO-NAMESPACE-PACKAGE* intern the default
  ;; method would reach via LOCAL-NAME/NAMESPACE-URI (SXML-NAME-URI
  ;; already reports "" for a string car) — same rule, no special case.
  (let ((form (sxml-node-form n)))
    (when (or (sxml-attribute-form-p form) (sxml-element-form-p form))
      (let ((raw (car form)))
        ;; a (URI . LOCAL) cons: the default derivation from LOCAL-NAME and
        ;; NAMESPACE-URI, as the FXML and STP backends get (internal record of 2026-11-10)
        (cond ((symbolp raw) raw)
              ((sxml-uri-local-name-p raw) (call-next-method))
              (t (intern raw *no-namespace-package*)))))))

(defmethod qualified-name ((n sxml-node))
  ;; s-xml-form carries no prefix (the package IS the namespace binding);
  ;; we report the local-name. Callers needing a prefixed form rebuild it
  ;; from namespace-uri + prefix resolution.
  (let ((form (sxml-node-form n)))
    (if (or (sxml-attribute-form-p form) (sxml-element-form-p form))
        (sxml-name-string (car form))
        "")))

(defmethod parent-node ((n sxml-node))
  ;; Set during downward navigation; NIL for the root.
  (sxml-node-parent n))

(defmethod child-nodes ((n sxml-node))
  ;; Element children + text children. Each child gets wrapped with
  ;; this node as parent, so subsequent ascend operations work.
  (let ((form (sxml-node-form n)))
    (cond
      ((sxml-element-form-p form)
       (loop for child in (sxml-children-of form)
             collect (make-sxml-node :form child :parent n)))
      (t nil))))

(defmethod attributes ((n sxml-node))
  ;; Return each attribute pair WRAPPED as an sxml-node, so callers can
  ;; use the node protocol (local-name / namespace-uri / string-value) —
  ;; matching the cxml-stp navigator, which returns attribute nodes. The
  ;; XSLT compiler's attr-value walks (attributes elem) this way; raw
  ;; alist pairs gave "no applicable method for LOCAL-NAME on a cons".
  ;; A namespace declaration is not an attribute: EMIT-SEXP keeps an
  ;; element's declarations as xmlns-package keys in this list (internal record of 2026-11-09),
  ;; and the FXML and STP backends leave declarations out of ATTRIBUTES and
  ;; answer them as in-scope bindings, as this backend now does below
  ;; (internal record of 2026-11-09).
  (loop for pair in (sxml-attrs-of (sxml-node-form n))
        unless (cl-xml-xmlns:declaration-key-p (car pair))
          collect (make-sxml-node :form pair :parent n)))

(defun sxml-scope-declarations (n)
  "Every namespace declaration in scope at sxml-node N, nearest first, as
   (PREFIX . URI): the declaration keys of N's own element form, then of
   each sxml-node parent's. A declaration key is a symbol of the xmlns
   package (cl-xml-xmlns:declaration-key-p): the symbol xmlns is the
   default namespace, prefix \"\"; any other names its prefix. An
   undeclaration is kept, its URI \"\", so that it shadows an outer
   declaration of the same prefix. An attribute or text node has no
   declarations of its own and reaches its element's through its parent.
   The s-xml form has no prefixes, so a binding only a name's prefix would
   imply (the STP and FXML walks note an element's own prefix) has nothing
   to read here: what the form declares is all there is (internal record of 2026-11-09)."
  (loop for e = n then (sxml-node-parent e)
        while e
        nconc (loop for (key . uri) in (sxml-attrs-of (sxml-node-form e))
                    when (cl-xml-xmlns:declaration-key-p key)
                      collect (cons (if (string= (symbol-name key) "xmlns")
                                        ""
                                        (symbol-name key))
                                    uri))))

(defmethod in-scope-namespace-bindings ((n sxml-node))
  "The (PREFIX . URI) bindings in scope at an s-xml element, from the
   declaration keys of it and its ancestors (SXML-SCOPE-DECLARATIONS):
   nearest declaration winning, an undeclaration shadowing an outer
   binding without being reported, the xml binding left out — the FXML
   and STP methods' answer for the same document (internal record of 2026-11-09's cells). NIL
   for a node that is not an element, as those backends answer."
  (when (sxml-element-form-p (sxml-node-form n))
    (let ((bindings '())
          (seen '()))
      (loop for (prefix . uri) in (sxml-scope-declarations n)
            unless (member prefix seen :test #'string=)
              do (push prefix seen)
                 (when (plusp (length uri))
                   (push (cons prefix uri) bindings)))
      (nreverse bindings))))

(defmethod namespace-uri-for-prefix ((n sxml-node) prefix)
  "The URI PREFIX is bound to at an s-xml element or attribute (an
   attribute's bindings are its element's), with the generic's RAW
   semantics, as the STP method answers: the nearest declaration's value,
   \"\" for an undeclared default, \"\" for the default prefix where none
   is declared, the XML namespace for xml and the xmlns namespace for
   xmlns, else NIL — RAW-NAMESPACE-URI-FOR-PREFIX over the declaration
   keys (internal record of 2026-11-10; until then xmlns answered NIL here, as on FXML).
   (The FXML method answered NIL for \"\" and xml — internal record of 2026-11-09's cells, its
   QUESTIONS — and answers as this one since internal record of 2026-11-10.)"
  (when (member (node-type n) '(:element :attribute))
    (raw-namespace-uri-for-prefix prefix (sxml-scope-declarations n))))

(defmethod string-value ((n sxml-node))
  ;; XPath string-value: concatenated text descendants.
  (let ((form (sxml-node-form n)))
    (cond
      ((stringp form) form)
      ((sxml-attribute-form-p form) (cdr form))   ; attribute value
      ((sxml-element-form-p form)
       (with-output-to-string (s)
         (labels ((collect (subform)
                    (cond
                      ((stringp subform) (write-string subform s))
                      ((sxml-element-form-p subform)
                       (dolist (child (sxml-children-of subform))
                         (collect child))))))
           (collect form))))
      (t ""))))

;;; document-element: for s-xml-form there's no separate document
;;; wrapper — the root element IS the tree. So document-element on
;;; a wrapped tree just returns itself when its form is an element.
(defmethod document-element ((n sxml-node))
  (when (sxml-element-form-p (sxml-node-form n))
    n))
