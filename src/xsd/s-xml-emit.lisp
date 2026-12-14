;;;; s-xml-emit.lisp — Serialise s-xml-form trees to XML text.
;;;;
;;;; The output side of the round-trip pair (input is parse-to-
;;;; symbol-tree). Takes an s-xml-form (NAME-SYM ATTRS-ALIST CHILD…)
;;;; produced by clos-to-s-xml or hand-constructed; emits a
;;;; well-formed XML document as a string.
;;;;
;;;; Namespace handling:
;;;;   - Each symbol's home package determines its URI via
;;;;     cl-xml-xmlns:find-namespace-uri.
;;;;   - Optional :namespace-rewrites alist remaps URIs at emit time
;;;;     (e.g. OOXML Strict → Transitional, the inverse of the
;;;;     rewrite path used by parse-to-symbol-tree).
;;;;   - Optional :prefix-map alist gives preferred prefix per URI.
;;;;     Conventional prefixes (w, r, m, a, etc. for OOXML) belong
;;;;     here. Unknown URIs get auto-generated ns0, ns1, … prefixes.
;;;;   - An element's own namespace declarations in the form (xmlns-
;;;;     package keys, as cl-xml-xmlns's EMIT-SEXP keeps them) are
;;;;     written on it, and a name takes a prefix they bind where it is
;;;;     used (internal record of 2026-11-09).
;;;;   - Root element receives xmlns:* declarations for the namespaces
;;;;     used in the tree that no declaration of the form binds where
;;;;     they are used (all of them, for a form with none). Child
;;;;     elements use prefix:localname only.
;;;;   - The XML namespace is always the prefix xml.
;;;;   - A string-named element (no namespace, or one EMIT-SEXP could
;;;;     not resolve) is written with its string as its name.
;;;;
;;;; Round-trip fidelity:
;;;;   - The reverse direction of parse-to-symbol-tree's output.
;;;;     Parsing this output with cl-xml-xmlns's SAX builder and
;;;;     EMIT-SEXP reproduces the s-xml-form modulo two artifacts of
;;;;     the reader, neither information: the order of an element's
;;;;     attribute pairs, and the split of a text run into adjacent
;;;;     strings. S-XML-FORM-EQUIVALENT-P is that comparison (internal record of 2026-11-11).
;;;;   - Mixed-content text strings are XML-escaped (& < >; attributes
;;;;     also escape "). CR, NEL and LS in text, and TAB, LF, CR, NEL
;;;;     and LS in attribute values, are written as character
;;;;     references, so a parser's end-of-line handling and attribute-
;;;;     value normalisation leave them as they were (internal record of 2026-11-11: until
;;;;     then they came back a LF or a space). The rest of #x7F-#x9F is
;;;;     written as a character reference in both (C1-REFERENCE-TEXT,
;;;;     internal record of 2026-11-11). A C0 control other than TAB, LF and CR has no XML 1.0
;;;;     form at all and is refused, S-XML-UNREPRESENTABLE-CHARACTER
;;;;     (internal record of 2026-11-12).

(in-package #:cl-xml-vocabularies/xsd)

(define-condition s-xml-unrepresentable-character (error)
  ((code :initarg :code :reader s-xml-unrepresentable-character-code)
   (context :initarg :context :reader s-xml-unrepresentable-character-context))
  (:report (lambda (c stream)
             (format stream "the s-xml printer cannot write U+~4,'0X in ~a: XML 1.0 has no such character, literally or as a reference"
                     (s-xml-unrepresentable-character-code c)
                     (s-xml-unrepresentable-character-context c))))
  (:documentation "Signalled by XML-ESCAPE-TEXT and XML-ESCAPE-ATTR for a
   character the printer cannot represent: a C0 control other than TAB, LF
   and CR (#x0-#x8, #xB, #xC, #xE-#x1F). The printer writes XML 1.0, whose
   Char production admits none of them (spec:xml-10#charsets), and a
   character reference must match Char too, so there is nothing to write;
   Serialization 3.1 names the same case SERE0006 under version 1.0
   (spec:ser-31#XML_VERSION). CONTEXT is \"text\" or \"an attribute
   value\". Until internal record of 2026-11-12 (decision of 2026-11-12) the character was written
   literally, and the document did not parse."))

(defun refuse-unrepresentable-control (c context)
  "Signal S-XML-UNREPRESENTABLE-CHARACTER when C is a C0 control other than
   TAB, LF and CR; NIL otherwise. XML-ESCAPE-TEXT and XML-ESCAPE-ATTR ask
   it of each character they write as itself."
  (let ((code (char-code c)))
    (when (and (< code 32) (/= code 9) (/= code 10) (/= code 13))
      (error 's-xml-unrepresentable-character :code code :context context))))

;;; ===================================================================
;;; XML escaping
;;; ===================================================================

(defun xml-escape-text (s)
  "Escape XML special characters in element text content. Escapes
   & < > — apostrophe and quote don't need escaping in text — and writes
   CR, NEL and LINE SEPARATOR as character references (&#xD; &#x85;
   &#x2028;), as the XML output method must so they survive serialization
   and re-parsing (spec:ser-31#xml-output): written literally, a parser's
   end-of-line handling makes CR (and CR LF) a LF (XML 1.0 section 2.11;
   NEL and LS too, in an XML 1.1 document). Until internal record of 2026-11-11 a CR was written
   literally and came back a LF. The rest of #x7F-#x9F is a reference too
   (C1-REFERENCE-TEXT): until internal record of 2026-11-11 it was written literally."
  (with-output-to-string (out)
    (loop for c across s do
      (case c
        (#\& (write-string "&amp;" out))
        (#\< (write-string "&lt;" out))
        (#\> (write-string "&gt;" out))
        (#\Return (write-string "&#xD;" out))
        (#.(code-char #x85) (write-string "&#x85;" out))
        (#.(code-char #x2028) (write-string "&#x2028;" out))
        (otherwise (refuse-unrepresentable-control c "text")
                   (write-string (or (c1-reference-text c) (string c)) out))))))

(defun xml-escape-attr (s)
  "Escape XML special characters in attribute values. Adds
   quote-escaping (we always emit double-quoted attributes), and writes
   TAB, LF, CR, NEL and LINE SEPARATOR as character references (&#x9;
   &#xA; &#xD; &#x85; &#x2028;), as the XML output method must
   (spec:ser-31#xml-output): written literally, a parser's attribute-value
   normalisation makes each a space (XML 1.0 section 3.3.3). Until
   internal record of 2026-11-11 they were written literally, so a value holding one (from a
   character reference in the source) came back with a space. The rest of
   #x7F-#x9F is a reference too (C1-REFERENCE-TEXT): until internal record of 2026-11-11 it
   was written literally."
  (with-output-to-string (out)
    (loop for c across s do
      (case c
        (#\& (write-string "&amp;" out))
        (#\< (write-string "&lt;" out))
        (#\> (write-string "&gt;" out))
        (#\" (write-string "&quot;" out))
        (#\Tab (write-string "&#x9;" out))
        (#\Newline (write-string "&#xA;" out))
        (#\Return (write-string "&#xD;" out))
        (#.(code-char #x85) (write-string "&#x85;" out))
        (#.(code-char #x2028) (write-string "&#x2028;" out))
        (otherwise (refuse-unrepresentable-control c "an attribute value")
                   (write-string (or (c1-reference-text c) (string c)) out))))))

(defun c1-reference-text (c)
  "The character reference C is written as when it is one of #x7F-#x9F,
   else NIL — for XML-ESCAPE-TEXT and XML-ESCAPE-ATTR. Serialization 3.1
   (spec:ser-31#xml-output): `the non-whitespace control characters in the
   ranges #x1 through #x1F and #x7F through #x9F MUST always be escaped,
   regardless of the value of the version parameter' — XML 1.1 makes all
   but #x85 a RestrictedChar (spec:xml-11#charsets, `[#x7F-#x84] |
   [#x86-#x9F]'), so a literal one is not well-formed there, and #x85 a
   line end (spec:xml-11#sec-line-ends). This printer writes a 1.0
   declaration, and the rule holds under 1.0 too. The C0 controls are not
   asked here: under 1.0 they are no Char at all (internal record of 2026-11-11)."
  (let ((code (char-code c)))
    (and (<= #x7F code #x9F) (format nil "&#x~X;" code))))

;;; ===================================================================
;;; Namespace gathering
;;; ===================================================================

(defun symbol-namespace-uri (sym)
  "Return the namespace URI registered for SYM's package, or NIL
   when the package isn't registered as a namespace."
  (when (symbolp sym)
    (let ((pkg (symbol-package sym)))
      (when pkg
        (cl-xml-xmlns:find-namespace-uri pkg)))))

(defun rewrite-uri (uri rewrites)
  "Apply REWRITES (alist of (FROM . TO)); return rewritten URI,
   or URI unchanged when no rewrite matches."
  (let ((entry (and uri (assoc uri rewrites :test #'equal))))
    (if entry (cdr entry) uri)))

(defun s-xml-declaration-key-p (key)
  "True when KEY, an attribute key of an s-xml form, is a namespace
   declaration: a symbol in the xmlns package (com.afluentlife.xmlns),
   its symbol xmlns the default namespace and any other the prefix it
   names. cl-xml-xmlns's EMIT-SEXP writes an element's declarations so
   (internal record of 2026-11-09); the XSD walker's EXTRACT-XMLNS-BINDINGS and the s-xml
   navigator read them so."
  (and (symbolp key)
       (eq (symbol-package key) (find-package "com.afluentlife.xmlns"))))

(defun s-xml-emittable-element-p (form)
  "True when FORM is an element the writer emits: a cons whose car is a
   symbol, a (URI . LOCAL) cons, or a STRING with a list after it. A
   string names an element with no namespace or one EMIT-SEXP could not
   resolve (an unregistered namespace); until internal record of 2026-11-09 the writer took
   it for an unconvertible shape and wrote it as a comment, so no form
   holding one round-tripped."
  (and (consp form)
       (or (symbolp (car form))
           (and (consp (car form))
                (stringp (caar form))
                (stringp (cdar form)))
           (and (stringp (car form))
                (listp (cdr form))))))

(defun s-xml-element-parts (form)
  "An element FORM's attribute list and children, as two values. The
   second cell is the attribute list when S-XML-ATTRS-CELL-P says so (NIL
   counts: an empty list still takes the position)."
  (if (and (consp (cdr form))
           (s-xml-attrs-cell-p (cadr form)))
      (values (cadr form) (cddr form))
      (values nil (cdr form))))

(defun element-declarations (attrs rewrites)
  "The namespace declarations in an element's ATTRS, in order, as
   (PREFIX . URI): PREFIX \"\" for the default namespace (the key xmlns),
   URI rewritten by REWRITES as a name's would be, \"\" left as it is (an
   undeclaration)."
  (loop for (key . value) in attrs
        when (s-xml-declaration-key-p key)
          collect (cons (if (string= (symbol-name key) "xmlns") "" (symbol-name key))
                        (if (plusp (length value)) (rewrite-uri value rewrites) value))))

(defun gather-namespaces (form rewrites &optional (acc nil))
  "Walk FORM collecting (rewritten) namespace URIs used by any
   element-name or attribute-key. Returns deduplicated list.

   Only inspects names inside s-xml elements the writer emits
   (s-xml-emittable-element-p: a symbol, (URI . LOCAL) or string car);
   a string car is itself no namespace, but the names inside it are
   gathered (until internal record of 2026-11-09 it was opaque, and unwritten). Declaration
   keys (the xmlns package, no registered URI) contribute nothing."
  (cond
    ((stringp form) acc)
    ((symbolp form)
     (let ((u (rewrite-uri (symbol-namespace-uri form) rewrites)))
       (if (and u (not (member u acc :test #'equal)))
           (cons u acc)
           acc)))
    ;; A symbol, (URI . LOCAL) or string head: a string-named element is
    ;; written too (internal record of 2026-11-09), so the names inside it need prefixes.
    ((s-xml-emittable-element-p form)
     ;; s-xml-form element: (name attrs child1 child2 ...)
     ;; HAS-ATTRS-P captures whether the second cell is structurally
     ;; the attrs slot (list of (key . value) pairs, possibly empty).
     ;; NIL counts as empty attrs — we must NOT confuse "empty attrs
     ;; present" with "no attrs cell"; the former still consumes a
     ;; list position, otherwise NIL leaks into children.
     (let* ((name (car form))
            (acc1 (cond
                    ((symbolp name)
                     (gather-namespaces name rewrites acc))
                    ((consp name)
                     (let ((u (rewrite-uri (car name) rewrites)))
                       (if (and u (not (member u acc :test #'equal)))
                           (cons u acc)
                           acc)))
                    (t acc)))
            (has-attrs-p (and (consp (cdr form))
                              (s-xml-attrs-cell-p (cadr form))))
            (attrs (and has-attrs-p (cadr form))))
       (let ((acc2 acc1))
         (dolist (a attrs)
           (let ((k (car a)))
             (cond
               ;; Symbol-keyed: gather via package→URI as for elements.
               ((symbolp k)
                (setf acc2 (gather-namespaces k rewrites acc2)))
               ;; (URI . LOCAL) cons: gather the URI directly. These
               ;; are foreign-namespace attrs (mc:Ignorable, w14:paraId)
               ;; whose URIs aren't tied to one of our vocab packages.
               ((and (consp k) (stringp (car k)))
                (let ((u (rewrite-uri (car k) rewrites)))
                  (when (and u (not (member u acc2 :test #'equal)))
                    (push u acc2)))))))
         (dolist (c (if has-attrs-p (cddr form) (cdr form)))
           (setf acc2 (gather-namespaces c rewrites acc2)))
         acc2)))
    ;; Anything else (foreign-namespace fallback shapes, plain
    ;; values) — opaque; don't recurse.
    (t acc)))

(defun s-xml-name-uri (name rewrites)
  "The (rewritten) namespace URI of an element name or attribute key: a
   symbol's package's, a (URI . LOCAL) cons's URI; NIL for a string or a
   symbol of an unregistered package."
  (cond ((symbolp name) (rewrite-uri (symbol-namespace-uri name) rewrites))
        ((and (consp name) (stringp (car name))) (rewrite-uri (car name) rewrites))
        (t nil)))

(defun scoped-prefix (uri scope element-p)
  "The prefix SCOPE binds to URI, or NIL. SCOPE is an alist of (PREFIX .
   URI), nearest declaration first; a prefix redeclared nearer is skipped
   further out, and an undeclaration (URI \"\") binds nothing. The default
   namespace (prefix \"\") serves only an element name (ELEMENT-P): an
   unprefixed attribute is in no namespace."
  (let ((seen '()))
    (loop for (prefix . bound) in scope
          unless (member prefix seen :test #'string=)
            do (push prefix seen)
               (when (and (equal bound uri)
                          (or element-p (plusp (length prefix))))
                 (return prefix)))))

(defun form-declarations (form rewrites)
  "Every namespace declaration of FORM's elements, as (PREFIX . URI)
   (element-declarations), in document order."
  (when (s-xml-emittable-element-p form)
    (multiple-value-bind (attrs children) (s-xml-element-parts form)
      (append (element-declarations attrs rewrites)
              (loop for c in children
                    append (form-declarations c rewrites))))))

(defun uncovered-uris (form rewrites &optional scope)
  "The URIs of FORM's names (symbols, (URI . LOCAL) keys) used where no
   declaration of the form binds them (scoped-prefix under the
   declarations of the element and its ancestors, SCOPE), the XML
   namespace aside: what S-XML-TO-XML-STRING must declare on the root. A
   form with no declarations: every URI its names use."
  (let ((acc '()))
    (labels ((note (name scope element-p)
               (let ((uri (s-xml-name-uri name rewrites)))
                 (when (and uri
                            (not (equal uri +xml-namespace-uri+))
                            (not (scoped-prefix uri scope element-p)))
                   (pushnew uri acc :test #'equal))))
             (walk (f scope)
               (when (s-xml-emittable-element-p f)
                 (multiple-value-bind (attrs children) (s-xml-element-parts f)
                   (let ((scope (append (element-declarations attrs rewrites) scope)))
                     (note (car f) scope t)
                     (dolist (a attrs)
                       (unless (s-xml-declaration-key-p (car a))
                         (note (car a) scope nil)))
                     (dolist (c children)
                       (walk c scope)))))))
      (walk form scope))
    acc))

(defun assign-prefixes (uris prefix-map &optional declared)
  "Build an alist mapping URI → prefix-string. PREFIX-MAP supplies
   user-preferred prefixes; URIs absent from PREFIX-MAP get auto-
   generated ns0, ns1, … values. Conflicting auto-generated names
   suffix with disambiguators.

   DECLARED, the form's own declarations as (PREFIX . URI)
   (form-declarations; internal record of 2026-11-09): a preferred prefix the form declares
   for another URI anywhere is not used, and no generated prefix is one
   the form declares, so a root declaration made here is never shadowed
   by one of the form's."
  (let ((result nil)
        (used (append (mapcar #'cdr prefix-map) (mapcar #'car declared)))
        (auto-counter 0))
    (dolist (uri uris)
      (let ((preferred (cdr (assoc uri prefix-map :test #'equal))))
        (when (and preferred
                   (find-if (lambda (d)
                              (and (string= (car d) preferred)
                                   (not (equal (cdr d) uri))))
                            declared))
          (setf preferred nil))
        (cond
          (preferred
           (push (cons uri preferred) result))
          (t
           (let ((p (loop for n from auto-counter
                          for candidate = (format nil "ns~D" n)
                          unless (member candidate used :test #'equal)
                          do (setf auto-counter (1+ n))
                          and return candidate)))
             (push (cons uri p) result)
             (push p used))))))
    (nreverse result)))

;;; ===================================================================
;;; Emit
;;; ===================================================================

(defun qualified-name (name uri-prefix-map rewrites &optional scope (element-p t))
  "Return 'prefix:localname' for an element name. NAME may be:
     - symbol: package URI → prefix lookup;
     - (URI . LOCAL) cons: explicit URI → prefix lookup (foreign-
       namespace element preserved through the parse boundary);
     - string: no-namespace element, returned unchanged.
   Falls back to bare localname when no prefix is declared (default-
   namespace case for symbols; lossy fallback for foreign URIs that
   weren't given a prefix-map entry).

   The prefix is the one SCOPE binds to the URI where the name is used
   (scoped-prefix: the form's own declarations and the root's, nearest
   first; the default namespace only when ELEMENT-P), else
   URI-PREFIX-MAP's; the XML namespace's is always xml (internal record of 2026-11-09)."
  (flet ((qualify (uri local)
           (let ((prefix (cond ((null uri) nil)
                               ((equal uri +xml-namespace-uri+) "xml")
                               (t (or (scoped-prefix uri scope element-p)
                                      (cdr (assoc uri uri-prefix-map :test #'equal)))))))
             (if (and prefix (plusp (length prefix)))
                 (format nil "~A:~A" prefix local)
                 local))))
    (cond
      ((symbolp name)
       (qualify (rewrite-uri (symbol-namespace-uri name) rewrites) (symbol-name name)))
      ((and (consp name) (stringp (car name)) (stringp (cdr name)))
       (qualify (rewrite-uri (car name) rewrites) (cdr name)))
      ((stringp name) name)
      (t (princ-to-string name)))))

(defun attr-qualified-name (key uri-prefix-map rewrites &optional scope)
  "Render an attribute key (symbol / string / (URI . LOCAL) cons)
   as its qualified form.

   - Symbol: package URI → prefix lookup, render prefix:local.
   - (URI . LOCAL) cons: rewritten URI → prefix lookup, render
     prefix:local. This is the foreign-namespace path: the URI
     was preserved at SAX time precisely to get the prefix back.
     Falls back to bare local-name when the URI doesn't have a
     prefix declared (caller's responsibility — likely an
     unregistered URI; the round-trip in that case is lossy).
   - String: a no-namespace attribute (empty URI). Pass through.

   QUALIFIED-NAME with ELEMENT-P false: a prefix SCOPE binds, never the
   default namespace (internal record of 2026-11-09)."
  (qualified-name key uri-prefix-map rewrites scope nil))

(defun emit-element (form stream uri-prefix-map rewrites &key root-namespaces scope)
  "Emit an s-xml element FORM to STREAM as XML. ROOT-NAMESPACES,
   when supplied (only for the document root call), adds xmlns:*
   declarations after the element name.

   An element's own declaration keys (s-xml-declaration-key-p) are
   written where they stand among its attributes, as xmlns=\"...\" or
   xmlns:p=\"...\", and join SCOPE (the (PREFIX . URI) bindings in force,
   nearest first; the root's generated ones at the bottom) for its names
   and its children's (qualified-name; internal record of 2026-11-09). A string-named element
   is written with its string as its name, under those declarations."
  (cond
    ((stringp form)
     (write-string (xml-escape-text form) stream))
    ((not (s-xml-emittable-element-p form))
     ;; Pass-through fallback for shapes we can't classify as an
     ;; element (symbol-, (URI . LOCAL) cons- or string-headed).
     ;; Bind *PRINT-PRETTY* / *PRINT-RIGHT-MARGIN* to a
     ;; flat representation — the default pretty-printer will
     ;; column-wrap with leading whitespace, ballooning the output
     ;; by orders of magnitude on long forms.
     (let ((*print-pretty* nil)
           (*print-circle* nil)
           (*print-readably* nil)
           (*print-length* 50)
           (*print-level* 6))
       (format stream "<!-- unconvertible: ~S -->" form)))
    (t
     ;; S-XML-ELEMENT-PARTS: an empty attrs cell ('()) still takes its
     ;; position; otherwise NIL would re-emerge in CHILDREN as an
     ;; unconvertible value.
     (multiple-value-bind (attrs children) (s-xml-element-parts form)
       (let* ((scope (append (element-declarations attrs rewrites)
                             (or scope
                                 (mapcar (lambda (e) (cons (cdr e) (car e)))
                                         root-namespaces))))
              (qname (qualified-name (car form) uri-prefix-map rewrites scope)))
         (write-char #\< stream)
         (write-string qname stream)
         ;; Root namespace declarations
         (when root-namespaces
           (dolist (entry root-namespaces)
             (let ((uri (car entry)) (prefix (cdr entry)))
               (cond
                 ((or (null prefix) (zerop (length prefix)))
                  (format stream " xmlns=\"~A\"" (xml-escape-attr uri)))
                 (t
                  (format stream " xmlns:~A=\"~A\""
                          prefix (xml-escape-attr uri)))))))
         ;; Attributes, the element's own declarations among them
         (dolist (a attrs)
           (let ((aname (if (s-xml-declaration-key-p (car a))
                            (if (string= (symbol-name (car a)) "xmlns")
                                "xmlns"
                                (format nil "xmlns:~A" (symbol-name (car a))))
                            (attr-qualified-name (car a) uri-prefix-map rewrites scope)))
                 (aval (if (and (s-xml-declaration-key-p (car a))
                                (plusp (length (cdr a))))
                           (rewrite-uri (cdr a) rewrites)
                           (cdr a))))
             (format stream " ~A=\"~A\"" aname (xml-escape-attr aval))))
         (cond
           ((null children)
            (write-string "/>" stream))
           (t
            (write-char #\> stream)
            (dolist (child children)
              (emit-element child stream uri-prefix-map rewrites :scope scope))
            (format stream "</~A>" qname))))))))

(defparameter *prefix-list-attribute-names*
  '("Ignorable" "ProcessContent" "MustUnderstand")
  "Local-names of attributes whose VALUES are space-separated lists
   of namespace prefixes (rather than ordinary text). The OOXML
   markup-compatibility namespace defines these
   (mc:Ignorable, mc:ProcessContent, mc:MustUnderstand) — they're
   the standard way for a producer to declare 'these prefixes refer
   to namespaces a consumer may safely ignore'.

   The presence of these attributes creates an implicit namespace
   dependency: every prefix mentioned in their value must have an
   xmlns:* declaration on the element where the attribute appears
   (or an ancestor). Without the declarations, consumers reject
   the document as invalid XML.")

(defun extract-prefix-list-attribute-uris (root-form prefix-map)
  "When ROOT-FORM has an attribute like mc:Ignorable=\"w14 w15 w16\",
   return the list of URIs corresponding to those prefixes (looked
   up via PREFIX-MAP, reverse-direction: prefix → URI). These URIs
   need xmlns:* declarations on the root even when nothing else in
   the document body references them.

   Returns a list of URI strings, possibly empty."
  (when (and (consp root-form)
             (consp (cdr root-form))
             (s-xml-attrs-cell-p (cadr root-form)))
    (let ((attrs (cadr root-form))
          (result nil))
      (dolist (a attrs)
        (let* ((k (car a))
               (local (cond
                        ((symbolp k) (symbol-name k))
                        ((and (consp k) (stringp (cdr k))) (cdr k))
                        ((stringp k) k)
                        (t nil))))
          (when (and local
                     (member local *prefix-list-attribute-names*
                             :test #'string=))
            ;; Parse value as space-separated prefix list.
            (let ((value (cdr a)))
              (when (stringp value)
                (let ((tokens (cl-ppcre:split "\\s+"
                                              (string-trim '(#\Space #\Tab)
                                                           value))))
                  (dolist (tok tokens)
                    (when (plusp (length tok))
                      (let ((uri-cons (rassoc tok prefix-map :test #'equal)))
                        (when uri-cons
                          (pushnew (car uri-cons) result :test #'equal)))))))))))
      result)))

(defun s-xml-to-xml-string (s-xml-form
                            &key namespace-rewrites prefix-map
                                 (xml-declaration t)
                                 (standalone t))
  "Serialise S-XML-FORM to a complete XML document string.

   :namespace-rewrites — alist applied to URIs at emit time
     (typically the inverse of the rewrites used during parse;
     for OOXML round-trip pass cl-ooxml:*ooxml-transitional-rewrites*).

   :prefix-map — alist of (URI . prefix-string) declaring preferred
     prefixes. URIs without an entry get auto-generated ns0, ns1.

   :xml-declaration (default T) — emit '<?xml version=\"1.0\" …?>'.

   :standalone (default T) — declare standalone='yes' in the
     declaration.

   NAMESPACE DECLARATIONS IN THE FORM (cl-xml-xmlns's EMIT-SEXP keeps an
   element's as xmlns-package keys; internal record of 2026-11-09) are written on their
   element, and a name is given a prefix they bind where it is used. The
   root declares only the URIs no declaration of the form binds where a
   name uses them (uncovered-uris), under PREFIX-MAP's prefix else ns0,
   ns1..., never a prefix the form declares for another URI; a form with
   no declarations is written as before. The XML namespace's prefix is
   always xml, declared on the root only when PREFIX-MAP names it (as
   before). A prefixed undeclaration (xmlns:p=\"\", Namespaces 1.1) makes
   the XML declaration say version=\"1.1\"."
  (let* ((declared (form-declarations s-xml-form namespace-rewrites))
         (uncovered (uncovered-uris s-xml-form namespace-rewrites))
         (root-declared (and (s-xml-emittable-element-p s-xml-form)
                             (element-declarations
                              (s-xml-element-parts s-xml-form) namespace-rewrites)))
         (tree-uris (gather-namespaces s-xml-form namespace-rewrites))
         ;; Extra URIs needed because root attributes like mc:Ignorable
         ;; reference prefixes that may not appear anywhere else in the
         ;; tree. Without these, the consumer sees the prefix in the
         ;; attribute value but no xmlns declaration → parse error.
         (ignorable-uris (extract-prefix-list-attribute-uris
                            s-xml-form prefix-map))
         (uris (remove-if-not
                (lambda (u)
                  (cond ((equal u +xml-namespace-uri+)
                         (assoc u prefix-map :test #'equal))
                        ;; no declarations: every URI, as before
                        ((null declared) t)
                        ((member u ignorable-uris :test #'equal)
                         (or (member u uncovered :test #'equal)
                             (not (rassoc u root-declared :test #'equal))))
                        (t (member u uncovered :test #'equal))))
                (remove-duplicates (append tree-uris ignorable-uris)
                                   :test #'equal)))
         (uri-prefix-map (assign-prefixes uris prefix-map declared)))
    (with-output-to-string (out)
      (when xml-declaration
        (format out "<?xml version=\"~A\" encoding=\"UTF-8\"~A?>~%"
                (if (find-if (lambda (d) (and (plusp (length (car d)))
                                              (zerop (length (cdr d)))))
                             declared)
                    "1.1" "1.0")
                (if standalone " standalone=\"yes\"" "")))
      (emit-element s-xml-form out uri-prefix-map namespace-rewrites
                    :root-namespaces uri-prefix-map))))

(defun s-xml-form-equivalent-p (a b)
  "True when s-xml forms A and B are equal MODULO THE TWO ARTIFACTS of the
   round trip form -> S-XML-TO-XML-STRING -> parse -> cl-xml-xmlns's
   EMIT-SEXP (internal record of 2026-11-11), and otherwise EQUAL: names (a symbol, (URI .
   LOCAL), a string), attribute values and text compared exactly.

   ATTRIBUTE ORDER: an element's attribute pairs, its declaration keys
   among them, compare as a set. FXML's DOM puts each attribute it is given
   at the front of the element's map, so EMIT-SEXP lists each group in
   reverse document order and a re-read reverses it again; the relative
   order of attribute nodes is implementation-dependent
   (spec:xdm-31#document-order) and a declaration is no attribute node.

   TEXT SPLIT: each maximal run of adjacent strings among an element's
   children compares as their concatenation, an empty run as none. The SAX
   builder makes a string per characters event (a CDATA section, an entity
   or character reference each its own) and a dropped comment or PI leaves
   the runs either side adjacent, while this writer writes adjacent strings
   as one run; an XSLT processor removes comments and PIs from a
   stylesheet and merges the text nodes then adjacent
   (spec:xslt-30#stylesheet-stripping), and XDM never has two adjacent
   (spec:xdm-31#TextNodeOverview).

   Nothing else is forgiven: a value whose TAB, LF or CR came back a space,
   or a CR a LF, is a LOSS (XML-ESCAPE-ATTR, XML-ESCAPE-TEXT), not an
   artifact; whitespace-only text is kept by both steps and compared as
   any other."
  (labels ((runs (children)
             (let ((out '()))
               (dolist (c children)
                 (if (and (stringp c) (stringp (first out)))
                     (setf (first out) (concatenate 'string (first out) c))
                     (push c out)))
               (remove "" (nreverse out) :test #'equal)))
           (same-pairs-p (x y)
             (and (= (length x) (length y))
                  (every (lambda (p) (member p y :test #'equal)) x))))
    (cond ((and (stringp a) (stringp b)) (string= a b))
          ((and (s-xml-emittable-element-p a) (s-xml-emittable-element-p b))
           (and (equal (car a) (car b))
                (multiple-value-bind (a-attrs a-children) (s-xml-element-parts a)
                  (multiple-value-bind (b-attrs b-children) (s-xml-element-parts b)
                    (and (same-pairs-p a-attrs b-attrs)
                         (let ((a-runs (runs a-children)) (b-runs (runs b-children)))
                           (and (= (length a-runs) (length b-runs))
                                (every #'s-xml-form-equivalent-p a-runs b-runs))))))))
          (t (equal a b)))))
