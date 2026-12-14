;;;; scxml/src/xpath-datamodel.lisp — the XPath data model policy: one XDM
;;;; document per session, read by the engine's XPath and written by its
;;;; XQuery Update (XQUF 3.0).
;;;;
;;;; SCXML 1.0 has no XPath data model: the Recommendation keeps the null and
;;;; ECMAScript ones (SCXML 1.0 Appendix B), and the XPath model of the
;;;; drafts survives only in the W3C IRP suite's transform, confXPath.xsl.
;;;; Its conventions are therefore the ones that transform assumes (the same
;;;; selvedge-scxml follows, internal record of 2026-11-25):
;;;;
;;;;   - each <data id="x"> is an element <data id="x"> in no namespace, a
;;;;     child of the session's one data model document, and $x is bound to
;;;;     it: its value is its children;
;;;;   - $_event is <_event> with children name, type, sendid, origin,
;;;;     origintype, invokeid and data, bound from the start to an empty
;;;;     <_event/> so a test of it before the first event is false (IRP test
;;;;     319); a <param name="p"> is <data id="p">value</data> under data, a
;;;;     namelist entry x is <data id="x">a copy of $x</data>, <content> is
;;;;     data's own children;
;;;;   - $_name and $_sessionid are elements whose text is the value;
;;;;     $_ioprocessors holds a <processor name="…"><location>…</location>
;;;;     </processor> per Event I/O Processor; none of the four is assignable
;;;;     (SCXML 1.0 §5.10);
;;;;   - <assign location="L" expr="E" type="T" attr="A"> edits the nodes L
;;;;     selects, T one of replacechildren (the default), firstchild,
;;;;     lastchild, previoussibling, nextsibling, replace, delete and
;;;;     addattribute, each one XQuery Update expression, applied atomically
;;;;     by the engine;
;;;;   - In('id') is true when the state id is active (SCXML 1.0 §5.9.1);
;;;;   - a <foreach> item variable holds the item's children when the item is
;;;;     an element (IRP tests 153 and 155), else the item;
;;;;   - inline data keeps its namespace: written inside <scxml> it is in the
;;;;     SCXML namespace unless it says xmlns="".
;;;; The document is built by a computed document constructor, since the
;;;; engine refuses an update to a parsed document (internal record of 2026-11-25 K5 a); inline
;;;; and loaded data are copied into it by the inserts.

(in-package #:cl-xml-vocabularies-scxml)

(defparameter +system-variables+ '("_event" "_name" "_sessionid" "_ioprocessors")
  "The XPath data model's system variables (SCXML 1.0 §5.10): bound by the
   processor, never assignable.")

(defun as-items (value)
  "A value the engine returned, as a list of items."
  (if (listp value) value (list value)))

(defun xquery-prolog (variables)
  (with-output-to-string (s)
    (dolist (v variables)
      (format s "declare variable $~a external;~%" (car v)))))

(defun run-xquery (body variables)
  "Evaluate the XQuery BODY with VARIABLES ((NAME . VALUE) …) bound, its
   pending updates applied; the result as a list. The XQuery Update
   Facility 3.0 is ON for the evaluation's extent (internal record of 2026-11-26): this data
   model's documents are built and its <assign> types done by update
   expressions (XQUF 3.0 §2.4), and the facility's key in the engine's
   EVAL::*LOADED-EXTENSIONS* is pushed only when its system loads — an
   image that loaded it earlier and took the key off (a QT4 suite's
   ENSURE-QT4-OPTIONAL-EXTENSIONS) would parse every one as plain XQuery,
   XPST0003. Bound here, the one door this system's XQuery passes, so no
   suite order or image state decides it; the global value is not changed."
  (let ((eval::*loaded-extensions* (adjoin :xquery-update eval::*loaded-extensions*)))
    (as-items (xq:evaluate-xquery (concatenate 'string (xquery-prolog variables) body)
                                  :environment (eval:make-environment :variables variables)))))

(defun run-xpath (expression variables)
  (let ((*print-pretty* nil))
    (as-items (eval:evaluate-xpath expression :environment (eval:make-environment :variables variables)))))

(defun xpath-true-p (items)
  "An XPath boolean result, as the engine returns it, as a Lisp boolean."
  (and items (not (member (first items) '(nil :false))) t))

;;; ---- In() --------------------------------------------------------------------

(defparameter +functions-namespace-uri+ "http://www.w3.org/2005/xpath-functions")

(defun in-function-name-p (name)
  "Does NAME, a call's function name as the engine's providers are handed it
   (\"L\" or (:QFUNC Q L), Q a prefix or (:URI U); REGISTER-DECLARED-FUNCTION-
   PROVIDER), name In, unprefixed or in the functions namespace?"
  (cond ((stringp name) (string= name "In"))
        ((and (consp name) (eq (first name) :qfunc))
         (let ((q (second name)))
           (and (equal (third name) "In")
                (consp q) (equal (second q) +functions-namespace-uri+))))
        (t nil)))

(defun in-resolver (name arity)
  (if (and (eql arity 1) (in-function-name-p name))
      (values :scxml-in t)
      (values nil nil)))

(defun item-string (item)
  "One XDM item's string value."
  (cond ((nav:node-p item) (nav:string-value item))
        ((eq item t) "true")
        ((member item '(nil :false)) "false")
        ((stringp item) item)
        (t (let ((s (ignore-errors (first (run-xpath "string($i)" (list (cons "i" item)))))))
             (or s (princ-to-string item))))))

(defun in-applier (entry arg-irs env)
  "In(id): is the state ID active in the session being evaluated (SCXML 1.0
   §5.9.1)?"
  (declare (ignore entry))
  (let* ((items (as-items (eval:eval-xpath-ir (first arg-irs) env)))
         (id (if items (item-string (first items)) "")))
    (unless *session*
      (datamodel-error "In() was called outside a running session"))
    (if (session-in-state-p *session* id) t :false)))

(eval:register-extension-function-provider :scxml-in #'in-resolver #'in-applier)

;;; ---- the policy ----------------------------------------------------------------

(defclass xpath-datamodel (datamodel)
  ((document :initarg :document :reader xdm-document)
   (root :initarg :root :reader xdm-root)
   (variables :initform '() :accessor xdm-variables
              :documentation "(ID . ELEMENT) for every variable, in declaration order"))
  (:documentation "The XPath data model: one XDM document per session."))

(defun make-xpath-datamodel ()
  (let* ((document (first (run-xquery "document { <datamodel/> }" '())))
         (root (first (run-xpath "$d/*" (list (cons "d" document))))))
    (make-instance 'xpath-datamodel :document document :root root)))

(defmethod dm-name ((dm xpath-datamodel)) "xpath")

(defun xdm-variable (dm id)
  (cdr (assoc id (xdm-variables dm) :test #'string=)))

(defmethod dm-variable-p ((dm xpath-datamodel) id)
  (and (xdm-variable dm id) t))

(defun set-children (element items)
  (run-xquery "(delete nodes $e/node(), insert nodes $items into $e)"
              (list (cons "e" element) (cons "items" items)))
  element)

(defun bind-variable (dm id element)
  (let ((cell (assoc id (xdm-variables dm) :test #'string=)))
    (if cell
        (setf (cdr cell) element)
        (setf (xdm-variables dm) (append (xdm-variables dm) (list (cons id element)))))
    element))

(defmethod dm-declare ((dm xpath-datamodel) id value)
  (let ((old (xdm-variable dm id)))
    (if old
        (set-children old value)
        (progn
          (run-xquery "insert node element data { attribute id { $name }, $items } as last into $root"
                      (list (cons "name" id) (cons "items" value) (cons "root" (xdm-root dm))))
          (bind-variable dm id (first (last (run-xpath "$root/data[@id = $name]"
                                                       (list (cons "root" (xdm-root dm)) (cons "name" id))))))))))

(defmethod dm-evaluate ((dm xpath-datamodel) expression)
  (handler-case (run-xpath expression (xdm-variables dm))
    (datamodel-error (e) (error e))
    (error (e) (datamodel-error "~a: ~a" expression e))))

(defmethod dm-condition ((dm xpath-datamodel) expression)
  (handler-case (xpath-true-p (run-xpath (format nil "boolean((~a))" expression) (xdm-variables dm)))
    (error (e) (datamodel-error "cond ~a: ~a" expression e))))

(defmethod dm-string ((dm xpath-datamodel) value)
  (format nil "~{~a~^ ~}" (mapcar #'item-string value)))

(defun system-node-p (dm node)
  "Is NODE inside one of the system variables?"
  (let ((systems (loop for name in +system-variables+
                       for element = (xdm-variable dm name)
                       when element collect element)))
    (and systems
         (xpath-true-p (run-xpath "exists($n/ancestor-or-self::node() intersect $s)"
                                  (list (cons "n" node) (cons "s" systems)))))))

(defparameter +assign-updates+
  '(("replacechildren"
     . "for $t in $l return if ($t instance of attribute()) then replace value of node $t with string-join(for $i in $v return string($i), ' ') else (delete nodes $t/node(), insert nodes $v into $t)")
    ("firstchild" . "for $t in $l return insert nodes $v as first into $t")
    ("lastchild" . "for $t in $l return insert nodes $v as last into $t")
    ("previoussibling" . "for $t in $l return insert nodes $v before $t")
    ("nextsibling" . "for $t in $l return insert nodes $v after $t")
    ("replace" . "for $t in $l return replace node $t with $v")
    ("delete" . "for $t in $l return delete node $t")
    ("addattribute" . "for $t in $l return insert node attribute { $a } { string-join(for $i in $v return string($i), ' ') } into $t"))
  "Each <assign> type of the XPath data model as the XQuery Update
   expression that does it: $l the location's nodes, $v the value, $a the
   attribute's name.")

(defmethod dm-assign ((dm xpath-datamodel) location value &key (type "replacechildren") attr)
  (let ((targets (dm-evaluate dm location))
        (update (cdr (assoc type +assign-updates+ :test #'string=))))
    (cond ((null update) (datamodel-error "assign: ~a is not an assign type" type))
          ((null targets) (datamodel-error "assign: ~a selects no node" location))
          ((notevery #'nav:node-p targets) (datamodel-error "assign: ~a is not a location" location))
          ((some (lambda (n) (system-node-p dm n)) targets)
           (datamodel-error "assign: ~a is a system variable" location))
          ((and (string= type "addattribute") (null attr))
           (datamodel-error "assign: addattribute needs attr")))
    (handler-case
        (run-xquery update (list* (cons "l" targets) (cons "v" value)
                                  (and attr (list (cons "a" attr)))))
      (error (e) (datamodel-error "assign to ~a: ~a" location e)))))

(defun make-element (name children &optional attributes)
  "A new element NAME in no namespace, with ATTRIBUTES ((NAME . VALUE) …)
   and CHILDREN, in a document of its own."
  (first (run-xquery "element { $name } { for $a in $atts return attribute { substring-before($a, '=') } { substring-after($a, '=') }, $kids }"
                     (list (cons "name" name)
                           (cons "atts" (loop for (k . v) in attributes collect (format nil "~a=~a" k v)))
                           (cons "kids" children)))))

(defun bind-system (dm name element)
  "The system variable NAME bound to a copy of ELEMENT, replacing its value."
  (let ((old (xdm-variable dm name)))
    (if old
        (run-xquery "replace node $old with $new" (list (cons "old" old) (cons "new" element)))
        (run-xquery "insert node $new as last into $root" (list (cons "new" element) (cons "root" (xdm-root dm)))))
    (bind-variable dm name (first (last (run-xpath (format nil "$root/~a" name) (list (cons "root" (xdm-root dm)))))))))

(defun optional-text (value)
  (if value (list value) '()))

(defmethod dm-bind-event ((dm xpath-datamodel) event)
  (bind-system dm "_event"
               (make-element "_event"
                             (list (make-element "name" (list (event-name event)))
                                   (make-element "type" (list (event-type event)))
                                   (make-element "sendid" (optional-text (event-sendid event)))
                                   (make-element "origin" (optional-text (event-origin event)))
                                   (make-element "origintype" (optional-text (event-origintype event)))
                                   (make-element "invokeid" (optional-text (event-invokeid event)))
                                   (make-element "data" (event-data event))))))

(defmethod dm-bind-system ((dm xpath-datamodel) name value)
  (bind-system dm name
               (if (string= name "_ioprocessors")
                   (make-element name (loop for (processor location) in value
                                            collect (make-element "processor"
                                                                  (list (make-element "location" (list location)))
                                                                  (list (cons "name" processor)))))
                   (make-element name (optional-text value)))))

(defmethod dm-foreach-bind ((dm xpath-datamodel) id item)
  (dm-declare dm id (if (and (nav:node-p item) (eq (nav:node-type item) :element))
                        (run-xpath "$i/node()" (list (cons "i" item)))
                        (list item))))

(defun blank-p (string)
  (string= (string-trim '(#\Space #\Tab #\Newline #\Return) string) ""))

(defmethod dm-inline-value ((dm xpath-datamodel) nodes)
  "Inline content: text alone is one string (none when blank); otherwise the
   element nodes, which an insert copies, and the text that is not blank."
  (let ((items (loop for n in nodes
                     collect (if (eq (nav:node-type n) :element) n (nav:string-value n)))))
    (if (every #'stringp items)
        (let ((text (format nil "~{~a~}" items)))
          (if (blank-p text) '() (list text)))
        (remove-if (lambda (i) (and (stringp i) (blank-p i))) items))))

(defmethod dm-load-text ((dm xpath-datamodel) text)
  (or (ignore-errors (run-xquery "$d/node()" (list (cons "d" (nav:parse-xml text)))))
      (list text)))

(defmethod dm-location-value ((dm xpath-datamodel) id)
  (let ((element (xdm-variable dm id)))
    (unless element (datamodel-error "namelist: no variable ~a" id))
    (list element)))

(defmethod dm-param-value ((dm xpath-datamodel) value)
  "An attribute node is passed as its value, since it cannot be a child."
  (mapcar (lambda (i) (if (and (nav:node-p i) (eq (nav:node-type i) :attribute)) (nav:string-value i) i))
          value))

(defmethod dm-event-payload ((dm xpath-datamodel) namelist params content)
  (append (loop for (name . value) in namelist
                collect (make-element "data" value (list (cons "id" name))))
          (loop for (name . value) in params
                collect (make-element "data" (dm-param-value dm value) (list (cons "id" name))))
          content))

(defmethod dm-snapshot ((dm xpath-datamodel))
  "The declared variables, the system variables left out, serialized in
   declaration order."
  (let ((elements (loop for (id . element) in (xdm-variables dm)
                        unless (member id +system-variables+ :test #'string=)
                          collect element)))
    (if elements
        (first (run-xpath "string-join(for $e in $v return serialize($e), '')"
                          (list (cons "v" elements))))
        "")))
