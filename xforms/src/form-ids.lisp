;;;; xforms/src/form-ids.lisp — which nodes of the instance data hold an
;;;; xsd:ID (NODE-IDS), for the two that ask: an insert's clones and id().
;;;;
;;;; ID(), XForms 1.1 §7.10.3 (internal record of 2026-12-04, decision of 2026-12-04), is at the file's end:
;;;; ELEMENT-IDS. It is the form's own function, not the engine's fn:id, which
;;;; asks a node's is-id property and so its annotation: instance data is judged
;;;; by its schema and never annotated.
;;;;
;;;; AN INSERT'S CLONES (internal record of 2026-12-03, decision of 2026-12-03). XForms 1.1 §10.3: "The
;;;; clones are deep copies of the original nodes except the contents of nodes
;;;; of type xsd:ID are modified to remain as unique values in the instance data
;;;; after the clones are inserted."
;;;;
;;;; WHICH NODES: an attribute named xml:id; a node the type model item
;;;; property or xsi:type makes an xsd:ID, or XForms' own ID, which also
;;;; admits the empty string (XForms 1.1 §5.2.1); a node the model's schema
;;;; gives a type that is, or is derived from, xs:ID (XForms 1.1 §7.10.3,
;;;; §4.3.3). Each is asked of the clone where it now stands, so the binds are
;;;; evaluated afresh: the last rebuild knew nothing of it. A node with no
;;;; content holds no ID and is left as it is.
;;;;
;;;; UNIQUE WHERE: in every instance of every model. Instance data is "the
;;;; values and state of all the instance data nodes associated with a
;;;; particular form" (XForms 1.1 §13).
;;;;
;;;; THE ORIGINAL KEEPS ITS VALUE, so what named it names it still: a bind or
;;;; an id() by the old value, and an IDREF, the clone's own included — the
;;;; text modifies nodes of type xsd:ID and no others.
;;;;
;;;; THE NEW VALUE is the processor's to choose: a-1 for a, or for a-1 the next
;;;; number no node of the form holds.

(in-package #:cl-xml-vocabularies-xforms)

(defparameter +id-types+
  (list (format nil "Q{~a}ID" +xsd-namespace-uri+) (format nil "Q{~a}ID" +xforms-namespace-uri+))
  "xsd:ID, and XForms' own ID, which also admits the empty string (XForms 1.1
   §5.2.1).")

(defun id-type-p (eqname)
  "Is EQNAME, a type's or NIL, xsd:ID, or XForms 1.1 §5.2.1's ID?"
  (and eqname (member eqname +id-types+ :test #'string=) t))

(defun binds-type-ids-p (binds)
  "Does one of BINDS, or a bind nested in one, give the type ID?"
  (some (lambda (b) (or (id-type-p (fm-bind-type b)) (binds-type-ids-p (fm-bind-children b)))) binds))

(defun bound-id-nodes (fm binds context)
  "The nodes BINDS, evaluated in CONTEXT as the instance data stands, give the
   type ID; those of a bind whose expression fails are none, the next rebuild
   being where that is told (XForms 1.1 §4.3.1)."
  (loop for bind in binds
        when (binds-type-ids-p (list bind))
          append (loop for node in (if (fm-bind-nodeset bind)
                                       (handler-case (fm-nodes fm (fm-bind-nodeset bind) context :on-error :probe)
                                         (probe-failed () '()))
                                       (list context))
                       when (id-type-p (fm-bind-type bind)) collect node
                       append (bound-id-nodes fm (fm-bind-children bind) node))))

(defun schema-ids (fm model)
  "(NODE VALUE …) for each node of MODEL's instances its schema gives xs:ID
   values (XSD:JUDGEMENT-IDS), judged as the instance data stands."
  (let ((schema (model-schema fm model)))
    (and schema
         (loop for i in (fm-model-instances model)
               when (fm-instance-document i)
                 append (xsd:judgement-ids (xsd:partial-validate (fm-instance-document i) schema :mode :lax))))))

(defun collapsed (string)
  "STRING as xs:ID's whiteSpace facet, collapse, reads it."
  (cl-ppcre:regex-replace-all "[ \\t\\n\\r]+" (string-trim '(#\Space #\Tab #\Newline #\Return) string) " "))

(defun node-ids (fm node schema-ids typed)
  "The ID values NODE holds, or NIL: SCHEMA-IDS, those the model's schema
   gives it; else its content, when it is an attribute named xml:id, or an ID
   by xsi:type or, TYPED, by the type model item property. The one reading of
   the four ways, for id() (XForms 1.1 §7.10.3) and for an insert's clones
   (XForms 1.1 §10.3)."
  (or schema-ids
      (and (or (and (eq (nav:node-type node) :attribute)
                    (equal (nav:local-name node) "id")
                    (equal (nav:namespace-uri node) "http://www.w3.org/XML/1998/namespace"))
               ;; "not applied to instance nodes that contain child
               ;; elements" (XForms 1.1 §6.1.1), as NODE-TYPES has it
               (and (or typed (id-type-p (xsi-type fm node)))
                    (not (and (eq (nav:node-type node) :element) (element-children node)))))
           (let ((value (collapsed (nav:string-value node))))
             (and (plusp (length value)) (list value))))))

(defun model-id-reader (fm model)
  "A function of a node of MODEL's instances: the ID values it holds
   (NODE-IDS), or NIL, the binds and the schema asked of the instance data as
   it stands."
  (let ((typed (make-hash-table :test 'eq)) (schema (make-hash-table :test 'eq)) (root (default-root model)))
    (when root
      (dolist (n (bound-id-nodes fm (fm-model-binds model) root)) (setf (gethash n typed) t)))
    (loop for (node . ids) in (schema-ids fm model) do (setf (gethash node schema) ids))
    (lambda (node) (node-ids fm node (gethash node schema) (gethash node typed)))))

(defun nodes-ids (nodes reader)
  "(NODE VALUE …) for each of NODES that READER finds an ID in."
  (loop for node in nodes
        for ids = (funcall reader node)
        when ids collect (cons node ids)))

(defun clone-nodes (node)
  "NODE, inserted, with the elements and attributes in it, document order."
  (case (nav:node-type node)
    (:attribute (list node))
    (:element (loop for e in (subtree-elements node) collect e append (nav:attributes e)))))

(defun fresh-id (id taken)
  "An ID made from ID that is not a key of TAKEN: its trailing -N counted on,
   or -1 and on."
  (multiple-value-bind (match groups) (cl-ppcre:scan-to-strings "(?s)^(.*)-([0-9]+)$" id)
    (loop with stem = (if match (aref groups 0) id)
          for n from (if match (1+ (parse-integer (aref groups 1))) 1)
          for candidate = (format nil "~a-~d" stem n)
          unless (gethash candidate taken) return candidate)))

(defun renamed-content (node ids new-ids)
  "NODE's content with each of IDS, the values it holds, given as the one of
   NEW-IDS beside it: the content whole, or the item of a list."
  (let ((content (collapsed (nav:string-value node))))
    (format nil "~{~a~^ ~}"
            (loop for item in (if (equal ids (list content)) ids (cl-ppcre:split " " content))
                  for at = (position item ids :test #'string=)
                  collect (if at (nth at new-ids) item)))))

(defun make-ids-unique (fm inserted)
  "Each ID in INSERTED, the nodes one insert put in the instance data, that
   another node of the form holds is given a value none does (XForms 1.1
   §10.3). The edits are the clones' making, so the batch reports the inserts
   and no value."
  (let* ((model (node-model fm (first inserted)))
         (reader (model-id-reader fm model))
         (clones (remove-duplicates (loop for n in inserted append (clone-nodes n)) :from-end t))
         (mine (nodes-ids clones reader)))
    (when mine
      (let ((held (make-hash-table :test 'equal)) (taken (make-hash-table :test 'equal)))
        (loop for m in (form-model-models fm)
              do (loop for (node . ids) in (nodes-ids (set-difference (instance-nodes m) clones)
                                                      (if (eq m model) reader (model-id-reader fm m)))
                       do (dolist (id ids) (setf (gethash id held) t (gethash id taken) t))))
        ;; a new value is none the clones already hold either
        (loop for (nil . ids) in mine do (dolist (id ids) (setf (gethash id taken) t)))
        (loop for (node . ids) in mine
              for new = (loop for id in ids
                              for mine-now = (if (gethash id held) (fresh-id id taken) id)
                              do (setf (gethash mine-now held) t (gethash mine-now taken) t)
                              collect mine-now)
              unless (equal ids new)
                do (edit-node-value fm node (renamed-content node ids new)))))))

;;; ── id() (XForms 1.1 §7.10.3) ────────────────────────────────────────

(defun document-schema-ids (fm model document)
  "The ID values MODEL's schema gives the nodes of DOCUMENT, an instance's, a
   table of node to values, or NIL without a schema. The judgement revalidation
   keeps is asked, told first of the edits since (REFRESH-SCHEMA-JUDGEMENTS):
   id() is evaluated between an action's edits and at a rebuild, before any
   revalidation."
  (when (model-schema fm model)
    (refresh-schema-judgements fm model)
    (let ((judgement (cdr (assoc document (fm-model-judgements model))))
          (table (make-hash-table :test 'eq)))
      (when judgement
        (loop for (node . ids) in (xsd:judgement-ids judgement) do (setf (gethash node table) ids)))
      table)))

(defun element-ids (fm model element schema)
  "The IDs that name ELEMENT to id(): of its attributes, and of its own
   content, each that holds exactly one ID value and nothing else, as XDM 3.1
   §6.2.4 and §6.3.4 define is-id (a list of two IDs names nothing). SCHEMA is
   DOCUMENT-SCHEMA-IDS'; the type property is the last rebuild's, since a bind
   may itself call id()."
  (flet ((typed-p (node)
           (let ((bind (and model (assigning-bind model node "type"))))
             (and bind (id-type-p (fm-bind-type bind))))))
    (loop for node in (cons element (nav:attributes element))
          for ids = (node-ids fm node (and schema (gethash node schema)) (typed-p node))
          when (and ids (null (rest ids)) (string= (first ids) (collapsed (nav:string-value node))))
            collect (first ids))))
