;;;; predicates.lisp — DSL predicates for :where clauses.
;;;;
;;;; Each predicate is a function-returning operator: takes its
;;;; arguments at expansion time, returns a closure (cursor → boolean)
;;;; that the registry stores in the fix's :where-fn slot.
;;;;
;;;; Convention: predicates read like English in the DSL. Keep the
;;;; argument forms simple and the names noun-leading where possible.
;;;;
;;;;   (has-style \"LDClause\")
;;;;   (text-matches \"^\\d+\\.\")
;;;;   (and (has-style \"LDClause\") (not (text-matches \"^\\d+\\.\")))
;;;;
;;;; Composition uses CL's AND/OR/NOT directly — predicates are
;;;; ordinary functions, so logical composition via (lambda) works.
;;;; We also export AND-PRED, OR-PRED, NOT-PRED for convenience.

(in-package #:cl-xml-vocabularies/transforms)

;;; -----------------------------------------------------------------
;;; Helpers
;;; -----------------------------------------------------------------

(defun cursor-style (cursor)
  "Return CURSOR's paragraph style as a string, or NIL when no
   style is set or the cursor isn't a paragraph. Walks the
   pPr / pStyle structure native to OOXML.

   Handles two shapes for the pStyle element inside pPr's content:
     1. CLOS instance (when the schema resolved a class) — read the
        instance's 'val attribute slot.
     2. Raw s-xml-form (sym attrs-alist) — many simple elements like
        pStyle / keepNext / widowControl use generic types
        (CT_String / CT_OnOff) and fall through to raw s-xml. We
        recognise them by their head symbol's name."
  (when (eq (nav:node-kind cursor) :element)
    (let ((node (nav:cursor-node cursor)))
      (when (typep node 'standard-object)
        (let* ((cls (class-of node))
               (cls-name (and cls (class-name cls)))
               (pkg (and cls-name (symbol-package cls-name))))
          (when (and pkg (string= "CT_P" (symbol-name cls-name)))
            (let* ((content-sym 'xsd:content)
                   (content (and content-sym
                                 (slot-boundp node content-sym)
                                 (slot-value node content-sym)))
                   (ppr (find-if
                          (lambda (c)
                            (and (typep c 'standard-object)
                                 (string= "CT_PPr"
                                          (symbol-name
                                            (class-name (class-of c))))))
                          content)))
              (when ppr
                (let ((ppr-content (and (slot-boundp ppr content-sym)
                                        (slot-value ppr content-sym))))
                  (style-from-ppr-content ppr-content pkg))))))))))

(defun style-from-ppr-content (ppr-content pkg)
  "Find the pStyle entry in PPR-CONTENT (the list of pPr's children)
   and extract its val. Handles both CLOS-instance and raw-s-xml
   shapes — schema-resolution doesn't always produce instances for
   simple-element types."
  (let ((pstyle-entry
          (find-if
            (lambda (c)
              (cond
                ;; CLOS instance — match on class name
                ((typep c 'standard-object)
                 (string= "CT_String"
                          (symbol-name (class-name (class-of c)))))
                ;; Raw s-xml form — match the head symbol's local name
                ((and (consp c) (symbolp (car c)))
                 (string= "pStyle" (symbol-name (car c))))
                (t nil)))
            ppr-content)))
    (when pstyle-entry
      (cond
        ((typep pstyle-entry 'standard-object)
         (let ((val-sym (find-symbol "val" pkg)))
           (and val-sym
                (slot-boundp pstyle-entry val-sym)
                (slot-value pstyle-entry val-sym))))
        ;; Raw s-xml: (head ((sym . val) ...) ...) — find val attr
        ((consp pstyle-entry)
         (let* ((attrs (and (consp (cdr pstyle-entry))
                            (cadr pstyle-entry))))
           (when (listp attrs)
             (cdr (assoc "val" attrs
                         :key (lambda (k)
                                (cond ((symbolp k) (symbol-name k))
                                      ((stringp k) k)
                                      (t (princ-to-string k))))
                         :test #'string=)))))))))

;;; -----------------------------------------------------------------
;;; Predicate constructors — return (cursor → boolean)
;;; -----------------------------------------------------------------

(defun has-style (&rest style-names)
  "Predicate: cursor's element has one of STYLE-NAMES as its
   paragraph style (w:pStyle/@w:val). Style names match
   case-sensitively.

   Example:
     (has-style \"LDClause\" \"LDClauseHeading\")"
  (lambda (cursor)
    (let ((s (cursor-style cursor)))
      (and s (member s style-names :test #'string=)))))

(defun has-no-style ()
  "Predicate: cursor's element has no paragraph style set."
  (lambda (cursor)
    (null (cursor-style cursor))))

(defun text-matches (pattern)
  "Predicate: cursor's text content matches PATTERN (a CL-PPCRE
   regex string). Matching uses cl-ppcre:scan, so partial matches
   succeed; anchor with ^ / $ for full-text equality.

   Example:
     (text-matches \"^Unit \\\\d+\")"
  (let ((scanner (cl-ppcre:create-scanner pattern)))
    (lambda (cursor)
      (let ((text (nav:text cursor)))
        (and text (cl-ppcre:scan scanner text))))))

(defun text-starts-with (prefix &key ignore-case-p)
  "Predicate: cursor's text (trimmed of leading whitespace) starts
   with PREFIX. Useful for matching paragraphs by their visible
   leading text — e.g. (text-starts-with \"Schedule \") for
   Schedule N headings.

   :IGNORE-CASE-P (default NIL) — case-insensitive match."
  (lambda (cursor)
    (let* ((raw (nav:text cursor))
           (text (and raw (string-left-trim '(#\Space #\Tab #\Newline #\Return)
                                             raw))))
      (and text
           (>= (length text) (length prefix))
           (let ((slice (subseq text 0 (length prefix))))
             (if ignore-case-p
                 (string-equal slice prefix)
                 (string= slice prefix)))))))

(defun style-name-contains (substring &key ignore-case-p)
  "Predicate: cursor's paragraph style ID contains SUBSTRING.
   Useful for matching across multiple style variants — e.g.
   (style-name-contains \"ClauseHeading\") catches
   LDClauseHeading, EDMOS61ClauseHeading, EDMOS61SubclauseHeading."
  (lambda (cursor)
    (let ((style (cursor-style cursor)))
      (and style
           (if ignore-case-p
               (search substring style :test #'char-equal)
               (search substring style))))))

(defun has-direct-pPr-child (local-name)
  "Predicate: cursor's paragraph (CT_P) has its own pPr containing
   a direct child element named LOCAL-NAME (e.g. \"numPr\", \"ind\",
   \"tabs\"). Useful for finding donor paragraphs whose pPr declares
   a property the target needs to inherit — e.g. selecting the first
   LDClauseHeading paragraph with a direct <w:numPr> as a clone-source
   donor."
  (lambda (cursor)
    (let ((node (nav:cursor-node cursor)))
      (when (and (typep node 'standard-object)
                 (string= "CT_P" (symbol-name (class-name (class-of node)))))
        (let* ((content-sym 'xsd:content)
               (content (and (slot-boundp node content-sym)
                             (slot-value node content-sym)))
               (ppr (find-if
                      (lambda (c)
                        (and (typep c 'standard-object)
                             (string= "CT_PPr"
                                      (symbol-name (class-name (class-of c))))))
                      content)))
          (when ppr
            (let ((ppr-content (and (slot-boundp ppr content-sym)
                                    (slot-value ppr content-sym))))
              (some (lambda (c)
                      (and (typep c 'standard-object)
                           (string= local-name
                                    (or (cl-xml-vocabularies/xsd::lookup-parsed-element-name c)
                                        ""))))
                    ppr-content))))))))

(defun has-direct-numPr ()
  "Predicate: cursor's paragraph has a direct <w:numPr> in its pPr
   (auto-numbering NOT inherited from style — overridden / declared
   on the paragraph itself). Specialisation of HAS-DIRECT-PPR-CHILD
   for the common donor-selection use case."
  (has-direct-pPr-child "numPr"))

(defun has-numPr-matching (&key numId ilvl)
  "Predicate: cursor's paragraph has a direct <w:numPr> whose numId
   and/or ilvl match the supplied values. Either or both may be
   supplied; supplied values match by string=. Useful for picking a
   donor that uses a specific numbering counter rather than just any
   auto-numbered paragraph (e.g. donor for Schedule 8's local
   counter has numId=\"10\" ilvl=\"1\", not the document-wide
   numId=\"23\" used by Schedules 4-7)."
  (lambda (cursor)
    (let ((node (nav:cursor-node cursor)))
      (when (and (typep node 'standard-object)
                 (string= "CT_P" (symbol-name (class-name (class-of node)))))
        (let* ((pkg (symbol-package (class-name (class-of node))))
               (content-sym 'xsd:content)
               (content (and (slot-boundp node content-sym)
                             (slot-value node content-sym)))
               (ppr (find-if
                      (lambda (c)
                        (and (typep c 'standard-object)
                             (string= "CT_PPr"
                                      (symbol-name (class-name (class-of c))))))
                      content)))
          (when ppr
            (let* ((ppr-content (and (slot-boundp ppr content-sym)
                                     (slot-value ppr content-sym)))
                   (numpr (find-if
                            (lambda (c)
                              (and (typep c 'standard-object)
                                   (string= "numPr"
                                            (or (cl-xml-vocabularies/xsd::lookup-parsed-element-name c)
                                                ""))))
                            ppr-content)))
              (when numpr
                (let* ((np-content (and (slot-boundp numpr content-sym)
                                        (slot-value numpr content-sym)))
                       (val-sym (find-symbol "val" pkg))
                       (numId-child
                         (find-if
                           (lambda (c)
                             (and (typep c 'standard-object)
                                  (string= "numId"
                                           (or (cl-xml-vocabularies/xsd::lookup-parsed-element-name c)
                                               ""))))
                           np-content))
                       (ilvl-child
                         (find-if
                           (lambda (c)
                             (and (typep c 'standard-object)
                                  (string= "ilvl"
                                           (or (cl-xml-vocabularies/xsd::lookup-parsed-element-name c)
                                               ""))))
                           np-content))
                       (numId-val (and numId-child
                                       (slot-boundp numId-child val-sym)
                                       (slot-value numId-child val-sym)))
                       (ilvl-val  (and ilvl-child
                                       (slot-boundp ilvl-child val-sym)
                                       (slot-value ilvl-child val-sym))))
                  (and (or (null numId)
                           (and numId-val (string= numId-val numId)))
                       (or (null ilvl)
                           (and ilvl-val (string= ilvl-val ilvl)))))))))))))

(defun text-equals (string &key ignore-case-p trim-whitespace-p)
  "Predicate: cursor's text content exactly equals STRING.

   :IGNORE-CASE-P (default NIL) — string-equal vs string=.
   :TRIM-WHITESPACE-P (default NIL) — trim leading/trailing
   whitespace before comparison."
  (lambda (cursor)
    (let* ((raw (nav:text cursor))
           (text (cond
                   ((null raw) nil)
                   (trim-whitespace-p
                    (string-trim '(#\Space #\Tab #\Newline #\Return) raw))
                   (t raw))))
      (and text
           (if ignore-case-p
               (string-equal text string)
               (string= text string))))))

(defun has-attribute (slot-designator)
  "Predicate: cursor's element has a non-NIL value in the slot
   named by SLOT-DESIGNATOR (symbol or local-name string). Used
   to query whether an attribute is set without caring about
   value."
  (lambda (cursor)
    (let* ((node (nav:cursor-node cursor)))
      (when (and (eq (nav:node-kind cursor) :element)
                 (typep node 'standard-object))
        (let* ((cls (class-of node))
               (slot (find-attribute-slot cls slot-designator)))
          (and slot
               (slot-boundp node (closer-mop:slot-definition-name slot))
               (slot-value node (closer-mop:slot-definition-name slot))))))))

(defun attribute-equals (slot-designator value &key ignore-case-p)
  "Predicate: the named attribute slot equals VALUE.
   String comparison; :IGNORE-CASE-P switches to STRING-EQUAL."
  (lambda (cursor)
    (let* ((node (nav:cursor-node cursor)))
      (when (and (eq (nav:node-kind cursor) :element)
                 (typep node 'standard-object))
        (let* ((cls (class-of node))
               (slot (find-attribute-slot cls slot-designator)))
          (and slot
               (slot-boundp node (closer-mop:slot-definition-name slot))
               (let ((actual (slot-value node
                                         (closer-mop:slot-definition-name
                                           slot))))
                 (and actual
                      (if ignore-case-p
                          (string-equal actual value)
                          (string= actual value))))))))))

(defun descendant-matches (pred)
  "Predicate: any descendant of CURSOR satisfies PRED. Useful for
   predicates that scan into structure rather than checking the
   cursor's own node."
  (lambda (cursor)
    (let ((found nil))
      (nav:descendants-do cursor
                          (lambda (k)
                            (when (funcall pred k)
                              (setf found t)
                              :stop)))
      found)))

(defun find-attribute-slot (class designator)
  "Look up the slot definition in CLASS named by DESIGNATOR (a
   symbol or local-name string)."
  (let ((slots (nav:navigator-attribute-slots class)))
    (cond
      ((symbolp designator)
       (find designator slots :key #'closer-mop:slot-definition-name))
      ((stringp designator)
       (find designator slots
             :key (lambda (s)
                    (symbol-name (closer-mop:slot-definition-name s)))
             :test #'string=))
      (t nil))))

;;; -----------------------------------------------------------------
;;; Style-level helpers and predicates
;;; -----------------------------------------------------------------

(defun find-child-by-parsed-name (instance local-name)
  "Find the first child of INSTANCE's content slot whose parsed
   element-name matches LOCAL-NAME. Uses the parsed-element-name
   map populated at parse time (see cl-xml-vocabularies/xsd
   record-parsed-element-name).

   This is the schema-aware element lookup: distinguishes
   children that share a class but differ in their declared
   element-name (CT_String for both 'name' and 'basedOn'; CT_OnOff
   for keepNext/widowControl/qFormat; CT_DecimalNumber for
   uiPriority/outlineLvl/ilvl)."
  (when (and (typep instance 'standard-object)
             (typep (class-of instance) 'cl-xml-vocabularies/xsd:xsd-complex-class))
    (let* ((cls (class-of instance))
            (sym (class-name cls))
            (pkg (and sym (symbol-package sym)))
            (content-sym (and pkg 'xsd:content)))
      (when (and content-sym
                 (find content-sym (closer-mop:class-slots cls)
                       :key #'closer-mop:slot-definition-name)
                 (slot-boundp instance content-sym))
        (find-if (lambda (c)
                   (and (typep c 'standard-object)
                        (equal local-name
                               (cl-xml-vocabularies/xsd::lookup-parsed-element-name c))))
                 (slot-value instance content-sym))))))

(defun style-instance-id (cursor)
  "Return the styleId of the CT_Style at CURSOR, or NIL when CURSOR
   isn't on a CT_Style."
  (when (eq (nav:node-kind cursor) :element)
    (let* ((node (nav:cursor-node cursor))
           (cls (class-of node))
           (cls-name (class-name cls)))
      (when (and cls-name (string= "CT_Style" (symbol-name cls-name)))
        (let ((styleId-sym (find-symbol "styleId" (symbol-package cls-name))))
          (and styleId-sym
               (slot-boundp node styleId-sym)
               (slot-value node styleId-sym)))))))

(defun has-style-id-p (cursor &rest style-ids)
  "Helper predicate: cursor is on a CT_Style whose styleId is one
   of STYLE-IDS. Used internally by STYLE-NAMED."
  (let ((id (style-instance-id cursor)))
    (and id (member id style-ids :test #'string=))))

(defun style-named (&rest style-ids)
  "Predicate: cursor is on a CT_Style whose styleId attribute equals
   one of STYLE-IDS. Predicate constructor returns a closure
   (cursor → boolean) suitable for the :where clause of a style-
   level fix.

   Example:
     (style-named \"LDP2i\" \"LDP3A\")"
  (lambda (cursor) (apply #'has-style-id-p cursor style-ids)))

(defun abstract-num-instance-id (cursor)
  "Return the abstractNumId of the CT_AbstractNum at CURSOR (as a
   string), or NIL when CURSOR isn't on a CT_AbstractNum. The
   numbering-part analogue of STYLE-INSTANCE-ID."
  (when (eq (nav:node-kind cursor) :element)
    (let* ((node (nav:cursor-node cursor))
           (cls-name (class-name (class-of node))))
      (when (string= "CT_AbstractNum" (symbol-name cls-name))
        (let ((id-sym (find-symbol "abstractNumId" (symbol-package cls-name))))
          (and id-sym
               (slot-boundp node id-sym)
               (princ-to-string (slot-value node id-sym))))))))

(defun abstract-num-named (&rest abstract-num-ids)
  "Predicate: cursor is on a CT_AbstractNum whose abstractNumId equals
   one of ABSTRACT-NUM-IDS (strings). Matches only in the numbering
   part — a fix using this predicate no-ops over document/styles.

   Example:
     (abstract-num-named \"21\")"
  (lambda (cursor)
    (let ((id (abstract-num-instance-id cursor)))
      (and id (member id abstract-num-ids :test #'string=)))))

(defun style-based-on-value (cursor)
  "Return the value of CT_Style's basedOn child (a string), or NIL.
   The basedOn element is a CT_String; its val attribute gives the
   parent style's styleId."
  (let ((node (nav:cursor-node cursor))
        (basedOn (find-child-by-parsed-name (nav:cursor-node cursor)
                                            "basedOn")))
    (declare (ignore node))
    (when basedOn
      (let* ((cls (class-of basedOn))
             (sym (class-name cls))
             (pkg (and sym (symbol-package sym)))
             (val-sym (and pkg (find-symbol "val" pkg))))
        (and val-sym
             (slot-boundp basedOn val-sym)
             (slot-value basedOn val-sym))))))

(defun style-based-on (parent-id)
  "Predicate: cursor is on a CT_Style whose basedOn child references
   PARENT-ID (case-sensitive string match)."
  (lambda (cursor)
    (let ((b (style-based-on-value cursor)))
      (and b (string= b parent-id)))))

;;; -----------------------------------------------------------------
;;; Convenience composition
;;; -----------------------------------------------------------------

(defun and-pred (&rest preds)
  "Combine predicates: returns a predicate that's true iff every
   PRED returns true. Convenience for (lambda (c) (and (p1 c) (p2 c)))."
  (lambda (cursor)
    (every (lambda (p) (funcall p cursor)) preds)))

(defun or-pred (&rest preds)
  "Combine predicates: returns a predicate that's true iff any
   PRED returns true."
  (lambda (cursor)
    (some (lambda (p) (funcall p cursor)) preds)))

(defun not-pred (pred)
  "Negate a predicate."
  (lambda (cursor)
    (not (funcall pred cursor))))
