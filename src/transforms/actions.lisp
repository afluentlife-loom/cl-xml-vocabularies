;;;; actions.lisp — DSL actions for :action clauses.
;;;;
;;;; Same shape as predicates: each is a function-returning operator,
;;;; producing a closure (cursor → result) the registry stores in
;;;; the fix's :action-fn slot.
;;;;
;;;; Actions can:
;;;;   - Mutate via the navigator's typed mutation operators
;;;;     (publishing structural / attribute / text events for
;;;;     dependent maps to invalidate).
;;;;   - Record review items rather than mutating (when the fix is
;;;;     a survey/audit producing manual-review work for humans).
;;;;
;;;; Each action returns a value used by the run-fix loop for
;;;; reporting: typically a record describing what was done, or NIL
;;;; for nothing.

(in-package #:cl-xml-vocabularies/transforms)

;;; -----------------------------------------------------------------
;;; Mutating actions — publish events via nav: operators
;;; -----------------------------------------------------------------

(defun set-style (new-style)
  "Action: set CURSOR's paragraph style to NEW-STYLE. Replaces the
   existing pStyle on CT_PPr; creates one if absent.

   Returns a record (:set-style :before old :after new) describing
   the change, or NIL if no change was needed (cursor wasn't a
   paragraph or new style equals old)."
  (lambda (cursor)
    (let ((current (cursor-style cursor)))
      (cond
        ((null current)
         (set-style-on-bare-paragraph cursor new-style)
         `(:set-style :before nil :after ,new-style))
        ((string= current new-style)
         nil)
        (t
         (set-style-on-paragraph cursor new-style)
         `(:set-style :before ,current :after ,new-style))))))

(defun seq-actions (&rest action-fns)
  "Combinator: run ACTION-FNS (each a cursor → record function, as
   returned by set-style/ensure-pagination/etc.) against the SAME
   cursor, in order. Returns a record (:seq r1 r2 …) collecting the
   non-NIL sub-records, or NIL if every sub-action was a no-op.

   Used when one matched node needs more than one mutation — e.g. a
   heading-consolidation restyle that must ALSO carry over the source
   style's pagination (set-style + ensure-pagination)."
  (lambda (cursor)
    (let ((records (loop for fn in action-fns
                         for r = (funcall fn cursor)
                         when r collect r)))
      (when records `(:seq ,@records)))))

(defun set-style-on-paragraph (cursor new-style)
  "Helper: mutate the existing pStyle slot value on CURSOR's
   pPr/pStyle. Walks the structure to find the val attribute slot
   and uses set-attribute (which publishes the attribute event).

   We bump *attribute-version* AND *structural-version* via
   set-attribute → bump-attribute. The pStyle val is technically an
   attribute value change; it's classified as :attribute in our
   taxonomy."
  (let* ((node (nav:cursor-node cursor))
         (cls (class-of node))
         (pkg (symbol-package (class-name cls)))
         (content-sym 'xsd:content)
         (content (slot-value node content-sym))
         (ppr (find-if
                 (lambda (c)
                   (and (typep c 'standard-object)
                        (string= "CT_PPr"
                                 (symbol-name (class-name (class-of c))))))
                 content))
         (ppr-content (slot-value ppr content-sym))
         (pstyle (find-if
                    (lambda (c)
                      (and (typep c 'standard-object)
                           (string= "CT_String"
                                    (symbol-name (class-name (class-of c))))))
                    ppr-content))
         (val-sym (find-symbol "val" pkg)))
    (when (and pstyle val-sym)
      (let ((cl-xml-vocabularies/xsd:*skip-slot-validation* t))
        (setf (slot-value pstyle val-sym) new-style))
      (nav:bump-attribute))))

(defun set-style-on-bare-paragraph (cursor new-style)
  "Helper: CURSOR is a paragraph with no pStyle (possibly no pPr at
   all — e.g. a schedule block, pasted in with no
   styles whatsoever, 2026-06-11). Constructs the pPr if needed and
   prepends a fresh pStyle: pStyle is the FIRST element of the CT_PPr
   schema sequence, so prepending is the schema-correct position."
  (let ((node (nav:cursor-node cursor)))
    (when (and (typep node 'standard-object)
               (string= "CT_P" (symbol-name (class-name (class-of node)))))
      (let* ((pkg (symbol-package (class-name (class-of node))))
             (content-sym 'xsd:content)
             (val-sym (find-symbol "val" pkg))
             (cl-xml-vocabularies/xsd:*skip-slot-validation* t)
             (ppr (ensure-ppr-on-paragraph node))
             (pstyle-class (find-class (find-symbol "CT_String" pkg)))
             (new-pstyle (make-instance pstyle-class)))
        (cl-xml-vocabularies/xsd::record-parsed-element-name
          new-pstyle "pStyle")
        (setf (slot-value new-pstyle val-sym) new-style)
        (setf (slot-value ppr content-sym)
              (cons new-pstyle
                    (and (slot-boundp ppr content-sym)
                         (slot-value ppr content-sym))))
        (nav:bump-structural)
        t))))

(defun set-text (new-text)
  "Action: replace CURSOR's text content with NEW-TEXT. For a
   paragraph cursor, replaces all run/text content with a single
   run containing NEW-TEXT. For a text-node cursor, replaces the
   string in place via nav:set-text.

   Returns a record (:set-text :before old :after new)."
  (lambda (cursor)
    (let ((before (nav:text cursor)))
      (cond
        ((eq (nav:node-kind cursor) :text)
         (nav:set-text cursor new-text)
         `(:set-text :before ,before :after ,new-text))
        ((eq (nav:node-kind cursor) :element)
         ;; For paragraph-like elements: replace content with one run.
         ;; Reuses replace-paragraph-text-via-runs below.
         (replace-paragraph-text-via-runs cursor new-text)
         `(:set-text :before ,before :after ,new-text))
        (t nil)))))

(defun replace-paragraph-text-via-runs (cursor new-text)
  "Replace CURSOR's paragraph runs with a single text-only CT_R
   carrying NEW-TEXT.

   Preserves pPr and the FIRST existing run's rPr — the new run
   gets a deep-cloned rPr from the leading run so subsequent
   mutations don't bleed across paragraphs that originally shared
   the same rPr instance. Matches Word's authoring policy: when a
   single cell's content is retyped, the first run's formatting
   wins."
  (let* ((node (nav:cursor-node cursor))
         (cls (class-of node))
         (pkg (symbol-package (class-name cls)))
         (content-sym 'xsd:content)
         (content (slot-value node content-sym))
         (ppr (find-if
                 (lambda (c)
                   (and (typep c 'standard-object)
                        (string= "CT_PPr"
                                 (symbol-name (class-name (class-of c))))))
                 content))
         (first-r (find-if
                    (lambda (c)
                      (and (typep c 'standard-object)
                           (string= "CT_R"
                                    (symbol-name (class-name (class-of c))))))
                    content))
         (first-r-children (and first-r (slot-value first-r content-sym)))
         (first-rpr (find-if
                      (lambda (c)
                        (and (typep c 'standard-object)
                             (string= "CT_RPr"
                                      (symbol-name (class-name (class-of c))))))
                      first-r-children))
         (new-r (make-instance (find-class (find-symbol "CT_R" pkg))))
         (new-t (make-instance (find-class (find-symbol "CT_Text" pkg))))
         (sc-sym 'xsd:simple-content)
         (cl-xml-vocabularies/xsd:*skip-slot-validation* t)
         (rpr-clone (and first-rpr (deep-clone-clos-instance first-rpr))))
    (setf (slot-value new-t sc-sym) new-text)
    (setf (slot-value new-r content-sym)
          (if rpr-clone (list rpr-clone new-t) (list new-t)))
    (setf (slot-value node content-sym)
          (if ppr (list ppr new-r) (list new-r)))
    (nav:bump-structural)
    (nav:bump-text)))

(defun replace-text (pattern replacement)
  "Action: regex-substitute PATTERN with REPLACEMENT in CURSOR's
   text content. Useful for pattern-driven typo fixes. Returns
   (:replace-text :pattern p :before old :after new) when the
   substitution produced a change, NIL otherwise."
  (let ((scanner (cl-ppcre:create-scanner pattern)))
    (lambda (cursor)
      (let ((before (nav:text cursor)))
        (when before
          (multiple-value-bind (after changed-p)
              (cl-ppcre:regex-replace-all scanner before replacement)
            (when changed-p
              (replace-paragraph-text-via-runs cursor after)
              `(:replace-text :pattern ,pattern
                              :before ,before
                              :after ,after))))))))

(defun set-attribute (slot-designator value)
  "Action: set CURSOR's element's attribute named by SLOT-DESIGNATOR
   (symbol or local-name string) to VALUE. Direct wrapper around
   nav:set-attribute."
  (lambda (cursor)
    (let ((before (let* ((node (nav:cursor-node cursor))
                         (slot (find-attribute-slot (class-of node)
                                                    slot-designator)))
                    (and slot
                         (slot-boundp node (closer-mop:slot-definition-name slot))
                         (slot-value node (closer-mop:slot-definition-name slot))))))
      (nav:set-attribute cursor slot-designator value)
      `(:set-attribute :slot ,slot-designator
                       :before ,before
                       :after ,value))))

;;; -----------------------------------------------------------------
;;; Style-level actions — modify CT_Style's pPr/outlineLvl etc.
;;; -----------------------------------------------------------------

(defun ensure-ppr-on-style (style-instance)
  "Ensure STYLE-INSTANCE has a pPr (CT_PPrGeneral) child; return it.
   If one exists, return it; otherwise construct a fresh empty one
   and append it. The new instance is recorded in the parsed-name
   map so it serialises as <w:pPr>."
  (or (find-child-by-parsed-name style-instance "pPr")
      (let* ((cls (class-of style-instance))
             (sym (class-name cls))
             (pkg (symbol-package sym))
             (content-sym 'xsd:content)
             (ppr-class (find-class (find-symbol "CT_PPrGeneral" pkg)))
             (new-ppr (make-instance ppr-class))
             (cl-xml-vocabularies/xsd:*skip-slot-validation* t))
        ;; Mark the new instance with its element-name for serialisation.
        (cl-xml-vocabularies/xsd::record-parsed-element-name new-ppr "pPr")
        ;; Initialise content slot (else slot-unbound on read).
        (setf (slot-value new-ppr content-sym) nil)
        ;; Append to the style's content list.
        (let ((existing (and (slot-boundp style-instance content-sym)
                             (slot-value style-instance content-sym))))
          (setf (slot-value style-instance content-sym)
                (append existing (list new-ppr))))
        (nav:bump-structural)
        new-ppr)))

(defun set-outline-level (level)
  "Action: set the outlineLvl on a CT_Style cursor's pPr to LEVEL.
   LEVEL may be:
     - an integer 0..8 (a heading level — appears in outline at that depth)
     - 9 or :body (excluded from outline; conventional 'body text' marker)
     - :none (remove the outlineLvl element entirely; falls back to
       inherited or default outline behaviour)

   Returns a record (:set-outline-level :before old :after new) or
   NIL when nothing changed.

   Bumps *structural-version* (the pPr / outlineLvl child structure
   may grow or shrink) AND *attribute-version* (existing val changes)."
  (lambda (cursor)
    (unless (eq (nav:node-kind cursor) :element)
      (return-from set-outline-level nil))
    (let* ((style (nav:cursor-node cursor))
           (cls (class-of style))
           (cls-name (class-name cls)))
      (unless (string= "CT_Style" (symbol-name cls-name))
        (error "set-outline-level: cursor must be on a CT_Style, not ~A"
               cls-name))
      (let* ((pkg (symbol-package cls-name))
             (val-sym (find-symbol "val" pkg))
             (content-sym 'xsd:content)
             (target-val (case level
                           (:none nil)
                           (:body "9")
                           (otherwise (princ-to-string level))))
             (ppr (ensure-ppr-on-style style))
             (existing (find-child-by-parsed-name ppr "outlineLvl"))
             (cl-xml-vocabularies/xsd:*skip-slot-validation* t))
        (cond
          ;; Remove the outlineLvl element entirely
          ((eq level :none)
           (when existing
             (let ((ppr-content (slot-value ppr content-sym))
                   (before (and (slot-boundp existing val-sym)
                                (slot-value existing val-sym))))
               (setf (slot-value ppr content-sym)
                     (remove existing ppr-content :test #'eq))
               (nav:bump-structural)
               `(:set-outline-level :before ,before :after :none))))
          ;; Existing outlineLvl — mutate val
          (existing
           (let ((before (and (slot-boundp existing val-sym)
                              (slot-value existing val-sym))))
             (cond
               ((equal before target-val) nil)
               (t
                (setf (slot-value existing val-sym) target-val)
                (nav:bump-attribute)
                `(:set-outline-level :before ,before :after ,target-val)))))
          ;; No existing outlineLvl — construct one
          (t
           (let* ((dn-class (find-class (find-symbol "CT_DecimalNumber" pkg)))
                  (new-ol (make-instance dn-class)))
             (cl-xml-vocabularies/xsd::record-parsed-element-name
               new-ol "outlineLvl")
             (setf (slot-value new-ol val-sym) target-val)
             ;; Append to pPr's content (initialise if unbound)
             (let ((existing-content (and (slot-boundp ppr content-sym)
                                          (slot-value ppr content-sym))))
               (setf (slot-value ppr content-sym)
                     (append existing-content (list new-ol))))
             (nav:bump-structural)
             `(:set-outline-level :before nil :after ,target-val))))))))

;;; -----------------------------------------------------------------
;;; Style-level basedOn modification (heading-lineage rewires)
;;; -----------------------------------------------------------------
;;;
;;; Word's Navigation Pane filters by style LINEAGE — a paragraph
;;; appears in the outline only if its style's basedOn chain reaches
;;; one of the built-in Heading 1..9 styles. SET-STYLE-BASED-ON
;;; rewires a CT_Style's <w:basedOn>/@w:val in place, putting the
;;; style into the desired heading lineage without renaming or
;;; cloning. Companion to clone-style-as for the case where the
;;; existing style name is fine and we just need to fix its lineage.

(defun set-style-based-on (parent-id)
  "Action: set the <w:basedOn>/@w:val of CURSOR's CT_Style to
   PARENT-ID. Constructs a <w:basedOn> child if none exists.
   PARENT-ID may be NIL to remove the basedOn element entirely
   (the style becomes a root, no inheritance).

   Returns (:set-style-based-on :before old :after new) or NIL when
   nothing changed.

   Operates on CT_Style cursors only. Bumps *attribute-version*
   for in-place val mutation; *structural-version* when a basedOn
   child is added or removed."
  (lambda (cursor)
    (unless (eq (nav:node-kind cursor) :element)
      (return-from set-style-based-on nil))
    (let* ((style (nav:cursor-node cursor))
           (cls (and (typep style 'standard-object) (class-of style))))
      (unless (and cls (string= "CT_Style" (symbol-name (class-name cls))))
        (return-from set-style-based-on nil))
      (let* ((pkg (symbol-package (class-name cls)))
             (val-sym (find-symbol "val" pkg))
             (content-sym 'xsd:content)
             (existing (find-child-by-parsed-name style "basedOn"))
             (cl-xml-vocabularies/xsd:*skip-slot-validation* t))
        (cond
          ;; Remove the basedOn element entirely.
          ((null parent-id)
           (when existing
             (let ((before (and val-sym (slot-boundp existing val-sym)
                                (slot-value existing val-sym))))
               (setf (slot-value style content-sym)
                     (remove existing (slot-value style content-sym) :test #'eq))
               (nav:bump-structural)
               `(:set-style-based-on :before ,before :after nil))))
          ;; Existing basedOn — mutate val.
          (existing
           (let ((before (and val-sym (slot-boundp existing val-sym)
                              (slot-value existing val-sym))))
             (cond
               ((equal before parent-id) nil)
               (t
                (setf (slot-value existing val-sym) parent-id)
                (nav:bump-attribute)
                `(:set-style-based-on :before ,before :after ,parent-id)))))
          ;; No existing basedOn — construct one (CT_String).
          (t
           (let* ((str-class (find-class (find-symbol "CT_String" pkg)))
                  (new-bo (make-instance str-class)))
             (cl-xml-vocabularies/xsd::record-parsed-element-name
               new-bo "basedOn")
             (setf (slot-value new-bo val-sym) parent-id)
             ;; Insert before pPr so the children stay in OOXML's
             ;; conventional order (name, aliases, basedOn, next, link,
             ;; …, pPr, rPr). If pPr is absent, append.
             (let* ((kids (and (slot-boundp style content-sym)
                               (slot-value style content-sym)))
                    (ppr-pos
                      (position-if
                        (lambda (c)
                          (and (typep c 'standard-object)
                               (string= "pPr"
                                        (or (cl-xml-vocabularies/xsd::lookup-parsed-element-name c)
                                            ""))))
                        kids))
                    (new-kids
                      (cond
                        (ppr-pos
                         (append (subseq kids 0 ppr-pos)
                                 (list new-bo)
                                 (subseq kids ppr-pos)))
                        (t (append kids (list new-bo))))))
               (setf (slot-value style content-sym) new-kids))
             (nav:bump-structural)
             `(:set-style-based-on :before nil :after ,parent-id))))))))

;;; -----------------------------------------------------------------
;;; Style-level numPr stripping (decouple numbering from style)
;;; -----------------------------------------------------------------
;;;
;;; Architectural choice: numbering belongs at the paragraph level,
;;; not the style level. Style = visual specification (font, color,
;;; spacing, indentation); paragraph = structural specification
;;; (numbering, outline level). This decoupling makes numbering's
;;; source unambiguous (always paragraph's own pPr) and eliminates
;;; Word-UI confusion where 'apply style' silently auto-numbers via
;;; inheritance.
;;;
;;; Strip-style-numpr is the action that enforces the decoupling:
;;; remove <w:numPr> from a CT_Style's pPr. Companion to
;;; set-direct-numpr (which injects paragraph-level numPr in the
;;; same act).

(defun strip-style-numpr ()
  "Action: remove the <w:numPr> child (if any) from CURSOR's
   CT_Style's pPr. Returns (:strip-style-numpr :had-numpr T) when
   a numPr was found and removed; NIL when there was none.
   Operates on CT_Style cursors only."
  (lambda (cursor)
    (unless (eq (nav:node-kind cursor) :element)
      (return-from strip-style-numpr nil))
    (let* ((style (nav:cursor-node cursor))
           (cls (and (typep style 'standard-object) (class-of style))))
      (unless (and cls (string= "CT_Style" (symbol-name (class-name cls))))
        (return-from strip-style-numpr nil))
      (let* ((content-sym 'xsd:content)
             (ppr (find-child-by-parsed-name style "pPr")))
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
              (let ((cl-xml-vocabularies/xsd:*skip-slot-validation* t))
                (setf (slot-value ppr content-sym)
                      (remove numpr ppr-content :test #'eq)))
              (nav:bump-structural)
              `(:strip-style-numpr :had-numpr t))))))))

;;; -----------------------------------------------------------------
;;; Paragraph-level outline override
;;; -----------------------------------------------------------------
;;;
;;; Where the style assignment carries one signal (LDClauseHeading →
;;; level 3) but the visible inline numbering carries a stronger
;;; signal (1.1.x → level 4 or deeper), the per-paragraph override
;;; lets the visible-author-intent take precedence without needing
;;; to define new styles or re-author the document.
;;;
;;; The principle: visibility-to-human-eyes is the strongest signal
;;; of authoring intent. Style assignments are invisible until
;;; clicked; the inline number prefix is what the eye reads. When
;;; they disagree, prefer the visible one.

(defun ensure-ppr-on-paragraph (paragraph-instance)
  "Ensure PARAGRAPH-INSTANCE (a CT_P) has a pPr (CT_PPr) child;
   return it. If one exists, return it; otherwise construct an
   empty CT_PPr and prepend to content (pPr conventionally first
   in OOXML's CT_P content). The fresh instance is recorded in
   the parsed-name map so it serialises as <w:pPr>."
  (or (find-child-by-parsed-name paragraph-instance "pPr")
      (let* ((cls (class-of paragraph-instance))
             (sym (class-name cls))
             (pkg (symbol-package sym))
             (content-sym 'xsd:content)
             (ppr-class (find-class (find-symbol "CT_PPr" pkg)))
             (new-ppr (make-instance ppr-class))
             (cl-xml-vocabularies/xsd:*skip-slot-validation* t))
        (cl-xml-vocabularies/xsd::record-parsed-element-name new-ppr "pPr")
        (setf (slot-value new-ppr content-sym) nil)
        ;; Prepend pPr to the paragraph's content list.
        (let ((existing (and (slot-boundp paragraph-instance content-sym)
                             (slot-value paragraph-instance content-sym))))
          (setf (slot-value paragraph-instance content-sym)
                (cons new-ppr existing)))
        (nav:bump-structural)
        new-ppr)))

(defun set-paragraph-outline-level (level-spec)
  "Action: set the outlineLvl override on a CT_P cursor's pPr to
   LEVEL-SPEC. Distinct from set-outline-level (which operates on
   CT_Style) — this is a per-paragraph override that takes precedence
   over the style's outlineLvl.

   LEVEL-SPEC may be:
     - integer 0..8           — explicit heading level
     - 9 or :body             — body-text marker
     - :none                  — remove the paragraph's override
     - function (cursor → spec) — compute per cursor (used with
       LEVEL-FROM-LEADING-NUMBER-DEPTH and similar inference helpers)

   Returns a record (:set-paragraph-outline-level :before old :after new)
   when a change occurred; NIL when no change needed.

   Bumps *attribute-version* (mutating an existing val) or
   *structural-version* (adding/removing the outlineLvl child)."
  (lambda (cursor)
    (unless (eq (nav:node-kind cursor) :element)
      (return-from set-paragraph-outline-level nil))
    (let* ((p (nav:cursor-node cursor))
           (cls (class-of p))
           (cls-name (class-name cls)))
      (unless (string= "CT_P" (symbol-name cls-name))
        (error "set-paragraph-outline-level: cursor must be on a CT_P, not ~A"
               cls-name))
      (let* ((pkg (symbol-package cls-name))
             (val-sym (find-symbol "val" pkg))
             (content-sym 'xsd:content)
             (resolved-spec (cond
                              ((functionp level-spec)
                               (funcall level-spec cursor))
                              (t level-spec))))
        (when resolved-spec
          (let* ((target-val (case resolved-spec
                               (:none nil)
                               (:body "9")
                               (otherwise (princ-to-string resolved-spec))))
                 (ppr (ensure-ppr-on-paragraph p))
                 (existing (find-child-by-parsed-name ppr "outlineLvl"))
                 (cl-xml-vocabularies/xsd:*skip-slot-validation* t))
            (cond
              ;; Remove the override
              ((eq resolved-spec :none)
               (when existing
                 (let ((ppr-content (slot-value ppr content-sym))
                       (before (and (slot-boundp existing val-sym)
                                    (slot-value existing val-sym))))
                   (setf (slot-value ppr content-sym)
                         (remove existing ppr-content :test #'eq))
                   (nav:bump-structural)
                   `(:set-paragraph-outline-level
                     :before ,before :after :none))))
              ;; Existing — mutate val
              (existing
               (let ((before (and (slot-boundp existing val-sym)
                                  (slot-value existing val-sym))))
                 (cond
                   ((equal before target-val) nil)
                   (t
                    (setf (slot-value existing val-sym) target-val)
                    (nav:bump-attribute)
                    `(:set-paragraph-outline-level
                      :before ,before :after ,target-val)))))
              ;; No existing — construct
              (t
               (let* ((dn-class (find-class (find-symbol "CT_DecimalNumber" pkg)))
                      (new-ol (make-instance dn-class)))
                 (cl-xml-vocabularies/xsd::record-parsed-element-name
                   new-ol "outlineLvl")
                 (setf (slot-value new-ol val-sym) target-val)
                 (let ((ppr-content (and (slot-boundp ppr content-sym)
                                         (slot-value ppr content-sym))))
                   (setf (slot-value ppr content-sym)
                         (append ppr-content (list new-ol))))
                 (nav:bump-structural)
                 `(:set-paragraph-outline-level
                   :before nil :after ,target-val))))))))))

;;; CT_PPr child sequence order (the early "Line and Page Breaks"
;;; group). Word is strict about CT_PPr ordering, so a newly-inserted
;;; toggle must land in its schema slot. Children we don't rank sort
;;; AFTER the toggles (rank 1000), which is correct: numPr, spacing,
;;; ind, outlineLvl, rPr, sectPr all follow the pagination group.
(defparameter *ppr-child-order*
  '(("pStyle" . 0) ("keepNext" . 10) ("keepLines" . 20)
    ("pageBreakBefore" . 30) ("framePr" . 40) ("widowControl" . 50)
    ("suppressLineNumbers" . 60))
  "Schema-sequence rank for the leading CT_PPr children we insert
   into. Anything absent ranks 1000 (sorts after this group).")

(defun %ppr-rank (name)
  (or (cdr (assoc name *ppr-child-order* :test #'string=)) 1000))

(defun ensure-paragraph-onoff (paragraph prop-name)
  "Ensure PARAGRAPH (a CT_P) carries a direct pPr CT_OnOff toggle
   named PROP-NAME (pageBreakBefore / keepNext / keepLines /
   widowControl) in the ON state, inserted in schema-sequence order.

   pageBreakBefore et al. are CT_OnOff; an empty element (val unbound)
   means ON, matching how the source styles declare it.

   This is CARRY-OVER, not coercion: it only supplies the override
   when the paragraph has NONE, i.e. it was inheriting the property
   from its (old) style. A paragraph that already carries a direct
   override — ON *or* explicitly OFF (val=0) — made that pagination
   choice per-paragraph; that choice predates and survives the
   restyle, so it is left untouched. Returns :added or :already-direct."
  (let* ((ppr (ensure-ppr-on-paragraph paragraph))
         (cls (class-of paragraph))
         (pkg (symbol-package (class-name cls)))
         (content-sym 'xsd:content)
         (existing (find-child-by-parsed-name ppr prop-name))
         (cl-xml-vocabularies/xsd:*skip-slot-validation* t))
    (cond
      (existing
       ;; Explicit per-paragraph decision (on or off) — respect it.
       :already-direct)
      (t
       (let* ((onoff-class (find-class (find-symbol "CT_OnOff" pkg)))
              (toggle (make-instance onoff-class))
              (rank (%ppr-rank prop-name))
              (content (and (slot-boundp ppr content-sym)
                            (slot-value ppr content-sym)))
              ;; Insert after the last child whose schema rank is < ours.
              (pos (let ((idx 0) (best 0))
                     (dolist (c content best)
                       (incf idx)
                       (when (< (%ppr-rank
                                 (or (cl-xml-vocabularies/xsd::lookup-parsed-element-name c)
                                     ""))
                                rank)
                         (setf best idx))))))
         (cl-xml-vocabularies/xsd::record-parsed-element-name toggle prop-name)
         (setf (slot-value ppr content-sym)
               (append (subseq content 0 pos) (list toggle) (subseq content pos)))
         (nav:bump-structural)
         :added)))))

(defun ensure-pagination (&rest prop-names)
  "Action: ensure CURSOR's paragraph carries direct ON overrides for
   each pagination property in PROP-NAMES (defaults to
   \"pageBreakBefore\"). A paragraph-level CT_OnOff override takes
   precedence over the style, so this CARRIES OVER an author's
   pagination intent when a role-preserving restyle (heading→heading
   consolidation) lands on a target style that drops it.

   Scope it to role-PRESERVING restyles only: a heading demoted to
   body/table legitimately loses keepLines/keepNext, so do NOT pair
   this with those fixes. Returns (:ensure-pagination …) listing the
   per-property outcomes, or NIL when every property was already on."
  (let ((props (or prop-names '("pageBreakBefore"))))
    (lambda (cursor)
      (when (eq (nav:node-kind cursor) :element)
        (let ((p (nav:cursor-node cursor)))
          (when (and (typep p 'standard-object)
                     (string= "CT_P" (symbol-name (class-name (class-of p)))))
            (let ((outcomes (loop for prop in props
                                  for res = (ensure-paragraph-onoff p prop)
                                  unless (eq res :already-direct)
                                    collect (list prop res))))
              (when outcomes
                `(:ensure-pagination ,@outcomes)))))))))

(defun level-from-leading-number-depth (&key (base 3) (max-level 8))
  "Helper: returns a function suitable for passing to
   SET-PARAGRAPH-OUTLINE-LEVEL. Given a cursor, the function
   extracts the leading dotted-number from cursor's text and
   computes:

     target-level = BASE + (depth - 1)

   where DEPTH is the count of dot-separated segments in the
   number prefix (so '1.' has depth 1, '1.1' depth 2, '1.1.1'
   depth 3).

   Returns NIL when no leading dotted-number is present (caller
   leaves the paragraph's outline-level untouched).

   The visibility-as-strongest-intent principle: the inline
   number is what a human reading the document sees as the
   structural depth; this helper makes that visible signal
   actionable."
  (lambda (cursor)
    (let ((text (or (nav:text cursor) "")))
      (cl-ppcre:register-groups-bind (numseg)
          ("^\\s*(\\d+(?:\\.\\d+)+)" text)
        (and numseg
             (let ((depth (1+ (count #\. numseg))))
               (min max-level (+ base (1- depth)))))))))

;;; -----------------------------------------------------------------
;;; Style addition by clone-and-rename
;;; -----------------------------------------------------------------
;;;
;;; Where a new styleId is wanted that's structurally identical to
;;; an existing one (just renamed for naming-convention reasons),
;;; this action operates on a CT_Style cursor: deep-clones the style,
;;; updates the clone's styleId attribute and <w:name> child's val,
;;; and adds it to the parent CT_Styles' content list.
;;;
;;; Use case: introducing a SectionHeading / AppendixHeading style
;;; that aliases an existing EDMOS61SectionHeading /
;;; EDMOS61AppendixHeading respectively. After this fix runs,
;;; document paragraphs can re-style to the new ID while the
;;; original remains intact (other paragraphs/numbering may still
;;; reference it).

(defun clone-style-as (&key new-id new-name new-basedOn new-outline-level)
  "Action: deep-clone CURSOR's CT_Style and add it to the parent
   CT_Styles' content list, optionally updating selected fields:
     :NEW-ID            — new styleId attribute
     :NEW-NAME          — new <w:name>/@w:val child
     :NEW-BASEDON       — new <w:basedOn>/@w:val child (string).
                          Critical for Word Navigation Pane: a
                          paragraph appears in the outline only
                          if its style's basedOn chain reaches one
                          of Word's built-in Heading 1..9. Setting
                          basedOn='Heading1' (etc.) puts the new
                          style in that lineage.
     :NEW-OUTLINE-LEVEL — integer 0..8 or :body. Replaces or adds
                          outlineLvl in the clone's pPr.

   Other CT_Style children not listed above are cloned verbatim.

   Returns a record describing the addition.

   Bumps *structural-version*."
  (unless new-id
    (error "clone-style-as: :NEW-ID is required"))
  (lambda (cursor)
    (let* ((source (nav:cursor-node cursor))
           (cls (and (typep source 'standard-object) (class-of source))))
      (unless (and cls (string= "CT_Style" (symbol-name (class-name cls))))
        (return-from clone-style-as nil))
      (let* ((pkg (symbol-package (class-name cls)))
             (path (nav:cursor-path cursor))
             (parent-frame (and path (car path)))
             (styles-root (and parent-frame (nav:frame-parent parent-frame)))
             (content-sym 'xsd:content)
             (val-sym (find-symbol "val" pkg))
             (cl-xml-vocabularies/xsd:*skip-slot-validation* t)
             (clone (deep-clone-clos-instance source))
             (styleid-sym (find-symbol "styleId" pkg)))
        (unless styles-root
          (warn "clone-style-as: no parent CT_Styles reachable from cursor")
          (return-from clone-style-as nil))
        ;; Update the clone's styleId attribute
        (when (and styleid-sym (slot-exists-p clone styleid-sym))
          (setf (slot-value clone styleid-sym) new-id))
        ;; Update the clone's <w:name> child's val
        (flet ((find-clone-child (local-name)
                 (find-if
                   (lambda (c)
                     (and (typep c 'standard-object)
                          (string= local-name
                                   (or (cl-xml-vocabularies/xsd::lookup-parsed-element-name c)
                                       ""))))
                   (and (slot-boundp clone content-sym)
                        (slot-value clone content-sym)))))
          (when new-name
            (let ((name-child (find-clone-child "name")))
              (when (and name-child val-sym)
                (setf (slot-value name-child val-sym) new-name))))
          ;; Update the clone's <w:basedOn>/@val
          (when new-basedOn
            (let ((basedOn-child (find-clone-child "basedOn")))
              (cond
                ((and basedOn-child val-sym)
                 (setf (slot-value basedOn-child val-sym) new-basedOn))
                (t
                 ;; No existing basedOn — construct one (CT_String)
                 (let* ((str-class (find-class (find-symbol "CT_String" pkg)))
                        (new-bo (make-instance str-class)))
                   (cl-xml-vocabularies/xsd::record-parsed-element-name
                     new-bo "basedOn")
                   (setf (slot-value new-bo val-sym) new-basedOn)
                   (let ((kids (slot-value clone content-sym)))
                     (setf (slot-value clone content-sym)
                           (cons new-bo kids))))))))
          ;; Update or add outlineLvl in the clone's pPr
          (when new-outline-level
            (let* ((ppr (find-clone-child "pPr"))
                   (target-val (case new-outline-level
                                 (:body "9")
                                 (otherwise
                                   (princ-to-string new-outline-level)))))
              (when ppr
                (let* ((ppr-content (and (slot-boundp ppr content-sym)
                                         (slot-value ppr content-sym)))
                       (existing-ol (find-if
                                      (lambda (c)
                                        (and (typep c 'standard-object)
                                             (string= "outlineLvl"
                                                      (or (cl-xml-vocabularies/xsd::lookup-parsed-element-name c)
                                                          ""))))
                                      ppr-content)))
                  (cond
                    (existing-ol
                     (setf (slot-value existing-ol val-sym) target-val))
                    (t
                     (let* ((dn-class (find-class
                                        (find-symbol "CT_DecimalNumber" pkg)))
                            (new-ol (make-instance dn-class)))
                       (cl-xml-vocabularies/xsd::record-parsed-element-name
                         new-ol "outlineLvl")
                       (setf (slot-value new-ol val-sym) target-val)
                       (setf (slot-value ppr content-sym)
                             (append ppr-content (list new-ol)))))))))))
        ;; Add the clone to the styles-root's content
        (let ((existing (and (slot-boundp styles-root content-sym)
                             (slot-value styles-root content-sym))))
          (setf (slot-value styles-root content-sym)
                (append existing (list clone))))
        (nav:bump-structural)
        `(:clone-style-as
          :source-id ,(and styleid-sym (slot-boundp source styleid-sym)
                           (slot-value source styleid-sym))
          :new-id ,new-id
          :new-name ,new-name
          :new-basedOn ,new-basedOn
          :new-outline-level ,new-outline-level)))))

;;; -----------------------------------------------------------------
;;; Named numbering schemes (numbering.xml + styles.xml)
;;; -----------------------------------------------------------------
;;;
;;; OOXML's named-list mechanism: an abstractNum carries
;;; <w:styleLink w:val="SchemeName"/> declaring that it DEFINES the
;;; numbering style of that name; a w:style w:type="numbering" of the
;;; same styleId (see ADD-NUMBERING-STYLE) gives the scheme its
;;; user-visible identity. Word's UI buries these; the XML treats
;;; them as first-class.
;;;
;;; IDs are caller-chosen, NOT auto-allocated: pipelines re-run from
;;; pristine sources, and later fixes (paragraph numPr routing) must
;;; be able to reference the scheme's numId as a constant.

(defun clone-abstract-num-as (&key new-abstract-num-id new-num-id style-link)
  "Action: deep-clone CURSOR's CT_AbstractNum as a named numbering
   scheme and register it in the parent CT_Numbering:

     - the clone's abstractNumId becomes NEW-ABSTRACT-NUM-ID
     - a <w:styleLink w:val=STYLE-LINK/> child is inserted before the
       clone's first <w:lvl> (schema order: nsid/multiLevelType/tmpl/
       name/styleLink/numStyleLink precede lvl*)
     - a fresh <w:num w:numId=NEW-NUM-ID> whose abstractNumId child
       references the clone is appended after the existing content

   Signals an error when either id is already taken in this part —
   the ids belong to the project's fixed numbering vocabulary and a
   collision means the upstream source changed shape.

   Bumps *structural-version*."
  (unless (and new-abstract-num-id new-num-id style-link)
    (error "clone-abstract-num-as: :NEW-ABSTRACT-NUM-ID, :NEW-NUM-ID and :STYLE-LINK are all required"))
  (lambda (cursor)
    (block clone-abstract-num
      (let* ((source (nav:cursor-node cursor))
             (cls (and (typep source 'standard-object) (class-of source))))
        (unless (and cls (string= "CT_AbstractNum"
                                  (symbol-name (class-name cls))))
          (return-from clone-abstract-num nil))
        (let* ((pkg (symbol-package (class-name cls)))
               (path (nav:cursor-path cursor))
               (parent-frame (and path (car path)))
               (numbering-root (and parent-frame
                                    (nav:frame-parent parent-frame)))
               (content-sym 'xsd:content)
               (val-sym (find-symbol "val" pkg))
               (absid-sym (find-symbol "abstractNumId" pkg))
               (numid-sym (find-symbol "numId" pkg))
               (cl-xml-vocabularies/xsd:*skip-slot-validation* t))
          (unless numbering-root
            (warn "clone-abstract-num-as: no parent CT_Numbering reachable from cursor")
            (return-from clone-abstract-num nil))
          (let ((root-content (and (slot-boundp numbering-root content-sym)
                                   (slot-value numbering-root content-sym))))
            ;; Guard: both ids must be free.
            (dolist (child root-content)
              (when (typep child 'standard-object)
                (let ((cname (symbol-name (class-name (class-of child)))))
                  (cond
                    ((and (string= cname "CT_AbstractNum")
                          (slot-boundp child absid-sym)
                          (string= (princ-to-string (slot-value child absid-sym))
                                   (princ-to-string new-abstract-num-id)))
                     (error "clone-abstract-num-as: abstractNumId ~A already present in numbering part"
                            new-abstract-num-id))
                    ((and (string= cname "CT_Num")
                          (slot-boundp child numid-sym)
                          (string= (princ-to-string (slot-value child numid-sym))
                                   (princ-to-string new-num-id)))
                     (error "clone-abstract-num-as: numId ~A already present in numbering part"
                            new-num-id))))))
            (let ((clone (deep-clone-clos-instance source)))
              (setf (slot-value clone absid-sym)
                    (princ-to-string new-abstract-num-id))
              ;; <w:styleLink> before the first <w:lvl>
              (let* ((str-class (find-class (find-symbol "CT_String" pkg)))
                     (slink (make-instance str-class)))
                (cl-xml-vocabularies/xsd::record-parsed-element-name
                  slink "styleLink")
                (setf (slot-value slink val-sym) style-link)
                (let* ((kids (and (slot-boundp clone content-sym)
                                  (slot-value clone content-sym)))
                       (lvl-pos (position-if
                                  (lambda (c)
                                    (and (typep c 'standard-object)
                                         (equal "lvl"
                                                (cl-xml-vocabularies/xsd::lookup-parsed-element-name c))))
                                  kids)))
                  (setf (slot-value clone content-sym)
                        (if lvl-pos
                            (append (subseq kids 0 lvl-pos)
                                    (list slink)
                                    (subseq kids lvl-pos))
                            (append kids (list slink))))))
              ;; Fresh <w:num> referencing the clone
              (let* ((num-class (find-class (find-symbol "CT_Num" pkg)))
                     (dn-class (find-class (find-symbol "CT_DecimalNumber" pkg)))
                     (num (make-instance num-class))
                     (absref (make-instance dn-class)))
                (cl-xml-vocabularies/xsd::record-parsed-element-name num "num")
                (cl-xml-vocabularies/xsd::record-parsed-element-name
                  absref "abstractNumId")
                (setf (slot-value num numid-sym)
                      (princ-to-string new-num-id))
                (setf (slot-value absref val-sym)
                      (princ-to-string new-abstract-num-id))
                (setf (slot-value num content-sym) (list absref))
                ;; Clone goes after the last abstractNum (schema order:
                ;; abstractNum* precede num*); num at the very end.
                (let* ((last-abs (position-if
                                   (lambda (c)
                                     (and (typep c 'standard-object)
                                          (string= "CT_AbstractNum"
                                                   (symbol-name (class-name (class-of c))))))
                                   root-content :from-end t))
                       (insert-at (if last-abs (1+ last-abs) 0)))
                  (setf (slot-value numbering-root content-sym)
                        (append (subseq root-content 0 insert-at)
                                (list clone)
                                (subseq root-content insert-at)
                                (list num)))))
              (nav:bump-structural)
              `(:clone-abstract-num-as
                :source-abstract-num-id ,(and (slot-boundp source absid-sym)
                                              (princ-to-string
                                                (slot-value source absid-sym)))
                :new-abstract-num-id ,(princ-to-string new-abstract-num-id)
                :new-num-id ,(princ-to-string new-num-id)
                :style-link ,style-link))))))))

(defun add-numbering-style (&key id name num-id)
  "Action: construct a <w:style w:type=\"numbering\"> and append it to
   the parent CT_Styles. The style's pPr carries
   <w:numPr><w:numId w:val=NUM-ID/></w:numPr>, binding the styleId to
   the scheme installed by CLONE-ABSTRACT-NUM-AS.

   Anchor the fix on any single existing style — e.g.
   :where (style-named \"Normal\") — the action only uses the cursor
   to reach the CT_Styles root.

   Signals an error when a style with ID already exists.

   Bumps *structural-version*."
  (unless (and id num-id)
    (error "add-numbering-style: :ID and :NUM-ID are required"))
  (lambda (cursor)
    (block add-numbering-style
      (let* ((source (nav:cursor-node cursor))
             (cls (and (typep source 'standard-object) (class-of source))))
        (unless (and cls (string= "CT_Style" (symbol-name (class-name cls))))
          (return-from add-numbering-style nil))
        (let* ((pkg (symbol-package (class-name cls)))
               (path (nav:cursor-path cursor))
               (parent-frame (and path (car path)))
               (styles-root (and parent-frame
                                 (nav:frame-parent parent-frame)))
               (content-sym 'xsd:content)
               (val-sym (find-symbol "val" pkg))
               (styleid-sym (find-symbol "styleId" pkg))
               (type-sym (find-symbol "type" pkg))
               (cl-xml-vocabularies/xsd:*skip-slot-validation* t))
          (unless styles-root
            (warn "add-numbering-style: no parent CT_Styles reachable from cursor")
            (return-from add-numbering-style nil))
          ;; Guard: styleId must be free.
          (dolist (child (and (slot-boundp styles-root content-sym)
                              (slot-value styles-root content-sym)))
            (when (and (typep child 'standard-object)
                       (string= "CT_Style"
                                (symbol-name (class-name (class-of child))))
                       (slot-boundp child styleid-sym)
                       (equal (slot-value child styleid-sym) id))
              (error "add-numbering-style: styleId ~A already present in styles part" id)))
          (let* ((style-class (find-class (find-symbol "CT_Style" pkg)))
                 (str-class (find-class (find-symbol "CT_String" pkg)))
                 (dn-class (find-class (find-symbol "CT_DecimalNumber" pkg)))
                 (ppr-class (find-class
                              (or (find-symbol "CT_PPrGeneral" pkg)
                                  (find-symbol "CT_PPr" pkg))))
                 (numpr-class (find-class (find-symbol "CT_NumPr" pkg)))
                 (custom-sym (find-symbol "customStyle" pkg))
                 (style (make-instance style-class))
                 (name-el (make-instance str-class))
                 (uipri (make-instance dn-class))
                 (ppr (make-instance ppr-class))
                 (numpr (make-instance numpr-class))
                 (numid-el (make-instance dn-class)))
            (cl-xml-vocabularies/xsd::record-parsed-element-name style "style")
            (cl-xml-vocabularies/xsd::record-parsed-element-name name-el "name")
            (cl-xml-vocabularies/xsd::record-parsed-element-name uipri "uiPriority")
            (cl-xml-vocabularies/xsd::record-parsed-element-name ppr "pPr")
            (cl-xml-vocabularies/xsd::record-parsed-element-name numpr "numPr")
            (cl-xml-vocabularies/xsd::record-parsed-element-name numid-el "numId")
            (setf (slot-value style styleid-sym) id)
            (when (and type-sym (slot-exists-p style type-sym))
              (setf (slot-value style type-sym) "numbering"))
            ;; customStyle="1" is load-bearing: without it Word's style
            ;; sanitizer may treat the styleId as claiming a BUILT-IN
            ;; name, drop the style on load, and leave every
            ;; numStyleLink referencing it dangling — observed
            ;; 2026-06-10 as "numbering missing at all levels".
            ;; Word's own list styles always carry it (specimen:
            ;; a list style in a real-world volume, 2026-06).
            (when (and custom-sym (slot-exists-p style custom-sym))
              (setf (slot-value style custom-sym) "1"))
            (setf (slot-value name-el val-sym) (or name id))
            (setf (slot-value uipri val-sym) "99")
            (setf (slot-value numid-el val-sym) (princ-to-string num-id))
            (setf (slot-value numpr content-sym) (list numid-el))
            (setf (slot-value ppr content-sym) (list numpr))
            (setf (slot-value style content-sym) (list name-el uipri ppr))
            (let ((existing (and (slot-boundp styles-root content-sym)
                                 (slot-value styles-root content-sym))))
              (setf (slot-value styles-root content-sym)
                    (append existing (list style))))
            (nav:bump-structural)
            `(:add-numbering-style :id ,id :name ,(or name id)
              :num-id ,(princ-to-string num-id))))))))

(defun add-abstract-num-shadow (&key new-abstract-num-id new-num-id num-style-link
                                     nsid tmpl)
  "Action: create the numStyleLink SHADOW for a named numbering
   scheme — an abstractNum whose only content is
   <w:numStyleLink w:val=NUM-STYLE-LINK/>, plus a w:num referencing
   it. Document paragraphs must reference THIS num, never the
   styleLink-bearing master directly: per ECMA-376 §17.9.21/27 the
   master DEFINES the numbering style and Word's own output always
   routes paragraph references through a numStyleLink shadow.
   (Found empirically 2026-06-10: direct references to the master
   rendered lowerLetter levels as lowerRoman — off-by-one level
   resolution in Word.)

   Anchor on any CT_AbstractNum cursor (e.g. the donor); ids are
   caller-chosen constants. Errors on id collision.
   Bumps *structural-version*."
  (unless (and new-abstract-num-id new-num-id num-style-link)
    (error "add-abstract-num-shadow: all three arguments are required"))
  (lambda (cursor)
    (block add-shadow
      (let* ((source (nav:cursor-node cursor))
             (cls (and (typep source 'standard-object) (class-of source))))
        (unless (and cls (string= "CT_AbstractNum"
                                  (symbol-name (class-name cls))))
          (return-from add-shadow nil))
        (let* ((pkg (symbol-package (class-name cls)))
               (path (nav:cursor-path cursor))
               (parent-frame (and path (car path)))
               (numbering-root (and parent-frame
                                    (nav:frame-parent parent-frame)))
               (content-sym 'xsd:content)
               (val-sym (find-symbol "val" pkg))
               (absid-sym (find-symbol "abstractNumId" pkg))
               (numid-sym (find-symbol "numId" pkg))
               (cl-xml-vocabularies/xsd:*skip-slot-validation* t))
          (unless numbering-root
            (warn "add-abstract-num-shadow: no parent CT_Numbering reachable")
            (return-from add-shadow nil))
          (let ((root-content (and (slot-boundp numbering-root content-sym)
                                   (slot-value numbering-root content-sym))))
            (dolist (child root-content)
              (when (typep child 'standard-object)
                (let ((cname (symbol-name (class-name (class-of child)))))
                  (cond
                    ((and (string= cname "CT_AbstractNum")
                          (slot-boundp child absid-sym)
                          (string= (princ-to-string (slot-value child absid-sym))
                                   (princ-to-string new-abstract-num-id)))
                     (error "add-abstract-num-shadow: abstractNumId ~A already present"
                            new-abstract-num-id))
                    ((and (string= cname "CT_Num")
                          (slot-boundp child numid-sym)
                          (string= (princ-to-string (slot-value child numid-sym))
                                   (princ-to-string new-num-id)))
                     (error "add-abstract-num-shadow: numId ~A already present"
                            new-num-id))))))
            (let* ((abs-class (find-class (find-symbol "CT_AbstractNum" pkg)))
                   (str-class (find-class (find-symbol "CT_String" pkg)))
                   (num-class (find-class (find-symbol "CT_Num" pkg)))
                   (dn-class (find-class (find-symbol "CT_DecimalNumber" pkg)))
                   (mlt-class (let ((s (find-symbol "CT_MultiLevelType" pkg)))
                                (and s (find-class s nil))))
                   (shadow (make-instance abs-class))
                   (nslink (make-instance str-class))
                   (num (make-instance num-class))
                   (absref (make-instance dn-class)))
              (cl-xml-vocabularies/xsd::record-parsed-element-name
                shadow "abstractNum")
              (cl-xml-vocabularies/xsd::record-parsed-element-name
                nslink "numStyleLink")
              (cl-xml-vocabularies/xsd::record-parsed-element-name num "num")
              (cl-xml-vocabularies/xsd::record-parsed-element-name
                absref "abstractNumId")
              (setf (slot-value shadow absid-sym)
                    (princ-to-string new-abstract-num-id))
              ;; Carry the donor's extension attrs (notably
              ;; w15:restartNumberingAfterBreak) — Word writes them on
              ;; every abstractNum and accepted shadows have them
              ;; (2026-06-11 diff of Word-accepted vs ours).
              (let ((ext-sym 'xsd:extension-attrs))
                (when (and ext-sym
                           (slot-exists-p source ext-sym)
                           (slot-boundp source ext-sym)
                           (slot-exists-p shadow ext-sym))
                  (setf (slot-value shadow ext-sym)
                        (copy-tree (slot-value source ext-sym)))))
              (setf (slot-value nslink val-sym) num-style-link)
              ;; Word's own shadows carry nsid / multiLevelType / tmpl
              ;; before the numStyleLink — mimic the real-output shape
              ;; exactly. nsid/tmpl are the list's identity
              ;; registration; callers should supply UNIQUE values
              ;; (duplicate identities made Word's gallery show the
              ;; named scheme with no content, 2026-06-10).
              (let* ((hex-class (let ((s (find-symbol "CT_LongHexNumber" pkg)))
                                  (and s (find-class s nil))))
                     (mk-hex (lambda (name value)
                               (when (and hex-class value)
                                 (let ((h (make-instance hex-class)))
                                   (cl-xml-vocabularies/xsd::record-parsed-element-name
                                     h name)
                                   (setf (slot-value h val-sym) value)
                                   h))))
                     (nsid-el (funcall mk-hex "nsid" nsid))
                     (tmpl-el (funcall mk-hex "tmpl" tmpl))
                     (mlt (when mlt-class
                            (let ((m (make-instance mlt-class)))
                              (cl-xml-vocabularies/xsd::record-parsed-element-name
                                m "multiLevelType")
                              (setf (slot-value m val-sym) "multilevel")
                              m))))
                (setf (slot-value shadow content-sym)
                      (remove nil (list nsid-el mlt tmpl-el nslink))))
              (setf (slot-value num numid-sym) (princ-to-string new-num-id))
              (setf (slot-value absref val-sym)
                    (princ-to-string new-abstract-num-id))
              (setf (slot-value num content-sym) (list absref))
              (let* ((last-abs (position-if
                                 (lambda (c)
                                   (and (typep c 'standard-object)
                                        (string= "CT_AbstractNum"
                                                 (symbol-name (class-name (class-of c))))))
                                 root-content :from-end t))
                     (insert-at (if last-abs (1+ last-abs) 0)))
                (setf (slot-value numbering-root content-sym)
                      (append (subseq root-content 0 insert-at)
                              (list shadow)
                              (subseq root-content insert-at)
                              (list num))))
              (nav:bump-structural)
              `(:add-abstract-num-shadow
                :abstract-num-id ,(princ-to-string new-abstract-num-id)
                :num-id ,(princ-to-string new-num-id)
                :num-style-link ,num-style-link))))))))

(defun strip-ppr-children (&rest names)
  "Action: remove the named direct children from CURSOR's paragraph
   pPr (e.g. \"ind\", \"rPr\"). Use when list-level formatting must own
   a property — direct paragraph formatting overrides the numbering
   level's pPr (a direct w:ind without hanging removes the space the
   list number renders in; 2026-06-11, the last numbering bug of
   a real-world volume). Returns a record naming what was removed, or NIL."
  (lambda (cursor)
    (block strip-ppr
      (let* ((node (nav:cursor-node cursor))
             (cls (and (typep node 'standard-object) (class-of node))))
        (unless (and cls (string= "CT_P" (symbol-name (class-name cls))))
          (return-from strip-ppr nil))
        (let* ((content-sym 'xsd:content)
               (ppr (find-if
                      (lambda (c)
                        (and (typep c 'standard-object)
                             (string= "CT_PPr"
                                      (symbol-name (class-name (class-of c))))))
                      (and (slot-boundp node content-sym)
                           (slot-value node content-sym)))))
          (unless ppr (return-from strip-ppr nil))
          (let* ((kids (slot-value ppr content-sym))
                 (removed (remove-if-not
                            (lambda (c)
                              (member (or (cl-xml-vocabularies/xsd::lookup-parsed-element-name c)
                                          "")
                                      names :test #'equal))
                            kids)))
            (when removed
              ;; remove-if, not set-difference — pPr child ORDER is a
              ;; schema sequence and must be preserved.
              (setf (slot-value ppr content-sym)
                    (remove-if (lambda (c) (member c removed)) kids))
              (nav:bump-structural)
              `(:strip-ppr-children
                :removed ,(mapcar
                            (lambda (c)
                              (cl-xml-vocabularies/xsd::lookup-parsed-element-name c))
                            removed)))))))))

(defun add-character-style (&key id name vanish)
  "Action: construct a <w:style w:type=\"character\"> and append it to
   the parent CT_Styles. With :VANISH, the style's rPr carries
   <w:vanish/> — text in runs styled with it is hidden in Word while
   remaining present in the XML (marker-run technique).

   Anchor the fix on any single existing style; the action only uses
   the cursor to reach the CT_Styles root. Signals an error when a
   style with ID already exists. Bumps *structural-version*."
  (unless id
    (error "add-character-style: :ID is required"))
  (lambda (cursor)
    (block add-character-style
      (let* ((source (nav:cursor-node cursor))
             (cls (and (typep source 'standard-object) (class-of source))))
        (unless (and cls (string= "CT_Style" (symbol-name (class-name cls))))
          (return-from add-character-style nil))
        (let* ((pkg (symbol-package (class-name cls)))
               (path (nav:cursor-path cursor))
               (parent-frame (and path (car path)))
               (styles-root (and parent-frame
                                 (nav:frame-parent parent-frame)))
               (content-sym 'xsd:content)
               (val-sym (find-symbol "val" pkg))
               (styleid-sym (find-symbol "styleId" pkg))
               (type-sym (find-symbol "type" pkg))
               (cl-xml-vocabularies/xsd:*skip-slot-validation* t))
          (unless styles-root
            (warn "add-character-style: no parent CT_Styles reachable from cursor")
            (return-from add-character-style nil))
          (dolist (child (and (slot-boundp styles-root content-sym)
                              (slot-value styles-root content-sym)))
            (when (and (typep child 'standard-object)
                       (string= "CT_Style"
                                (symbol-name (class-name (class-of child))))
                       (slot-boundp child styleid-sym)
                       (equal (slot-value child styleid-sym) id))
              (error "add-character-style: styleId ~A already present" id)))
          (let* ((style-class (find-class (find-symbol "CT_Style" pkg)))
                 (str-class (find-class (find-symbol "CT_String" pkg)))
                 (style (make-instance style-class))
                 (name-el (make-instance str-class)))
            (cl-xml-vocabularies/xsd::record-parsed-element-name style "style")
            (cl-xml-vocabularies/xsd::record-parsed-element-name name-el "name")
            (setf (slot-value style styleid-sym) id)
            (when (and type-sym (slot-exists-p style type-sym))
              (setf (slot-value style type-sym) "character"))
            (let ((custom-sym (find-symbol "customStyle" pkg)))
              (when (and custom-sym (slot-exists-p style custom-sym))
                (setf (slot-value style custom-sym) "1")))
            (setf (slot-value name-el val-sym) (or name id))
            (let ((kids (list name-el)))
              (when vanish
                (let* ((rpr-class (find-class
                                    (or (find-symbol "CT_RPr" pkg)
                                        (find-symbol "CT_RPrGeneral" pkg))))
                       (onoff-class (find-class (find-symbol "CT_OnOff" pkg)))
                       (rpr (make-instance rpr-class))
                       (v (make-instance onoff-class)))
                  (cl-xml-vocabularies/xsd::record-parsed-element-name rpr "rPr")
                  (cl-xml-vocabularies/xsd::record-parsed-element-name v "vanish")
                  (setf (slot-value rpr content-sym) (list v))
                  (setf kids (append kids (list rpr)))))
              (setf (slot-value style content-sym) kids))
            (let ((existing (and (slot-boundp styles-root content-sym)
                                 (slot-value styles-root content-sym))))
              (setf (slot-value styles-root content-sym)
                    (append existing (list style))))
            (nav:bump-structural)
            `(:add-character-style :id ,id :vanish ,(and vanish t))))))))

(defun hide-leading-token-runs (&key pattern style-id (mode :mark))
  "Action: when CURSOR's paragraph begins with run(s) whose
   concatenated text matches PATTERN (a CL-PPCRE regex, matched
   against the FULL text before the first <w:tab>), act on those runs
   plus the tab run.

   MODE :mark (default) — mark them with STYLE-ID (rStyle); pair with a
   vanish-bearing character style from ADD-CHARACTER-STYLE to hide the
   author's manual numbering while preserving it in the XML for
   downstream extraction (data-manual-number).

   MODE :remove — DELETE the token run(s) + tab run from the paragraph.
   Use once the automatic (scheme) numbering is confirmed and the
   manual tokens are redundant. STYLE-ID is ignored in this mode.

   Expects the consolidated-run shape: token text run(s), then a
   tab-only run (or the tab terminating the token run). A tab that
   shares a run with following content text is left alone and
   reported as :skipped-mixed-run.

   Returns a record plist, or NIL when there is no leading token."
  (unless pattern
    (error "hide-leading-token-runs: :PATTERN is required"))
  (when (and (eq mode :mark) (not style-id))
    (error "hide-leading-token-runs: :STYLE-ID is required for :mark mode"))
  (let ((scanner (cl-ppcre:create-scanner pattern)))
    (lambda (cursor)
      (block hide-token
        (let* ((para (nav:cursor-node cursor))
               (cls (and (typep para 'standard-object) (class-of para))))
          (unless (and cls (string= "CT_P" (symbol-name (class-name cls))))
            (return-from hide-token nil))
          (let* ((pkg (symbol-package (class-name cls)))
                 (content-sym 'xsd:content)
                 (val-sym (find-symbol "val" pkg))
                 (sc-sym 'xsd:simple-content)
                 (cl-xml-vocabularies/xsd:*skip-slot-validation* t)
                 (kids (and (slot-boundp para content-sym)
                            (slot-value para content-sym)))
                 (token-runs nil)
                 (tab-run nil)
                 ;; When the tab shares a run with the following content
                 ;; text ([ "2.1" ][ tab "G6.1 – …" ], common in
                 ;; legislative source), :remove SPLITS that run rather than skipping:
                 ;; SPLIT-RUN's content becomes SPLIT-KEEP (rPr etc. before
                 ;; the tab) ++ SPLIT-POST (everything after the tab).
                 (split-run nil) (split-keep nil) (split-post nil)
                 (text (make-string-output-stream)))
            (labels ((elem-name (x)
                       (and (typep x 'standard-object)
                            (cl-xml-vocabularies/xsd::lookup-parsed-element-name x)))
                     (run-analyze (run)
                       ;; (values pre-tab-text has-tab pre-tab-nontext post-tab-elems)
                       ;; pre-tab-text is the token-bearing text BEFORE the
                       ;; first tab; post-tab-elems are content elements
                       ;; AFTER it (non-empty => the tab shares this run).
                       (let ((s (make-string-output-stream))
                             (tab nil) (seen-tab nil) (keep nil) (post nil))
                         (dolist (c (and (slot-boundp run content-sym)
                                         (slot-value run content-sym)))
                           (let ((n (elem-name c)))
                             (cond
                               (seen-tab (push c post))
                               ((equal n "tab") (setf tab t seen-tab t))
                               ((equal n "t")
                                (let ((ts (and sc-sym
                                               (slot-exists-p c sc-sym)
                                               (slot-boundp c sc-sym)
                                               (slot-value c sc-sym))))
                                  (when (stringp ts) (write-string ts s))))
                               (t (push c keep)))))   ; rPr etc. before tab
                         (values (get-output-stream-string s) tab
                                 (nreverse keep) (nreverse post)))))
              ;; Walk leading runs up to the first tab. Transparent
              ;; markers (bookmarks, proofing, comments) don't break
              ;; the prefix — real documents are full of them.
              (dolist (k kids)
                (let ((n (elem-name k)))
                  (cond
                    ((member n '("pPr" "bookmarkStart" "bookmarkEnd"
                                 "proofErr" "commentRangeStart"
                                 "commentRangeEnd")
                             :test #'equal))   ; skip
                    ((equal n "r")
                     (multiple-value-bind (rtext has-tab keep post) (run-analyze k)
                       (write-string rtext text)   ; only PRE-tab text
                       (cond
                         ((and has-tab post)
                          ;; tab shares this run with following content.
                          (if (eq mode :remove)
                              (progn (setf split-run k split-keep keep
                                           split-post post)
                                     (return))
                              (return-from hide-token
                                `(:hide-leading-token :skipped-mixed-run t))))
                         (has-tab (setf tab-run k) (return))
                         (t (push k token-runs)))))
                    (t (return)))))      ; real content ends the prefix
              (unless (or tab-run split-run) (return-from hide-token nil))
              (let ((token (get-output-stream-string text)))
                (unless (and (plusp (length token))
                             (cl-ppcre:scan scanner token))
                  (return-from hide-token nil))
                ;; MODE :remove — delete the token + tab runs outright;
                ;; when the tab shared a run with content, split that run
                ;; down to its post-tab content (preserving rPr).
                (when (eq mode :remove)
                  (let ((doomed (append token-runs
                                        (and tab-run (list tab-run)))))
                    (setf (slot-value para content-sym)
                          (remove-if (lambda (c) (member c doomed :test #'eq))
                                     (slot-value para content-sym))))
                  (when split-run
                    (setf (slot-value split-run content-sym)
                          (append split-keep split-post)))
                  (nav:bump-structural)
                  (return-from hide-token
                    `(:remove-leading-token :token ,token
                      :runs ,(1+ (length token-runs))
                      :split ,(and split-run t))))
                ;; MODE :mark — apply rStyle to token runs + tab run.
                (dolist (run (cons tab-run token-runs))
                  (let* ((rkids (and (slot-boundp run content-sym)
                                     (slot-value run content-sym)))
                         (rpr (find-if (lambda (c) (equal (elem-name c) "rPr"))
                                       rkids)))
                    (unless rpr
                      (let ((rpr-class (find-class
                                         (or (find-symbol "CT_RPr" pkg)
                                             (find-symbol "CT_RPrGeneral" pkg)))))
                        (setf rpr (make-instance rpr-class))
                        (cl-xml-vocabularies/xsd::record-parsed-element-name
                          rpr "rPr")
                        (setf (slot-value run content-sym) (cons rpr rkids))))
                    (let ((rpr-kids (and (slot-boundp rpr content-sym)
                                         (slot-value rpr content-sym))))
                      (unless (find-if (lambda (c)
                                         (equal (elem-name c) "rStyle"))
                                       rpr-kids)
                        (let* ((str-class (find-class
                                            (find-symbol "CT_String" pkg)))
                               (rstyle (make-instance str-class)))
                          (cl-xml-vocabularies/xsd::record-parsed-element-name
                            rstyle "rStyle")
                          (setf (slot-value rstyle val-sym) style-id)
                          (setf (slot-value rpr content-sym)
                                (cons rstyle rpr-kids)))))))
                (nav:bump-structural)
                `(:hide-leading-token :token ,token
                  :runs ,(1+ (length token-runs)))))))))))

;;; -----------------------------------------------------------------
;;; Direct numPr injection (paragraph-level)
;;; -----------------------------------------------------------------
;;;
;;; Where clone-pPr is too broad (we don't want to copy spacing /
;;; tabs / rPr from a donor — only the numbering reference), this
;;; action injects a direct <w:numPr> with specified numId and
;;; ilvl into the target's pPr. Replaces an existing numPr if
;;; present; ensures pPr exists; preserves all other pPr children.
;;;
;;; Use case: routing a paragraph to a specific (numId, ilvl) entry
;;; in numbering.xml without touching its visual formatting.

(defun set-direct-numpr (&key numId ilvl)
  "Action: ensure CURSOR's paragraph has a direct <w:numPr> with the
   specified NUMID and ILVL (both are stringified — pass strings
   like \"23\" and \"2\", or integers; integers are princ-to-string'd).

   Replaces an existing numPr (any combination of numId/ilvl
   children); creates one if absent. Preserves the paragraph's pPr
   ordering except the new numPr is appended at the end (or
   substituted in-place if one existed).

   Returns a record with before/after numPr state, or NIL when no
   change was needed (existing numPr already matches)."
  (unless numId
    (error "set-direct-numpr: :numId is required"))
  (let ((target-numId (if (stringp numId) numId (princ-to-string numId)))
        (target-ilvl  (and ilvl (if (stringp ilvl) ilvl (princ-to-string ilvl)))))
    (lambda (cursor)
      (let* ((node (nav:cursor-node cursor)))
        (unless (and (typep node 'standard-object)
                     (string= "CT_P"
                              (symbol-name (class-name (class-of node)))))
          (return-from set-direct-numpr nil))
        (let* ((cls (class-of node))
               (pkg (symbol-package (class-name cls)))
               (content-sym 'xsd:content)
               (val-sym (find-symbol "val" pkg))
               (cl-xml-vocabularies/xsd:*skip-slot-validation* t)
               (ppr (ensure-ppr-on-paragraph node))
               (ppr-content (and (slot-boundp ppr content-sym)
                                 (slot-value ppr content-sym)))
               (existing-numpr
                 (find-if
                   (lambda (c)
                     (and (typep c 'standard-object)
                          (string= "numPr"
                                   (or (cl-xml-vocabularies/xsd::lookup-parsed-element-name c)
                                       ""))))
                   ppr-content))
               ;; Capture the existing-numpr's (numId, ilvl) before we touch it.
               (before
                 (when existing-numpr
                   (let* ((np-content (and (slot-boundp existing-numpr content-sym)
                                           (slot-value existing-numpr content-sym)))
                          (existing-id (find-if
                                         (lambda (c)
                                           (and (typep c 'standard-object)
                                                (string= "numId"
                                                         (or (cl-xml-vocabularies/xsd::lookup-parsed-element-name c)
                                                             ""))))
                                         np-content))
                          (existing-il (find-if
                                         (lambda (c)
                                           (and (typep c 'standard-object)
                                                (string= "ilvl"
                                                         (or (cl-xml-vocabularies/xsd::lookup-parsed-element-name c)
                                                             ""))))
                                         np-content)))
                     (list :numId (and existing-id
                                       (slot-boundp existing-id val-sym)
                                       (slot-value existing-id val-sym))
                           :ilvl (and existing-il
                                      (slot-boundp existing-il val-sym)
                                      (slot-value existing-il val-sym)))))))
          (cond
            ;; Already matches — no change
            ((and existing-numpr
                  (equal (getf before :numId) target-numId)
                  (equal (getf before :ilvl) target-ilvl))
             nil)
            (t
             ;; Build a fresh numPr with numId + (optional) ilvl child
             (let* ((np-class (find-class
                                (find-symbol "EG_PContentMath_alt0" pkg)
                                nil))
                    ;; The numPr complex-type. Look for either CT_NumPr or
                    ;; the generic content holder. wml's CT_NumPr is the
                    ;; correct one.
                    (numpr-class (find-class (find-symbol "CT_NumPr" pkg)))
                    (dn-class    (find-class (find-symbol "CT_DecimalNumber" pkg)))
                    (new-numpr   (make-instance numpr-class))
                    (new-numId-elt (make-instance dn-class))
                    (new-ilvl-elt  (and target-ilvl (make-instance dn-class)))
                    (children nil))
               (declare (ignore np-class))
               (cl-xml-vocabularies/xsd::record-parsed-element-name
                 new-numpr "numPr")
               (cl-xml-vocabularies/xsd::record-parsed-element-name
                 new-numId-elt "numId")
               (setf (slot-value new-numId-elt val-sym) target-numId)
               (push new-numId-elt children)
               (when new-ilvl-elt
                 (cl-xml-vocabularies/xsd::record-parsed-element-name
                   new-ilvl-elt "ilvl")
                 (setf (slot-value new-ilvl-elt val-sym) target-ilvl)
                 ;; OOXML convention: <w:ilvl/> appears before <w:numId/>
                 ;; in a numPr. Order matters for deterministic output.
                 (push new-ilvl-elt children))
               (setf (slot-value new-numpr content-sym) children)
               ;; Splice the new numPr into the pPr's content.
               ;;
               ;; POSITION IS LOAD-BEARING (2026-06-10): CT_PPr is a
               ;; schema SEQUENCE — numPr belongs after
               ;; pStyle/keepNext/keepLines/pageBreakBefore/framePr/
               ;; widowControl and BEFORE ind/spacing/jc/rPr. Word's
               ;; reader is strict where LibreOffice is lenient: a
               ;; numPr appended after rPr was read by some Word code
               ;; paths and ignored by others (numbering blank /
               ;; wrong-level symptoms; David's exemplar paragraphs
               ;; show pStyle→numPr→ind→rPr). Insert before the first
               ;; child that isn't allowed to precede numPr.
               (cond
                 (existing-numpr
                  (setf (slot-value ppr content-sym)
                        (substitute new-numpr existing-numpr ppr-content
                                    :test #'eq)))
                 (t
                  (let* ((pre-numpr '("pStyle" "keepNext" "keepLines"
                                      "pageBreakBefore" "framePr"
                                      "widowControl"))
                         (insert-at
                           (or (position-if
                                 (lambda (c)
                                   (not (member
                                          (or (cl-xml-vocabularies/xsd::lookup-parsed-element-name c)
                                              "")
                                          pre-numpr :test #'equal)))
                                 ppr-content)
                               (length ppr-content))))
                    (setf (slot-value ppr content-sym)
                          (append (subseq ppr-content 0 insert-at)
                                  (list new-numpr)
                                  (subseq ppr-content insert-at))))))
               (nav:bump-structural)
               `(:set-direct-numpr
                 :before ,before
                 :after (:numId ,target-numId :ilvl ,target-ilvl))))))))))

;;; -----------------------------------------------------------------
;;; Clone paragraph properties from a donor
;;; -----------------------------------------------------------------
;;;
;;; Where a per-paragraph attribute change would lose style-level
;;; properties (most commonly auto-numbering inherited from the old
;;; style but not declared by the new style), this action copies the
;;; entire pPr from a known-good donor onto the target. The donor is
;;; identified by a predicate; lookup is lazy and cached over the
;;; action's lifetime.
;;;
;;; The principle: when the document already contains a paragraph
;;; that renders correctly under the desired style, that paragraph
;;; IS the specification. Cloning its pPr replicates the spec; we
;;; don't have to reconstruct it from styles.xml + numbering.xml.
;;;
;;; Use case 1 (re-style with property preservation):
;;;   :action (clone-paragraph-properties
;;;             :from (and-pred (has-style \"LDClauseHeading\")
;;;                             (has-direct-numPr)))
;;; — re-styles target paragraphs to LDClauseHeading AND brings
;;; along the donor's <w:numPr> so auto-numbering keeps working.
;;;
;;; Use case 2 (repair broken auto-numbering):
;;;   :where (and-pred (has-style \"LDClauseHeading\") (broken-numbering-pred))
;;;   :action (clone-paragraph-properties
;;;             :from (and-pred (has-style \"LDClauseHeading\")
;;;                             (has-direct-numPr)))

(defun cursor-document-root (cursor)
  "Return the document-root CLOS instance reachable from CURSOR by
   walking back along the cursor's path. Empty path means the cursor
   IS the root."
  (let ((path (nav:cursor-path cursor)))
    (cond
      ((null path) (nav:cursor-node cursor))
      (t (nav:frame-parent (car (last path)))))))

(defun find-first-matching-cursor (root predicate)
  "Walk descendants of ROOT, return the FIRST cursor matching
   PREDICATE in document order. NIL if none. Read-only walk.

   PREDICATE errors are NOT swallowed. A match predicate that signals is
   a bug — it should return NIL for a non-match — and hiding the error as
   \"no match\" silently yields a wrong result (here: no donor found, so
   the transform quietly does nothing). That is the fail-dark class the
   pipeline audit removed; the error now propagates to the caller's error
   path, where run-fix records it as an action error."
  (let ((root-cursor (nav:enter root))
        (found nil))
    (nav:descendants-do
      root-cursor
      (lambda (cursor)
        (unless found
          (when (funcall predicate cursor)
            (setf found cursor)))))
    found))

(defun deep-clone-clos-instance (instance)
  "Deep-clone INSTANCE (a CLOS instance, typically of an
   xsd-complex-class). Walks bound slots; for each value:
     - standard-object   → recurse
     - list              → copy spine + recurse on each element
     - everything else   → share-reference (atoms: strings, symbols,
                           numbers, keywords are immutable enough to
                           share safely)

   Re-records the parsed-element-name on the copy so the serialiser
   emits the right local-name for the cloned subtree.

   Slot validation is skipped during the clone (the source already
   passed validation; re-validating would add cost without value)."
  (cond
    ((null instance) nil)
    ((typep instance 'standard-object)
     ;; Bind *skip-slot-validation* BEFORE make-instance so the
     ;; shared-initialize :before check on required attributes is
     ;; suppressed for the empty clone (we'll fill the slots
     ;; immediately after).
     (let ((cl-xml-vocabularies/xsd:*skip-slot-validation* t))
       (let* ((cls (class-of instance))
              (copy (make-instance cls)))
         ;; Preserve the parsed element-name (topic-map invariant —
         ;; element names live in a side-map keyed by instance, not
         ;; in the class).
         (let ((name (cl-xml-vocabularies/xsd::lookup-parsed-element-name
                       instance)))
           (when name
             (cl-xml-vocabularies/xsd::record-parsed-element-name copy name)))
         (dolist (slot (closer-mop:class-slots cls))
           (let ((sn (closer-mop:slot-definition-name slot)))
             (when (slot-boundp instance sn)
               (setf (slot-value copy sn)
                     (deep-clone-value (slot-value instance sn))))))
         copy)))
    (t instance)))

(defun deep-clone-value (v)
  "Helper for DEEP-CLONE-CLOS-INSTANCE: clone a slot value generically.
   Recurses via car/cdr (not mapcar) so improper cons cells used in
   alist representations (like extension-attrs entries
   '((symbol . string-value))') are handled correctly. mapcar would
   choke on a cons whose cdr is a string."
  (cond
    ((null v) nil)
    ((typep v 'standard-object) (deep-clone-clos-instance v))
    ((consp v)
     (cons (deep-clone-value (car v))
           (deep-clone-value (cdr v))))
    (t v)))

(defun clone-paragraph-properties (&key from)
  "Action: replace the target paragraph's <w:pPr> with a deep clone
   of a donor paragraph's pPr. The donor is the first paragraph in
   document order matching FROM (a predicate cursor → boolean).

   Donor lookup is lazy and cached via the action's closure — the
   first invocation walks the document; subsequent invocations reuse
   the cached donor.

   When the target has an existing pPr, it's substituted in-place
   (preserving order in the CT_P content list). When the target has
   no pPr, the cloned pPr is prepended (pPr is the first child by
   OOXML convention).

   Returns a record describing the change, or NIL when no donor was
   found or the cursor isn't a CT_P.

   Bumps *structural-version* (the cloned subtree introduces new
   structure even when an old pPr existed)."
  (unless from
    (error "clone-paragraph-properties: :FROM predicate is required"))
  (let ((donor-cache nil)
        (donor-resolved-p nil))
    (lambda (cursor)
      (let* ((node (nav:cursor-node cursor)))
        (unless (and (typep node 'standard-object)
                     (string= "CT_P"
                              (symbol-name (class-name (class-of node)))))
          (return-from clone-paragraph-properties nil))
        ;; Lazy donor resolution
        (unless donor-resolved-p
          (let ((root (cursor-document-root cursor)))
            (setf donor-cache (find-first-matching-cursor root from)
                  donor-resolved-p t)))
        (cond
          ((null donor-cache)
           (warn "clone-paragraph-properties: no donor matched :FROM predicate")
           nil)
          (t
           (let* ((donor-node (nav:cursor-node donor-cache))
                  (cls (class-of node))
                  (content-sym 'xsd:content)
                  (donor-content (and (slot-boundp donor-node content-sym)
                                      (slot-value donor-node content-sym)))
                  (donor-ppr (find-if
                               (lambda (c)
                                 (and (typep c 'standard-object)
                                      (string= "CT_PPr"
                                               (symbol-name
                                                 (class-name (class-of c))))))
                               donor-content)))
             (cond
               ((null donor-ppr)
                (warn "clone-paragraph-properties: donor paragraph has no pPr")
                nil)
               (t
                (let* ((target-content (and (slot-boundp node content-sym)
                                            (slot-value node content-sym)))
                       (target-ppr (find-if
                                     (lambda (c)
                                       (and (typep c 'standard-object)
                                            (string= "CT_PPr"
                                                     (symbol-name
                                                       (class-name (class-of c))))))
                                     target-content))
                       (cloned-ppr (deep-clone-clos-instance donor-ppr))
                       (cl-xml-vocabularies/xsd:*skip-slot-validation* t))
                  (cond
                    (target-ppr
                     (setf (slot-value node content-sym)
                           (substitute cloned-ppr target-ppr target-content
                                       :test #'eq)))
                    (t
                     (setf (slot-value node content-sym)
                           (cons cloned-ppr target-content))))
                  (nav:bump-structural)
                  `(:clone-paragraph-properties
                    :had-prior-ppr ,(not (null target-ppr))
                    :from-text ,(let ((tx (nav:text donor-cache)))
                                  (and tx
                                       (subseq tx 0
                                               (min 40 (length tx))))))))))))))))

;;; -----------------------------------------------------------------
;;; Survey / audit actions — record review items, don't mutate
;;; -----------------------------------------------------------------

(defun flag-for-review (kind &optional (recommendation nil))
  "Action: record CURSOR as a manual-review item rather than
   mutating. KIND is a keyword identifying the issue category
   (e.g. :ldclause-reads-as-instruction); RECOMMENDATION is a
   human-readable suggestion.

   Returns a record with the cursor's text and surrounding
   context — the run-pipeline machinery picks this up into the
   errata's flagged-list.

   This action lets surveys/audits use the same DSL as fixes;
   their effect is to populate a review queue rather than mutate."
  (lambda (cursor)
    `(:flag :kind ,kind
            :recommendation ,recommendation
            :text ,(nav:text cursor)
            :style ,(cursor-style cursor))))
