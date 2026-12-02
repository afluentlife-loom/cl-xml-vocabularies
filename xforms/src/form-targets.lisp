;;;; xforms/src/form-targets.lisp — what every compiler target reads of the
;;;; running model: the per-control state, pending as distinct from invalid
;;;; (form partial validation, intel-fe E1, 2026-10-22;
;;;; docs/backlog/form-partial-validation.xhtml, "What the emitters would
;;;; need").
;;;;
;;;; ONE OWNER PER SHAPE. The three targets read one projection of the model,
;;;; each in its own spelling:
;;;;   - AppKit: the generic adapter's KVC values (APPKIT-STATE-VALUES), named
;;;;     by the class manifest the emitter wrote — the KVC names are
;;;;     appkit.xsl's to spell, never respelt here;
;;;;   - SwiftUI: "KEY MIP VALUE" lines (STATE-LINE), a snapshot
;;;;     (CONTROL-STATE-LINES) and the change feed's batches
;;;;     (FEED-BATCH-LINES), which the emitted FormStates decodes;
;;;;   - HTML: a control-states document (CONTROL-STATES-DOCUMENT), which
;;;;     html.xsl renders and its feed client keeps up to date from the same
;;;;     lines.
;;;; Each spells a validity through VALIDITY-NAME, so pending reaches every
;;;; target as pending.

(in-package #:cl-xml-vocabularies-xforms)

(defun validity-name (validity)
  "VALIDITY (:VALID, :PENDING or :INVALID; VALIDITY) as every target spells
   it: valid, pending, invalid."
  (ecase validity (:valid "valid") (:pending "pending") (:invalid "invalid")))

(defun node-judgement-unit (fm node)
  "NODE's unit state in its model's schema judgement (XSD:UNIT-STATE), or
   NIL when no schema judges it (intel-fe E2, 2026-10-22)."
  (let* ((model (node-model fm node))
         (j (and model (cdr (assoc (node-document-root node) (fm-model-judgements model))))))
    (and j (xsd:unit-state j node))))

(defun completion-item-words (item)
  "A completion item — the engine's (:ELEMENT URI LOCAL), (:ATTRIBUTE URI
   LOCAL), (:VALUE TYPE-URI TYPE-LOCAL) or (:ANY CONSTRAINT) — in the
   schema's own names: an element's local name, an attribute's as @local, a
   type's local name, * for a wildcard. Nothing else is worded, so a hint
   never invents text."
  (ecase (first item)
    (:element (third item))
    (:attribute (format nil "@~a" (third item)))
    (:value (third item))
    (:any "*")))

(defun unit-orientation (unit node)
  "What UNIT (NODE's unit state in a judgement, or NIL) says a control needs
   and assumed, worded (COMPLETION-ITEM-WORDS): (:NEEDS WORDS :ASSUMED
   WORDS). NEEDS is UNIT's completion set; ASSUMED the particles a recovery
   took to be present, on UNIT or on its parent's with NODE the child it
   admitted. The one reading of a judgement's orientation, for a form's
   control and for a fragment checked \"valid so far\" (intel-fe E3)."
  (let ((parent (and unit (xsd:unit-parent unit))))
    (list :needs (remove-duplicates (mapcar #'completion-item-words (and unit (xsd:unit-completion unit)))
                                    :test #'string= :from-end t)
          :assumed (remove-duplicates
                    (loop for r in (append (and unit (xsd:unit-recoveries unit))
                                           (and parent (remove-if-not (lambda (r) (eq (xsd:recovery-child r) node))
                                                                      (xsd:unit-recoveries parent))))
                          append (mapcar #'completion-item-words (xsd:recovery-assumed r)))
                    :test #'string= :from-end t))))

(defun node-orientation (fm node)
  "NODE's orientation as a control shows it (the backlog's four parts:
   where is the control; what is expected, what was assumed, and the value
   as written): (:NEEDS WORDS :ASSUMED WORDS :VALUE TEXT), UNIT-ORIENTATION
   of NODE's unit in its model's judgement. NEEDS is, for a node pending
   only on its required property, NODE's own name. VALUE is NODE's value as
   written, kept when it is invalid (the backlog: \"an invalid value stays
   in place as written\")."
  (let ((o (unit-orientation (node-judgement-unit fm node) node)))
    (when (and (null (getf o :needs)) (eq (validity fm node) :pending) (required-p fm node)
               (zerop (length (nav:string-value node))))
      (setf (getf o :needs) (list (nav:local-name node))))
    (list :needs (getf o :needs) :assumed (getf o :assumed) :value (nav:string-value node))))

(defun orientation-hint (orientation)
  "ORIENTATION (NODE-ORIENTATION) as the one hint every target shows:
   \"still needs: A, B\" and \"assumed: C\", joined by \"; \", or \"\" when
   nothing is needed or assumed."
  (format nil "~{~a~^; ~}"
          (remove nil (list (and (getf orientation :needs)
                                 (format nil "still needs: ~{~a~^, ~}" (getf orientation :needs)))
                            (and (getf orientation :assumed)
                                 (format nil "assumed: ~{~a~^, ~}" (getf orientation :assumed)))))))

(defun object-state (fm e rctx)
  "The run-time control or group E's state in RCTX when it is bound to a
   node: (:KEY K :UI control|group :ITEM ITEMS :NODE N :VALIDITY V
   :RELEVANT R :REQUIRED Q :READONLY O :HINT H :VALUE TEXT), else NIL.
   ITEMS is the repeat items the object stands in (NIL at top level); V is
   NODE's validity of three; H its orientation worded (ORIENTATION-HINT,
   intel-fe E2) and TEXT its value as written."
  (let ((node (and (member (ir-name e) '("control" "group") :test #'string=)
                   (bound-element-p e)
                   (first (ui-binding-nodes fm e rctx)))))
    (when node
      (list :key (attr e "key") :ui (ir-name e) :item (mapcar #'cdr rctx) :node node
            :validity (validity fm node) :relevant (relevant-p fm node)
            :required (required-p fm node) :readonly (readonly-p fm node)
            :hint (orientation-hint (node-orientation fm node))
            :value (nav:string-value node)))))

(defun control-states (fm)
  "The per-control state: OBJECT-STATE of each run-time control and group
   bound to a node, in document order."
  (loop for (e . rctx) in (ui-objects fm)
        for s = (object-state fm e rctx)
        when s collect s))

(defun form-submittable-p (fm)
  "Nothing relevant pending or invalid: what a submit control's enabling
   reads. VALIDATE lists a pending node (at submission pending counts as
   invalid, afl-fp P5); a non-relevant node is not submitted (XForms 1.1
   §11.2), so it does not block."
  (notany (lambda (d) (relevant-p fm (getf d :node))) (validate fm)))

(defun state-line (key mip value)
  "One state entry as the targets' decoders read it: \"KEY MIP VALUE\". MIP
   is relevant, readonly, required, valid (true / false), validity (valid,
   pending, invalid), or — orientation, intel-fe E2 — hint or value, whose
   VALUE is text with \\ written \\\\ and a newline \\n, so that one entry
   is one line; or — the form's structure, intel-xsw X1 — items and index
   (a repeat's item count and index, integers), case (a switch's selected
   case's key), choices (an itemset's items, text as a hint's is) and label
   (a label from the data, LABEL-LINES, text as a hint's is)."
  (format nil "~a ~(~a~) ~a" key mip
          (case mip
            (:validity (validity-name value))
            ((:hint :value :choices :label)
             (with-output-to-string (out)
               (loop for c across value
                     do (case c
                          (#\\ (write-string "\\\\" out))
                          (#\Newline (write-string "\\n" out))
                          (t (write-char c out))))))
            ((:items :index :case) value)
            (t (if value "true" "false")))))

(defun state-entry-lines (key s)
  "The entries of one object state S (OBJECT-STATE) under the feed key KEY:
   its relevant, readonly, required, valid and validity entries, then its
   hint and, for a control, its value as written (intel-fe E2)."
  (append (loop for mip in '(:relevant :readonly :required)
                collect (state-line key mip (getf s mip)))
          (list (state-line key :valid (eq (getf s :validity) :valid))
                (state-line key :validity (getf s :validity))
                (state-line key :hint (getf s :hint)))
          ;; a group's string value is its descendants' text run
          ;; together, written by nobody: only a control has a
          ;; value as written
          (and (equal (getf s :ui) "control")
               (list (state-line key :value (getf s :value))))))

(defun control-state-lines (fm)
  "A snapshot of every top-level control's state as STATE-LINEs
   (STATE-ENTRY-LINES of each)."
  (loop for s in (control-states fm)
        unless (getf s :item)
          append (state-entry-lines (getf s :key) s)))

(defun feed-batch-lines (fm batch)
  "BATCH's entries as STATE-LINEs, one per top-level control bound to the
   entry's node, so a target decodes the model's own feed per control: its
   state entries (form-feed.lisp's (BIND-KEY NODE MIP NEW)) in the feed's
   order, then its value changes, as written; then every control's hint
   (intel-fe E2). The hints are a snapshot, not a difference: a group's
   completion set moves with an edit beneath it that no state entry of the
   group's names (still pending, now needing one name fewer)."
  (let ((states (remove-if (lambda (s) (getf s :item)) (control-states fm))))
    (append
     (loop for (nil node mip new) in (getf batch :states)
           append (loop for s in states
                        when (eq (getf s :node) node)
                          collect (state-line (getf s :key) mip new)))
     (loop for (nil . node) in (getf batch :values)
           append (loop for s in states
                        when (and (eq (getf s :node) node) (equal (getf s :ui) "control"))
                          collect (state-line (getf s :key) :value (getf s :value))))
     (loop for s in states collect (state-line (getf s :key) :hint (getf s :hint))))))

(defun item-key (key positions)
  "KEY inside the repeat items at POSITIONS (1-based, the outermost repeat
   first) as every target's feed and controller key it: KEY@1.2, and KEY
   itself at top level (intel-xsw X1, 2026-10-22)."
  (if positions (format nil "~a@~{~d~^.~}" key positions) key))

(defun item-positions (fm e rctx)
  "The positions, outermost first, of the repeat items RCTX binds around
   the run-time UI object E, each in its repeat's collection."
  (reverse (loop for tail on rctx
                 for (rkey . node) = (car tail)
                 for repeat = (find rkey (ir-ancestors e) :key (lambda (a) (attr a "key")) :test #'equal)
                 collect (1+ (or (position node (repeat-items fm repeat (cdr tail))) -1)))))

(defun object-feed-key (fm e rctx)
  "The run-time UI object E's key in the feed: ITEM-KEY of its IR key and
   its ITEM-POSITIONS."
  (item-key (attr e "key") (item-positions fm e rctx)))

(defun itemset-choices (fm control rctx)
  "The items of CONTROL's itemsets (XForms 1.1 §9.3.3) in RCTX as one text,
   a line per item: its value, a tab, its label — each the string value of
   the template's label or value bound in the item's context, its value
   expression evaluated there, or its inline text."
  (format nil "~{~a~^~%~}"
          (loop for itemset in (named-children control "itemset")
                for template = (first (named-children itemset "template"))
                append (loop for item in (ui-binding-nodes fm itemset rctx)
                             collect (flet ((text (name)
                                              (let ((s (and template (first (named-children template name)))))
                                                (cond ((null s) "")
                                                      ((or (attr s "ref") (attr s "bind"))
                                                       (let ((n (first (ui-binding-nodes fm s rctx item))))
                                                         (if n (nav:string-value n) "")))
                                                      ((named-children s "expression")
                                                       (fm-string fm (attr (first (named-children s "expression")) "expr")
                                                                  item :on-error :value))
                                                      (t (or (attr s "text") ""))))))
                                       (format nil "~a~c~a" (text "value") #\Tab (text "label")))))))

(defun output-value-lines (fm e rctx key)
  "An unbound output's value entry: its value expression evaluated by the
   model in E's in-scope context (XForms 1.1 §8.1.5), or NIL."
  (let ((x (and (equal (attr e "kind") "output") (not (bound-element-p e))
                (find "value" (named-children e "expression") :key (lambda (x) (attr x "attribute")) :test #'equal))))
    (and x (list (state-line key :value (fm-string fm (attr x "expr") (in-scope-context fm e rctx) :on-error :value))))))

(defun label-lines (fm e rctx key)
  "A label from the data's entry: when E's label has a binding (XForms 1.1
   §8.2.1, label ref or bind), the string value of the first node it
   selects, \"\" for none, as an item's label is read (ITEMSET-CHOICES);
   NIL for a label of fixed text."
  (let ((label (first (named-children e "label"))))
    (and label (or (attr label "ref") (attr label "bind"))
         (let ((n (first (ui-binding-nodes fm label rctx))))
           (list (state-line key :label (if n (nav:string-value n) "")))))))

(defun item-state-lines (fm e rctx key)
  "Inside a repeat item (RCTX not empty), the state entries of E under KEY
   (STATE-ENTRY-LINES of its OBJECT-STATE); NIL at top level, where
   CONTROL-STATE-LINES gives them."
  (and rctx (let ((s (object-state fm e rctx))) (and s (state-entry-lines key s)))))

(defun object-structure-lines (fm e rctx)
  "The structure entries of the run-time UI object E (FORM-STRUCTURE-LINES)."
  (let ((key (object-feed-key fm e rctx)) (name (ir-name e)))
    (cond ((string= name "repeat")
           (list (state-line key :items (length (repeat-items fm e rctx)))
                 (state-line key :index (repeat-index fm e rctx))))
          ((string= name "switch")
           (let ((c (selected-case fm e rctx))) (and c (list (state-line key :case (attr c "key"))))))
          ((string= name "control")
           (append (and (named-children e "itemset")
                        (list (state-line key :choices (itemset-choices fm e rctx))))
                   (output-value-lines fm e rctx key)
                   (label-lines fm e rctx key)
                   (item-state-lines fm e rctx key)))
          ((string= name "group") (item-state-lines fm e rctx key)))))

(defun form-structure-lines (fm)
  "The form's structure as STATE-LINEs, a snapshot beside CONTROL-STATE-
   LINES (intel-xsw X1, 2026-10-22): each run-time repeat's items (its
   collection's size) and index (XForms 1.1 §9.3.1), each switch's case
   (its selected case's key, XForms 1.1 §9.2.1), each select's and
   select1's choices (ITEMSET-CHOICES), an unbound output's value
   (OUTPUT-VALUE-LINES), and every control and bound group inside a repeat
   item (ITEM-STATE-LINES) — each keyed OBJECT-FEED-KEY, KEY@ITEM inside a
   repeat."
  (loop for (e . rctx) in (ui-objects fm)
        append (object-structure-lines fm e rctx)))

(defun feed-key-object (fm key)
  "The run-time UI object a target's KEY names (OBJECT-FEED-KEY's inverse):
   (ELEMENT . RCTX), or NIL."
  (find key (ui-objects fm) :key (lambda (o) (object-feed-key fm (car o) (cdr o))) :test #'equal))

(defun form-controller-action (fm verb key &optional value)
  "A target's action, as its FormController sends it (swiftui.xsl's
   protocol; html.xsl's feed client), performed on FM — the in-process
   model as every target's controller (intel-xsw X1, 2026-10-22). VERB
   :SET-VALUE writes VALUE to KEY's bound node as the user's input
   (FORM-MODEL-INPUT); :ACTIVATE dispatches DOMActivate to KEY's control
   (XForms 1.1 §4.6.8); :SET-INDEX sets the repeat KEY's index to VALUE
   (SET-INDEX-OF). KEY is a feed key (OBJECT-FEED-KEY). NIL when KEY names
   nothing the verb applies to."
  (let ((o (feed-key-object fm key)))
    (when o
      (destructuring-bind (e . rctx) o
        (ecase verb
          (:set-value (let ((node (first (ui-binding-nodes fm e rctx))))
                        (and node (progn (form-model-input fm node value) t))))
          (:activate (run-operation fm (lambda () (dispatch-event fm "DOMActivate" e :rctx rctx)))
           t)
          (:set-index (and (string= (ir-name e) "repeat")
                           (progn (set-index-of fm e rctx value) t))))))))

(defun xml-attribute-text (value)
  "VALUE escaped for a double-quoted XML attribute."
  (with-output-to-string (out)
    (loop for c across (princ-to-string value)
          do (case c
               (#\& (write-string "&amp;" out))
               (#\< (write-string "&lt;" out))
               (#\" (write-string "&quot;" out))
               (#\Newline (write-string "&#10;" out))
               (t (write-char c out))))))

(defun control-states-document (fm)
  "CONTROL-STATES as the document html.xsl reads: <control-states
   submittable=…><control key=… [item=…] validity=… required=… relevant=…
   readonly=… value=… hint=…/>…</control-states>, ITEM the repeat items'
   positions, VALUE as written and HINT the orientation (intel-fe E2)."
  (dom:parse-xml
   (coerce
    (with-output-to-string (out)
      (format out "<control-states submittable=\"~:[false~;true~]\">" (form-submittable-p fm))
      (dolist (s (control-states fm))
        (format out "<control key=\"~a\"~@[ item=\"~a\"~] validity=\"~a\" required=\"~:[false~;true~]\" relevant=\"~:[false~;true~]\" readonly=\"~:[false~;true~]\" value=\"~a\" hint=\"~a\"/>"
                (xml-attribute-text (getf s :key))
                (and (getf s :item) (length (getf s :item)))
                (validity-name (getf s :validity))
                (getf s :required) (getf s :relevant) (getf s :readonly)
                (xml-attribute-text (getf s :value)) (xml-attribute-text (getf s :hint))))
      (write-string "</control-states>" out))
    '(simple-array character (*)))))

(defun appkit-state-values (fm manifest)
  "The generic adapter's values for MANIFEST's state keys (the class
   manifest appkit.xsl wrote, a document): ((KVC-NAME . VALUE) …) for each
   key serving validity (VALIDITY-NAME of the control's node), hint (its
   ORIENTATION-HINT), value (its value as written, kept when invalid; intel-
   fe E2) or submittable (FORM-SUBMITTABLE-P). The names are the
   manifest's."
  (let ((states (remove-if (lambda (s) (getf s :item)) (control-states fm))))
    (flet ((state-of (control) (find control states :key (lambda (s) (getf s :key)) :test #'equal)))
      (loop for key in (subtree-elements manifest)
            for serves = (and (equal (nav:local-name key) "key") (attr key "serves"))
            for s = (state-of (attr key "control"))
            when (equal serves "validity")
              collect (cons (attr key "name") (and s (validity-name (getf s :validity))))
            when (member serves '("hint" "value") :test #'equal)
              collect (cons (attr key "name") (and s (getf s (if (equal serves "hint") :hint :value))))
            when (equal serves "submittable")
              collect (cons (attr key "name") (form-submittable-p fm))))))

(defun subtree-validity (fm node)
  "The worst validity of three over NODE, its descendant elements and their
   attributes: :INVALID over :PENDING over :VALID — a page's (a group's)
   state, judged alone (the backlog's second use: \"One page's subtree can
   be validated\"; intel-fe E3, 2026-10-22)."
  (let ((vs (mapcar (lambda (n) (validity fm n))
                    (cons node (and (eq (nav:node-type node) :element)
                                    (loop for e in (subtree-elements node) collect e append (nav:attributes e)))))))
    (cond ((member :invalid vs) :invalid) ((member :pending vs) :pending) (t :valid))))

(defun report-path (fm node)
  "NODE's path as a report names it: its unit's path in the schema
   judgement (the validator's own), else /local/local… from its instance's
   root."
  (let ((unit (node-judgement-unit fm node)))
    (if unit
        ;; a unit's path may be the validator's deferred path, built only
        ;; when written (its print-object): written here, as text
        (format nil "~a" (xsd:unit-path unit))
        (format nil "~{/~a~}"
                (reverse (loop for n = node then (nav:parent-node n)
                               while (and n (member (nav:node-type n) '(:element :attribute)))
                               collect (if (eq (nav:node-type n) :attribute)
                                           (format nil "@~a" (nav:local-name n))
                                           (nav:local-name n))))))))

(defun draft-report (fm)
  "A half-done form saved as a draft (the backlog's second use: \"a
   half-done instance saved. Pending obligations are allowed; only
   violations are reported\"; intel-fe E3, 2026-10-22): (:INSTANCES TEXTS
   :VIOLATIONS PATHS :PENDING PATHS :SUBMITTABLE BOOLEAN). INSTANCES is each
   instance document serialized, the draft itself, saved whatever its state;
   VIOLATIONS the report — each invalid node (VALIDATE's, by REPORT-PATH);
   PENDING what is still to fill, which does not stop the save; SUBMITTABLE
   FORM-SUBMITTABLE-P: submission refuses while anything is pending."
  (let ((diagnostics (validate fm)))
    (flet ((paths (validity)
             (loop for d in diagnostics
                   when (eq (validity fm (getf d :node)) validity)
                     collect (report-path fm (getf d :node)))))
      (list :instances (loop for model in (form-model-models fm)
                             append (loop for i in (fm-model-instances model)
                                          for doc = (fm-instance-document i)
                                          when doc
                                            collect (eval:evaluate-xpath
                                                     "serialize(.)"
                                                     :environment (eval:make-environment :context-item doc))))
            :violations (paths :invalid)
            :pending (paths :pending)
            :submittable (form-submittable-p fm)))))

(defun valid-so-far (node schema)
  "NODE — an element, which need not be its document's root — checked
   \"valid so far\" against SCHEMA, a list of vocabularies (SCHEMA-
   VOCABULARY): the backlog's third use, \"A backend checks part of an
   instance for 'valid so far' and answers with what would complete it\"
   (intel-fe E3, 2026-10-22). Returns (:VERDICT V :COMPLETE-WITH ((PATH
   :NEEDS WORDS :ASSUMED WORDS) …) :VIOLATIONS ((PATH CODE) …)): V is
   XSD:PARTIAL-VALIDATE's judgement verdict; COMPLETE-WITH each unit, in
   document order, whose completion set or recovery names something to
   insert, worded as a control's hint is (UNIT-ORIENTATION); VIOLATIONS each
   finding nothing but a change to what was written discharges."
  (let* ((j (xsd:partial-validate node schema))
         (nodes (remove-duplicates
                 (loop for e in (subtree-elements node) collect e append (nav:attributes e)))))
    (list :verdict (xsd:judgement-verdict j)
          :complete-with (loop for n in nodes
                               for unit = (xsd:unit-state j n)
                               for o = (and unit (unit-orientation unit n))
                               when (and o (or (getf o :needs) (getf o :assumed)))
                                 ;; a path written as text (REPORT-PATH)
                                 collect (list* (format nil "~a" (xsd:unit-path unit)) o))
          :violations (loop for f in (xsd:judgement-findings j)
                            when (eq (xsd:finding-disposition f) :violated)
                              collect (list (format nil "~a" (xsd:finding-path f)) (xsd:finding-code f))))))
