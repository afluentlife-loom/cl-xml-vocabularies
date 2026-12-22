;;;; xforms/openui/translate.lisp — OpenUI Lang statements to an XForms 1.1
;;;; document, for a FIXED, DECLARED component library (+LIBRARY+), over an
;;;; owned model (layers.lisp).
;;;;
;;;; WHERE EACH THING GOES
;;;;   $name naming an owned bind   the model's node: a control binds it
;;;;                                (bind="name"), an expression reads its path
;;;;   $name declared in the program  a node of the interface's instance
;;;;                                (instance('ui')/name), its default the
;;;;                                declared literal, typed by it
;;;;   a plain statement computing a value from state  a calculate bind on a
;;;;                                node of the interface's instance (section
;;;;                                5.1 of the specification: such a statement
;;;;                                follows its inputs)
;;;;   a rule object on a field of the interface's instance  required and
;;;;                                constraint on that node's bind
;;;;   cond ? A : B over components  each branch a group bound to a node of
;;;;                                the interface's instance whose relevant is
;;;;                                the condition (or its negation)
;;;;   @Set, @Reset                 setvalue
;;;;   name = Query(tool, args, default[, seconds])  an instance named by the
;;;;                                statement, holding the default until a
;;;;                                submission (replace="instance") fills it,
;;;;                                sent when the form is ready and again when a
;;;;                                control writing an argument changes; the
;;;;                                arguments an instance of their own, each a
;;;;                                literal or a calculate; a refresh interval
;;;;                                marked on the submission (oui:every) for the
;;;;                                host's clock
;;;;   name = Mutation(tool, args)  a submission of its arguments (over an owned
;;;;                                model, of the model's data, which its binds
;;;;                                gate); its response in an instance of its own
;;;;   @Run(query or mutation)      send
;;;;   q.field, rows.field (pluck)  a child step; an array's elements are item
;;;;                                children; @Filter a predicate, @Sort XPath
;;;;                                3.1's sort, @First/@Last a position
;;;;   @Each(rows, "v", template)   a repeat over the rows, v the item (context())
;;;;   Table(columns)               a header of outputs and a repeat of outputs
;;;;                                over the one array its columns read; the
;;;;                                samples' Table(columns, rows) literal rows in
;;;;                                an instance of the interface's own
;;;;   @OpenUrl                     load
;;;; and everything else is reported as having NO HOME in the declared
;;;; library, with why. Layout props (direction, gap, align, justify, wrap,
;;;; variant, size) are the substrate's, never in the compiled form: they are
;;;; reported as dropped presentation, not as constructs without a home.
;;;;
;;;; WHAT IS REFUSED (the interface may not weaken the owned model): a rule
;;;; object relaxing or adding to an owned node's rules (:DROP-REQUIRED,
;;;; :OVERRIDE-CONSTRAINT), a state declaration naming an owned node
;;;; (:OVERRIDE-CALCULATE when the model calculates it, else
;;;; :REDECLARE-MODEL-NODE), @Set or @Reset of an owned node the model may make
;;;; readonly or calculates (:WRITE-READONLY), a $name neither declared nor
;;;; owned (:UNDECLARED-NODE; the specification would declare it with null),
;;;; a Query or Mutation whose response would land in a node the model may
;;;; make readonly or calculates (:WRITE-READONLY) or in a model instance the
;;;; model does not declare host-filled (:FILL-UNDECLARED-INSTANCE).

(in-package #:cl-xml-vocabularies-xforms-openui)

;;; ── The declared library ──────────────────────────────────────────────

(defparameter +library+
  '(;; containers
    ("Stack"      :group     (children direction gap align justify wrap))
    ("Card"       :group     (children variant direction gap align justify wrap))
    ("Buttons"    :group     (buttons direction))
    ("Form"       :form      (name buttons fields))
    ("Accordion"  :group     (items))
    ("AccordionItem" :labelled-group (value trigger content))
    ("Callout"    :callout   (variant title description visible))
    ("TextCallout" :callout  (variant title description))
    ("Tabs"       :switch    (items))
    ("TabItem"    :case      (value trigger content))
    ("Modal"      :modal     (title open children size))
    ;; text
    ("CardHeader" :header    (title subtitle))
    ("TextContent" :output   (text size))
    ("Tag"        :output    (text icon size variant))
    ("MarkDownRenderer" :output (text variant))
    ("Separator"  :presentation (orientation decorative))
    ;; fields
    ("FormControl" :field    (label input hint))
    ("Input"      :input     (name placeholder type rules value))
    ("TextArea"   :textarea  (name placeholder rows rules value))
    ("Select"     :select1   (name items placeholder rules value size))
    ("SelectItem" :item      (value label))
    ("RadioGroup" :radio     (name items value rules))
    ("RadioItem"  :item3     (label description value))
    ("CheckBoxGroup" :select (name items rules value))
    ("CheckBoxItem" :item4   (label description name defaultChecked))
    ("SwitchGroup" :switches (name items variant value))
    ("SwitchItem" :switch-item (label description name defaultChecked))
    ;; triggers
    ("Button"     :trigger   (label action variant type size))
    ;; host data shown: a repeat of outputs over a Query's rows (Table(columns)),
    ;; or over literal rows (the samples' older Table(columns, rows))
    ("Table"      :table     (columns rows))
    ("Col"        :col       (label data type)))
  "The declared library: each OpenUI component the translator gives a home,
   its XForms shape, and its props in positional order (the reference
   library's Zod key order at the commit the fixtures were read from).
   Anything else is NO HOME. Form's fields and buttons are found by shape,
   since the benchmark samples write the older order Form(name, fields,
   buttons).")

(defparameter +presentation-props+
  '(direction gap align justify wrap variant size orientation decorative rows icon)
  "Props whose meaning is look and feel: the substrate's, dropped and reported.")

(defun library-entry (name) (assoc name +library+ :test #'string=))

;;; ── The translation ───────────────────────────────────────────────────

(defclass translation ()
  ((model :initarg :model :reader translation-model)
   (statements :initform (make-hash-table :test 'equal) :reader translation-statements
               :documentation "Name to statement, the later winning (section 2.4).")
   (order :initform '() :accessor translation-order)
   (mode :initarg :mode :initform :final :reader translation-mode
         :documentation ":FINAL refuses an undeclared $name; :STREAMING reads it as null.")
   (report :initform '() :accessor translation-report
           :documentation "(:STATEMENT S :CONSTRUCT C :STATUS ST :WHY W), ST one of
:HOME :NO-HOME :DROPPED :NOTE, in the order met.")
   (refusals :initform '() :accessor translation-refusals
             :documentation "(CODE DETAIL STATEMENT), in the order met.")
   (layout-warnings :initform '() :accessor translation-layout-warnings
                    :documentation "(CODE DETAIL WHERE), the refusals' shape: what
FIT-TRANSLATION found when it estimated the form on its device classes (it
was paged; or it still will not fit, naming the class and the controls below
the fold). Empty until FIT-TRANSLATION runs.")
   (ui-nodes :initform '() :accessor ui-nodes
             :documentation "(PATH-LIST . DEFAULT) for each node of the interface's instance.")
   (ui-binds :initform '() :accessor ui-binds
             :documentation "(PATH-LIST . PLIST) for each bind on it.")
   (model-extras :initform '() :accessor model-extras)
   (host :initform (make-hash-table :test 'equal) :reader translation-host
         :documentation "Each Query's or Mutation's statement name to where its
response lands: (:PATH XPATH :TYPE TYPE :SHAPE SHAPE :SUBMISSION ID).")
   (host-instances :initform '() :accessor host-instances
                   :documentation "The interface's instances besides its UI state, as
markup: a Query's or Mutation's result, its arguments, a literal table's rows.")
   (value-sends :initform (make-hash-table :test 'equal) :reader value-sends
                :documentation "A $name to the submissions of the Queries whose
arguments read it: the control that writes it sends them again on a change.")
   (host-text :initform nil :accessor translation-host-text
              :documentation "TEXT lowered for this processor's host (HOST-TEXT).")
   (host-document :initform nil :accessor translation-host-document)
   (ids :initform (make-hash-table :test 'equal) :reader translation-ids)
   (counter :initform (make-hash-table :test 'equal) :accessor translation-counter
            :documentation "STATEMENT/PREFIX to the last number GENSYM-ID gave.")
   (current :initform nil :accessor translation-current)
   (visiting :initform '() :accessor translation-visiting)
   (form :initform nil :accessor translation-form)
   (text :initform nil :accessor translation-text)
   (document :initform nil :accessor translation-document)
   (verdict :initform nil :accessor translation-verdict))
  (:documentation "One program translated: the document, what had a home, what was refused."))

(defvar *tr*)

(defun note (status construct why)
  (push (list :statement (translation-current *tr*) :construct construct :status status :why why)
        (translation-report *tr*)))

(defun refusal (code fmt &rest args)
  (push (list code (apply #'format nil fmt args) (translation-current *tr*))
        (translation-refusals *tr*))
  nil)

(defun gensym-id (prefix)
  "A fresh name, numbered within the statement being translated, so that a
   statement's names do not depend on which other statements have arrived
   (the streaming harness compares frames by them)."
  (let* ((stmt (or (translation-current *tr*) "top"))
         (key (format nil "~a/~a" stmt prefix))
         (table (translation-counter *tr*)))
    (format nil "~a~a-~d" prefix (ncname stmt) (incf (gethash key table 0)))))

(defun ncname (s)
  (let ((clean (substitute-if #\- (lambda (c) (not (or (alphanumericp c) (member c '(#\- #\_ #\.))))) s)))
    (if (or (zerop (length clean)) (not (or (alpha-char-p (char clean 0)) (char= (char clean 0) #\_))))
        (concatenate 'string "n-" clean)
        clean)))

(defun esc (s)
  (with-output-to-string (o)
    (loop for c across (princ-to-string s)
          do (case c (#\& (write-string "&amp;" o)) (#\< (write-string "&lt;" o))
                   (#\> (write-string "&gt;" o)) (#\" (write-string "&quot;" o))
                   (t (write-char c o))))))

(defun claim-id (want)
  "WANT as a document-unique id (an owned bind's id is never reused)."
  (let ((id (ncname want)))
    (loop while (or (gethash id (translation-ids *tr*))
                    (owned-bind (translation-model *tr*) id)
                    (string= id +ui-instance-id+))
          do (setf id (format nil "c-~a" id)))
    (setf (gethash id (translation-ids *tr*)) t)
    id))

;;; the interface's instance

(defun ui-path (path-list)
  (format nil "instance('~a')/~{~a~^/~}" +ui-instance-id+ path-list))

(defun ensure-ui-node (path-list &optional (default ""))
  (unless (assoc path-list (ui-nodes *tr*) :test #'equal)
    (setf (ui-nodes *tr*) (append (ui-nodes *tr*) (list (cons path-list default)))))
  (ui-path path-list))

(defun ui-bind (path-list key value)
  (let ((cell (assoc path-list (ui-binds *tr*) :test #'equal)))
    (unless cell
      (setf cell (cons path-list '()))
      (setf (ui-binds *tr*) (append (ui-binds *tr*) (list cell))))
    (if (eq key :constraint)
        (unless (loop for (k v) on (cdr cell) by #'cddr thereis (and (eq k :constraint) (equal v value)))
          (setf (cdr cell) (append (cdr cell) (list :constraint value))))
        (setf (getf (cdr cell) key) value))))

;;; ── Expressions to XPath ──────────────────────────────────────────────

(define-condition no-home (error) ((what :initarg :what :reader no-home-what)
                                   (why :initarg :why :reader no-home-why)))

(defun no-home (what why) (error 'no-home :what what :why why))

(defun xp-string (s)
  (format nil "'~a'" (cl-ppcre:regex-replace-all "'" s "''")))

(defun xp-number (n)
  (if (integerp n) (format nil "~d" n)
      (let ((*read-default-float-format* 'double-float)) (format nil "~f" n))))

(defun state-declaration (name)
  (let ((s (gethash name (translation-statements *tr*))))
    (and s (eq (statement-kind s) :state) s)))

(defun literal-type (v)
  (cond ((stringp v) :string) ((numberp v) :number) ((member v '(:true :false)) :bool-node) (t :string)))

(defun state-ref (name)
  "$NAME read: (values XPATH TYPE). An owned bind's by its context-free path
   (OWNED-BIND-REF): the expression may be evaluated on a node of another
   instance (a Query's argument, a condition, a row)."
  (let* ((bare (subseq name 1))
         (ob (owned-bind (translation-model *tr*) bare))
         (decl (state-declaration name)))
    (cond (ob (values (owned-bind-ref ob) (bind-value-type ob)))
          (decl (values (ui-path (list (ncname bare))) (literal-type (statement-expr decl))))
          ((eq (translation-mode *tr*) :streaming) (values "()" :string))
          (t (refusal :undeclared-node "~a is neither declared by the program nor a bind of the model" name)
             (values "()" :string)))))

(defun truthy (x type)
  (ecase type
    (:boolean x)
    ;; host data: a record or rows read by path, true when there is any
    (:nodes (format nil "boolean(~a)" x))
    (:bool-node (format nil "(string(~a) = 'true')" x))
    (:number (format nil "(number(~a) != 0)" x))
    (:string (format nil "(string-length(string(~a)) > 0)" x))))

(defun num (x type) (if (eq type :number) x (format nil "number(~a)" x)))

(defvar *visit* nil)

(defvar *each* '()
  "The variables of the @Each repeats being translated, the innermost first:
   inside a repeat its variable is the repeat item, context().")

(defun reads-state-p (e)
  (cond ((atom e) nil)
        ((eq (first e) :state) t)
        ((eq (first e) :ref)
         (let ((s (gethash (second e) (translation-statements *tr*))))
           (and s (not (member (second e) *visit* :test #'string=))
                (let ((*visit* (cons (second e) *visit*))) (reads-state-p (statement-expr s))))))
        (t (some #'reads-state-p (rest e)))))

(defun xpath-of (e)
  "E as XPath: (values XPATH TYPE SHAPE), or NO-HOME. TYPE :NODES is host data
   read by path (a record, rows, a field plucked from rows); SHAPE is what is
   known of it from a Query's default: an (:OBJECT ...) record, (:ITEMS S) rows
   whose records are S (NIL when unknown), or NIL."
  (cond
    ((stringp e) (values (xp-string e) :string))
    ((numberp e) (values (xp-number e) :number))
    ((eq e :true) (values "true()" :boolean))
    ((eq e :false) (values "false()" :boolean))
    ((eq e :null) (values "()" :string))
    ((atom e) (no-home (princ-to-string e) "not a value"))
    (t
     (ecase (first e)
       (:state (state-ref (second e)))
       (:assign (no-home "$x = e inside an expression" "a runtime binding form; generators should not write it"))
       (:ref (if (member (second e) *each* :test #'equal)
                 (each-ref (second e))
                 (ref-xpath (second e))))
       (:binop
        (destructuring-bind (op a b) (rest e)
          (multiple-value-bind (xa ta) (xpath-of a)
            (multiple-value-bind (xb tb) (xpath-of b)
              (cond
                ((string= op "+")
                 (if (and (eq ta :number) (eq tb :number))
                     (values (format nil "(~a + ~a)" xa xb) :number)
                     (progn (when (or (eq ta :number) (eq tb :number))
                              (note :note "+" "a number joined to a string: joined, as OpenUI Lang joins"))
                            (values (format nil "concat(~a, ~a)" xa xb) :string))))
                ((member op '("-" "*" "/" "%") :test #'string=)
                 (when (string= op "/") (note :note "/" "OpenUI divides by 0 to 0; XPath gives INF"))
                 (values (format nil "(~a ~a ~a)" (num xa ta)
                                 (cdr (assoc op '(("-" . "-") ("*" . "*") ("/" . "div") ("%" . "mod")) :test #'string=))
                                 (num xb tb))
                         :number))
                ((member op '(">" "<" ">=" "<=") :test #'string=)
                 (values (format nil "(~a ~a ~a)" (num xa ta) op (num xb tb)) :boolean))
                ((member op '("==" "!=") :test #'string=)
                 (let ((xop (if (string= op "==") "=" "!=")))
                   (values (cond ((or (eq ta :number) (eq tb :number))
                                  (format nil "(~a ~a ~a)" (num xa ta) xop (num xb tb)))
                                 ((or (eq ta :boolean) (eq tb :boolean))
                                  (format nil "(~a ~a ~a)" (truthy xa ta) xop (truthy xb tb)))
                                 (t (format nil "(string(~a) ~a string(~a))" xa xop xb)))
                           :boolean)))
                ((string= op "&&")
                 (note :note "&&" "a condition: OpenUI returns the deciding operand, XPath a boolean")
                 (values (format nil "(~a and ~a)" (truthy xa ta) (truthy xb tb)) :boolean))
                ((string= op "||")
                 (note :note "||" "a condition: OpenUI returns the deciding operand, XPath a boolean")
                 (values (format nil "(~a or ~a)" (truthy xa ta) (truthy xb tb)) :boolean))
                (t (no-home op "an operator the grammar has and this translator does not")))))))
       (:not (multiple-value-bind (x ty) (xpath-of (second e)) (values (format nil "not(~a)" (truthy x ty)) :boolean)))
       (:neg (multiple-value-bind (x ty) (xpath-of (second e)) (values (format nil "(- ~a)" (num x ty)) :number)))
       (:ternary
        (destructuring-bind (c a b) (rest e)
          (multiple-value-bind (xc tc) (xpath-of c)
            (multiple-value-bind (xa ta) (xpath-of a)
              (multiple-value-bind (xb tb) (xpath-of b)
                (values (format nil "(if (~a) then ~a else ~a)" (truthy xc tc) xa xb)
                        (if (eq ta tb) ta :string)))))))
       (:array (values (format nil "(~{~a~^, ~})" (mapcar #'xpath-of (rest e))) :nodes))
       (:object (no-home "an object value" "no record value in an XForms expression; a tree in an instance would be its home"))
       (:member (member-xpath (second e) (third e)))
       (:index (no-home "[i]" "an element of an array by position: the declared library reads rows by @Each, @First and @Last"))
       (:call (no-home (second e) "a component where a value is wanted"))
       (:fn (fn-xpath (second e) (cddr e)))))))

(defun each-ref (name)
  "An @Each variable read: the repeat item. XForms 1.1's context() (section
   7.10.4) is the item wherever the expression sits in the repeat's template —
   an output's value, or a setvalue's value whose ref is elsewhere."
  (if (string= name (first *each*))
      (values "context()" :nodes nil)
      (no-home name "an outer @Each's variable inside an inner @Each")))

(defun xml-name-p (s)
  (and (stringp s) (plusp (length s)) (string= s (ncname s)) (not (find #\. s))))

(defun member-xpath (obj key)
  "OBJ.KEY over host data: a child step. On rows it is OpenUI's pluck, the
   field of every row, which an XPath path step is. The Query's default says
   what the field holds: an array's elements are its item children."
  (multiple-value-bind (x ty shape) (xpath-of obj)
    ;; a member of null (an unresolved name, section 2.3) is null
    (when (string= x "()") (return-from member-xpath (values "()" :nodes nil)))
    (unless (eq ty :nodes)
      (no-home (format nil ".~a" key) "member access on a value that is not host data (a literal record has no home in an XForms expression)"))
    (unless (xml-name-p key)
      (no-home (format nil ".~a" key) "a field whose name is not an XML name"))
    (let* ((items (and (consp shape) (eq (first shape) :items)))
           (record (if items (second shape) shape))
           (sub (and (consp record) (eq (first record) :object)
                     (cdr (assoc key (rest record) :test #'equal))))
           (path (format nil "~a/~a" x key)))
      (cond ((and (consp sub) (eq (first sub) :array))
             (values (format nil "~a/item" path) :nodes '(:items nil)))
            ((and (consp sub) (eq (first sub) :object))
             (values path :nodes (if items (list :items sub) sub)))
            ((numberp sub) (values path :number nil))
            ((stringp sub) (values path :string nil))
            ((member sub '(:true :false)) (values path :bool-node nil))
            (t (values path :nodes nil))))))

(defun fn-xpath (name args)
  (let ((unary '(("Count" "count" :number) ("Sum" "sum" :number) ("Avg" "avg" :number)
                 ("Min" "min" :number) ("Max" "max" :number) ("Abs" "abs" :number)
                 ("Floor" "floor" :number) ("Ceil" "ceiling" :number))))
    (cond
      ((assoc name unary :test #'string=)
       (destructuring-bind (fn type) (rest (assoc name unary :test #'string=))
         (multiple-value-bind (x) (xpath-of (first args))
           (values (format nil "~a(~a)" fn x) type))))
      ((string= name "Round")
       (values (format nil "round(~a~@[, ~a~])" (xpath-of (first args)) (and (second args) (xpath-of (second args))))
               :number))
      ((string= name "Filter") (filter-xpath args))
      ((string= name "Sort") (sort-xpath args))
      ((member name '("First" "Last") :test #'string=)
       (multiple-value-bind (x ty shape) (xpath-of (first args))
         (values (format nil "(~a)[~a]" x (if (string= name "First") "1" "last()"))
                 ty (if (and (consp shape) (eq (first shape) :items)) (second shape) shape))))
      ((string= name "Each")
       (no-home "@Each" "a repeat where a value is wanted: @Each is at home as a component or a table column"))
      ((member name '("Set" "Reset" "Run" "ToAssistant" "OpenUrl") :test #'string=)
       (no-home (format nil "@~a" name) "an action where a value is wanted"))
      (t (no-home (format nil "@~a" name) "a custom function: the library declares none")))))

(defun field-step (field)
  "FIELD, the name of a row's field, as a step from a row: a literal name its
   own child step, a name read from state (a $variable) the child whose local
   name it is."
  (cond ((xml-name-p field) field)
        ((stringp field) (no-home field "a field whose name is not an XML name"))
        (t (format nil "*[local-name() = string(~a)]" (xpath-of field)))))

(defun filter-xpath (args)
  "@Filter(rows, field, op, value): the rows whose field compares to value, a
   predicate on the rows' path. contains is XPath's (case-sensitive; an empty
   value keeps every row); the order comparisons are numeric."
  (destructuring-bind (rows field &optional (op "==") value) args
    (multiple-value-bind (x ty shape) (xpath-of rows)
      (unless (eq ty :nodes) (no-home "@Filter" "over a value that is not host data"))
      (let ((f (field-step field))
            (v (xpath-of value)))
        (unless (stringp op) (no-home "@Filter" "an operator that is not a literal"))
        (values (format nil "(~a)[~a]"
                        x
                        (cond ((string= op "contains") (format nil "contains(string(~a), string(~a))" f v))
                              ((string= op "startsWith") (format nil "starts-with(string(~a), string(~a))" f v))
                              ((member op '("==" "equals") :test #'string=) (format nil "string(~a) = string(~a)" f v))
                              ((string= op "!=") (format nil "string(~a) != string(~a)" f v))
                              ((member op '(">" "<" ">=" "<=") :test #'string=)
                               (format nil "number(~a) ~a number(~a)" f op v))
                              (t (no-home (format nil "@Filter ~a" op) "an operator this translator does not know"))))
                :nodes shape)))))

(defun sort-xpath (args)
  "@Sort(rows, field, direction): XPath 3.1's sort with a key function. The
   key is a sequence that never mixes types between rows — whether the field
   reads as a number, the number (0 when not), the text — so numbers sort as
   numbers, text as text, and a column of both cannot raise a type error;
   desc reverses the ascending order."
  (destructuring-bind (rows field &optional (direction "asc")) args
    (multiple-value-bind (x ty shape) (xpath-of rows)
      (unless (eq ty :nodes) (no-home "@Sort" "over a value that is not host data"))
      (let* ((f (field-step field))
             (sorted (format nil "sort(~a, (), function($r) { let $v := string(($r/~a)[1]) return ($v castable as xs:double, if ($v castable as xs:double) then number($v) else 0, $v) })"
                             x f)))
        (values (cond ((equal direction "desc") (format nil "reverse(~a)" sorted))
                      ((member direction '("asc" nil :null) :test #'equal) sorted)
                      (t (format nil "(if (string(~a) = 'desc') then reverse(~a) else ~a)"
                                 (xpath-of direction) sorted sorted)))
                :nodes shape)))))

(defun ref-xpath (name)
  (let ((s (gethash name (translation-statements *tr*))))
    (cond ((null s) (values "()" :string))      ; unresolved: null (section 2.3)
          ((member (statement-kind s) '(:query :mutation))
           ;; its result: the instance (or node) its submission fills
           (let ((h (gethash name (translation-host *tr*))))
             (if h
                 (values (getf h :path) (getf h :type) (getf h :shape))
                 (values "()" :nodes nil))))
          ((member name *visit* :test #'string=) (values "()" :string)) ; closes a cycle: unresolved
          (t
           (multiple-value-bind (x ty shape) (let ((*visit* (cons name *visit*))) (xpath-of (statement-expr s)))
             (cond
               ;; host data read by path (rows filtered or sorted, a field):
               ;; inlined where it is read, never copied into a node
               ((eq ty :nodes) (values x ty shape))
               ((reads-state-p (statement-expr s))
                ;; a value that follows other values: a calculate on a node of its own
                (let ((path (list (ncname (format nil "v-~a" name)))))
                  (ensure-ui-node path "")
                  (ui-bind path :calculate x)
                  (values (ui-path path) (if (eq ty :boolean) :bool-node ty))))
               (t (values x ty shape))))))))

;;; ── Rules ─────────────────────────────────────────────────────────────

(defun rule-list (rules)
  "RULES (an object, or the older list of strings) as ((NAME . VALUE)...)."
  (cond ((member rules '(nil :null)) '())
        ((and (consp rules) (eq (first rules) :object))
         (loop for (k . v) in (rest rules) collect (cons k v)))
        ((and (consp rules) (eq (first rules) :array))
         (loop for r in (rest rules)
               when (stringp r)
                 collect (let ((colon (position #\: r)))
                           (if colon
                               (cons (subseq r 0 colon)
                                     (let ((v (subseq r (1+ colon))))
                                       (or (ignore-errors (parse-integer v)) v)))
                               (cons r :true)))))
        (t (note :no-home "rules" "a rule set that is not a literal object or list") '())))

(defun rule-constraint (name value)
  (let ((v (if (numberp value) (xp-number value) (and (stringp value) (xp-string value)))))
    (cond ((string= name "minLength") (format nil "string-length(.) >= ~a" v))
          ((string= name "maxLength") (format nil "string-length(.) <= ~a" v))
          ((string= name "min") (format nil "number(.) >= ~a" v))
          ((string= name "max") (format nil "number(.) <= ~a" v))
          ((string= name "pattern")
           (note :note "pattern" "an ECMAScript pattern read as an XPath regular expression (the common subset)")
           (format nil "matches(., ~a)" v))
          ((string= name "email") (and (not (eq value :false)) "matches(., '^[^\\s@]+@[^\\s@]+\\.[^\\s@]+$')"))
          ((string= name "url") (and (not (eq value :false)) "matches(., '^[A-Za-z][A-Za-z0-9+.-]*://[^/\\s]+')"))
          ((string= name "numeric") (and (not (eq value :false)) "string(number(.)) != 'NaN'"))
          (t (note :no-home (format nil "rule ~a" name) "not a rule of the specification") nil))))

(defun apply-rules (target rules)
  "RULES on TARGET: (:UI PATH-LIST) or (:OWNED BIND). On the interface's own
   node, binds; on an owned node, refused unless it only restates the model."
  (dolist (r (rule-list rules))
    (destructuring-bind (name . value) r
      (ecase (first target)
        (:ui
         (if (string= name "required")
             (when (eq value :true) (ui-bind (second target) :required "true()"))
             (let ((c (rule-constraint name value)))
               ;; every rule but required skips an empty value (section 5.4)
               (when c (ui-bind (second target) :constraint (format nil "(. = '' or ~a)" c))))))
        (:owned
         (let ((ob (second target)))
           (cond ((string= name "required")
                  (cond ((and (eq value :true) (bind-may-be-required-p ob))
                         (note :note "required" (format nil "restates the model's required on ~a" (owned-bind-id ob))))
                        ((eq value :true)
                         (refusal :override-constraint "{required: true} on ~a adds a rule the model does not have: the model owns its rules" (owned-bind-id ob)))
                        ((bind-may-be-required-p ob)
                         (refusal :drop-required "{required: false} on ~a, which the model requires" (owned-bind-id ob)))))
                 (t (refusal :override-constraint "the rule ~a on ~a: the model owns its constraint~@[ (~a)~]"
                             name (owned-bind-id ob) (getf (owned-bind-mips ob) :constraint))))))))))

;;; ── Components ────────────────────────────────────────────────────────

(defun props (entry args)
  "ARGS mapped to ENTRY's props by position: a plist (PROP VALUE ...); extra
   arguments dropped (section 3.6, excess-args)."
  (let ((names (third entry)))
    (when (> (length args) (length names))
      (note :dropped (first entry) "arguments past the last prop (excess-args)"))
    (loop for n in names for a in args append (list n a))))

(defun report-presentation (entry plist)
  (loop for (k v) on plist by #'cddr
        when (and (member k +presentation-props+) v (not (eq v :null)))
          do (note :dropped (format nil "~a.~(~a~)" (first entry) k) "look and feel: the substrate's")))

(defun literal-text (e)
  "E as text when it is a literal string or number; else NIL."
  (cond ((stringp e) e) ((numberp e) (xp-number e)) (t nil)))

(defun label-xml (e &optional (element "label"))
  (cond ((member e '(nil :null)) "")
        ((literal-text e) (format nil "<xf:~a>~a</xf:~a>" element (esc (literal-text e)) element))
        (t (handler-case (format nil "<xf:~a><xf:output value=\"~a\"/></xf:~a>" element (esc (xpath-of e)) element)
             (no-home (c) (note :no-home (no-home-what c) (no-home-why c)) "")))))

(defun elements-of (e)
  "E (a children prop) as a list of expressions: an array's elements, a
   reference to a statement holding an array followed, else E alone."
  (cond ((member e '(nil :null)) '())
        ((and (consp e) (eq (first e) :array)) (rest e))
        ((and (consp e) (eq (first e) :ref))
         (let ((s (gethash (second e) (translation-statements *tr*))))
           (if (and s (consp (statement-expr s)) (eq (first (statement-expr s)) :array))
               (progn (push (second e) (translation-visiting *tr*))
                      (prog1 (rest (statement-expr s)) (pop (translation-visiting *tr*))))
               (list e))))
        (t (list e))))

(defun children-xml (e)
  (format nil "~{~a~}" (mapcar #'component-xml (elements-of e))))

(defun value-target (value name)
  "The node a field writes: (values ATTRIBUTE-TEXT TARGET), TARGET (:UI
   PATH-LIST) or (:OWNED BIND) for its rules; or NIL when refused."
  (cond
    ((and (consp value) (eq (first value) :state))
     (let* ((bare (subseq (second value) 1))
            (ob (owned-bind (translation-model *tr*) bare)))
       (cond (ob (values (format nil "bind=\"~a\"" (esc bare)) (list :owned ob)))
             ((state-declaration (second value))
              (let ((p (list (ncname bare))))
                (values (format nil "ref=\"~a\"" (esc (ui-path p))) (list :ui p))))
             ((eq (translation-mode *tr*) :streaming) (values nil nil))
             (t (refusal :undeclared-node "a field bound to ~a, which is neither declared nor a bind of the model"
                         (second value))
                (values nil nil)))))
    ((member value '(nil :null))
     (let ((p (list (ncname (format nil "form-~a" (or (translation-form *tr*) "page")))
                    (ncname (or (literal-text name) (gensym-id "field"))))))
       (ensure-ui-node p "")
       (values (format nil "ref=\"~a\"" (esc (ui-path p))) (list :ui p))))
    (t (note :no-home "value" "a field's value that is not a $variable") (values nil nil))))

(defun field-xml (entry plist label hint id)
  (let* ((kind (second entry))
         (element (ecase kind (:input (if (equal (getf plist 'type) "password") "secret" "input"))
                    (:textarea "textarea") ((:select1 :radio) "select1") (:select "select")))
         (value (getf plist 'value)))
    ;; a RadioGroup's third argument is its initial value in the samples
    (when (and (eq kind :radio) (literal-text value))
      (let ((p (list (ncname (format nil "form-~a" (or (translation-form *tr*) "page")))
                     (ncname (literal-text (getf plist 'name))))))
        (ensure-ui-node p (literal-text value))
        (setf value nil)))
    (multiple-value-bind (attr target) (value-target value (getf plist 'name))
      (unless attr (return-from field-xml ""))
      (when (getf plist 'rules) (apply-rules target (getf plist 'rules)))
      (let ((type (getf plist 'type)))
        (when (and (stringp type) (eq (first target) :ui))
          (cond ((string= type "number") (ui-bind (second target) :type "xsd:decimal"))
                ((string= type "email") (apply-rules target '(:object ("email" . :true))))
                ((string= type "url") (apply-rules target '(:object ("url" . :true))))))
        (when (and (stringp type) (eq (first target) :owned) (member type '("number" "email" "url") :test #'string=))
          (note :note (format nil "~a type ~a" (first entry) type) "the model's type governs an owned node")))
      ;; accepted: XForms makes the control read only, which weakens nothing;
      ;; the note says why, so a designer is not surprised
      (when (and (eq (first target) :owned) (bind-may-be-readonly-p (second target)))
        (note :note (first entry) (if (bind-calculated-p (second target))
                                      "read only: the model calculates it"
                                      "read only: the model may make it readonly")))
      (let ((items (when (member kind '(:select1 :radio :select))
                     (format nil "~{~a~}" (mapcar #'item-xml (elements-of (getf plist 'items)))))))
        (format nil "<xf:~a id=\"~a\" ~a~@[ appearance=\"~a\"~]>~a~a~@[~a~]~{<xf:send ev:event=\"xforms-value-changed\" submission=\"~a\"/>~}</xf:~a>"
                element id attr (and (member kind '(:radio :select)) "full")
                (if (equal label "") "<xf:label/>" label)
                (or hint (label-xml (getf plist 'placeholder) "hint"))
                items
                ;; a Query whose arguments read this $variable is fetched
                ;; again when the user changes it, as OpenUI refetches on a
                ;; change of a Query's arguments
                (and (consp value) (eq (first value) :state)
                     (reverse (gethash (second value) (value-sends *tr*))))
                element)))))

(defun item-xml (e)
  (let* ((s (and (consp e) (eq (first e) :ref) (gethash (second e) (translation-statements *tr*))))
         (e (if s (statement-expr s) e)))
    (if (and (consp e) (eq (first e) :call) (library-entry (second e)))
        (let* ((entry (library-entry (second e)))
               (p (props entry (cddr e))))
          (multiple-value-bind (value label)
              (ecase (second entry)
                (:item (values (getf p 'value) (getf p 'label)))
                (:item3 (values (getf p 'value) (getf p 'label)))
                (:item4 (values (getf p 'name) (getf p 'label))))
            (format nil "<xf:item>~a<xf:value>~a</xf:value></xf:item>"
                    (label-xml label) (esc (or (literal-text value) "")))))
        (progn (note :no-home "item" "an item that is not a literal item component") ""))))

(defun action-xml (e)
  "One action expression as XForms action elements."
  (cond
    ((and (consp e) (eq (first e) :call) (string= (second e) "Action"))
     (format nil "~{~a~}" (mapcar #'action-xml (elements-of (third e)))))
    ((and (consp e) (eq (first e) :array))
     (format nil "~{~a~}" (mapcar #'action-xml (rest e))))
    ((and (consp e) (eq (first e) :ref))
     (let ((s (gethash (second e) (translation-statements *tr*))))
       (if s (action-xml (statement-expr s)) "")))
    ((stringp e)
     ;; the benchmark samples' older action strings
     (cond ((eql 0 (search "submit:" e))
            (let ((sid (format nil "submit-~a" (ncname (subseq e 7)))))
              (unless (find sid (model-extras *tr*) :test #'search)
                (push (format nil "<xf:submission id=\"~a\" resource=\"openui-form:~a\" method=\"post\" replace=\"none\"/>"
                              sid (esc (subseq e 7)))
                      (model-extras *tr*)))
              (format nil "<xf:send submission=\"~a\"/>" sid)))
           (t (note :no-home (format nil "action \"~a\"" e) "a host event: XForms 1.1 has no action that sends one") "")))
    ((and (consp e) (eq (first e) :fn))
     (let ((name (second e)) (args (cddr e)))
       (cond
         ((string= name "Set")
          (let ((target (first args)))
            (unless (and (consp target) (eq (first target) :state))
              (return-from action-xml (progn (note :no-home "@Set" "its target is not a $variable") "")))
            (let* ((bare (subseq (second target) 1))
                   (ob (owned-bind (translation-model *tr*) bare)))
              (handler-case
                  (let ((v (xpath-of (second args))))
                    (cond ((and ob (bind-may-be-readonly-p ob))
                           (refusal :write-readonly "@Set(~a, ...) writes a node the model ~a" (second target)
                                    (if (bind-calculated-p ob) "calculates" "may make readonly"))
                           "")
                          (ob (format nil "<xf:setvalue bind=\"~a\" value=\"~a\"/>" (esc bare) (esc v)))
                          ((state-declaration (second target))
                           (format nil "<xf:setvalue ref=\"~a\" value=\"~a\"/>" (esc (ui-path (list (ncname bare)))) (esc v)))
                          ((eq (translation-mode *tr*) :streaming) "")
                          (t (refusal :undeclared-node "@Set(~a, ...): neither declared nor a bind of the model" (second target)) "")))
                (no-home (c) (note :no-home (no-home-what c) (no-home-why c)) "")))))
         ((string= name "Reset")
          (format nil "~{~a~}"
                  (loop for a in args
                        collect (if (and (consp a) (eq (first a) :state))
                                    (let* ((bare (subseq (second a) 1))
                                           (ob (owned-bind (translation-model *tr*) bare))
                                           (decl (state-declaration (second a))))
                                      (cond ((and ob (bind-may-be-readonly-p ob))
                                             (refusal :write-readonly "@Reset(~a) writes a node the model ~a" (second a)
                                                      (if (bind-calculated-p ob) "calculates" "may make readonly"))
                                             "")
                                            (ob (format nil "<xf:setvalue bind=\"~a\">~a</xf:setvalue>" (esc bare) (esc (or (owned-bind-initial ob) ""))))
                                            (decl (format nil "<xf:setvalue ref=\"~a\">~a</xf:setvalue>"
                                                          (esc (ui-path (list (ncname bare))))
                                                          (esc (default-text (statement-expr decl)))))
                                            ((eq (translation-mode *tr*) :streaming) "")
                                            (t (refusal :undeclared-node "@Reset(~a): neither declared nor a bind of the model" (second a)) "")))
                                    ""))))
         ((string= name "Run")
          (let* ((r (first args))
                 (s (and (consp r) (eq (first r) :ref) (gethash (second r) (translation-statements *tr*)))))
            (cond ((and s (member (statement-kind s) '(:query :mutation)))
                   ;; a Mutation run, or a Query fetched again: its submission sent
                   (let ((h (gethash (statement-name s) (translation-host *tr*))))
                     (if h (format nil "<xf:send submission=\"~a\"/>" (esc (getf h :submission))) "")))
                  ((eq (translation-mode *tr*) :streaming) "")
                  (t (note :no-home "@Run" "its target is not a Query or a Mutation") ""))))
         ((string= name "OpenUrl")
          (let ((u (first args)))
            (if (literal-text u)
                (format nil "<xf:load resource=\"~a\" show=\"new\"/>" (esc (literal-text u)))
                (handler-case (format nil "<xf:load show=\"new\"><xf:resource value=\"~a\"/></xf:load>" (esc (xpath-of u)))
                  (no-home (c) (note :no-home (no-home-what c) (no-home-why c)) "")))))
         ((string= name "ToAssistant")
          (note :no-home "@ToAssistant" "a message to the assistant: no XForms counterpart") "")
         (t (note :no-home (format nil "@~a" name) "a custom action, an event to the host: the library declares none") ""))))
    ((member e '(nil :null)) "")
    (t (note :no-home "action" "not an action expression") "")))

(defun default-text (v)
  (cond ((stringp v) v) ((numberp v) (xp-number v)) ((eq v :true) "true") ((eq v :false) "false") (t "")))

(defun relevance-group (condition-xpath body)
  "BODY inside a group bound to a fresh node of the interface's instance,
   relevant when CONDITION-XPATH."
  ;; a group bound to a node of the interface's instance would make that node,
  ;; not the repeat item, the context of what it holds
  (when *each*
    (no-home "a condition inside @Each" "its group would move the template's context off the row"))
  (let ((p (list (gensym-id "rel-"))))
    (ensure-ui-node p "")
    (ui-bind p :relevant condition-xpath)
    (format nil "<xf:group ref=\"~a\">~a</xf:group>" (esc (ui-path p)) body)))

(defun component-xml (e &optional id-hint)
  "E in a component position, as XForms markup (\"\" when it renders nothing)."
  (handler-case (component-xml-1 e id-hint)
    (no-home (c) (note :no-home (no-home-what c) (no-home-why c)) "")))

(defun component-xml-1 (e id-hint)
  (cond
    ((member e '(nil :null)) "")
    ((literal-text e) (format nil "<xf:output value=\"~a\"/>" (esc (xp-string (literal-text e)))))
    ((and (consp e) (eq (first e) :ref))
     (let* ((name (second e)) (s (gethash name (translation-statements *tr*))))
       (cond ((null s) "")                               ; unresolved: left out, no placeholder
             ((member name (translation-visiting *tr*) :test #'string=) "") ; a cycle
             ((member (statement-kind s) '(:query :mutation :state))
              (note :no-home name (format nil "a ~(~a~) in a component position" (statement-kind s))) "")
             (t (let ((outer (translation-current *tr*)))
                  (push name (translation-visiting *tr*))
                  (setf (translation-current *tr*) name)
                  (unwind-protect (component-xml (statement-expr s) name)
                    (setf (translation-current *tr*) outer)
                    (pop (translation-visiting *tr*))))))))
    ((and (consp e) (eq (first e) :ternary))
     (destructuring-bind (c a b) (rest e)
       (multiple-value-bind (xc tc) (xpath-of c)
         (let ((cond-x (truthy xc tc)))
           (format nil "~a~a"
                   (let ((body (component-xml a))) (if (string= body "") "" (relevance-group cond-x body)))
                   (let ((body (component-xml b))) (if (string= body "") "" (relevance-group (format nil "not(~a)" cond-x) body))))))))
    ((and (consp e) (eq (first e) :array)) (children-xml e))
    ((and (consp e) (eq (first e) :call)) (call-xml e id-hint))
    ((and (consp e) (eq (first e) :fn))
     (if (string= (second e) "Each")
         (each-xml e)
         (multiple-value-bind (x) (xpath-of e) (format nil "<xf:output value=\"~a\"/>" (esc x)))))
    (t (multiple-value-bind (x) (xpath-of e) (format nil "<xf:output value=\"~a\"/>" (esc x))))))

(defun each-xml (e)
  "@Each(rows, \"v\", template) as a component: a repeat over the rows, the
   template its body with v the repeat item."
  (destructuring-bind (rows var template) (cddr e)
    (unless (stringp var) (no-home "@Each" "its variable is not a literal name"))
    (multiple-value-bind (x ty) (xpath-of rows)
      (unless (eq ty :nodes) (no-home "@Each" "over a value that is not host data (literal records have no home)"))
      (note :home "@Each" "repeat")
      (let ((id (claim-id (gensym-id "each"))))
        (format nil "<xf:repeat id=\"~a\" nodeset=\"~a\">~a</xf:repeat>" id (esc x)
                (let ((*each* (cons var *each*))) (component-xml template)))))))

(defun deref (e)
  "E, or the expression of the statement it names: (values EXPR NAME), NAME
   the statement followed (NIL when none)."
  (let ((s (and (consp e) (eq (first e) :ref) (gethash (second e) (translation-statements *tr*)))))
    (if s (values (statement-expr s) (second e)) (values e nil))))

(defun note-in (name status construct why)
  "A report row for the statement NAME (one a table reads as data, not as a
   component), the statement being translated left as it was."
  (if name
      (let ((outer (translation-current *tr*)))
        (setf (translation-current *tr*) name)
        (unwind-protect (note status construct why)
          (setf (translation-current *tr*) outer)))
      (note status construct why)))

(defun table-xml (p id)
  "Table as a group: a header of outputs (the columns' labels), then a repeat
   of outputs, one per column, over the rows. Two forms. Table(columns): each
   Col(label, data) reads one array — data a field plucked from its rows
   (rows.field) or an @Each over them — and the columns must share it. The
   samples' Table(columns, rows): Col(label, type) and literal rows, which
   become an instance of the interface's own."
  (let* ((columns (multiple-value-bind (c name) (deref (getf p 'columns))
                    (when name (note-in name :home "Col" "the table's columns"))
                    (mapcar #'deref (elements-of c))))
         (literal (not (member (getf p 'rows) '(nil :null))))
         (labels '()) (cells '()) (rows-x nil))
    (dolist (col columns)
      (unless (and (consp col) (eq (first col) :call) (string= (second col) "Col"))
        (no-home "Table" "a column that is not a Col"))
      (destructuring-bind (&optional label data type) (cddr col)
        (push label labels)
        (if literal
            ;; Col(label, type): the type is how a cell looks
            (when (stringp data) (note :dropped "Col.type" "look and feel: the substrate's"))
            (progn
              (when (and type (not (eq type :null))) (note :dropped "Col.type" "look and feel: the substrate's"))
              (let ((d (deref data)))
                (multiple-value-bind (rx cell)
                    (cond ((and (consp d) (eq (first d) :fn) (string= (second d) "Each"))
                           (destructuring-bind (arr var template) (cddr d)
                             (values (xpath-of arr)
                                     (let ((*each* (cons var *each*))) (component-xml template)))))
                          ((and (consp d) (eq (first d) :member) (xml-name-p (third d)))
                           (multiple-value-bind (ax aty ashape) (xpath-of (second d))
                             (declare (ignore aty))
                             (unless (and (consp ashape) (eq (first ashape) :items))
                               (no-home "Col" "its data is not a field of an array's rows"))
                             (values ax (format nil "<xf:output ref=\"~a\"/>" (third d)))))
                          (t (no-home "Col" "its data is neither a field of an array's rows nor an @Each over them")))
                  (when (and rows-x (not (string= rows-x rx)))
                    (no-home "Table" "columns over different arrays: one repeat cannot hold them"))
                  (setf rows-x rx)
                  (push cell cells)))))))
    (setf labels (nreverse labels) cells (nreverse cells))
    (when literal
      (multiple-value-bind (r name) (deref (getf p 'rows))
        (let* ((rows (mapcar #'deref (elements-of r)))
               (iid (claim-id (format nil "rows-~a" id))))
          (push (format nil "<xf:instance id=\"~a\"><rows xmlns=\"\">~{~a~}</rows></xf:instance>" iid
                        (loop for row in rows
                              collect (progn
                                        (unless (and (consp row) (eq (first row) :array)
                                                     (every (lambda (v) (or (literal-text v) (member v '(:true :false :null))))
                                                            (rest row)))
                                          (no-home "Table" "a row that is not a literal array"))
                                        (format nil "<row>~{~a~}</row>"
                                                (loop for v in (rest row) for k from 1
                                                      collect (format nil "<c~d>~a</c~d>" k (esc (default-text v)) k))))))
                (host-instances *tr*))
          (note-in name :home "rows" "an instance of the interface's own, repeated")
          (setf rows-x (format nil "instance('~a')/row" iid)
                cells (loop for k from 1 to (length columns) collect (format nil "<xf:output ref=\"c~d\"/>" k))))))
    (note :home "Table" "a repeat of outputs")
    (format nil "<xf:group id=\"~a\"><xf:group id=\"~a\">~{~a~}</xf:group><xf:repeat id=\"~a\" nodeset=\"~a\">~{~a~}</xf:repeat></xf:group>"
            id (claim-id (format nil "~a-head" id)) (mapcar #'component-xml labels)
            (claim-id (format nil "~a-rows" id)) (esc (or rows-x "()")) cells)))

(defun call-xml (e id-hint)
  (let* ((name (second e)) (args (cddr e)) (entry (library-entry name)))
    (unless entry
      (no-home name (if (member name '("Query" "Mutation") :test #'string=)
                        "inline-reserved: valid only as a whole right side"
                        "a component the declared library does not have")))
    (let ((p (props entry args)) (id (claim-id (or id-hint (gensym-id (string-downcase name))))))
      (report-presentation entry p)
      (note :home name (format nil "~(~a~)" (second entry)))
      (ecase (second entry)
        (:group (format nil "<xf:group id=\"~a\">~a</xf:group>" id
                        (card-children (or (getf p 'children) (getf p 'buttons) (getf p 'items)))))
        (:labelled-group (format nil "<xf:group id=\"~a\">~a~a</xf:group>" id (label-xml (getf p 'trigger))
                                 (children-xml (getf p 'content))))
        (:form
         ;; Form(name, buttons, fields) now; Form(name, fields, buttons) in the samples
         (let* ((a (getf p 'buttons)) (b (getf p 'fields))
                (fields-first (and (consp a) (eq (first a) :array)
                                   (not (and (consp b) (eq (first b) :array)))))
                (fields (if fields-first a b)) (buttons (if fields-first b a))
                (outer (translation-form *tr*)))
           (setf (translation-form *tr*) (or (literal-text (getf p 'name)) id))
           (unwind-protect
                (format nil "<xf:group id=\"~a\">~a~a</xf:group>" id (children-xml fields) (children-xml buttons))
             (setf (translation-form *tr*) outer))))
        (:callout
         (let ((body (format nil "<xf:group id=\"~a\">~a~a</xf:group>" id (label-xml (getf p 'title))
                             (if (member (getf p 'description) '(nil :null)) ""
                                 (component-xml (getf p 'description))))))
           (if (member (getf p 'visible) '(nil :null))
               body
               (multiple-value-bind (x ty) (xpath-of (getf p 'visible)) (relevance-group (truthy x ty) body)))))
        (:switch
         (let* ((tabs (elements-of (getf p 'items)))
                (cases (loop for tab in tabs
                             for s = (and (consp tab) (eq (first tab) :ref) (gethash (second tab) (translation-statements *tr*)))
                             for te = (if s (statement-expr s) tab)
                             when (and (consp te) (eq (first te) :call) (string= (second te) "TabItem"))
                               collect (let ((tp (props (library-entry "TabItem") (cddr te))))
                                         (list (claim-id (format nil "case-~a" (or (literal-text (getf tp 'value)) (gensym-id "tab"))))
                                               (getf tp 'trigger) (getf tp 'content)
                                               (and s (second tab)))))))
           (note :home "TabItem" "case")
           (format nil "<xf:group id=\"~a\">~{~a~}<xf:switch>~{~a~}</xf:switch></xf:group>" id
                   (loop for (cid trig) in cases
                         collect (format nil "<xf:trigger id=\"~a\">~a<xf:toggle ev:event=\"DOMActivate\" case=\"~a\"/></xf:trigger>"
                                         (claim-id (format nil "show-~a" cid)) (label-xml trig) cid))
                   (loop for (cid nil content sname) in cases
                         collect (let ((outer (translation-current *tr*)))
                                   (when sname (setf (translation-current *tr*) sname))
                                   (unwind-protect (format nil "<xf:case id=\"~a\">~a</xf:case>" cid (children-xml content))
                                     (setf (translation-current *tr*) outer)))))))
        (:case (format nil "<xf:group id=\"~a\">~a~a</xf:group>" id (label-xml (getf p 'trigger)) (children-xml (getf p 'content))))
        (:modal
         (multiple-value-bind (x ty) (xpath-of (getf p 'open))
           (relevance-group (truthy x ty)
                            (format nil "<xf:group id=\"~a\">~a~a</xf:group>" id (label-xml (getf p 'title))
                                    (children-xml (getf p 'children))))))
        (:header (format nil "<xf:group id=\"~a\">~a~a</xf:group>" id (label-xml (getf p 'title))
                         (if (member (getf p 'subtitle) '(nil :null)) "" (component-xml (getf p 'subtitle)))))
        (:output
         ;; the text a bare $name: an output BOUND to the node, so every
         ;; target serves it as the node's value (and its MIPs)
         (let ((v (getf p 'text)))
           (when (and (consp v) (eq (first v) :state))
             (multiple-value-bind (attr) (value-target v nil)
               (when attr
                 (return-from call-xml (format nil "<xf:output id=\"~a\" ~a/>" id attr))))))
         (multiple-value-bind (x) (xpath-of (getf p 'text))
           (when (string= name "MarkDownRenderer") (note :note name "Markdown shown as its text"))
           (format nil "<xf:output id=\"~a\" value=\"~a\"/>" id (esc x))))
        (:presentation (note :dropped name "look and feel: the substrate's") "")
        (:table (table-xml p id))
        (:col (no-home name "a column outside a Table"))
        (:field
         (let* ((input (getf p 'input))
                (s (and (consp input) (eq (first input) :ref) (gethash (second input) (translation-statements *tr*))))
                (ie (if s (statement-expr s) input)))
           (if (and (consp ie) (eq (first ie) :call) (library-entry (second ie))
                    (member (second (library-entry (second ie))) '(:input :textarea :select1 :radio :select)))
               (let* ((ientry (library-entry (second ie))) (ip (props ientry (cddr ie))))
                 (note :home (second ie) (format nil "~(~a~)" (second (library-entry (second ie)))))
                 (report-presentation ientry ip)
                 (field-xml ientry ip (label-xml (getf p 'label))
                            (and (not (member (getf p 'hint) '(nil :null))) (label-xml (getf p 'hint) "hint"))
                            id))
               (no-home (if (consp ie) (princ-to-string (second ie)) "input")
                        "a FormControl whose input the declared library does not have"))))
        ((:input :textarea :select1 :radio :select)
         (field-xml entry p (label-xml (getf p 'name)) nil id))
        (:switches
         ;; SwitchGroup(name, items, ...) now; SwitchGroup(items, variant) in the samples
         (when (let ((n (getf p 'name))) (and (consp n) (member (first n) '(:array :ref))))
           (setf p (list 'name nil 'items (getf p 'name))))
         (format nil "<xf:group id=\"~a\">~{~a~}</xf:group>" id
                 (loop for item in (elements-of (getf p 'items))
                       for s = (and (consp item) (eq (first item) :ref) (gethash (second item) (translation-statements *tr*)))
                       for ie = (if s (statement-expr s) item)
                       collect (switch-item-xml ie (or (literal-text (getf p 'name)) id) (and s (second item))))))
        (:switch-item (switch-item-xml e "page" id-hint))
        ((:item :item3 :item4) (no-home name "an item outside a choice"))
        (:trigger
         (format nil "<xf:trigger id=\"~a\">~a~a</xf:trigger>" id (label-xml (getf p 'label))
                 (let ((action (getf p 'action)))
                   (if (member action '(nil :null))
                       (progn (note :no-home "Button with no action" "its default sends the label to the assistant") "")
                       (let ((body (action-xml action)))
                         (if (string= body "") ""
                             (format nil "<xf:action ev:event=\"DOMActivate\">~a</xf:action>" body)))))))))))

(defun card-children (children)
  "A container's children; a leading CardHeader becomes the group's label."
  (let ((items (elements-of children)))
    (let* ((first (first items))
           (s (and (consp first) (eq (first first) :ref) (gethash (second first) (translation-statements *tr*))))
           (fe (if s (statement-expr s) first)))
      (if (and (consp fe) (eq (first fe) :call) (string= (second fe) "CardHeader"))
          (let ((hp (props (library-entry "CardHeader") (cddr fe))))
            (note :home "CardHeader" "the group's label")
            (format nil "~a~a~{~a~}" (label-xml (getf hp 'title))
                    (if (member (getf hp 'subtitle) '(nil :null)) "" (component-xml (getf hp 'subtitle)))
                    (mapcar #'component-xml (rest items))))
          (format nil "~{~a~}" (mapcar #'component-xml items))))))

(defun switch-item-xml (ie group-name stmt)
  (if (and (consp ie) (eq (first ie) :call) (string= (second ie) "SwitchItem"))
      (let* ((args (cddr ie))
             (label (first args))
             (name (or (literal-text (third args)) (gensym-id "switch")))
             (default (find-if (lambda (a) (member a '(:true :false))) (cdddr args)))
             (p (list (ncname (format nil "form-~a" group-name)) (ncname name))))
        (note :home "SwitchItem" "input on a boolean node")
        (when (> (length args) 4) (note :dropped "SwitchItem" "the samples' older arguments past defaultChecked"))
        (ensure-ui-node p (if (eq default :true) "true" "false"))
        (ui-bind p :type "xsd:boolean")
        (format nil "<xf:input id=\"~a\" ref=\"~a\">~a~a</xf:input>" (claim-id (or stmt name)) (esc (ui-path p))
                (label-xml label) (label-xml (second args) "hint")))
      (progn (note :no-home "switch item" "not a SwitchItem") "")))

;;; ── The program ───────────────────────────────────────────────────────

(defun state-statements-xml ()
  "Each $variable the program declares: a node of the interface's instance,
   its default the declared literal, typed by it. A declaration naming an
   owned bind is refused."
  (dolist (name (translation-order *tr*))
    (let ((s (gethash name (translation-statements *tr*))))
      (when (eq (statement-kind s) :state)
        (setf (translation-current *tr*) name)
        (let* ((bare (subseq name 1))
               (ob (owned-bind (translation-model *tr*) bare))
               (v (statement-expr s)))
          (cond
            (ob (if (bind-calculated-p ob)
                    (refusal :override-calculate "~a declares a node the model calculates (~a)" name
                             (getf (owned-bind-mips ob) :calculate))
                    (refusal :redeclare-model-node "~a declares a node the model owns: its data is the model's" name)))
            ((or (stringp v) (numberp v) (member v '(:true :false :null)))
             (let ((p (list (ncname bare))))
               (ensure-ui-node p (default-text v))
               (note :home name "a node of the interface's instance")
               (cond ((member v '(:true :false)) (ui-bind p :type "xsd:boolean"))
                     ((numberp v) (ui-bind p :type "xsd:decimal")))))
            (t (handler-case
                   ;; an expression default: evaluated once (section 5.1); here
                   ;; the node's initial value is set when the form is ready
                   (let ((x (xpath-of v)) (p (list (ncname bare))))
                     (ensure-ui-node p "")
                     (push (format nil "<xf:setvalue ev:event=\"xforms-ready\" ref=\"~a\" value=\"~a\"/>"
                                   (esc (ui-path p)) (esc x))
                           (model-extras *tr*))
                     (note :home name "a node of the interface's instance, set once when the form is ready"))
                 (no-home (c) (note :no-home (no-home-what c) (no-home-why c)))))))))))

(defun shape-xml (shape)
  "A Query's default (a literal object) as the children of its instance's
   root: a field an element, an array its item children, a nested object
   its fields; a name that is not an XML name is left out, and reported."
  (format nil "~{~a~}"
          (loop for (k . v) in (rest shape)
                collect (cond ((not (xml-name-p k))
                               (note :no-home (format nil "field ~a" k) "a field whose name is not an XML name") "")
                              ((and (consp v) (eq (first v) :array))
                               (format nil "<~a>~{~a~}</~a>" k
                                       (loop for item in (rest v)
                                             collect (cond ((and (consp item) (eq (first item) :object))
                                                            (format nil "<item>~a</item>" (shape-xml item)))
                                                           (t (format nil "<item>~a</item>" (esc (default-text item))))))
                                       k))
                              ((and (consp v) (eq (first v) :object)) (format nil "<~a>~a</~a>" k (shape-xml v) k))
                              (t (format nil "<~a>~a</~a>" k (esc (default-text v)) k))))))

(defun host-statement-xml (s)
  "One Query or Mutation: where its response lands, what its submission
   sends, and the submission. The response lands where the statement's NAME
   says (the owned-model rule): an owned bind's node, as its text — refused
   when the model calculates it or may make it readonly; an owned instance,
   whole — refused unless the model declares it host-filled; else an instance
   of the interface's own, of that name, holding the Query's default until the
   response comes. A Query is sent when the form is ready."
  (let* ((name (statement-name s))
         (query (eq (statement-kind s) :query))
         (what (if query "Query" "Mutation"))
         (cargs (cddr (statement-expr s)))
         (tool (literal-text (first cargs)))
         (args (second cargs))
         (default (and query (third cargs)))
         (every (and query (literal-text (fourth cargs))))
         (model (translation-model *tr*))
         (ob (owned-bind model name))
         (oi (assoc name (owned-model-instances model) :test #'string=))
         (sid (claim-id (format nil "submit-~a" name)))
         (shape (and (consp default) (eq (first default) :object) default))
         target path (type :nodes))
    (unless (or (member default '(nil :null)) shape)
      (no-home what "a default that is not a literal object"))
    (cond
      (ob
       (when (bind-may-be-readonly-p ob)
         (return-from host-statement-xml
           (refusal :write-readonly "~a = ~a(...) writes its response into ~a, a node the model ~a" name what
                    (owned-bind-id ob) (if (bind-calculated-p ob) "calculates" "may make readonly"))))
       (setf target (format nil "replace=\"text\" targetref=\"~a\"" (esc (owned-bind-path ob)))
             ;; the target is written in the model's own context; the result
             ;; is read from anywhere, so by the context-free path
             path (owned-bind-ref ob) type (bind-value-type ob) shape nil))
      (oi
       (unless (cdr oi)
         (return-from host-statement-xml
           (refusal :fill-undeclared-instance "~a = ~a(...) would replace the model's instance ~a, which the model does not declare host-filled"
                    name what name)))
       (setf target (format nil "replace=\"instance\" instance=\"~a\"" (esc name))
             path (format nil "instance('~a')" name)))
      (t
       (let ((iid (claim-id (ncname name))) (root (ncname name)))
         (push (format nil "<xf:instance id=\"~a\"><~a xmlns=\"\">~a</~a></xf:instance>"
                       iid root (if shape (shape-xml shape) "") root)
               (host-instances *tr*))
         (setf target (format nil "replace=\"instance\" instance=\"~a\"" iid)
               path (format nil "instance('~a')" iid)))))
    (let ((ref
            (cond
              ((and (not query) (owned-model-default-instance-p model))
               ;; over an owned model a Mutation sends the model's data, which
               ;; its binds gate (a submission sends only valid data)
               (when (and (consp args) (rest args))
                 (note :dropped "Mutation args" "the model's data is what is sent, gated by its validity, not the args"))
               "/")
              (t
               (unless (or (member args '(nil :null)) (and (consp args) (eq (first args) :object)))
                 (no-home what "arguments that are not a literal object"))
               (let ((aid (claim-id (format nil "args-~a" name)))
                     (pairs (and (consp args) (rest args))))
                 (push (format nil "<xf:instance id=\"~a\"><args xmlns=\"\">~{~a~}</args></xf:instance>" aid
                               (loop for (k . v) in pairs
                                     when (xml-name-p k)
                                       collect (format nil "<~a>~a</~a>" k
                                                       (if (or (literal-text v) (member v '(:true :false)))
                                                           (esc (default-text v)) "")
                                                       k)))
                       (host-instances *tr*))
                 (loop for (k . v) in pairs
                       do (cond ((not (xml-name-p k))
                                 (note :no-home (format nil "argument ~a" k) "an argument whose name is not an XML name"))
                                ((or (literal-text v) (member v '(:true :false :null))) nil)
                                (t (handler-case
                                       (let ((x (xpath-of v)))
                                         (push (format nil "<xf:bind nodeset=\"instance('~a')/~a\" calculate=\"~a\"/>" aid k (esc x))
                                               (model-extras *tr*))
                                         (when (and query (consp v) (eq (first v) :state))
                                           (pushnew sid (gethash (second v) (value-sends *tr*)) :test #'string=)))
                                     (no-home (c) (note :no-home (no-home-what c) (no-home-why c)))))))
                 (format nil "instance('~a')" aid))))))
      (push (format nil "<xf:submission id=\"~a\" ref=\"~a\" resource=\"openui-tool:~a\" method=\"post\" ~a~@[ oui:every=\"~a\"~]/>"
                    sid (esc ref) (esc (or tool "")) target every)
            (model-extras *tr*))
      (when query
        (push (format nil "<xf:send ev:event=\"xforms-ready\" submission=\"~a\"/>" sid) (model-extras *tr*)))
      (setf (gethash name (translation-host *tr*)) (list :path path :type type :shape shape :submission sid))
      (if query
          (progn (note :home "Query" "an instance filled by a submission (replace), sent when the form is ready")
                 (when every
                   (note :home "Query refresh" (format nil "every ~a seconds: marked on the submission for the host's clock (oui:every)" every))))
          (note :home "Mutation" "a submission; its response in an instance of its own")))))

(defun host-data-xml ()
  "Each Query and Mutation the program declares (HOST-STATEMENT-XML)."
  (dolist (name (translation-order *tr*))
    (let ((s (gethash name (translation-statements *tr*))))
      (when (member (statement-kind s) '(:query :mutation))
        (setf (translation-current *tr*) name)
        (handler-case (host-statement-xml s)
          (no-home (c) (note :no-home (no-home-what c) (no-home-why c))))))))

(defun entry-statement ()
  (or (gethash "root" (translation-statements *tr*))
      (loop for name in (translation-order *tr*)
            for s = (gethash name (translation-statements *tr*))
            when (and (eq (statement-kind s) :value) (consp (statement-expr s))
                      (eq (first (statement-expr s)) :call)
                      (member (second (statement-expr s)) '("Stack" "Card") :test #'string=))
              return s)))

(defun ui-instance-xml ()
  (labels ((emit (prefix)
             (let ((heads (remove-duplicates
                           (loop for (path) in (ui-nodes *tr*)
                                 when (and (> (length path) (length prefix))
                                           (equal (subseq path 0 (length prefix)) prefix))
                                   collect (nth (length prefix) path))
                           :test #'string= :from-end t)))
               (format nil "~{~a~}"
                       (loop for h in heads
                             for p = (append prefix (list h))
                             collect (format nil "<~a>~a~a</~a>" h
                                             (esc (or (cdr (assoc p (ui-nodes *tr*) :test #'equal)) ""))
                                             (emit p) h))))))
    (format nil "<xf:instance id=\"~a\"><ui xmlns=\"\">~a</ui></xf:instance>" +ui-instance-id+ (emit '()))))

(defun ui-binds-xml ()
  (format nil "~{~a~}"
          (loop for (path . plist) in (ui-binds *tr*)
                collect (let ((constraints (loop for (k v) on plist by #'cddr when (eq k :constraint) collect v)))
                          (format nil "<xf:bind nodeset=\"~a\"~@[ type=\"~a\"~]~@[ required=\"~a\"~]~@[ relevant=\"~a\"~]~@[ calculate=\"~a\"~]~@[ constraint=\"~a\"~]/>"
                                  (esc (ui-path path)) (getf plist :type) (getf plist :required)
                                  (and (getf plist :relevant) (esc (getf plist :relevant)))
                                  (and (getf plist :calculate) (esc (getf plist :calculate)))
                                  (and constraints (esc (format nil "~{~a~^ and ~}" constraints))))))))

(defun insert-before-model-end (model-text extra)
  (let ((end (search "</xf:model>" model-text :from-end t)))
    (if end
        (concatenate 'string (subseq model-text 0 end) extra (subseq model-text end))
        (cl-ppcre:regex-replace "/>\\s*$" model-text (format nil ">~a</xf:model>" extra)))))

(defun statement-status (name report)
  (let ((rows (remove-if-not (lambda (r) (equal (getf r :statement) name)) report)))
    (cond ((null rows) :unreached)
          ((notany (lambda (r) (eq (getf r :status) :no-home)) rows) :home)
          ((some (lambda (r) (eq (getf r :status) :home)) rows) :partial)
          (t :none))))

(defun program-verdict (tr)
  "WHOLLY when every statement reached has a home; NOT when no field, choice
   or trigger came through; PARTLY otherwise. REFUSED when a refusal was met."
  (let* ((report (translation-report tr))
         (no-home (some (lambda (r) (eq (getf r :status) :no-home)) report))
         (interactive (some (lambda (r) (and (eq (getf r :status) :home)
                                             (member (getf r :why) '("input" "textarea" "select1" "radio" "select" "trigger"
                                                                     "input on a boolean node" "case")
                                                     :test #'string=)))
                            report)))
    (cond ((translation-refusals tr) :refused)
          ((not no-home) :wholly)
          ((not interactive) :not)
          (t :partly))))

(defun translate-program (statements &key (model (empty-owned-model)) (mode :final) (title "OpenUI"))
  "STATEMENTS (READ-PROGRAM's) as an XForms document over MODEL: a
   TRANSLATION, whose DOCUMENT is NIL when a refusal was met."
  (let ((*tr* (make-instance 'translation :model model :mode mode)))
    (dolist (s statements)
      (unless (gethash (statement-name s) (translation-statements *tr*))
        (setf (translation-order *tr*) (append (translation-order *tr*) (list (statement-name s)))))
      (setf (gethash (statement-name s) (translation-statements *tr*)) s))
    (state-statements-xml)
    (host-data-xml)
    (let* ((entry (entry-statement))
           (body (if entry
                     (progn (setf (translation-current *tr*) (statement-name entry))
                            (push (statement-name entry) (translation-visiting *tr*))
                            (component-xml (statement-expr entry) (statement-name entry)))
                     ""))
           (extras (format nil "~a~{~a~}~a~{~a~}" (ui-instance-xml) (reverse (host-instances *tr*))
                           (ui-binds-xml) (reverse (model-extras *tr*))))
           (ns (format nil "~{ xmlns:~a=\"~a\"~}"
                       (loop for (prefix . uri) in (owned-model-namespaces model)
                             unless (member prefix '("" "xf" "h" "ev" "xsd" "oui") :test #'string=)
                               append (list prefix (esc uri)))))
           (text (format nil "<h:html xmlns:h=\"http://www.w3.org/1999/xhtml\" xmlns:xf=\"http://www.w3.org/2002/xforms\" xmlns:ev=\"http://www.w3.org/2001/xml-events\" xmlns:xsd=\"http://www.w3.org/2001/XMLSchema\" xmlns:oui=\"~a\"~a><h:head><h:title>~a</h:title>~a</h:head><h:body>~a</h:body></h:html>"
                         +openui-namespace+ ns (esc title) (insert-before-model-end (owned-model-text model) extras) body)))
      (setf (translation-report *tr*) (reverse (translation-report *tr*))
            (translation-refusals *tr*) (reverse (translation-refusals *tr*))
            (translation-text *tr*) text
            (translation-verdict *tr*) (program-verdict *tr*))
      (unless (translation-refusals *tr*)
        (setf (translation-document *tr*) (parse-text text)
              (translation-host-text *tr*) (host-text text)
              (translation-host-document *tr*) (parse-text (translation-host-text *tr*))))
      *tr*)))
