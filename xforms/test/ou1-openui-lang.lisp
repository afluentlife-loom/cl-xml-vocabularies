;;;; xforms/test/ou1-openui-lang.lisp — OpenUI Lang over a checked XForms
;;;; model (OU1): the suite of the cl-xml-vocabularies-xforms-openui system,
;;;; run by its own test system, not by the gate's xforms entry.
;;;;
;;;;   READER     OpenUI's own grammar fixtures (spec/fixtures/1.0/grammar),
;;;;              each statement's values computed from the parse by a small
;;;;              evaluator of the specification's operators (section 3.2) and
;;;;              compared with the values its expected.json gives; the
;;;;              streaming fixtures' chunks read to the batch parse; every
;;;;              corpus program read the same line by line, and in chunks cut
;;;;              at random byte offsets, as whole.
;;;;   CORPUS     each program's verdict (wholly, partly, not), pinned as
;;;;              measured, and its document compiled and run.
;;;;   LAYERS     the booking model owned; each way of weakening it refused,
;;;;              by the translator and, for a hand-written XForms interface, by
;;;;              CHECK-LAYERS; a narrowing interface accepted and the model's
;;;;              required still blocking submission.
;;;;   PERSON     the pending age: the form not submittable, as XForms says and
;;;;              OpenUI's per-control rules would not.
;;;;   STREAM     end equals whole and nothing retracted, every program; the
;;;;              hold fires on a forward condition, and without it states are
;;;;              retracted.
;;;;   END TO END the booking interface over the booking model, a value
;;;;              written, the binds firing.
;;;;   HOST DATA  a Query as an instance a submission fills, @Run as a send,
;;;;              @Each and Table as repeats: the portable document's shape,
;;;;              and the corpus's host-data programs run on the FormModel with
;;;;              a host performing their submissions (in-process tools).
;;;;   SHOP       host data over an owned model that declares an instance
;;;;              host-filled: the model's calculates follow the host's data;
;;;;              a Query or Mutation into what the model does not allow
;;;;              refused, by the translator and by CHECK-LAYERS.
;;;;   SHOP READS the model's data read where the context is another
;;;;              instance's node (a Query's argument, a condition, a named
;;;;              value, @Set's value); the table's index after a host fill;
;;;;              the note for an Input on a calculated node.

(defpackage #:cl-xml-vocabularies-xforms-openui/test
  (:use #:cl)
  (:local-nicknames (#:ou #:cl-xml-vocabularies-xforms-openui)
                    (#:xf #:cl-xml-vocabularies-xforms)
                    (#:nav #:cl-xml-vocabularies/dom))
  (:import-from #:cl-xml-vocabularies/test #:check #:reset-counts #:report)
  (:export #:run-openui-tests))

(in-package #:cl-xml-vocabularies-xforms-openui/test)

(defun fixture (path)
  (asdf:system-relative-pathname "cl-xml-vocabularies-xforms-openui" (format nil "fixtures/~a" path)))

(defun fixture-text (path) (uiop:read-file-string (fixture path)))

(defun corpus-files ()
  ;; the wildcard merged in: SYSTEM-RELATIVE-PATHNAME reads * as a literal name
  (sort (directory (merge-pathnames (make-pathname :name :wild :type "oui") (fixture "corpus/")))
        #'string< :key #'namestring))

;;; ── a small evaluator of section 3, for the grammar fixtures ─────────

(defun to-number (v)
  (cond ((numberp v) v)
        ((eq v :true) 1)
        ((stringp v) (or (ignore-errors (let ((*read-eval* nil)) (let ((n (read-from-string v))) (and (numberp n) n)))) 0))
        (t 0)))

(defun truthy (v) (not (member v '(:false :null 0 ""))))

(defun ev (e env)
  (cond ((or (stringp e) (numberp e) (member e '(:true :false :null))) e)
        (t (ecase (first e)
             (:array (mapcar (lambda (x) (ev x env)) (rest e)))
             (:object (loop for (k . v) in (rest e) collect (cons k (ev v env))))
             (:ref (let ((s (gethash (second e) env))) (if s (ev (ou:statement-expr s) env) :null)))
             (:not (if (truthy (ev (second e) env)) :false :true))
             (:neg (- (to-number (ev (second e) env))))
             (:index (let ((a (ev (second e) env)) (i (ev (third e) env)))
                       (if (listp a) (nth (to-number i) a) :null)))
             (:member (let ((a (ev (second e) env)) (f (third e)))
                        (cond ((and (consp a) (consp (first a)) (stringp (car (first a))))
                               (or (cdr (assoc f a :test #'string=)) :null))
                              ((listp a) (mapcar (lambda (x) (if (listp x) (nth (parse-integer f) x) :null)) a))
                              (t :null))))
             (:binop
              (destructuring-bind (op a b) (rest e)
                (cond ((string= op "&&") (let ((x (ev a env))) (if (truthy x) (ev b env) x)))
                      ((string= op "||") (let ((x (ev a env))) (if (truthy x) x (ev b env))))
                      (t (let ((x (ev a env)) (y (ev b env)))
                           (flet ((bool (p) (if p :true :false)))
                             (cond ((string= op "+") (if (or (stringp x) (stringp y))
                                                         (format nil "~a~a" x y)
                                                         (+ (to-number x) (to-number y))))
                                   ((string= op "-") (- (to-number x) (to-number y)))
                                   ((string= op "*") (* (to-number x) (to-number y)))
                                   ((string= op "/") (if (zerop (to-number y)) 0 (/ (to-number x) (to-number y))))
                                   ((string= op "%") (if (zerop (to-number y)) 0 (rem (to-number x) (to-number y))))
                                   ((string= op "==") (bool (= (to-number x) (to-number y))))
                                   ((string= op ">") (bool (> (to-number x) (to-number y))))
                                   ((string= op "<") (bool (< (to-number x) (to-number y))))
                                   (t :unsupported))))))))
             (:call (list* :call (second e) (mapcar (lambda (x) (ev x env)) (cddr e))))))))

(defun program-env (text)
  (let ((env (make-hash-table :test 'equal)))
    (dolist (s (ou:read-program text)) (setf (gethash (ou:statement-name s) env) s))
    env))

(defun statement-value (text name)
  (let ((env (program-env text)))
    (ev (ou:statement-expr (gethash name env)) env)))

(defun json-strings (text)
  "A JSON array of strings (the streaming fixtures' chunks.json), read by the
   OpenUI lexer: its double-quoted strings take JSON's escapes (section 1.3)."
  (loop for tok in (ou:lex text) when (eq (first tok) :string) collect (second tok)))

(defun statement-texts (statements) (mapcar #'ou:statement-text statements))

;;; ── READER ────────────────────────────────────────────────────────────

(defun reader-cells ()
  ;; values transcribed from each fixture's expected.json
  (let ((g (lambda (c) (fixture-text (format nil "spec/grammar-~a.oui" c)))))
    (check "OU1 reader: 003 two fences joined, ``` inside a string kept"
           '((:call "Text" "use ``` here") (:call "Text" "B"))
           (list (statement-value (funcall g "003-fence-multiple-joined") "a")
                 (statement-value (funcall g "003-fence-multiple-joined") "b")))
    (check "OU1 reader: 004 comments stripped, markers in strings kept"
           (list "a // not a comment" "b # not a comment either"
                 (format nil "line one~%// still inside the string"))
           (loop for n in '("t" "u" "v")
                 collect (third (statement-value (funcall g "004-comment-strip") n))))
    (check "OU1 reader: 005 escapes"
           (list (format nil "q\"d\\b~ctA" #\Tab) "it's" (format nil "x~%y"))
           (loop for n in '("a" "b" "c") collect (third (statement-value (funcall g "005-lex-escapes") n))))
    (check "OU1 reader: 006 minus after a value subtracts; after a comma it is a number; ; skipped"
           '(-1 3 3 -5)
           (fourth (statement-value (funcall g "006-lex-minus-and-skip") "c")))
    (check "OU1 reader: 008 precedence, associativity, optional and trailing commas"
           '(5 6 3 5 :true "ok" 1 9)
           (fourth (statement-value (funcall g "008-expr-precedence-and-keys") "c")))
    (check "OU1 reader: 008 object keys (names, strings, numbers, $names, component names)"
           '(("name" . "x") ("quoted key" . 1) ("2" . "two") ("s" . 3) ("Card" . 4))
           (first (fourth (statement-value (funcall g "008-expr-precedence-and-keys") "o"))))
    (check "OU1 reader: 009 indexing, a digit field, a pluck"
           '(3 "zero" (1 3))
           (fourth (statement-value (funcall g "009-member-digits-field") "c")))
    (check "OU1 reader: m.0.1 reads the field 0.1 (section 1.5)"
           '(:member (:ref "m") "0.1") (ou:parse-expression-text "m.0.1"))
    (let ((s (ou:read-program (fixture-text "spec/entry-006-ternary-root-multiline.oui"))))
      (check "OU1 reader: a ternary root over three lines is one statement"
             '("$dark" "root" "darkPage" "lightPage") (mapcar #'ou:statement-name s))
      (check "OU1 reader: ... and parses as a ternary"
             :ternary (first (ou:statement-expr (second s))))))
  ;; the streaming fixtures: their chunks read to the batch parse
  (dolist (c '("001-worked-example" "003-multiline-ternary-across-chunks"
               "005-fence-arrives-late" "006-truncated-string-escape"))
    (let* ((chunks (json-strings (fixture-text (format nil "spec/streaming-~a.json" c))))
           (whole (format nil "~{~a~}" chunks)))
      (check (format nil "OU1 reader: streaming fixture ~a, streamed equals batch" c)
             (statement-texts (ou:read-program whole))
             (statement-texts (ou:read-program-streamed whole :chunks chunks)))))
  ;; 001: nothing completes before its newline; header completes with chunk 2
  (let ((r (ou:make-statement-reader)))
    (check "OU1 reader: 001 chunk 1 completes root only (header is pending)"
           '("root") (mapcar #'ou:statement-name (ou:reader-feed r (format nil "root = Stack([header, kpis])~%header = Te")))))
  ;; the corpus: every statement-shaped line a statement; lines, chunks, whole agree
  (dolist (f (corpus-files))
    (let* ((text (uiop:read-file-string f))
           (whole (statement-texts (ou:read-program text))))
      (check (format nil "OU1 reader: ~a, one statement per statement line" (pathname-name f))
             (count-if #'ou::statement-line-p (ou::split-lines text)) (length whole))
      (check (format nil "OU1 reader: ~a, line by line equals whole" (pathname-name f))
             whole (statement-texts (ou:read-program-streamed text)))
      (let ((*random-state* (sb-ext:seed-random-state 1130)))
        (dotimes (k 5)
          (let* ((cuts (sort (loop repeat 8 collect (random (1+ (length text)))) #'<))
                 (chunks (loop for (a b) on (append '(0) cuts (list (length text)))
                               while b collect (subseq text a b))))
            (check (format nil "OU1 reader: ~a, random chunks ~d equal whole" (pathname-name f) k)
                   whole (statement-texts (ou:read-program-streamed text :chunks chunks)))))))))

;;; ── CORPUS ────────────────────────────────────────────────────────────

(defparameter +corpus-verdicts+
  '(("01-chart-with-data" :not) ("02-contact-form" :partly) ("03-dashboard" :not)
    ("04-e-commerce-product" :partly) ("05-pricing-page" :partly) ("06-settings-panel" :partly)
    ;; whole since host data has a home: a Table's literal rows, a Query, @Each
    ("07-simple-table" :wholly) ("08-patterns-search-sort" :wholly) ("09-patterns-crud" :wholly)
    ("10-patterns-analytics" :partly) ("11-patterns-server-health" :partly)
    ("12-patterns-tabbed-dashboard" :partly) ("13-reactive-state-help" :wholly)
    ("14-syntax-signup" :partly) ("15-specification-compact" :wholly))
  "Each corpus program's verdict, as measured (the record's corpus table).")

(defun corpus-cells ()
  (dolist (f (corpus-files))
    (let* ((name (pathname-name f))
           (tr (ou:translate-program (ou:read-program (uiop:read-file-string f)))))
      (check (format nil "OU1 corpus: ~a verdict" name)
             (second (assoc name +corpus-verdicts+ :test #'string=)) (ou:translation-verdict tr))
      (check (format nil "OU1 corpus: ~a compiles and runs" name)
             t (and (ou:translation-document tr)
                    (xf:form-model-p (ou:compile-over-model (ou::empty-owned-model) (ou:translation-document tr)
                                                            (ou:translation-host-document tr)))
                    t)))))

;;; ── LAYERS ────────────────────────────────────────────────────────────

(defun booking-model () (ou:load-owned-model (fixture "models/booking.xml")))
(defun booking-text () (fixture-text "programs/booking.oui"))

(defun refusal-codes (text &optional (model (booking-model)))
  (mapcar #'first (ou:translation-refusals (ou:translate-program (ou:read-program text) :model model))))

(defun with-statement (text name replacement)
  "TEXT with the statement NAME replaced by REPLACEMENT (or added when absent)."
  (let ((lines (ou::split-lines text)) (done nil))
    (format nil "~{~a~%~}"
            (append (loop for l in lines
                          collect (if (eql 0 (search (format nil "~a =" name) l))
                                      (progn (setf done t) replacement)
                                      l))
                    (unless done (list replacement))))))

(defun check-layers-code (document-text &optional (model (booking-model)))
  (handler-case (progn (ou:check-layers model (ou::parse-text document-text)) :accepted)
    (ou:layer-refused (c) (ou:layer-refused-code c))))

(defun layer-cells ()
  (let ((b (booking-text)))
    (check "OU1 layers: the booking interface compiles over the owned model"
           '() (refusal-codes b))
    (check "OU1 layers: (a) dropping the model's required is refused"
           '(:drop-required)
           (refusal-codes (with-statement b "nameField" "nameField = FormControl(\"Name\", Input(\"name\", null, \"text\", {required: false}, $name))")))
    (check "OU1 layers: (b) overriding the model's constraint is refused"
           '(:override-constraint :override-constraint)
           (refusal-codes (with-statement b "nightsField" "nightsField = FormControl(\"Nights\", Input(\"nights\", null, \"number\", {min: 0, max: 30}, $nights))")))
    (check "OU1 layers: (b') adding a rule to a model node is refused too (the model owns its rules)"
           '(:override-constraint)
           (refusal-codes (with-statement b "notesField" "notesField = FormControl(\"Notes\", TextArea(\"notes\", null, 4, {maxLength: 10}, $notes))")))
    (check "OU1 layers: (c) overriding the model's calculate is refused"
           '(:override-calculate) (refusal-codes (with-statement b "$total" "$total = 0")))
    (check "OU1 layers: (c') redeclaring a model node's data is refused"
           '(:redeclare-model-node) (refusal-codes (with-statement b "$nights" "$nights = 5")))
    (check "OU1 layers: (d) @Set of a calculated node is refused"
           '(:write-readonly)
           (refusal-codes (with-statement b "oneNight" "oneNight = Button(\"Free\", @Set($total, 0))")))
    (check "OU1 layers: (d') @Reset of a calculated node is refused"
           '(:write-readonly)
           (refusal-codes (with-statement b "oneNight" "oneNight = Button(\"Clear\", @Reset($total))")))
    (check "OU1 layers: @Set of a writable model node is allowed"
           '() (refusal-codes (with-statement b "oneNight" "oneNight = Button(\"Two\", @Set($nights, 2))")))
    (check "OU1 layers: (e) binding to a node the model does not declare is refused"
           '(:undeclared-node)
           (refusal-codes (with-statement b "nameField" "nameField = FormControl(\"Discount\", Input(\"d\", null, \"text\", null, $discount))")))
    ;; the document-level check, over a hand-written XForms interface
    (let* ((good (ou:translation-text (ou:translate-program (ou:read-program b) :model (booking-model))))
           (end (search "</xf:model>" good)))
      (flet ((model-plus (extra) (concatenate 'string (subseq good 0 end) extra (subseq good end)))
             (body-plus (extra) (cl-ppcre:regex-replace "</h:body>" good (format nil "~a</h:body>" extra))))
        (check "OU1 layers: the translator's document passes CHECK-LAYERS" :accepted (check-layers-code good))
        (check "OU1 layers: (b) a bind overriding a model node's constraint is refused"
               :bind-on-model-node (check-layers-code (model-plus "<xf:bind nodeset=\"/booking/nights\" constraint=\"true()\"/>")))
        (check "OU1 layers: (c) a bind giving a model node a calculate is refused"
               :bind-on-model-node (check-layers-code (model-plus "<xf:bind nodeset=\"/booking/total\" calculate=\"0\"/>")))
        (check "OU1 layers: an owned bind changed in place is refused"
               :owned-bind-altered
               (check-layers-code (cl-ppcre:regex-replace "required=\"true\\(\\)\"" good "required=\"false()\"")))
        (check "OU1 layers: an owned instance changed is refused"
               :owned-instance-altered (check-layers-code (cl-ppcre:regex-replace "<rate>120</rate>" good "<rate>1</rate>")))
        (check "OU1 layers: (d) a setvalue on the calculated node is refused"
               :write-readonly
               (check-layers-code (body-plus "<xf:trigger><xf:label>x</xf:label><xf:setvalue ev:event=\"DOMActivate\" bind=\"total\">0</xf:setvalue></xf:trigger>")))
        (check "OU1 layers: a control reaching a model node by path is refused"
               :ref-outside-binds
               (check-layers-code (body-plus "<xf:input ref=\"/booking/total\"><xf:label>t</xf:label></xf:input>")))
        (check "OU1 layers: (e) a control bound to an undeclared bind is refused"
               :undeclared-node
               (check-layers-code (body-plus "<xf:input bind=\"discount\"><xf:label>d</xf:label></xf:input>")))))
    ;; narrowing: hiding the required name behind an interface condition
    (let* ((text (with-statement (with-statement b "$compact" "$compact = true")
                   "root" "root = Card([CardHeader(\"Booking\"), $compact ? nightsField : nameField, totalText])"))
           (tr (ou:translate-program (ou:read-program text) :model (booking-model)))
           (fm (ou:compile-over-model (booking-model) (ou:translation-document tr))))
      (check "OU1 layers: a narrowing interface (hiding the name) compiles" '() (ou:translation-refusals tr))
      (check "OU1 layers: ... and the model's required name still blocks submission" nil (xf:form-submittable-p fm))
      (xf:form-model-set-value fm "Ann" "name")
      (check "OU1 layers: ... until the hidden name is given" t (xf:form-submittable-p fm)))))

;;; ── PERSON ────────────────────────────────────────────────────────────

(defun person-cells ()
  (let* ((model (ou:load-owned-model (fixture "models/person.xml")))
         (tr (ou:translate-program (ou:read-program (fixture-text "programs/person.oui")) :model model)))
    (check "OU1 person: translates wholly" :wholly (ou:translation-verdict tr))
    (loop for (state age submittable) in '(("pending" "" nil) ("invalid" "x" nil) ("valid" "30" t))
          do (let ((fm (ou:compile-over-model model (ou:translation-document tr))))
               (xf:form-model-set-value fm age "age")
               (check (format nil "OU1 person: age ~s is ~a" age state)
                      state (xf:validity-name (xf:validity fm (first (xf::bind-nodes-in fm "age" nil)))))
               (check (format nil "OU1 person: age ~s, submittable ~a" age submittable)
                      submittable (xf:form-submittable-p fm))))))

;;; ── STREAM ────────────────────────────────────────────────────────────

(defparameter +forward-condition+
  "root = Stack([help, body])
help = $showHelp ? Callout(\"info\", \"Tip\", \"x\") : TextContent(\"no help\")
body = TextContent(\"body\")
$showHelp = true
"
  "A program whose condition reads a $variable declared after it.")

(defun stream-cells ()
  (flet ((cell (name text model)
           (let ((r (ou:stream-program text :model model)))
             (check (format nil "OU1 stream: ~a, end equals whole" name) t (ou:stream-run-end-equals-whole-p r))
             (check (format nil "OU1 stream: ~a, nothing retracted" name) '() (ou:stream-run-retractions r))
             r)))
    (dolist (f (corpus-files))
      (let ((r (cell (pathname-name f) (uiop:read-file-string f) (ou::empty-owned-model))))
        (check (format nil "OU1 stream: ~a, nothing held" (pathname-name f)) '() (ou:stream-run-held r))))
    (cell "booking" (booking-text) (booking-model))
    (cell "person" (fixture-text "programs/person.oui") (ou:load-owned-model (fixture "models/person.xml")))
    (let ((r (cell "shop" (fixture-text "programs/shop.oui") (ou:load-owned-model (fixture "models/shop.xml")))))
      (check "OU1 stream: shop, nothing held" '() (ou:stream-run-held r)))
    (let ((r (cell "forward condition" +forward-condition+ (ou::empty-owned-model))))
      (check "OU1 stream: the forward condition is held until its $variable arrives"
             '(("help" 3)) (ou:stream-run-held r)))
    (let ((r (ou:stream-program +forward-condition+ :hold nil)))
      (check "OU1 stream: without the hold, the forward condition's states are retracted"
             2 (length (ou:stream-run-retractions r)))
      (check "OU1 stream: ... though the end still equals the whole (claim A alone does not see it)"
             t (ou:stream-run-end-equals-whole-p r)))))

;;; ── END TO END (in-process, the FormModel) ────────────────────────────

(defun end-to-end-cells ()
  (let* ((model (booking-model))
         (tr (ou:translate-program (ou:read-program (booking-text)) :model model :title "Booking"))
         (fm (ou:compile-over-model model (ou:translation-document tr))))
    (check "OU1 end to end: initial total 240" "240" (xf:form-model-value fm "total"))
    (xf:form-model-set-value fm "9" "nights")
    (check "OU1 end to end: nights 9, total 1080" "1080" (xf:form-model-value fm "total"))
    (check "OU1 end to end: nights 9, notes relevant" t
           (getf (find "notesField" (xf:control-states fm) :key (lambda (s) (getf s :key)) :test #'equal) :relevant))
    (xf:form-model-set-value fm "20" "nights")
    (check "OU1 end to end: nights 20 is invalid" "invalid"
           (xf:validity-name (getf (find "nightsField" (xf:control-states fm) :key (lambda (s) (getf s :key)) :test #'equal) :validity)))
    (xf:form-model-activate fm :id "oneNight")
    (check "OU1 end to end: One night sets nights 1, total 120" '("1" "120")
           (list (xf:form-model-value fm "nights") (xf:form-model-value fm "total")))))

;;; ── A CALCULATED VALUE (section 5.1's plain statement) ────────────────

(defparameter +derived+
  "$price = 100
tax = $price * 0.18
total = $price + tax
priceField = FormControl(\"Price\", Input(\"price\", null, \"number\", null, $price))
root = Stack([priceField, TextContent(\"Tax: \" + tax), TextContent(\"Total: \" + total)])
"
  "Values that follow other values, written as the specification says to
   write them: plain statements, not $variables.")

(defun derived-cells ()
  (let* ((tr (ou:translate-program (ou:read-program +derived+)))
         (fm (ou:compile-over-model (ou::empty-owned-model) (ou:translation-document tr)))
         (text (ou:translation-text tr)))
    (check "OU1 derived: translates wholly, with no statement of our own" :wholly (ou:translation-verdict tr))
    (check "OU1 derived: tax is a calculate bind on a node of the interface's instance"
           t (and (search "<xf:bind nodeset=\"instance('ui')/v-tax\" calculate=\"(instance('ui')/price * 0.18)\"/>" text) t))
    (check "OU1 derived: total reads tax through its node (a calculate over a calculate)"
           t (and (search "calculate=\"(instance('ui')/price + instance('ui')/v-tax)\"" text) t))
    (flet ((v (name) (xf:form-model-eval fm (format nil "string(instance('ui')/~a)" name))))
      (check "OU1 derived: price 100, tax 18, total 118" '("18" "118") (list (v "v-tax") (v "v-total")))
      (xf:form-model-input fm (first (xf:form-model-eval fm "instance('ui')/price")) "200")
      (check "OU1 derived: price 200, tax 36, total 236 (the binds recalculate)" '("36" "236")
             (list (v "v-tax") (v "v-total"))))))

;;; ── HOST DATA (a Query, @Each, Table; the host that submits) ──────────

(defun corpus-text (name) (fixture-text (format nil "corpus/~a.oui" name)))

(defun hosted (text tools &optional (model (ou::empty-owned-model)))
  "TEXT translated over MODEL, run on the in-process FormModel with a host
   performing its submissions through TOOLS, the ready Queries pumped:
   (values FM HOST TRANSLATION)."
  (let* ((tr (ou:translate-program (ou:read-program text) :model model))
         (fm (ou:compile-over-model model (ou:translation-document tr) (ou:translation-host-document tr)))
         (host (ou:make-submission-host fm (ou:translation-document tr) (ou:local-handler :tools tools))))
    (ou:pump host)
    (values fm host tr)))

(defun fm-string (fm expr) (xf:form-model-string fm expr))

(defun fm-input (fm path text) (xf:form-model-input fm (first (xf:form-model-eval fm path)) text))

(defun keyed-values (fm key)
  (loop for s in (xf:control-states fm) when (equal (getf s :key) key) collect (getf s :value)))

(defun key-relevant (fm key)
  (getf (find key (xf:control-states fm) :key (lambda (s) (getf s :key)) :test #'equal) :relevant))

(defparameter +tickets+
  "<tickets><rows><item><id>1</id><title>Printer jam</title><priority>high</priority></item><item><id>2</id><title>New laptop</title><priority>low</priority></item></rows></tickets>")

(defun host-data-cells ()
  ;; the portable document: XForms 1.1 as written, the lowering apart
  (let* ((tr (ou:translate-program (ou:read-program (corpus-text "09-patterns-crud"))))
         (text (ou:translation-text tr)))
    (check "OU1 host data: a Query is an instance filled by a submission (replace=\"instance\")"
           t (and (search "<xf:submission id=\"submit-tickets\" ref=\"instance('args-tickets')\" resource=\"openui-tool:list_tickets\" method=\"post\" replace=\"instance\" instance=\"tickets\"/>" text) t))
    (check "OU1 host data: ... sent when the form is ready" t
           (and (search "<xf:send ev:event=\"xforms-ready\" submission=\"submit-tickets\"/>" text) t))
    (check "OU1 host data: @Run of a Mutation and of a Query are sends, in order" t
           (and (search "<xf:send submission=\"submit-createResult\"/><xf:send submission=\"submit-tickets\"/>" text) t))
    (check "OU1 host data: Table with @Each columns is one repeat over the Query's rows" t
           (and (search "<xf:repeat id=\"tbl-rows\" nodeset=\"instance('tickets')/rows/item\"><xf:output ref=\"title\"/>" text) t))
    (check "OU1 host data: an @Each variable is the repeat item, context()" t
           (and (search "value=\"context()/id\"" text) t))
    (check "OU1 host data: the document passes CHECK-LAYERS" :accepted
           (handler-case (progn (ou:check-layers (ou::empty-owned-model) (ou:translation-document tr)) :accepted)
             (ou:layer-refused (c) (ou:layer-refused-code c))))
    (check "OU1 host data: the lowered document has no send left (this FormModel does no submission)" nil
           (and (search "<xf:send" (ou:translation-host-text tr)) t)))
  ;; CRUD, run
  (let ((created '()) (updated '()))
    (multiple-value-bind (fm host)
        (hosted (corpus-text "09-patterns-crud")
                (list (cons "list_tickets" (lambda (a) (declare (ignore a)) +tickets+))
                      (cons "create_ticket" (lambda (a) (push a created) "<ok/>"))
                      (cons "update_ticket" (lambda (a) (push a updated) "<ok/>"))))
      (check "OU1 host data: CRUD, the Query's rows shown" '("Printer jam" "New laptop") (keyed-values fm "title")
             :test #'equal)
      (fm-input fm "instance('ui')/title" "Broken chair")
      (xf:form-model-activate fm :id "createBtn")
      (check "OU1 host data: CRUD, Create runs the Mutation, then the Query again"
             '("submit-createResult" "submit-tickets") (ou:pump host) :test #'equal)
      (check "OU1 host data: ... the Mutation sent what the fields held at the send, before the reset"
             '((("title" . "Broken chair") ("priority" . "medium"))) created :test #'equal)
      (check "OU1 host data: ... and the reset ran" "" (fm-string fm "instance('ui')/title"))
      (xf:form-model-set-index fm "tbl-rows" 2)
      (xf:form-model-activate fm :id "buttontbl-1")
      (check "OU1 host data: CRUD, a row's Edit copies that row (@Set from the @Each variable) and opens the modal"
             '("2" "New laptop" "low" t)
             (list (fm-string fm "instance('ui')/editId") (fm-string fm "instance('ui')/editTitle")
                   (fm-string fm "instance('ui')/editPriority") (key-relevant fm "rel-editModal-1"))
             :test #'equal)
      (fm-input fm "instance('ui')/editTitle" "New laptop (14in)")
      (xf:form-model-activate fm :id "saveBtn")
      (ou:pump host)
      (check "OU1 host data: CRUD, Save sends the edited ticket"
             '((("id" . "2") ("title" . "New laptop (14in)") ("priority" . "low"))) updated :test #'equal)))
  ;; search and sort
  (multiple-value-bind (fm)
      (hosted (corpus-text "08-patterns-search-sort")
              (list (cons "get_repos" (lambda (a) (declare (ignore a))
                                        "<data><rows><item><name>alpha</name><stars>9</stars><forks>1</forks></item><item><name>beta</name><stars>10</stars><forks>5</forks></item><item><name>gamma</name><stars>2</stars><forks>7</forks></item></rows></data>"))))
    (check "OU1 host data: search-sort, sorted by stars, descending, as numbers" '("beta" "alpha" "gamma")
           (keyed-values fm "name") :test #'equal)
    (fm-input fm "instance('ui')/search" "et")
    (check "OU1 host data: search-sort, @Filter contains" '("beta") (keyed-values fm "name") :test #'equal)
    (fm-input fm "instance('ui')/search" "")
    (fm-input fm "instance('ui')/sortBy" "forks")
    (check "OU1 host data: search-sort, sorted by the field the select names" '("gamma" "beta" "alpha")
           (keyed-values fm "name") :test #'equal)
    (fm-input fm "instance('ui')/search" "zzz")
    (check "OU1 host data: search-sort, no match: the empty state shown, the table hidden" '(nil t)
           (list (key-relevant fm "rel-emptyState-1") (key-relevant fm "rel-emptyState-2")) :test #'equal))
  ;; a Query's arguments: fetched again when the control that writes one changes
  (let ((asked '()))
    (multiple-value-bind (fm host)
        (hosted (corpus-text "10-patterns-analytics")
                (list (cons "get_usage_metrics"
                            (lambda (a) (let ((d (parse-integer (cdr (assoc "days" a :test #'string=)))))
                                          (push d asked)
                                          (format nil "<data><totalEvents>~d</totalEvents><totalUsers>~d</totalUsers><data><item><events>~d</events></item><item><events>~d</events></item></data></data>"
                                                  (* d 100) (* d 3) d (* 3 d)))))))
      (check "OU1 host data: analytics, the Query sent with its argument; a member and @Round(@Avg(pluck)) read it"
             '((7) "700" "14") (list asked (fm-string fm "instance('data')/totalEvents")
                                     (fm-string fm "round(avg(instance('data')/data/item/events), 0)"))
             :test #'equal)
      (fm-input fm "instance('ui')/days" "30")
      (check "OU1 host data: analytics, a change of the argument's control fetches again"
             '(("submit-data") "3000") (list (ou:pump host) (fm-string fm "instance('data')/totalEvents"))
             :test #'equal)))
  ;; a Query's refresh, marked for the host's clock
  (multiple-value-bind (fm host tr)
      (hosted (corpus-text "11-patterns-server-health")
              (list (cons "get_server_health" (lambda (a) (declare (ignore a)) "<health><cpu>41.26</cpu><memory>63</memory><latencyP95>120</latencyP95><errorRate>0.013</errorRate></health>"))))
    (check "OU1 host data: server health, the refresh interval on the submission (oui:every)" t
           (and (search "oui:every=\"30\"" (ou:translation-text tr)) t))
    (check "OU1 host data: server health, @Round of a member" "41.3" (fm-string fm "string(round(instance('health')/cpu, 1))"))
    (check "OU1 host data: server health, the host's clock refreshes it" '("submit-health") (ou:refresh-due host)
           :test #'equal))
  ;; literal rows
  (multiple-value-bind (fm) (hosted (corpus-text "07-simple-table") '())
    (check "OU1 host data: simple table, literal rows an instance of the interface's own, five rows of four"
           '(5 "Ava Patel" "Engineering" "132000" "6.5")
           (list (length (keyed-values fm "c1")) (first (keyed-values fm "c1")) (first (keyed-values fm "c2"))
                 (first (keyed-values fm "c3")) (first (keyed-values fm "c4")))
           :test #'equal)))

;;; ── HOST DATA OVER AN OWNED MODEL (the shop) ──────────────────────────

(defun shop-model () (ou:load-owned-model (fixture "models/shop.xml")))

(defun shop-text () (fixture-text "programs/shop.oui"))

(defun shop-cells ()
  (check "OU1 shop: the model declares its price list host-filled, its limits not"
         '(("") ("prices" . t) ("limits")) (ou:owned-model-instances (shop-model)) :test #'equal)
  (let ((prices "<prices><rows><item><code>tea</code><price>3</price></item><item><code>coffee</code><price>4</price></item></rows></prices>"))
    (multiple-value-bind (fm host tr)
        (hosted (shop-text) (list (cons "list_prices" (lambda (a) (declare (ignore a)) prices))) (shop-model))
      (check "OU1 shop: translates wholly, nothing refused" '(:wholly nil)
             (list (ou:translation-verdict tr) (ou:translation-refusals tr)) :test #'equal)
      (check "OU1 shop: the Query fills the model's own price list; the model's price and total follow"
             '("3" "6") (list (xf:form-model-value fm "price") (xf:form-model-value fm "total")) :test #'equal)
      (check "OU1 shop: the price table repeats the host's rows" '("tea" "coffee") (keyed-values fm "code")
             :test #'equal)
      (xf:form-model-set-value fm "coffee" "item")
      (check "OU1 shop: coffee, total 8" "8" (xf:form-model-value fm "total"))
      (setf prices "<prices><rows><item><code>tea</code><price>3</price></item><item><code>coffee</code><price>5</price></item></rows></prices>")
      (xf:form-model-activate fm :id "refreshBtn")
      (ou:pump host)
      (check "OU1 shop: Refresh prices (@Run of the Query) fetches again; the total follows" "10"
             (xf:form-model-value fm "total"))))
  ;; the translator's refusals
  (flet ((codes (line) (refusal-codes (with-statement (shop-text) (subseq line 0 (position #\Space line)) line)
                                      (shop-model))))
    (check "OU1 shop: a Query into a model instance not declared host-filled is refused"
           '(:fill-undeclared-instance) (codes "limits = Query(\"get_limits\", {}, {})"))
    (check "OU1 shop: a Mutation writing a calculated node is refused"
           '(:write-readonly) (codes "total = Mutation(\"quote\", {})"))
    (check "OU1 shop: a Query writing a calculated node is refused"
           '(:write-readonly) (codes "price = Query(\"quote\", {}, {})"))
    (check "OU1 shop: a Query writing a writable model node is allowed"
           '() (codes "item = Query(\"suggest\", {}, {})")))
  ;; the check over a hand-written document
  (let* ((good (ou:translation-text (ou:translate-program (ou:read-program (shop-text)) :model (shop-model))))
         (end (search "</xf:model>" good)))
    (flet ((model-plus (extra) (check-layers-code (concatenate 'string (subseq good 0 end) extra (subseq good end)) (shop-model)))
           (body-plus (extra) (check-layers-code (cl-ppcre:regex-replace "</h:body>" good (format nil "~a</h:body>" extra)) (shop-model))))
      (check "OU1 shop: the translator's document passes CHECK-LAYERS" :accepted (check-layers-code good (shop-model)))
      (check "OU1 shop: a submission replacing the limits (not declared host-filled) is refused"
             :fill-undeclared-instance (model-plus "<xf:submission id=\"x\" resource=\"r\" replace=\"instance\" instance=\"limits\"/>"))
      (check "OU1 shop: a submission replacing the default instance (the order) is refused"
             :fill-undeclared-instance (model-plus "<xf:submission id=\"x\" resource=\"r\" replace=\"instance\"/>"))
      (check "OU1 shop: a submission writing the calculated total is refused"
             :write-readonly (model-plus "<xf:submission id=\"x\" resource=\"r\" replace=\"text\" targetref=\"/order/total\"/>"))
      (check "OU1 shop: a submission writing a model node by a path no bind owns is refused"
             :ref-outside-binds (model-plus "<xf:submission id=\"x\" resource=\"r\" replace=\"text\" targetref=\"instance('limits')/maxqty\"/>"))
      (check "OU1 shop: a bind on the host-filled price list is refused (the model owns its rules)"
             :bind-on-model-node (model-plus "<xf:bind nodeset=\"instance('prices')/rows/item/price\" constraint=\"true()\"/>"))
      (check "OU1 shop: an output reading the host-filled price list by path is allowed"
             :accepted (body-plus "<xf:output ref=\"instance('prices')/rows/item[1]/price\"/>"))
      (check "OU1 shop: an input writing the host-filled price list by path is refused"
             :ref-outside-binds (body-plus "<xf:input ref=\"instance('prices')/rows/item[1]/price\"><xf:label>p</xf:label></xf:input>"))
      (check "OU1 shop: a repeat over the limits by path is refused"
             :ref-outside-binds (body-plus "<xf:repeat nodeset=\"instance('limits')/*\"><xf:output ref=\".\"/></xf:repeat>"))
      (check "OU1 shop: a relative ref inside a repeat over the host's rows is allowed"
             :accepted (body-plus "<xf:repeat nodeset=\"instance('prices')/rows/item\"><xf:output ref=\"code\"/></xf:repeat>"))
      (check "OU1 shop: an input inside a repeat over the host's rows, writing a row, is refused"
             :ref-outside-binds (body-plus "<xf:repeat nodeset=\"instance('prices')/rows/item\"><xf:input ref=\"price\"><xf:label>p</xf:label></xf:input></xf:repeat>")))))

;;; ── THE MODEL'S DATA READ AWAY FROM ITS DEFAULT INSTANCE (the shop) ───
;;; An expression the translator writes may be evaluated on a node of another
;;; instance: a Query's argument on its args instance, a condition or a named
;;; value on the interface's instance, @Set's value on its target. A leading /
;;; there selects that instance's root; the model's data is read by
;;; instance() instead.

(defun shop-variant (&rest replacements)
  "The shop program with each (NAME LINE) of REPLACEMENTS put in."
  (let ((text (shop-text)))
    (loop for (name line) in replacements do (setf text (with-statement text name line)))
    text))

(defun shop-reads-cells ()
  (let ((prices "<prices><rows><item><code>tea</code><price>3</price></item><item><code>coffee</code><price>4</price></item></rows></prices>")
        (asked '()))
    ;; a Query's argument
    (multiple-value-bind (fm host tr)
        (hosted (shop-variant '("prices" "prices = Query(\"list_prices\", {item: $item}, {rows: []})"))
                (list (cons "list_prices" (lambda (a) (push (cdr (assoc "item" a :test #'string=)) asked) prices)))
                (shop-model))
      (check "OU1 shop reads: a Query's argument is read by instance(), not from the args instance's own root" t
             (and (search "<xf:bind nodeset=\"instance('args-prices')/item\" calculate=\"instance()/item\"/>" (ou:translation-text tr)) t))
      (check "OU1 shop reads: ... the document passes CHECK-LAYERS" :accepted
             (check-layers-code (ou:translation-text tr) (shop-model)))
      (xf:form-model-set-value fm "coffee" "item")
      (ou:pump host)
      (check "OU1 shop reads: the tool receives $item's current value, and again when it changes"
             '("tea" "coffee") (reverse asked) :test #'equal))
    ;; a condition and a named value on the interface's instance; @Set from the model
    (multiple-value-bind (fm)
        (hosted (shop-variant '("root" "root = Card([CardHeader(\"Order\"), itemField, qtyField, big, dblText, copyBtn])")
                              '("big" "big = $item == \"coffee\" ? TextContent(\"coffee!\") : TextContent(\"not coffee\")")
                              '("dbl" "dbl = $qty * 2")
                              '("dblText" "dblText = TextContent(\"\" + dbl)")
                              '("$note" "$note = \"\"")
                              '("copyBtn" "copyBtn = Button(\"Copy\", Action([@Set($note, $item)]))"))
                (list (cons "list_prices" (lambda (a) (declare (ignore a)) prices)))
                (shop-model))
      (let ((before (list (key-relevant fm "rel-big-1") (fm-string fm "instance('ui')/v-dbl"))))
        (xf:form-model-set-value fm "coffee" "item")
        (xf:form-model-set-value fm "3" "qty")
        (check "OU1 shop reads: a condition over $item and a named value over $qty (on the interface's instance) follow the model"
               '((nil "4") (t "6")) (list before (list (key-relevant fm "rel-big-1") (fm-string fm "instance('ui')/v-dbl")))
               :test #'equal))
      (xf:form-model-activate fm :id "copyBtn")
      (check "OU1 shop reads: @Set($note, $item) copies the model's value (setvalue's value is evaluated on its target)"
             "coffee" (fm-string fm "instance('ui')/note")))
    ;; the repeat index after the host fills the table (XForms 1.1 9.3.3, 11.10)
    (multiple-value-bind (fm host)
        (hosted (shop-text) (list (cons "list_prices" (lambda (a) (declare (ignore a)) prices))) (shop-model))
      (let ((filled (fm-string fm "string(index('priceTable-rows'))")))
        (xf:form-model-activate fm :id "refreshBtn")
        (ou:pump host)
        (check "OU1 shop reads: the price table's index is its last row after the host fills it, and after a refresh"
               '("2" "2") (list filled (fm-string fm "string(index('priceTable-rows'))")) :test #'equal))))
  ;; a Mutation over an owned model: the lowered send copies the model's data
  ;; (its origin is evaluated in the outbox, so not by a leading /)
  (let ((sent '()))
    (multiple-value-bind (fm host)
        (hosted (fixture-text "programs/person.oui") (list (cons "submit_person" (lambda (a) (push a sent) "<ok/>")))
                (ou:load-owned-model (fixture "models/person.xml")))
      (xf:form-model-set-value fm "30" "age")
      (xf:form-model-activate fm :id "sendBtn")
      (ou:pump host)
      (check "OU1 shop reads: person's Mutation sends the model's data as it stands at the send"
             '((("name" . "Ann") ("age" . "30"))) sent :test #'equal)))
  ;; an Input on a node the model calculates
  (let* ((tr (ou:translate-program (ou:read-program (shop-variant '("root" "root = Card([CardHeader(\"Order\"), itemField, totField])")
                                                                  '("totField" "totField = FormControl(\"Total\", Input(\"total\", null, null, null, $total))")))
                                   :model (shop-model)))
         (fm (ou:compile-over-model (shop-model) (ou:translation-document tr) (ou:translation-host-document tr))))
    (check "OU1 shop reads: an Input on the calculated total is accepted, the control read only, the report saying why"
           '(:wholly nil t ("read only: the model calculates it"))
           (list (ou:translation-verdict tr) (ou:translation-refusals tr)
                 (and (getf (find "totField" (xf:control-states fm) :key (lambda (s) (getf s :key)) :test #'equal) :readonly) t)
                 (loop for r in (ou:translation-report tr)
                       when (and (equal (getf r :statement) "totField") (equal (getf r :construct) "Input")
                                 (eq (getf r :status) :note))
                         collect (getf r :why)))
           :test #'equal)))

(defun long-program (n)
  "A Card of N short fields in the interface's own state: too long for a
   phone, so it must page (or, preferring scroll, be refused)."
  (format nil "root = Card([CardHeader(\"Long\"), ~{f~d~^, ~}])~%~{f~d = FormControl(\"Field ~:*~d\", Input(\"f~:*~d\", null, \"text\", null, $f~:*~d))~%~}~{$f~d = \"\"~%~}"
          (loop for i from 1 to n collect i) (loop for i from 1 to n collect i) (loop for i from 1 to n collect i)))

(defun stacked-program (n)
  "LONG-PROGRAM's card with labels of 20 characters or more, so each row
   stacks (the label above the field): on an iPhone held sideways a step
   would hold fewer than three of them."
  (format nil "root = Card([CardHeader(\"Long\"), ~{f~d~^, ~}])~%~{f~d = FormControl(\"A long question, number ~:*~d\", Input(\"f~:*~d\", null, \"text\", null, $f~:*~d))~%~}~{$f~d = \"\"~%~}"
          (loop for i from 1 to n collect i) (loop for i from 1 to n collect i) (loop for i from 1 to n collect i)))

(defun fit-cells ()
  "The pre-flight layout on a translation: a form that will not fit never
   reaches a device unpaged and unannounced (ou:fit-translation)."
  (dolist (case (list (list "shop" (shop-text) (shop-model)) (list "booking" (booking-text) (booking-model))))
    (destructuring-bind (name text model) case
      (let ((tr (ou:translate-program (ou:read-program text) :model model :title name)))
        (ou:fit-translation tr)
        (check (format nil "OU1 fit: the ~a program fits every class it must; no warning, not paged" name)
               '(nil nil) (list (ou:translation-layout-warnings tr)
                                (and (search "xfl-steps" (ou:translation-text tr)) t))
               :test #'equal))))
  (let ((tr (ou:translate-program (ou:read-program (long-program 20)) :model (booking-model) :title "Long")))
    (ou:fit-translation tr)
    (check "OU1 fit: a long program is paged, said so, and still compiles over its model and runs"
           '((:layout-paged) t nil t)
           (list (mapcar #'first (ou:translation-layout-warnings tr))
                 (and (search "xfl-steps" (ou:translation-text tr)) t)
                 (ou:translation-refusals tr)
                 (and (xf:make-form-model (ou:translation-host-document tr)) t))
           :test #'equal))
  (let ((tr (ou:translate-program (ou:read-program (long-program 20)) :model (booking-model) :title "Long")))
    (ou:fit-translation tr :prefer :scroll :on-overflow :refuse)
    (check "OU1 fit: preferring scroll, with overflow refused, the program is refused on the refusal channel, naming the class; no document"
           '(:layout-overflow t nil)
           (list (first (first (ou:translation-refusals tr)))
                 (and (search "iPhone" (second (first (ou:translation-refusals tr)))) t)
                 (ou:translation-document tr))
           :test #'equal)))

;;; ── live follow-ups: a paged form's Queries, one clock per Query, a
;;; ── device class no step fits (internal record of 2026-12-16) ──────────────────────────────

(defun long-shop-program (n)
  "The shop program with N more short fields in its card: it pages on a
   phone, and its Query must still fill."
  (with-output-to-string (out)
    (write-string (cl-ppcre:regex-replace "refreshBtn\\]\\)" (shop-text)
                                          (format nil "refreshBtn, ~{f~d~^, ~}])" (loop for i from 1 to n collect i)))
                  out)
    (loop for i from 1 to n
          do (format out "~&f~d = FormControl(\"Field ~d\", Input(\"f~d\", null, \"text\", null, $f~d))~%$f~d = \"\"~%" i i i i i))))

(defun followup-cells ()
  "A paged form's Queries fill (the host finds the interface's instance by
   its id); one clock refreshes its own Query (REFRESH-DUE :ONLY); a device
   class no step can fit is warned of, not paged for and not refused."
  (let ((prices "<prices><rows><item><code>tea</code><price>3</price></item><item><code>coffee</code><price>4</price></item></rows></prices>"))
    (flet ((rows (paged)
             (let ((tr (ou:translate-program (ou:read-program (long-shop-program 20)) :model (shop-model) :title "Shop")))
               (when paged (ou:fit-translation tr))
               (let* ((fm (ou:compile-over-model (shop-model) (ou:translation-document tr) (ou:translation-host-document tr)))
                      (host (ou:make-submission-host fm (ou:translation-document tr)
                                                     (ou:local-handler :tools (list (cons "list_prices" (lambda (a) (declare (ignore a)) prices)))))))
                 (list (and (search "xfl-steps" (ou:translation-text tr)) t)
                       (handler-case (progn (ou:pump host) (keyed-values fm "code"))
                         (error (c) (list :error (princ-to-string c)))))))))
      (check "OU1 paged host: a long shop, unpaged, fills its price rows" '(nil ("tea" "coffee")) (rows nil) :test #'equal)
      (check "OU1 paged host: the same shop paged into steps fills the same rows (the interface's instance found by its id)"
             '(t ("tea" "coffee")) (rows t) :test #'equal)))
  (flet ((lowered (instance)
           (ou:host-text (format nil "<xf:model>~a<xf:submission id=\"s\" ref=\"/\" resource=\"r\" replace=\"instance\" instance=\"x\"/><xf:send submission=\"s\"/></xf:model>"
                                 instance))))
    (check "OU1 paged host: the interface's instance by its id, whatever its root's spelling: <ui/>, another prefix, single quotes, a declared default namespace"
           '(t t t t)
           (mapcar (lambda (instance) (let ((h (ignore-errors (lowered instance))))
                                        (and h (search "<openui-inbox" h) (search "id=\"openui-outbox\"" h) t)))
                   '("<xf:instance id=\"ui\"><ui/></xf:instance>"
                     "<f:instance id=\"ui\"><ui></ui></f:instance>"
                     "<xf:instance class='a' id='ui'><ui xmlns=''><x/></ui></xf:instance>"
                     "<xf:instance id=\"ui\"><ui xmlns=\"urn:u\"/></xf:instance>"))
           :test #'equal)
    (check "OU1 paged host: under a root that declares a default namespace, the inbox is in no namespace"
           t (and (search "<openui-inbox xmlns=\"\"/>" (lowered "<xf:instance id=\"ui\"><ui xmlns=\"urn:u\"></ui></xf:instance>")) t)))
  (check "OU1 paged host: a form that submits with no interface instance is refused, never lowered without an inbox"
         :refused (handler-case (progn (ou:host-text "<xf:model><xf:submission id=\"s\" ref=\"/\" resource=\"r\" replace=\"instance\" instance=\"x\"/><xf:send submission=\"s\"/></xf:model>") :lowered)
                    (error () :refused)))
  ;; one clock, one Query
  (let ((a 0) (b 0))
    (multiple-value-bind (fm host)
        (hosted (format nil "root = Card([CardHeader(\"Two\"), TextContent(a.cpu), TextContent(b.cpu)])~%a = Query(\"health_a\", {}, {cpu: 0}, 5)~%b = Query(\"health_b\", {}, {cpu: 0}, 30)~%")
                (list (cons "health_a" (lambda (x) (declare (ignore x)) (incf a) "<data><cpu>1</cpu></data>"))
                      (cons "health_b" (lambda (x) (declare (ignore x)) (incf b) "<data><cpu>2</cpu></data>"))))
      (declare (ignore fm))
      ;; a refresh that raises is that cell's failure, not the run's
      (flet ((refresh (&rest keys)
               (handler-case (apply #'ou:refresh-due host keys) (error (c) (list :error (princ-to-string c))))))
        (check "OU1 refresh clocks: :only one Query's id performs that Query alone"
               '(("submit-a") 2 1) (list (refresh :only "submit-a") a b) :test #'equal)
        (check "OU1 refresh clocks: :only an id no Query's refresh marks performs nothing"
               '(() 2 1) (list (refresh :only "submit-none") a b) :test #'equal)
        (check "OU1 refresh clocks: :only a list performs those; no :only performs every marked Query, as before"
               '(("submit-a" "submit-b") ("submit-a" "submit-b") 4 3)
               (list (refresh :only '("submit-b" "submit-a")) (refresh) a b) :test #'equal))))
  ;; a step charged what the fit test counts: an iPhone held sideways holds
  ;; three of the shop's units a step, so it is paged for; stacked rows (two a
  ;; step there) scroll within each step instead
  (let ((tr (ou:translate-program (ou:read-program (shop-text)) :model (shop-model) :title "Shop")))
    (ou:fit-translation tr :fit '(("iphone" . "portrait") ("iphone" . "landscape")) :on-overflow :refuse)
    (check "OU1 fit: the shop on an iPhone held sideways, overflow refused: paged into steps of three or more units, not refused"
           '((:layout-paged) nil t t)
           (list (mapcar #'first (ou:translation-layout-warnings tr)) (ou:translation-refusals tr)
                 (and (ou:translation-document tr) t) (and (search "xfl-steps" (ou:translation-text tr)) t))
           :test #'equal))
  (let ((tr (ou:translate-program (ou:read-program (stacked-program 20)) :model (booking-model) :title "Long")))
    (ou:fit-translation tr :fit '(("iphone" . "portrait") ("iphone" . "landscape")) :on-overflow :refuse)
    (check "OU1 fit: stacked rows on an iPhone held sideways, overflow refused: paged for the upright iPhone, not refused, warned that each step scrolls sideways"
           '((:layout-paged :layout-scroll-in-step) nil t t)
           (list (mapcar #'first (ou:translation-layout-warnings tr)) (ou:translation-refusals tr)
                 (and (ou:translation-document tr) t) (and (search "xfl-steps" (ou:translation-text tr)) t))
           :test #'equal)))

(defun run-openui-tests ()
  "Every OU1 cell: (values PASS FAIL)."
  (reset-counts)
  (reader-cells)
  (corpus-cells)
  (layer-cells)
  (person-cells)
  (derived-cells)
  (host-data-cells)
  (shop-cells)
  (shop-reads-cells)
  (stream-cells)
  (end-to-end-cells)
  (fit-cells)
  (followup-cells)
  (report))
