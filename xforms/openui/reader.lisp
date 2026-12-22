;;;; xforms/openui/reader.lisp — a reader for OpenUI Lang 1.0, from its
;;;; published specification (thesysdev/openui, spec/language.md, sections
;;;; 1 and 2.1, and section 4's completion rule), line by line, as a stream.
;;;;
;;;; Source text is prepared (section 1.2: fences, comments, trimming), lexed
;;;; (1.3), split into statements by the boundary rules of 1.4 (a newline
;;;; ends a statement only at bracket depth zero, outside a string, with no
;;;; ternary open and the next line not starting with `?'), and each
;;;; statement parsed by the grammar of 1.6 into an s-expression:
;;;;
;;;;   "text" | 12.5 | :true | :false | :null
;;;;   (:ref NAME)  (:state "$NAME")  (:call COMPONENT ARG...)  (:fn NAME ARG...)
;;;;   (:array E...)  (:object (KEY . E)...)  (:binop OP A B)  (:not E)  (:neg E)
;;;;   (:ternary C A B)  (:member E FIELD)  (:index E I)  (:assign "$NAME" E)
;;;;
;;;; (:fn NAME ...) is an `@NAME(...)' call, NAME without the `@'.
;;;;
;;;; THE STREAM. A STATEMENT-READER is fed text a chunk at a time (a line, in
;;;; the harness); each feed answers the statements that COMPLETED with it
;;;; (section 4 rule 1: completed statements are parsed once and never
;;;; change). The pending tail is not parsed until READER-FINISH, the host's
;;;; end of stream (rule 7), which closes it implicitly (rule 2). This reader
;;;; never shows a pending statement: that is its one choice the
;;;; specification leaves open, made so that nothing it shows is a guess.

(in-package #:cl-xml-vocabularies-xforms-openui)

;;; ── 1.2 Source text ───────────────────────────────────────────────────

(defun statement-line-p (line)
  "LINE starts a statement: a name or $name, then `=' (not `==')."
  (and (cl-ppcre:scan "^\\s*\\$?[A-Za-z_][A-Za-z0-9_]*\\s*=(?!=)" line) t))

(defun fence-line (line)
  "When LINE is a fence line (three backticks at its start, not closed again
   on the same line), its tag and the code after the tag, as two values;
   else NIL."
  (let ((s (string-left-trim '(#\Space #\Tab) line)))
    (when (and (>= (length s) 3) (string= "```" s :end2 3)
               (not (search "```" s :start2 3)))
      (let* ((rest (subseq s 3))
             (sp (position-if (lambda (c) (member c '(#\Space #\Tab))) rest))
             (tag (if sp (subseq rest 0 sp) rest))
             (code (if sp (string-left-trim '(#\Space #\Tab) (subseq rest sp)) "")))
        (values t tag code)))))

(defun split-lines (text)
  (let ((lines '()) (start 0))
    (loop for i = (position #\Newline text :start start)
          do (push (string-right-trim '(#\Return) (subseq text start (or i (length text)))) lines)
             (if i (setf start (1+ i)) (return)))
    (nreverse lines)))

(defun line-dq-state (line open)
  "Whether a double-quoted string is open at LINE's end, given OPEN at its start."
  (loop with esc = nil
        for c across line
        do (cond (esc (setf esc nil))
                 ((and open (char= c #\\)) (setf esc t))
                 ((char= c #\") (setf open (not open))))
        finally (return open)))

(defun extract-fences (text)
  "Section 1.2 step 1: the program out of markdown code fences."
  (let ((lines (split-lines text))
        (blocks '()) (outside '()) (current nil) (tag nil) (in nil) (dq nil))
    (flet ((close-block ()
             (unless (equal tag "openui-js") (push (nreverse current) blocks))
             (setf in nil current nil tag nil dq nil)))
      (dolist (line lines)
        (multiple-value-bind (fence ftag code) (fence-line line)
          (cond ((and in fence (not dq)) (close-block))
                (in (push line current) (setf dq (line-dq-state line dq)))
                (fence (setf in t tag ftag current '())
                       (when (plusp (length code))
                         (push code current) (setf dq (line-dq-state code nil))))
                (t (push line outside)))))
      (when in (close-block)))
    (setf blocks (nreverse blocks) outside (nreverse outside))
    (if (null blocks)
        text
        (let ((first-code (find-if (lambda (l)
                                     (let ((s (string-left-trim '(#\Space #\Tab) l)))
                                       (and (plusp (length s))
                                            (not (eql 0 (search "//" s)))
                                            (not (char= (char s 0) #\#)))))
                                   (first blocks))))
          (cond ((and first-code (statement-line-p first-code))
                 (format nil "~{~a~^~%~}" (loop for b in blocks append b)))
                ((some #'statement-line-p outside)
                 (format nil "~{~a~^~%~}" outside))
                (t (format nil "~{~a~^~%~}" (loop for b in blocks append b))))))))

(defun strip-comments (text)
  "Section 1.2 step 2: `//' and `#' to the end of the line, outside strings."
  (with-output-to-string (out)
    (let ((n (length text)) (i 0) (quote-char nil))
      (loop while (< i n)
            do (let ((c (char text i)))
                 (cond (quote-char
                        (write-char c out)
                        (cond ((and (char= c #\\) (< (1+ i) n))
                               (write-char (char text (1+ i)) out) (incf i))
                              ((char= c quote-char) (setf quote-char nil))))
                       ((or (char= c #\") (char= c #\'))
                        (setf quote-char c) (write-char c out))
                       ((or (char= c #\#)
                            (and (char= c #\/) (< (1+ i) n) (char= (char text (1+ i)) #\/)))
                        (loop while (and (< i n) (char/= (char text i) #\Newline)) do (incf i))
                        (decf i))
                       (t (write-char c out))))
               (incf i)))))

(defun prepare-source (text &key (streaming nil))
  "Section 1.2: fences, comments, trimming. While STREAMING only leading
   whitespace is trimmed, since a trailing newline is what completes a
   statement (section 4 rule 1)."
  (let ((s (strip-comments (extract-fences text))))
    (if streaming
        (string-left-trim '(#\Space #\Tab #\Newline #\Return) s)
        (string-trim '(#\Space #\Tab #\Newline #\Return) s))))

;;; ── 1.3 Lexical elements ──────────────────────────────────────────────

(defun ident-start-p (c) (or (alpha-char-p c) (char= c #\_)))
(defun ident-char-p (c) (or (alphanumericp c) (char= c #\_)))

(defun value-token-p (tok)
  "A token after which `-' is subtraction (section 1.3): a literal, a
   reference, a call's `)' or `]', but not `}'."
  (and tok (or (member (first tok) '(:name :state :string :number))
               (and (eq (first tok) :op) (member (second tok) '(")" "]") :test #'string=)))))

(defun lex (text)
  "TEXT as tokens (TYPE VALUE START END). TYPE is :NAME, :STATE, :AT,
   :STRING, :NUMBER, :OP or :NL. A string left open at the end is closed and
   its token's TYPE is :STRING with a fifth element :OPEN. Lexing never fails."
  (let ((n (length text)) (i 0) (out '()))
    (labels ((peek (k) (and (< (+ i k) n) (char text (+ i k))))
             (emit (type value start) (push (list type value start i) out)))
      (loop while (< i n)
            do (let ((c (char text i)) (start i))
                 (cond
                   ((char= c #\Newline) (incf i) (emit :nl nil start))
                   ((member c '(#\Space #\Tab #\Return)) (incf i))
                   ((or (char= c #\") (char= c #\'))
                    (incf i)
                    (let ((buf (make-string-output-stream)) (closed nil))
                      (loop while (< i n)
                            do (let ((d (char text i)))
                                 (cond ((char= d c) (incf i) (setf closed t) (return))
                                       ((and (char= d #\\) (< (1+ i) n))
                                        (let ((e (char text (1+ i))))
                                          (incf i 2)
                                          (case e
                                            (#\n (write-char #\Newline buf))
                                            (#\t (write-char #\Tab buf))
                                            (#\r (if (char= c #\") (write-char #\Return buf) (write-char e buf)))
                                            (#\b (if (char= c #\") (write-char #\Backspace buf) (write-char e buf)))
                                            (#\f (if (char= c #\") (write-char #\Page buf) (write-char e buf)))
                                            (#\u (if (and (char= c #\") (<= (+ i 4) n)
                                                          (every (lambda (h) (digit-char-p h 16)) (subseq text i (+ i 4))))
                                                     (progn (write-char (code-char (parse-integer text :start i :end (+ i 4) :radix 16)) buf)
                                                            (incf i 4))
                                                     (write-char e buf)))
                                            (t (write-char e buf)))))
                                       ((char= d #\\) (incf i)) ; a backslash at the very end
                                       (t (write-char d buf) (incf i)))))
                      (push (append (list :string (get-output-stream-string buf) start i)
                                    (unless closed (list :open)))
                            out)))
                   ((or (digit-char-p c)
                        (and (char= c #\-) (peek 1) (digit-char-p (peek 1))
                             (not (value-token-p (first out)))))
                    (when (char= c #\-) (incf i))
                    (loop while (and (< i n) (digit-char-p (char text i))) do (incf i))
                    (when (and (peek 0) (char= (peek 0) #\.) (peek 1) (digit-char-p (peek 1)))
                      (incf i)
                      (loop while (and (< i n) (digit-char-p (char text i))) do (incf i)))
                    (let ((mantissa-end i))
                      (when (and (peek 0) (char-equal (peek 0) #\e))
                        (incf i)
                        (when (and (peek 0) (member (peek 0) '(#\+ #\-))) (incf i))
                        (loop while (and (< i n) (digit-char-p (char text i))) do (incf i)))
                      (let* ((all (subseq text start i))
                             (usable (if (digit-char-p (char all (1- (length all))))
                                         all
                                         (subseq text start mantissa-end))))
                        (push (list :number (let ((*read-default-float-format* 'double-float))
                                              (let ((v (with-standard-io-syntax
                                                         (let ((*read-eval* nil)
                                                               (*read-default-float-format* 'double-float))
                                                           (read-from-string usable)))))
                                                (if (and (floatp v) (= v (ftruncate v)) (< (abs v) 1d15))
                                                    (if (search "." usable) v (truncate v))
                                                    v)))
                                    start i)
                              out))))
                   ((or (char= c #\$) (char= c #\@))
                    (incf i)
                    (loop while (and (< i n) (ident-char-p (char text i))) do (incf i))
                    (emit (if (char= c #\$) :state :at)
                          (subseq text (if (char= c #\$) start (1+ start)) i) start))
                   ((ident-start-p c)
                    (loop while (and (< i n) (ident-char-p (char text i))) do (incf i))
                    (emit :name (subseq text start i) start))
                   (t
                    (let ((two (and (peek 1) (coerce (list c (peek 1)) 'string))))
                      (cond ((member two '("==" "!=" ">=" "<=" "&&" "||") :test #'equal)
                             (incf i 2) (emit :op two start))
                            ((char= c #\&) (incf i) (emit :op "&&" start))
                            ((char= c #\|) (incf i) (emit :op "||" start))
                            ((find c "=><+-*/%!?:.,()[]{}")
                             (incf i) (emit :op (string c) start))
                            (t (incf i))))))))) ; a character no rule matches is skipped
    (nreverse out)))

;;; ── 1.4 Statements ────────────────────────────────────────────────────

(defun op-p (tok &rest ops)
  (and tok (eq (first tok) :op) (member (second tok) ops :test #'string=)))

(defun split-statements (tokens &key finish)
  "TOKENS (LEX) as statements, each (TOKENS COMPLETE-P), by section 1.4's
   boundaries. Without FINISH, the last statement is complete only when its
   newline arrived, nothing can extend it, and the next line's first token
   has arrived and is not `?' (section 4 rule 1). With FINISH every
   statement is complete (rule 7)."
  (let ((out '()) (current '()) (depth 0) (qcount 0) (else-empty nil)
        (v (coerce tokens 'vector)))
    (loop for k from 0 below (length v)
          for tok = (aref v k)
          do (cond
               ((eq (first tok) :nl)
                (if (or (plusp depth) (plusp qcount) else-empty)
                    (push tok current)
                    (let ((next (loop for j from (1+ k) below (length v)
                                      unless (eq (first (aref v j)) :nl) return (aref v j))))
                      (cond ((and next (op-p next "?")) (push tok current))
                            ((null next)
                             ;; the next line's first token has not arrived:
                             ;; the boundary is provisional
                             (push tok current))
                            (t (when current (push (list (nreverse current) t) out))
                               (setf current '()))))))
               (t
                (push tok current)
                (when (and (eq (first tok) :string) (member :open tok))
                  (setf depth (max depth 1))) ; an open string holds the statement
                (cond ((op-p tok "(" "[" "{") (incf depth))
                      ((op-p tok ")" "]" "}") (setf depth (max 0 (1- depth))))
                      ((and (zerop depth) (op-p tok "?")) (incf qcount) (setf else-empty nil))
                      ((and (zerop depth) (op-p tok ":") (plusp qcount))
                       (decf qcount) (setf else-empty t))
                      ((zerop depth) (setf else-empty nil))))))
    (let ((tail (remove :nl (nreverse current) :key #'first)))
      (when tail (push (list tail (and finish t)) out)))
    (nreverse out)))

;;; ── 1.5, 1.6 Expressions ──────────────────────────────────────────────

(define-condition openui-parse-failed (error)
  ((why :initarg :why :reader openui-parse-failed-why))
  (:report (lambda (c s) (format s "OpenUI Lang: ~a" (openui-parse-failed-why c)))))

(defvar *toks*)
(defvar *pos*)
(defvar *text*)

(defun tk (&optional (k 0)) (let ((i (+ *pos* k))) (and (< i (length *toks*)) (aref *toks* i))))
(defun advance () (prog1 (tk) (incf *pos*)))
(defun fail (why) (error 'openui-parse-failed :why why))
(defun expect-op (op) (if (op-p (tk) op) (advance) (fail (format nil "expected ~a" op))))

(defun closer-p () (op-p (tk) ")" "]" "}"))

(defun parse-args (closer)
  "Arguments up to CLOSER: commas optional, trailing commas ignored."
  (let ((args '()))
    (loop
      (loop while (op-p (tk) ",") do (advance))
      (cond ((null (tk)) (return))           ; implicitly closed at the end
            ((op-p (tk) closer) (advance) (return))
            ((closer-p) (advance))            ; a closer that does not match is skipped
            (t (push (parse-expr) args))))
    (nreverse args)))

(defun parse-key ()
  (let ((tok (advance)))
    (case (first tok)
      ((:name :string) (second tok))
      (:state (subseq (second tok) 1))
      (:number (subseq *text* (third tok) (fourth tok)))
      (t "?"))))

(defun parse-object ()
  (let ((entries '()))
    (loop
      (loop while (op-p (tk) ",") do (advance))
      (cond ((null (tk)) (return))
            ((op-p (tk) "}") (advance) (return))
            ((closer-p) (advance))
            (t (let ((key (parse-key)))
                 (expect-op ":")
                 (push (cons key (parse-expr)) entries)))))
    (list* :object (nreverse entries))))

(defun parse-primary ()
  (let ((tok (tk)))
    (unless tok (fail "unexpected end"))
    (case (first tok)
      (:string (advance) (second tok))
      (:number (advance) (second tok))
      (:state (advance)
       (if (and (op-p (tk) "=") (not (op-p (tk) "==")))
           (progn (advance) (list :assign (second tok) (parse-expr)))
           (list :state (second tok))))
      (:at (advance)
       (if (op-p (tk) "(")
           (progn (advance) (list* :fn (second tok) (parse-args ")")))
           (list :fn (second tok))))
      (:name
       (advance)
       (let ((name (second tok)))
         (cond ((string= name "true") :true)
               ((string= name "false") :false)
               ((string= name "null") :null)
               ((and (op-p (tk) "(") (or (upper-case-p (char name 0)) (string= name "Action")))
                (advance) (list* :call name (parse-args ")")))
               (t (list :ref name)))))
      (:op
       (cond ((op-p tok "(") (advance)
              (prog1 (parse-expr) (when (op-p (tk) ")") (advance))))
             ((op-p tok "[") (advance) (list* :array (parse-args "]")))
             ((op-p tok "{") (advance) (parse-object))
             (t (fail (format nil "unexpected ~a" (second tok))))))
      (t (fail "unexpected token")))))

(defun parse-postfix ()
  (let ((e (parse-primary)))
    (loop
      (cond ((op-p (tk) ".")
             (advance)
             (setf e (list :member e (if (tk) (parse-key) "?"))))
            ((op-p (tk) "[")
             (advance)
             (let ((i (parse-expr)))
               (when (op-p (tk) "]") (advance))
               (setf e (list :index e i))))
            (t (return e))))))

(defun parse-unary ()
  (cond ((op-p (tk) "!") (advance) (list :not (parse-unary)))
        ((op-p (tk) "-") (advance) (list :neg (parse-unary)))
        (t (parse-postfix))))

(defmacro define-binary-level (name next &rest ops)
  `(defun ,name ()
     (let ((e (,next)))
       (loop while (op-p (tk) ,@ops)
             do (let ((op (second (advance))))
                  (setf e (list :binop op e (,next)))))
       e)))

(define-binary-level parse-multiplicative parse-unary "*" "/" "%")
(define-binary-level parse-additive parse-multiplicative "+" "-")
(define-binary-level parse-comparison parse-additive ">" "<" ">=" "<=")
(define-binary-level parse-equality parse-comparison "==" "!=")
(define-binary-level parse-and parse-equality "&&")
(define-binary-level parse-or parse-and "||")

(defun parse-expr ()
  (let ((c (parse-or)))
    (if (op-p (tk) "?")
        (progn (advance)
               (let ((a (parse-expr)))
                 (if (op-p (tk) ":")
                     (progn (advance) (list :ternary c a (parse-expr)))
                     (list :ternary c a :null))))
        c)))

(defun close-brackets (tokens)
  "Section 4 rule 2: the unclosed brackets of TOKENS closed in reverse order."
  (let ((stack '()))
    (dolist (tok tokens)
      (cond ((op-p tok "(") (push ")" stack))
            ((op-p tok "[") (push "]" stack))
            ((op-p tok "{") (push "}" stack))
            ((and (op-p tok ")" "]" "}") stack (string= (second tok) (first stack)))
             (pop stack))))
    (append tokens (mapcar (lambda (c) (list :op c 0 0)) stack))))

;;; ── 2.1 Statement kinds ───────────────────────────────────────────────

(defclass statement ()
  ((name :initarg :name :reader statement-name)
   (expr :initarg :expr :reader statement-expr)
   (kind :initarg :kind :reader statement-kind
         :documentation ":QUERY, :MUTATION, :STATE or :VALUE (section 2.1).")
   (text :initarg :text :reader statement-text
         :documentation "The statement's source text, as prepared.")
   (incomplete :initarg :incomplete :initform nil :reader statement-incomplete
               :documentation "True when it needed implicit closing."))
  (:documentation "One OpenUI Lang statement, `name = expression'."))

(defmethod print-object ((s statement) stream)
  (print-unreadable-object (s stream :type t)
    (format stream "~a ~(~a~)" (statement-name s) (statement-kind s))))

(defun statement-kind-of (name expr)
  (cond ((and (consp expr) (eq (first expr) :call) (string= (second expr) "Query")) :query)
        ((and (consp expr) (eq (first expr) :call) (string= (second expr) "Mutation")) :mutation)
        ((char= (char name 0) #\$) :state)
        (t :value)))

(defun parse-statement (tokens text)
  "TOKENS (one statement's) as a STATEMENT, or NIL when it has not the shape
   `name = expression' or its expression does not parse (section 1.4: such
   a line is skipped without an error)."
  ;; a statement that spans lines carries its newlines (rules 1-3 of
  ;; section 1.4); the expression grammar has none
  (setf tokens (remove :nl tokens :key #'first))
  (let ((head (first tokens)) (eq-tok (second tokens)))
    (when (and head (member (first head) '(:name :state))
               (op-p eq-tok "="))
      (let ((incomplete (or (some (lambda (tok) (member :open tok)) tokens)
                            (/= (length (close-brackets tokens)) (length tokens)))))
        (handler-case
            (let* ((*toks* (coerce (close-brackets (cddr tokens)) 'vector))
                   (*pos* 0) (*text* text)
                   (expr (parse-expr))
                   (name (second head)))
              (make-instance 'statement
                             :name name :expr expr :kind (statement-kind-of name expr)
                             :text (subseq text (third head)
                                           (fourth (car (last tokens))))
                             :incomplete incomplete))
          (openui-parse-failed () nil))))))

(defun read-program (text)
  "TEXT, a whole OpenUI Lang program, as its statements in order (the batch
   parse): every statement complete, the tail closed implicitly."
  (let* ((prepared (prepare-source text))
         (tokens (lex prepared)))
    (loop for (toks) in (split-statements tokens :finish t)
          for s = (parse-statement toks prepared)
          when s collect s)))

(defun parse-expression-text (text)
  "One expression's TEXT, parsed (for the suites and the REPL)."
  (let ((*toks* (coerce (close-brackets (remove :nl (lex text) :key #'first)) 'vector))
        (*pos* 0) (*text* text))
    (parse-expr)))

;;; ── 4 Streaming ───────────────────────────────────────────────────────

(defclass statement-reader ()
  ((text :initform "" :accessor reader-text
         :documentation "Every chunk received, as received.")
   (completed :initform '() :accessor reader-completed-texts
              :documentation "The completed statements' texts, in order.")
   (statements :initform '() :accessor reader-completed
               :documentation "The completed statements, in order (NIL for a
completed statement that did not parse: skipped, section 1.4).")
   (resets :initform 0 :accessor reader-resets
           :documentation "How many times the prefix changed (rule 4)."))
  (:documentation "OpenUI Lang read as a stream (section 4)."))

(defun make-statement-reader () (make-instance 'statement-reader))

(defun reader-statements-now (reader finish)
  (let* ((prepared (prepare-source (reader-text reader) :streaming (not finish)))
         (prepared (if finish (string-right-trim '(#\Space #\Tab #\Newline #\Return) prepared) prepared))
         (groups (split-statements (lex prepared) :finish finish)))
    (loop for (toks complete) in groups
          while complete
          collect (cons (subseq prepared (third (first toks)) (fourth (car (last toks))))
                        (parse-statement toks prepared)))))

(defun reader-advance (reader finish)
  (let* ((now (reader-statements-now reader finish))
         (old (reader-completed-texts reader))
         (prefix-ok (and (<= (length old) (length now))
                         (every #'string= old (mapcar #'car now)))))
    (unless prefix-ok
      ;; rule 4: the prepared text no longer starts with what completed
      (incf (reader-resets reader))
      (setf old '() (reader-completed reader) '()))
    (let ((new (nthcdr (length old) now)))
      (setf (reader-completed-texts reader) (mapcar #'car now)
            (reader-completed reader) (append (reader-completed reader) (mapcar #'cdr new)))
      (values (remove nil (mapcar #'cdr new)) (not prefix-ok)))))

(defun reader-feed (reader chunk)
  "Feed CHUNK; answer the statements it completed (those that parsed), and,
   second, true when the reader had to start again (rule 4)."
  (setf (reader-text reader) (concatenate 'string (reader-text reader) chunk))
  (reader-advance reader nil))

(defun reader-finish (reader)
  "The host ends the stream (rule 7): the pending tail closed and completed;
   answer the statements this completed."
  (reader-advance reader t))

(defun read-program-streamed (text &key (chunks :lines))
  "TEXT fed to a STATEMENT-READER in CHUNKS (:LINES, each line with its
   newline; or a list of strings), then finished: its statements, as
   completed, in order."
  (let ((r (make-statement-reader)))
    (dolist (c (if (eq chunks :lines)
                   (loop for line in (split-lines text) collect (format nil "~a~%" line))
                   chunks))
      (reader-feed r c))
    (reader-finish r)
    (remove nil (reader-completed r))))
