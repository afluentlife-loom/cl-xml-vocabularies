;;;; src/source-parse/parse.lisp — Lisp source as text, with spans.
;;;;
;;;; WHY NOT THE READER. The CL reader is an interner: `dom:text-run` asks
;;;; the image whether DOM names a package and whether TEXT-RUN is external
;;;; in it. cl-mcp's CST (eclector + stub packages) softens the first
;;;; question but not the second, so a file it reads today it refuses
;;;; tomorrow. Measured 2026-10-02: four src/ files, 379 spec-citation
;;;; edges, unreadable in the MCP image — eval.lisp only because that image
;;;; predated an XSD export, the DOM files because DOM is two-faced (the
;;;; engine's package or FXML.DOM, by reading package). A projection that
;;;; depends on the image cannot back a graph built on demand.
;;;;
;;;; So this reads the standard syntax lexically. A token is its name and
;;;; its package as STRINGS; nothing is interned, no package is consulted,
;;;; nothing is evaluated (#. is a node, not a value). Every node carries
;;;; its character span [start, end). Comments are nodes wherever they
;;;; occur — at top level and inside forms — because 44% of the citations
;;;; live in them.
;;;;
;;;; tools/lenient-reader.lisp is the precedent and makes the same refusal
;;;; to intern, but keeps neither positions nor comments.
;;;;
;;;; RECOVERY. A file that parses is parsed exactly. When a list is still
;;;; open at the end of the text, the file is parsed again treating a "("
;;;; at column 0 as the start of a new top-level form, so one missing ")"
;;;; costs one form, not the rest of the file; SOURCE-RECOVERED-P says so.

(in-package #:cl-xml-vocabularies/source-parse)

(defstruct (node (:constructor make-node
                     (kind start end &key children name package internal-p
                                          text incomplete-p)))
  "KIND is one of :list :vector :token :string :comment :block-comment
:char :quote :backquote :unquote :unquote-splicing :function :read-eval
:feature :label :label-ref :dispatch :error. A token's NAME is its name
after case conversion and escapes; PACKAGE is a string, :KEYWORD,
:UNINTERNED or NIL (unqualified). TEXT is a string's or a comment's
content. INCOMPLETE-P marks a construct the text ends inside."
  kind start end children name package internal-p text incomplete-p)

(defstruct (source (:constructor %make-source
                       (text forms line-starts recovered-p)))
  text forms line-starts recovered-p)

(defvar *text*)
(defvar *pos*)
(defvar *len*)
(defvar *resync* nil
  "True on the recovery pass: a ( at column 0 closes every open list.")

(defun peek-at (&optional (offset 0))
  (let ((i (+ *pos* offset)))
    (when (< i *len*) (char *text* i))))

(defun whitespace-p (c)
  (member c '(#\Space #\Tab #\Newline #\Return #\Page #\Linefeed)))

(defun terminating-p (c)
  "Whitespace or a terminating macro character of the standard syntax."
  (or (whitespace-p c) (member c '(#\( #\) #\" #\' #\` #\, #\;))))

(defun skip-whitespace ()
  (loop while (and (< *pos* *len*) (whitespace-p (char *text* *pos*)))
        do (incf *pos*)))

(defun column-zero-p ()
  (or (zerop *pos*) (char= (char *text* (1- *pos*)) #\Newline)))

;;; ── atoms ──────────────────────────────────────────────────────────

(defun read-string-node (start)
  (incf *pos*)
  (let ((out (make-string-output-stream)))
    (loop
      (let ((c (peek-at)))
        (cond ((null c)
               (return (make-node :string start *pos*
                                  :text (get-output-stream-string out)
                                  :incomplete-p t)))
              ((char= c #\")
               (incf *pos*)
               (return (make-node :string start *pos*
                                  :text (get-output-stream-string out))))
              ((char= c #\\)
               (incf *pos*)
               (when (peek-at) (write-char (peek-at) out) (incf *pos*)))
              (t (write-char c out) (incf *pos*)))))))

(defun read-line-comment (start)
  (let ((end (or (position #\Newline *text* :start *pos*) *len*)))
    (setf *pos* end)
    (make-node :comment start end :text (subseq *text* start end))))

(defun read-block-comment (start)
  "From #| (at START) to its matching |#, nesting."
  (incf *pos* 2)
  (let ((depth 1))
    (loop
      (let ((c (peek-at)))
        (cond ((null c)
               (return (make-node :block-comment start *pos*
                                  :text (subseq *text* start *pos*)
                                  :incomplete-p t)))
              ((and (char= c #\|) (eql (peek-at 1) #\#))
               (incf *pos* 2)
               (when (zerop (decf depth))
                 (return (make-node :block-comment start *pos*
                                    :text (subseq *text* start *pos*)))))
              ((and (char= c #\#) (eql (peek-at 1) #\|))
               (incf *pos* 2) (incf depth))
              (t (incf *pos*)))))))

(defun scan-token ()
  "Consume a token at *POS*. Return (values chars escaped-flags colon-indices
incomplete-p): the token's characters with escapes removed, which of them
were escaped, and the indices of its unescaped colons."
  (let ((chars (make-array 16 :element-type 'character :adjustable t :fill-pointer 0))
        (escaped (make-array 16 :adjustable t :fill-pointer 0))
        (colons '())
        (incomplete nil))
    (flet ((take (c esc)
             (when (and (not esc) (char= c #\:))
               (push (fill-pointer chars) colons))
             (vector-push-extend c chars)
             (vector-push-extend esc escaped)))
      (loop
        (let ((c (peek-at)))
          (cond ((or (null c) (terminating-p c)) (return))
                ((char= c #\\)
                 (incf *pos*)
                 (if (peek-at)
                     (progn (take (peek-at) t) (incf *pos*))
                     (return (setf incomplete t))))
                ((char= c #\|)
                 (incf *pos*)
                 (loop
                   (let ((d (peek-at)))
                     (cond ((null d) (return (setf incomplete t)))
                           ((char= d #\|) (incf *pos*) (return))
                           ((char= d #\\)
                            (incf *pos*)
                            (when (peek-at) (take (peek-at) t) (incf *pos*)))
                           (t (take d t) (incf *pos*)))))
                 (when incomplete (return)))
                (t (take c nil) (incf *pos*))))))
    (values chars escaped (nreverse colons) incomplete)))

(defun token-case (chars escaped from to)
  "CHARS[FROM, TO) in the standard readtable case: unescaped letters upcased."
  (let ((s (make-string (- to from))))
    (loop for i from from below to
          for c = (char chars i)
          do (setf (char s (- i from)) (if (aref escaped i) c (char-upcase c))))
    s))

(defun read-token-node (start &optional package-override)
  (multiple-value-bind (chars escaped colons incomplete) (scan-token)
    (let ((n (length chars))
          (first-colon (first colons)))
      (multiple-value-bind (package name internal-p)
          (cond (package-override
                 (values package-override (token-case chars escaped 0 n) nil))
                ((null first-colon)
                 (values nil (token-case chars escaped 0 n) nil))
                ((zerop first-colon)
                 ;; :name, or ::name
                 (let ((from (if (eql (second colons) 1) 2 1)))
                   (values :keyword (token-case chars escaped from n) nil)))
                (t
                 (let ((double (eql (second colons) (1+ first-colon))))
                   (values (token-case chars escaped 0 first-colon)
                           (token-case chars escaped
                                       (+ first-colon (if double 2 1)) n)
                           double))))
        (make-node :token start *pos* :name name :package package
                                      :internal-p internal-p
                                      :incomplete-p incomplete)))))

;;; ── forms ──────────────────────────────────────────────────────────

(defun read-delimited (start kind)
  "A list whose ( is at *POS*; the node starts at START (a vector's #)."
  (incf *pos*)
  (let ((children '()))
    (loop
      (skip-whitespace)
      (let ((c (peek-at)))
        (cond ((null c)
               (return (make-node kind start *pos*
                                  :children (nreverse children)
                                  :incomplete-p t)))
              ((char= c #\))
               (incf *pos*)
               (return (make-node kind start *pos*
                                  :children (nreverse children))))
              ((and *resync* (char= c #\() (column-zero-p))
               (return (make-node kind start
                                  (if children (node-end (first children)) (1+ start))
                                  :children (nreverse children)
                                  :incomplete-p t)))
              (t (push (read-node) children)))))))

(defun read-operand ()
  "The comments and the one form that follow a prefix. Returns (values
children found-p): CHILDREN ends with the form when FOUND-P."
  (let ((children '()))
    (loop
      (skip-whitespace)
      (let ((c (peek-at)))
        (cond ((or (null c) (char= c #\))
                   (and *resync* (char= c #\() (column-zero-p)))
               (return (values (nreverse children) nil)))
              (t
               (let ((n (read-node)))
                 (push n children)
                 (unless (member (node-kind n) '(:comment :block-comment))
                   (return (values (nreverse children) t))))))))))

(defun read-prefix (start width kind &rest initargs)
  (incf *pos* width)
  (multiple-value-bind (children found) (read-operand)
    (apply #'make-node kind start
           (if children (node-end (car (last children))) *pos*)
           :children children :incomplete-p (not found) initargs)))

(defun read-character-node (start)
  "#\\x: one character, then any constituents that follow it (#\\Space)."
  (incf *pos* 2)
  (if (null (peek-at))
      (make-node :char start *pos* :incomplete-p t)
      (let ((from *pos*))
        (incf *pos*)
        (loop while (and (peek-at) (not (terminating-p (peek-at))))
              do (incf *pos*))
        (make-node :char start *pos* :name (subseq *text* from *pos*)))))

(defun read-feature (start c)
  "#+ or #- (C) at START: the feature expression, then the form it governs."
  (incf *pos*)
  (multiple-value-bind (test found-test) (read-operand)
    (multiple-value-bind (form found-form)
        (if found-test (read-operand) (values nil nil))
      (let ((children (append test form)))
        (make-node :feature start
                   (if children (node-end (car (last children))) *pos*)
                   :name (string c) :children children
                   :incomplete-p (not (and found-test found-form)))))))

(defun read-named-dispatch (start arg c)
  "#C at START with numeric argument ARG (a string or NIL): a label
(#1= #1#), an object prefix (#P #S #C #nA), a radix or bit-vector leaf
(#x #b #o #r #*), or any other sub-character as a leaf."
  (flet ((leaf (&rest initargs)
           (loop while (and (peek-at) (not (terminating-p (peek-at))))
                 do (incf *pos*))
           (apply #'make-node :dispatch start *pos* initargs))
         (named () (format nil "~@[~A~]~A" arg (char-upcase c))))
    (incf *pos*)
    (cond
      ((and arg (char= c #\=)) (read-prefix start 0 :label :name arg))
      ((and arg (char= c #\#)) (make-node :label-ref start *pos* :name arg))
      ((member c '(#\P #\p #\S #\s #\C #\c #\A #\a))
       (read-prefix start 0 :dispatch :name (named)))
      ((member c '(#\X #\x #\B #\b #\O #\o #\R #\r #\*))
       (leaf :name (named)))
      (t (leaf :name (string (char-upcase c)))))))

(defun read-dispatch (start)
  "A # form at START. The characters that introduce a nested form or a
comment are here; feature expressions and the named sub-characters
(#P #2A #x #1= …) are READ-FEATURE's and READ-NAMED-DISPATCH's."
  (incf *pos*)                                          ; the #
  (let ((arg-start *pos*))
    (loop while (and (peek-at) (digit-char-p (peek-at))) do (incf *pos*))
    (let ((arg (when (> *pos* arg-start) (subseq *text* arg-start *pos*)))
          (c (peek-at)))
      (cond
        ((null c) (make-node :error start *pos* :text "# at end of text"
                                                :incomplete-p t))
        ((char= c #\\) (setf *pos* (1- arg-start)) (read-character-node start))
        ((char= c #\') (read-prefix start 1 :function))
        ((char= c #\() (read-delimited start :vector))
        ((char= c #\|) (setf *pos* (1- arg-start)) (read-block-comment start))
        ((char= c #\:) (incf *pos*) (read-token-node start :uninterned))
        ((char= c #\.) (incf *pos*) (read-prefix start 0 :read-eval))
        ((member c '(#\+ #\-)) (read-feature start c))
        ((terminating-p c)
         (make-node :error start *pos* :text "# followed by a terminator"))
        (t (read-named-dispatch start arg c))))))

(defun read-node ()
  "The node at *POS*, which is neither whitespace nor the end of the text."
  (let ((start *pos*))
    (case (peek-at)
      (#\( (read-delimited start :list))
      (#\) (incf *pos*)
       (make-node :error start *pos* :text "unmatched close parenthesis"))
      (#\" (read-string-node start))
      (#\; (read-line-comment start))
      (#\' (read-prefix start 1 :quote))
      (#\` (read-prefix start 1 :backquote))
      (#\, (if (member (peek-at 1) '(#\@ #\.))
               (read-prefix start 2 :unquote-splicing)
               (read-prefix start 1 :unquote)))
      (#\# (read-dispatch start))
      (t (read-token-node start)))))

(defun parse-top-level (resync)
  (let ((*resync* resync)
        (*pos* 0)
        (forms '()))
    (loop
      (skip-whitespace)
      (when (>= *pos* *len*) (return (nreverse forms)))
      (push (read-node) forms))))

(defun line-starts (text)
  (let ((starts (list 0)))
    (loop for i from 0 below (length text)
          when (char= (char text i) #\Newline) do (push (1+ i) starts))
    (coerce (nreverse starts) 'vector)))

(defun parse-source (text)
  "TEXT as a SOURCE whose FORMS are its top-level nodes, comments included."
  (let* ((*text* (coerce text 'simple-string))
         (*len* (length *text*))
         (forms (parse-top-level nil))
         (recovered (some (lambda (n) (and (member (node-kind n) '(:list :vector))
                                           (node-incomplete-p n)))
                          forms)))
    (when recovered (setf forms (parse-top-level t)))
    (%make-source *text* forms (line-starts *text*) (and recovered t))))

(defun parse-file (pathname)
  (parse-source (with-open-file (s pathname :external-format :utf-8)
                  (let* ((buffer (make-string (file-length s)))
                         (n (read-sequence buffer s)))
                    (subseq buffer 0 n)))))

(defun skip-ignorable (text position)
  "The position in TEXT at or after POSITION past whitespace and comments
(; to end of line, nested #| |#): where the next form begins, or the end."
  (let ((*text* (coerce text 'simple-string)) (*len* (length text)) (*pos* position))
    (loop
      (skip-whitespace)
      (let ((c (peek-at)))
        (cond ((null c) (return *pos*))
              ((char= c #\;) (read-line-comment *pos*))
              ((and (char= c #\#) (eql (peek-at 1) #\|)) (read-block-comment *pos*))
              (t (return *pos*)))))))

(defun read-node-at (text position)
  "(values NODE END): the one form in TEXT that begins at or after POSITION,
past whitespace and comments, with its span; NIL and the length of TEXT
at the end. For a reader that walks a text form by form (rev-uri), where
PARSE-SOURCE reads it whole. A stray ) is an :ERROR node."
  (let* ((*text* (coerce text 'simple-string)) (*len* (length text))
         (*pos* (skip-ignorable text position)))
    (if (>= *pos* *len*)
        (values nil *len*)
        (let ((node (read-node)))
          (values node (node-end node))))))

;;; ── access ─────────────────────────────────────────────────────────

(defun node-source-text (source node)
  (subseq (source-text source) (node-start node) (node-end node)))

(defun position-line (source position)
  "The 1-based line holding character POSITION."
  (let ((starts (source-line-starts source)))
    (let ((lo 0) (hi (1- (length starts))))
      (loop while (< lo hi)
            do (let ((mid (ceiling (+ lo hi) 2)))
                 (if (<= (aref starts mid) position) (setf lo mid) (setf hi (1- mid)))))
      (1+ lo))))

(defun node-line (source node) (position-line source (node-start node)))

(defun node-end-line (source node)
  (position-line source (max (node-start node) (1- (node-end node)))))

(defun map-nodes (function nodes)
  "Call FUNCTION on each of NODES (a SOURCE means its forms) and on every
descendant, parents first."
  (labels ((walk (n) (funcall function n) (mapc #'walk (node-children n))))
    (mapc #'walk (if (source-p nodes) (source-forms nodes) nodes))
    nil))

(defun check-spans (source)
  "Every character accounted for: siblings in order inside their parent,
nothing between them but whitespace. Returns a list of violations, each
(description position); NIL when the spans cover the text."
  (let ((text (source-text source))
        (violations '()))
    (labels ((gap (from to where)
               (cond ((> from to)
                      (push (list (format nil "~A overlaps" where) to) violations))
                     ((find-if-not #'whitespace-p text :start from :end to)
                      (push (list (format nil "~A: non-whitespace between siblings" where)
                                  (position-if-not #'whitespace-p text :start from :end to))
                            violations))))
             (siblings (nodes from to where)
               (loop for (a b) on nodes
                     do (when (or (< (node-start a) from) (> (node-end a) to))
                          (push (list (format nil "~A: child outside parent" where)
                                      (node-start a))
                                violations))
                        (when b (gap (node-end a) (node-start b) where))
                        (siblings (node-children a) (node-start a) (node-end a)
                                  (node-kind a)))))
      (let ((forms (source-forms source)))
        (when forms
          (gap 0 (node-start (first forms)) :top)
          (gap (node-end (car (last forms))) (length text) :top))
        (siblings forms 0 (length text) :top)))
    (nreverse violations)))

(defun check-reading (source)
  "Whether SOURCE reads to its end, for a caller that refuses what does not:
the pre-commit hook (tools/read-check.lisp) and the gate's coverage. Returns
a list of violations in text order, each (description position) as
CHECK-SPANS gives them; NIL when every form closes. A form that holds an
incomplete node is one violation, at the form's start, which also says where
a string or a comment in it was left open; an :ERROR node (a close
parenthesis too many, a # before a terminator) is complete and has its span,
so it is one of its own, at the node. A recovered SOURCE always holds an
incomplete node: the recovery pass marks the list it closes."
  (let ((violations (check-spans source)))
    (dolist (form (source-forms source))
      (let ((incomplete '()))
        (map-nodes (lambda (n)
                     (when (node-incomplete-p n) (push n incomplete))
                     (when (eq (node-kind n) :error)
                       (push (list (node-text n) (node-start n)) violations)))
                   (list form))
        (when incomplete
          (let ((open (find-if (lambda (n) (member (node-kind n) '(:string :block-comment)))
                               incomplete)))
            (push (list (format nil "the form that starts here never closes~@[ (~A)~]"
                                (and open
                                     (format nil "a ~:[block comment~;string~] opened at line ~D runs to the end"
                                             (eq (node-kind open) :string)
                                             (node-line source open))))
                        (node-start form))
                  violations)))))
    (sort violations #'< :key #'second)))
