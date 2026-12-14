;;;; builder.lisp — Build Code DOM trees from CL source files.
;;;;
;;;; Reads .lisp files LEXICALLY (source-parse) into lists of forms, then
;;;; recursively converts each form into a tree of code-node objects. The
;;;; resulting tree is navigable via XPath using the standard evaluator.
;;;;
;;;; WHY NOT THE READER (2026-10-05). Until then READ-CODE-FILE used the
;;;; live CL reader, so the projection was a function of the IMAGE as much
;;;; as of the text: a qualifier naming a package the image lacked was a
;;;; read error, and the error handler skipped ONE LINE and resumed reading
;;;; mid-form — 66 of 309 src files truncated in a cold image holding only
;;;; code-dom and relaxng, 20 in the MCP image, the same sources. It also
;;;; interned every token, evaluated #+/#- against the image's *FEATURES*,
;;;; and reported a symbol's HOME package, which is image state too.
;;;;
;;;; Now a file is parsed by source-parse (never interns, never consults a
;;;; package) and each top-level node is turned into a LEXICAL form: lists
;;;; are lists, a token is an UNINTERNED symbol of its name (its package as
;;;; written is kept in *LEX*), a number is a number. FORM-TO-DOM runs on
;;;; that unchanged, and still takes live forms from other callers
;;;; (tools/form-address.lisp hands it cl-mcp's CST values). The live form
;;;; a consumer of NODE-SOURCE-FORM needs (the serializer, refactorings,
;;;; docrecord) is read on demand from the node's own text (READ-ORIGIN).

(in-package #:cl-xml-vocabularies/code-dom)

;;; ===================================================================
;;; Reading source files — lexically
;;; ===================================================================

(define-condition code-dom-read-warning (simple-warning) ()
  (:documentation "A file's text did not read cleanly: unbalanced (recovered
   per top-level form by source-parse), or a token the image cannot resolve
   when a node's LIVE form is asked for. A consumer that must not trust a
   damaged read (code-dom-schema-tests, records-guard, docrecord) counts
   these."))

(defun read-warn (control &rest args)
  (warn 'code-dom-read-warning :format-control control :format-arguments args))

(defvar *lex* nil
  "While FILE-TO-DOM builds: an EQ table from each lexical object — a token's
   uninterned symbol, a list, a LEX-TEXT — to the source-parse node it came
   from. Strings, numbers and characters are their own live forms and are
   not entered.")

(defvar *lex-markers* nil
  "While FILE-TO-DOM builds: an EQ table from the marker symbol heading a
   lexical list to the construct it stands for — :BACKQUOTE :UNQUOTE
   :UNQUOTE-SPLICING :FEATURE :READ-EVAL :VECTOR — so a token that merely
   SPELLS one of those names is still a call.")

(defvar *lex-top* nil
  "The LEX-TOP of the top-level form being built.")

(defstruct (lex-file (:constructor make-lex-file (text)))
  "One file's text, the live forms already read from its nodes (by parse
   node), so a parent's live form and its children's share structure as one
   READ's would, and the symbols reads in the DEFAULT package made
   (CALL-IN-DEFAULT-PACKAGE), homeless between reads, so one name is one
   symbol in the file."
  text
  (live (make-hash-table :test 'eq))
  (default-symbols '()))

(defstruct (lex-top (:constructor make-lex-top (file package)))
  "A top-level form's FILE, and the PACKAGE (a name string, or NIL for the
   reading image's *PACKAGE*) the preceding IN-PACKAGE named."
  file package)

(defstruct (lex-text (:constructor make-lex-text (text)))
  "A construct the builder keeps as its text: #P, #S, #A, #C, #n#, a
   character name the image does not know — anything whose value only a
   reader with the image's state could make."
  text)

(defstruct (lex-tail (:constructor make-lex-tail (form)))
  "A dotted tail the builder keeps WHOLE: (k . ,x), (k . ,@x), (k . #(…)),
   (k . `x). Their lexical forms are lists — (UNQUOTE-marker x) — so as a
   cdr they SPLICED, and (k . ,x) projected as a call K holding a symbol
   UNQUOTE (2026-10-06). The reader makes , ,@ and #( ATOMS (SBCL's comma
   is a struct), so the pair is dotted; a backquote's quasiquote list is
   the reader's own, and the text shows a backquote. FORM is the marker
   list; FORM-TO-DOM makes it the list's last element, as any dotted tail
   is. A tail the reader makes a LIST — (a . (b c)), (a . 'b) — still
   splices, as the reader does."
  form)

(defun ignorable-p (pn)
  (member (sp:node-kind pn) '(:comment :block-comment)))

(defun significant-children (pn)
  (remove-if #'ignorable-p (sp:node-children pn)))

(defun pnode-text (pn &optional (file (lex-top-file *lex-top*)))
  (subseq (lex-file-text file) (sp:node-start pn) (sp:node-end pn)))

(defun register (object pn)
  (when *lex* (setf (gethash object *lex*) pn))
  object)

(defun marker (kind name)
  (let ((m (make-symbol name)))
    (setf (gethash m *lex-markers*) kind)
    m))

(defun lex-marker-kind (x)
  (and *lex-markers* (symbolp x) (gethash x *lex-markers*)))

(defun lex-construct-p (x)
  "X is a lexical construct's form — ,x ,@x `x #(…) #.x #+f x — whose car
   is a MARKER, not an operator. Where a builder expects a binding, a
   clause or a slot and finds one (`(let (#+sbcl (a 1)) …)',
   `(case k ,@clauses)'), it is that construct's element, never a binding
   named after the marker (2026-10-06)."
  (and (consp x) (lex-marker-kind (car x)) t))

(defun lex-node (x)
  "The source-parse node lexical object X came from, or NIL."
  (and *lex* x (or (symbolp x) (consp x) (lex-text-p x)) (gethash x *lex*)))

(defun numeric-token-p (s)
  "True when token text S is a number in the standard syntax with
   *READ-BASE* 10 — integer, ratio or float — so READ-FROM-STRING on it
   makes a number and interns nothing."
  (let ((i 0) (n (length s)))
    (labels ((digits ()
               (let ((from i))
                 (loop while (and (< i n) (digit-char-p (char s i))) do (incf i))
                 (- i from)))
             (at (c) (and (< i n) (char= (char s i) c)))
             (exponent ()
               (when (and (< i n) (find (char-downcase (char s i)) "esfdl"))
                 (incf i)
                 (when (and (< i n) (find (char s i) "+-")) (incf i))
                 (and (plusp (digits)) (= i n)))))
      (when (and (< i n) (find (char s i) "+-")) (incf i))
      (let ((int (digits)))
        (cond ((= i n) (plusp int))
              ((at #\/) (incf i) (and (plusp int) (plusp (digits)) (= i n)))
              ((at #\.)
               (incf i)
               (let ((frac (digits)))
                 (and (or (plusp int) (plusp frac))
                      (or (= i n) (exponent)))))
              (t (and (plusp int) (exponent))))))))

(defun safe-read (text)
  "READ-FROM-STRING for text that cannot intern or evaluate (a number, a
   character, a radix or bit-vector literal); NIL and a second value of
   NIL when it does not read."
  (handler-case (let ((*read-eval* nil) (*read-base* 10))
                  (values (read-from-string text) t))
    (error () (values nil nil))))

(defun number-text-value (pn text)
  "The number parse node PN, whose text is TEXT, reads as, or NIL. It is
   read only when it can be nothing else — a token NUMERIC-TOKEN-P admits,
   or a radix leaf LEX-DISPATCH would read — so reading it interns nothing
   (internal record of 2026-11-19, decision of 2026-11-18: the projection read every candidate token,
   symbols too, into the caller's *PACKAGE*; 45 names of
   src/dom/scaffold.lisp into COMMON-LISP-USER)."
  (let ((name (or (sp:node-name pn) "")))
    (when (case (sp:node-kind pn)
            (:token (and (null (sp:node-package pn)) (numeric-token-p text)))
            (:dispatch (and (plusp (length name)) (find (char name (1- (length name))) "XBOR")
                            (null (sp:node-children pn))))
            (t nil))
      (let ((v (safe-read text)))
        (and (numberp v) v)))))

(defun lex-token (pn)
  (let ((name (sp:node-name pn))
        (package (sp:node-package pn))
        (text (pnode-text pn)))
    (cond ((and (string= name "NIL")
                (member package '(nil "CL" "COMMON-LISP") :test #'equal))
           nil)
          ((and (null package) (not (find-if (lambda (c) (find c "|\\")) text))
                (numeric-token-p text))
           (values (safe-read text)))
          (t (register (make-symbol name) pn)))))

(defun lex-dotted-token-p (pn)
  (and (eq (sp:node-kind pn) :token) (null (sp:node-package pn))
       (string= (sp:node-name pn) ".")
       (string= (pnode-text pn) ".")))

(defun lex-elements (pns)
  "PNS (significant parse nodes) as a list's elements, honouring a
   consing dot: (a . b) is a dotted list, as the reader makes it."
  (let ((items '()) (tail nil))
    (loop for (pn . more) on pns
          do (if (and (lex-dotted-token-p pn) more items)
                 (progn (setf tail (let ((x (lex (first more))))
                                     ;; a lexical construct stays whole (LEX-TAIL)
                                     (if (and (consp x) (lex-marker-kind (car x)))
                                         (make-lex-tail x)
                                         x)))
                        (return))
                 (push (lex pn) items)))
    (let ((out (nreverse items)))
      (if tail (nconc out tail) out))))

(defun lex-char (pn)
  "#\\x as the character, or as its text when the image knows no such name."
  (multiple-value-bind (c ok) (safe-read (pnode-text pn))
    (if (and ok (characterp c)) c (register (make-lex-text (pnode-text pn)) pn))))

(defun lex-dispatch (pn)
  "A # dispatch: a radix or bit-vector leaf (#x1F #b101 #*101) as its value —
   reading those interns nothing; anything else (#P #S #A #C) as its text."
  (let ((name (or (sp:node-name pn) "")))
    (multiple-value-bind (v ok)
        (if (and (plusp (length name)) (find (char name (1- (length name))) "XBOR*")
                 (null (sp:node-children pn)))
            (safe-read (pnode-text pn))
            (values nil nil))
      (if ok v (register (make-lex-text (pnode-text pn)) pn)))))

(defun lex (pn)
  "Parse node PN as a lexical form (see the file header)."
  (let ((kind (sp:node-kind pn))
        (operands (lambda () (mapcar #'lex (significant-children pn)))))
    (case kind
      (:list (let ((items (lex-elements (significant-children pn))))
               (if items (register items pn) nil)))
      (:token (lex-token pn))
      (:string (copy-seq (or (sp:node-text pn) "")))
      (:char (lex-char pn))
      (:quote (register (cons (make-symbol "QUOTE") (funcall operands)) pn))
      (:function (register (cons (make-symbol "FUNCTION") (funcall operands)) pn))
      ((:backquote :unquote :unquote-splicing :read-eval :vector)
       (register (cons (marker kind (symbol-name kind)) (funcall operands)) pn))
      (:feature
       ;; children: the feature expression, then the form it governs —
       ;; the expression is an attribute (FORM-TO-DOM), the form a child
       (register (cons (marker :feature "FEATURE")
                       (mapcar #'lex (rest (significant-children pn))))
                 pn))
      (:label (let ((form (first (significant-children pn))))
                (if form (lex form) (register (make-lex-text (pnode-text pn)) pn))))
      (:dispatch (lex-dispatch pn))
      (t (register (make-lex-text (pnode-text pn)) pn)))))

(defun in-package-name (pn)
  "The package name a top-level (in-package X) node switches to, or NIL."
  (when (eq (sp:node-kind pn) :list)
    (let ((nc (significant-children pn)))
      (when (and (= (length nc) 2)
                 (eq (sp:node-kind (first nc)) :token)
                 (member (sp:node-package (first nc)) '(nil "CL" "COMMON-LISP") :test #'equal)
                 (string= (sp:node-name (first nc)) "IN-PACKAGE"))
        (let ((a (second nc)))
          (case (sp:node-kind a)
            (:token (sp:node-name a))
            (:string (sp:node-text a))))))))

;;; ---- the live form, on demand
(defun default-package-uses ()
  "The packages the DEFAULT reading package uses: COMMON-LISP-USER's. A
   form no IN-PACKAGE of an existing package precedes — before a file's
   first IN-PACKAGE, in a file with none, or after one naming a package
   the image lacks — is read as the compiler reads such a form under ASDF,
   in COMMON-LISP-USER's syntax, but never INTO COMMON-LISP-USER nor the
   caller's package (internal record of 2026-11-19, decision of 2026-11-18): see CALL-IN-DEFAULT-PACKAGE.
   Refusing such a form was measured and rejected: 398 of 716 files of
   src/, tools/ and test/ have one in an ordinary image."
  (package-use-list (find-package "COMMON-LISP-USER")))

(defun call-in-default-package (file thunk)
  "Call THUNK with *PACKAGE* a SCRATCH package that uses
   (DEFAULT-PACKAGE-USES), made for this read and deleted after it, so
   a name the read interns is left homeless, as an uninterned symbol, and
   nothing is interned into a live package (internal record of 2026-11-19, decision of 2026-11-18; until
   then such a form was read in the caller's *PACKAGE*, which kept every
   new name). FILE (a LEX-FILE) keeps those symbols, and the next read of
   its forms imports them first, so one name is one symbol in the file as
   one READ of it would make."
  (let ((scratch (loop for name = (symbol-name (gensym "CODE-DOM-DEFAULT-"))
                       unless (find-package name)
                         return (make-package name :use (default-package-uses)))))
    (unwind-protect
         (progn
           (dolist (s (lex-file-default-symbols file))
             (unless (find-symbol (symbol-name s) scratch)
               (import s scratch)))
           (let ((*package* scratch))
             (funcall thunk)))
      (do-symbols (s scratch)
        (when (eq (symbol-package s) scratch)
          (pushnew s (lex-file-default-symbols file))))
      (delete-package scratch))))

(defun read-origin (origin)
  "The live form for ORIGIN, (PARSE-NODE . LEX-TOP): read with the image's
   reader in the top-level form's package, the one its preceding IN-PACKAGE
   names, as the compiler reads it; with none, or one the image lacks, in
   the DEFAULT package (CALL-IN-DEFAULT-PACKAGE) — never the caller's
   *PACKAGE*, which until internal record of 2026-11-19 (decision of 2026-11-18) kept every name such a
   form held. A token the image cannot resolve warns
   (CODE-DOM-READ-WARNING) and stands as an uninterned symbol: one token
   is lost, not the rest of the file."
  (when origin
    (destructuring-bind (pn . top) origin
      (let ((package (and (lex-top-package top) (find-package (lex-top-package top))))
            (file (lex-top-file top)))
        (if package
            (let ((*package* package))
              (live pn file))
            (call-in-default-package file (lambda () (live pn file))))))))

(defun live (pn file)
  (multiple-value-bind (v found) (gethash pn (lex-file-live file))
    (if found
        v
        (setf (gethash pn (lex-file-live file)) (live-1 pn file)))))

(defun live-1 (pn file)
  (flet ((operand () (let ((o (first (significant-children pn)))) (and o (live o file)))))
    (case (sp:node-kind pn)
      (:list
       (let ((items '()) (tail nil))
         (loop for (c . more) on (significant-children pn)
               do (if (and items more (eq (sp:node-kind c) :token) (null (sp:node-package c))
                           (string= (pnode-text c file) "."))
                      (progn (setf tail (live (first more) file)) (return))
                      (push (live c file) items)))
         (let ((out (nreverse items))) (if tail (nconc out tail) out))))
      (:string (sp:node-text pn))
      (:quote (list 'quote (operand)))
      (:function (list 'function (operand)))
      (:label (operand))
      (t (read-text pn file)))))

(defun read-text (pn file)
  (let ((text (pnode-text pn file))
        (kind (sp:node-kind pn)))
    (handler-case
        (let ((v (host:with-backquote-depth ((if (member kind '(:unquote :unquote-splicing))
                                                 1
                                                 host:*backquote-depth*))
                   (read-from-string text nil '%absent))))
          (if (eq v '%absent) nil v))
      (error (e)
        (read-warn "Read error at ~S: ~A" text e)
        (if (eq kind :token) (make-symbol (sp:node-name pn)) nil)))))

(defun read-code-file (path)
  "The LIVE top-level forms of the .lisp file PATH, in order: each read
   on its own from its own text in the package the file is in at that
   form, so a token the image cannot resolve costs that token (with a
   CODE-DOM-READ-WARNING), never the rest of the file. Comments and
   whitespace are not forms."
  (mapcar #'node-source-form (node-children (file-to-dom path))))

;;; ===================================================================
;;; Recognizing top-level definition forms
;;; ===================================================================

(defparameter *defining-forms*
  '(defun defmacro defgeneric defmethod defclass defstruct
    defpackage defparameter defvar defconstant deftype
    defcondition define-condition define-compiler-macro
    define-method-combination define-modify-macro
    define-setf-expander define-symbol-macro
    define-record)
  "Symbols that introduce named top-level definitions: CL's, and this
   project's DEFINE-RECORD (src/records), written exactly as DEFSTRUCT and
   built like it (BUILD-FORM-CHILDREN). Until 2026-10-06 a record was a
   `call', its slots calls named after themselves, so a citation in a slot
   comment belonged to no slot.")

(defun defining-form-p (form)
  "True if FORM is a top-level definition like (defun name ...)."
  (and (consp form)
       (null (cdr (last form)))
       (symbolp (car form))
       (not (lex-marker-kind (car form)))
       (member (symbol-name (car form))
               (mapcar #'symbol-name *defining-forms*)
               :test #'string-equal)))

(defun operator-tag (op)
  "The element name for special operator OP: its name in lower case, except
   that `let*' and `do*' are not XML names (`*' is no NCName character) —
   a serialised code DOM holding them was ill-formed and no schema could
   name them (2026-10-05) — so they are `let-star' and `do-star'. The
   operator attribute keeps the Lisp name."
  (let ((s (string-downcase (symbol-name op))))
    (cond ((string= s "let*") "let-star")
          ((string= s "do*") "do-star")
          (t s))))

(defun form-tag (form)
  "Return the element tag name for a CL form.
   Definition forms get their own tag; other compound forms get contextual tags."
  (cond
    ((not (consp form)) (atom-tag form))
    ;; Lexical constructs the reader would have expanded or evaluated
    ((lex-marker-kind (car form))
     (string-downcase (symbol-name (lex-marker-kind (car form)))))
    ((not (symbolp (car form))) "list")
    ;; A dotted list — (if . none) in quoted data — is data, not a form
    ((cdr (last form)) "list")
    ;; A keyword names no operator: SYM-EQ compares by name alone, so
    ;; quoted data headed :let or :defun read as a LET or DEFUN form and
    ;; its atoms lost their origins (print.lisp, 2026-10-09)
    ((lex-keyword-p (car form)) "call")
    ((defining-form-p form)
     (string-downcase (symbol-name (car form))))
    ;; Special forms with structural significance
    ((member (car form) '(let let* flet labels block tagbody progn
                          cond case ecase typecase etypecase
                          if when unless and or
                          loop do do* dolist dotimes
                          handler-case handler-bind restart-case
                          unwind-protect prog1 prog2 multiple-value-bind
                          destructuring-bind with-slots with-accessors
                          lambda)
             :test #'sym-eq)
     (operator-tag (car form)))
    ;; Quoted forms
    ((sym-eq (car form) 'quote) "quote")
    ((sym-eq (car form) 'function) "function-ref")
    ;; Generic function/macro call
    ((symbolp (car form)) "call")
    ;; Nested list (data, not a call)
    (t "list")))

(defun lex-keyword-p (sym)
  "SYM is a keyword: as written, for a lexical token; by its package otherwise."
  (let ((pn (lex-node sym)))
    (if pn (eq (sp:node-package pn) :keyword) (keywordp sym))))

(defun atom-tag (atom)
  "Return the element tag name for an atomic value."
  (cond ((and (symbolp atom) (lex-keyword-p atom)) "keyword")
        (t (typecase atom
             (symbol  "symbol")
             (integer "integer")
             (float   "float")
             (ratio   "ratio")
             (number  "number")
             (string  "string")
             (character "character")
             (t       "atom")))))

(defun written-package (sym)
  "The package SYM's token named AS WRITTEN (a string), or NIL — unqualified,
   a keyword, or uninterned."
  (let ((pn (lex-node sym)))
    (and pn (stringp (sp:node-package pn)) (sp:node-package pn))))

(defun definition-name (name)
  "The @name of a definer whose second element is NAME: a symbol's name; a
   (setf f) function name whole, as `(SETF F)' — it was `SETF', the car,
   so every setf function in a file shared one name (2026-10-05); for
   defstruct's (name option...) the name."
  (cond ((symbolp name) (symbol-name name))
        ;; a name that is a lexical construct — `(defun ,name …)' in a
        ;; macro — is named as written; its car is the marker, so it was
        ;; named "UNQUOTE" (2026-10-06)
        ((and (consp name) (lex-marker-kind (car name))) (key-text name))
        ((and (consp name) (sym-eq (car name) 'setf)
              (consp (cdr name)) (symbolp (cadr name)) (null (cddr name)))
         (format nil "(SETF ~A)" (symbol-name (cadr name))))
        ((and (consp name) (symbolp (car name))) (symbol-name (car name)))
        (t (princ-to-string name))))

(defun elements (x)
  "The elements of list X as a proper list, a dotted tail as the last
   element; NIL for an atom."
  (when (consp x)
    (loop for tail = x then (cdr tail)
          while (consp tail) collect (car tail) into out
          finally (return (if tail (nconc out (list tail)) out)))))

(defun items (x)
  "What a builder walks where a LIST stands — a lambda list, superclasses,
   slots, bindings: X's elements (ELEMENTS), or X itself when X is a
   lexical construct written in that place, `(defun ,name ,params …)'.
   Its ELEMENTS begin with the construct's marker, so ,params was a
   parameter named UNQUOTE (2026-10-06)."
  (if (lex-construct-p x) (list x) (elements x)))

(defun key-text (x)
  "X as text for an attribute: a lexical symbol as written (:K, PKG:S,
   PKG::S, #:U or a bare name), a list as its elements' texts joined by
   spaces, anything else as PRIN1 makes it."
  (cond ;; a lexical construct (,x ,@x `x #(…) #.x #+f x) as WRITTEN: its
        ;; elements began with the marker, so a binding `(,var …)' was
        ;; named "#:UNQUOTE VAR" (2026-10-06)
        ((and (consp x) (lex-marker-kind (car x)) (lex-node x))
         (pnode-text (lex-node x)))
        ((consp x) (format nil "~{~A~^ ~}" (mapcar #'key-text (elements x))))
        ((and (symbolp x) (lex-node x))
         (let* ((pn (lex-node x)) (p (sp:node-package pn)) (name (symbol-name x)))
           (cond ((eq p :keyword) (format nil ":~A" name))
                 ((eq p :uninterned) (format nil "#:~A" name))
                 ((stringp p) (format nil "~A~:[:~;::~]~A" p (sp:node-internal-p pn) name))
                 (t name))))
        ((lex-text-p x) (lex-text-text x))
        ((lex-tail-p x) (key-text (lex-tail-form x)))
        (t (prin1-to-string x))))

(defun lex-name (x)
  "A name string for X where a symbol is expected but anything may stand."
  (if (symbolp x) (symbol-name x) (key-text x)))

;;; ===================================================================
;;; form-to-dom — recursive DOM builder
;;; ===================================================================

(defmethod initialize-instance :after ((n code-node) &key (source nil source-p) &allow-other-keys)
  "A node built from a lexical form keeps where that form came from, and
   reads its live form only when asked (NODE-SOURCE-FORM)."
  (when (and source-p source *lex*)
    (let ((pn (lex-node source)))
      (when pn
        (setf (node-origin n) (cons pn *lex-top*)
              (slot-value n 'source) '+unread+)))))

(defgeneric form-to-dom (form parent)
  (:documentation "Convert CL form to a code DOM subtree, attaching to PARENT."))

(defmethod form-to-dom ((form cons) parent)
  "Convert a compound form (list) to a code-form node. A builder error is
   an ERROR: until 2026-10-05 any error here fell back, silently, to a bare
   `list' node, and 55 of 159 defstructs in src/ projected that way."
  (let* ((tag (form-tag form))
         (node (make-instance 'code-form :tag tag :source form)))
    ;; Add name attribute for named definitions
    (when (defining-form-p form)
      (let ((name (second form)))
        (when name
          (set-attribute node "name" (definition-name name)))))
    ;; Add name attribute for function/macro calls, and the head's package as written
    (when (and (string= tag "call") (symbolp (car form)))
      (set-attribute node "name" (symbol-name (car form)))
      (let ((p (written-package (car form))))
        (when p (set-attribute node "package" p))))
    ;; A feature expression's test and sense
    (when (eq (lex-marker-kind (car form)) :feature)
      (let* ((pn (lex-node form))
             (test (first (significant-children pn))))
        (set-attribute node "polarity" (sp:node-name pn))
        (when test (set-attribute node "expression" (pnode-text test)))))
    ;; Add operator as name for special forms
    (when (and (not (defining-form-p form))
               (not (string= tag "call"))
               (not (string= tag "list"))
               (not (lex-marker-kind (car form)))
               (symbolp (car form)))
      (set-attribute node "operator" (string-downcase (symbol-name (car form)))))
    ;; Build children based on form type
    (build-form-children node form)
    (add-child parent node)
    node))

(defmethod form-to-dom ((form symbol) parent)
  "Convert a symbol to a code-atom node. @package is the package AS WRITTEN
   for a lexical token (absent when unqualified); for a live symbol, its
   home package unless that is CL or KEYWORD."
  (let* ((keyword (lex-keyword-p form))
         (node (make-instance 'code-atom
                 :tag (if keyword "keyword" "symbol")
                 :source form)))
    (set-attribute node "name" (symbol-name form))
    (let ((package (if (lex-node form)
                       (written-package form)
                       (and (symbol-package form)
                            (not keyword)
                            (not (eq (symbol-package form) (find-package :cl)))
                            (package-name (symbol-package form))))))
      (when package (set-attribute node "package" package)))
    (add-child parent node)
    node))

(defmethod form-to-dom ((form number) parent)
  "Convert a number to a code-atom node."
  (let ((node (make-instance 'code-atom
                :tag (atom-tag form)
                :source form)))
    (set-attribute node "value" (princ-to-string form))
    (add-child parent node)
    node))

(defmethod form-to-dom ((form string) parent)
  "Convert a string literal to a code-atom node."
  (let ((node (make-instance 'code-atom :tag "string" :source form)))
    (set-attribute node "value" form)
    (add-child parent node)
    node))

(defmethod form-to-dom ((form character) parent)
  "Convert a character to a code-atom node."
  (let ((node (make-instance 'code-atom :tag "character" :source form)))
    (set-attribute node "value" (string form))
    (add-child parent node)
    node))

(defmethod form-to-dom ((form lex-text) parent)
  "A construct kept as its text (LEX-TEXT): an atom whose value is the text."
  (let ((node (make-instance 'code-atom :tag "atom" :source form)))
    (set-attribute node "value" (lex-text-text form))
    (add-child parent node)
    node))

(defmethod form-to-dom ((form t) parent)
  "Fallback: wrap any other atom."
  (let ((node (make-instance 'code-atom :tag "atom" :source form)))
    (set-attribute node "value" (princ-to-string form))
    (add-child parent node)
    node))

;;; ===================================================================
;;; Building children for compound forms
;;; ===================================================================

(defmethod form-to-dom ((form lex-tail) parent)
  "A construct kept whole as a dotted tail (LEX-TAIL): its own element."
  (form-to-dom (lex-tail-form form) parent))

(defun sym-eq (a b)
  "Compare symbols by name, tolerating non-symbols gracefully."
  (and (symbolp a) (symbolp b) (string-equal (symbol-name a) (symbol-name b))))

(defun declare-form-p (x)
  (and (consp x) (sym-eq (car x) 'declare) (not (lex-marker-kind (car x)))))

(defun build-form-children (node form)
  "Populate NODE's children based on the structure of FORM.
   Recognizes definition forms and builds structured children;
   falls back to flat child list for generic forms."
  (let ((op (car form)))
    ;; a keyword heads data, never the forms below: (:let "a" "b") is no LET
    (when (or (not (symbolp op)) (lex-marker-kind op) (lex-keyword-p op)
              (string= (node-tag node) "list"))
      (return-from build-form-children (build-generic-children node form)))
  (cond
    ;; defun/defmacro: name params &body
    ((member op '(defun defmacro) :test #'sym-eq)
     (build-defun-children node form))
    ;; defmethod: name qualifiers? specializer-list &body
    ((sym-eq op 'defmethod)
     (build-defmethod-children node form))
    ;; defgeneric: name lambda-list &body options
    ((sym-eq op 'defgeneric)
     (build-defgeneric-children node form))
    ;; defclass
    ((sym-eq op 'defclass)
     (build-defclass-children node form))
    ;; defstruct: name-and-options, docstring?, slots
    ((or (sym-eq op 'defstruct) (sym-eq op 'define-record))
     (build-defstruct-children node form))
    ;; defpackage
    ((sym-eq op 'defpackage)
     (build-defpackage-children node form))
    ;; defvar/defparameter/defconstant
    ((member op '(defvar defparameter defconstant) :test #'sym-eq)
     (build-defvar-children node form))
    ;; let/let*
    ((member op '(let let*) :test #'sym-eq)
     (build-let-children node form))
    ;; cond
    ((sym-eq op 'cond)
     (build-cond-children node form))
    ;; case/ecase/typecase/etypecase
    ((member op '(case ecase typecase etypecase) :test #'sym-eq)
     (build-case-children node form))
    ;; if
    ((sym-eq op 'if)
     (build-if-children node form))
    ;; lambda
    ((sym-eq op 'lambda)
     (build-lambda-children node form))
    ;; Generic: just convert all subforms
    (t (build-generic-children node form)))))

(defun add-docstring (node string)
  (let ((doc-node (make-instance 'code-atom :tag "docstring" :source string)))
    (set-attribute doc-node "value" string)
    (add-child node doc-node)))

(defun build-defun-children (node form)
  "Build children for (defun name (params) [docstring] [declare] body...)."
  (let ((rest (elements (cdddr form))))  ; skip defun, name, params
    ;; Params
    (let ((params-node (make-instance 'code-form :tag "params" :source (third form))))
      (dolist (p (items (third form)))
        (form-to-dom p params-node))
      (add-child node params-node))
    ;; Docstring
    (when (and rest (stringp (car rest)) (cdr rest))
      (add-docstring node (pop rest)))
    ;; Declare forms
    (loop while (and rest (declare-form-p (car rest)))
          do (form-to-dom (pop rest) node))
    ;; Body
    (let ((body-node (make-instance 'code-form :tag "body")))
      (dolist (form rest)
        (form-to-dom form body-node))
      (add-child node body-node))))

(defun build-defmethod-children (node form)
  "Build children for (defmethod name [qualifier] (specializer-params) body...)."
  (let ((rest (elements (cddr form)))  ; skip defmethod, name
        (qualifiers nil))
    ;; Collect qualifiers (keywords before the parameter list)
    (loop while (and rest (not (listp (car rest))))
          do (push (pop rest) qualifiers))
    (when qualifiers
      (set-attribute node "qualifiers"
                     (format nil "~{~A~^ ~}" (nreverse qualifiers))))
    ;; Params (with specializers)
    (when (and rest (listp (car rest)))
      (let ((params-node (make-instance 'code-form :tag "params" :source (car rest))))
        (dolist (p (items (car rest)))
          (form-to-dom p params-node))
        (add-child node params-node))
      (pop rest))
    ;; Body (same as defun: docstring, declare, body)
    (when (and rest (stringp (car rest)) (cdr rest))
      (add-docstring node (pop rest)))
    (loop while (and rest (declare-form-p (car rest)))
          do (form-to-dom (pop rest) node))
    (let ((body-node (make-instance 'code-form :tag "body")))
      (dolist (form rest)
        (form-to-dom form body-node))
      (add-child node body-node))))

(defun build-defgeneric-children (node form)
  "Build children for (defgeneric name (params) &rest options)."
  (when (and (cddr form) (listp (third form)))
    (let ((params-node (make-instance 'code-form :tag "params" :source (third form))))
      (dolist (p (items (third form)))
        (form-to-dom p params-node))
      (add-child node params-node)))
  ;; Options (method definitions, documentation, etc.)
  (dolist (opt (elements (cdddr form)))
    (form-to-dom opt node)))

(defun build-slot (slot slots-node)
  "One slot of a defclass or defstruct: a symbol, or (name option...) whose
   options are its children. Anything else (a #+ feature around a slot, say)
   is a form among the slots."
  (cond ((and (consp slot) (car slot) (symbolp (car slot)) (not (lex-marker-kind (car slot))))
         (let ((slot-node (note-pn (make-instance 'code-form :tag "slot") slot)))
           (set-attribute slot-node "name" (symbol-name (car slot)))
           (dolist (opt (elements (cdr slot)))
             (form-to-dom opt slot-node))
           (add-child slots-node slot-node)))
        ((and slot (symbolp slot))
         (let ((slot-node (make-instance 'code-atom :tag "slot" :source slot)))
           (set-attribute slot-node "name" (symbol-name slot))
           (add-child slots-node slot-node)))
        (t (form-to-dom slot slots-node))))

(defun build-defclass-children (node form)
  "Build children for (defclass name (supers) (slots) &rest options)."
  ;; Superclasses
  (when (and (cddr form) (listp (third form)))
    (set-attribute node "superclasses"
                   (format nil "~{~A~^ ~}" (mapcar #'lex-name (items (third form)))))
    (let ((supers-node (note-pn (make-instance 'code-form :tag "superclasses") (third form))))
      (dolist (s (items (third form)))
        (form-to-dom s supers-node))
      (add-child node supers-node)))
  ;; Slots
  (when (and (cdddr form) (listp (fourth form)))
    (let ((slots-node (note-pn (make-instance 'code-form :tag "slots") (fourth form))))
      (dolist (slot (items (fourth form)))
        (build-slot slot slots-node))
      (add-child node slots-node)))
  ;; Class options
  (dolist (opt (elements (cddddr form)))
    (form-to-dom opt node)))

(defun build-defstruct-children (node form)
  "Build children for (defstruct name-and-options [docstring] slot...): the
   name's options (when it is (name option...)), the docstring, the slots.
   Until 2026-10-05 defstruct went through BUILD-DEFCLASS-CHILDREN, which
   read the first SLOT (or the docstring) as a superclass list, errored,
   and fell back to a bare `list' — 55 of 159 defstructs in src/."
  (let ((name-and-options (second form))
        (rest (elements (cddr form))))
    (when (and (consp name-and-options) (not (lex-construct-p name-and-options)))
      (let ((options-node (note-pn (make-instance 'code-form :tag "options") name-and-options)))
        (dolist (o (elements (cdr name-and-options)))
          (form-to-dom o options-node))
        (add-child node options-node)))
    (when (and rest (stringp (car rest)))
      (add-docstring node (pop rest)))
    (let ((slots-node (make-instance 'code-form :tag "slots")))
      (dolist (slot rest)
        (build-slot slot slots-node))
      (add-child node slots-node))))

(defun build-defpackage-children (node form)
  "Build children for (defpackage name &rest options)."
  (dolist (opt (elements (cddr form)))
    (form-to-dom opt node)))

(defun build-defvar-children (node form)
  "Build children for (defvar name [value [docstring]])."
  (when (cddr form)
    (form-to-dom (third form) node))
  (when (and (cdddr form) (stringp (fourth form)))
    (add-docstring node (fourth form))))

(defun build-let-children (node form)
  "Build children for (let/let* ((var val)...) body...)."
  (let ((bindings-node (note-pn (make-instance 'code-form :tag "bindings") (second form))))
    (when (and (cdr form) (listp (second form)))
      (dolist (binding (items (second form)))
        (cond
          ;; `#+sbcl (a 1)' or `,@more' where a binding stands: the
          ;; construct's own element, not a binding named FEATURE
          ((lex-construct-p binding) (form-to-dom binding bindings-node))
          ((consp binding)
           (let ((b-node (note-pn (make-instance 'code-form :tag "binding") binding)))
             (set-attribute b-node "name" (lex-name (car binding)))
             (when (cdr binding)
               (form-to-dom (cadr binding) b-node))
             (add-child bindings-node b-node)))
          (t
           (let ((b-node (make-instance 'code-atom :tag "binding" :source binding)))
             (set-attribute b-node "name" (lex-name binding))
             (add-child bindings-node b-node))))))
    (add-child node bindings-node))
  ;; Body
  (let ((body-node (make-instance 'code-form :tag "body")))
    (dolist (form (elements (cddr form)))
      (form-to-dom form body-node))
    (add-child node body-node)))

(defun build-cond-children (node form)
  "Build children for (cond (test body...)...)."
  (dolist (clause (elements (cdr form)))
    ;; `,@clauses' or `#+f (…)' where a clause stands: its own element
    (when (lex-construct-p clause) (form-to-dom clause node))
    (when (and (consp clause) (not (lex-construct-p clause)))
      (let ((clause-node (note-pn (make-instance 'code-form :tag "clause") clause)))
        ;; Test
        (let ((test-node (make-instance 'code-form :tag "test")))
          (form-to-dom (car clause) test-node)
          (add-child clause-node test-node))
        ;; Body
        (let ((body-node (make-instance 'code-form :tag "body")))
          (dolist (form (elements (cdr clause)))
            (form-to-dom form body-node))
          (add-child clause-node body-node))
        (add-child node clause-node)))))

(defun otherwise-key-p (keys)
  (and keys (symbolp keys) (not (lex-keyword-p keys))
       (member (symbol-name keys) '("T" "OTHERWISE") :test #'string=)))

(defun build-case-children (node form)
  "Build children for (case keyform (key body...)...)."
  ;; Keyform
  (when (cdr form)
    (let ((key-node (make-instance 'code-form :tag "keyform")))
      (form-to-dom (second form) key-node)
      (add-child node key-node)))
  ;; Clauses
  (dolist (clause (elements (cddr form)))
    ;; `,@clauses' or `#+f (…)' where a clause stands: its own element
    (when (lex-construct-p clause) (form-to-dom clause node))
    (when (and (consp clause) (not (lex-construct-p clause)))
      (let ((clause-node (note-pn (make-instance 'code-form :tag "clause") clause)))
        ;; Key(s)
        (let ((keys (car clause)))
          (set-attribute clause-node "key"
                         (if (otherwise-key-p keys) "otherwise" (key-text keys))))
        ;; Body
        (let ((body-node (make-instance 'code-form :tag "body")))
          (dolist (form (elements (cdr clause)))
            (form-to-dom form body-node))
          (add-child clause-node body-node))
        (add-child node clause-node)))))

(defun build-if-children (node form)
  "Build children for (if test then [else] extra...). An argument past the
   third is no Common Lisp, but the text can hold one, and a query must see
   what it calls: each is an `extra' element of its own, after else, in
   order (internal record of 2026-11-27, decision of 2026-11-26; until then it had no node, and a call
   written there was invisible to the separation guards, internal record of 2026-11-26 F9)."
  (let ((test-node (make-instance 'code-form :tag "test")))
    (when (cdr form) (form-to-dom (second form) test-node))
    (add-child node test-node))
  (let ((then-node (make-instance 'code-form :tag "then")))
    (when (cddr form) (form-to-dom (third form) then-node))
    (add-child node then-node))
  (when (cdddr form)
    (let ((else-node (make-instance 'code-form :tag "else")))
      (form-to-dom (fourth form) else-node)
      (add-child node else-node)))
  (dolist (arg (elements (cddddr form)))
    (let ((extra-node (make-instance 'code-form :tag "extra")))
      (form-to-dom arg extra-node)
      (add-child node extra-node))))

(defun build-lambda-children (node form)
  "Build children for (lambda (params) body...)."
  (let ((params-node (make-instance 'code-form :tag "params")))
    (when (and (cdr form) (listp (second form)))
      (dolist (p (items (second form)))
        (form-to-dom p params-node)))
    (add-child node params-node))
  (let ((body-node (make-instance 'code-form :tag "body")))
    (dolist (form (elements (cddr form)))
      (form-to-dom form body-node))
    (add-child node body-node)))

(defun build-generic-children (node form)
  "Build children for any generic compound form.
   Skips (car form) for call/operator forms since the operator is already
   captured in the tag name or operator/name attribute."
  (let ((tag (node-tag node)))
    (dolist (child (elements (if (string= tag "list") form (cdr form))))
      (form-to-dom child node))))

;;; ===================================================================
;;; file-to-dom — build DOM from a single file
;;; ===================================================================

(defun source-to-dom (source pathname)
  "SOURCE (a lexical parse, SP:PARSE-SOURCE's) as a code-file DOM node with
   all top-level forms as children, under a document node. The tree is
   navigable via XPath, and is a function of the TEXT (see the file
   header). PATHNAME, when given, is the file's @name and @path. Warns
   (CODE-DOM-READ-WARNING) when the text is damaged — unbalanced
   parentheses, a stray ), a form the text ends inside."
  (let* ((file (make-lex-file (sp:source-text source)))
         (where (if pathname (namestring pathname) "<text>"))
         (*lex* (make-hash-table :test 'eq))
         (*lex-markers* (make-hash-table :test 'eq))
         (*node-pn* (make-hash-table :test 'eq))
         (package nil)
         ;; The file node hangs under a DOCUMENT node, as it does in
         ;; BUILD-SYSTEM-DOM. An absolute path is rooted at fn:root(.),
         ;; "and if the root is not a document node, a dynamic error is
         ;; raised [err:XPDY0050]" (XPath 3.1 §3.3.1) — so a `//call'
         ;; over a file whose tree had no document root became an error
         ;; the moment this engine started raising it (2026-09-20). The
         ;; FILE node is still what callers get.
         (doc (make-instance 'code-document))
         (file-node (make-instance 'code-file
                      :tag "file"
                      :path pathname)))
    (add-child doc file-node)
    (when pathname
      (set-attribute file-node "name" (file-namestring pathname))
      (set-attribute file-node "path" (namestring pathname)))
    (when (sp:source-recovered-p source)
      (read-warn "~A: unbalanced parentheses; read resumed at each ( in column 0" where))
    (dolist (pn (sp:source-forms source))
      (unless (ignorable-p pn)
        (when (or (sp:node-incomplete-p pn) (eq (sp:node-kind pn) :error))
          (read-warn "~A: damaged form at character ~D: ~A"
                     where (sp:node-start pn)
                     (or (sp:node-text pn) (sp:node-kind pn))))
        (let ((*lex-top* (make-lex-top file package)))
          (form-to-dom (lex pn) file-node))
        (let ((p (in-package-name pn)))
          (when p (setf package p)))))
    (when *lossless* (project-file file-node source))
    file-node))

(defun file-to-dom (path)
  "Read a .lisp file and return its code-file DOM node (SOURCE-TO-DOM)."
  (let ((pathname (pathname path)))
    (source-to-dom (sp:parse-file pathname) pathname)))

(defun text-to-dom (text)
  "TEXT — Lisp source not read from a file, such as one form before and
   after an edit — as a code-file DOM node (SOURCE-TO-DOM), with no @name
   or @path. The structure editors' checks compare two such trees
   (tools/lossless-edit.lisp, 2026-10-09)."
  (source-to-dom (sp:parse-source text) nil))

(defun file-document (path)
  "The DOCUMENT node FILE-TO-DOM hangs a file under, for consumers that
   start at the root: Schematron's generated XSLT matches `/', so handed
   the FILE element it matched nothing and its SVRL came back empty
   (measured 2026-10-05). RELAX NG and XSD take either."
  (nav:parent-node (file-to-dom path)))

;;; ===================================================================
;;; build-system-dom — walk ASDF system (phase 2)
;;; ===================================================================

(defun build-system-dom (system-name)
  "Build a complete Code DOM from an ASDF system's source files.
   Returns a code-document node whose one element, `system' (@name, @path),
   holds the directory/file hierarchy — the name and path were attributes
   of the document node itself until 2026-10-05, which XDM documents
   cannot carry."
  (let* ((system (asdf:find-system system-name))
         (root-dir (asdf:system-source-directory system))
         (doc (make-instance 'code-document))
         (system-node (make-instance 'code-directory :tag "system")))
    (set-attribute system-node "name" (string-downcase (asdf:component-name system)))
    (set-attribute system-node "path" (namestring root-dir))
    (add-child doc system-node)
    ;; Walk system components
    (labels ((walk-component (component parent)
               (typecase component
                 (asdf:module
                  (let ((dir-node (make-instance 'code-directory :tag "directory")))
                    (set-attribute dir-node "name" (asdf:component-name component))
                    (add-child parent dir-node)
                    (dolist (child (asdf:component-children component))
                      (walk-component child dir-node))))
                 (asdf:cl-source-file
                  (let ((path (asdf:component-pathname component)))
                    (when (probe-file path)
                      (let ((file-node (file-to-dom path)))
                        ;; Re-parent under system tree
                        (setf (node-parent file-node) nil)
                        (add-child parent file-node))))))))
      (dolist (child (asdf:component-children system))
        (walk-component child system-node)))
    doc))
