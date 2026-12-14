;;;; test/code-dom-builder-tests.lisp — the CL Code DOM builder's contract
;;;; cells, one group per defect recorded 2026-10-05 (narrative
;;;; code-dom-builder-defects-2026-10):
;;;;   (a) the projection is a function of the TEXT: no package lookup, no
;;;;       interning, no desync after a token the image cannot resolve;
;;;;   (b) every definer projects as itself — no silent `list' fallback;
;;;;   (c) every element name is an XML NCName;
;;;;   (d) a (setf f) function name is the whole name;
;;;;   (e) attribute nodes keep their identity across calls;
;;;;   (f) the document node has no name and no attributes;
;;;;   (g) a dotted tail the reader makes an atom (,x ,@x #(…), and `) is
;;;;       ONE element of its construct, never a marker spliced in as a
;;;;       symbol (2026-10-06: (k . ,x) projected as a call holding
;;;;       <symbol name="UNQUOTE">);
;;;;   (h) define-record is a definer, built like defstruct; a form's head
;;;;       token — `defun', a call's operator, a slot's name — is a <head>
;;;;       element of the XDM view, never of NODE-CHILDREN (2026-10-06);
;;;;   (i) a keyword heads no special form or definer: quoted data headed
;;;;       :let projected as a LET, and its strings lost their origins
;;;;       (2026-10-09, src/xquery/print.lisp);
;;;;   (j) code-query's CL-qualified name test `pkg::sym' resolves PKG as
;;;;       the queried file reads it and matches by package identity; an
;;;;       unknown PKG is an error; no other door reads it (internal record of 2026-11-18);
;;;;   (k) the code DOM reads a file under its own package, never the
;;;;       caller's, interning nothing there, and `pkg::sym' matches the
;;;;       symbol an unqualified token IS in its form's package (internal record of 2026-11-19);
;;;;   (l) every argument of an IF is projected, each past the third an
;;;;       `extra' element, so a call written there is seen (internal record of 2026-11-27);
;;;;   (m) IF->COND refuses an IF with such arguments, on each of its
;;;;       paths, where it dropped them (internal record of 2026-11-27).
;;;;
;;;;   (code-dom-builder-tests:run)  =>  (:pass N :fail M :failures (...))

(defpackage #:code-dom-builder-tests
  (:use #:cl)
  (:local-nicknames (#:cd #:cl-xml-vocabularies/code-dom)
                    (#:nav #:cl-xml-vocabularies/dom)
                    (#:sp #:cl-xml-vocabularies/source-parse))
  (:export #:run))

(in-package #:code-dom-builder-tests)

(defun here (rel) (asdf:system-relative-pathname :cl-xml-vocabularies rel))
(defun fixture (name) (here (format nil "test/code-dom-builder/~A.lisp" name)))

(defun project (path)
  "(values FILE-ELEMENT WARNING-COUNT)."
  (let ((n 0) file)
    (handler-bind ((warning (lambda (w) (incf n) (muffle-warning w))))
      (setf file (cd:file-to-dom path)))
    (values file n)))

(defun walk (node fn)
  (funcall fn node)
  (dolist (c (cd:node-children node)) (walk c fn)))

(defun nodes-if (node pred)
  (let ((out '())) (walk node (lambda (n) (when (funcall pred n) (push n out)))) (nreverse out)))

(defun attr (node name)
  (cdr (assoc name (cd:node-attributes-alist node) :test #'string=)))

(defun tagged (tag) (lambda (n) (string= (cd:node-tag n) tag)))

(defun named (tag name)
  (lambda (n) (and (string= (cd:node-tag n) tag) (equal (attr n "name") name))))

(defun src-files ()
  (directory (merge-pathnames (make-pathname :directory '(:relative "src" :wild-inferiors)
                                             :name :wild :type "lisp")
                              (here ""))))

(defun ncname-p (s)
  (and (plusp (length s))
       (let ((c (char s 0))) (or (alpha-char-p c) (char= c #\_)))
       (every (lambda (c) (or (alphanumericp c) (find c "-._"))) s)))

(defun lexical-top-level-definers (path head &key any-package)
  "Top-level (HEAD ...) forms in PATH, counted from the text by source-parse
   — written unqualified, or (ANY-PACKAGE) in any package:
   piece.lisp writes cl-xml-vocabularies/records:define-record."
  (count-if (lambda (n)
              (and (eq (sp:node-kind n) :list)
                   (let ((h (find-if-not (lambda (c) (member (sp:node-kind c) '(:comment :block-comment)))
                                         (sp:node-children n))))
                     (and h (eq (sp:node-kind h) :token) (or any-package (null (sp:node-package h)))
                          (string= (sp:node-name h) head)))))
            (sp:source-forms (sp:parse-file path))))

(defun interned-anywhere-p (name)
  (some (lambda (p) (nth-value 1 (find-symbol name p))) (list-all-packages)))

(defparameter +construct-kinds+
  '((:unquote . "unquote") (:unquote-splicing . "unquote-splicing") (:vector . "vector")
    (:backquote . "backquote") (:read-eval . "read-eval") (:feature . "feature"))
  "Lexical constructs the builder keeps as their own element: source-parse
   kind -> element name.")

(defun construct-census (path)
  "Per construct kind, how many the TEXT has — by source-parse alone."
  (let ((counts (mapcar (lambda (k) (cons (car k) 0)) +construct-kinds+)))
    (labels ((walk (pn)
               (let ((e (assoc (sp:node-kind pn) counts)))
                 (when e (incf (cdr e))))
               (mapc #'walk (sp:node-children pn))))
      (mapc #'walk (sp:source-forms (sp:parse-file path))))
    counts))

(defun construct-elements (file)
  "Per construct kind, how many elements of its name FILE's tree has."
  (mapcar (lambda (k) (cons (car k) (length (nodes-if file (tagged (cdr k)))))) +construct-kinds+))

(defun marker-symbols (file)
  "Symbols with no token of their own named like a construct: a lexical
   marker spliced into the tree as data."
  (nodes-if file (lambda (n) (and (string= (cd:node-tag n) "symbol") (null (cd::node-origin n))
                                  (member (attr n "name") '("UNQUOTE" "UNQUOTE-SPLICING" "VECTOR"
                                                            "BACKQUOTE" "READ-EVAL" "FEATURE")
                                          :test #'equal)))))

(defparameter +marker-names+
  '("UNQUOTE" "UNQUOTE-SPLICING" "VECTOR" "BACKQUOTE" "READ-EVAL" "FEATURE"))

(defun marker-attributes (file)
  "Attribute values a lexical marker leaked into: `#:UNQUOTE VAR' (a key
   or name built from a construct's elements)."
  (let ((out '()))
    (walk file (lambda (n)
                 (dolist (a (cd:node-attributes-alist n))
                   (when (cl-ppcre:scan "#:(UNQUOTE|UNQUOTE-SPLICING|VECTOR|BACKQUOTE|READ-EVAL|FEATURE)\\b" (cdr a))
                     (push (list (cd:node-tag n) (car a) (cdr a)) out)))))
    out))

(defun significant (pn)
  (remove-if (lambda (c) (member (sp:node-kind c) '(:comment :block-comment))) (sp:node-children pn)))

(defun construct-named-definers (path)
  "((LIST-PN . TEXT) …): every definer form in PATH's text whose name is a
   lexical construct, with that construct's text — by source-parse alone."
  (let ((text (sp:source-text (sp:parse-file path))) (out '())
        (definers (mapcar #'symbol-name cd::*defining-forms*)))
    (labels ((walk-pn (pn)
               (when (eq (sp:node-kind pn) :list)
                 (let ((sig (significant pn)))
                   (when (and (second sig) (eq (sp:node-kind (first sig)) :token)
                              (member (sp:node-name (first sig)) definers :test #'string=)
                              (assoc (sp:node-kind (second sig)) +construct-kinds+))
                     (push (cons pn (subseq text (sp:node-start (second sig)) (sp:node-end (second sig))))
                           out))))
               (mapc #'walk-pn (sp:node-children pn))))
      (mapc #'walk-pn (sp:source-forms (sp:parse-source text))))
    out))

(defun dotted-construct-tails (path)
  "((LIST-PN . TAIL-PN) …): every `(… . <construct>)' in PATH's text."
  (let ((out '()))
    (labels ((walk-pn (pn)
               (when (eq (sp:node-kind pn) :list)
                 (loop for (c . more) on (significant pn)
                       when (and more (eq (sp:node-kind c) :token) (null (sp:node-package c))
                                 (equal (sp:node-name c) ".")
                                 (assoc (sp:node-kind (first more)) +construct-kinds+))
                         do (push (cons pn (first more)) out)))
               (mapc #'walk-pn (sp:node-children pn))))
      (mapc #'walk-pn (sp:source-forms (sp:parse-file path))))
    out))

(defun element-at (all pn)
  "The element of ALL whose origin is PN's construct — same start, same
   kind: the census parses the file on its own, so its nodes are never
   EQ to the builder's."
  (find-if (lambda (n) (let ((o (car (cd::node-origin n))))
                         (and o (= (sp:node-start o) (sp:node-start pn))
                              (eq (sp:node-kind o) (sp:node-kind pn)))))
           all))

(defun xdm-elements (n)
  (remove-if-not (lambda (c) (eq (nav:node-type c) :element)) (nav:child-nodes n)))

(defun head-census (path)
  "((LIST-PN . TOKEN-TEXT) …): every list in PATH's text whose first
   significant child is a token — by source-parse alone."
  (let ((text (sp:source-text (sp:parse-file path))) (out '()))
    (labels ((walk-pn (pn)
               (when (eq (sp:node-kind pn) :list)
                 (let ((h (first (significant pn))))
                   (when (and h (eq (sp:node-kind h) :token))
                     (push (cons pn (subseq text (sp:node-start h) (sp:node-end h))) out))))
               (mapc #'walk-pn (sp:node-children pn))))
      (mapc #'walk-pn (sp:source-forms (sp:parse-source text))))
    out))

(defun list-headed-by (file name)
  "The element whose first element child is the symbol NAME."
  (find-if (lambda (n) (let ((c (first (cd:node-children n))))
                         (and c (string= (cd:node-tag c) "symbol") (equal (attr c "name") name))))
           (nodes-if file (constantly t))))

(defun shape (node)
  "NODE's subtree as (tag name children...), for comparing two projections."
  (list* (cd:node-tag node) (attr node "name") (mapcar #'shape (cd:node-children node))))

(defun cells ()
  (let* ((unknown (fixture "unknown-packages"))
         (shapes (fixture "shapes"))
         (dotted (fixture "dotted"))
         (keyword-heads (fixture "keyword-heads")))
    (list
     ;; ---- (i) keyword heads
     (cons "(i) a list headed by a keyword is a call, never a special form, definer or quote"
           (lambda () (let* ((f (project keyword-heads))
                             (wrong (nodes-if f (lambda (n) (member (cd:node-tag n)
                                                                    '("let" "let-star" "defun" "when" "quote" "function-ref" "lambda")
                                                                    :test #'string=)))))
                        ;; the one quote is the defparameter's own '
                        (or (and (= 1 (length wrong)) (string= (cd:node-tag (first wrong)) "quote")
                                 (= 7 (length (nodes-if f (lambda (n)
                                                            (and (string= (cd:node-tag n) "call")
                                                                 (string/= (attr n "name") "IN-PACKAGE")))))))
                            (list :tags (mapcar #'cd:node-tag wrong))))))
     (cons "(i) every string under a keyword head is its own text"
           (lambda () (let* ((f (project keyword-heads))
                             (strings (nodes-if f (tagged "string")))
                             (lost (remove-if (lambda (n)
                                                (string= (string-trim '(#\Space #\Newline) (nav:string-value n))
                                                         (format nil "~s" (attr n "value"))))
                                              strings)))
                        (or (and (= 13 (length strings)) (null lost))
                            (list :strings (length strings) :lost (mapcar (lambda (n) (attr n "value")) lost))))))
     ;; ---- (a) image independence
     (cons "(a) a file in an absent package projects without a warning"
           (lambda () (multiple-value-bind (f w) (project unknown) (declare (ignore f)) (or (zerop w) (list :warnings w)))))
     (cons "(a) every top-level form is projected, none after a bad token lost"
           (lambda () (let ((f (project unknown)))
                        (and (= 3 (length (cd:node-children f)))
                             (nodes-if f (named "defun" "AFTER-THE-BAD-TOKEN"))
                             (nodes-if f (named "call" "FROB"))
                             t))))
     (cons "(a) a qualifier is the package AS WRITTEN, on a call head too"
           (lambda () (let ((f (project unknown)))
                        (or (equal (attr (first (nodes-if f (named "call" "FROB"))) "package")
                                   "CDOM-FIXTURE-NO-SUCH-QUALIFIER")
                            (list :call (first (nodes-if f (named "call" "FROB"))))))))
     (cons "(a) projecting interns nothing"
           (lambda () (project unknown)
             (not (interned-anywhere-p "CDOM-FIXTURE-UNIQUE-TOKEN-7Q"))))
     (cons "(a) a node's source form is still the LIVE form, shared with its parent's"
           (lambda () (let* ((f (project shapes))
                             (d (first (nodes-if f (named "defun" "SEQUENTIAL"))))
                             (src (cd:node-source-form d))
                             (body (first (nodes-if d (tagged "body"))))
                             (let* (first (cd:node-children body))))
                        (and (consp src) (eq (first src) 'defun)
                             (eq (cd:node-source-form let*) (fourth src))))))
     (cons "(a) no src file is truncated"
           (lambda () (let ((bad (loop for p in (src-files)
                                       when (plusp (nth-value 1 (project p)))
                                         collect (enough-namestring p (here "")))))
                        (or (null bad) (list :truncated bad)))))
     ;; ---- (b) definers project as themselves
     (cons "(b) a defstruct with options, docstring and slots projects as defstruct"
           (lambda () (let* ((f (project shapes))
                             (d (first (nodes-if f (named "defstruct" "CDOM-POINT")))))
                        (and d
                             (equal (mapcar (lambda (s) (attr s "name")) (nodes-if d (tagged "slot")))
                                    '("X" "Y"))
                             (nodes-if d (tagged "docstring"))
                             (nodes-if f (named "defstruct" "CDOM-BARE"))
                             t))))
     (cons "(b) every top-level defstruct in src/ projects as defstruct"
           (lambda () (let ((lexical 0) (dom 0))
                        (dolist (p (src-files))
                          (incf lexical (lexical-top-level-definers p "DEFSTRUCT"))
                          (incf dom (count-if (tagged "defstruct") (cd:node-children (project p)))))
                        (or (= lexical dom) (list :lexical lexical :dom dom)))))
     ;; ---- (c) NCNames
     (cons "(c) let* and do* project under NCName tags"
           (lambda () (let ((f (project shapes)))
                        (and (nodes-if f (lambda (n) (and (string= (cd:node-tag n) "let-star") (equal (attr n "operator") "let*"))))
                             (nodes-if f (lambda (n) (and (string= (cd:node-tag n) "do-star") (equal (attr n "operator") "do*"))))
                             t))))
     (cons "(c) every element name over src/ is an NCName"
           (lambda () (let ((bad '()))
                        (dolist (p (src-files))
                          (walk (project p) (lambda (n) (unless (ncname-p (nav:local-name n))
                                                          (pushnew (nav:local-name n) bad :test #'string=)))))
                        (or (null bad) (list :not-ncnames bad)))))
     ;; ---- (d) setf names
     (cons "(d) (defun (setf f) ...) is named (SETF F)"
           (lambda () (let ((f (project shapes)))
                        (and (nodes-if f (named "defun" "(SETF CDOM-THING)"))
                             (nodes-if f (named "defmethod" "(SETF CDOM-SLOT)"))
                             t))))
     (cons "(d) an edit inside a (setf f) defun reconstructs it as (defun (setf f) ...)"
           (lambda () (let* ((f (project shapes))
                             (d (first (nodes-if f (named "defun" "(SETF CDOM-THING)"))))
                             (call (first (nodes-if d (named "call" "CAR")))))
                        (cd:code-replace call '(cdr object))
                        (let ((form (cd:serialize-form d)))
                          (or (and (consp (second form)) (eq (first (second form)) 'setf)
                                   (string= (symbol-name (second (second form))) "CDOM-THING"))
                              (list :reconstructed form))))))
     ;; ---- consumers of the live form (the edit path)
     (cons "(a) an edit's reconstruction keeps only the #+/#- branch this image reads"
           (lambda () (let* ((f (project shapes))
                             (call (first (nodes-if f (named "call" "SBCL-ONLY")))))
                        (cd:code-extract call "X")
                        (let ((form (cd:serialize-form (first (nodes-if f (named "defun" "CONDITIONAL"))))))
                          (or (and (not (search "ELSEWHERE" (prin1-to-string form)))
                                   (search "SBCL-ONLY" (prin1-to-string form))
                                   t)
                              (list :reconstructed form))))))
     ;; ---- (e) attribute identity
     (cons "(e) an attribute node is the same object on every call"
           (lambda () (let* ((f (project shapes))
                             (d (first (nodes-if f (tagged "defun")))))
                        (eq (first (nav:attributes d)) (first (nav:attributes d))))))
     (cons "(e) a union of the same attributes deduplicates"
           (lambda () (let ((f (project shapes)))
                        (= (length (cd:code-query f "//defun/@name"))
                           (length (cd:code-query f "//defun/@name | //defun/@name"))))))
     (cons "(e) an attribute node reads a later change to its alist entry"
           (lambda () (let* ((f (project shapes))
                             (d (first (nodes-if f (tagged "defun"))))
                             (a (find "name" (nav:attributes d) :key #'nav:local-name :test #'string=)))
                        (setf (cdr (assoc "name" (cd:node-attributes-alist d) :test #'string=)) "RENAMED")
                        (string= (nav:string-value a) "RENAMED"))))
     ;; ---- (f) the document node
     (cons "(f) the document node has no name and no attributes"
           (lambda () (let ((doc (cd:file-document shapes)))
                        (and (eq (nav:node-type doc) :document)
                             (string= (nav:local-name doc) "")
                             (null (nav:attributes doc))
                             (= 0 (length (cd:code-query (nav:document-element doc) "/@*")))
                             (equal "" (cd:code-query (nav:document-element doc) "name(/)"))))))
     ;; ---- (g) dotted tails
     (cons "(g) (k . ,x) is a list ending in an unquote, not a call holding a symbol UNQUOTE"
           (lambda () (let* ((f (project dotted)) (l (list-headed-by f "CDOM-KA")))
                        (or (and l (string= (cd:node-tag l) "list")
                                 (= 2 (length (cd:node-children l)))
                                 (string= (cd:node-tag (second (cd:node-children l))) "unquote")
                                 (nodes-if (second (cd:node-children l)) (named "symbol" "CDOM-X"))
                                 t)
                            (list :got (and l (shape l)))))))
     (cons "(g) (k . ,@x) is a list ending in an unquote-splicing"
           (lambda () (let* ((f (project dotted)) (l (list-headed-by f "CDOM-KB")))
                        (or (and l (string= (cd:node-tag l) "list")
                                 (string= (cd:node-tag (car (last (cd:node-children l)))) "unquote-splicing"))
                            (list :got (and l (shape l)))))))
     (cons "(g) #( and ` tails stay whole"
           (lambda () (let* ((f (project dotted))
                             (c (list-headed-by f "CDOM-KC")) (d (list-headed-by f "CDOM-KD")))
                        (or (and c d
                                 (string= (cd:node-tag (car (last (cd:node-children c)))) "vector")
                                 (string= (cd:node-tag (car (last (cd:node-children d)))) "backquote"))
                            (list :got (and c (shape c)) (and d (shape d)))))))
     (cons "(g) no marker poses as a symbol in the fixture"
           (lambda () (let ((m (marker-symbols (project dotted))))
                        (or (null m) (list :markers (mapcar (lambda (n) (attr n "name")) m))))))
     (cons "(g) a construct where a name or a list stands is named as written, never walked"
           (lambda () (let* ((f (project dotted))
                             (d (first (nodes-if f (tagged "defun"))))
                             (c (first (nodes-if f (tagged "defclass"))))
                             (a (marker-attributes f)))
                        (or (and d c (null a) (null (marker-symbols f))
                                 (equal (attr d "name") ",name")
                                 (nodes-if (first (nodes-if d (tagged "params"))) (tagged "unquote"))
                                 (equal (attr c "superclasses") ",supers")
                                 (nodes-if f (lambda (n) (and (string= (cd:node-tag n) "bindings")
                                                              (nodes-if n (tagged "feature")))))
                                 t)
                            (list :defun (and d (attr d "name")) :defclass (and c (attr c "superclasses"))
                                  :marker-attributes a :marker-symbols (length (marker-symbols f)))))))
     (cons "(g) a LIST tail splices as the reader does: (a . (b c)) projects as (a b c)"
           (lambda () (let* ((f (project dotted))
                             (quotes (nodes-if f (tagged "quote"))))
                        (or (and (= 3 (length quotes))
                                 (equal (shape (nth 0 quotes)) (shape (nth 1 quotes))))
                            (list :quotes (length quotes) :shapes (mapcar #'shape (subseq quotes 0 (min 2 (length quotes)))))))))
     (cons "(g) an ATOM tail is the list's last element"
           (lambda () (let* ((f (project dotted)) (l (list-headed-by f "CDOM-E")))
                        (or (and l (string= (cd:node-tag l) "list")
                                 (equal (mapcar (lambda (c) (attr c "name")) (cd:node-children l))
                                        '("CDOM-E" "CDOM-F")))
                            (list :got (and l (shape l)))))))
     (cons "(g) over src/: no marker is a symbol, or an attribute's value"
           (lambda () (let ((bad '()) (files 0))
                        (dolist (p (src-files))
                          (incf files)
                          (let* ((f (project p)) (m (marker-symbols f)) (a (marker-attributes f)))
                            (when (or m a)
                              (push (list (enough-namestring p (here "")) :symbols (length m)
                                          :attributes (subseq a 0 (min 3 (length a))))
                                    bad))))
                        (or (and (>= files 250) (null bad))
                            (list :files files :bad (length bad) :e.g. (subseq bad 0 (min 3 (length bad))))))))
     (cons "(g) over src/: a definer named by a construct is named as written"
           (lambda () (let ((seen 0) (bad '()))
                        (dolist (p (src-files))
                          (let ((f nil))
                            (dolist (site (construct-named-definers p))
                              (destructuring-bind (list-pn . want) site
                                (incf seen)
                                (let ((el (element-at (nodes-if (or f (setf f (project p))) (constantly t)) list-pn)))
                                  (unless (and el (equal (attr el "name") want))
                                    (push (list (enough-namestring p (here "")) :want want
                                                :got (and el (attr el "name")))
                                          bad)))))))
                        (or (and (plusp seen) (null bad))
                            (list :seen seen :bad (length bad) :e.g. (subseq bad 0 (min 3 (length bad))))))))
     (cons "(g) over src/: every dotted tail that is a construct is its list's last element"
           (lambda () (let ((seen 0) (bad '()))
                        (dolist (p (src-files))
                          (let ((f nil))
                            (dolist (site (dotted-construct-tails p))
                              (destructuring-bind (list-pn . tail-pn) site
                                (incf seen)
                                (let* ((all (nodes-if (or f (setf f (project p))) (constantly t)))
                                       (el (element-at all tail-pn))
                                       (parent (and el (cd:node-parent el))))
                                  (unless (and el parent
                                               (let ((o (car (cd::node-origin parent))))
                                                 (and o (= (sp:node-start o) (sp:node-start list-pn))))
                                               (eq el (car (last (cd:node-children parent))))
                                               (string= (cd:node-tag el)
                                                        (cdr (assoc (sp:node-kind tail-pn) +construct-kinds+))))
                                    (push (list (enough-namestring p (here "")) (sp:node-kind tail-pn)
                                                :element (and el (cd:node-tag el))
                                                :parent (and parent (cd:node-tag parent)))
                                          bad)))))))
                        (or (and (plusp seen) (null bad))
                            (list :seen seen :bad (length bad) :e.g. (subseq bad 0 (min 3 (length bad))))))))
     ;; ---- (h) define-record, head tokens
     (cons "(h) every top-level define-record in src/ projects as define-record"
           (lambda () (let ((lexical 0) (projected 0))
                        (dolist (p (src-files))
                          (incf lexical (lexical-top-level-definers p "DEFINE-RECORD" :any-package t))
                          (incf projected (count-if (tagged "define-record") (cd:node-children (project p)))))
                        (or (and (plusp lexical) (= lexical projected))
                            (list :lexical lexical :projected projected)))))
     (cons "(h) piece-document's slot citations belong to its slots"
           (lambda () (let* ((doc (cd:file-document (here "src/dom/piece.lisp")))
                             (want '(("4.1" . "RUN-ENDS") ("4.3" . "NURSERY-START") ("14bis.2" . "TOMBSTONES")))
                             (got (mapcar (lambda (w)
                                            (cons (car w)
                                                  (cd:code-query doc (format nil "string((//define-record[@name='PIECE-DOCUMENT']/slots/slot[.//comment()[contains(., '§~a')]])[1]/@name)" (car w)))))
                                          want)))
                        (or (every (lambda (w g) (equal (cdr w) (cdr g))) want got) (list :got got)))))
     (cons "(h) over src/: a list's first token is ONE element child — <head> when the builder drops it — and <head> is never in NODE-CHILDREN"
           (lambda () (let ((seen 0) (heads 0) (bad '()))
                        (dolist (p (src-files))
                          (let* ((f (project p))
                                 (all (nodes-if f (constantly t))))
                            (when (some (lambda (n) (string= (cd:node-tag n) "head")) all)
                              (push (list (enough-namestring p (here "")) :head-in-node-children) bad))
                            (dolist (site (head-census p))
                              (let ((el (element-at all (car site)))
                                    (at (sp:node-start (first (significant (car site))))))
                                (when el
                                  (incf seen)
                                  (let* ((holding (remove-if-not
                                                   (lambda (c) (and (cd::node-span-start c)
                                                                    (<= (cd::node-span-start c) at)
                                                                    (< at (cd::node-span-end c))))
                                                   (xdm-elements el)))
                                         (h (first holding)))
                                    (when (and h (string= (cd:node-tag h) "head")) (incf heads))
                                    (unless (and (= 1 (length holding))
                                                 (or (string/= (cd:node-tag h) "head")
                                                     (and (string/= (cd:node-tag el) "list")
                                                          (eq h (first (xdm-elements el)))
                                                          (string= (string-trim '(#\Space #\Tab #\Newline #\Return)
                                                                                (nav:string-value h))
                                                                   (cdr site)))))
                                      (when (< (length bad) 5)
                                        (push (list (enough-namestring p (here "")) (cd:node-tag el) (cdr site)
                                                    :holding (mapcar #'cd:node-tag holding))
                                              bad)))))))))
                        (or (and (> seen 10000) (> heads 10000) (null bad))
                            (list :seen seen :heads heads :bad bad)))))
     ;; ---- lexical constructs (consequences of (a))
     (cons "(a) #+/#- project both branches as feature elements"
           (lambda () (let ((f (project shapes)))
                        (and (nodes-if f (named "call" "SBCL-ONLY"))
                             (nodes-if f (named "call" "ELSEWHERE"))
                             (= 2 (length (nodes-if f (tagged "feature"))))))))
     (cons "(a) code inside a backquote's commas is visible"
           (lambda () (let ((f (project shapes)))
                        (and (nodes-if f (tagged "backquote"))
                             (nodes-if f (lambda (n) (and (string= (cd:node-tag n) "unquote")
                                                          (nodes-if n (named "call" "B")))))
                             (nodes-if f (lambda (n) (and (string= (cd:node-tag n) "unquote-splicing")
                                                          (nodes-if n (named "call" "C")))))
                             t)))))))

(defparameter +cl-qualified-text+
  "(in-package #:cl-xml-vocabularies/code-dom)
(defun f ()
  (cl-xml-vocabularies/eval::evaluate-xpath \"1\")
  (xeval::evaluate-xpath \"2\")
  (xeval:evaluate-xpath \"3\")
  (xeval::|evaluate-xpath| \"4\")
  (nav::evaluate-xpath \"5\"))
"
  "(j)'s file: one call by the full package name, two by the code-dom
   package's PLN XEVAL, one of an escaped lower-case name, one by NAV.")

(defun cl-qualified-cells ()
  "(j) code-query's CL-qualified name test (internal record of 2026-11-18, decision of 2026-11-18): PKG
   resolved by FIND-PACKAGE in the package the file is read in (its PLNs
   first) and matched by package identity; SYM as the CL reader reads an
   unescaped token (upcased); an unknown PKG an error naming it; and the
   code DOM queried through any other door refuses the text XPST0003."
  (labels ((dom () (cd:text-to-dom +cl-qualified-text+))
           (q (xpath &optional (dom (dom))) (cd:code-query dom xpath))
           (packages (nodes) (mapcar (lambda (n) (attr n "package")) nodes))
           (unknown (xpath &optional (dom (dom)))
             (handler-case (progn (q xpath dom) :no-error)
               (cd:code-query-unknown-package (c) (cd:code-query-unknown-package-name c)))))
    (list
     (cons "(j) a PLN finds the qualifier written by the full name: xeval:: is CL-XML-VOCABULARIES/EVAL"
           (lambda () (let ((p (packages (q "//xeval::evaluate-xpath"))))
                        (or (equal p '("CL-XML-VOCABULARIES/EVAL" "XEVAL" "XEVAL")) (list :got p)))))
     (cons "(j) SYM in the reader's case: EVALUATE-XPATH and Evaluate-Xpath are evaluate-xpath"
           (lambda () (let ((a (packages (q "//xeval::EVALUATE-XPATH")))
                            (b (packages (q "//xeval::Evaluate-Xpath"))))
                        (or (and (= 3 (length a)) (equal a b)) (list :upper a :mixed b)))))
     (cons "(j) no spelling of SYM matches a symbol written |evaluate-xpath|"
           (lambda () (let ((hit (loop for x in '("//xeval::evaluate-xpath" "//xeval::EVALUATE-XPATH")
                                       append (remove-if-not (lambda (n) (equal (attr n "name") "evaluate-xpath"))
                                                             (q x)))))
                        (or (null hit) (list :matched (length hit))))))
     (cons "(j) a substring names no package: val:: is an error naming VAL, not XEVAL"
           (lambda () (let ((r (unknown "//val::evaluate-xpath"))) (or (equal r "VAL") (list :got r)))))
     (cons "(j) an unknown package is an error naming it, not an empty match"
           (lambda () (let ((r (unknown "//nosuch::evaluate-xpath"))) (or (equal r "NOSUCH") (list :got r)))))
     (cons "(j) identity, not spelling: nav:: is NAV's one call, sp:: (a package) none"
           (lambda () (let ((n (packages (q "//nav::evaluate-xpath"))) (s (q "//sp::evaluate-xpath")))
                        (or (and (equal n '("NAV")) (null s)) (list :nav n :sp (length s))))))
     (cons "(j) a file with no IN-PACKAGE is read in the default, COMMON-LISP-USER's names, whoever calls: xeval:: unknown (internal record of 2026-11-19)"
           (lambda () (let* ((text (subseq +cl-qualified-text+ (1+ (position #\Newline +cl-qualified-text+))))
                             (r (let ((*package* (find-package "CL-XML-VOCABULARIES/CODE-DOM")))
                                  (unknown "//xeval::evaluate-xpath" (cd:text-to-dom text)))))
                        (or (equal r "XEVAL") (list :got r)))))
     (cons "(j) src/code-dom/edit.lisp: xeval::evaluate-xpath is CODE-QUERY's one call"
           (lambda () (let ((r (q "//xeval::evaluate-xpath" (cd:file-to-dom (here "src/code-dom/edit.lisp")))))
                        (or (equal (packages r) '("XEVAL")) (list :got (packages r))))))
     (cons "(j) the code DOM through the XPath door, not code-query's: XPST0003"
           (lambda () (let ((r (handler-case (progn (cl-xml-vocabularies/eval:evaluate-xpath
                                                     "//xeval::evaluate-xpath"
                                                     :environment (cl-xml-vocabularies/eval:make-environment
                                                                   :context-item (dom)))
                                                    :read)
                                 (error (c) (if (search "XPST0003" (princ-to-string c)) :xpst0003 (princ-to-string c))))))
                        (or (eq r :xpst0003) (list :got r))))))))

(defun fixture-package (name &key use export shadow)
  "Package NAME for (k), made once: it uses CL and USE, exports EXPORT and
   shadows SHADOW (strings)."
  (or (find-package name)
      (let ((p (make-package name :use (cons "COMMON-LISP" use))))
        (when shadow (shadow shadow p))
        (dolist (e export) (export (intern e p) p))
        p)))

(defun reading-package-cells ()
  "(k) the code DOM reads a file under the FILE's package, never the
   caller's (internal record of 2026-11-19, decision of 2026-11-18): building a document and reading its
   live forms intern nothing into the caller's package, a form with no
   package of its own read in a scratch default; and code-query's
   `pkg::sym' matches the symbol an element's token IS, read in its form's
   package (decision of 2026-11-18), interning nothing."
  (labels ((caller-names (thunk)
             (let ((p (make-package (symbol-name (gensym "CODE-DOM-0380-CALLER-")) :use '("COMMON-LISP"))))
               (unwind-protect
                    (progn (let ((*package* p)) (funcall thunk))
                           (let ((n 0)) (do-symbols (s p) (when (eq (symbol-package s) p) (incf n))) n))
                 (delete-package p))))
           (q (text xpath) (cd:code-query (cd:text-to-dom text) xpath))
           (live (text) (mapcar #'cd:node-source-form (cd:node-children (cd:text-to-dom text)))))
    (fixture-package "CODE-DOM-0380-U" :export '("U-FN"))
    (fixture-package "CODE-DOM-0380-Q" :use '("CODE-DOM-0380-U"))
    (fixture-package "CODE-DOM-0380-S" :shadow '("FORMAT"))
    (list
     (cons "(k) FILE-DOCUMENT of src/dom/scaffold.lisp interns nothing into the caller's package (45 at internal record of 2026-11-19's base)"
           (lambda () (let ((n (caller-names (lambda () (cd:file-document (here "src/dom/scaffold.lisp"))))))
                        (or (zerop n) (list :interned n)))))
     (cons "(k) the live forms of a text with no IN-PACKAGE intern nothing into the caller's package; DEFUN is CL's, the new name homeless"
           (lambda () (let* ((forms nil)
                             (n (caller-names (lambda () (setf forms (live "(defun c3-unpackaged-fn (x) (c3-helper x))"))))))
                        (or (and (zerop n)
                                 (eq (car (first forms)) 'defun)
                                 (null (symbol-package (second (first forms)))))
                            (list :interned n :form (first forms))))))
     (cons "(k) the same under an IN-PACKAGE of a package the image lacks"
           (lambda () (let ((n (caller-names (lambda () (live (format nil "(in-package #:code-dom-0380-none)~%(defun c3-f (x) (c3-g x))"))))))
                        (or (zerop n) (list :interned n)))))
     (cons "(k) one name is one symbol across the forms of a text with no IN-PACKAGE"
           (lambda () (let ((forms (live (format nil "(defun c3-f (x) (c3-g x))~%(c3-g 1)"))))
                        (or (eq (first (fourth (first forms))) (first (second forms))) (list :forms forms)))))
     (cons "(k) src/code-dom/edit.lisp: every unqualified FORMAT call is cl::format (0 at internal record of 2026-11-19's base)"
           (lambda () (let* ((dom (cd:file-to-dom (here "src/code-dom/edit.lisp")))
                             (cl (cd:code-query dom "count(//cl::format)"))
                             (all (cd:code-query dom "count(//call[@name='FORMAT'])")))
                        (or (and (plusp all) (= cl all)) (list :cl cl :all all)))))
     (cons "(k) a shadowed FORMAT is not cl::format, it is its own package's"
           (lambda () (let ((text (format nil "(in-package #:code-dom-0380-s)~%(defun sf () (format t \"x\"))")))
                        (or (and (= 0 (q text "count(//cl::format)")) (= 1 (q text "count(//code-dom-0380-s::format)")))
                            (list :cl (q text "count(//cl::format)") :own (q text "count(//code-dom-0380-s::format)"))))))
     (cons "(k) an unqualified symbol inherited from a used package is that package's"
           (lambda () (let ((r (q (format nil "(in-package #:code-dom-0380-q)~%(defun qf () (u-fn))") "count(//code-dom-0380-u::u-fn)")))
                        (or (= r 1) (list :got r)))))
     (cons "(k) a name no package holds is the reading package's, and querying it interns nothing"
           (lambda () (let ((r (q (format nil "(in-package #:code-dom-0380-q)~%(defun qf () (own-0380))") "count(//code-dom-0380-q::own-0380)")))
                        (or (and (= r 1) (null (find-symbol "OWN-0380" "CODE-DOM-0380-Q")))
                            (list :got r :interned (and (find-symbol "OWN-0380" "CODE-DOM-0380-Q") t))))))
     (cons "(k) a written cl:format is cl::format still"
           (lambda () (let ((r (q (format nil "(in-package #:code-dom-0380-q)~%(defun qf () (cl:format t \"x\"))") "count(//cl::format)")))
                        (or (= r 1) (list :got r))))))))

(defun if-arguments-cells ()
  "(l) every argument of an IF is projected (internal record of 2026-11-27, decision of 2026-11-26): each
   past the third an `extra' element of its own after else, in order, so a
   call written there is a node a query counts (internal record of 2026-11-26 F9: none had a
   node, and the separation guards read such a call GREEN); an edited IF
   is rebuilt with them."
  (labels ((if-node (text) (first (nodes-if (cd:text-to-dom text) (tagged "if"))))
           (tags (node) (mapcar #'cd:node-tag (cd:node-children node))))
    (list
     (cons "(l) an IF's fourth argument is an extra element after else"
           (lambda () (let ((tags (tags (if-node "(defun f () (if a b c (p1)))"))))
                        (or (equal tags '("test" "then" "else" "extra")) (list :children tags)))))
     (cons "(l) a call written as an IF's fourth argument is a call a query counts"
           (lambda () (let ((n (cd:code-query (cd:text-to-dom "(defun f () (if a b c (p1)))")
                                              "count(//if/extra/call[@name = 'P1'])")))
                        (or (eql n 1) (list :count n)))))
     (cons "(l) each argument past the third its own extra, in order"
           (lambda () (let* ((node (if-node "(defun f () (if a b c (p1) (p2)))"))
                             (calls (mapcar (lambda (e) (attr (first (cd:node-children e)) "name"))
                                            (remove-if-not (tagged "extra") (cd:node-children node)))))
                        (or (equal calls '("P1" "P2")) (list :extras calls)))))
     (cons "(l) control: an IF of three arguments has no extra"
           (lambda () (let ((tags (tags (if-node "(defun f () (if a b c))"))))
                        (or (equal tags '("test" "then" "else")) (list :children tags)))))
     (cons "(l) an edited IF (its live form cleared) is rebuilt with its extra arguments"
           (lambda () (let ((node (if-node "(defun f () (if a b c (p1) (p2)))")))
                        (setf (cd::node-source-form node) nil)
                        (let ((form (cd:serialize-form node)))
                          (or (and (= (length form) 6)
                                   (equal (mapcar (lambda (f) (symbol-name (car f))) (last form 2)) '("P1" "P2")))
                              (list :form form)))))))))

(defun if->cond-cells ()
  "(m) IF->COND refuses an IF of the chain with arguments past its third —
   IF->COND-EXTRA-ARGUMENTS naming the IF and the count, the tree
   untouched — on each of its paths, where the base dropped them
   (internal record of 2026-11-27, decision of 2026-11-27): the FORM path reads the IF's live form, the
   DOM path its node's children (an edited node, its live form cleared).
   An ordinary IF's COND is what it was."
  (labels ((names (x) (cond ((null x) nil)
                            ((symbolp x) (symbol-name x))
                            ((consp x) (cons (names (car x)) (names (cdr x))))
                            (t x)))
           (refactor (text path)
             ;; (:refused FORM COUNT untouched-p) or (:cond COND)
             (let* ((node (first (nodes-if (cd:text-to-dom text) (tagged "if"))))
                    (parent (cd:node-parent node)))
               (when (eq path :dom) (setf (cd::node-source-form node) nil))
               (handler-case (list :cond (names (cd:serialize-form (cd:if->cond node))))
                 (cd:if->cond-extra-arguments (c)
                   (list :refused (names (cd:if->cond-extra-arguments-form c))
                         (cd:if->cond-extra-arguments-count c)
                         (and (eq (cd:node-parent node) parent)
                              (member node (cd:node-children parent)) t))))))
           (refused (text path form count)
             (let ((r (refactor text path)))
               (or (equal r (list :refused form count t)) (list :got r))))
           (ordinary (text path cond)
             (let ((r (refactor text path)))
               (or (equal r (list :cond cond)) (list :got r)))))
    (let ((four "(defun f () (if a b c (p1)))")
          (nested "(defun f () (if a b (if c d e (p1))))")
          (five "(defun f () (if a b c (p1) (p2)))")
          (chain "(defun f () (if a b (if c d e)))"))
      (list
       (cons "(m) form path: a four-argument IF refused, its form and count 1 named, the tree untouched"
             (lambda () (refused four :form '("IF" "A" "B" "C" ("P1")) 1)))
       (cons "(m) form path: an IF of four arguments in else position refused, the inner IF named"
             (lambda () (refused nested :form '("IF" "C" "D" "E" ("P1")) 1)))
       (cons "(m) form path: a five-argument IF's count is 2"
             (lambda () (refused five :form '("IF" "A" "B" "C" ("P1") ("P2")) 2)))
       (cons "(m) dom path: a four-argument IF refused, its form and count 1 named, the tree untouched"
             (lambda () (refused four :dom '("IF" "A" "B" "C" ("P1")) 1)))
       (cons "(m) dom path: an IF of four arguments in else position refused, the inner IF named"
             (lambda () (refused nested :dom '("IF" "C" "D" "E" ("P1")) 1)))
       (cons "(m) dom path: a five-argument IF's count is 2"
             (lambda () (refused five :dom '("IF" "A" "B" "C" ("P1") ("P2")) 2)))
       (cons "(m) control, form path: an ordinary if-chain's COND"
             (lambda () (ordinary chain :form '("COND" ("A" "B") ("C" "D") ("T" "E")))))
       (cons "(m) control, dom path: an ordinary if-chain's COND"
             (lambda () (ordinary chain :dom '("COND" ("A" "B") ("C" "D") ("T" "E")))))))))

(defun run ()
  (let ((pass 0) (failures '()))
    (loop for (name . thunk) in (append (cells) (cl-qualified-cells) (reading-package-cells) (if-arguments-cells) (if->cond-cells))
          for ok = (handler-case (funcall thunk) (error (e) (list :error (princ-to-string e))))
          do (if (eq ok t) (incf pass) (push (list name ok) failures)))
    (list :pass pass :fail (length failures) :failures (nreverse failures))))
