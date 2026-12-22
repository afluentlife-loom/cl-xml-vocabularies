;;;; lossless-edit-tests.lisp — the structure editors' checks over the
;;;; lossless code DOM (tools/lossless-edit.lisp). Narrative
;;;; 2026-10-09-code-dom-editing; docs/backlog/code-dom-lossless.xhtml.
;;;;
;;;; One suite per queue item, each a list of cells on INLINE text (no corpus
;;;; file: a pin that searches a corpus can match for another reason), each
;;;; cell in its own handler so a raising cell fails alone.
;;;;
;;;;   CD1 nesting   a moved delimiter is a nesting change, named in XPath
;;;;                 terms; a text change inside a string or a symbol, an
;;;;                 inserted or a deleted subform is not. When the editors
;;;;                 are loaded (ai-interact-mcp), the same cases end to end:
;;;;                 refused, accepted, and accepted WITH allow-restructure.
;;;;   CD1b owned    a form owns the comments between the previous form and
;;;;                 itself: insert_before goes above them, delete takes
;;;;                 them, the file header is no form's (end to end through
;;;;                 the editors when loaded; the rule's unit pins are
;;;;                 cl-mcp's lisp-edit-form-owned-comments).
;;;;   CD1c arms     the lossless DOM holds a #+/#- feature and BOTH its arms
;;;;                 (nested ones too), never evaluated against *FEATURES*;
;;;;                 FORM-ADDRESS:NAME-MATCHES reaches a definer in either arm;
;;;;                 end to end, the excluded arm is patched and an edit that
;;;;                 breaks it (or an excluded sub-arm) is refused.
;;;; Needs the form-address system (the gate loads it before this suite).

(defpackage #:lossless-edit-tests
  (:use #:cl)
  (:local-nicknames (#:le #:lossless-edit))
  (:export #:run #:run-cd1 #:run-cd1b #:run-cd1c #:run-cd2 #:run-cd3 #:law-census))

(in-package #:lossless-edit-tests)

(defvar *failures* '())

(defmacro cell (label form)
  "One pin: FORM true passes; NIL or a signal fails it, alone."
  `(handler-case (if ,form t (progn (push (list ,label :false) *failures*) nil))
     (error (e) (push (list ,label (princ-to-string e)) *failures*) nil)))

;;; ---------------------------------------------------------------------------
;;; CD1 — nesting-change refusal

(defparameter +scan+ "(defun scan (limit)
  (let ((pos 0))
    (loop while (< pos limit)
          do (incf pos))
    pos))")

(defparameter +scan-incf-out+ "(defun scan (limit)
  (let ((pos 0))
    (loop while (< pos limit)
          do)
    (incf pos)
    pos))")

(defun substitute-string (s old new)
  "S with every OLD replaced by NEW."
  (let ((i (search old s)))
    (if i
        (concatenate 'string (subseq s 0 i) new (substitute-string (subseq s (+ i (length old))) old new))
        s)))

(defun %editors-p ()
  "True when ai-interact-mcp's editors can run: its own copy of cl-mcp's is
   loaded with it; a server from before the copy loads cl-mcp's on demand
   (ENSURE-EDITORS)."
  (and (find-package "AI-INTERACT-MCP")
       (let ((ensure (find-symbol "ENSURE-EDITORS" "AI-INTERACT-MCP")))
         (if (and ensure (fboundp ensure))
             (funcall ensure)
             (find-package "AI-INTERACT-MCP/CL-MCP/LISP-EDIT-FORM-CORE")))
       t))

(defun %patch-file (text form-name old new &key allow (type "defun"))
  "TEXT written to a fresh file, patched through ai-interact-mcp's
   lisp-patch-form with this file's check registered: (values SUMMARY-OR-ERROR
   TEXT-AFTER)."
  (let* ((dir (uiop:ensure-directory-pathname
               (format nil "~a/afl-cd-nesting-~d/"
                       (string-right-trim "/" (namestring (uiop:temporary-directory))) (random 1000000))))
         (file (merge-pathnames "n.lisp" dir)))
    (ensure-directories-exist dir)
    (unwind-protect
         (progn
           (with-open-file (o file :direction :output :if-exists :supersede) (write-string text o))
           (values (progv (list (find-symbol "*STRUCTURE-CHECK*" "AI-INTERACT-MCP"))
                       (list 'le:structure-check)
                     (handler-case
                         (funcall (find-symbol "EXECUTE-LISP-PATCH-FORM" "AI-INTERACT-MCP")
                                  :file-path (namestring file) :form-type type :form-name form-name
                                  :old-text old :new-text new :allow-restructure allow)
                       (error (e) (format nil "ERROR ~a" e))))
                   (uiop:read-file-string file)))
      (uiop:delete-directory-tree dir :validate t))))

(defun run-cd1 ()
  "CD1's cells: (values pass fail failures)."
  (let ((*failures* '()) (pass 0) (n 0))
    (flet ((c (ok) (incf n) (when ok (incf pass))))
      ;; the measured case: (incf pos) moved out of the loop into the let
      (c (cell "CD1 incf out of loop: a nesting change, named in XPath terms"
               (equal (le:structure-check nil +scan+ +scan-incf-out+)
                      "call[@name='INCF'] moved from defun[@name='SCAN']/body/let/body/loop to defun[@name='SCAN']/body/let/body")))
      ;; top-level twin: the same move in a form that is only the loop
      (c (cell "CD1 top-level twin: a call moved out of a top-level loop"
               (equal (le:structure-check nil "(loop while (go-on) do (step))" "(loop while (go-on) do) (step)")
                      "call[@name='STEP'] moved from loop to file")))
      (c (cell "CD1 a text change inside a string: no nesting change"
               (null (le:structure-check nil "(defun g () \"hello world\")" "(defun g () \"hello (there) world\")"))))
      (c (cell "CD1 a text change inside a symbol: no nesting change"
               (null (le:structure-check nil +scan+ (substitute-string +scan+ "limit" "bound")))))
      (c (cell "CD1 a renamed operator with an added argument: no nesting change"
               (null (le:structure-check nil "(defun g (x) (foo x))" "(defun g (x) (bar x 1))"))))
      (c (cell "CD1 an inserted subform: no nesting change"
               (null (le:structure-check nil "(defun g (x) (foo x))" "(defun g (x) (print x) (foo x))"))))
      (c (cell "CD1 a deleted subform: no nesting change"
               (null (le:structure-check nil "(defun g (x) (foo x) (baz))" "(defun g (x) (baz))"))))
      (c (cell "CD1 a wrap is a nesting change"
               (equal (le:structure-check nil "(defun g (x) (foo x) (baz))" "(defun g (x) (progn (foo x)) (baz))")
                      "call[@name='FOO'] moved from defun[@name='G']/body to defun[@name='G']/body/progn")))
      ;; end to end through the editor, when it is loaded
      (if (not (%editors-p))
          (format t "~&  [lossless-edit CD1] editors not loaded: end-to-end cells skipped~%")
          (let ((file-text (format nil "~A~%~%(defun greet () \"hello world\")~%" +scan+)))
            (multiple-value-bind (summary after)
                (%patch-file file-text "scan" "do (incf pos))
    pos))" "do)
    (incf pos)
    pos))")
              (c (cell "CD1 editor: the incf move is REFUSED, the move named"
                       (and (search "REFUSED" summary)
                            (search "call[@name='INCF'] moved from defun[@name='SCAN']/body/let/body/loop" summary))))
              (c (cell "CD1 editor: … and nothing written" (string= after file-text))))
            (multiple-value-bind (summary after)
                (%patch-file file-text "greet" "hello world" "hello there")
              (c (cell "CD1 editor: a text change inside a string is applied"
                       (and (search "applied" summary) (search "hello there" after)))))
            (multiple-value-bind (summary after)
                (%patch-file file-text "scan" "do (incf pos))
    pos))" "do)
    (incf pos)
    pos))" :allow t)
              (c (cell "CD1 editor: the same move WITH allow-restructure is applied and reported"
                       (and (search "RESTRUCTURE (allowed" summary)
                            (search "call[@name='INCF'] moved" summary)
                            (search "do)" after))))))))
    (format t "~&lossless-edit CD1: ~D/~D~%" pass n)
    (values pass (- n pass) (reverse *failures*))))

(defun %edit-file (text form-name operation &optional content)
  "TEXT written to a fresh file, edited through ai-interact-mcp's
   lisp-edit-form: (values SUMMARY-OR-ERROR TEXT-AFTER)."
  (let* ((dir (uiop:ensure-directory-pathname
               (format nil "~a/afl-cd-owned-~d/"
                       (string-right-trim "/" (namestring (uiop:temporary-directory))) (random 1000000))))
         (file (merge-pathnames "o.lisp" dir)))
    (ensure-directories-exist dir)
    (unwind-protect
         (progn
           (with-open-file (o file :direction :output :if-exists :supersede) (write-string text o))
           (values (handler-case
                       (funcall (find-symbol "EXECUTE-LISP-EDIT-FORM" "AI-INTERACT-MCP")
                                :file-path (namestring file) :form-type "defun" :form-name form-name
                                :operation operation :content content)
                     (error (e) (format nil "ERROR ~a" e)))
                   (uiop:read-file-string file)))
      (uiop:delete-directory-tree dir :validate t))))

(defparameter +owned+
  ";;;; o.lisp — the file's header, owned by no form

(defun first-form () 1)

;;; A section banner: the comments between the previous form and this one,
;;; blank lines included, are this one's.

;; Explains TARGET (a blank line follows, as above heddle's +LINE-START-TRIES+).

(defun target () :t)
"
  "CD1b's file: a header, a first form, and a target that owns a banner and
   an explanatory comment, each separated from it by a blank line.")

(defun run-cd1b ()
  "CD1b's cells, end to end through the editors when they are loaded (the
   ownership rule is the editors', %OWNED-COMMENT-START, copied from cl-mcp;
   its unit pins are cl-mcp's lisp-edit-form-owned-comments): (values pass fail
   failures)."
  (let ((*failures* '()) (pass 0) (n 0))
    (flet ((c (ok) (incf n) (when ok (incf pass))))
      (if (not (%editors-p))
          (format t "~&  [lossless-edit CD1b] editors not loaded: end-to-end cells skipped~%")
          (progn
            (multiple-value-bind (summary after) (%edit-file +owned+ "target" "insert_before" "(defun new-form () 0)")
              (declare (ignore summary))
              (c (cell "CD1b insert_before goes above the owned comments; they stay on their form"
                       (and (search (format nil "(defun new-form () 0)~%~%;;; A section banner") after)
                            (search (format nil "(a blank line follows, as above heddle's +LINE-START-TRIES+).~%~%(defun target () :t)") after)))))
            (multiple-value-bind (summary after) (%edit-file +owned+ "target" "delete")
              (declare (ignore summary))
              (c (cell "CD1b delete takes the owned comments with the form"
                       (and (not (search "Explains TARGET" after)) (not (search "section banner" after))
                            (search "(defun first-form () 1)" after)))))
            ;; top-level twin: the first form, whose only predecessor is the header
            (multiple-value-bind (summary after) (%edit-file +owned+ "first-form" "insert_before" "(defun zeroth () 0)")
              (declare (ignore summary))
              (c (cell "CD1b the file header before the FIRST form is not owned: insert_before goes below it"
                       (and (eql 0 (search ";;;; o.lisp" after))
                            (search (format nil "(defun zeroth () 0)~%~%(defun first-form () 1)") after)))))
            (multiple-value-bind (summary after) (%edit-file +owned+ "first-form" "delete")
              (declare (ignore summary))
              (c (cell "CD1b deleting the first form leaves the file header"
                       (and (eql 0 (search ";;;; o.lisp" after)) (not (search "first-form" after)))))))))
    (format t "~&lossless-edit CD1b: ~D/~D~%" pass n)
    (values pass (- n pass) (reverse *failures*))))

(defun cd-query (node xpath)
  "XPATH over NODE, a lossless code DOM: the code-query answer as it comes."
  (cl-xml-vocabularies/code-dom:code-query node xpath))

(defparameter +arms+
  "(in-package :cl-user)

#+sbcl
(defvar *pair* (list :here #+ccl :ccl-only))

#-sbcl
(defvar *pair* (list :elsewhere))
"
  "CD1c's file: a #+/#- pair of top-level arms, the #+ arm holding a #+ccl
   sub-arm. On SBCL the #- arm and the sub-arm are the ones READ skips.")

(defun run-cd1c ()
  "CD1c's cells: the lossless DOM holds a feature expression and BOTH its
   arms, never evaluated against *FEATURES*; the editors' name resolver
   reaches a definer in either arm; and, when the editors are loaded, the
   excluded arm is patched and an edit that breaks it refused. (values pass
   fail failures)."
  (let ((*failures* '()) (pass 0) (n 0)
        (fnode (le:text-dom +arms+)))
    (flet ((c (ok) (incf n) (when ok (incf pass)))
           (q (xpath) (cd-query fnode xpath)))
      (c (cell "CD1c the DOM holds both top-level arms, each a feature over its defvar"
               (equal (q "for $f in feature return string($f/@polarity) || ' ' || string($f/@expression) || ' ' || string($f/defvar/@name)")
                      '("+ sbcl *PAIR*" "- sbcl *PAIR*"))))
      (c (cell "CD1c … the same with :sbcl removed from *FEATURES* (never evaluated against them)"
               (let ((*features* (remove :sbcl *features*)))
                 (equal (cd-query (le:text-dom +arms+) "count(feature/defvar)") 2))))
      (c (cell "CD1c the DOM holds the nested #+ccl sub-arm inside the #+sbcl arm"
               (equal (q "string(feature[@polarity='+']//feature/@expression)") "ccl")))
      (c (cell "CD1c the editors' name resolver reaches the definer in each arm"
               (= 2 (length (form-address:name-matches fnode "defvar" "*pair*")))))
      (if (not (%editors-p))
          (format t "~&  [lossless-edit CD1c] editors not loaded: end-to-end cells skipped~%")
          (progn
            (multiple-value-bind (summary after)
                (%patch-file +arms+ "*pair*[1]" ":elsewhere" ":somewhere-else" :type "defvar")
              (c (cell "CD1c editor: the #- arm (excluded on SBCL) is patched"
                       (and (search "applied" summary)
                            (search (format nil "#-sbcl~%(defvar *pair* (list :somewhere-else))") after)))))
            (multiple-value-bind (summary after)
                (%patch-file +arms+ "*pair*[1]" ":elsewhere" "x:y:z" :type "defvar")
              (c (cell "CD1c editor: an edit that breaks the excluded arm is refused, nothing written"
                       (and (search "does not read" summary) (string= after +arms+)))))
            ;; nested twin: the excluded sub-arm of the included arm
            (multiple-value-bind (summary after)
                (%patch-file +arms+ "*pair*[0]" ":ccl-only" "x:y:z" :type "defvar")
              (c (cell "CD1c editor: an edit that breaks the excluded #+ccl SUB-arm is refused"
                       (and (search "does not read" summary) (string= after +arms+))))))))
    (format t "~&lossless-edit CD1c: ~D/~D~%" pass n)
    (values pass (- n pass) (reverse *failures*))))

(defun run-cd2 ()
  "CD2's cells on inline text modelled on the measured files — cl-xml's
   src/fn/regex.lisp (a package-qualified, bar-quoted defun) and heddle's
   src/unicode.lisp (three char-node-charset methods): FORM-ADDRESS's names
   as written, the method by its specializer form and as lisp-outline
   prints it. (values pass fail failures)."
  (let ((*failures* '()) (pass 0) (n 0)
        (regex (le:text-dom "(in-package #:cl-xml-vocabularies/fn)

(defun fn:|matches| (input pattern &optional flags) (list input pattern flags))

(defun fn:|replace| (input pattern replacement &optional flags)
  (list input pattern replacement flags))
"))
        (unicode (le:text-dom "(in-package #:heddle)

(defmethod char-node-charset ((node rx-property) case-insensitive) :property)

(defmethod char-node-charset ((node rx-shorthand) case-insensitive) :shorthand)

(defmethod char-node-charset ((node rx-xml-class) case-insensitive) :xml-class)
")))
    (flet ((c (ok) (incf n) (when ok (incf pass)))
           (only (file type name)
             (let ((m (form-address:name-matches file type name)))
               (and (= 1 (length m)) (cd-query (first m) "string(.)")))))
      (c (cell "CD2 a package-qualified, bar-quoted defun: fn:|matches|"
               (search "(defun fn:|matches|" (only regex "defun" "fn:|matches|"))))
      (c (cell "CD2 … the bar-quoted name alone: |matches|"
               (search "(defun fn:|matches|" (only regex "defun" "|matches|"))))
      (c (cell "CD2 a method by its specializer form"
               (search ":shorthand" (only unicode "defmethod" "char-node-charset ((node rx-shorthand) case-insensitive)"))))
      (c (cell "CD2 a method as lisp-outline prints it"
               (search ":property" (only unicode "defmethod" "(char-node-charset (node rx-property) case-insensitive)"))))
      ;; twin: the outline form of a method with no other parameter
      (c (cell "CD2 … the outline form names one method, not the three"
               (search ":xml-class" (only unicode "defmethod" "(char-node-charset (node rx-xml-class) case-insensitive)")))))
    (format t "~&lossless-edit CD2: ~D/~D~%" pass n)
    (values pass (- n pass) (reverse *failures*))))

(defun %lexical-spans (text)
  "Every lexical node's (START . END) in TEXT, in an EQUAL hash table."
  (let ((h (make-hash-table :test 'equal)))
    (labels ((walk (n)
               (setf (gethash (cons (cl-xml-vocabularies/source-parse:node-start n)
                                    (cl-xml-vocabularies/source-parse:node-end n))
                              h)
                     t)
               (mapc #'walk (cl-xml-vocabularies/source-parse:node-children n))))
      (mapc #'walk (cl-xml-vocabularies/source-parse:source-forms
                    (cl-xml-vocabularies/source-parse:parse-source text))))
    h))

(defun law-census (files &key (sample t) parity)
  "CD3's law over FILES, with no editor: (:files :elements :tops :edits
   :failures). For every element, its RAW-SPAN (when it is one form) is
   exactly a lexical node's span; for every top-level element, what it owns
   above its tokens (OWNED-START) is only whitespace and comments — and,
   with PARITY (the editors loaded), where their %OWNED-COMMENT-START puts it;
   for the first, middle and last top-level forms of each file (every form
   unless SAMPLE), and the first call inside each: EDIT-TEXT replacing it
   with its own text is byte-identical, and replacing it with a marker
   changes ONLY its span — the bytes outside it are the file's."
  (let ((nfiles 0) (elements 0) (tops 0) (edits 0) (failures '())
        (owned-fn (and parity
                       (some (lambda (p) (and (find-package p) (find-symbol "%OWNED-COMMENT-START" p)))
                             '("AI-INTERACT-MCP/CL-MCP/LISP-EDIT-FORM-CORE"
                               "CL-MCP/SRC/LISP-EDIT-FORM-CORE")))))
    (flet ((fail (&rest what) (push what failures)))
      (dolist (file files)
        (let* ((text (uiop:read-file-string file :external-format :utf-8))
               (fnode (handler-bind ((warning #'muffle-warning)) (le:text-dom text)))
               (spans (%lexical-spans text))
               (rel (file-namestring file))
               (kids (cl-xml-vocabularies/code-dom:node-children fnode)))
          (incf nfiles)
          (labels ((walk (n)
                     (incf elements)
                     (multiple-value-bind (rs re) (le:raw-span text n)
                       (when (and rs (< rs re)
                                  (= 1 (count-if-not
                                        (lambda (x) (member (cl-xml-vocabularies/source-parse:node-kind x)
                                                            '(:comment :block-comment)))
                                        (cl-xml-vocabularies/source-parse:source-forms
                                         (cl-xml-vocabularies/source-parse:parse-source (subseq text rs re)))))
                                  (not (gethash (cons rs re) spans)))
                         (fail :span rel rs re (cl-xml-vocabularies/code-dom:node-tag n))))
                     (mapc #'walk (cl-xml-vocabularies/code-dom:node-children n))))
            (mapc #'walk kids))
          (loop for top in kids for k from 1
                for prev = nil then prev-top for prev-top = top
                do (incf tops)
                   (multiple-value-bind (rs re) (le:raw-span text top)
                     (let ((os (le:owned-start text fnode top)))
                       (unless (= (cl-xml-vocabularies/code-dom::%trivia-end text os rs) rs)
                         (fail :owned-not-trivia rel os rs))
                       ;; it begins a line, and only blanks precede its first
                       ;; character there: a comment's own line, or the form's
                       (let ((first (position-if-not (lambda (c) (member c '(#\Space #\Tab))) text
                                                     :start os :end rs)))
                         (unless (and (or (zerop os) (char= (char text (1- os)) #\Newline)
                                          (= os rs))
                                      (or (= os rs) (null first)
                                          (member (char text first) '(#\; #\#))
                                          (= first rs)))
                           (fail :owned-not-a-comment-line rel os rs)))
                       (when owned-fn
                         (let ((theirs (funcall owned-fn text (and prev (nth-value 1 (le:raw-span text prev))) rs)))
                           (unless (= os theirs) (fail :owned-parity rel k os theirs)))))
                     (when (or (not sample) (member k (list 1 (ceiling (length kids) 2) (length kids))))
                       (flet ((edit (op &rest keys)
                                (incf edits)
                                (handler-case (apply #'le:edit-text text op keys)
                                  (error (e) (fail :edit-refused rel k op (princ-to-string e)) nil)))
                              (only-span (new s e what)
                                (unless (and new
                                             (string= text new :end1 s :end2 s)
                                             (string= text new :start1 e :start2 (- (length new) (- (length text) e))))
                                  (fail :outside-span rel k what))))
                         (let ((self (edit :replace :form (format nil "*[~D]" k) :content (subseq text rs re))))
                           (unless (and self (string= self text)) (fail :noop-not-identical rel k)))
                         (only-span (edit :replace :form (format nil "*[~D]" k) :content "(lossless-edit-marker)")
                                    rs re :top)
                         (let ((call (let ((r (cl-xml-vocabularies/code-dom:code-query top "(.//call)[1]")))
                                       (if (listp r) (first r) r))))
                           (when call
                             (multiple-value-bind (cs ce) (le:raw-span text call)
                               (let ((self (edit :replace :form (format nil "*[~D]" k) :node "(.//call)[1]"
                                                 :content (subseq text cs ce))))
                                 (unless (and self (string= self text)) (fail :noop-node-not-identical rel k)))
                               (only-span (edit :replace :form (format nil "*[~D]" k) :node "(.//call)[1]"
                                                :content "(lossless-edit-marker)")
                                          cs ce :node)))))))))))
    (list :files nfiles :elements elements :tops tops :edits edits
          :failures (reverse failures))))

(defparameter +scan-file+
  ";;;; t.lisp — header

(in-package #:cl-user)

;;; A banner.

;; Explains SCAN.
(defun scan (limit)
  ;; count up
  (let ((pos 0))
    (loop while (< pos limit)   ; the loop
          do (incf pos))
    pos))

(defun greet () \"hello\")
"
  "CD3's file: owned comments above SCAN (a banner a blank line away, an
   explanation touching it), comments inside it, a trailing comment.")

(defun %with-scan-file (thunk)
  "THUNK called with a fresh file holding +SCAN-FILE+ and its lossless code
   DOM's file node; the file is removed after."
  (let* ((dir (uiop:ensure-directory-pathname
               (format nil "~a/afl-cd-splice-~d/"
                       (string-right-trim "/" (namestring (uiop:temporary-directory))) (random 1000000))))
         (file (merge-pathnames "t.lisp" dir)))
    (ensure-directories-exist dir)
    (unwind-protect
         (progn
           (with-open-file (o file :direction :output :if-exists :supersede :external-format :utf-8)
             (write-string +scan-file+ o))
           (funcall thunk file (cl-xml-vocabularies/code-dom:file-to-dom file)))
      (uiop:delete-directory-tree dir :validate t))))

(defun run-cd3 (&key (census t))
  "CD3's cells: the span editor (EDIT-TEXT) on +SCAN-FILE+, each output
   written out literally as the file's text with one span replaced; the
   code DOM's edit primitives writing the same (CODE-EDIT-FILE, splice.lisp)
   and falling back to a reprint after a change no splice describes; and,
   with CENSUS, the law over every src file (LAW-CENSUS, a floor of 300
   files). (values pass fail failures)."
  (let ((*failures* '()) (pass 0) (n 0)
        (f +scan-file+)
        (cd-pkg "CL-XML-VOCABULARIES/CODE-DOM"))
    (labels ((c (ok) (incf n) (when ok (incf pass)))
             (edit (op &rest keys) (apply #'le:edit-text f op keys))
             (sub (old new) (substitute-string f old new))
             (cd (name &rest args) (apply (find-symbol name cd-pkg) args))
             (q (node xpath) (let ((r (cd "CODE-QUERY" node xpath))) (if (listp r) (first r) r)))
             (written (file) (uiop:read-file-string file :external-format :utf-8))
             ;; a new form's symbols as the file's package (CL-USER) reads them
             (in-user (s) (let ((*package* (find-package :cl-user))) (read-from-string s))))
      ;; ---- the span editor
      (c (cell "CD3 replace a node inside a form: only its span changes"
               (string= (edit :replace :form-type "defun" :form-name "scan" :node ".//call[@name='INCF']"
                              :content "(incf pos 2)")
                        (sub "(incf pos)" "(incf pos 2)"))))
      (c (cell "CD3 … addressed RELATIVE to the form's rev-uri identity: function(cl-user::scan)"
               (string= (edit :replace :form "function(cl-user::scan)" :node ".//call[@name='INCF']"
                              :content "(incf pos 2)")
                        (sub "(incf pos)" "(incf pos 2)"))))
      (c (cell "CD3 replace-in inside a node"
               (string= (edit :replace-in :form-type "defun" :form-name "scan" :node "body/let"
                              :old-text "(pos 0)" :new-text "(pos 1)")
                        (sub "(pos 0)" "(pos 1)"))))
      (c (cell "CD3 insert before a node that begins its line: a line of its own, lined up"
               (string= (edit :insert-before :form-type "defun" :form-name "scan" :node "body/let/body/loop"
                              :content "(print :start)")
                        (sub (format nil "(let ((pos 0))~%    (loop") (format nil "(let ((pos 0))~%    (print :start)~%    (loop")))))
      (c (cell "CD3 delete a node alone on its lines: the lines go, its trailing comment with them"
               (string= (edit :delete :form-type "defun" :form-name "scan" :node "body/let/body/loop")
                        (sub (format nil "    (loop while (< pos limit)   ; the loop~%          do (incf pos))~%") ""))))
      (c (cell "CD3 insert before a top-level form: above the comments it owns"
               (string= (edit :insert-before :form-type "defun" :form-name "scan" :content "(defun new () 0)")
                        (sub ";;; A banner." (format nil "(defun new () 0)~%~%;;; A banner.")))))
      (c (cell "CD3 delete a top-level form: its owned comments and the gap after it go"
               (string= (edit :delete :form-type "defun" :form-name "scan")
                        (format nil ";;;; t.lisp — header~%~%(in-package #:cl-user)~%~%(defun greet () \"hello\")~%"))))
      (c (cell "CD3 … its twin, the last form, which owns nothing"
               (string= (edit :delete :form-type "defun" :form-name "greet")
                        (sub (format nil "~%~%(defun greet () \"hello\")~%") (format nil "~%~%")))))
      (c (cell "CD3 a replace-in that moves a delimiter is refused"
               (handler-case (progn (edit :replace-in :form-type "defun" :form-name "scan"
                                          :old-text "do (incf pos))" :new-text "do) (incf pos)")
                                    nil)
                 (error (e) (search "NESTING" (princ-to-string e))))))
      (c (cell "CD3 an edit that leaves an unbalanced delimiter is refused"
               (handler-case (progn (edit :replace :form-type "defun" :form-name "greet" :node "body/string"
                                          :content "\"oops") nil)
                 (error (e) (search "damaged" (princ-to-string e))))))
      ;; ---- the code DOM's edit primitives, through CODE-EDIT-FILE
      (%with-scan-file
       (lambda (file fnode)
         (cd "CODE-REPLACE" (q fnode "//call[@name='INCF']") (in-user "(incf pos 2)"))
         (cd "CODE-EDIT-FILE" fnode)
         (c (cell "CD3 code-replace + code-edit-file: the file's text, only the call's span replaced"
                  (string= (written file) (sub "(incf pos)" "(incf pos 2)"))))))
      (%with-scan-file
       (lambda (file fnode)
         (cd "CODE-INSERT-BEFORE" (q fnode "defun[@name='SCAN']") (in-user "(defun new () 0)"))
         (cd "CODE-EDIT-FILE" fnode)
         (c (cell "CD3 code-insert-before a top-level defun: above its owned comments"
                  (string= (written file) (sub ";;; A banner." (format nil "(defun new () 0)~%~%;;; A banner.")))))))
      (%with-scan-file
       (lambda (file fnode)
         (cd "CODE-DELETE" (q fnode "//loop"))
         (cd "CODE-EDIT-FILE" fnode)
         (c (cell "CD3 code-delete a sub-form alone on its lines: its lines go, nothing else"
                  (string= (written file)
                           (sub (format nil "    (loop while (< pos limit)   ; the loop~%          do (incf pos))~%") ""))))))
      (%with-scan-file
       (lambda (file fnode)
         (let* ((let-node (q fnode "//let"))
                (raw (multiple-value-bind (s e) (cd "NODE-RAW-SPAN" let-node) (subseq f s e))))
           (cd "CODE-WRAP" let-node (in-user "(progn placeholder)"))
           (cd "CODE-EDIT-FILE" fnode)
           (c (cell "CD3 code-wrap: the wrapper round the form's OWN text, its inner comment kept"
                    (string= (written file) (sub raw (format nil "(progn ~A)" raw))))))))
      (%with-scan-file
       (lambda (file fnode)
         (let ((made (cd "CODE-REPLACE" (q fnode "//call[@name='INCF']") (in-user "(incf pos (step))"))))
           ;; an edit inside the node the first one made (it has no span)
           (cd "CODE-REPLACE" (q made ".//call[@name='STEP']") (in-user "(next-step)"))
           (cd "CODE-EDIT-FILE" fnode)
           (c (cell "CD3 an edit inside what an earlier edit made is in the text"
                    (string= (written file) (sub "(incf pos)" "(incf pos (next-step))")))))))
      (%with-scan-file
       (lambda (file fnode)
         (declare (ignore file))
         (let ((body (q fnode "//let/body")))
           ;; a recorded edit, then a change no primitive recorded, as
           ;; code-gather makes: the splices would write the first, not it
           (cd "CODE-REPLACE" (q fnode "//call[@name='INCF']") (in-user "(incf pos 2)"))
           (setf (cl-xml-vocabularies/code-dom:node-children body)
                 (reverse (cl-xml-vocabularies/code-dom:node-children body)))
           (c (cell "CD3 a change no splice describes sends the file back to a whole reprint"
                    (null (cd "FILE-SPLICED-TEXT" fnode)))))))
      (%with-scan-file
       (lambda (file fnode)
         (cd "CODE-EDIT-FILE" fnode)
         (c (cell "CD3 no edit: code-edit-file writes the file byte for byte" (string= (written file) f)))))
      ;; ---- the editors as a thin front end (ai-interact-mcp's *NODE-EDITOR*)
      (when (%editors-p)
        (flet ((front (fn &rest keys)
                 (%with-scan-file
                  (lambda (file fnode)
                    (declare (ignore fnode))
                    (values (handler-case
                                (progv (list (find-symbol "*NODE-EDITOR*" "AI-INTERACT-MCP"))
                                    (list 'le:editor-node-edit)
                                  (apply (find-symbol fn "AI-INTERACT-MCP") :file-path (namestring file) keys))
                              (error (e) (format nil "ERROR ~a" e)))
                            (written file))))))
          (multiple-value-bind (summary after)
              (front "EXECUTE-LISP-EDIT-FORM" :form-type "defun" :form-name "scan" :operation "replace"
                     :node ".//call[@name='INCF']" :content "(incf pos 2)")
            (c (cell "CD3 editor: lisp-edit-form with a node replaces only that span"
                     (and (search "applied" summary) (string= after (sub "(incf pos)" "(incf pos 2)"))))))
          (multiple-value-bind (summary after)
              (front "EXECUTE-LISP-PATCH-FORM" :address "function(cl-user::scan)" :node "body/let"
                     :old-text "(pos 0)" :new-text "(pos 1)")
            (c (cell "CD3 editor: lisp-patch-form with a pointer and a node"
                     (and (search "applied" summary) (string= after (sub "(pos 0)" "(pos 1)"))))))
          (multiple-value-bind (summary after)
              (front "EXECUTE-LISP-EDIT-FORM" :form-type "defun" :form-name "scan" :operation "replace"
                     :node ".//call[@name='INCF']" :content "(incf pos x:y:z)")
            (c (cell "CD3 editor: a node edit that does not read is refused, nothing written"
                     (and (search "does not read" summary) (string= after f)))))))
      ;; ---- the law, over every src file
      (when census
        (let* ((files (directory (merge-pathnames "src/**/*.lisp" (asdf:system-source-directory :cl-xml-vocabularies))))
               (r (law-census files)))
          (c (cell "CD3 law over src: >= 300 files, every raw span a lexical node's, owned comments only trivia on their own lines, no-op edits byte-identical, marker edits only in their span"
                   (and (>= (getf r :files) 300) (null (getf r :failures))))))))
    (format t "~&lossless-edit CD3: ~D/~D~%" pass n)
    (values pass (- n pass) (reverse *failures*))))

(defun run ()
  "Every item's suite, in queue order: (:pass P :fail F :skip 0 :failures
   ((LABEL DETAIL) ...)), the gate's shape."
  (let ((pass 0) (fail 0) (failures '()))
    (dolist (suite '(run-cd1 run-cd1b run-cd1c run-cd2 run-cd3))
      (multiple-value-bind (p f fs) (funcall suite)
        (incf pass p) (incf fail f) (setf failures (append failures fs))))
    (list :pass pass :fail fail :skip 0 :failures failures)))
