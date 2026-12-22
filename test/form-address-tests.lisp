;;;; form-address-tests.lisp — the structure editors' NAMES for top-level
;;;; forms, read through the lossless code DOM (tools/form-address.lisp,
;;;; FORM-ADDRESS:NAME-MATCHES). Narrative editor-form-names-2026-10.
;;;;
;;;; cl-mcp's own matcher compares printed strings: SYMBOL-NAMEs, and a
;;;; method's lambda list PRIN1'd outside the file's package. So
;;;; `closer-mop:compute-effective-slot-definition ((class xsd-complex-class)
;;;; name direct-slots)' named nothing in src/xsd/mop.lisp (2026-10-06).
;;;; NAME-MATCHES reads a name as the code DOM names a definition.
;;;;
;;;; CELLS
;;;;   F1 census     every top-level form of src/**/*.lisp with a name,
;;;;                 addressed by its head and its name AS WRITTEN (with a
;;;;                 method's qualifiers and lambda list as written), is
;;;;                 among the matches; a method so addressed matches ONLY
;;;;                 itself
;;;;   F2 qualified  the same forms, the name prefixed with the file's
;;;;                 package when the source writes none, still match
;;;;   F3 mop.lisp   the named cases, with known-bad controls: a package
;;;;                 that is not the source's, a qualifier the method does
;;;;                 not have, a bare name shared by three methods
;;;;   F4 census     each definer's offset is its own `(' and head, past
;;;;                 the comments its span includes
;;;;   F5 census     the same for EVERY top-level form (calls too, and a
;;;;                 #+/#- feature form at its #): what an XPath can reach
;;;;   F6 XPath      XPATH-FORMS over the lossless DOM: the documented
;;;;                 example, heads and qualifiers, an owned comment, and the
;;;;                 refusals (a comment between forms, the file, a value)
;;;;   F7 end to end  the review of 2026-11-18's cells (internal record of 2026-11-18): an
;;;;                 address or a name on a fixture file reaches ONE form or
;;;;                 is refused — a pointer naming several definitions, an
;;;;                 XPath `pkg::sym' — at the resolvers' code-DOM half
;;;;                 always, and through the tool's %RESOLVE-TARGET when the
;;;;                 editors are loaded (skipped otherwise)
;;;;   F8 end to end  internal record of 2026-11-18, the same two tiers: a qualifier read with
;;;;                 the reading package's nicknames and in its reader case,
;;;;                 a |barred| name; a name or address the code DOM matches
;;;;                 to nothing REFUSED, never answered by cl-mcp's
;;;;                 SYMBOL-NAME matcher; lisp-intent-edit's subset beside
;;;;                 XPATH-FORMS
;;;;   F9 reading     internal record of 2026-11-19: RESOLVE-NAME on an unread file interns
;;;;                 nothing into the caller's package (:TOOL tier only)
;;;; F1-F6 need no editor (cl-mcp): NAME-MATCHES is the code-DOM half of
;;;; RESOLVE-NAME, and the offset mapping is the editors' own.

(defpackage #:form-address-tests
  (:use #:cl)
  (:local-nicknames (#:cd #:cl-xml-vocabularies/code-dom)
                    (#:fa #:form-address)))

(in-package #:form-address-tests)

(defvar *root* (asdf:system-source-directory :cl-xml-vocabularies))

(defun src-files ()
  (sort (directory (merge-pathnames "src/**/*.lisp" *root*)) #'string< :key #'namestring))

(defun file-node (file)
  (first (cd:node-children (cd:file-document file))))

(defun written-signature (node)
  "NODE's head and its name as the source writes them: the name token
   and, for a method, every token up to and including its lambda list."
  (let* ((tokens (fa::%form-tokens node :limit 8))
         (head (first tokens)))
    (values head
            (if (and head (string-equal (fa::%local-name head) "DEFMETHOD"))
                (format nil "~{~A~^ ~}"
                        (loop for (tk . more) on (rest tokens)
                              for first = t then nil
                              collect tk
                              until (and (not first) (char= (char tk 0) #\())))
                (second tokens)))))

(defun census ()
  "F1, F2 and F4 over every src file's definers (code-DOM elements with a
   @name that are not a <call>, whose @name is their operator):
   (values checked f1-failures f2-failures f4-failures)."
  (let ((checked 0) (f1 '()) (f2 '()) (f4 '()))
    (dolist (file (src-files))
      (let* ((rel (enough-namestring file *root*))
             (text (uiop:read-file-string file :external-format :utf-8))
             (fnode (handler-case (file-node file)
                      (error (e) (push (list rel :no-document (princ-to-string e)) f1) nil))))
        (when fnode
          (let ((pkg (cd:code-query fnode "string((*[lower-case(string(head))='in-package']/*[not(self::head)]/@name)[1])")))
            (dolist (n (let ((r (cd:code-query fnode "*[@name][not(self::call)]")))
                         (if (listp r) r (list r))))
              (multiple-value-bind (head name) (written-signature n)
                (when (and head name)
                  (incf checked)
                  (let* ((type (fa::%local-name head))
                         (matches (fa:name-matches fnode type name)))
                    ;; F1: reached by its own written name; a method by its
                    ;; signature, ONLY itself
                    (cond ((not (member n matches))
                           (push (list rel type name :missed) f1))
                          ((and (string-equal type "DEFMETHOD") (rest matches))
                           (push (list rel type name :matches (length matches)) f1)))
                    ;; F2: an unprefixed name, qualified with the package of
                    ;; the IN-PACKAGE in force where the form stands (the
                    ;; file's first until internal record of 2026-11-18 — one src file has two)
                    (let ((pkg (or (fa::%form-package n fnode) pkg)))
                      (when (and (plusp (length pkg))
                                 (char/= (char name 0) #\()
                                 (null (fa::%prefix (first (fa::%name-tokens name :limit 1)))))
                        (let ((qualified (format nil "~(~A~)::~A" pkg name)))
                          (unless (member n (fa:name-matches fnode type qualified))
                            (push (list rel qualified :missed) f2)))))
                    ;; F4: the offset RESOLVE-NAME hands the editors is the
                    ;; form's own `(' and head, never a leading comment
                    (let ((at (+ (fa::%byte-to-char-offset text (car (cd:node-byte-span n)))
                                 (fa::%form-offset (cd:source-text n)))))
                      (unless (and (< at (length text))
                                   (char= (char text at) #\()
                                   (string-equal head (subseq text (1+ at)
                                                              (min (length text)
                                                                   (+ at 1 (length head))))))
                        (push (list rel type name :offset at
                                    (subseq text at (min (length text) (+ at 30))))
                              f4)))))))))))
    (values checked (nreverse f1) (nreverse f2) (nreverse f4))))

(defun form-census ()
  "F5 over every src file: every top-level ELEMENT of the lossless code DOM
   — calls as well as definers, what an XPath address can reach — has an
   offset (%NODE-CST-START's, before the CST) that is its own `(' and head.
   (values checked failures)."
  (let ((checked 0) (bad '()))
    (dolist (file (src-files))
      (let ((rel (enough-namestring file *root*))
            (text (uiop:read-file-string file :external-format :utf-8))
            (fnode (ignore-errors (file-node file))))
        (when fnode
          (dolist (n (let ((r (cd:code-query fnode "*"))) (if (listp r) r (list r))))
            (incf checked)
            (let* ((at (+ (fa::%byte-to-char-offset text (car (cd:node-byte-span n)))
                          (fa::%form-offset (cd:source-text n))))
                   (head (cd:code-query n "string(head)")))
              ;; a <feature> element (#+x form / #-x form) begins at its #
              ;; — and one the editors' reader suppresses has no CST node at
              ;; all, which RESOLVE-XPATH refuses (src/xsd/dom-to-clos.lisp's
              ;; #-(or sbcl ccl) defvar)
              (unless (and (< at (length text))
                           (if (string= (cd:node-tag n) "feature")
                               (and (< (1+ at) (length text))
                                    (char= (char text at) #\#)
                                    (member (char text (1+ at)) '(#\+ #\-)))
                               (and (char= (char text at) #\()
                                    (or (string= head "")
                                        (string-equal head (subseq text (1+ at)
                                                                   (min (length text)
                                                                        (+ at 1 (length head)))))))))
                (push (list rel head :offset at
                            (subseq text at (min (length text) (+ at 30))))
                      bad)))))))
    (values checked (nreverse bad))))

(defun mop-cells ()
  "F3: (label expected actual) rows on src/xsd/mop.lisp, an actual being the
   number of matches."
  (let ((f (file-node (merge-pathnames "src/xsd/mop.lisp" *root*))))
    (flet ((n (type name) (length (fa:name-matches f type name))))
      (list
       (list "qualified name + lambda list (the 2026-10-06 refusal)" 1
             (n "defmethod" "closer-mop:compute-effective-slot-definition ((class xsd-complex-class) name direct-slots)"))
       (list "the same, unprefixed" 1
             (n "defmethod" "compute-effective-slot-definition ((class xsd-complex-class) name direct-slots)"))
       (list "a prefix naming another package (known-bad)" 0
             (n "defmethod" "cl-xml-vocabularies/xsd::compute-effective-slot-definition"))
       (list "a bare name three methods share" 3 (n "defmethod" "validate-superclass"))
       (list "specializers select one of the three" 1
             (n "defmethod" "validate-superclass ((class standard-class) (super xsd-complex-class))"))
       (list "a qualifier the method has" 1
             (n "defmethod" "shared-initialize :after ((instance standard-object) slot-names &rest initargs)"))
       (list "a qualifier it does not have (known-bad)" 0 (n "defmethod" "shared-initialize :before"))
       (list "a setf method by its qualified name" 1
             (n "defmethod" "(setf closer-mop:slot-value-using-class)"))
       (list "a defun is no defmethod (known-bad)" 0
             (n "defmethod" "compile-slot-effective-validator"))
       (list "a defun by name" 1 (n "defun" "compile-slot-effective-validator"))
       (list "a package-qualified form-type" 1 (n "cl:defun" "compile-slot-effective-validator"))
       (list "a call is named by no operator (known-bad: its @name IS the operator)" 0
             (n "in-package" "in-package"))))))

(defun xpath-cells ()
  "F6: (label expected actual) rows for XPATH-FORMS over the lossless code
   DOM — what an XPath address reaches, as each form's head (or @name), or
   WHICH refusal: :NOT-A-NODE, :THE-FILE, :BETWEEN-FORMS."
  (flet ((reach (rel address &optional (what "string(head)"))
           (handler-case
               (mapcar (lambda (n) (cd:code-query n what))
                       (fa:xpath-forms (file-node (merge-pathnames rel *root*)) address))
             (error (e)
               (let ((m (princ-to-string e)))
                 (cond ((search "not a node" m) :not-a-node)
                       ((search "the file itself" m) :the-file)
                       ((search "between forms" m) :between-forms)
                       (t (list :refused m))))))))
    (list
     (list "the documented example: the dolist holding the call" '("dolist")
           (reach "src/xquery/eval.lisp" "dolist[.//call[@name='REGISTER-IR-EXTENSION']]"))
     (list "a node DEEP inside a form selects that top-level form" '("dolist")
           (reach "src/xquery/eval.lisp" ".//call[@name='REGISTER-IR-EXTENSION'][ancestor::dolist]"))
     (list "an owned comment, selected itself, selects its form" '("define-validation-rule")
           (reach "src/xslt/validate.lisp" "(.//comment()[contains(., 'XTSE0010, grounded')])[1]"))
     (list "a head and a qualifier: the :after method" '("defmethod")
           (reach "src/xsd/mop.lisp" "*[head='defmethod'][@qualifiers='AFTER']"))
     (list "every defmethod, in SOURCE order"
           '("VALIDATE-SUPERCLASS" "VALIDATE-SUPERCLASS" "VALIDATE-SUPERCLASS"
             "DIRECT-SLOT-DEFINITION-CLASS" "EFFECTIVE-SLOT-DEFINITION-CLASS"
             "COMPUTE-EFFECTIVE-SLOT-DEFINITION" "(SETF SLOT-VALUE-USING-CLASS)"
             "MAKE-INSTANCE" "SHARED-INITIALIZE")
           (reach "src/xsd/mop.lisp" "defmethod" "string(@name)"))
     (list "a comment the form owns selects the form" '("define-validation-rule")
           (reach "src/xslt/validate.lisp"
                  "(*[comment()[contains(., 'XTSE0010, grounded')]])[1]"))
     (list "a comment between forms (known-bad)" :between-forms
           (reach "src/xsd/mop.lisp" "comment()[1]"))
     (list "the file itself (known-bad)" :the-file (reach "src/xsd/mop.lisp" "."))
     (list "a value, not a node (known-bad)" :not-a-node (reach "src/xsd/mop.lisp" "count(*)"))
     (list "nothing" nil (reach "src/xsd/mop.lisp" "nothing-here")))))

;;; ---------------------------------------------------------------------------
;;; F7 — end to end (internal record of 2026-11-18; review editor-addressing 2026-11-18 §4): an
;;; address, a name, on a fixture file, through the resolvers, to the form
;;; reached — its first line — or (:REFUSED message). Two tiers, one table:
;;; :RESOLVER (always) asks the resolvers' code-DOM / rev-uri half
;;; (%POINTER-FORM-START, XPATH-FORMS, NAME-MATCHES) and maps the answer to
;;; its top-level form; :TOOL (when ai-interact-mcp's editors are loaded)
;;; asks the tool's own %RESOLVE-TARGET with the real resolvers registered,
;;; falling back to cl-mcp's matcher as the tool does.

(defparameter +fixture+
  (format nil " (defpackage #:form-address-fixture (:use #:cl))
 (in-package #:form-address-fixture)

 (defun f (x) x)

 (defun caller () (form-address-fixture::f 1))

 #+sbcl (defun g () 1)
 #-sbcl (defun g () 2)

 (defun d () 1)
 (defun d () 2)

 (eval-when (:compile-toplevel :load-toplevel :execute)
   (defun h () 3))

 (progn
   (defun pr () 6))

 (define-thing (41 \"FLWORExpr\") :body)

 ;; ~C ~C a multibyte comment the target owns
 (defun m () 4)

 (defun k () 0)

 (in-package #:form-address-fixture-2)

 (defun k () 5)
" (code-char 241) (code-char 8364))
  "F7's fixture: a definer, its caller, duplicate definers (#+/#- and a
   redefinition), one inside eval-when and one inside progn, an anonymous
   list-named form, a multibyte comment, and a name under each of two
   IN-PACKAGEs. Each line is indented one space, so no line-based reader of
   this file takes the fixture's definers for its own.")

(defparameter +fixture-unloaded+ " (in-package #:form-address-fixture-unloaded)

 (defun f (x) x)

 (defun caller () (nick::f 1))
"
  "F7's fixture whose package no image has: a PLN qualifier is unresolvable.")

(defparameter +fixture-3+ " (defpackage #:form-address-fixture-3 (:use #:cl)
   (:local-nicknames (#:fx #:form-address-fixture)))
 (in-package #:form-address-fixture-3)

 (defun fx::plnk () 7)

 (defun k3 () 3)

 (defun |camelCase| () 8)
"
  "F8's fixture (internal record of 2026-11-18), read in FORM-ADDRESS-FIXTURE-3, whose
   defpackage gives FORM-ADDRESS-FIXTURE the local nickname FX: a
   definition written with the nickname, one unprefixed, and a |barred|
   name.")

(defun %first-line (text start)
  "TEXT's line from START: the form an answer reached, as a cell names it."
  (subseq text start (or (position #\Newline text :start start) (length text))))

(defun %editors-p ()
  "True when ai-interact-mcp's editors are loaded with their own copy of
   cl-mcp's (the :TOOL tier). This suite does not load them: the suites
   after it in the gate would then see editors present."
  (and (find-package "AI-INTERACT-MCP")
       (find-symbol "%RESOLVE-TARGET" "AI-INTERACT-MCP")
       (find-package "AI-INTERACT-MCP/CL-MCP/CST")
       t))

(defun reach-resolver (file text &key address form-type form-name)
  "The :RESOLVER tier: what ADDRESS (a pointer or an XPath) or FORM-TYPE +
   FORM-NAME reaches in FILE (holding TEXT) through the resolvers' code-DOM
   and rev-uri half — the first line of the top-level form, past the
   comments it owns, :NO-MATCH when a name matches nothing (the tool then
   asks cl-mcp's matcher), or (:REFUSED message)."
  (let ((fnode (file-node file)))
    (labels ((form-start (n)
               (+ (fa::%byte-to-char-offset text (car (cd:node-byte-span n)))
                  (fa::%form-offset (cd:source-text n))))
             (top-at (char)
               (or (find-if (lambda (n)
                              (and (typep n 'cd:code-node)
                                   (<= (fa::%byte-to-char-offset text (car (cd:node-byte-span n))) char)
                                   (< char (fa::%byte-to-char-offset text (cdr (cd:node-byte-span n))))))
                            (cd:node-children fnode))
                   (error "no top-level form holds offset ~D" char)))
             (one (nodes what)
               (case (length nodes)
                 (0 (error "~A selects nothing" what))
                 (1 (%first-line text (form-start (first nodes))))
                 (t (error "~A reaches ~D forms" what (length nodes))))))
      (handler-case
          (let ((parts (and address (fa:pointer-parts address))))
            (cond (parts
                   (let ((start (fa::%pointer-form-start text parts)))
                     (if start
                         (%first-line text (form-start (top-at start)))
                         (error "pointer ~S identifies nothing" address))))
                  (address (one (fa:xpath-forms fnode address) (format nil "address ~S" address)))
                  (t (let ((matches (remove-duplicates
                                     (mapcar (lambda (n) (fa::%top-level-node n fnode))
                                             (fa:name-matches fnode form-type form-name)))))
                       (cond ((null matches) :no-match)
                             ((rest matches)   ; RESOLVE-NAME's refusal, as it words it
                              (error "~D ~A forms are named ~A" (length matches) form-type form-name))
                             (t (one matches form-name)))))))
        (error (e) (list :refused (substitute #\Space #\Newline (princ-to-string e))))))))

(defun reach-tool (file text &key address form-type form-name intent)
  "The :TOOL tier: what the editors' own %RESOLVE-TARGET reaches in FILE
   (holding TEXT) with FORM-ADDRESS's resolvers registered — a NIL start
   handed to cl-mcp's matcher (%EDITORS-NAME-START), as the tool does — its
   first line, or (:REFUSED message). INTENT: lisp-intent-edit's door
   instead (ADDRESS as its XPath, or with INTENT :PATH as its short path; a
   dry run), :NO-REFUSAL when it resolved."
  (flet ((aim (name) (find-symbol name "AI-INTERACT-MCP")))
    (handler-case
        (if intent
            (progn (funcall (aim "EXECUTE-LISP-INTENT-EDIT")
                            :file-path (namestring file)
                            :project-root (namestring (uiop:pathname-directory-pathname file))
                            :operation "set-docstring"
                            (if (eq intent :path) :path :address) address
                            :args '(:docstring "x") :dry-run t)
                   :no-refusal)
            (progv (list (aim "*FORM-ADDRESS-RESOLVER*") (aim "*FORM-NAME-RESOLVER*")
                         (find-symbol "*PROJECT-ROOT*" "AI-INTERACT-MCP/CL-MCP/PROJECT-ROOT"))
                (list 'fa:resolve 'fa:resolve-name (uiop:pathname-directory-pathname file))
              (let ((start (or (funcall (aim "%RESOLVE-TARGET") (namestring file)
                                        form-type form-name address)
                               (funcall (aim "%EDITORS-NAME-START") (namestring file)
                                        form-type form-name))))
                (%first-line text start))))
      (error (e) (list :refused (substitute #\Space #\Newline (princ-to-string e)))))))

(defparameter +e2e-rows+
  '(("E1 function(p::f) reaches the defun" "(defun f (x) x)"
     :address "function(form-address-fixture::f)")
    ("E2 function(p::g), a #+/#- pair: refused, both named" (:refused "identifies 2 definitions")
     :address "function(form-address-fixture::g)")
    ("E2b function(p::d), a redefinition: refused, not the last" (:refused "identifies 2 definitions")
     :address "function(form-address-fixture::d)")
    ("E2c form(defun p::d), a redefinition: refused, not the last" (:refused "identifies 2 definitions")
     :address "form(defun form-address-fixture::d)")
    ("E3 function(p::h) inside eval-when reaches the eval-when"
     "(eval-when (:compile-toplevel :load-toplevel :execute)"
     :address "function(form-address-fixture::h)")
    ;; internal record of 2026-11-18 R-PROGN: refused loudly (`identifies nothing') until then
    ("E3p function(p::pr) inside progn reaches the progn (CLHS 3.2.3.1, as an eval-when)"
     "(progn"
     :address "function(form-address-fixture::pr)")
    ("E4a defun p2::k, under the file's SECOND in-package, reaches that k" "(defun k () 5)"
     :form-type "defun" :form-name "form-address-fixture-2::k")
    ("E4b defun p::k, under the first, reaches that k, not both" "(defun k () 0)"
     :form-type "defun" :form-name "form-address-fixture::k")
    ("E5 XPath *[.//p::f], one caller and the defun: refused, not the caller"
     (:refused "function(form-address-fixture::f)")
     :address "*[.//form-address-fixture::f]")
    ("E5b XPath p::f alone: refused, pointing to the pointer"
     (:refused "function(form-address-fixture::f)")
     :address "form-address-fixture::f")
    ("E6 XPath nick::f where the file's package is not loaded: refused" (:refused "nick")
     :address "*[.//nick::f]" :fixture :unloaded)
    ("E7 form(define-thing (41 \"FLWORExpr\")) rev-uri cannot place: cl-mcp's matcher"
     "(define-thing (41 \"FLWORExpr\") :body)"
     :address "form(define-thing (41 \"FLWORExpr\"))" :tiers (:tool))
    ("E8 defun d by name, two forms: refused, not rescued by cl-mcp's matcher"
     (:refused "2 defun forms") :form-type "defun" :form-name "d")
    ("E9 XPath defun[@name='M'] past a multibyte comment" "(defun m () 4)"
     :address "defun[@name='M']")
    ("E9b function(p::m) past a multibyte comment" "(defun m () 4)"
     :address "function(form-address-fixture::m)")
    ("E10 lisp-intent-edit, XPath p::f: refused (its subset, no resolver)" (:refused "short path")
     :address "form-address-fixture::f" :intent t :tiers (:tool)))
  "F7's cells: (LABEL EXPECTED &key ADDRESS FORM-TYPE FORM-NAME INTENT
   FIXTURE TIERS). EXPECTED is the reached form's first line, :NO-MATCH, or
   (:REFUSED needle), the needle in the message ignoring case. TIERS
   defaults to both; FIXTURE :UNLOADED is +FIXTURE-UNLOADED+.")

(defparameter +f8-rows+
  '(("P1 defun form-address-fixture::plnk, written fx::plnk (fx the reading package's nickname)"
     "(defun fx::plnk () 7)"
     :form-type "defun" :form-name "form-address-fixture::plnk" :fixture :pln)
    ("P2 defun fx::k3 for an unprefixed k3 read in another package: no match"
     :no-match :form-type "defun" :form-name "fx::k3" :fixture :pln :tiers (:resolver))
    ("P2b defun fx::plnk, the nickname as written, reaches it" "(defun fx::plnk () 7)"
     :form-type "defun" :form-name "fx::plnk" :fixture :pln)
    ("P4a defun |camelCase| reaches it" "(defun |camelCase| () 8)"
     :form-type "defun" :form-name "|camelCase|" :fixture :pln)
    ("P4b defun p3::|camelCase| reaches it" "(defun |camelCase| () 8)"
     :form-type "defun" :form-name "form-address-fixture-3::|camelCase|" :fixture :pln)
    ("P4c defun camelcase (CAMELCASE, not |camelCase|): no match"
     :no-match :form-type "defun" :form-name "camelcase" :fixture :pln :tiers (:resolver))
    ("P4c' defun camelcase at the tool: refused, not rescued" (:refused "names no")
     :form-type "defun" :form-name "camelcase" :fixture :pln :tiers (:tool))
    ("P5 defun |form-address-fixture-3|::k3, a lower-case package: no match"
     :no-match :form-type "defun" :form-name "|form-address-fixture-3|::k3" :fixture :pln
     :tiers (:resolver))
    ("P6 function(p3::|camelCase|) reaches it" "(defun |camelCase| () 8)"
     :address "function(form-address-fixture-3::|camelCase|)" :fixture :pln)
    ("N1 form(defun p2::f), no f in p2: refused, not rescued as the name f"
     (:refused "identifies nothing")
     :address "form(defun form-address-fixture-2::f)" :tiers (:tool))
    ("N2 defun p2::f, no f in p2: refused, not rescued" (:refused "names no")
     :form-type "defun" :form-name "form-address-fixture-2::f" :tiers (:tool))
    ("N3 defun nosuch-package::f: refused, not rescued" (:refused "names no")
     :form-type "defun" :form-name "nosuch-package::f" :tiers (:tool))
    ("N4 defun fx::k3 (fx another package than k3's): refused, not rescued" (:refused "names no")
     :form-type "defun" :form-name "fx::k3" :fixture :pln :tiers (:tool))
    ("N6 define-thing (41 \"FLWORExpr\") by name, a head the code DOM names nothing by: cl-mcp's matcher"
     "(define-thing (41 \"FLWORExpr\") :body)"
     :form-type "define-thing" :form-name "(41 \"FLWORExpr\")" :tiers (:tool))
    ("N7 defun nope: refused" (:refused "nope") :form-type "defun" :form-name "nope" :tiers (:tool))
    ("I1 lisp-intent-edit, short path p::f: refused, saying it compares symbol names"
     (:refused "symbol names")
     :address "form-address-fixture::f" :intent :path :tiers (:tool))
    ("I2 lisp-intent-edit, XPath defun[@name='F']: resolves" :no-refusal
     :address "defun[@name='F']" :intent t :tiers (:tool))
    ("I2' XPATH-FORMS, defun[@name='F']: the same form" "(defun f (x) x)"
     :address "defun[@name='F']" :tiers (:resolver))
    ("I3 lisp-intent-edit, XPath //defun[@name='K'], two k's: refused" (:refused "matched 2")
     :address "//defun[@name='K']" :intent t :tiers (:tool))
    ("I3' XPATH-FORMS, //defun[@name='K']: refused" (:refused "reaches 2")
     :address "//defun[@name='K']" :tiers (:resolver)))
  "F8's cells (internal record of 2026-11-18), as +E2E-ROWS+: per-form packages (P: a nickname,
   a |barred| name or qualifier), no rescue of a code-DOM non-match by
   cl-mcp's SYMBOL-NAME matcher (N), and lisp-intent-edit's subset beside
   XPATH-FORMS (I). FIXTURE :PLN is +FIXTURE-3+.")

(defun e2e-cells (&optional (table +e2e-rows+) (group "F7"))
  "F7 (F8 with +F8-ROWS+): (values ROWS SKIPPED), ROWS ((label ok detail)
   ...) for each cell of TABLE in each of its tiers that can run here;
   SKIPPED counts the :TOOL cells of an image without the editors."
  (let ((rows '()) (skipped 0) (editors (%editors-p)))
    ;; the fixture's package is loaded, as a project's is while its files are
    ;; edited: an XPath p::f then resolves, and without the refusal reaches
    ;; the caller (E5) instead of failing on an unknown package
    (unless (find-package "FORM-ADDRESS-FIXTURE")
      (make-package "FORM-ADDRESS-FIXTURE" :use '("COMMON-LISP")))
    ;; F8's, with its nickname fx for FORM-ADDRESS-FIXTURE (+FIXTURE-3+)
    (unless (find-package "FORM-ADDRESS-FIXTURE-3")
      (sb-ext:add-package-local-nickname
       "FX" "FORM-ADDRESS-FIXTURE"
       (make-package "FORM-ADDRESS-FIXTURE-3" :use '("COMMON-LISP"))))
    (dolist (row table)
      (destructuring-bind (label expected &key address form-type form-name intent fixture
                                               (tiers '(:resolver :tool)))
          row
        (let* ((text (case fixture
                       (:unloaded +fixture-unloaded+)
                       (:pln +fixture-3+)
                       (t +fixture+)))
               (dir (uiop:ensure-directory-pathname
                     (format nil "~a/form-address-e2e-~d/"
                             (string-right-trim "/" (namestring (uiop:temporary-directory)))
                             (random 1000000))))
               (file (merge-pathnames "fixture.lisp" dir)))
          (ensure-directories-exist dir)
          (unwind-protect
               (progn
                 (with-open-file (o file :direction :output :if-exists :supersede
                                         :external-format :utf-8)
                   (write-string text o))
                 (dolist (tier tiers)
                   (if (and (eq tier :tool) (not editors))
                       (incf skipped)
                       (let ((got (if (eq tier :tool)
                                      ;; the editors' sandbox compares truenames
                                      ;; (/var/folders -> /private/var/folders)
                                      (reach-tool (truename file) text :address address :form-type form-type
                                                            :form-name form-name :intent intent)
                                      (reach-resolver file text :address address :form-type form-type
                                                                :form-name form-name))))
                         (push (list (format nil "~A ~A [~(~A~)]" group label tier)
                                     (if (and (consp expected) (eq (first expected) :refused))
                                         (and (consp got) (eq (first got) :refused)
                                              (search (second expected) (second got)
                                                      :test #'char-equal)
                                              t)
                                         (equal expected got))
                                     (list :expected expected :got got))
                               rows)))))
            (uiop:delete-directory-tree dir :validate t)))))
    (values (nreverse rows) skipped)))

(defun reading-package-cells ()
  "F9 (internal record of 2026-11-19, decision of 2026-11-18): RESOLVE-NAME, the editors' route, on a
   file the image has not read interns nothing into the caller's package —
   the code DOM's projection and the editors' own reader of the file
   (FILE-EXPRESSIONS) both read in packages of their own. ((label ok
   detail) ...); the :TOOL tier, so NIL without the editors."
  (when (%editors-p)
    (loop for (rel name base) in '(("src/dom/navigator.lisp" "document-order-index" 15)
                                   ("src/code-dom/edit.lisp" "code-query" 6))
          collect (let* ((caller (make-package (symbol-name (gensym "FORM-ADDRESS-0380-CALLER-"))
                                               :use '("COMMON-LISP")))
                         (n (unwind-protect
                                 (progn (let ((*package* caller))
                                          (ignore-errors
                                           (fa:resolve-name (namestring (merge-pathnames rel *root*))
                                                            "defun" name)))
                                        (let ((n 0))
                                          (do-symbols (s caller) (when (eq (symbol-package s) caller) (incf n)))
                                          n))
                              (delete-package caller))))
                    (list (format nil "F9 RESOLVE-NAME on ~A interns nothing into the caller's package (~D at internal record of 2026-11-19's base) [tool]"
                                  rel base)
                          (zerop n) (list :interned n))))))

(defun run ()
  "(:pass P :fail F :skip S :failures ((label detail) ...)), S the F7 and
   F8 :TOOL cells of an image without the editors."
  (let ((pass 0) (fail 0) (skip 0) (failures '()))
    (flet ((cell (label ok detail)
             (if ok
                 (incf pass)
                 (progn (incf fail) (push (list label detail) failures)))))
      (multiple-value-bind (checked f1 f2 f4) (census)
        (cell (format nil "F1 census: ~D definers each reached by its written name" checked)
              (and (plusp checked) (null f1)) (subseq f1 0 (min 10 (length f1))))
        (cell "F2 census: an unprefixed name qualified with the file's package"
              (null f2) (subseq f2 0 (min 10 (length f2))))
        (cell "F4 census: each definer's offset is its own `(' and head, past its comments"
              (null f4) (subseq f4 0 (min 10 (length f4)))))
      (dolist (row (mop-cells))
        (destructuring-bind (label expected actual) row
          (cell (format nil "F3 ~A" label) (eql expected actual)
                (list :expected expected :got actual))))
      (multiple-value-bind (checked bad) (form-census)
        (cell (format nil "F5 census: ~D top-level forms, each offset its own `('" checked)
              (and (plusp checked) (null bad)) (subseq bad 0 (min 10 (length bad)))))
      (dolist (row (xpath-cells))
        (destructuring-bind (label expected actual) row
          (cell (format nil "F6 ~A" label) (equal expected actual)
                (list :expected expected :got actual))))
      (multiple-value-bind (rows skipped) (e2e-cells)
        (setf skip skipped)
        (dolist (row rows) (apply #'cell row)))
      (multiple-value-bind (rows skipped) (e2e-cells +f8-rows+ "F8")
        (incf skip skipped)
        (dolist (row rows) (apply #'cell row)))
      (if (%editors-p)
          (dolist (row (reading-package-cells)) (apply #'cell row))
          (incf skip 2)))
    (list :pass pass :fail fail :skip skip :failures (nreverse failures))))
