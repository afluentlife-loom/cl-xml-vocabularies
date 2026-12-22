;;;; test/rev-uri/tests.lisp — revision URIs (tools/rev-uri.lisp), three ways:
;;;;
;;;;   FIXTURE  a hostile text: every scheme, a Lisp-2 pair, comments that
;;;;            hold definitions, #. that must never evaluate, #+, bars;
;;;;   EXTENTS  the lexical scanner's form extents against the Lisp READER,
;;;;            on real files — the independent oracle, now that no tool READs;
;;;;   HISTORY  this repository's own commits: one identity, two versions;
;;;;            fallback; refusals;
;;;;   FN       the same, through this engine's fn:doc / fn:unparsed-text;
;;;;   AGES     definition-history and definition-ages on a throwaway
;;;;            repository whose commits are known.

;; HARNESS-OS (internal record of 2026-12-15): rm -rf of a scratch repository, read-only git
;; objects too, in Lisp
(eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "../../tools/load-without-reload.lisp" #.(cl:or cl:*compile-file-truename* cl:*load-truename*)))
  (cl:funcall (cl:find-symbol "LOAD-WITHOUT-RELOAD" "LOAD-WITHOUT-RELOAD") "cl-xml-vocabularies/harness-os"))

(defpackage #:rev-uri-tests
  (:use #:cl)
  (:export #:run))

(in-package #:rev-uri-tests)

(defvar *pass* 0)
(defvar *fail* 0)

(defun check (label ok &optional detail)
  (if ok (incf *pass*) (incf *fail*))
  (format t "~&  ~:[x~;+~]  ~a~@[ — ~a~]~%" ok label (unless ok detail)))

(defparameter +fixture+
  ";; a comment holding (defun fake () 1)
#| a block (defun also-fake () 2) #| nested |# |#
(in-package #:demo)
;; (defun commented () 3) — inside demo, so only skipping the comment hides it
(defun area (x) \"doc with ) and ( parens\" (* x x))
(defvar area 3)
(defmethod describe-it ((s string) &optional n) (list s n))
(defmethod describe-it :around ((s string)) s)
(defmethod describe-it ((n integer)) n)
(defun (setf area) (v x) (list v x))
(defstruct (point (:constructor mk)) x y)
(eval-when (:compile-toplevel) (print #\\( ))
(defvar *hostile* #.(error \"never evaluated\"))
(define-thing :alpha 1)
#+sbcl (defun only-sbcl () 1)
(declaim (optimize speed))
(in-package #:other)
(defun area (y) y)
(defun |Mixed| () 1)
(defun area (x) :redefined)
(define-shape (a b) 1)
(setf *hook* (lambda () :hooked))
(define-note \"string-named\" 1)
(define-rule (:text :extension) (op) op)
(setf (car *cell*) 2)
(define-validation-rule :XTSE0010 nil \"first\" \"e\" (element :name :alpha) 1)
(define-validation-rule :XTSE0010 nil \"second\" \"e\" (element :precedence 5 :name :beta) 2)
(eval-when (:compile-toplevel :load-toplevel :execute) (defun nested-def () 1))
")

(defun text-of (scheme body)
  (let ((f (rev-uri:find-definition (rev-uri:scan-forms +fixture+) scheme body)))
    (and f (subseq +fixture+ (getf f :start) (getf f :end)))))

(defun starts (s prefix) (and s (eql 0 (search prefix s))))

(defun fixture-checks ()
  (format t "~&--- fixture ---~%")
  (check "function(demo::area): the function cell" (starts (text-of "function" "demo::area") "(defun area (x) \"doc"))
  (check "variable(demo::area): the value cell of the SAME symbol" (starts (text-of "variable" "demo::area") "(defvar area 3)"))
  (check "function((setf demo::area))" (starts (text-of "function" "(setf demo::area)") "(defun (setf area)"))
  (check "method(demo::describe-it (string))" (starts (text-of "method" "demo::describe-it (string)") "(defmethod describe-it ((s string) &optional"))
  (check "method(demo::describe-it :around (string))" (starts (text-of "method" "demo::describe-it :around (string)") "(defmethod describe-it :around"))
  (check "method(demo::describe-it (integer))" (starts (text-of "method" "demo::describe-it (integer)") "(defmethod describe-it ((n integer))"))
  (check "type(demo::point): defstruct with options" (starts (text-of "type" "demo::point") "(defstruct (point"))
  (check "form(define-thing :alpha)" (starts (text-of "form" "define-thing :alpha") "(define-thing :alpha"))
  (check "form(in-package other)" (starts (text-of "form" "in-package other") "(in-package #:other)"))
  (check "form(0) / form(1): anonymous forms in order" (and (starts (text-of "form" "0") "(eval-when") (starts (text-of "form" "1") "(declaim")))
  (check "#. is scanned, never evaluated" (starts (text-of "variable" "demo::*hostile*") "(defvar *hostile* #.(error"))
  (check "#+sbcl guards a definition that is still addressable" (starts (text-of "function" "demo::only-sbcl") "#+sbcl (defun only-sbcl"))
  (check "in-package moves the package: other::area is the LAST definition" (starts (text-of "function" "other::area") "(defun area (x) :redefined)"))
  (check "|Mixed| keeps its case; other::mixed is a different symbol"
         (and (starts (text-of "function" "other::|Mixed|") "(defun |Mixed|") (null (text-of "function" "other::mixed"))))
  (check "definitions inside comments are not definitions"
         (and (null (text-of "function" "demo::fake")) (null (text-of "function" "demo::also-fake"))
              (null (text-of "function" "demo::commented"))))
  (check "a definer named by a list other than (setf …) is anonymous — form(2), not a crash"
         (starts (text-of "form" "2") "(define-shape (a b)"))
  ;; named since 2026-10-02 (citation-repair, named-site): a top-level setf
  ;; of a variable, a string name, a list of keywords; a setf of a PLACE stays
  ;; anonymous — it is form(3), after the eval-when, declaim and (a b)
  (check "form(setf other::*hook*): a top-level setf of a variable is named by it"
         (starts (text-of "form" "setf other::*hook*") "(setf *hook*"))
  (check "form(define-note \"string-named\"): a string name"
         (starts (text-of "form" "define-note \"string-named\"") "(define-note \"string-named\""))
  (check "form(define-rule (:text :extension)): a list of keywords"
         (starts (text-of "form" "define-rule (:text :extension)") "(define-rule (:text :extension)"))
  (check "a setf of a place is still anonymous — form(3)"
         (starts (text-of "form" "3") "(setf (car *cell*)"))
  ;; a definer that shares names by design adds its identity keyword
  ;; (*DEFINER-IDENTITY-KEYWORDS*): two rules, one code, two pointers
  (check "form(define-validation-rule :xtse0010 :alpha) / :beta: told apart by :name"
         (and (search "\"first\"" (or (text-of "form" "define-validation-rule :xtse0010 :alpha") ""))
              (search "\"second\"" (or (text-of "form" "define-validation-rule :xtse0010 :beta") ""))))
  (check "form-pointers names both, distinctly"
         (let ((ps (rev-uri:form-pointers +fixture+)))
           (and (member "form(define-validation-rule :xtse0010 :alpha)" ps :test #'string=)
                (member "form(define-validation-rule :xtse0010 :beta)" ps :test #'string=))))
  ;; a definition inside a top-level eval-when is processed as top-level
  ;; (CLHS 3.2.3.1): SCAN-DEFINITIONS reaches it by name; the eval-when
  ;; itself stays one top-level form, an ordinal, so FORM-POINTERS and
  ;; every form(n) are unchanged
  (check "function(other::nested-def): a definition inside a top-level eval-when resolves"
         (let ((f (rev-uri:find-definition (rev-uri::scan-definitions +fixture+) "function" "other::nested-def")))
           (and f (starts (subseq +fixture+ (getf f :start) (getf f :end)) "(defun nested-def"))))
  ;; ... and inside a top-level progn, through an eval-when within it
  ;; (internal record of 2026-11-18: no definer of src/, tools/ or test/ stood there)
  (check "function(other::in-progn): a definition inside a top-level progn resolves"
         (let* ((text (format nil "(in-package #:other)~%(progn~%  (eval-when (:execute)~%    (defun in-progn () 1)))~%"))
                (f (rev-uri:find-definition (rev-uri::scan-definitions text) "function" "other::in-progn")))
           (and f (starts (subseq text (getf f :start) (getf f :end)) "(defun in-progn"))))
  (check "form-pointers: one per top-level form, the eval-when an ordinal, its defun not listed"
         (let ((ps (rev-uri:form-pointers +fixture+)))
           (and (= (length ps) (length (rev-uri:scan-forms +fixture+)))
                (member "form(4)" ps :test #'string=)
                (not (member "function(other::nested-def)" ps :test #'string=)))))
  (check "a pointer symbol must be package-qualified"
         (handler-case (progn (text-of "function" "area") nil) (rev-uri:rev-error () t))))

;;; an ORACLE for form extents: READ
;;;
;;; Nothing in the tools READs any more (tools/literate.lisp scans through
;;; this scanner since 2026-10-01), so the independent check lives here:
;;; for each form this scanner finds, the Lisp reader started at the same
;;; offset — in the package the file has put in force, *READ-EVAL* off —
;;; must end where this scanner says the form ends. A file whose packages
;;; this image lacks cannot be READ, and is reported as not compared.

(defparameter *parity-files*
  '("tools/literate.lisp" "tools/script-pin-check.lisp" "tools/rev-uri.lisp"
    "src/schematron/schematron.lisp" "src/relaxng/compact.lisp" "tools/corpus-cache.lisp"
    "test/schematron/driver.lisp"))

(defun read-extents (text records)
  "The END the reader reaches for each record's START, or :CANNOT-READ."
  (let ((scratch (make-package (format nil "REV-URI-ORACLE-~d" (random most-positive-fixnum)) :use '(:cl))))
    (unwind-protect
         (handler-case
             ;; *READ-EVAL* T here only: the oracle reads THIS tree's own
             ;; files, whose #.(or *compile-file-truename* …) must evaluate to
             ;; be read at all. The resolver never READs, and never history.
             (let ((*package* (find-package "CL-USER")) (*read-eval* t))
               (loop for r in records
                     collect (prog1 (nth-value 1 (read-from-string text t nil :start (getf r :start) :preserve-whitespace t))
                               (when (equal (getf r :head) "in-package")
                                 (setf *package* (or (find-package (string-upcase (getf r :name))) scratch))))))
           (error () :cannot-read))
      (delete-package scratch))))

(defun parity-check-file (rel)
  (let* ((text (uiop:read-file-string (merge-pathnames rel rev-uri::*project-root*)))
         (records (rev-uri:scan-forms text))
         (ends (read-extents text records)))
    (if (eq ends :cannot-read)
        (format t "~&     (~a: the reader cannot READ it in this image; not compared)~%" rel)
        (let ((bad (loop for r in records for e in ends for i from 0 unless (= e (getf r :end)) collect i)))
          (check (format nil "~a: ~d forms, READ ends each where the scan does" rel (length records))
                 (null bad) (format nil "first differing forms ~s" (subseq bad 0 (min 3 (length bad)))))))))

(defun parity-checks ()
  (format t "~&--- extents: the lexical scan against READ ---~%")
  (dolist (rel *parity-files*) (parity-check-file rel)))

;;; history

(defun resolves (uri)
  (handler-case (multiple-value-list (rev-uri:resolve uri)) (rev-uri:rev-error () nil)))

(defun refused (uri)
  (handler-case (progn (rev-uri:resolve uri) nil) (rev-uri:rev-error (e) (princ-to-string e))))

(defun history-checks ()
  (format t "~&--- history ---~%")
  (let ((before (first (resolves "rev:cl-xml-vocabularies@ef3777bf/src/relaxng/simplify.lisp#function(cl-xml-vocabularies/relaxng::expand)")))
        (after (first (resolves "rev:cl-xml-vocabularies@0f6394de/src/relaxng/simplify.lisp#function(cl-xml-vocabularies/relaxng::expand)"))))
    (check "one identity, two versions: expand before and after the hoisting fix"
           (and before after (not (search "*hoisted*" before)) (search "*hoisted*" after))))
  (destructuring-bind (&optional text info)
      (resolves "rev:cl-xml-vocabularies@ef3777bf/src/relaxng/simplify.lisp#function(cl-xml-vocabularies/relaxng::expand)")
    (let* ((ln (getf info :lines))
           (by-lines (and ln (first (resolves (format nil "rev:cl-xml-vocabularies@ef3777bf/src/relaxng/simplify.lisp#lines(~a-~a)" (first ln) (second ln)))))))
      (check "the definition IS its reported lines" (and text by-lines (string= text by-lines)))
      (check "an abbreviated commit is canonicalized to the full SHA"
             (and (stringp (getf info :commit)) (= 40 (length (getf info :commit))) (eql 0 (search "ef3777bf" (getf info :commit)))))))
  (check "a definition the commit lacks fails alone"
         (refused "rev:cl-xml-vocabularies@c512465a/tools/literate.lisp#variable(literate::*schemas*)"))
  (check "… and falls back to the next pointer part"
         (equal "lines(1-2)" (getf (second (resolves "rev:cl-xml-vocabularies@c512465a/tools/literate.lisp#variable(literate::*schemas*)lines(1-2)")) :part)))
  (check "the same pointer resolves where the definition exists"
         (resolves "rev:cl-xml-vocabularies@cd28af0a/tools/literate.lisp#variable(literate::*schemas*)"))
  (check "WORKTREE resolves by identity" (resolves "rev:cl-xml-vocabularies@WORKTREE/tools/rev-uri.lisp#function(rev-uri::resolve)"))
  (check "WORKTREE refuses lines(): the working tree moves"
         (search "pinned commit" (or (refused "rev:cl-xml-vocabularies@WORKTREE/tools/rev-uri.lisp#lines(1-2)") "")))
  (let ((node (first (resolves "rev:cl-xml-vocabularies@166809df/test/schematron/conformance/core/rule-order-01.xml#element(/1/1)"))))
    (check "XML: element(/1/1) through the engine's XPointer resolver"
           (and node (not (stringp node)) (equal "label" (cl-xml-vocabularies/dom:local-name node)))))
  (destructuring-bind (&optional text info) (resolves "rev:qt3tests@83993587711d/catalog.xml")
    (check "a corpus at its pinned commit, from the cache, with its shareable URL"
           (and text (search "<catalog" text)
                (equal (getf info :url) "https://github.com/w3c/qt3tests/blob/83993587711dbd5c18ed846385ec37d079d6e492/catalog.xml"))))
  (check "an unknown commit is refused" (refused "rev:cl-xml-vocabularies@deadbeef/README.md"))
  (check "an unknown repository is refused" (refused "rev:nosuch@abcdef1/x"))
  (check "a file the commit lacks is refused" (refused "rev:cl-xml-vocabularies@ef3777bf/tools/rev-uri.lisp")))

;;; through the engine: fn:doc, fn:unparsed-text and kin

(defun xp-raw (expr)
  (let ((v (cl-xml-vocabularies/eval:evaluate-xpath (coerce expr '(simple-array character (*))))))
    (if (and (consp v) (null (rest v))) (first v) v)))

(defun xp (expr)
  "EXPR evaluated by this engine's XPath, a singleton unwrapped — or
   (:ERROR message): an error FAILS the check that asked, it does not end
   the suite."
  (handler-case (xp-raw expr) (error (e) (list :error (princ-to-string e)))))

(defun xp-error (expr)
  "The error EXPR signals, as a string, or NIL."
  (handler-case (progn (xp-raw expr) nil) (error (e) (princ-to-string e))))

(defun fn-checks ()
  (format t "~&--- fn:doc / fn:unparsed-text ---~%")
  (let* ((dir "rev:cl-xml-vocabularies@166809df/test/schematron/conformance/core/")
         (u (concatenate 'string dir "rule-order-01.xml"))
         (lisp "rev:cl-xml-vocabularies@ef3777bf/src/relaxng/simplify.lisp"))
    (check "fn:doc: a file at a commit, as a document"
           (equal (xp (format nil "string(doc('~a')/*/@id)" u)) "rule-order-01"))
    ;; doc() is stable within an EXECUTION SCOPE — a transform; a bare
    ;; evaluate-xpath has no document cache, for file: exactly as for rev:
    ;; (measured 2026-10-01: false/false bare, true/true in a transform)
    (let ((transform (and (find-package "CL-XML-VOCABULARIES/XSLT")
                          (find-symbol "TRANSFORM-STRING" "CL-XML-VOCABULARIES/XSLT"))))
      (check "fn:doc is stable within a transform: doc(u) is doc(u)"
             (and transform
                  (search "<r>true</r>"
                          (handler-case (funcall transform
                                   (format nil "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'><xsl:template match='/'><r><xsl:value-of select=\"doc('~a') is doc('~a')\"/></r></xsl:template></xsl:stylesheet>" u u)
                                   "<x/>")
                            (error () ""))))))
    (check "a relative reference inside a rev: document stays at its commit"
           (equal (xp (format nil "string(resolve-uri('rule-abstract-01.xml', base-uri(doc('~a'))))" u))
                  (concatenate 'string dir "rule-abstract-01.xml")))
    (check "… and is retrieved from there"
           (equal (xp (format nil "string(doc(resolve-uri('rule-abstract-01.xml', base-uri(doc('~a'))))/*/@id)" u))
                  "rule-abstract-01"))
    (check "fn:doc-available: false for a file the commit lacks, and for a fragment"
           (and (eq (xp (format nil "doc-available('~ano-such-case.xml')" dir)) :false)
                (eq (xp (format nil "doc-available('~a#element(/1)')" u)) :false)))
    (check "fn:unparsed-text: a DEFINITION at a commit"
           (eq (xp (format nil "starts-with(unparsed-text('~a#function(cl-xml-vocabularies/relaxng::expand)'), '(defun expand')" lisp)) :true))
    (check "fn:unparsed-text: a SPECIAL VARIABLE — `*' in a URI is no pathname wildcard"
           (eq (xp "starts-with(unparsed-text('rev:cl-xml-vocabularies@7ac0f539/tools/script-pin-check.lisp#variable(script-pins::*exempt*)'), '(defparameter *exempt*')") :true))
    (check "fn:unparsed-text-lines over lines(1-2)"
           (eql (xp (format nil "count(unparsed-text-lines('~a#lines(1-2)'))" lisp)) 2))
    (check "fn:doc with a fragment is FODC0005"
           (search "FODC0005" (or (xp-error (format nil "doc('~a#element(/1)')" u)) "")))
    (check "fn:unparsed-text of a commit that does not exist is FOUT1170, naming why"
           (let ((m (or (xp-error "unparsed-text('rev:cl-xml-vocabularies@deadbeef/README.md')") "")))
             (and (search "FOUT1170" m) (search "no commit" m))))
    (check "fn:unparsed-text of an XML pointer is FOUT1170 (a node is not text)"
           (search "FOUT1170" (or (xp-error (format nil "unparsed-text('~a#element(/1)')" u)) "")))))

;;; definition history, on a throwaway repository with KNOWN commits

(defun sh-git (dir &rest args)
  (multiple-value-bind (out err code)
      (uiop:run-program (list* "git" "-C" (namestring dir) "-c" "user.name=rev-uri test" "-c" "user.email=test@example.invalid" args)
                        :output :string :error-output :string :ignore-error-status t)
    (declare (ignore err))
    (unless (zerop code) (error "git ~{~a~^ ~} failed" args))
    (string-trim '(#\Newline) out)))

(defun commit-file (dir path text message)
  (with-open-file (o (merge-pathnames path dir) :direction :output :if-exists :supersede)
    (write-string text o))
  (sh-git dir "add" path) (sh-git dir "commit" "-q" "-m" message)
  (sh-git dir "rev-parse" "HEAD"))

(defun make-history-repo ()
  "c1 f and g born · c2 a COMMENT in f · c3 f's CODE · c4 a.lisp renamed b.lisp ·
   c5 g's code. Returns (values DIR (c1 … c5))."
  (let ((dir (uiop:ensure-directory-pathname
              (merge-pathnames (format nil "rev-uri-history-~36r/" (random (expt 36 8))) (uiop:temporary-directory)))))
    (ensure-directories-exist dir)
    (sh-git dir "init" "-q")
    (let* ((v1 (format nil "(in-package #:h)~%(defun f () ;; one~%  1)~%(defun g () 1)~%"))
           (c1 (commit-file dir "a.lisp" v1 "c1: f and g"))
           (c2 (commit-file dir "a.lisp" (substitute-string v1 ";; one" ";; two") "c2: a comment in f"))
           (c3 (commit-file dir "a.lisp" (substitute-string (substitute-string v1 ";; one" ";; two") "  1)" "  2)") "c3: f's code"))
           (c4 (progn (sh-git dir "mv" "a.lisp" "b.lisp") (sh-git dir "commit" "-q" "-m" "c4: rename") (sh-git dir "rev-parse" "HEAD")))
           (c5 (commit-file dir "b.lisp" (substitute-string (substitute-string (substitute-string v1 ";; one" ";; two") "  1)" "  2)") "(defun g () 1)" "(defun g () 2)") "c5: g's code")))
      (values dir (list c1 c2 c3 c4 c5)))))

(defun substitute-string (s old new)
  (let ((i (search old s))) (if i (concatenate 'string (subseq s 0 i) new (subseq s (+ i (length old)))) s)))

(defun events (h) (mapcar (lambda (c) (list (getf c :event) (subseq (getf c :commit) 0 7))) (getf h :history)))

(defun history-repo-checks ()
  (format t "~&--- definition history (a throwaway repository) ---~%")
  (multiple-value-bind (dir commits) (make-history-repo)
    (unwind-protect
         (destructuring-bind (c1 c2 c3 c4 c5) (mapcar (lambda (c) (subseq c 0 7)) commits)
           (declare (ignore c4))
           (let* ((rev-uri:*extra-repositories* (list (cons "hist" (namestring dir))))
                  (rev-uri:*history-cache* nil)   ; a throwaway repo's blobs stay out of the real cache
                  (f (format nil "rev:hist@~a/b.lisp#function(h::f)" c5))
                  (g (format nil "rev:hist@~a/b.lisp#function(h::g)" c5)))
             (check ":text — f was born, its comment changed, its code changed"
                    (equal (events (rev-uri:definition-history f)) `((:changed ,c3) (:changed ,c2) (:born ,c1))))
             (check ":tokens — a comment-only edit is no change"
                    (equal (events (rev-uri:definition-history f :compare :tokens)) `((:changed ,c3) (:born ,c1))))
             (check "g: followed across the rename, which is no change to g; its own edit is"
                    (equal (events (rev-uri:definition-history g)) `((:changed ,c5) (:born ,c1))))
             (check "the file changed 4 times after g's birth; g changed once"
                    (= 2 (getf (rev-uri:definition-history g) :changes)))
             (let ((h (rev-uri:definition-history g :limit 2)))
               (check ":limit stops the walk: incomplete, the oldest version seen is not called a birth"
                      (and (null (getf h :complete)) (eq :oldest-seen (getf (getf h :born) :event)))))
             (dolist (compare '(:text :tokens))
               (let ((ages (rev-uri:definition-ages (format nil "rev:hist@~a/b.lisp" c5) :compare compare)))
                 (check (format nil "definition-ages (one walk) = definition-history per definition, ~(~a~)" compare)
                        (and (= 2 (length ages))
                             (every (lambda (a) (equal (events a)
                                                       (events (rev-uri:definition-history
                                                                (format nil "rev:hist@~a/b.lisp#~a" c5 (getf a :pointer))
                                                                :compare compare))))
                                    ages)))))))
      (harness-os:delete-tree dir))))

;;; the memo: by blob, on disk, keyed by the scanner's own text

(defun memo-checks ()
  (format t "~&--- history memo ---~%")
  (multiple-value-bind (dir commits) (make-history-repo)
    (let ((cache (uiop:ensure-directory-pathname
                  (merge-pathnames (format nil "rev-uri-memo-~36r/" (random (expt 36 8))) (uiop:temporary-directory))))
          (c5 (subseq (fifth commits) 0 7)))
      (unwind-protect
           (let* ((rev-uri:*extra-repositories* (list (cons "hist" (namestring dir))))
                  (rev-uri:*history-cache* cache)
                  (uri (format nil "rev:hist@~a/b.lisp" c5))
                  (cold (progn (clrhash rev-uri::*blob-memo*) (clrhash rev-uri::*ages-memo*)
                               (rev-uri:definition-ages uri :compare :tokens)))
                  (files (remove-if (lambda (f) (member "ages" (pathname-directory f) :test #'equal))
                                    (directory (merge-pathnames "**/*.sexp" cache))))
                  (warm (progn (clrhash rev-uri::*blob-memo*) (clrhash rev-uri::*ages-memo*)
                               (rev-uri:definition-ages uri :compare :tokens))))
             (check "cold and warm (from disk) give the same ages" (and cold (equal cold warm)))
             (check "one cache entry per distinct BLOB: 5 commits, the rename's blob shared — 4"
                    (= 4 (length files)) (format nil "~d entries" (length files)))
             (with-open-file (o (first files) :direction :output :if-exists :supersede) (write-string "(:blob" o))
             (dolist (f (directory (merge-pathnames "**/ages/**/*.sexp" cache))) (delete-file f))
             (clrhash rev-uri::*blob-memo*) (clrhash rev-uri::*ages-memo*)
             (check "a corrupted entry is recomputed, not trusted"
                    (equal cold (rev-uri:definition-ages uri :compare :tokens)))
             ;; per-file results, keyed by the file's LAST-TOUCHING commit
             (flet ((ages-entries () (length (directory (merge-pathnames "**/ages/**/*.sexp" cache))))
                    (without-as-of (hs) (mapcar (lambda (h) (let ((h (copy-list h))) (remf h :as-of) h)) hs)))
               (let* ((before (ages-entries))
                      (c6 (subseq (commit-file dir "notes.txt" "unrelated" "c6: another file") 0 7))
                      (at-c6 (progn (clrhash rev-uri::*ages-memo*)
                                    (rev-uri:definition-ages (format nil "rev:hist@~a/b.lisp" c6) :compare :tokens))))
                 (check "a commit elsewhere reuses the file's entry: nothing new written"
                        (= before (ages-entries)) (format nil "~d entries, then ~d" before (ages-entries)))
                 (check "… and answers as the walk would, only :as-of differing"
                        (and (equal (without-as-of at-c6) (without-as-of cold))
                             (every (lambda (h) (eql 0 (search c6 (getf h :as-of)))) at-c6)))
                 (let* ((c7 (subseq (commit-file dir "b.lisp"
                                                 (format nil "(in-package #:h)~%(defun f () ;; two~%  2)~%(defun g () 3)~%")
                                                 "c7: g again") 0 7))
                        (at-c7 (rev-uri:definition-ages (format nil "rev:hist@~a/b.lisp" c7) :compare :tokens)))
                   (check "a commit to the file is a new entry, and g's third change is in it"
                          (and (= (1+ before) (ages-entries))
                               (= 3 (getf (find "function(h::g)" at-c7 :key (lambda (h) (getf h :pointer)) :test #'string=)
                                          :changes)))))))
             (let* ((src (uiop:read-file-string rev-uri::*source-file*))
                    (key (rev-uri:scanner-key src))
                    (in-scanner (search "(defun %item (text node)" src))
                    (elsewhere (search "(defun format-history" src)))
               (check "the scanner key moves when a scanner definition's text does"
                      (string/= key (rev-uri:scanner-key (concatenate 'string (subseq src 0 (+ in-scanner 1)) " " (subseq src (+ in-scanner 1))))))
               (check "… and not when another definition's does"
                      (string= key (rev-uri:scanner-key (concatenate 'string (subseq src 0 (+ elsewhere 1)) " " (subseq src (+ elsewhere 1))))))))
        (harness-os:delete-tree dir)
        (when (probe-file cache) (harness-os:delete-tree cache))
        (clrhash rev-uri::*blob-memo*) (clrhash rev-uri::*ages-memo*)))))

(defun clause-churn-checks ()
  "crap:clause-churn over a throwaway history whose answer is known: a cond
   with clauses :a and :b; v2 edits :a, a comment-only commit is no
   version, v3 edits :a and :b together, v4 edits :b, v5 adds clause :c."
  (format t "~&--- clause churn (crap:clause-churn-data, a throwaway repository) ---~%")
  (unless (find-package "CRAP")
    (load (merge-pathnames "tools/crap.lisp" rev-uri::*project-root*)))
  (let* ((dir (uiop:ensure-directory-pathname
               (merge-pathnames (format nil "rev-uri-churn-~36r/" (random (expt 36 8))) (uiop:temporary-directory))))
         (form (lambda (a b &optional c comment)
                 (format nil "(in-package #:h)~%(defun d (x)~%  ~@[;; ~a~%  ~](cond ((eq x :a) (list ~a))~%        ((eq x :b) (list ~a))~@[~%        ((eq x :c) (list ~a))~]~%        (t nil)))~%"
                         comment a b c))))
    (ensure-directories-exist dir)
    (unwind-protect
         (progn
           (sh-git dir "init" "-q")
           (commit-file dir "d.lisp" (funcall form 1 2) "v1")
           (commit-file dir "d.lisp" (funcall form 10 2) "v2: a")
           (commit-file dir "d.lisp" (funcall form 10 2 nil "only a comment") "comment")
           (commit-file dir "d.lisp" (funcall form 11 20) "v3: a and b")
           (commit-file dir "d.lisp" (funcall form 11 21) "v4: b")
           (let* ((c5 (subseq (commit-file dir "d.lisp" (funcall form 11 21 3) "v5: c") 0 7))
                  (rev-uri:*extra-repositories* (list (cons "hist" (namestring dir))))
                  (rev-uri:*history-cache* nil)
                  (uri (format nil "rev:hist@~a/d.lisp#function(h::d)" c5)))
             (multiple-value-bind (regions versions) (uiop:symbol-call :crap :clause-churn-data uri :min-tokens 0)
               (flet ((own (path) (getf (find path regions :key (lambda (r) (getf r :path)) :test #'string=) :own))
                      (landed (i) (getf (nth i versions) :changed)))
                 (check "five versions: the comment-only commit is none" (= 5 (length versions))
                        (format nil "~d" (length versions)))
                 (check "v2's edit landed in clause :a alone, at its deepest region"
                        (equal (landed 1) '("cond / clause (eq x :a) / list")) (format nil "~s" (landed 1)))
                 (check "v3 landed in :a and :b together"
                        (equal (landed 2) '("cond / clause (eq x :a) / list" "cond / clause (eq x :b) / list"))
                        (format nil "~s" (landed 2)))
                 (check "own: :a 2, :b 2, the cond itself 0 (its edits all landed beneath it)"
                        (and (eql 2 (own "cond / clause (eq x :a) / list")) (eql 2 (own "cond / clause (eq x :b) / list"))
                             (eql 0 (own "cond")))
                        (format nil "~s ~s ~s" (own "cond / clause (eq x :a) / list") (own "cond / clause (eq x :b) / list") (own "cond")))
                 (check "a clause added is an edit that landed in the new clause"
                        (equal (landed 4) '("cond / clause (eq x :c)")) (format nil "~s" (landed 4)))
                 (check "co-change: :a with :b once"
                        (equal (uiop:symbol-call :crap :clause-co-change versions)
                               '((1 "cond / clause (eq x :a) / list" "cond / clause (eq x :b) / list"))))
                 (multiple-value-bind (r2 v2) (uiop:symbol-call :crap :clause-churn-rollup regions versions 1)
                   (check "rolled up to depth 1, every edit landed in the cond: 4 versions"
                          (and (equal (getf (nth 2 v2) :changed) '("cond"))
                               (eql 4 (getf (find "cond" r2 :key (lambda (r) (getf r :path)) :test #'string=) :own)))
                          (format nil "~s" (mapcar (lambda (v) (getf v :changed)) v2))))))))
      (harness-os:delete-tree dir))))

(defun moved-from-checks ()
  "A definition extracted from a local function, its move declared: c1 the
   local helper inside outer · c2 helper's code · c3 outer's OTHER code ·
   c4 helper moved to the top level, MOVED-FROM the local at c3 · c5 the
   top-level helper's code. Its history must run c5 c4(moved) c2 c1."
  (format t "~&--- moved-from: an extraction keeps its history ---~%")
  (let ((dir (uiop:ensure-directory-pathname
              (merge-pathnames (format nil "rev-uri-moved-~36r/" (random (expt 36 8))) (uiop:temporary-directory)))))
    (ensure-directories-exist dir)
    (unwind-protect
         (progn
           (sh-git dir "init" "-q")
           (let* ((outer (lambda (body other) (format nil "(in-package #:h)~%(defun outer (x)~%  (labels ((helper (y) ~a))~%    (list ~a (helper x))))~%" body other)))
                  (c1 (commit-file dir "m.lisp" (funcall outer "(+ y 1)" 0) "c1"))
                  (c2 (commit-file dir "m.lisp" (funcall outer "(+ y 2)" 0) "c2: helper"))
                  (c3 (commit-file dir "m.lisp" (funcall outer "(+ y 2)" 9) "c3: outer only"))
                  (moved (lambda (body)
                           (format nil "(in-package #:h)~%(defun helper (y)~%  \"Extracted.~%MOVED-FROM rev:hist@~a/m.lisp#local(h::outer helper)~%\"~%  ~a)~%(defun outer (x) (list 9 (helper x)))~%" c3 body)))
                  (c4 (commit-file dir "m.lisp" (funcall moved "(+ y 2)") "c4: move"))
                  (c5 (commit-file dir "m.lisp" (funcall moved "(+ y 3)") "c5: helper again"))
                  (rev-uri:*extra-repositories* (list (cons "hist" (namestring dir))))
                  (rev-uri:*history-cache* nil))
             (flet ((ev (h) (mapcar (lambda (e) (list (getf e :event) (subseq (getf e :commit) 0 7))) (getf h :history)))
                    (c (sha) (subseq sha 0 7)))
               (check "local(h::outer helper) resolves to the binding's text"
                      (equal (rev-uri:resolve (format nil "rev:hist@~a/m.lisp#local(h::outer helper)" (c c2)))
                             "(helper (y) (+ y 2))"))
               (let ((h (rev-uri:definition-history (format nil "rev:hist@~a/m.lisp#local(h::outer helper)" (c c3))
                                                   :compare :tokens)))
                 (check "a local function's history: its own changes, not its outer's (c3 is outer only)"
                        (equal (ev h) `((:changed ,(c c2)) (:born ,(c c1)))) (format nil "~s" (ev h))))
               (let ((h (rev-uri:definition-history (format nil "rev:hist@~a/m.lisp#function(h::helper)" (c c5))
                                                   :compare :tokens)))
                 (check "the moved definition's history runs through the move into the local's"
                        (equal (ev h) `((:changed ,(c c5)) (:moved ,(c c4)) (:changed ,(c c2)) (:born ,(c c1))))
                        (format nil "~s" (ev h)))
                 (check "… so it is born where the code was, with every change counted"
                        (and (= 4 (getf h :changes)) (equal (c c1) (subseq (getf (getf h :born) :commit) 0 7)))))
               (let ((ages (rev-uri:definition-ages (format nil "rev:hist@~a/m.lisp" (c c5)) :compare :tokens)))
                 (check "definition-ages follows the move too (what history-report reads)"
                        (= 4 (getf (find "function(h::helper)" ages :key (lambda (h) (getf h :pointer)) :test #'string=)
                                   :changes))))
               (let ((h (rev-uri:definition-history (format nil "rev:hist@~a/m.lisp#function(h::helper)" (c c5))
                                                   :compare :tokens :limit 10)))
                 (declare (ignorable h))
                 (check "a LIMITed walk does not follow (it is not a complete history)"
                        (not (member :moved (mapcar (lambda (e) (getf e :event)) (getf h :history)))))))))
      (harness-os:delete-tree dir))))

(defun xmlns-checks ()
  "Names compare EXPANDED (2026-10-03: fn:|dateTime| could be addressed only
   by FN, a two-faced nickname). A throwaway repository: package impl reads
   ns: as the namespace package |example.org/ns| (a LOCAL nickname, with no
   defpackage of its own — as com.afluentlife.fn has none) and i2: as
   impl-two (a GLOBAL nickname). The known-bad cells come first: the full
   name, a pointer prefix unlike the source's, an unbound nickname, the same
   prefix bound to the other package."
  (format t "~&--- xmlns(): pointers compare by (package, name) ---~%")
  (let ((dir (uiop:ensure-directory-pathname
              (merge-pathnames (format nil "rev-uri-xmlns-~36r/" (random (expt 36 8))) (uiop:temporary-directory)))))
    (ensure-directories-exist dir)
    (unwind-protect
         (progn
           (sh-git dir "init" "-q")
           (commit-file dir "pkg.lisp"
                        (format nil "(defpackage #:impl-two (:use #:cl) (:nicknames #:i2))~%(defpackage #:impl~%  (:use #:cl)~%  (:local-nicknames (#:ns #:|example.org/ns|)))~%")
                        "packages")
           (let* ((code (lambda (v) (format nil "(in-package #:impl)~%(defun ns:|thing| () ~a)~%(defun i2:helper () 2)~%(defun plain () 3)~%" v)))
                  (c1 (commit-file dir "code.lisp" (funcall code 1) "c1"))
                  (c2 (commit-file dir "code.lisp" (funcall code 2) "c2: thing"))
                  (rev-uri:*extra-repositories* (list (cons "ns" (namestring dir))))
                  (rev-uri:*history-cache* nil))
             (flet ((u (frag) (format nil "rev:ns@~a/code.lisp#~a" (subseq c2 0 7) frag))
                    (thing-p (r) (and r (eql 0 (search "(defun ns:|thing|" (first r))))))
               (check "function(example.org/ns::|thing|): the FULL name finds a definition written ns:"
                      (thing-p (resolves (u "function(example.org/ns::|thing|)"))))
               (check "xmlns(q=example.org/ns)function(q::|thing|): the pointer's prefix need not be the source's"
                      (thing-p (resolves (u "xmlns(q=example.org/ns)function(q::|thing|)"))))
               (check "function(ns::|thing|): an unbound NICKNAME is refused, naming xmlns()"
                      (search "xmlns(ns=" (or (refused (u "function(ns::|thing|)")) "")))
               (check "xmlns(ns=impl-two)function(ns::|thing|): the same prefix bound to the OTHER package finds nothing"
                      (null (resolves (u "xmlns(ns=impl-two)function(ns::|thing|)"))))
               (check "xmlns() binds only the parts to its RIGHT"
                      (null (resolves (u "function(q::|thing|)xmlns(q=example.org/ns)"))))
               (check "function(impl-two::helper): a GLOBAL nickname (i2:) in the source expands too"
                      (let ((r (resolves (u "function(impl-two::helper)")))) (and r (search "i2:helper" (first r)))))
               (check "function(impl::plain): an unqualified name is unchanged"
                      (resolves (u "function(impl::plain)")))
               (check "text alone (no package index): names compare as written, as before"
                      (rev-uri:find-definition (rev-uri:scan-forms (funcall code 1)) "function" "ns::|thing|"))
               ;; a REFUSAL here is this check failing, not the suite ending
               (let ((h (handler-case (rev-uri:definition-history (u "xmlns(q=example.org/ns)function(q::|thing|)"))
                          (rev-uri:rev-error (e) (list :pointer (princ-to-string e))))))
                 (check "history through xmlns(): follows the WRITTEN identity, both versions"
                        (and (equal (getf h :pointer) "function(ns::|thing|)") (= 2 (getf h :changes))
                             (equal (subseq (getf (getf h :born) :commit) 0 7) (subseq c1 0 7)))
                        (format nil "~s ~s" (getf h :pointer) (getf h :changes)))))))
      (harness-os:delete-tree dir)))
  ;; the reported case, on this repository
  (let ((u "rev:cl-xml-vocabularies@d6374bff/src/fn/datetime.lisp#"))
    (check "fn:|dateTime| by its namespace package's full name (the reported case)"
           (let ((r (resolves (concatenate 'string u "function(com.afluentlife.fn::|dateTime|)"))))
             (and r (eql 0 (search "(defun fn:|dateTime|" (first r))))))
    (check "… and FN, unbound, is refused: two-faced, it names nothing by itself"
           ;; refused AS a nickname: a plain miss would also refuse (falsified)
           (search "fn is a nickname" (or (refused (concatenate 'string u "function(fn::|dateTime|)")) "")))))

(defun merge-touch-checks ()
  "A file whose LAST change arrived through a merge: c1 on main, c2 on a side
   branch editing it, a --no-ff merge. %LAST-TOUCH must answer the merge's
   hash — and only the hash: it printed the merge's whole diff after it
   until 2026-10-03, a 9253-character cache key."
  (format t "~&--- last touch through a merge ---~%")
  (let ((dir (uiop:ensure-directory-pathname
              (merge-pathnames (format nil "rev-uri-merge-~36r/" (random (expt 36 8))) (uiop:temporary-directory)))))
    (ensure-directories-exist dir)
    (unwind-protect
         (progn
           (sh-git dir "init" "-q" "-b" "main")
           (commit-file dir "m.lisp" (format nil "(in-package #:h)~%(defun f () 1)~%") "c1")
           (sh-git dir "checkout" "-q" "-b" "side")
           (commit-file dir "m.lisp" (format nil "(in-package #:h)~%(defun f () 2)~%") "c2")
           (sh-git dir "checkout" "-q" "main")
           (sh-git dir "merge" "-q" "--no-ff" "-m" "merge side" "side")
           (let ((merge (sh-git dir "rev-parse" "HEAD"))
                 (touch (rev-uri::%last-touch dir "HEAD" "m.lisp")))
             (check "%last-touch through a merge is the merge's hash, nothing after it"
                    (equal touch merge) (format nil "~d characters" (length touch)))
             (let ((rev-uri:*extra-repositories* (list (cons "merged" (namestring dir))))
                   (rev-uri:*history-cache* nil))
               (check "… so definition-ages over that file answers (its key is a hash)"
                      (handler-case (consp (rev-uri:definition-ages (format nil "rev:merged@~a/m.lisp" (subseq merge 0 7))))
                        (error () nil))))))
      (harness-os:delete-tree dir))))

(defun shorthand-checks ()
  "A shorthand pointer (#name) into an XML file identifies the element whose
   ID-typed attribute is NAME — xml:id here — and nothing for a plain id
   attribute read without a DTD (XPointer Framework §3.2). Until 2026-10-03
   rev: wrote it as `shorthand(name)', an unknown scheme, and NO shorthand
   ever resolved."
  (format t "~&--- shorthand pointers into XML ---~%")
  (let ((dir (uiop:ensure-directory-pathname
              (merge-pathnames (format nil "rev-uri-shorthand-~36r/" (random (expt 36 8))) (uiop:temporary-directory)))))
    (ensure-directories-exist dir)
    (unwind-protect
         (progn
           (sh-git dir "init" "-q")
           (let* ((c (commit-file dir "d.xml" "<r><a xml:id=\"known\">x</a><b id=\"plain\">y</b></r>" "c1"))
                  (rev-uri:*extra-repositories* (list (cons "short" (namestring dir)))))
             (flet ((at (frag) (handler-case (rev-uri:resolve (format nil "rev:short@~a/d.xml#~a" (subseq c 0 7) frag))
                                 (rev-uri:rev-error () nil))))
               (check "#known: a shorthand pointer finds the element with that xml:id"
                      (let ((n (at "known"))) (and n (not (stringp n)) (equal (cl-xml-vocabularies/dom:local-name n) "a"))))
               (check "#plain: a plain id attribute (no DTD) is not an ID — nothing identified, refused"
                      (null (at "plain"))))))
      (harness-os:delete-tree dir))))

(defun identity-checks ()
  "A typed identity names ONE definition. Two holes let several share one
   (measured 2026-10-03, 17 within-file duplicates over the tree): a method
   pointer dropped each (eql V)'s value, and define-validation-rule's
   identity left out APPLIES-TO. Cells for both, then the tree-wide guard:
   no file defines one typed identity twice — save forms that are ALL
   behind a reader conditional (#+/#-), alternatives of which one is read."
  (format t "~&--- typed identities are unique ---~%")
  (let* ((text (format nil "(in-package #:demo)~%(defmethod m ((x (eql :a)) y) 1)~%(defmethod m ((x (eql :b)) y) 2)~%(defmethod m ((x (eql 'sym)) y) 3)~%(define-validation-rule :c nil \"d\" \"e\" (el) 1)~%(define-validation-rule :c \"sort\" \"d\" \"e\" (el) 2)~%"))
         (pointers (rev-uri:form-pointers text))
         (forms (rev-uri:scan-forms text)))
    (flet ((at (ptr) (let* ((open (position #\( ptr))
                            (f (rev-uri:find-definition forms (subseq ptr 0 open) (subseq ptr (1+ open) (1- (length ptr))))))
                       (and f (subseq text (getf f :start) (getf f :end))))))
      (check "three (eql V) methods, three pointers, each reaching its own form"
             (and (equal (subseq pointers 1 4)
                         '("method(demo::m ((eql :a) t))" "method(demo::m ((eql :b) t))" "method(demo::m ((eql sym) t))"))
                  (search ":a)) y) 1" (at "method(demo::m ((eql :a) t))"))
                  (search ":b)) y) 2" (at "method(demo::m ((eql :b) t))")))
             (format nil "~s" pointers))
      (check "two rules told apart only by APPLIES-TO: two pointers, NIL left out"
             (and (equal (subseq pointers 4 6)
                         '("form(define-validation-rule :c)" "form(define-validation-rule :c \"sort\")"))
                  (search "\"sort\"" (at "form(define-validation-rule :c \"sort\")"))
                  (search ":c nil" (at "form(define-validation-rule :c)")))
             (format nil "~s" pointers))))
  (let* ((root (asdf:system-source-directory :cl-xml-vocabularies))
         (files (remove-if-not (lambda (p) (equal (pathname-type p) "lisp"))
                               (mapcar (lambda (l) (merge-pathnames l root))
                                       (remove "" (uiop:split-string (rev-uri::git root "ls-files" "src" "tools" "test")
                                                                     :separator (string #\Newline))
                                               :test #'string=))))
         (unconditional '()) (pointers 0))
    (dolist (f files)
      (let* ((text (uiop:read-file-string f))
             (seen (make-hash-table :test 'equal)))
        (loop for r in (ignore-errors (rev-uri:scan-forms text))
              for p in (ignore-errors (rev-uri:form-pointers text))
              do (incf pointers)
                 (push (let ((s (getf r :start))) (and (< (1+ s) (length text)) (char= (char text s) #\#)
                                                      (member (char text (1+ s)) '(#\+ #\-))))
                       (gethash p seen)))
        (maphash (lambda (p conditional)
                   (when (and (cdr conditional) (notevery #'identity conditional))
                     (push (format nil "~a ~a" (enough-namestring f root) p) unconditional)))
                 seen)))
    (check "no file defines one typed identity twice (reader-conditional alternatives aside)"
           (and (null unconditional) (> pointers 10000))
           (format nil "~d over ~d pointers: ~{~a~^; ~}" (length unconditional) pointers
                   (subseq unconditional 0 (min 4 (length unconditional)))))))

(defun canonicaliser-checks ()
  "REV-URI:CANONICALISER (2026-10-04, the literate session's ask: its
   citation graph reached rev-uri's internals to share one package index
   per scope). It must answer as CANONICAL-POINTER does, pointer for
   pointer, and build ONE index per scope however many files ask."
  (format t "~&--- canonicaliser: canonical-pointer's answer, memos shared ---~%")
  (let* ((repo "cl-xml-vocabularies") (commit "d6374bff")
         (files '("src/fn/datetime.lisp" "src/fn/sequences.lisp" "tools/rev-uri.lisp"))
         (c (rev-uri:canonicaliser repo commit))
         (compared 0) (differ '()) (expanded 0))
    (dolist (path files)
      (dolist (p (rev-uri:form-pointers (rev-uri::file-text repo (rev-uri::canonical-commit repo commit) path)))
        (let ((mine (funcall c path p))
              (theirs (rev-uri:canonical-pointer repo commit path p)))
          (incf compared)
          (unless (equal mine theirs) (push (list path p mine theirs) differ))
          (unless (equal mine p) (incf expanded)))))
    (check "pointer for pointer, the closure answers as CANONICAL-POINTER"
           (and (> compared 100) (null differ))
           (format nil "~d compared, ~d differ: ~s" compared (length differ) (first differ)))
    (check "… and the comparison is not vacuous: nickname-written pointers were expanded"
           (and (plusp expanded)
                (equal (funcall c "src/fn/datetime.lisp" "function(fn::|dateTime|)")
                       "function(com.afluentlife.fn::|dateTime|)"))
           (format nil "~d expanded" expanded)))
  ;; ONE index per scope: at a commit an index's texts come from ONE
  ;; %BLOB-TEXTS call, so count those across two files of one system
  (let* ((calls 0)
         (c (rev-uri:canonicaliser "cl-xml-vocabularies" "d6374bff")))
    (sb-int:encapsulate 'rev-uri::%blob-texts 'count
                        (lambda (f &rest args) (incf calls) (apply f args)))
    (unwind-protect
         (progn
           (funcall c "src/fn/datetime.lisp" "function(fn::|dateTime|)")
           (funcall c "src/fn/sequences.lisp" "function(fn::|count|)")
           (funcall c "src/fn/datetime.lisp" "function(fn::|date|)"))
      (sb-int:unencapsulate 'rev-uri::%blob-texts 'count))
    (check "two files of one scope, three pointers: the index is built ONCE"
           (= calls 1) (format nil "~d index builds" calls)))
  (check "a pointer with no scheme data is answered as written, nothing read"
         (equal "plain" (funcall (rev-uri:canonicaliser "cl-xml-vocabularies" "d6374bff")
                                 "no/such/file.lisp" "plain"))))

(defun run ()
  "(values PASS FAIL)."
  (setf *pass* 0 *fail* 0)
  (fixture-checks) (parity-checks) (history-checks) (fn-checks) (history-repo-checks) (memo-checks) (clause-churn-checks) (moved-from-checks) (xmlns-checks) (merge-touch-checks) (shorthand-checks) (identity-checks) (canonicaliser-checks)
  (format t "~&  revision URIs: ~d pass, ~d fail~%" *pass* *fail*)
  (values *pass* *fail*))
