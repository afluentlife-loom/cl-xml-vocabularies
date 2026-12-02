;;;; test/reference/tests.lisp — the #R reader (tools/reference.lisp;
;;;; narrative reader-reference-2026-10). The claims, each a cell:
;;;;
;;;;   1. REFUSED AT READ, without the tree: a bare pointer, an empty path,
;;;;      a body that is not scheme(…), a non-string. The known-bad cells,
;;;;      written first.
;;;;   2. #nR IS STILL RADIX, and the global readtable is untouched.
;;;;   3. CANONICAL: a pointer written with a nickname reads as the one
;;;;      written with the package's name — the nickname found in the tree
;;;;      by FORM-POINTERS, not typed here.
;;;;   4. PRINT/READ ROUND TRIP through iri:definition-ref, a method pointer
;;;;      (spaces, %-encoded) included; REFERENCE-IRI is iri:definition-iri.
;;;;   5. THE READ NEVER FAILS ON THE TREE: a missing file reads, its
;;;;      pointer as written; #+nil skips a malformed one.
;;;;   6. CHECKED AT LOAD, never at compile: a compiled file citing a
;;;;      missing definition compiles clean and warns when LOADED; :error
;;;;      and NIL modes; a resolving reference is silent.

(defpackage #:reference-tests
  (:use #:cl)
  (:local-nicknames (#:ref #:cl-xml-vocabularies/reference)
                    (#:iri #:cl-xml-vocabularies/iri))
  (:export #:run))

(in-package #:reference-tests)

(defvar *pass* 0)
(defvar *fail* 0)

(defun check (label ok &optional detail)
  (if ok (incf *pass*) (incf *fail*))
  (format t "~&  ~:[FAIL~;ok  ~] ~a~@[ — ~a~]~%" ok label detail)
  ok)

(defun root () (asdf:system-source-directory :cl-xml-vocabularies))

(defun r-read (text)
  "TEXT read with the :references readtable."
  (let ((*readtable* (named-readtables:find-readtable :references)))
    (read-from-string text)))

(defun reader-error-p (text)
  (handler-case (progn (r-read text) nil)
    (reader-error () t)))

(defparameter +self+ "tools/reference.lisp")

(defun self-pointers ()
  (rev-uri:form-pointers (uiop:read-file-string (merge-pathnames +self+ (root)))))

(defun refusals ()
  (dolist (case '(("a bare pointer" "#R\"function(p::f)\"")
                  ("an empty path" "#R\"#function(p::f)\"")
                  ("a body that is not scheme(…)" "#R\"tools/reference.lisp#p::f\"")
                  ("a non-string" "#R(tools/reference.lisp)")))
    (check (format nil "refused at read: ~a" (first case)) (reader-error-p (second case))))
  (check "the refusal says why"
         (search "path#pointer"
                 (handler-case (progn (r-read "#R\"function(p::f)\"") "")
                   (reader-error (e) (princ-to-string e))))))

(defun radix ()
  (check "#nR is still radix: #16rFF #2r101 #36rZ"
         (handler-case (equal (list (r-read "#16rFF") (r-read "#2r101") (r-read "#36rZ")) '(255 5 35))
           (error () nil)))
  (check "the standard readtable is untouched: #R\"…\" is not a reference there"
         (handler-case (let ((*readtable* (copy-readtable nil)))
                         (not (ref:reference-p (read-from-string "#R\"tools/reference.lisp#function(p::f)\""))))
           (error () t))))

(defun canonical ()
  (let* ((canon (rev-uri:canonicaliser "cl-xml-vocabularies" :worktree))
         (path "src/array/functions-40.lisp")
         (written (find-if (lambda (p) (and (search "function(" p) (string/= p (funcall canon path p))))
                           (rev-uri:form-pointers (uiop:read-file-string (merge-pathnames path (root))))))
         (r (and written (r-read (format nil "#R~s" (format nil "~a#~a" path written))))))
    (check "a nickname-written pointer reads as its package-name spelling"
           (and r (string= (ref:reference-pointer r) (funcall canon path written))
                (string/= (ref:reference-pointer r) written))
           (format nil "~a → ~a" written (and r (ref:reference-pointer r))))
    (check "… and is EQUALP to the reference written canonically"
           (and r (equalp r (r-read (format nil "#R~s" (format nil "~a#~a" path (funcall canon path written)))))))))

(defun round-trip ()
  (let* ((method (find-if (lambda (p) (uiop:string-prefix-p "method(" p)) (self-pointers)))
         (fn (format nil "~a#function(cl-xml-vocabularies/reference::parse-reference)" +self+)))
    (dolist (text (list fn (format nil "~a#~a" +self+ method)))
      (let* ((r (r-read (format nil "#R~s" text)))
             (printed (prin1-to-string r)))
        (check (format nil "print/read round trip: ~a" text)
               (and (equalp r (r-read printed))
                    (string= printed (format nil "#R~s" (iri:definition-ref (ref:reference-path r) (ref:reference-pointer r))))))))
    (check "a method pointer's spaces print %-encoded (iri:encode)"
           (search "%20" (prin1-to-string (r-read (format nil "#R~s" (format nil "~a#~a" +self+ method))))))
    (let ((r (r-read (format nil "#R~s" fn))))
      (check "reference-iri is iri:definition-iri"
             (string= (ref:reference-iri r :revision "abc123")
                      (iri:definition-iri +self+ "function(cl-xml-vocabularies/reference::parse-reference)" :revision "abc123"))))))

(defun tree-free-read ()
  (let ((r (handler-case (r-read "#R\"no/such/file.lisp#function(p::f)\"") (error () nil))))
    (check "a missing file still READS, its pointer as written"
           (and r (string= (ref:reference-pointer r) "function(p::f)"))))
  (check "#+nil skips a malformed #R" (equal (r-read "(#+nil #R\"junk\" 1)") '(1))))

(defun load-check ()
  (let ((good (r-read (format nil "#R\"~a#function(cl-xml-vocabularies/reference::parse-reference)\"" +self+)))
        (bad (r-read (format nil "#R\"~a#function(cl-xml-vocabularies/reference::no-such-definition)\"" +self+))))
    (check "check-reference: a resolving reference is silent"
           (handler-case (progn (ref:check-reference good :mode :error) t) (error () nil)))
    (check "check-reference :warn — an UNRESOLVED-REFERENCE warning, and it returns"
           (let (seen)
             (handler-bind ((ref:unresolved-reference (lambda (w) (setf seen t) (muffle-warning w))))
               (and (eq (ref:check-reference bad :mode :warn) bad) seen))))
    (check "check-reference :error — signalled as an error"
           (handler-case (progn (ref:check-reference bad :mode :error) nil)
             (ref:unresolved-reference () t)))
    (check "… which a (handler-case … (error …)) catches — an ERROR, not only a warning"
           (handler-case (progn (ref:check-reference bad :mode :error) nil)
             (error () t)))
    (check "check-reference NIL — does not look"
           (handler-case (progn (ref:check-reference bad :mode nil) t) (warning () nil))))
  ;; a compiled file: refused nothing at compile, warned at load
  (uiop:with-temporary-file (:stream o :pathname src :type "lisp" :keep t)
    (format o "(in-package #:reference-tests)~%(named-readtables:in-readtable :references)~%~
               (defparameter *fixture-good* #R\"~a#function(cl-xml-vocabularies/reference::parse-reference)\")~%~
               (defparameter *fixture-bad* #R\"~a#function(cl-xml-vocabularies/reference::no-such-definition)\")~%~
               (defparameter *fixture-quoted* '(a #R\"~a#function(cl-xml-vocabularies/reference::parse-reference)\"))~%"
            +self+ +self+ +self+)
    :close-stream
    (let ((fasl (compile-file-pathname src)) (compile-warned 0) (load-warned '()))
      (unwind-protect
           (multiple-value-bind (out warnings-p failure-p)
               (handler-bind ((warning (lambda (w) (incf compile-warned) (muffle-warning w))))
                 (let ((*readtable* *readtable*) (*package* *package*))
                   (compile-file src :output-file fasl :verbose nil :print nil)))
             (check "a file citing a missing definition COMPILES clean"
                    (and out (not warnings-p) (not failure-p) (zerop compile-warned))
                    (format nil "warnings-p ~a failure-p ~a" warnings-p failure-p))
             (clrhash ref::*loaded*)
             (handler-bind ((ref:unresolved-reference
                              (lambda (w) (push (ref:reference-pointer (ref:unresolved-reference-reference w)) load-warned)
                                (muffle-warning w))))
               (let ((*readtable* *readtable*) (*package* *package*)) (load fasl)))
             (check "… and warns when LOADED, for the missing one only"
                    (equal load-warned '("function(cl-xml-vocabularies/reference::no-such-definition)"))
                    (format nil "~s" load-warned))
             (check "the loaded constants are references; a quoted one too, and one object per definition"
                    (and (ref:reference-p (symbol-value '*fixture-good*))
                         (eq (symbol-value '*fixture-good*) (second (symbol-value '*fixture-quoted*))))))
        (ignore-errors (delete-file src))
        (ignore-errors (delete-file fasl))))))

(defun canonicaliser-scope ()
  "7. ONE CANONICALISER PER FILE READ (the reltable session's cost note,
   2026-10-04): a compile of a file with three references makes one; two
   separate reads make two — never one held across reads of different
   streams."
  (let* ((made 0)
         (orig (fdefinition 'rev-uri:canonicaliser)))
    (setf (fdefinition 'rev-uri:canonicaliser) (lambda (&rest args) (incf made) (apply orig args)))
    (unwind-protect
         (progn
           (uiop:with-temporary-file (:stream o :pathname src :type "lisp" :keep t)
             (format o "(in-package #:reference-tests)~%(named-readtables:in-readtable :references)~%~
                        (defparameter *scope-refs* (list ~{#R\"~a#function(cl-xml-vocabularies/reference::~a)\"~^ ~}))~%"
                     (loop for f in '("parse-reference" "check-reference" "ensure-reference") collect +self+ collect f))
             :close-stream
             (let ((fasl (compile-file-pathname src)))
               (unwind-protect
                    (let ((*readtable* *readtable*) (*package* *package*))
                      (compile-file src :output-file fasl :verbose nil :print nil))
                 (ignore-errors (delete-file src))
                 (ignore-errors (delete-file fasl)))))
           (check "a compiled file of three references makes ONE canonicaliser" (= made 1) (format nil "~d made" made))
           (setf made 0)
           (r-read (format nil "#R\"~a#function(cl-xml-vocabularies/reference::parse-reference)\"" +self+))
           (r-read (format nil "#R\"~a#function(cl-xml-vocabularies/reference::check-reference)\"" +self+))
           (check "two separate reads make two (none held across streams)" (= made 2) (format nil "~d made" made)))
      (setf (fdefinition 'rev-uri:canonicaliser) orig))))

(defun acting-on ()
  "8. A REFERENCE CAN BE ACTED ON: its file (REFERENCE-PATHNAME) and its
   symbol (REFERENCE-SYMBOL, never interning) — what the citation graph's
   +SECTION-SKELETON+ uses to load derived-tables and call its producer."
  (let ((fn (r-read (format nil "#R\"~a#function(cl-xml-vocabularies/reference::parse-reference)\"" +self+)))
        (method (r-read (format nil "#R\"~a#~a\"" +self+
                                (find-if (lambda (p) (uiop:string-prefix-p "method(" p)) (self-pointers)))))
        (barred (r-read "#R\"src/array/functions-40.lisp#function(xarray::|empty|)\""))
        (unloaded (r-read "#R\"no/such.lisp#function(no-such-package-anywhere::f)\""))
        (missing (r-read (format nil "#R\"~a#function(cl-xml-vocabularies/reference::no-such-definition)\"" +self+))))
    (check "reference-pathname is the file in this checkout"
           (equal (ref:reference-pathname fn) (merge-pathnames +self+ (root))))
    (check "reference-symbol: a function pointer → its symbol"
           (eq (ref:reference-symbol fn) 'ref:parse-reference))
    (check "reference-symbol: a method pointer → its generic function's symbol"
           (eq (ref:reference-symbol method) 'make-load-form))
    (check "reference-symbol: a |barred| name kept as written, the package by its lowercase name"
           (let ((s (ref:reference-symbol barred)))
             (and s (string= (symbol-name s) "empty"))))
    (check "reference-symbol: NIL when the package is not in the image"
           (null (ref:reference-symbol unloaded)))
    ;; the USES: a rename of a referenced definition fails HERE, at the
    ;; gate, not at the first call of some later run
    (dolist (use '(("CITATION-GRAPH" "+SECTION-SKELETON+")
                   ("RELTABLE-COMPLETE" "+SECTION-SKELETON+")
                   ("RELTABLE-COMPLETE" "+TRANSFORM-STRING+")))
      (destructuring-bind (package name) use
        (let ((r (and (find-package package) (symbol-value (find-symbol name package)))))
          (check (format nil "~a's ~a resolves in the tree (:error mode)" (string-downcase package) name)
                 (and r (handler-case (progn (ref:check-reference r :mode :error) t)
                          (error () nil)))))))
    (check "reference-symbol never interns a missing name"
           (and (null (ref:reference-symbol missing))
                (null (find-symbol "NO-SUCH-DEFINITION" :cl-xml-vocabularies/reference))))))

(defun run ()
  "(values PASS FAIL)."
  (setf *pass* 0 *fail* 0)
  (refusals)
  (radix)
  (canonical)
  (round-trip)
  (tree-free-read)
  (load-check)
  (canonicaliser-scope)
  (acting-on)
  (format t "~&  reference: ~d pass, ~d fail~%" *pass* *fail*)
  (values *pass* *fail*))
