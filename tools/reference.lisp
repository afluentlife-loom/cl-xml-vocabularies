;;;; tools/reference.lisp — #R"path#pointer": a reference to a Lisp
;;;; definition, read canonicalised and checked when it LOADS.
;;;;
;;;; WHY (narrative reader-reference-2026-10; the idea is in
;;;; iri-minting-2026-10). A typed id looks like a reader macro in three
;;;; layers: a pointer SCHEME picks the parser for its body as a dispatching
;;;; macro character does (function(p::f) is the read form of #'p::f); the
;;;; _<codepoint>_ encoding is the printer's escaping; and where it breaks
;;;; is the point — a reader macro's meaning depends on *PACKAGE*, the
;;;; readtable and nicknames, while an identity must not. A REFERENCE is a
;;;; read that no longer needs its readtable: the pointer's qualifiers are
;;;; expanded to package NAMES once, at read, and frozen. So a
;;;; cross-reference in code is checked when the file loads — a renamed
;;;; target warns there, instead of rotting as prose.
;;;;
;;;;   (named-readtables:in-readtable :references)
;;;;   #R"src/eval/eval.lisp#function(cl-xml-vocabularies/eval::cast-value)"
;;;;
;;;; THE FILE IS PART OF THE NAME. A pointer alone names a definition only
;;;; given a file to look in, so `#R"function(p::f)"' is a READER-ERROR:
;;;; a fault of the text, decided without the tree.
;;;;
;;;; THE READ NEVER FAILS ON THE TREE. Canonicalising reads the working
;;;; tree; when that fails (no such file, a file that does not scan) the
;;;; pointer is kept as written and the LOAD check reports it. Whether the
;;;; target exists is decided at load, by *CHECK-REFERENCES* — :WARN (the
;;;; default: an UNRESOLVED-REFERENCE warning, and the load goes on),
;;;; :ERROR, or NIL — deciding apart from acting, as tools/land.sh splits
;;;; them.
;;;;
;;;; #R IS STANDARD CL — radix notation, #16rFF. With a numeric argument
;;;; it is handed to the standard reader unchanged; only #R with NO
;;;; argument, an error in standard CL, is claimed. Never installed in the
;;;; global readtable: (named-readtables:in-readtable :references) per
;;;; file, as :xpath-values and :xdm-syntax are.

(defpackage #:cl-xml-vocabularies/reference
  (:use #:cl)
  (:local-nicknames (#:iri #:cl-xml-vocabularies/iri))
  (:export #:reference #:reference-p #:reference-path #:reference-pointer
           #:parse-reference #:ensure-reference #:reference-iri #:resolve-reference
           #:reference-pathname #:reference-symbol
           #:check-reference #:*check-references*
           #:unresolved-reference #:unresolved-reference-error #:unresolved-reference-reference #:unresolved-reference-reason))

(in-package #:cl-xml-vocabularies/reference)

(defvar *check-references* :warn
  "What loading a reference does when its target does not resolve in the
   working tree: :WARN signals UNRESOLVED-REFERENCE (a WARNING) and goes
   on, :ERROR signals it as an error, NIL does not look.")

(defstruct (reference (:constructor %make-reference (path pointer)))
  "A definition, named context-free: the project-relative PATH of its file
   and its revision-URI POINTER with every package qualifier a package
   NAME (rev-uri:canonical-pointer)."
  (path "" :type string :read-only t)
  (pointer "" :type string :read-only t))

(define-condition unresolved-reference (warning)
  ((reference :initarg :reference :reader unresolved-reference-reference)
   (reason :initarg :reason :reader unresolved-reference-reason))
  (:report (lambda (c s)
             (format s "#R~s does not resolve in the working tree: ~a"
                     (iri:definition-ref (reference-path (unresolved-reference-reference c))
                                         (reference-pointer (unresolved-reference-reference c)))
                     (unresolved-reference-reason c)))))

(define-condition unresolved-reference-error (unresolved-reference error) ()
  (:documentation "What *CHECK-REFERENCES* :ERROR signals: an UNRESOLVED-REFERENCE
   that is also an ERROR, so (handler-case … (error …)) catches it. ERROR
   on the warning class alone escaped exactly that handler — the first use's
   gate cell crashed instead of failing (2026-10-04)."))

(defun %report-simple (c s)
  (apply #'format s (simple-condition-format-control c) (simple-condition-format-arguments c)))

;; explicit reports: READER-ERROR's own would print the class, not the message
(define-condition simple-parse-error (parse-error simple-condition) ()
  (:report %report-simple))
(define-condition simple-reader-error (reader-error simple-condition) ()
  (:report %report-simple))

(defun %percent-decode (s)
  "S with each %XX decoded as a UTF-8 octet sequence — the inverse of
   IRI:ENCODE, so what a reference prints reads back as itself."
  (let ((octets (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (out (make-string-output-stream)))
    (flet ((flush ()
             (when (plusp (length octets))
               (write-string (sb-ext:octets-to-string (coerce octets '(vector (unsigned-byte 8)))
                                                      :external-format :utf-8)
                             out)
               (setf (fill-pointer octets) 0))))
      (loop with i = 0 while (< i (length s))
            do (let ((c (char s i)))
                 (if (and (char= c #\%) (<= (+ i 3) (length s))
                          (digit-char-p (char s (1+ i)) 16) (digit-char-p (char s (+ i 2)) 16))
                     (progn (vector-push-extend (parse-integer s :start (1+ i) :end (+ i 3) :radix 16) octets)
                            (incf i 3))
                     (progn (flush) (write-char c out) (incf i)))))
      (flush))
    (get-output-stream-string out)))

(defun %split-reference (text)
  "(values PATH POINTER) of TEXT, `path#pointer' decoded, or (values NIL
   REASON) when TEXT is not one: no `#', an empty path, or a pointer that
   is not scheme(body)."
  (let* ((s (%percent-decode text))
         (hash (position #\# s)))
    (cond
      ((null hash)
       (values nil "a reference names its file: path#pointer"))
      ((zerop hash)
       (values nil "the path before `#' is empty"))
      (t
       (let* ((pointer (subseq s (1+ hash)))
              (open (position #\( pointer)))
         (if (and open (plusp open)
                  (every #'alpha-char-p (subseq pointer 0 open))
                  (char= (char pointer (1- (length pointer))) #\)))
             (values (subseq s 0 hash) pointer)
             (values nil (format nil "~s is not a pointer, scheme(body)" pointer))))))))

(defvar *canonicaliser-cell* nil
  "(STREAM . CANONICALISER): the working-tree canonicaliser of the read in
   progress on STREAM.")

(defun %canonicaliser-for (stream)
  "ONE canonicaliser per READ OF A FILE: keyed on the FILE STREAM the reader
   is handed, which is one object for a whole compile-file or load, and a
   fresh one for the next — so its memos (the package index, ~110 ms on the
   WORKTREE) are built once per file, and it is never held across edits,
   rev-uri's rule (one per request). Measured 2026-10-04 on a file of 20
   references: compiled in 2.69 s with one per read, 0.20 s with one per
   file (the reltable session's note).
   ONLY A FILE STREAM IS KEPT. Any other stream gets a fresh canonicaliser
   and is not remembered: read-from-string's stream is stack-allocated in
   SBCL, so a second read can be handed the SAME object (the scope cell saw
   two reads share one), and a global holding it would hold a dead stack
   object."
  (if (typep stream 'file-stream)
      (let ((cell *canonicaliser-cell*))
        (if (and cell (eq (car cell) stream))
            (cdr cell)
            (cdr (setf *canonicaliser-cell*
                       (cons stream (rev-uri:canonicaliser "cl-xml-vocabularies" :worktree))))))
      (rev-uri:canonicaliser "cl-xml-vocabularies" :worktree)))

(defun %canonical (path pointer &optional stream)
  "POINTER with its qualifiers expanded in PATH's scope, through the
   canonicaliser of this read (%CANONICALISER-FOR STREAM). POINTER as
   written when the tree cannot say: the read does not depend on the tree
   being right."
  (handler-case
      (or (funcall (%canonicaliser-for stream) path pointer)
          pointer)
    (error () pointer)))

(defun parse-reference (text)
  "The REFERENCE TEXT (`path#pointer', %-encoded or not) names,
   canonicalised. Signals a PARSE-ERROR when TEXT is not a reference; never
   on the tree."
  (multiple-value-bind (path pointer) (%split-reference text)
    (unless path
      (error 'simple-parse-error :format-control "#R~s: ~a" :format-arguments (list text pointer)))
    (%make-reference path (%canonical path pointer))))

(defun reference-iri (reference &key (revision iri:*revision*))
  "REFERENCE's IRI at REVISION — iri:definition-iri, the name the citation
   graph and the reltable give it."
  (iri:definition-iri (reference-path reference) (reference-pointer reference) :revision revision))

(defun reference-pathname (reference)
  "REFERENCE's file in this checkout (rev-uri's project root) — what to LOAD
   when the definition lives in a file no system loads."
  ;; TRUENAME: rev-uri's root is written `…/tools/../', which names the
  ;; right directory and is EQUAL to no other spelling of it
  (merge-pathnames (reference-path reference) (truename rev-uri::*project-root*)))

(defun reference-symbol (reference)
  "The symbol REFERENCE's definition is named by — for a function(),
   variable(), type() or method() pointer (a method: its generic function)
   — when its package exists in this image; NIL otherwise, and for any other
   scheme. Never interns: FIND-SYMBOL, the canonical package name tried as
   written and upcased, a name in |bars| as written, any other upcased. So a
   caller can load the file first (REFERENCE-PATHNAME) and then ask."
  (let* ((pointer (reference-pointer reference))
         (open (position #\( pointer))
         (scheme (subseq pointer 0 open))
         (body (string-trim " " (subseq pointer (1+ open) (1- (length pointer)))))
         (name-end (or (position #\Space body) (length body)))
         (qualified (subseq body 0 name-end))
         (colon (position #\: qualified)))
    (when (and colon (member scheme '("function" "variable" "type" "method") :test #'string=))
      (let* ((pkg-name (subseq qualified 0 colon))
             (name (string-left-trim ":" (subseq qualified colon)))
             (package (or (find-package pkg-name) (find-package (string-upcase pkg-name)))))
        (when package
          (values (find-symbol (if (and (> (length name) 1) (char= (char name 0) #\|))
                                   (string-trim "|" name)
                                   (string-upcase name))
                               package)))))))

(defun resolve-reference (reference)
  "(values TEXT INFO) of REFERENCE's definition in the working tree, as
   rev-uri:resolve gives them. Signals rev-uri's REV-ERROR when it does not
   resolve."
  (rev-uri:resolve (reference-iri reference :revision "WORKTREE")))

(defun check-reference (reference &key (mode *check-references*))
  "Look REFERENCE up in the working tree and act per MODE (see
   *CHECK-REFERENCES*). Returns REFERENCE."
  (when mode
    (handler-case (resolve-reference reference)
      (error (e)
        (let ((reason (princ-to-string e)))
          (if (eq mode :error)
              (error 'unresolved-reference-error :reference reference :reason reason)
              (warn 'unresolved-reference :reference reference :reason reason))))))
  reference)

(defvar *loaded* (make-hash-table :test 'equal)
  "One REFERENCE per (path pointer) loaded in this image, so two files
   naming one definition hold one object.")

(defun ensure-reference (path pointer)
  "The REFERENCE (PATH POINTER) as LOADED: what a compiled #R becomes
   (MAKE-LOAD-FORM). Checked against the working tree here, once per
   object, per *CHECK-REFERENCES*."
  (let ((key (cons path pointer)))
    (or (gethash key *loaded*)
        (check-reference (setf (gethash key *loaded*) (%make-reference path pointer))))))

(defmethod make-load-form ((r reference) &optional environment)
  (declare (ignore environment))
  `(ensure-reference ,(reference-path r) ,(reference-pointer r)))

(defmethod print-object ((r reference) stream)
  ;; #R"<relative reference>": iri:definition-ref, the graph's own spelling,
  ;; which the reader decodes — so a printed reference reads back as itself
  (if (or *print-readably* *print-escape*)
      (format stream "#R~s" (iri:definition-ref (reference-path r) (reference-pointer r)))
      (format stream "~a#~a" (reference-path r) (reference-pointer r))))

(defparameter +standard-radix-reader+
  (get-dispatch-macro-character #\# #\R (copy-readtable nil))
  "The standard #nR, kept for the numeric case.")

(defun read-reference (stream sub-char arg)
  "#R\"path#pointer\" — a REFERENCE; #nR — the standard radix reader."
  (if arg
      (funcall +standard-radix-reader+ stream sub-char arg)
      (let ((text (read stream t nil t)))
        (cond
          ;; #+nil #R"…": read past, decide nothing
          (*read-suppress* nil)
          ((not (stringp text))
           (error 'simple-reader-error :stream stream
                  :format-control "#R takes a string, \"path#pointer\"; got ~s" :format-arguments (list text)))
          (t
           (multiple-value-bind (path pointer) (%split-reference text)
             (unless path
               (error 'simple-reader-error :stream stream
                      :format-control "#R~s: ~a" :format-arguments (list text pointer)))
             (%make-reference path (%canonical path pointer stream))))))))

(named-readtables:defreadtable :references
  (:merge :standard)
  (:dispatch-macro-char #\# #\R #'read-reference))
