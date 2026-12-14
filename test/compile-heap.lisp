;;;; compile-heap.lisp — the file compiler's heap over the test system's
;;;; largest files (internal record of 2026-12-07).
;;;;
;;;; SBCL 2.6.9's COMPILE-FILE keeps, for the whole of one file, two things
;;;; that pin every compiled component's IR (TNs, VOPs, blocks, lexenvs):
;;;;   1. the dumper's EQ-TABLE (FASL-OUTPUT-EQ-TABLE) keys every
;;;;      dynamic-extent region's LVAR: %DYNAMIC-EXTENT-START's LVAR becomes
;;;;      a constant (FIND-CONSTANT, ir2tran.lisp), which EMIT-MAKE-LOAD-FORM
;;;;      dumps as :IGNORE-IT NIL and records by FASL-NOTE-HANDLE-FOR-CONSTANT;
;;;;   2. on arm64, CLEAR-IR1-NAMESPACE keeps the NIL constant leaf across
;;;;      top-level forms (main.lisp: "Something might break if it's removed"),
;;;;      and its LEAF-REFS collect every REF to NIL, each in its component.
;;;; test/xqueryx-tests.lisp (2,600 forms, a HANDLER-CASE in most) grew the
;;;; live heap ~0.5 MB a form, 300 MB to 1.5 GB, and the gate's 3,072 MB heap
;;;; died in the collector at i421 (internal record docs/investigations/plan-0863/).
;;;; A project-free reproduction: internal record of 2026-12-07/.

(in-package #:cl-xml-vocabularies/test)

(defparameter *compile-heap-internals*
  '((:function (find-symbol "FASL-NOTE-HANDLE-FOR-CONSTANT" "SB-C"))
    (:function (find-symbol "FASL-DUMP-COMPONENT" "SB-C"))
    (:function (find-symbol "FASL-OUTPUT-EQ-TABLE" "SB-C"))
    (:class (find-symbol "LVAR" "SB-C"))
    (:function (find-symbol "LVAR-USES" "SB-C"))
    (:function (find-symbol "NODE-COMPONENT" "SB-C"))
    (:variable (find-symbol "*IR1-NAMESPACE*" "SB-C"))
    (:function (find-symbol "EQL-CONSTANTS" "SB-C"))
    (:setf-function (find-symbol "LEAF-REFS" "SB-C"))
    (:function (find-symbol "ENCAPSULATE" "SB-INT"))
    (:function (find-symbol "UNENCAPSULATE" "SB-INT")))
  "Every SBCL internal CALL-RELEASING-DUMPED-COMPONENTS reaches, each (KIND (FIND-SYMBOL NAME
   PACKAGE)) — the lookup written out, QUOTED, because that literal form is what the SBCL
   dependence census's scan reads (tools/sbcl-dependence.lisp SCAN: a name the code only spells
   as a string is otherwise invisible to it), so data/sbcl-dependence.sexp holds a row for each,
   by its writer (internal record of 2026-12-07, decision of 2026-12-07). The hook finds each by name and steps aside (calls
   the compile bare) when one is missing, so an SBCL that renames one turns the release off
   SILENTLY: this is the one list the hook reads (its SB-C names, in this order) and the
   discipline guard checks (COMPILE-HEAP-INTERNALS-MISSING). KIND: :function (FBOUNDP),
   :setf-function (it and its SETF function), :class (FIND-CLASS), :variable (the symbol
   present; the hook asks BOUNDP when it runs).")

(defun compile-heap-internals-missing ()
  "The entries of *COMPILE-HEAP-INTERNALS* this image lacks, each as \"PKG::NAME (KIND)\";
   NIL when the hook can engage."
  (loop for (kind (nil name package)) in *compile-heap-internals*
        for symbol = (and (find-package package) (find-symbol name package))
        unless (and symbol
                    (ecase kind
                      (:function (fboundp symbol))
                      (:setf-function (and (fboundp symbol) (fboundp (list 'setf symbol))))
                      (:class (find-class symbol nil))
                      (:variable t)))
          collect (format nil "~a::~a (~(~a~))" package name kind)))

(defun call-releasing-dumped-components (thunk)
  "ASDF :AROUND-COMPILE for a large test file: call THUNK (the file's
   COMPILE-FILE) so that, once the dumper has written a component
   (SB-C::FASL-DUMP-COMPONENT), the two per-file holders above let it go —
   its dynamic-extent LVARs leave the dumper's EQ-TABLE and its REFs leave
   the kept NIL constant's LEAF-REFS, as SB-C::CLEAR-IR1-INFO does for the
   namespace's other leaves. Both are that component's alone and are never
   looked up again once it is dumped: the FASL is byte-identical (measured,
   internal record of 2026-12-07 S3). Every internal is found by name; on an SBCL without one of
   them, or another Lisp, THUNK is simply called. The encapsulations last
   for THUNK's extent only (one compile at a time: the gate's load).

   ANOTHER LISP calls THUNK at once (internal record of 2026-12-12): FIND-SYMBOL of a name in
   SB-INT signals where there is no SB-INT package (Clozure CL), so the
   lookups below are SBCL's alone; on SBCL this line is not read."
  #-sbcl (return-from call-releasing-dumped-components (funcall thunk))
  (let* ((c (find-package "SB-C"))
         ;; the SB-C names of *COMPILE-HEAP-INTERNALS*, in its order (internal record of 2026-12-07)
         (names (loop for (nil (nil name package)) in *compile-heap-internals*
                      when (string= package "SB-C") collect name))
         (symbols (and c (mapcar (lambda (name) (find-symbol name c)) names)))
         (encapsulate (find-symbol "ENCAPSULATE" "SB-INT"))
         (unencapsulate (find-symbol "UNENCAPSULATE" "SB-INT")))
    (destructuring-bind (&optional note dump eq-table lvar uses node-component
                                   namespace eql-constants leaf-refs)
        symbols
      (if (not (and symbols (every #'identity symbols) encapsulate unencapsulate
                    (every #'fboundp (list note dump eq-table uses node-component
                                           eql-constants leaf-refs))
                    (find-class lvar nil)))
          (funcall thunk)
          (let ((held '()))
            (flet ((note-around (f constant handle file)
                     (when (typep constant lvar) (push (cons constant file) held))
                     (funcall f constant handle file))
                   (release (component)
                     (setf held (delete-if
                                 (lambda (entry)
                                   (let ((use (funcall uses (car entry))))
                                     (when (and use (atom use)
                                                (eq (funcall node-component use) component))
                                       (remhash (car entry) (funcall eq-table (cdr entry)))
                                       t)))
                                 held))
                     (when (boundp namespace)
                       (let ((nil-constant (gethash nil (funcall eql-constants
                                                                 (symbol-value namespace)))))
                         (when nil-constant
                           (funcall (fdefinition (list 'setf leaf-refs))
                                    (delete-if (lambda (ref)
                                                 (eq (funcall node-component ref) component))
                                               (funcall leaf-refs nil-constant))
                                    nil-constant))))))
              (funcall encapsulate note 'plan-0863 #'note-around)
              (funcall encapsulate dump 'plan-0863
                       (lambda (f component &rest args)
                         (multiple-value-prog1 (apply f component args)
                           (release component))))
              (unwind-protect (funcall thunk)
                (funcall unencapsulate dump 'plan-0863)
                (funcall unencapsulate note 'plan-0863))))))))
