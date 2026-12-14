;;;; A load-time patch of Clozure CL's compiler for the nested specialised store:
;;;;
;;;;     (setf (aref w 0) (setf (aref v 0) x))   ; V, W specialised vectors
;;;;
;;;; which ARM64 and x86-64 CCL compile wrong (a bogus object, a false TYPE-ERROR, a memory
;;;; fault, or a silently wrong value, by element types). Loading this file applies it: it
;;;; redefines one compiler function, for the whole image, and code compiled after that is
;;;; compiled right. Nothing else changes; code compiled before loading it keeps what the
;;;; unpatched compiler made of it. Nothing loads it but a request for it: loading the file
;;;; is the switch. Loading never signals: a CCL the patch was not written for, or one whose
;;;; compiler a check below does not recognise, is left as it is. One line beginning ";; CCL nested-store patch:" says what loading did, and why when
;;;; it did nothing; *STATUS* holds the same as a keyword.
;;;;
;;;; THE FIX. TARGET-REG-FOR-ASET (ARM642- in compiler/ARM64/arm642.lisp, X862- in
;;;; compiler/X86/x862.lisp), in its "vreg is non-null" branch, builds the inner store's
;;;; register as (make-unwired-lreg (lreg-value vreg)), which drops the vreg's class and mode;
;;;; the inner value then lands in an immediate register in node (boxed) mode. The patch
;;;; recompiles that function from CCL's own source text with the one subform replaced by
;;;; (make-unwired-lreg (lreg-value vreg) :class vreg-class :mode vreg-mode) -- the same
;;;; one-line change as the source fix.
;;;;
;;;; HOW IT REACHES THE COMPILER. The backend's callers of TARGET-REG-FOR-ASET (-VSET,
;;;; -1D-VSET, -ASET2, -ASET3) call it through its symbol, not inlined: each caller's function
;;;; vector holds the symbol. Redefining the function is therefore seen by every later
;;;; compilation, with no caller recompiled.
;;;;
;;;; THE GUARD. The patch is applied only when every check below holds; otherwise APPLY-PATCH
;;;; signals PATCH-REFUSED, naming the check, and the compiler is left exactly as it was (a
;;;; CONTINUE restart goes on without the patch; loading the file takes it and prints the
;;;; reason). Checks 1 and 2 refuse as :UNTESTED (the patch was never tried there), the rest
;;;; as :REFUSED (a CCL it was written for, but not the compiler it expects):
;;;;   1. the port is ARM64 or x86-64 (the two this patch has a fingerprint for);
;;;;   2. LISP-IMPLEMENTATION-VERSION names a revision the patch was written against;
;;;;   3. the installed function exists and its lambda list is (VREG TYPE-KEYWORD);
;;;;   4. the image's own source note for that function names CCL's source file and a range
;;;;      whose text is the defun, and the text's length and FNV-1a-64 hash are those of the
;;;;      original the patch was written against (so the recompiled function is that text plus
;;;;      exactly one change, and the source the image records for itself is that original);
;;;;   5. that text holds the faulty subform exactly once.
;;;; Before all of these, a behaviour probe compiles one nested store and runs it: if the
;;;; compiler already stores the right value (fixed upstream, or this patch already loaded),
;;;; nothing is done and nothing is signalled. After the redefinition the probe runs again; if
;;;; it still fails, the original function is put back and PATCH-REFUSED is signalled.
;;;; On success the feature :CCL-NESTED-STORE-PATCH is pushed onto *FEATURES*.
;;;;
;;;; TESTED: ARM64 (Apple M5 Max, macOS 27.0.1), CCL master a150bf4b and the 1.14 release:
;;;; with the patch loaded, the repro, the shapes and the 65-pair matrix answer exactly as a
;;;; master rebuilt with the source fix does, and the repro's functions disassemble
;;;; identically to that rebuild's. On the rebuilt CCL the patch reports "not needed".
;;;; x86-64 (Intel Core i7-6920HQ, macOS 12.7.6), the 1.14 release: every check passes as
;;;; written; with the patch loaded, the repro, the shapes and the 65-pair matrix answer exactly
;;;; as a copy of 1.14 rebuilt with the source fix does, and the repro's functions disassemble
;;;; identically to that rebuild's; ccl-tests fails the same tests with it as without it. On
;;;; the rebuilt copy the patch reports "not needed". (Master not built for x86-64.)
;;;;
;;;; Use:  (load "this-file.lisp")   ; then compile the code that needs it

(defpackage #:ccl-nested-store-patch
  (:use #:cl)
  (:export #:apply-patch #:patch-refused #:load-time-apply #:*status*))

(in-package #:ccl-nested-store-patch)

(defparameter *revisions* '("v1.14" "v1.14-137-ga150bf4b")
  "The CCL revisions (as LISP-IMPLEMENTATION-VERSION writes them, in parentheses) the patch was
   written against: the 1.14 release and master a150bf4b. TARGET-REG-FOR-ASET's text is the
   same in both, on both ports.")

(defparameter *ports*
  ;; feature  function's name  CCL source file  defun text's length  its FNV-1a-64
  ;; probe: inner and outer element types whose nested store the unpatched compiler gets
  ;; SILENTLY wrong (it answers 0, raising nothing), so the probe runs no faulting code
  '((:arm64-target "ARM642-TARGET-REG-FOR-ASET" "ccl:compiler;ARM64;arm642.lisp"
     6223 6374777158466716224 (unsigned-byte 8) (signed-byte 32))
    (:x8664-target "X862-TARGET-REG-FOR-ASET" "ccl:compiler;X86;x862.lisp"
     6854 4060771344528233286 (signed-byte 32) (signed-byte 64)))
  "Per port: what the patch was written against, and its behaviour probe.")

(define-condition patch-refused (error)
  ((reason :initarg :reason :reader patch-refused-reason)
   ;; :UNTESTED when the port or the CCL revision is not one the patch was written against
   ;; (nothing about this CCL is wrong: the patch was never tried there); :REFUSED when it is
   ;; one, and a later check failed (the image is not the CCL the patch expects)
   (kind :initarg :kind :initform :refused :reader patch-refused-kind))
  (:report (lambda (c s)
             (format s "CCL nested-store patch NOT applied: ~a~%The compiler is unchanged."
                     (patch-refused-reason c)))))

(defun refuse (control &rest arguments)
  "Signal PATCH-REFUSED with the reason CONTROL/ARGUMENTS; CONTINUE returns :REFUSED."
  (restart-case (error 'patch-refused :reason (apply #'format nil control arguments))
    (continue ()
      :report "Continue without the patch."
      :refused)))

(defun untested (control &rest arguments)
  "Signal PATCH-REFUSED of kind :UNTESTED with the reason CONTROL/ARGUMENTS; CONTINUE returns
   :UNTESTED."
  (restart-case (error 'patch-refused :kind :untested
                                      :reason (apply #'format nil control arguments))
    (continue ()
      :report "Continue without the patch."
      :untested)))

(defun fnv-1a-64 (string)
  "The 64-bit FNV-1a hash of STRING's character codes."
  (let ((hash #xcbf29ce484222325))
    (loop for c across string
          do (setf hash (logand #xffffffffffffffff
                                (* (logxor hash (char-code c)) #x100000001b3))))
    hash))

(defun probe (inner outer)
  "The value of a freshly compiled (setf (aref w 0) (setf (aref v 0) 5)), V of element type
   INNER and W of OUTER: 5 from a right compiler, 0 from the unpatched one. (The new value is
   the constant, as in the report's repro: a declared FIXNUM argument there does not take the
   faulty path, and would make the probe call a defective compiler right.)"
  (let ((f (handler-bind ((warning #'muffle-warning))
             (compile nil `(lambda (v w)
                             (declare (type (simple-array ,inner (*)) v)
                                      (type (simple-array ,outer (*)) w))
                             (setf (aref w 0) (setf (aref v 0) 5))
                             (aref w 0))))))
    (handler-case (funcall f (make-array 1 :element-type inner :initial-element 0)
                           (make-array 1 :element-type outer :initial-element 0))
      (serious-condition () :error))))

(defun file-text (pathname)
  "PATHNAME's whole text, UTF-8."
  (with-open-file (in pathname :external-format :utf-8)
    (let* ((s (make-string (file-length in)))
           (n (read-sequence s in)))
      (subseq s 0 n))))

(defun original-text (symbol file)
  "(values TEXT WHERE): the text the image says SYMBOL's definition came from, by its source
   note (file and character range), or NIL and why not."
  (let ((note (ignore-errors (ccl::function-source-note (fdefinition symbol)))))
    (if (null note)
        (values nil "the image has no source note for it (built without source locations)")
        (let* ((name (ccl::source-note-filename note))
               (start (ccl::source-note-start-pos note))
               (end (ccl::source-note-end-pos note))
               (path (ignore-errors (probe-file name))))
          (cond ((null path)
                 (values nil (format nil "its source file ~a (expected ~a) is not there" name file)))
                ((not (and (integerp start) (integerp end) (< start end)))
                 (values nil "its source note has no character range"))
                (t
                 (let ((text (file-text path)))
                   ;; named as the source note names it (ccl:compiler;...), not by the local path
                   (let ((shown (subseq name 0 (or (search ".newest" name :from-end t)
                                                   (length name)))))
                     (if (> end (length text))
                         (values nil (format nil "its source range ~d-~d lies past the end of ~a"
                                             start end shown))
                         (values (subseq text start end)
                                 (format nil "~a:~d-~d" shown start end)))))))))))

(defun faulty-subform ()
  '(ccl::make-unwired-lreg (ccl::lreg-value ccl::vreg)))

(defun fixed-subform ()
  '(ccl::make-unwired-lreg (ccl::lreg-value ccl::vreg)
    :class ccl::vreg-class :mode ccl::vreg-mode))

(defun replace-once (tree)
  "(values NEW-TREE COUNT): TREE with every subform EQUAL to the faulty one replaced by the
   fixed one, and how many there were."
  (let ((count 0) (faulty (faulty-subform)) (fixed (fixed-subform)))
    (labels ((walk (x)
               (cond ((equal x faulty) (incf count) (copy-tree fixed))
                     ((consp x) (cons (walk (car x)) (walk (cdr x))))
                     (t x))))
      (values (walk tree) count))))

(defun apply-patch ()
  "Apply the patch to this image if, and only if, every check of the file header holds.
   Returns :APPLIED (now, or by an earlier load into this image), :NOT-NEEDED (the compiler
   already stores right, unpatched), :UNTESTED (after
   CONTINUE from a PATCH-REFUSED of that kind: a port or a revision the patch was not written
   against) or :REFUSED (after CONTINUE from any other PATCH-REFUSED)."
  (let ((port (find-if (lambda (p) (member (first p) *features*)) *ports*)))
    (unless port
      (return-from apply-patch
        (untested "this port (~a) is not one the patch has a fingerprint for (~{~a~^, ~})"
                (machine-type) (mapcar #'first *ports*))))
    (destructuring-bind (feature name file length hash inner outer) port
      (declare (ignore feature))
      (let ((before (probe inner outer)))
        (when (eql before 5)
          ;; loaded a second time into an image it already patched: still :APPLIED
          (when (member :ccl-nested-store-patch *features*)
            (format t "~&;; CCL nested-store patch: already applied in this image; nothing ~
                       changed.~%")
            (return-from apply-patch :applied))
          (format t "~&;; CCL nested-store patch: not needed, this compiler already stores the ~
                     right value; nothing changed.~%")
          (return-from apply-patch :not-needed))
        (let* ((version (lisp-implementation-version))
               (revision (find-if (lambda (r) (search (format nil "(~a)" r) version)) *revisions*))
               (symbol (find-symbol name "CCL")))
          (unless revision
            (return-from apply-patch
              (untested "the CCL revision in ~s is not one the patch was written against (~{~a~^, ~})"
                      version *revisions*)))
          (unless (and symbol (fboundp symbol))
            (return-from apply-patch (refuse "CCL::~a is not defined in this image" name)))
          (let ((arglist (ignore-errors (ccl:arglist symbol))))
            (unless (and (= (length arglist) 2)
                         (string= (first arglist) "VREG")
                         (string= (second arglist) "TYPE-KEYWORD"))
              (return-from apply-patch
                (refuse "CCL::~a's lambda list is ~s, not (VREG TYPE-KEYWORD)" name arglist))))
          (multiple-value-bind (text where) (original-text symbol file)
            (unless text
              (return-from apply-patch (refuse "CCL::~a's original source: ~a" name where)))
            (let ((head (format nil "(defun ~a " name)))
              (unless (and (>= (length text) (length head))
                           (string-equal head text :end2 (length head)))
                (return-from apply-patch
                  (refuse "the text at ~a is not CCL::~a's DEFUN" where name))))
            (unless (and (= (length text) length) (= (fnv-1a-64 text) hash))
              (return-from apply-patch
                (refuse "CCL::~a's source text at ~a (~d characters, FNV-1a ~d) is not the ~
                         original the patch was written against (~d characters, FNV-1a ~d)"
                        name where (length text) (fnv-1a-64 text) length hash)))
            (let ((form (let ((*package* (find-package "CCL")) (*read-eval* nil))
                          (read-from-string text))))
              (multiple-value-bind (fixed count) (replace-once form)
                (unless (= count 1)
                  (return-from apply-patch
                    (refuse "CCL::~a's source holds the faulty subform ~d times, not once"
                            name count)))
                (let ((original (fdefinition symbol)))
                  (let ((ccl:*warn-if-redefine-kernel* nil))
                    (handler-bind ((warning #'muffle-warning))
                      (funcall (compile nil `(lambda () ,fixed)))))
                  (let ((after (probe inner outer)))
                    (unless (eql after 5)
                      (setf (fdefinition symbol) original)
                      (return-from apply-patch
                        (refuse "after the redefinition the probe still answers ~s, not 5; ~
                                 the original CCL::~a is restored" after name))))
                  (pushnew :ccl-nested-store-patch *features*)
                  (format t "~&;; CCL nested-store patch: applied to CCL::~a (~a; source ~a).~%"
                          name revision where)
                  :applied)))))))))

(defvar *status* nil
  "What loading this file did: :APPLIED, :NOT-NEEDED (the compiler already stores right),
   :UNTESTED (a port or revision the patch was not written against: skipped) or :REFUSED (a
   revision it was written against, and a later check failed: skipped). NIL until
   LOAD-TIME-APPLY has run.")

(defun load-time-apply ()
  "What loading this file does: APPLY-PATCH, a refusal of either kind a one-line note and no
   error (the compiler is then unchanged, and code that does not depend on the patch loads as
   before). Exactly one ;; line says what was done, and why when nothing was. Sets *STATUS*;
   returns it."
  (setf *status*
        (handler-bind ((patch-refused
                         (lambda (c)
                           (format t "~&;; CCL nested-store patch: skipped, ~a: ~a; the ~
                                      compiler is unchanged.~%"
                                   (if (eq (patch-refused-kind c) :untested)
                                       "not tested on this CCL"
                                       "refused")
                                   (patch-refused-reason c))
                           (continue c))))
          (apply-patch))))

(load-time-apply)
