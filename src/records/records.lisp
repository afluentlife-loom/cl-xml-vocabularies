;;;; src/records/records.lisp — define-record and the OWNED equality.
;;;;
;;;; docs/backlog/development-records.xhtml. One macro written like
;;;; DEFSTRUCT, two expansions:
;;;;
;;;;   :release  the real DEFSTRUCT (what the gate runs);
;;;;   :dev      a per-type DEFSTRUCT with NO slots of its own, over the
;;;;             one-slot DEV-RECORD (an EQ hash table of slot -> value),
;;;;             plus generated functions under the defstruct names. A
;;;;             slot change touches only those functions, never a
;;;;             layout, so it reloads into a live image.
;;;;
;;;; Equality is not inherited from either representation. CL:EQUALP
;;;; compares structs slot by slot, CLOS instances by identity and hash
;;;; tables by content — three meanings, chosen by the carrier, which is
;;;; how %FACET-VALUE-EQUAL (src/xsd/facet-compiler.lisp) came to need a
;;;; branch per carrier. Here every caller names the equality it asks:
;;;; EQ for identity, RECORD= for record value. RECORD= is the SAME
;;;; function in both modes, generated from the declaration, so the
;;;; representation is free to change underneath it.

(defpackage #:cl-xml-vocabularies/records
  (:use #:cl)
  ;; the implementation layer (internal record of 2026-12-09): RECORD='s hash-table test
  (:local-nicknames (#:host #:cl-xml-vocabularies/host))
  (:export #:define-record #:*record-mode*
           #:record #:record-p
           #:record= #:record-hash #:make-record-table
           #:record-slot-names))

(in-package #:cl-xml-vocabularies/records)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *record-mode*
    (if (member :cl-xml-vocabularies-dev-records *features*) :dev :release)
    "Which expansion DEFINE-RECORD produces, read at MACROEXPANSION time.
     :RELEASE (default) or :DEV (feature :CL-XML-VOCABULARIES-DEV-RECORDS).
     Switching a type's mode inside one image IS a layout change.")

  (defvar *records* (make-hash-table :test 'eq)
    "Record name -> declaration plist, available at compile and load time,
     so an :INCLUDE child sees its parent's slots.")

  ;; LIST-typed: specs are quoted into compiled code (the registry), and a
  ;; list dumps without a MAKE-LOAD-FORM.
  (defstruct (slot-spec (:type list)
                        (:constructor %slot-spec
                            (name default type read-only equality)))
    name default type read-only equality)

  (defun %parse-slot (s)
    (if (symbolp s)
        (%slot-spec s nil t nil t)
        (destructuring-bind (name &optional default
                             &key (type t) read-only (equality t))
            s
          (unless (or (eq equality t) (null equality) (symbolp equality))
            (error "define-record: slot ~S :equality must be T, NIL or a ~
                    function name, not ~S" name equality))
          (%slot-spec name default type read-only equality))))

  (defun %sym (&rest parts)
    "PARTS (symbols and strings) joined by their NAMES and interned. Not
     FORMAT ~A: that prints a symbol under *PRINT-CASE*, so a compile with
     it bound to :DOWNCASE defined |MAKE-foo| (until 2026-10-08)."
    (intern (apply #'concatenate 'string (mapcar #'string parts)) *package*))

  (defun %parse-options (name options)
    "Options as DEFSTRUCT takes them. The subset is translated in both
     modes or REFUSED — never silently approximated."
    (let ((conc (%sym name "-")) (ctor (%sym "MAKE-" name))
          (copier (%sym "COPY-" name)) (pred (%sym name "-P"))
          include mode passthrough)
      (dolist (o options)
        (let ((key (if (consp o) (car o) o)) (args (if (consp o) (cdr o) nil)))
          (case key
            (:conc-name (setf conc (if (and args (car args))
                                       (intern (string (car args)) *package*) nil)))
            (:constructor
             (when (cdr args)
               (error "define-record ~S: BOA constructors are refused" name))
             (setf ctor (if args (car args) ctor)))
            (:copier (setf copier (if args (car args) copier)))
            (:predicate (setf pred (if args (car args) pred)))
            (:include
             (when (cdr args)
               (error "define-record ~S: :include slot overrides are refused" name))
             (unless (gethash (car args) *records*)
               (error "define-record ~S: :include ~S is not a record" name (car args)))
             (setf include (car args)))
            (:mode (setf mode (car args)))
            ((:print-object :print-function) (push o passthrough))
            (t (error "define-record ~S: option ~S is refused" name key)))))
      (list :conc conc :ctor ctor :copier copier :pred pred
            :include include :mode (or mode *record-mode*) :explicit-mode mode
            :passthrough (nreverse passthrough))))

  (defun %all-slots (include own)
    (append (and include (getf (gethash include *records*) :slots)) own))

  (defun %accessor (conc slot)
    (if conc (%sym conc (slot-spec-name slot)) (slot-spec-name slot))))

;;; --- The roots ----------------------------------------------------------

(defstruct (record (:constructor nil) (:copier nil))
  "Root of every record type, in both modes: RECORD-P and dispatch.")

(defstruct (dev-record (:include record) (:constructor nil) (:copier nil))
  (table (make-hash-table :test 'eq) :type hash-table :read-only t))

(defun %dev-read (r slot default-thunk)
  "A missing key is a slot added after R was made: fill its default, so
   the old instance reads, compares and hashes as a new one would."
  (let ((table (dev-record-table r)))
    (multiple-value-bind (v found) (gethash slot table)
      (if found v (setf (gethash slot table) (funcall default-thunk))))))

;;; --- The owned equality ---------------------------------------------------

;;; Each record type has its OWN comparator NAME= and hasher NAME-HASH,
;;; generated from its declaration (%EQUALITY-FORMS). RECORD= and
;;; RECORD-HASH find them on the type's symbol plist — by NAME, never by
;;; function object, so a dev-mode redefinition is seen at once.

(defun %record-function (type key)
  (or (get type key)
      (error "record=: ~S is a record type with no generated ~A — was it ~
              defined by DEFINE-RECORD?" type key)))

(defun record= (a b)
  "Record value equality, declared rather than inherited. Total over Lisp
   values: records of the SAME type by their compared slots; strings by
   STRING= (case-SENSITIVE, unlike EQUALP); conses and non-string vectors
   element by element; everything else — numbers included — by EQL
   (type-preserving: 1 is not 1.0, unlike EQUALP)."
  (cond ((eq a b) t)
        ((record-p a)
         (let ((type (type-of a)))
           (and (record-p b) (eq type (type-of b))
                (funcall (%record-function type 'record-comparator) a b))))
        ((and (stringp a) (stringp b)) (string= a b))
        ((and (consp a) (consp b))
         (and (record= (car a) (car b)) (record= (cdr a) (cdr b))))
        ((and (vectorp a) (vectorp b) (not (stringp a)) (not (stringp b)))
         (and (= (length a) (length b)) (every #'record= a b)))
        (t (eql a b))))

(declaim (inline %mix))
(defun %mix (h x)
  (logand most-positive-fixnum (+ (* 31 h) x)))

(defun record-hash (x)
  "Hash consistent with RECORD=: (record= a b) implies equal hashes."
  (cond ((record-p x)
         (let ((type (type-of x)))
           (%mix (sxhash type) (funcall (%record-function type 'record-hasher) x))))
        ((stringp x) (sxhash (coerce x 'simple-string)))
        ((consp x) (%mix (record-hash (car x)) (record-hash (cdr x))))
        ((vectorp x)
         (let ((h (length x)))
           (dotimes (i (min 8 (length x)) h)
             (setf h (%mix h (record-hash (aref x i)))))))
        (t (sxhash x))))

(host:define-hash-table-test record= record-hash)

(defun make-record-table (&rest args)
  "A hash table keyed by RECORD=. The only door for record-keyed tables:
   :TEST 'EQUALP would mean slotwise in release and content-of-table in
   development — the representation leaking into the answer."
  (apply #'host:make-hash-table* :test 'record= args))

(defun record-slot-names (name)
  (mapcar #'slot-spec-name (getf (gethash name *records*) :slots)))

;;; --- define-record ----------------------------------------------------------

(defun %slot-test (type)
  "The predicate RECORD= itself reduces to for EVERY pair of values of
   TYPE, or NIL when there is none narrower than RECORD=. Specialising a
   slot's comparison to it therefore cannot change an answer — only the
   dispatch RECORD= would have spent finding it."
  (flet ((sub (super) (and (not (eq type t)) (subtypep type super))))
    (cond ((sub 'number) 'eql)          ; RECORD= on numbers: EQL
          ((sub 'character) 'eql)
          ((sub 'symbol) 'eq)           ; EQL on symbols is EQ
          ((sub 'string) 'string=)      ; RECORD= on two strings: STRING=
          (t nil))))

(defun %equality-forms (name slots conc mode)
  "NAME= and NAME-HASH, and their registration. In :RELEASE the comparator
   is INLINE: struct-typed arguments, inlined accessors, each slot compared
   by its declared type's own predicate (%SLOT-TEST) — straight-line code a
   caller that knows the type gets by calling NAME= directly. In :DEV it is
   NOTINLINE: an inlined copy would freeze the slot list into every caller,
   which is the very thing dev mode exists to avoid."
  (let* ((compared (remove nil slots :key #'slot-spec-equality))
         (cmp (%sym name "="))
         (hsh (%sym name "-HASH")))
    `((declaim (,(if (eq mode :release) 'inline 'notinline) ,cmp))
      (defun ,cmp (a b)
        ,(format nil "RECORD= for two ~A records, slot by slot (generated)." name)
        (declare (type ,name a b))
        (or (eq a b)
            (and ,@(loop for s in compared
                         for acc = (%accessor conc s)
                         for eqf = (slot-spec-equality s)
                         collect (cond ((not (eq eqf t)) `(,eqf (,acc a) (,acc b)))
                                       ((and (eq mode :release) (%slot-test (slot-spec-type s)))
                                        `(,(%slot-test (slot-spec-type s)) (,acc a) (,acc b)))
                                       (t `(record= (,acc a) (,acc b))))))))
      (defun ,hsh (r)
        ,(format nil "RECORD-HASH of a ~A record's compared slots (generated)." name)
        (declare (type ,name r))
        (let ((h 17))
          ,@(loop for s in compared
                  when (eq (slot-spec-equality s) t)
                    collect `(setf h (%mix h (record-hash (,(%accessor conc s) r)))))
          h))
      (setf (get ',name 'record-comparator) ',cmp
            (get ',name 'record-hasher) ',hsh))))

(defun %release-expansion (name doc opts slots own)
  (destructuring-bind (&key conc ctor copier pred include passthrough &allow-other-keys) opts
    `(progn
       (defstruct (,name (:include ,(or include 'record))
                         (:conc-name ,conc) (:constructor ,ctor)
                         (:copier ,copier) (:predicate ,pred)
                         ,@passthrough)
         ,@(when doc (list doc))
         ,@(loop for s in own
                 collect `(,(slot-spec-name s) ,(slot-spec-default s)
                           :type ,(slot-spec-type s)
                           :read-only ,(slot-spec-read-only s))))
       ,@(%equality-forms name slots conc :release))))

(defun %type-check (var type)
  (if (eq type t) nil
      `((unless (typep ,var ',type)
          (error 'type-error :datum ,var :expected-type ',type)))))

(defun %dev-expansion (name doc opts slots)
  (destructuring-bind (&key conc ctor copier pred include passthrough &allow-other-keys) opts
    (let* ((raw (%sym "%DEV-MAKE-" name))
           (readers (loop for s in slots collect (%accessor conc s)))
           (keys (mapcar (lambda (s) (intern (string (slot-spec-name s)) :keyword)) slots)))
      `(progn
         ;; The layout: identical on every redefinition, whatever the slots.
         (defstruct (,name (:include ,(or include 'dev-record))
                           (:constructor ,raw (table))
                           (:copier nil) (:predicate ,pred)
                           ,@passthrough)
           ,@(when doc (list doc)))
         (%retire-accessors ',name ',readers)
         ,@(loop for s in slots for acc in readers
                 for sn = (slot-spec-name s)
                 collect `(defun ,acc (r)
                            (unless (typep r ',name)
                              (error 'type-error :datum r :expected-type ',name))
                            (%dev-read r ',sn (lambda () ,(slot-spec-default s))))
                 unless (slot-spec-read-only s)
                   collect `(defun (setf ,acc) (v r)
                              (unless (typep r ',name)
                                (error 'type-error :datum r :expected-type ',name))
                              ,@(%type-check 'v (slot-spec-type s))
                              (setf (gethash ',sn (dev-record-table r)) v)))
         ,@(when ctor
             `((defun ,ctor (&key ,@(loop for s in slots
                                          collect `(,(slot-spec-name s) ,(slot-spec-default s))))
                 ,@(loop for s in slots append (%type-check (slot-spec-name s) (slot-spec-type s)))
                 (let ((table (make-hash-table :test 'eq)))
                   ,@(loop for s in slots
                           collect `(setf (gethash ',(slot-spec-name s) table) ,(slot-spec-name s)))
                   (,raw table)))))
         ,@(when copier
             `((defun ,copier (r)
                 (unless (typep r ',name)
                   (error 'type-error :datum r :expected-type ',name))
                 (let ((new (make-hash-table :test 'eq)))
                   (maphash (lambda (k v) (setf (gethash k new) v)) (dev-record-table r))
                   (,raw new)))))
         ,@(unless passthrough
             `((defmethod print-object ((r ,name) stream)
                 (format stream "#S(~S~{ ~S ~S~})" ',name
                         (list ,@(loop for k in keys for acc in readers
                                       append `(,k (,acc r))))))))
         (defmethod make-load-form ((r ,name) &optional env)
           (declare (ignore env))
           (list '%dev-rebuild (list 'quote ',name)
                 (list 'quote (%dev-alist r ',(mapcar #'slot-spec-name slots)
                                          ',readers))))
         ,@(%equality-forms name slots conc :dev)))))

(defun %dev-alist (r names readers)
  (loop for n in names for acc in readers collect (cons n (funcall acc r))))

(defun %dev-rebuild (name alist)
  (let ((table (make-hash-table :test 'eq)))
    (loop for (k . v) in alist do (setf (gethash k table) v))
    (funcall (getf (gethash name *records*) :raw) table)))

(defun %check-loaded-mode (compiled-mode name)
  "Refuse a record definition compiled in one mode loading into an image of
   the other. The modes compile into different FASL caches
   (cl-xml-vocabularies.asd), so this fires only on a cache that mixes them
   or an image switched after loading."
  (unless (eq compiled-mode *record-mode*)
    (error "define-record ~S: this FASL was compiled in ~S mode and is ~
            loading into a ~S-mode image. Dev mode compiles into its own ~
            cache (~~/.cache/common-lisp/dev-records/, set by ~
            cl-xml-vocabularies.asd); delete the stale FASL or start a fresh ~
            image in one mode."
           name compiled-mode *record-mode*)))

(defun %retire-accessors (name readers)
  "A slot removed by redefinition takes its accessor with it, rather than
   leaving a reader that answers the default forever."
  (dolist (old (getf (gethash name *records*) :readers))
    (unless (member old readers)
      (fmakunbound old)
      (fmakunbound `(setf ,old))))
  (setf (getf (gethash name *records*) :readers) readers))

(defmethod slot-missing ((class t) (r dev-record) slot-name operation &optional new-value)
  "SLOT-VALUE (and its SETF and SLOT-BOUNDP) by a declared slot's NAME on a
   dev record, as a release struct answers it: a caller may read a record
   so (internal record of 2026-11-21: the Rust stylesheet printer reads the compiled
   XSLT-STYLESHEET by name). A dev record's one real slot is its table, so
   every declared name arrives here as `missing', and is answered through
   the generated reader and writer — the default filled for a slot added
   since R was made, the writer's type check, no writer for a read-only
   slot; a name the current declaration does not have is missing still."
  (let* ((entry (gethash (type-of r) *records*))
         (at (position slot-name (getf entry :slots) :key #'slot-spec-name))
         (reader (and at (nth at (getf entry :readers)))))
    (if (null reader)
        (call-next-method)
        (ecase operation
          (slot-value (funcall reader r))
          (setf (funcall (fdefinition (list 'setf reader)) new-value r))
          (slot-boundp t)
          (slot-makunbound (call-next-method))))))

(defmacro define-record (name-and-options &rest slot-forms)
  "Like DEFSTRUCT: (define-record (name option*) [doc] slot*), slot =
   NAME | (NAME default &key type read-only equality). :EQUALITY T (the
   default) compares by RECORD=, NIL leaves the slot out of RECORD= and
   RECORD-HASH (a cache, a memo, a back-pointer), a function name
   compares by that predicate (and leaves the slot out of the hash).
   Options: :conc-name :constructor (no BOA) :copier :predicate :include
   (no overrides) :print-object :print-function, and (:mode :dev|:release)
   to override *RECORD-MODE* for one type."
  (let* ((name (if (consp name-and-options) (car name-and-options) name-and-options))
         (options (if (consp name-and-options) (cdr name-and-options) nil))
         (doc (when (stringp (car slot-forms)) (car slot-forms)))
         (own (mapcar #'%parse-slot (if doc (cdr slot-forms) slot-forms)))
         (opts (%parse-options name options))
         (slots (%all-slots (getf opts :include) own))
         (mode (getf opts :mode)))
    (unless (member mode '(:dev :release))
      (error "define-record ~S: mode ~S is neither :DEV nor :RELEASE" name mode))
    (let ((decl `(list :mode ,mode :slots ',slots
                       :raw ',(and (eq mode :dev) (%sym "%DEV-MAKE-" name)))))
      ;; Register at expansion time too: a later form in the SAME file may
      ;; :include this one before the eval-when below has run.
      (setf (gethash name *records*)
            (list* :readers (getf (gethash name *records*) :readers) (eval decl)))
      `(progn
         (eval-when (:compile-toplevel :load-toplevel :execute)
           (setf (gethash ',name *records*)
                 (list* :readers (getf (gethash ',name *records*) :readers) ,decl)))
         ;; A type that takes the IMAGE's mode stamps the mode it was
         ;; compiled in, and refuses a load into the other: a FASL from the
         ;; other mode's cache carries the other layout, and accessors
         ;; inlined into its callers with it. (:MODE given explicitly is
         ;; exempt — test/records-equivalence.lisp holds both in one image.)
         ,@(unless (getf opts :explicit-mode)
             `((%check-loaded-mode ,mode ',name)))
         ,(if (eq mode :dev)
              (%dev-expansion name doc opts slots)
              (%release-expansion name doc opts slots own))
         ',name))))
