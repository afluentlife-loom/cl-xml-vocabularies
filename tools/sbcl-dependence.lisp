;;;; tools/sbcl-dependence.lisp — where the code reaches into SBCL: the census
;;;; of every SBCL-specific name src/, tools/ and test/ use, held against the
;;;; running SBCL (internal record of 2026-12-02, decision of 2026-12-02), and its door, QUERY (internal record of 2026-12-07).
;;;;
;;;; WHY. The release is pinned to SBCL 2.6.9 because the code reaches past
;;;; SBCL's exported extensions into names SBCL does not promise to keep
;;;; (README). Until internal record of 2026-12-02 the only record of which names was the code
;;;; itself, and an upgrade that dropped one showed only as a READ error in
;;;; the file that names it and as the suites behind that file going missing
;;;; (i389: eight suites, for one symbol arm64's SB-VM does not have). The
;;;; census makes the dependence a checked artefact:
;;;;
;;;;   data/sbcl-dependence.sexp   the census (written by REGENERATE, never
;;;;                               by hand): per name its package, how the
;;;;                               trees write it, its status, home and kinds
;;;;                               in the pinned SBCL, its sites, the feature
;;;;                               it is read under, what it is for and its
;;;;                               portable or exported alternative
;;;;   docs/sbcl-dependence.md     the census rendered (RENDER), with the
;;;;                               UPGRADE section
;;;;
;;;; and the dependency-pins label holds it (CELLS): the running SBCL's
;;;; version against the pin (another version is a NOTE, not a failure),
;;;; every name against the image (a missing name, a lost kind, or a
;;;; one-colon name no longer external FAILS, naming its sites — unless the
;;;; census's :PLATFORM-ABSENT lists it for this platform, a name SBCL does
;;;; not build there, which is then a NOTE, internal record of 2026-12-19), the census
;;;; against a fresh scan of the trees, and the document against its
;;;; rendering. RUN-ALL asks PREFLIGHT before it loads anything, so a
;;;; missing name is named ahead of the load failures it causes.
;;;;
;;;; This file needs nothing but CL and SBCL's own packages, so an upgrade
;;;; can ask it before the systems load:
;;;;
;;;;   sbcl --non-interactive --load tools/sbcl-dependence.lisp \
;;;;        --eval '(cl-xml-vocabularies/sbcl-dependence:check)'
;;;;
;;;; and the census is remade, after a change to the trees' SBCL names, by
;;;;
;;;;   (cl-xml-vocabularies/sbcl-dependence:regenerate)   ; data + docs
;;;;
;;;; THE DOOR (internal record of 2026-12-07, decision of 2026-12-07): every entry is filed under one
;;;; concern (what the engine reaches into SBCL for: +CONCERNS+), records
;;;; the sites that reach it through a facade wrapper (:THROUGH), and is
;;;; answered by QUERY; docs/sbcl-dependence.md opens with the summary by
;;;; concern and the compatibility matrix, the :CHECKED history CHECK
;;;; appends a record to (RECORD-CHECK) for each SBCL version and platform.
;;;;
;;;; Usage (any SBCL; nothing of the engine is needed):
;;;;   (load "tools/sbcl-dependence.lisp")
;;;;   (sbcl-dependence:query :concern :memory :stream t)   ; by concern
;;;;   (sbcl-dependence:query :file "src/dom/scaffold.lisp") ; what a file reaches
;;;;   (sbcl-dependence:query :tier :internal)              ; or :name "%SHRINK-VECTOR", :facade t
;;;;   (sbcl-dependence:concerns)                           ; the concerns, with what each covers
;;;;   (sbcl-dependence:rule-ledger)                        ; src/ sites outside the SBCL backend (decision of 2026-12-09)
;;;;   (sbcl-dependence:check :exit nil)                    ; this SBCL against the census, recorded

(defpackage #:cl-xml-vocabularies/sbcl-dependence
  (:use #:cl)
  (:nicknames #:sbcl-dependence)
  (:export #:scan #:scan-text #:read-census #:regenerate #:render
           #:image-verdicts #:version-verdict #:freshness-verdicts
           #:move-verdicts #:facade-verdicts #:render-verdict #:planted-verdicts
           #:architecture-verdicts #:concerns #:query #:record-check #:check-record
           #:cells #:check #:preflight #:*root* #:rule-ledger))

(in-package #:cl-xml-vocabularies/sbcl-dependence)

(defparameter *root*
  (let ((here (or *load-truename* *compile-file-truename*)))
    (and here
         (make-pathname :name nil :type nil :version nil
                        :directory (butlast (pathname-directory here))
                        :defaults here)))
  "The tree this file was loaded from (its tools/ directory's parent): the
   root the census, its document and the scanned directories are read in.")

(defun census-file (&optional (root *root*))
  "The census, data/sbcl-dependence.sexp under ROOT."
  (merge-pathnames "data/sbcl-dependence.sexp" root))

(defun doc-file (&optional (root *root*))
  "The census rendered, docs/sbcl-dependence.md under ROOT."
  (merge-pathnames "docs/sbcl-dependence.md" root))

(defun scanned-directories ()
  "The directories the census reads, relative to the root: the code the
   release loads and the code that gates it."
  '("src/" "tools/" "test/"))

(defun scanned-root-files ()
  "The root files the census reads besides the directories: the system
   definitions, for the contrib modules they REQUIRE."
  '("cl-xml-vocabularies.asd" "cl-xml-vocabularies-tools.asd" "cl-xml-vocabularies-contrib.asd"))

(defun package-tier (package)
  "What SBCL promises about PACKAGE (a name): :EXTENSION, a package the SBCL
   manual documents as its extension interface; :CONTRIB, a contrib
   module's package; :INTERNAL, an implementation package, whose names —
   exported or not — SBCL may change in any release."
  (cond ((member package '("SB-EXT" "SB-THREAD" "SB-ALIEN" "SB-GRAY" "SB-MOP" "SB-UNICODE" "SB-DEBUG")
                 :test #'string=)
         :extension)
        ((member package '("SB-POSIX" "SB-INTROSPECT" "SB-BSD-SOCKETS" "SB-COVER" "SB-MD5"
                           "SB-CONCURRENCY" "SB-SIMD" "SB-SIMD-NEON" "SB-SIMD-AVX2" "SB-ROTATE-BYTE")
                 :test #'string=)
         :contrib)
        (t :internal)))

(defparameter +concerns+
  '((:memory "memory and the collector"
     "how much the heap holds and what a collection keeps or frees: trimming in place, weak references, finalizers, the heap's use, its epoch and its measurement")
    (:storage "raw array storage"
     "an array's storage read or written directly, past the standard accessors: data vectors, fill pointers, machine words, NEON lanes")
    (:numbers "numbers and float bits"
     "IEEE float bits and infinities, the floating-point modes, ratios without a GCD, log10")
    (:control-stack "the control stack"
     "the stack pointer and the thread's stack bounds, for the headroom check that refuses a deep path before it overflows")
    (:introspection "introspection, debugging and coverage"
     "what the code graph, the type graph and the tests ask of compiled code: callers and callees, code objects, frames, wrappers, the MOP, coverage")
    (:compiler "compiler and structure internals"
     "the compiler's global database and its warnings, and defstruct's descriptions of a structure's slots")
    (:reader "the reader and packages"
     "the reader's backquote and interning, package locks and local nicknames")
    (:text "text: Unicode, encodings, streams and digests"
     "Unicode properties and case mapping, external formats and their decoding errors, Gray streams, MD5")
    (:foreign "foreign calls and raw pointers"
     "calling C (sb-alien), system-area pointers, pinning a vector while its address is in use")
    (:os "files, environment, clocks and sockets"
     "the operating system short of processes: system calls on files, the environment, errno, descriptors, clocks, sockets")
    (:processes "processes, signals and the command line"
     "child processes, fork and wait, SIGCHLD, the command line, exiting")
    (:threads "threads, locks, atomics and time bounds"
     "threads, mutexes, semaphores, mailboxes, atomic counters, synchronized tables, timeouts and deadlines")
    (:language "language extensions"
     "extensions to the language itself: declarations, hash-table tests, a random state's seed, CLOS's conditions"))
  "The concerns a census entry is filed under, in the order the summary
   renders them: (KEY TITLE TEXT). A concern is what the engine reaches into
   SBCL FOR (internal record of 2026-12-07, decision of 2026-12-07), read off the entry's :PURPOSE — not
   which part of SBCL explains what the name touches, which is the
   architecture guide's part 6 (+CONCERN-PLACEMENTS+ reconciles the two).
   Every entry carries one :CONCERN, a hand field like :PURPOSE.")

(defun concerns ()
  "The concerns, (KEY TITLE TEXT) each, in their order (+CONCERNS+)."
  +concerns+)

(defun concern-title (concern)
  "CONCERN's title, or NIL when it is no declared concern."
  (second (assoc concern +concerns+)))

(defparameter +concern-placements+
  '((:memory 2 3) (:storage 1) (:numbers 1 5) (:control-stack 2 5)
    (:introspection 1 :debugger) (:compiler 1 4) (:reader :reader-printer)
    (:text :reader-printer) (:foreign 2 :operating-system) (:os :operating-system)
    (:processes :operating-system) (:threads :operating-system) (:language :clos))
  "The reconciliation with the architecture guide's part 6
   (data/sbcl-architecture-anchors.sexp's :ENGINE-NAMES): per concern, the
   placements its internal names have there — a part 1-5 of the guide, or
   the class outside it (:DEBUGGER :OPERATING-SYSTEM :READER-PRINTER :CLOS).
   A name whose concern and placement this does not pair is one of
   +CROSS-PLACEMENTS+ or fails ARCHITECTURE-VERDICTS.")

(defparameter +cross-placements+
  '(("SB-KERNEL:%SHRINK-VECTOR" 1 "an array header's operation, used to give memory back")
    ("SB-KERNEL:%SET-ARRAY-DIMENSION" 1 "an array header's operation, used to give memory back")
    ("SB-KERNEL:%LOG10" :operating-system "the C library's function, used for a number")
    ("SB-VM:LIST-ALLOCATED-OBJECTS" 3 "a heap walk, used to find code objects for the code graph")
    ("SB-SYS:WITH-PINNED-OBJECTS" 3 "the collector's pinning, used to hold a vector still under a raw read"))
  "The internal names whose concern (what the engine uses them for) and
   part-6 placement (what they touch in SBCL) differ, each (NAME PLACEMENT
   WHY): the declared exceptions to +CONCERN-PLACEMENTS+.")

;;; ------------------------------------------------------------------ scan

(defun %read-file (path)
  "The text of PATH, read as UTF-8 (an undecodable octet replaced)."
  (with-open-file (s path :external-format '(:utf-8 :replacement #\?))
    (let* ((buf (make-string (file-length s)))
           (n (read-sequence buf s)))
      (subseq buf 0 n))))

(defun %delimiter-p (c)
  "C ends a token: whitespace, a parenthesis, a quote, a comment."
  (member c '(#\Space #\Tab #\Newline #\Return #\Page #\( #\) #\" #\; #\' #\` #\,)))

(defun %sb-package-name-p (string)
  "STRING (any case) names an SB- package: SB- followed by letters, digits
   and hyphens."
  (and (> (length string) 3)
       (string-equal "SB-" string :end2 3)
       (every (lambda (c) (or (alphanumericp c) (char= c #\-))) string)))

(defun %qualified (token)
  "(values PACKAGE NAME INTERNALP) when TOKEN is a symbol written with an
   SB- package prefix, each upcased as the reader upcases it; else NIL."
  (let ((colon (position #\: token)))
    (when (and colon (plusp colon) (%sb-package-name-p (subseq token 0 colon)))
      (let* ((internal (and (< (1+ colon) (length token)) (char= (char token (1+ colon)) #\:)))
             (name (subseq token (+ colon (if internal 2 1)))))
        (when (and (plusp (length name)) (not (find #\: name)))
          (values (string-upcase (subseq token 0 colon)) (string-upcase name) internal))))))

(defun %module-token (token)
  "The module TOKEN names when it is :SB-X, #:SB-X or SB-X (a string's
   text), upcased; else NIL."
  (let ((bare (string-left-trim "#:" token)))
    (and (%sb-package-name-p bare) (not (find #\: bare)) (string-upcase bare))))

(defparameter +facade-package+ "CL-XML-VOCABULARIES/HOST"
  "The facade's package (src/host/facade.lisp), which src/ writes as HOST:
   through its local nickname, or by its full name.")

(defun %facade-name (token)
  "The name TOKEN writes in the facade's package — HOST:NAME or
   CL-XML-VOCABULARIES/HOST:NAME, one colon or two, any case — upcased;
   else NIL. The one-release alias spellings (internal record of 2026-12-09, decision of 2026-12-09:
   SBCL:NAME and CL-XML-VOCABULARIES/SBCL:NAME) were removed in 0.2.0
   (internal record of 2026-12-14): no package answers to them, so a site written in them does
   not read and is not the census's."
  (let ((colon (position #\: token)))
    (when (and colon (plusp colon)
               (member (subseq token 0 colon)
                       (list "HOST" +facade-package+)
                       :test #'string-equal))
      (let ((name (string-left-trim ":" (subseq token colon))))
        (and (plusp (length name)) (not (find #\: name)) (string-upcase name))))))

(defun scan-text (text &key asd (code-strings t) facade)
  "Every use of an SBCL-specific name in the Lisp source TEXT, read as code:
   comments (; and #| |#), strings and character literals are skipped, so
   a name a docstring or a comment mentions is not a use — except a string
   of code for another image (one holding `(sb-' or `#'sb-', with
   CODE-STRINGS), whose names are read there. Each use is a plist (:KIND
   :PACKAGE :NAME :LINE :HEAD :FORM): :KIND :EXTERNAL (written PKG:NAME),
   :INTERNAL (PKG::NAME), :LOOKUP (found at run time, (FIND-SYMBOL \"NAME\"
   \"SB-PKG\") or (SYMBOL-CALL :SB-PKG :NAME)) or :MODULE (a REQUIRE of an
   SB- module; with ASD true, every SB- name a system definition gives,
   :REQUIRE or :DEPENDS-ON); with FACADE, also :FACADE (a name written in
   the facade's package, HOST:NAME: a reach into SBCL through
   src/host/facade.lisp, internal record of 2026-12-07). :HEAD and :FORM are the enclosing top-level
   form's operator and name, the site the census records (lines move with
   every edit; a form's name does not).
   A use read under reader conditionals carries :CONDITIONS, each (SIGN
   FEATURE-EXPRESSION), SIGN :+ or :- — every #+ / #- whose form encloses it,
   innermost first — and one found in a string of code for another image
   carries :IN-STRING T (internal record of 2026-12-19 S2: what PLATFORM-ABSENT-READ-VERDICTS
   reads). A use under none has neither key, so the census's uses are as
   before."
  (let ((uses '()) (i 0) (n (length text)) (line 1) (depth 0)
        (head nil) (form nil) (want 0) (recent '())
        ;; reader conditionals: PENDING, those read and waiting for their
        ;; form; GUARDS, (CONDITION . DEPTH) for each open list one governs;
        ;; ATOM-GUARD, those governing the token or string being read
        (pending '()) (guards '()) (atom-guard '()) (in-string nil))
    (labels ((peek (k) (and (< (+ i k) n) (char text (+ i k))))
             (advance () (when (char= (char text i) #\Newline) (incf line)) (incf i))
             (emit (kind package name)
               (let ((conditions (append atom-guard (mapcar #'car guards))))
                 (push (append (list :kind kind :package package :name name :line line
                                     :head head :form form)
                               (and conditions (list :conditions conditions))
                               (and in-string (list :in-string t)))
                       uses)))
             (feature-expression ()
               ;; at I, after #+ or #-: the feature expression, as #+ reads
               ;; it (in the keyword package); I left after it
               (loop while (and (< i n) (member (char text i) '(#\Space #\Tab #\Newline #\Return)))
                     do (advance))
               (let ((start i))
                 (if (and (< i n) (char= (char text i) #\())
                     (loop with level = 0
                           do (case (char text i) (#\( (incf level)) (#\) (decf level)))
                              (advance)
                           until (or (zerop level) (>= i n)))
                     (loop while (and (< i n) (not (%delimiter-p (char text i)))) do (advance)))
                 (or (ignore-errors
                      (with-standard-io-syntax
                        (let ((*package* (find-package :keyword)) (*read-eval* nil))
                          (read-from-string (subseq text start i)))))
                     :unreadable-feature)))
             (take-pending ()
               ;; the conditions waiting for a form, given to the one starting
               (prog1 pending (setf pending '())))
             (note-token (kind text)
               ;; the top-level form's head and name
               (when (plusp want)
                 (cond ((not (eq kind :symbol)) (setf want 0))
                       ((= want 2) (setf head (string-downcase text) want 1))
                       (t (setf form (string-downcase text) want 0))))
               (when (eq kind :symbol)
                 (multiple-value-bind (package name internal) (%qualified text)
                   (when package (emit (if internal :internal :external) package name)))
                 ;; a call through the facade (internal record of 2026-12-07), with FACADE
                 (let ((name (and facade (%facade-name text))))
                   (when name (emit :facade +facade-package+ name))))
               ;; a lookup: FIND-SYMBOL "NAME" "SB-PKG" (or :SB-PKG)
               (when (member kind '(:string :symbol))
                 (let ((pkg (and (or (eq kind :string) (member (char text 0) '(#\: #\#)))
                                 (%module-token text))))
                   (destructuring-bind (&optional p1 p2 &rest rest) recent
                     (declare (ignore rest))
                     (when (and pkg p1 p2 (eq (car p1) :string) (eq (car p2) :symbol)
                                (let ((op (string-downcase (cdr p2))))
                                  (some (lambda (s) (let ((at (search s op)))
                                                      (and at (= (+ at (length s)) (length op)))))
                                        '("find-symbol" "find-symbol*"))))
                       (emit :lookup pkg (string-upcase (cdr p1))))
                     ;; SYMBOL-CALL :SB-PKG :NAME (the package first)
                     (when (and p1 p2 (eq (car p2) :symbol)
                                (or (eq kind :string) (eql 0 (position #\: text)))
                                (let ((op (string-downcase (cdr p2))))
                                  (and (>= (length op) 11) (string= "symbol-call" op :start2 (- (length op) 11))))
                                (member (car p1) '(:string :symbol))
                                (or (eq (car p1) :string) (member (char (cdr p1) 0) '(#\: #\#))))
                       (let ((p (%module-token (cdr p1))))
                         (when p (emit :lookup p (string-upcase (string-left-trim "#:" text)))))))))
               ;; a module: REQUIRE :SB-X (in an .asd, any SB- name)
               (let ((module (and (member kind '(:string :symbol)) (%module-token text))))
                 (when (and module
                            (or asd
                                (let ((p1 (first recent)))
                                  (and p1 (eq (car p1) :symbol)
                                       (member (string-downcase (string-left-trim "#:" (cdr p1)))
                                               '("require" "cl:require") :test #'string=)))))
                   (emit :module module module)))
               (push (cons kind text) recent)
               (when (cddr recent) (setf (cdddr recent) nil))))
      (loop while (< i n)
            do (let ((c (char text i)))
                 (cond
                   ((char= c #\;)
                    (loop while (and (< i n) (char/= (char text i) #\Newline)) do (advance)))
                   ((and (char= c #\#) (eql (peek 1) #\|))
                    (advance) (advance)
                    (loop with level = 1
                          while (and (< i n) (plusp level))
                          do (cond ((and (char= (char text i) #\|) (eql (peek 1) #\#))
                                    (decf level) (advance) (advance))
                                   ((and (char= (char text i) #\#) (eql (peek 1) #\|))
                                    (incf level) (advance) (advance))
                                   (t (advance)))))
                   ((and (char= c #\#) (eql (peek 1) #\\))
                    (take-pending)
                    (advance) (advance)
                    (when (< i n) (advance))
                    (loop while (and (< i n) (not (%delimiter-p (char text i)))) do (advance)))
                   ((char= c #\")
                    (advance)
                    (let ((out (make-string-output-stream)))
                      (loop while (and (< i n) (char/= (char text i) #\"))
                            do (when (char= (char text i) #\\) (advance))
                               (when (< i n) (write-char (char text i) out) (advance)))
                      (when (< i n) (advance))
                      (let ((string (get-output-stream-string out)))
                        (setf atom-guard (take-pending))
                        ;; a string of code for another image (a child
                        ;; SBCL's --eval): its names are read there
                        (when (and code-strings (or (search "(sb-" string) (search "#'sb-" string)))
                          (setf in-string t)
                          (dolist (u (scan-text string :code-strings nil))
                            (when (member (getf u :kind) '(:internal :external))
                              (emit (getf u :kind) (getf u :package) (getf u :name))))
                          (setf in-string nil))
                        (note-token :string string)
                        (setf atom-guard '()))))
                   ((or (char= c #\() (and (char= c #\#) (eql (peek 1) #\()))
                    (when (char= c #\#) (advance))
                    (advance)
                    (note-token :open "(")
                    (when (zerop depth) (setf head nil form nil want 2))
                    (dolist (condition (reverse (take-pending)))
                      (push (cons condition depth) guards))
                    (incf depth))
                   ((char= c #\))
                    (advance)
                    (setf depth (max 0 (1- depth)))
                    (setf guards (remove-if (lambda (g) (>= (cdr g) depth)) guards))
                    (note-token :close ")"))
                   ((and (char= c #\#) (member (peek 1) '(#\+ #\-)))
                    ;; a reader conditional: its feature expression read, and
                    ;; kept for the form after it (internal record of 2026-12-19 S2)
                    (let ((sign (if (char= (peek 1) #\+) :+ :-)))
                      (advance) (advance)
                      (setf pending (append pending (list (list sign (feature-expression)))))))
                   ((and (char= c #\#) (member (peek 1) '(#\' #\. #\p #\P)))
                    (advance) (advance))
                   ((or (%delimiter-p c) (char= c #\@))
                    (advance))
                   (t
                    (let ((start i))
                      (loop while (and (< i n) (not (%delimiter-p (char text i))))
                            do (if (char= (char text i) #\|)
                                   (progn (advance)
                                          (loop while (and (< i n) (char/= (char text i) #\|)) do (advance))
                                          (when (< i n) (advance)))
                                   (advance)))
                      (setf atom-guard (take-pending))
                      (note-token :symbol (subseq text start i))
                      (setf atom-guard '()))))))
      (nreverse uses))))

(defun %linked-p (directory parent)
  "True when DIRECTORY (a subdirectory found in PARENT) resolves outside
   PARENT: a symbolic link (the W3C corpora a worktree links in), which the
   census does not walk."
  (let ((true (ignore-errors (namestring (truename directory))))
        (base (ignore-errors (namestring (truename parent)))))
    (or (null true) (null base) (not (eql 0 (search base true))))))

(defun %lisp-files (directory)
  "Every .lisp file under DIRECTORY, never through a symbolic link, sorted."
  (sort (append (mapcar #'namestring (directory (merge-pathnames "*.lisp" directory) :resolve-symlinks nil))
                (loop for sub in (directory (merge-pathnames "*/" directory) :resolve-symlinks nil)
                      unless (%linked-p sub directory)
                        append (%lisp-files sub)))
        #'string<))

(defun %scan-trees (root facade)
  "Every use SCAN-TEXT finds in the trees under ROOT (with FACADE, the calls
   through the facade too), each plist with :FILE, the file's path relative
   to ROOT."
  (let ((base (namestring (truename root))))
    (flet ((rel (path) (let ((p (namestring (truename path))))
                         (if (eql 0 (search base p)) (subseq p (length base)) p))))
      (append
       (loop for name in (scanned-root-files)
             for path = (merge-pathnames name root)
             when (probe-file path)
               append (mapcar (lambda (u) (list* :file name u))
                              (remove :module (scan-text (%read-file path) :asd t)
                                      :key (lambda (u) (getf u :kind)) :test-not #'eq)))
       (loop for dir in (scanned-directories)
             for path = (merge-pathnames dir root)
             when (probe-file path)
               append (loop for file in (%lisp-files path)
                            for rel = (rel file)
                            append (mapcar (lambda (u) (list* :file rel u))
                                           (scan-text (%read-file file) :facade facade))))))))

(defun scan (&optional (root *root*))
  "Every use SCAN-TEXT finds in the trees under ROOT, each plist with :FILE,
   the file's path relative to ROOT."
  (%scan-trees root nil))

(defun scan-with-facade (&optional (root *root*))
  "(values USES FACADE-USES): SCAN's uses, and every call through the
   facade in the same trees (:KIND :FACADE, HOST:NAME), from one reading."
  (let ((all (%scan-trees root t)))
    (values (remove :facade all :key (lambda (u) (getf u :kind)))
            (remove :facade all :key (lambda (u) (getf u :kind)) :test-not #'eq))))

;;; ---------------------------------------------------------------- census

(defun %key (package name)
  "The census key of a name: PACKAGE::NAME as the reader reads it."
  (format nil "~a::~a" package name))

(defun %site (use)
  "The site USE is at: its file and its top-level form."
  (format nil "~a (~@[~a~]~@[ ~a~])" (getf use :file) (getf use :head) (getf use :form)))

(defun group-uses (uses)
  "USES grouped by name: an alist of KEY to (:PACKAGE :NAME :WRITTEN
   :SITES), :WRITTEN the ways the trees write it (:EXTERNAL :INTERNAL
   :LOOKUP :MODULE), :SITES the distinct sites, sorted."
  (let ((table (make-hash-table :test #'equal)) (keys '()))
    (dolist (u uses)
      (let* ((key (if (eq (getf u :kind) :module)
                      (format nil "module ~a" (getf u :name))
                      (%key (getf u :package) (getf u :name))))
             (e (gethash key table)))
        (unless e
          (setf e (list :package (getf u :package) :name (getf u :name) :written '() :sites '())
                (gethash key table) e)
          (push key keys))
        (pushnew (getf u :kind) (getf (gethash key table) :written))
        (pushnew (%site u) (getf (gethash key table) :sites) :test #'string=)))
    (loop for key in (sort keys #'string<)
          for e = (gethash key table)
          collect (cons key (list* :package (getf e :package) :name (getf e :name)
                                   :written (sort (copy-list (getf e :written)) #'string<)
                                   :sites (sort (copy-list (getf e :sites)) #'string<)
                                   nil)))))

(defun entry-key (entry)
  "The census key of ENTRY."
  (if (getf entry :module)
      (format nil "module ~a" (getf entry :module))
      (%key (getf entry :package) (getf entry :name))))

(defun site-wrappers (sites facade-file)
  "The facade's wrappers among SITES: the name of each top-level form in
   FACADE-FILE a site is at (`src/host/facade.lisp (defun %shrink-vector)'
   gives \"%shrink-vector\"), distinct, in order; a form with no name (a
   (setf F) definition) gives none."
  (when facade-file
    (let ((prefix (format nil "~a (" facade-file)) (out '()))
      (dolist (site sites (nreverse out))
        (when (eql 0 (search prefix site))
          (let* ((inner (string-right-trim ")" (subseq site (length prefix))))
                 (space (position #\Space inner)))
            (when space (pushnew (subseq inner (1+ space)) out :test #'string-equal))))))))

(defun through-sites (sites facade-uses facade-file)
  "The sites that reach a name through the facade (internal record of 2026-12-07): every site in
   FACADE-USES (SCAN-WITH-FACADE's second value) that writes one of the
   wrappers SITES has in FACADE-FILE, outside FACADE-FILE, distinct and
   sorted — so src/dom/scaffold.lisp, which writes host:%shrink-vector, is a
   site of SB-KERNEL:%SHRINK-VECTOR."
  (let ((wrappers (site-wrappers sites facade-file)))
    (when wrappers
      (sort (remove-duplicates
             (loop for u in facade-uses
                   when (and (string/= (getf u :file) facade-file)
                             (member (getf u :name) wrappers :test #'string-equal))
                     collect (%site u))
             :test #'string=)
            #'string<))))

(defun %written-name (entry)
  "ENTRY's name as the trees write it, lower case: sb-kernel::%shrink-vector,
   sb-ext:gc, or `module sb-posix'."
  (if (getf entry :module)
      (format nil "module ~(~a~)" (getf entry :module))
      (format nil "~(~a~)~:[:~;::~]~(~a~)" (getf entry :package)
              (member :internal (getf entry :written)) (getf entry :name))))

(defun read-census (&optional (file (census-file)))
  "(values PLIST PROBLEMS): the census FILE read — :SBCL-VERSION, :PLATFORMS,
   :PLATFORM-NOTES, :ENTRIES — and every problem reading it, each a string."
  (handler-case
      (let ((forms (with-open-file (s file :external-format :utf-8)
                     (with-standard-io-syntax
                       (let ((*read-eval* nil) (*package* (find-package :keyword)))
                         (loop for f = (read s nil s) until (eq f s) collect f))))))
        (cond ((/= 1 (length forms))
               (values nil (list (format nil "~a holds ~d forms, not one" (namestring file) (length forms)))))
              ((not (stringp (getf (first forms) :sbcl-version)))
               (values nil (list (format nil "~a names no :SBCL-VERSION" (namestring file)))))
              (t (values (first forms) nil))))
    (error (c) (values nil (list (format nil "~a does not read: ~a" (namestring file) c))))))

(defun symbol-kinds (symbol)
  "What SYMBOL is in this image: a list of :SPECIAL-OPERATOR, :MACRO,
   :FUNCTION, :CONSTANT, :VARIABLE, :CLASS, :TYPE — empty when it is only a
   symbol (a slot name, an alien type's name, a key)."
  (let ((kinds '()))
    (when (fboundp symbol)
      (push (cond ((special-operator-p symbol) :special-operator)
                  ((macro-function symbol) :macro)
                  (t :function))
            kinds))
    (when (boundp symbol)
      (push (if (constantp symbol) :constant :variable) kinds))
    (when (find-class symbol nil) (push :class kinds))
    (when (and (not (find-class symbol nil))
               (ignore-errors (sb-ext:valid-type-specifier-p symbol)))
      (push :type kinds))
    (nreverse kinds)))

(defun image-facts (package name)
  "(:STATUS :HOME :KINDS) of PACKAGE::NAME in this image, or NIL when the
   package or the symbol is missing."
  (let ((p (find-package package)))
    (when p
      (multiple-value-bind (symbol status) (find-symbol name p)
        (when status
          (list :status status
                :home (let ((h (symbol-package symbol))) (and h (package-name h)))
                :kinds (symbol-kinds symbol)))))))

(defun feature-holds-p (expression)
  "True when the feature EXPRESSION (as #+ reads it: a keyword, or :AND /
   :OR / :NOT lists) holds in this image; NIL holds."
  (cond ((null expression) t)
        ((symbolp expression) (and (member expression *features*) t))
        ((eq (first expression) :and) (every #'feature-holds-p (rest expression)))
        ((eq (first expression) :or) (some #'feature-holds-p (rest expression)))
        ((eq (first expression) :not) (not (feature-holds-p (second expression))))
        (t nil)))

(defun %feature-text (expression)
  "The feature EXPRESSION as #+ reads it, lower case, on one line."
  (let ((*print-pretty* nil) (*print-case* :downcase))
    (prin1-to-string expression)))

(defparameter +hand-fields+ '(:feature :optional :used-as :concern :purpose :alternative :pending :ccl)
  "The fields of a census entry REGENERATE carries over from the census it
   replaces (or takes from its HAND argument): written by a person, not read
   off the trees or the image. :CCL is the name's Clozure CL decision
   (internal record of 2026-12-09): (:HOW kind [:NAME \"CCL::X\" :STATUS status]), the kind
   (:EQUAL :PORTABLE :REFUSAL) of the CCL backend's form for the facade
   wrapper that reaches it, the CCL name it calls and that name's status in
   CCL 1.14.")

(defun remove-pending (plist)
  "PLIST without :PENDING: an entry whose name is used is pending no more."
  (loop for (k v) on plist by #'cddr unless (eq k :pending) append (list k v)))

(defun build-census (uses old &key hand facade-uses facade-file)
  "The census entries for USES (SCAN's), each name's image facts read from
   this image — kept from OLD's entry where the name's feature does not
   hold here — and its hand fields from HAND (an alist KEY to plist) over
   OLD's. A name with a wrapper in FACADE-FILE gets :THROUGH, the sites
   that call the wrapper (THROUGH-SITES over FACADE-USES). A PENDING entry
   of OLD (a name a plan not yet on this tree will use) is kept while no
   use of it is found."
  (let ((old-entries (getf old :entries)))
    (flet ((hand-of (key)
             (let ((h (cdr (assoc key hand :test #'string=)))
                   (o (find key old-entries :key #'entry-key :test #'string=)))
               (loop for f in +hand-fields+
                     for v = (if (getf h f) (getf h f) (getf o f))
                     when v append (list f v)))))
      ;; a contrib's names have facts once its module is required
      (loop for (key . g) in (group-uses uses)
            when (and (equal (getf g :written) '(:module))
                      (feature-holds-p (getf (hand-of key) :feature)))
              do (ignore-errors (require (string-downcase (getf g :name)))))
      (append
       (loop for (key . g) in (group-uses uses)
             for module = (equal (getf g :written) '(:module))
             for hf = (hand-of key)
             for o = (find key old-entries :key #'entry-key :test #'string=)
             for facts = (cond (module nil)
                               ((feature-holds-p (getf hf :feature))
                                (or (image-facts (getf g :package) (getf g :name))
                                    (list :status :missing)))
                               (t (list :status (getf o :status) :home (getf o :home)
                                        :kinds (getf o :kinds))))
             collect (append (if module
                                 (list :module (getf g :name))
                                 (list :package (getf g :package) :name (getf g :name)
                                       :tier (package-tier (getf g :package))
                                       :written (getf g :written)))
                             facts
                             (list :sites (getf g :sites))
                             (let ((through (through-sites (getf g :sites) facade-uses facade-file)))
                               (and through (list :through through)))
                             (remove-pending hf)))
       (loop for o in old-entries
             when (and (getf o :pending)
                       (not (assoc (entry-key o) (group-uses uses) :test #'string=)))
               collect (let ((hf (hand-of (entry-key o))))
                         ;; the read-off fields as they were, the hand fields HAND's over OLD's
                         (append (loop for (k v) on o by #'cddr
                                       unless (member k +hand-fields+) append (list k v))
                                 hf)))))))

(defun write-census (census file)
  "Write CENSUS to FILE: a header saying what the file is and how it is
   made, then the one plist, an entry a line group."
  (with-open-file (s file :direction :output :if-exists :supersede :external-format :utf-8)
    (with-standard-io-syntax
      (let ((*package* (find-package :keyword)) (*print-case* :downcase)
            (*print-readably* nil) (*print-right-margin* 100))
        (format s ";;;; data/sbcl-dependence.sexp — the census of every SBCL-specific name src/,~%")
        (format s ";;;; tools/ and test/ use (internal record of 2026-12-02, decision of 2026-12-02), read by tools/sbcl-dependence.lisp~%")
        (format s ";;;; and held against the running SBCL by the dependency-pins label. It is~%")
        (format s ";;;; remade by (cl-xml-vocabularies/sbcl-dependence:regenerate), which keeps each~%")
        (format s ";;;; entry's :feature :optional :used-as :concern :purpose :alternative :pending and :ccl, and the census's~%")
        (format s ";;;; :moves (each (FROM NAME TO): FROM::NAME moved to the exported TO:NAME) and its~%")
        (format s ";;;; :facade (the one src/ file that may name an internal package, internal record of 2026-12-06); the rest~%")
        (format s ";;;; is read off the trees and the image (an entry's :through, the sites that reach it~%")
        (format s ";;;; through a facade wrapper, internal record of 2026-12-07). :checked is the version history, a record per SBCL~%")
        (format s ";;;; version and platform CHECK ran on (RECORD-CHECK). :platform-absent, kept like :moves,~%")
        (format s ";;;; is each (PLATFORM KEY REASON): a name SBCL does not build on PLATFORM, which CHECK~%")
        (format s ";;;; there notes instead of failing (internal record of 2026-12-19). docs/sbcl-dependence.md is its rendering.~%")
        (format s "(:sbcl-version ~s~% :platforms ~s~% :platform-notes~% (~{~s~^~%  ~})~% :moves~% (~{~s~^~%  ~})~% :facade ~s~% :platform-absent~% (~{~s~^~%  ~})~% :checked~% ("
                (getf census :sbcl-version) (getf census :platforms) (getf census :platform-notes)
                (getf census :moves) (getf census :facade) (getf census :platform-absent))
        (loop for (r . more) on (getf census :checked)
              do (format s "(~{~s ~s~^~%   ~})" r)
                 (when more (format s "~%  ")))
        (format s ")~% :entries~% (")
        (loop for (e . more) on (getf census :entries)
              do (format s "(~{~s ~s~^~%   ~})" e)
                 (when more (format s "~%  ")))
        (format s "))~%")))))

;;; ---------------------------------------------------------------- judge

(defun %image-verdicts (census)
  "Each census entry against this image, whatever the platform (IMAGE-VERDICTS
   then reads the census's :PLATFORM-ABSENT): (KEY VERDICT MESSAGE STATE), VERDICT
   :PASS, :FAIL (the package or the name missing; a kind the name had at
   the pin lost, unless the entry's :USED-AS names the kinds its uses
   need and none of those is lost; a name the trees write with one colon no longer external
   in its package; a contrib module that does not REQUIRE), :NOTE (the
   name's status or home differs from the pin's, though every use still
   reads; or an :OPTIONAL name or module is missing, which its sites
   survive) or :SKIP (the entry's feature does not hold here: another
   platform's name). A failure names the sites: they are the files that
   will not load. STATE is what the version history records of the name
   (internal record of 2026-12-07): :RESOLVES, :MOVED (its status or home not the pin's, or
   no longer external), :MISSING (its package, the name or the module
   gone, optional or not), :KIND-CHANGED, or :SKIPPED."
  ;; the modules first: a contrib's package exists once it is required
  (loop for e in (append (remove-if-not (lambda (e) (getf e :module)) (getf census :entries))
                         (remove-if (lambda (e) (getf e :module)) (getf census :entries)))
        for key = (entry-key e)
        for sites = (format nil "~{~a~^; ~}" (getf e :sites))
        collect
        (cond
          ((not (feature-holds-p (getf e :feature)))
           (list key :skip (format nil "~a is read only under ~a, which does not hold here"
                                   key (%feature-text (getf e :feature)))
                 :skipped))
          ((getf e :module)
           (cond ((ignore-errors (require (string-downcase (getf e :module))) t)
                  (list key :pass (format nil "module ~a requires" (getf e :module)) :resolves))
                 ((getf e :optional)
                  (list key :note (format nil "SBCL has no module ~a; optional at ~a: ~a"
                                          (getf e :module) sites (getf e :optional))
                        :missing))
                 (t (list key :fail (format nil "SBCL has no module ~a, which ~a require" (getf e :module) sites)
                          :missing))))
          (t
           (let* ((facts (image-facts (getf e :package) (getf e :name)))
                  (written (getf e :written)))
             (cond
               ((not (find-package (getf e :package)))
                (list key :fail (format nil "SBCL has no package ~a: ~a, read at ~a, does not resolve"
                                        (getf e :package) key sites)
                      :missing))
               ((and (null facts) (getf e :optional))
                (list key :note (format nil "SBCL ~a has no ~a; optional at ~a: ~a"
                                        (lisp-implementation-version) key sites (getf e :optional))
                      :missing))
               ((null facts)
                (list key :fail (format nil "SBCL ~a has no ~a (~(~{~a~^, ~}~) at the pin ~a), read at ~a"
                                        (lisp-implementation-version) key (getf e :kinds)
                                        (getf census :sbcl-version) sites)
                      :missing))
               ((and (member :external written) (not (eq (getf facts :status) :external)))
                (list key :fail (format nil "~a:~a is no longer external (~(~a~)): a one-colon read fails at ~a"
                                        (getf e :package) (getf e :name) (getf facts :status) sites)
                      :moved))
               ((let ((lost (set-difference (getf e :kinds) (getf facts :kinds))))
                  (and lost (or (null (getf e :used-as)) (intersection lost (getf e :used-as)))))
                (list key :fail (format nil "~a is no longer ~(~{~a~^, ~}~) (now ~(~{~a~^, ~}~)), used as one at ~a"
                                        key (set-difference (getf e :kinds) (getf facts :kinds))
                                        (or (getf facts :kinds) '("only a symbol")) sites)
                      :kind-changed))
               ((set-difference (getf e :kinds) (getf facts :kinds))
                (list key :note (format nil "~a is no longer ~(~{~a~^, ~}~) (now ~(~{~a~^, ~}~)); its uses at ~a are as ~(~{~a~^, ~}~) only, which still reads"
                                        key (set-difference (getf e :kinds) (getf facts :kinds))
                                        (or (getf facts :kinds) '("only a symbol")) sites (getf e :used-as))
                      :kind-changed))
               ((or (not (eq (getf facts :status) (getf e :status)))
                    (not (equal (getf facts :home) (getf e :home))))
                (list key :note (format nil "~a is ~(~a~) from ~a here, ~(~a~) from ~a at the pin; every use still reads"
                                        key (getf facts :status) (getf facts :home)
                                        (getf e :status) (getf e :home))
                      :moved))
               (t (list key :pass key :resolves))))))))

(defun image-verdicts (census &key (platform (%platform)))
  "Each census entry against this image on PLATFORM (%PLATFORM's name for
   it): %IMAGE-VERDICTS', read against the census's :PLATFORM-ABSENT
   (internal record of 2026-12-19, internal record of 2026-12-18 R1) — a list of (PLATFORM KEY REASON), each a name
   SBCL does not build on PLATFORM, kept in data, never in code. A listed
   name that FAILS here is a :NOTE in state :PLATFORM-ABSENT, naming the
   reason and what failed; a listed name that does not fail here (it
   resolves, or reads with a note) FAILS — the list stays exactly what is
   absent; a skip stays a skip. A name listed for another platform is
   judged as any name: absent here, it fails."
  (let ((absent (remove platform (getf census :platform-absent) :key #'first :test-not #'string=)))
    (mapcar (lambda (v)
              (destructuring-bind (key verdict message state) v
                (let ((listed (find key absent :key #'second :test #'string=)))
                  (cond ((or (null listed) (eq verdict :skip)) v)
                        ((eq verdict :fail)
                         (list key :note
                               (format nil "~a is absent on ~a (the census's :platform-absent: ~a); here: ~a"
                                       key platform (third listed) message)
                               :platform-absent))
                        (t
                         (list key :fail
                               (format nil "~a is listed absent on ~a (the census's :platform-absent: ~a), but here ~a: remove it from the list"
                                       key platform (third listed)
                                       (if (eq verdict :pass) "it resolves" message))
                               state))))))
            (%image-verdicts census))))

(defparameter +states+ '(:resolves :moved :missing :kind-changed :skipped :platform-absent)
  "What a version-history record holds of each census name (IMAGE-VERDICTS'
   fourth element), each a list of keys in the record (internal record of 2026-12-07);
   :PLATFORM-ABSENT a name the census's :PLATFORM-ABSENT lists for the
   record's platform, which failed there as listed (internal record of 2026-12-19).")

(defun %platform ()
  "This image's platform as the census names platforms: arm64 macOS,
   x86-64 Linux, x86-64 Windows, … (SBCL for Windows's SOFTWARE-TYPE is
   \"Win32\" on x86-64 too, so Windows is named by :WIN32, internal record of 2026-12-18)."
  (format nil "~a ~a"
          (cond ((member :arm64 *features*) "arm64") ((member :x86-64 *features*) "x86-64")
                (t (string-downcase (machine-type))))
          (cond ((member :darwin *features*) "macOS") ((member :linux *features*) "Linux")
                ((member :win32 *features*) "Windows")
                (t (software-type)))))

(defparameter +os-features+
  '(("Windows" :win32)
    ("Linux" :unix :linux :elf)
    ("macOS" :unix :darwin :bsd :mach-o))
  "The operating system's own features in an SBCL built for it, by the second
   word of a census platform name: what a reader conditional asks to tell the
   systems apart (SBCL for Windows has :WIN32 and none of the POSIX ones,
   internal record of 2026-12-18). PLATFORM-FEATURES puts them in place of this image's.")

(defun platform-features (platform &optional (features *features*))
  "*FEATURES* as an SBCL on PLATFORM (a census name, \"x86-64 Windows\") has
   them, as far as reader conditionals tell systems apart: FEATURES without
   any system's or architecture's own, with PLATFORM's (+OS-FEATURES+ and
   :X86-64 or :ARM64). The project's own features stay as they are here."
  (destructuring-bind (&optional arch os) (uiop:split-string platform :separator " ")
    (append (cdr (assoc os +os-features+ :test #'string=))
            (cond ((string= arch "x86-64") '(:x86-64 :64-bit))
                  ((string= arch "arm64") '(:arm64 :64-bit)))
            (set-difference features
                            (list* :x86-64 :x86 :arm64 :arm :ppc64 :ppc :riscv
                                   (loop for (nil . fs) in +os-features+ append fs))))))

(defun read-on-p (use features)
  "True when the reader, with FEATURES, reads USE: every one of its
   :CONDITIONS — (:+ E) read when E holds, (:- E) when it does not — admits
   it."
  (every (lambda (c)
           (destructuring-bind (sign expression) c
             (let ((holds (let ((*features* features)) (feature-holds-p expression))))
               (if (eq sign :+) holds (not holds)))))
         (getf use :conditions)))

(defun platform-absent-read-verdicts (census uses)
  "No file READS a name the census lists :PLATFORM-ABSENT on the platform it
   is absent on (internal record of 2026-12-19 S2, internal record of 2026-12-19 R2 and F4): a name SBCL does not build
   there, written PKG:NAME or PKG::NAME, is a reader error there and the whole
   file does not load — test/hostile-input-corpus.lisp's SB-UNIX:UNIX-GETRUSAGE
   and tools/event-store.lisp's SB-POSIX:TRUNCATE did that on SBCL for Windows,
   seen only when the Windows parity stage ran. Judged here, on any platform,
   from the scan: each use in USES (a SCAN's) of a listed key, written (not
   looked up), is read on the listed platform unless its reader conditionals
   exclude it there (READ-ON-P with PLATFORM-FEATURES). (KEY VERDICT MESSAGE),
   one per listed (PLATFORM KEY): :FAIL naming every site that reads it bare,
   else :PASS counting its guarded reads. A use in a string of code for another
   image (:IN-STRING) is that image's read, not this file's: counted, not
   judged."
  (loop for (platform key) in (getf census :platform-absent)
        for features = (platform-features platform)
        for written = (remove-if-not (lambda (u)
                                       (and (member (getf u :kind) '(:external :internal))
                                            (string= (%key (getf u :package) (getf u :name)) key)))
                                     uses)
        for in-strings = (count-if (lambda (u) (getf u :in-string)) written)
        for bare = (remove-if (lambda (u) (or (getf u :in-string) (not (read-on-p u features)))) written)
        collect (list (format nil "platform-absent read ~a on ~a" key platform)
                      (if bare :fail :pass)
                      (if bare
                          (format nil "~a is absent on ~a (the census's :platform-absent), but ~{~a~^, ~} read~:[s~;~] it bare: the file does not READ there — put each read under a reader conditional that excludes ~a (#-win32), or look it up (FIND-SYMBOL)"
                                  key platform
                                  (mapcar (lambda (u) (format nil "~a line ~d" (%site u) (getf u :line))) bare)
                                  (cdr bare) platform)
                          (format nil "~a, absent on ~a: ~d read~:p, each excluded there by a reader conditional~@[; ~d in strings of code for another image, read there~]"
                                  key platform (- (length written) in-strings) (and (plusp in-strings) in-strings))))))

(defun %today ()
  "Today's date, YYYY-MM-DD."
  (multiple-value-bind (s m h day month year) (get-decoded-time)
    (declare (ignore s m h))
    (format nil "~d-~2,'0d-~2,'0d" year month day)))

(defun check-record (census &key (date (%today)) (platform (%platform)) (source "CHECK"))
  "The version-history record of this image against CENSUS (internal record of 2026-12-07): a
   plist (:SBCL :PLATFORM :DATE :SOURCE :ENTRIES, then per state of
   +STATES+ that any name is in, the sorted keys in it) — the running
   SBCL's version, PLATFORM, DATE, SOURCE (how the record was made) and the
   number of names judged."
  (let ((verdicts (image-verdicts census :platform platform)))
    (append (list :sbcl (lisp-implementation-version) :platform platform :date date
                  :source source :entries (length verdicts))
            (loop for state in +states+
                  for keys = (sort (loop for v in verdicts when (eq (fourth v) state) collect (first v))
                                   #'string<)
                  when keys append (list state keys)))))

(defun add-record (checked record)
  "CHECKED (a census's :CHECKED) with RECORD: in place of the record of the
   same SBCL version and platform, where there is one, else last — a
   version is checked once per platform, the latest check standing."
  (flet ((same (r) (and (equal (getf r :sbcl) (getf record :sbcl))
                        (equal (getf r :platform) (getf record :platform)))))
    (if (some #'same checked)
        (mapcar (lambda (r) (if (same r) record r)) checked)
        (append checked (list record)))))

(defun record-state (record key)
  "The state RECORD holds of the census name KEY (one of +STATES+), or NIL
   when the record does not judge it (a name the census gained since)."
  (find-if (lambda (state) (member key (getf record state) :test #'string=)) +states+))

(defun version-verdict (census &optional (running (lisp-implementation-version)))
  "(KEY VERDICT MESSAGE) for the running SBCL against the census's pinned
   version: :PASS when they are the same, else :NOTE — reported, never a
   failure: the image verdicts decide whether this SBCL serves."
  (let ((pin (getf census :sbcl-version)))
    (if (string= pin running)
        (list "sbcl-version" :pass (format nil "SBCL ~a ~a, the pinned version (docs/sbcl-dependence.md)"
                                           running (machine-type)))
        (list "sbcl-version" :note
              (format nil "SBCL ~a ~a is running; the census (docs/sbcl-dependence.md) is pinned at ~a — an upgrade: follow its UPGRADE section"
                      running (machine-type) pin)))))

(defun freshness-verdicts (census uses &optional (facade-uses nil facade-uses-p))
  "The census against USES (a fresh SCAN): (KEY VERDICT MESSAGE) for every
   name used that the census does not hold, every entry whose ways of
   writing or sites differ from the trees' (with FACADE-USES, the calls
   through the facade SCAN-WITH-FACADE reads, its :THROUGH sites too),
   every entry no longer used
   (unless :PENDING), every pending entry now used, every entry that
   says nothing of what it is for, and every entry filed under no declared
   concern (+CONCERNS+). One :PASS when there is none."
  (let* ((groups (group-uses uses))
         (entries (getf census :entries))
         (problems '())
         (regen "remake it: (cl-xml-vocabularies/sbcl-dependence:regenerate)"))
    (loop for (key . g) in groups
          for e = (find key entries :key #'entry-key :test #'string=)
          do (cond ((null e)
                    (push (format nil "~a is used at ~{~a~^; ~} and the census does not hold it — ~a"
                                  key (getf g :sites) regen)
                          problems))
                   ((getf e :pending)
                    (push (format nil "~a is pending (~a) but now used at ~{~a~^; ~} — ~a"
                                  key (getf e :pending) (getf g :sites) regen)
                          problems))
                   ((not (equal (getf g :sites) (getf e :sites)))
                    (push (format nil "~a: the census's sites are not the trees' (now ~{~a~^; ~}; census ~{~a~^; ~}) — ~a"
                                  key (getf g :sites) (getf e :sites) regen)
                          problems))
                   ((and (not (getf e :module)) (not (equal (getf g :written) (getf e :written))))
                    (push (format nil "~a is written ~(~{~a~^ ~}~) in the trees, ~(~{~a~^ ~}~) in the census — ~a"
                                  key (getf g :written) (getf e :written) regen)
                          problems))
                   ((and facade-uses-p
                         (not (equal (getf e :through)
                                     (through-sites (getf g :sites) facade-uses
                                                    (getf (getf census :facade) :file)))))
                    (push (format nil "~a: the census's sites through the facade are not the trees' (now ~{~a~^; ~}; census ~{~a~^; ~}) — ~a"
                                  key (through-sites (getf g :sites) facade-uses
                                                     (getf (getf census :facade) :file))
                                  (getf e :through) regen)
                          problems))))
    (dolist (e entries)
      (let ((key (entry-key e)))
        (unless (or (getf e :pending) (assoc key groups :test #'string=))
          (push (format nil "~a is in the census but no longer used — ~a" key regen) problems))
        (when (zerop (length (string-trim " " (or (getf e :purpose) ""))))
          (push (format nil "~a says nothing of what it is for (:purpose)" key) problems))
        (cond ((null (getf e :concern))
               (push (format nil "~a is filed under no concern (:concern; one of ~(~{~s~^ ~}~))"
                             key (mapcar #'first +concerns+))
                     problems))
              ((not (concern-title (getf e :concern)))
               (push (format nil "~a is filed under ~s, which is no concern (one of ~(~{~s~^ ~}~))"
                             key (getf e :concern) (mapcar #'first +concerns+))
                     problems)))))
    (if problems
        (mapcar (lambda (p) (list "census-fresh" :fail p)) (nreverse problems))
        (list (list "census-fresh" :pass
                    (format nil "the census holds every SBCL-specific name the trees use: ~d entries"
                            (length entries)))))))

(defun move-verdicts (census uses)
  "One verdict per move in the census's :MOVES, (FROM NAME TO): the
   two-colon spelling FROM::NAME a plan moved off to the exported TO:NAME
   (internal record of 2026-12-02 S2) — :FAIL naming each site that still writes FROM::NAME,
   else :PASS. The moves are the census's own list, not fields of the
   entries, so a census remade after the old spelling came back (the
   entry for TO:NAME gone with its last use) still holds the move."
  (loop for (from name to) in (getf census :moves)
        collect (let* ((old (%key from name))
                       (sites (remove-duplicates
                               (loop for u in uses
                                     when (and (string= (getf u :package) from)
                                               (string= (getf u :name) name)
                                               (eq (getf u :kind) :internal))
                                       collect (%site u))
                               :test #'string=)))
                  (if sites
                      (list (format nil "moved ~a" old) :fail
                            (format nil "~a was moved to ~a:~a; still written at ~{~a~^; ~}"
                                    old to name sites))
                      (list (format nil "moved ~a" old) :pass
                            (format nil "~a is written ~a:~a everywhere" old to name))))))

(defun facade-verdicts (census uses)
  "The facade guard (internal record of 2026-12-06, decision of 2026-12-06). With the census's :FACADE,
   (:FILE F :PACKAGES P), no src/ file but F may name a name of an internal
   package in P (:ALL, every internal package) — written with one colon or
   two, or looked up — so an upgrade that moves an internal name src/ uses
   touches F alone. (KEY VERDICT MESSAGE): a :FAIL per such use in USES (a
   SCAN's), naming its site and the name, else one :PASS; none when the
   census has no facade. tools/ and test/ are not held: they name SBCL's
   internals at their own sites."
  (let ((facade (getf census :facade)))
    (when facade
      (let* ((file (getf facade :file))
             (packages (getf facade :packages))
             (outside (remove-duplicates
                       (loop for u in uses
                             when (and (eql 0 (search "src/" (getf u :file)))
                                       (string/= (getf u :file) file)
                                       (not (eq (getf u :kind) :module))
                                       (eq (package-tier (getf u :package)) :internal)
                                       (or (eq packages :all)
                                           (member (getf u :package) packages :test #'string=)))
                               collect (format nil "~a names ~a" (%site u) (%key (getf u :package) (getf u :name))))
                       :test #'string=)))
        (if outside
            (mapcar (lambda (o)
                      (list "facade" :fail
                            (format nil "~a, an internal SBCL name outside the facade ~a — move it behind the facade" o file)))
                    outside)
            (list (list "facade" :pass
                        (format nil "no src/ file but the facade ~a names ~:[an internal name of ~{~a~^, ~}~;an internal SBCL package~]"
                                file (eq packages :all) (unless (eq packages :all) packages)))))))))

(defun architecture-file (&optional (root *root*))
  "The architecture guide's anchors, data/sbcl-architecture-anchors.sexp
   under ROOT, whose :ENGINE-NAMES is part 6's map."
  (merge-pathnames "data/sbcl-architecture-anchors.sexp" root))

(defun architecture-verdicts (census &key (file (architecture-file))
                                          (rows (ignore-errors
                                                 (with-open-file (s file :external-format :utf-8)
                                                   (with-standard-io-syntax
                                                     (let ((*read-eval* nil) (*package* (find-package :keyword)))
                                                       (getf (read s) :engine-names)))))))
  "The concerns reconciled with the architecture guide's part 6 (internal record of 2026-12-07):
   each internal name of CENSUS that part 6's map (FILE's :ENGINE-NAMES)
   places, against +CONCERN-PLACEMENTS+ — :FAIL when its concern's
   placements do not include its part-6 placement and +CROSS-PLACEMENTS+
   does not declare the pair, or when a declared cross pair is stale (the
   map places the name elsewhere) or needless (the concern pairs it
   already). One :PASS when there is none; a :SKIP when FILE has no map. A
   name the map lacks is the sbcl-architecture label's to name, not this.
   ROWS, the map, is read from FILE unless given (the planted cells')."
  (let ((problems '()))
    (if (null rows)
        (list (list "concern-architecture" :skip
                    (format nil "~a has no part 6 map to reconcile the concerns with" (namestring file))))
        (progn
          (dolist (e (getf census :entries))
            (when (eq (getf e :tier) :internal)
              (let* ((name (format nil "~a:~a" (getf e :package) (getf e :name)))
                     (row (find name rows :key (lambda (r) (getf r :name)) :test #'string=))
                     (placement (and row (or (getf row :part) (getf row :class))))
                     (paired (member placement (rest (assoc (getf e :concern) +concern-placements+))))
                     (cross (assoc name +cross-placements+ :test #'string=)))
                (cond ((null row))
                      ((and cross paired)
                       (push (format nil "~a: the cross pair (~(~s~) ~s) is needless — ~(~s~) pairs ~s already"
                                     name (getf e :concern) placement (getf e :concern) placement)
                             problems))
                      ((and cross (not (eql (second cross) placement)))
                       (push (format nil "~a: the cross pair declares part 6 placement ~s; the map has ~s"
                                     name (second cross) placement)
                             problems))
                      ((or paired cross))
                      (t (push (format nil "~a is filed under ~(~s~) (~a), which part 6's placement ~s does not pair (+CONCERN-PLACEMENTS+; or declare it in +CROSS-PLACEMENTS+)"
                                       name (getf e :concern) (concern-title (getf e :concern)) placement)
                               problems))))))
          (if problems
              (mapcar (lambda (p) (list "concern-architecture" :fail p)) (nreverse problems))
              (list (list "concern-architecture" :pass
                          (format nil "every internal name's concern pairs its part 6 placement (~d declared cross pairs)"
                                  (length +cross-placements+)))))))))

;;; ---------------------------------------------------------------- render

(defun %md (text)
  "TEXT safe in a Markdown table cell."
  (with-output-to-string (s)
    (loop for c across (or text "")
          do (case c
               (#\| (write-string "\\|" s))
               (#\Newline (write-char #\Space s))
               (t (write-char c s))))))

(defun %code (text)
  "TEXT as Markdown code."
  (format nil "`~a`" text))

(defun upgrade-text (census)
  "The UPGRADE section of docs/sbcl-dependence.md, for CENSUS."
  (format nil "## Upgrade

What to run, in order, to move the release to another SBCL. Each step says
what its failures mean; do the next step only when this one is clean.

1. **Ask the census, before anything loads.** With the new SBCL:

       sbcl --non-interactive --load tools/sbcl-dependence.lisp \\
            --eval '(cl-xml-vocabularies/sbcl-dependence:check)'

   It prints the version line and one line per census name that is not as
   it was at ~a, records the result in the census's version history (the
   compatibility matrix above; commit it), and exits non-zero when any FAILS:
   - `SBCL … has no SB-X::NAME …, read at FILES` — the name is gone. Each
     file named will not load (READ refuses to intern into a locked SB-
     package), nor will anything after it in its system. Rewrite those
     sites, with the name's *alternative* below where it has one.
   - `SBCL has no package SB-X` — the package is gone or renamed; every
     name in it, as above.
   - `SB-X:NAME is no longer external` — the trees write it with one colon,
     which no longer reads; write it with two (and say so in the census),
     or use the alternative.
   - `… is no longer FUNCTION/MACRO/VARIABLE/…` — the symbol is there but
     is not what the sites use it as: they will compile with warnings and
     fail when run. Where the entry's *used-as* names the kinds its uses
     are, a lost kind none of them needs is a NOTE instead (2.6.11 dropped
     `SB-EXT:EXIT`'s condition class; every use is a call).
   - `SBCL has no module …` — a contrib is gone; the systems that REQUIRE
     it will not load.
   - A NOTE (the status or home of a name moved, every use still reading;
     or an *optional* name or module missing, which its sites survive)
     needs no change to load; read it as a sign the name is in motion.
   - A SKIP is another platform's name (the feature it is read under does
     not hold): run step 1 on each platform the release is built for (~{~a~^, ~}).
2. **Load the systems cold** (an empty FASL cache): `(asdf:load-system
   \"cl-xml-vocabularies/all\")`, then the test and tools systems. A failure
   here, with step 1 clean, is a change the census cannot see — a name
   whose lambda list, return values or behaviour changed. Read the
   compiler's warnings for the census names first.
3. **Run the dependency-pins label** (the census's cells): the version line
   is a NOTE until step 6; the image cells repeat step 1 inside the gate;
   the platform-dependent behaviour below is where to look when a label
   later disagrees between platforms.
4. **Run the whole gate** (`tools/verify-everything.lisp`, with
   `:include-qt3 t` and `--dynamic-space-size 3072`) on each platform, and
   compare it, label by label and case by case, with the last gate on
   ~a. A red here is behaviour: a float printed or rounded differently, a
   condition class renamed, a performance ratchet moved.
5. **Remake the census**: `(cl-xml-vocabularies/sbcl-dependence:regenerate)`
   in an image of the new SBCL with the systems loaded, on each platform,
   so each name's status, home and kinds are the new version's.
6. **Move the pin**: `:sbcl-version` in data/sbcl-dependence.sexp (then
   regenerate, which re-renders this document), and README's SBCL
   paragraph (the development pin it names). The version line is a pass
   again.

The release supports more than the pin: the latest SBCL and every release
of the 12 months before it (decision of 2026-12-08), gated at each release as
docs/dist-readiness.md says — step 1 (with its record) and the
dependency-pins label on every version of the window, steps 2-4 on the
oldest and the newest. A name that moved inside the window goes through
the facade, found in each home it has had (src/host/facade.lisp, MOVED IN
THE WINDOW), never a feature test scattered in src/.
" (getf census :sbcl-version) (getf census :platforms) (getf census :sbcl-version)))

(defun facade-text (census)
  "The facade section of docs/sbcl-dependence.md for CENSUS, or NIL when
   the census has no :FACADE."
  (let ((facade (getf census :facade)))
    (when facade
      (format nil "## The facade

`src/` names SBCL's internal packages in one file, `~a` (the package
`CL-XML-VOCABULARIES/HOST`; internal record of 2026-12-06, decision of 2026-12-06): an inlined wrapper,
macro, symbol macro, type or constant a name, named as SBCL names it, which
calls an extension or contrib, such as sb-posix, where one serves and says why the
internal name is kept where none does. The dependency-pins label fails when
another `src/` file names ~:[an internal name of ~{~a~^, ~}~;an internal package~]. An upgrade that
moves an internal name `src/` uses is a change to that file alone; `tools/`
and `test/` name internal packages at their own sites, below. The facade is
for upgrade containment only: an inlined wrapper is not a call
`sb-int:encapsulate` or `trace` can see, so it is no place to instrument
the engine.
"
              (getf facade :file) (eq (getf facade :packages) :all)
              (unless (eq (getf facade :packages) :all) (getf facade :packages))))))

(defun %site-files (sites)
  "The distinct files of SITES, in order."
  (let ((out '()))
    (dolist (s sites (nreverse out))
      (pushnew (subseq s 0 (or (position #\Space s) (length s))) out :test #'string=))))

(defparameter +summary-heading+ "## Summary, by concern"
  "The heading of the summary section RENDER writes before the per-package
   census (internal record of 2026-12-07).")

(defun %ccl-cell (entry)
  "ENTRY's Clozure CL cell (internal record of 2026-12-09): its :CCL kind, and the CCL name the
   backend calls with that name's status, or — for an entry with no decision."
  (let ((ccl (getf entry :ccl)))
    (if ccl
        (format nil "~(~a~)~@[: ~a~]" (getf ccl :how)
                (and (getf ccl :name)
                     (format nil "~a (~(~a~))" (%code (string-downcase (getf ccl :name)))
                             (getf ccl :status))))
        "—")))

(defun summary-text (census)
  "The summary section of docs/sbcl-dependence.md for CENSUS (internal record of 2026-12-07,
   decision of 2026-12-07): a count per concern, then the reltable — a row per
   entry, by concern (+CONCERNS+' order), internal names first, then by
   name — of its concern, its name as the trees write it, the facade
   wrapper that names it, its Clozure CL decision (%CCL-CELL), the files that reach it (directly, and through
   the wrapper) and its alternative."
  (let* ((entries (getf census :entries))
         (facade-file (getf (getf census :facade) :file))
         (tier-of (lambda (e) (if (getf e :module) :contrib (getf e :tier)))))
    (with-output-to-string (s)
      (format s "~a

Where the code reaches into SBCL, by what it reaches in FOR: each name and
contrib module the trees use is filed under one concern (its `:concern` in
the census, read off what it is for). A *wrapper* is the facade's form that
names it (`~a`): an engine file reaches the name by calling the wrapper,
written `host:NAME`. Ask the census the same questions in an image:
`(sbcl-dependence:query :concern :memory :stream t)`, or by `:file`,
`:tier`, `:name` or `:facade` (internal record docs/view/instruments/sbcl-dependence.md).

| Concern | What it covers | Names | Internal | Wrapped by the facade |
|---|---|---|---|---|
" +summary-heading+ (or facade-file "—"))
      (loop for (key title text) in +concerns+
            for in = (remove key entries :key (lambda (e) (getf e :concern)) :test-not #'eq)
            do (format s "| ~a | ~a | ~d | ~d | ~d |~%" title (%md text) (length in)
                       (count :internal in :key tier-of)
                       (count-if (lambda (e) (site-wrappers (getf e :sites) facade-file)) in)))
      (format s "~%| Concern | SBCL name | Facade wrapper | Clozure CL | Reached from | Alternative |~%|---|---|---|---|---|---|~%")
      (loop for (key title) in +concerns+
            for in = (stable-sort (sort (remove key entries :key (lambda (e) (getf e :concern)) :test-not #'eq)
                                        #'string< :key #'entry-key)
                                  #'< :key (lambda (e) (position (funcall tier-of e) '(:internal :extension :contrib))))
            do (dolist (e in)
                 (let ((wrappers (site-wrappers (getf e :sites) facade-file))
                       (direct (remove facade-file (%site-files (getf e :sites)) :test #'equal)))
                   (format s "| ~a | ~a | ~:[—~;~:*~{`host:~(~a~)`~^, ~}~] | ~a | ~a | ~a |~%"
                           title (%code (%written-name e)) wrappers (%ccl-cell e)
                           (%md (format nil "~@[~{~a~^, ~}~]~:[~;; ~]~@[through the facade: ~{~a~^, ~}~]"
                                        direct (and direct (getf e :through))
                                        (%site-files (getf e :through))))
                           (%md (or (getf e :alternative) "—")))))))))

(defparameter +matrix-heading+ "## Compatibility, by SBCL version"
  "The heading of the version history's section RENDER writes after the
   summary (internal record of 2026-12-07).")

(defun matrix-cell (record entries)
  "The matrix's cell for RECORD over ENTRIES (one concern's): `ok' when
   none of them is missing, moved or changed in kind, else the count of
   each; then, in brackets, the names absent on the record's platform as
   the census lists them (internal record of 2026-12-19), the names the record skipped (another
   platform's) and those it does not judge (added since)."
  (let* ((states (mapcar (lambda (e) (record-state record (entry-key e))) entries))
         (bad (loop for (state label) in '((:missing "missing") (:moved "moved") (:kind-changed "kind changed"))
                    for n = (count state states)
                    when (plusp n) collect (format nil "**~d ~a**" n label)))
         (absent (count :platform-absent states))
         (skipped (count :skipped states))
         (unchecked (count nil states)))
    (format nil "~:[ok~;~:*~{~a~^, ~}~]~:[~; (~:*~{~a~^, ~})~]"
            bad
            (append (and (plusp absent) (list (format nil "~d absent on the platform" absent)))
                    (and (plusp skipped) (list (format nil "~d skipped" skipped)))
                    (and (plusp unchecked) (list (format nil "~d not checked" unchecked)))))))

(defun matrix-text (census)
  "The version history's section of docs/sbcl-dependence.md for CENSUS
   (internal record of 2026-12-07): the records of :CHECKED (one per SBCL version and platform
   CHECK ran on), the compatibility matrix — a row per concern, a column
   per record, MATRIX-CELL each — and, per record, every name it found
   missing, moved or changed in kind."
  (let ((checked (getf census :checked))
        (entries (getf census :entries)))
    (with-output-to-string (s)
      (format s "~a

Each SBCL version and platform the census has been checked against: `CHECK`
(the upgrade's step 1) appends a record to the census's `:checked` — or
replaces the record of the same version and platform — and re-renders this
document. A cell is `ok` when every name of that concern resolved as it did
at the pin; otherwise it counts the names **missing**, **moved** (status or
home changed, or no longer external) or **changed in kind**, then, in
brackets, the names absent on the platform (listed below: SBCL does not
build them there, so `CHECK` notes them instead of failing), the names
skipped (read only on another platform) and those not checked (added to
the census since).
" +matrix-heading+)
      (when (getf census :platform-absent)
        (format s "~%Names SBCL does not build on a platform, the census's `:platform-absent` (internal record of 2026-12-19): on that platform `CHECK` notes each instead of failing it, and fails it if it resolves; on every other platform it is judged as any name.~%~%| Platform | Name | Why |~%|---|---|---|~%")
        (loop for (platform key reason) in (getf census :platform-absent)
              for e = (find key (getf census :entries) :key #'entry-key :test #'string=)
              do (format s "| ~a | ~a | ~a |~%" platform
                         (%code (if e (%written-name e) (string-downcase key))) (%md reason))))
      (if (null checked)
          (format s "~%No version has been checked yet: run step 1 of the upgrade below.~%")
          (progn
            (format s "~%| SBCL | Platform | Checked | Names | Resolve | Skipped | Source |~%|---|---|---|---|---|---|---|~%")
            (dolist (r checked)
              (format s "| ~a | ~a | ~a | ~d | ~d | ~d | ~a |~%"
                      (getf r :sbcl) (getf r :platform) (getf r :date) (getf r :entries)
                      (length (getf r :resolves)) (length (getf r :skipped)) (%md (getf r :source))))
            (format s "~%| Concern ~{| ~a ~}|~%|---~{~*|---~}|~%"
                    (mapcar (lambda (r) (format nil "~a ~a" (getf r :sbcl) (getf r :platform))) checked)
                    checked)
            (loop for (key title) in +concerns+
                  for in = (remove key entries :key (lambda (e) (getf e :concern)) :test-not #'eq)
                  do (format s "| ~a ~{| ~a ~}|~%" title
                             (mapcar (lambda (r) (matrix-cell r in)) checked)))
            (let ((departures
                    (loop for r in checked
                          append (loop for state in '(:missing :moved :kind-changed)
                                       append (loop for key in (getf r state)
                                                    for e = (find key entries :key #'entry-key :test #'string=)
                                                    collect (format nil "- SBCL ~a, ~a: ~a ~a~@[ (~a)~]"
                                                                    (getf r :sbcl) (getf r :platform)
                                                                    (%code (if e (%written-name e) (string-downcase key)))
                                                                    (string-downcase (substitute #\Space #\- (symbol-name state)))
                                                                    (and e (concern-title (getf e :concern)))))))))
              (when departures
                (format s "~%Names not as they were at the pin:~%~%~{~a~%~}" departures))))))))

(defun render (census)
  "docs/sbcl-dependence.md for CENSUS, as a string."
  (let* ((entries (getf census :entries))
         (names (remove-if (lambda (e) (or (getf e :module) (getf e :pending))) entries))
         (modules (remove-if-not (lambda (e) (getf e :module)) entries))
         (pending (remove-if-not (lambda (e) (getf e :pending)) entries))
         (packages (sort (remove-duplicates (mapcar (lambda (e) (getf e :package)) names) :test #'string=)
                         #'string<)))
    (with-output-to-string (s)
      (format s "<!-- made: generated -->
# SBCL dependence

The release is built and gated on **SBCL ~a** (~{~a~^, ~}).
This document is the census of every SBCL-specific name `src/`, `tools/`
and `test/` use — the exported extensions and the internal names alike —
and what to do when SBCL changes. It is rendered from
`data/sbcl-dependence.sexp` by `tools/sbcl-dependence.lisp` (internal record of 2026-12-02,
decision of 2026-12-02), which also reads the trees: the dependency-pins label fails
when a name the trees use is not in the census, when a site moves without
it, and when this document is not the census's rendering.

The same label holds the census against the running SBCL: a different
version is reported (a NOTE), and a census name that does not resolve in
the image — a package, a symbol, a kind it had at ~a, a one-colon name no
longer external — fails, naming the files that read it. `RUN-ALL` asks the
same question before it loads anything, so an upgrade that drops a name is
named ahead of the load failures it causes.

**Interface**, per package: *extension* — a package the SBCL manual
documents as its extension interface; *contrib* — a contrib module's
package; *internal* — an implementation package, whose names, exported or
not, SBCL may change in any release. **Status** is the name's status in its
package at ~a: *external* (exported), *inherited* (another package's
external symbol, written through this one) or *internal*.

~a
~a
~@[~a~%~]~a
## Platform-dependent behaviour

~{- ~a~%~}
## Contrib modules

| Module | For | Required at |
|---|---|---|
~{~a~}
## Names, by package

~d names in ~d packages: ~d in internal packages (~d written with two colons), ~d in extension and contrib packages.
"
              (getf census :sbcl-version) (getf census :platforms) (getf census :sbcl-version)
              (getf census :sbcl-version)
              (summary-text census)
              (matrix-text census)
              (facade-text census)
              (upgrade-text census)
              (getf census :platform-notes)
              (loop for m in modules
                    collect (format nil "| ~a | ~a~@[ *(read under `~a`)*~] | ~a |~%"
                                    (%code (string-downcase (getf m :module)))
                                    (%md (getf m :purpose))
                                    (and (getf m :feature) (%feature-text (getf m :feature)))
                                    (%md (format nil "~{~a~^; ~}" (getf m :sites)))))
              (length names) (length packages)
              (count :internal names :key (lambda (e) (getf e :tier)))
              (count-if (lambda (e) (member :internal (getf e :written))) names)
              (count :internal names :key (lambda (e) (getf e :tier)) :test-not #'eq))
      (dolist (p packages)
        (let ((in (remove p names :key (lambda (e) (getf e :package)) :test-not #'string=)))
          (format s "~%### ~a — ~(~a~)~%~%| Name | Written | Status | Kind | For | Alternative | Sites |~%|---|---|---|---|---|---|---|~%"
                  p (package-tier p))
          (dolist (e in)
            (format s "| ~a | ~(~{~a~^, ~}~) | ~(~a~)~@[ (~a)~] | ~(~{~a~^, ~}~) | ~a~@[ *(read under `~a`; not in an image where that does not hold)*~] | ~a | ~a |~%"
                    (%code (format nil "~(~a~)~:[:~;::~]~(~a~)" p
                                   (member :internal (getf e :written)) (getf e :name)))
                    (getf e :written)
                    (or (getf e :status) "—")
                    (and (getf e :home) (string/= (getf e :home) p) (getf e :home))
                    (cond ((getf e :kinds)) ((getf e :status) '("symbol")) (t '("—")))
                    (%md (getf e :purpose))
                    (and (getf e :feature) (%feature-text (getf e :feature)))
                    (%md (or (getf e :alternative) "—"))
                    (%md (format nil "~{~a~^; ~}" (getf e :sites)))))))
      (when (getf census :moves)
        (format s "~%## Moved to exported names~%~%Internal spellings moved to the exported name of the same symbol (internal record of 2026-12-02): the compiled code is the same, and the dependency-pins label refuses the old spelling anywhere in the trees.~%~%| Was | Now |~%|---|---|~%")
        (loop for (from name to) in (getf census :moves)
              do (format s "| ~a | ~a |~%" (%code (format nil "~(~a::~a~)" from name))
                         (%code (format nil "~(~a:~a~)" to name)))))
      (when pending
        (format s "~%## Pending~%~%Names a plan not yet on this tree uses; each is held against the image like the rest.~%~%| Name | Status | Kind | For | Alternative | Pending |~%|---|---|---|---|---|---|~%")
        (dolist (e pending)
          (format s "| ~a | ~(~a~) | ~(~{~a~^, ~}~) | ~a | ~a | ~a |~%"
                  (%code (format nil "~(~a::~a~)" (getf e :package) (getf e :name)))
                  (getf e :status) (or (getf e :kinds) '("symbol"))
                  (%md (getf e :purpose)) (%md (or (getf e :alternative) "—")) (%md (getf e :pending))))))))

(defun render-verdict (census &optional (file (doc-file)))
  "(KEY VERDICT MESSAGE): :PASS when FILE is CENSUS rendered, else :FAIL
   naming the first line that differs."
  (let ((want (render census))
        (have (and (probe-file file) (%read-file file))))
    (if (equal want have)
        (list "census-rendered" :pass (format nil "~a is the census rendered" (namestring file)))
        (list "census-rendered" :fail
              (if have
                  (let ((at (or (mismatch want have) 0)))
                    (format nil "~a is not the census rendered (first difference at line ~d) — (cl-xml-vocabularies/sbcl-dependence:regenerate)"
                            (namestring file) (1+ (count #\Newline want :end (min at (length want))))))
                  (format nil "~a is missing — (cl-xml-vocabularies/sbcl-dependence:regenerate)" (namestring file)))))))

(defun sections-verdicts (census)
  "The rendering's door sections (internal record of 2026-12-07): (KEY VERDICT MESSAGE) — :FAIL
   when RENDER of CENSUS lacks the compatibility matrix or the summary by
   concern, or places either after
   the per-package census, or when an entry's name is not in it; :PASS
   otherwise. The render-verdict holds the document to the rendering; this
   holds the rendering to what the door promises."
  (let* ((text (render census))
         (summary (search +summary-heading+ text))
         (packages (search "## Names, by package" text))
         (section (and summary packages (< summary packages) (subseq text summary packages)))
         (missing (and section
                       (loop for e in (getf census :entries)
                             unless (search (%code (%written-name e)) section)
                               collect (entry-key e)))))
    (cond ((not (search +matrix-heading+ text :end2 (or packages (length text))))
           (list (list "census-summary" :fail (format nil "the rendering has no `~a' section before the per-package census" +matrix-heading+))))
          ((null summary)
           (list (list "census-summary" :fail (format nil "the rendering has no `~a' section" +summary-heading+))))
          ((null section)
           (list (list "census-summary" :fail (format nil "the rendering's `~a' does not come before the per-package census" +summary-heading+))))
          (missing
           (list (list "census-summary" :fail (format nil "the summary by concern lacks ~{~a~^, ~}" missing))))
          (t (list (list "census-summary" :pass
                         (format nil "the rendering opens with the summary by concern: ~d entries in ~d concerns"
                                 (length (getf census :entries)) (length +concerns+))))))))

(defun readme-verdict (census &optional (file (merge-pathnames "README.md" *root*)))
  "(KEY VERDICT MESSAGE): :PASS when README FILE names the census's pinned
   SBCL version as the development pin (`development pin is SBCL 2.6.9',
   README's own wording since internal record of 2026-12-08: the release supports a window of
   versions, decision of 2026-12-08, and development and every performance number
   use the pin) and points at docs/sbcl-dependence.md, else :FAIL naming
   what it lacks — so a pin moved in the census and not in README (UPGRADE
   step 6 half done) is red."
  (let* ((text (and (probe-file file) (%read-file file)))
         (stated (format nil "development pin is SBCL ~a" (getf census :sbcl-version)))
         (lacks (append (and (not (and text (search stated text))) (list (format nil "`~a'" stated)))
                        (and (not (and text (search "docs/sbcl-dependence.md" text)))
                             (list "a pointer to docs/sbcl-dependence.md")))))
    (if lacks
        (list "census-readme" :fail (format nil "~a does not give ~{~a~^ or ~}" (namestring file) lacks))
        (list "census-readme" :pass (format nil "~a states ~a and points at docs/sbcl-dependence.md"
                                            (namestring file) stated)))))

(defun regenerate (&key (root *root*) hand (sbcl-version nil) platforms platform-notes moves facade)
  "Remake the census under ROOT from a fresh SCAN and this image (hand
   fields kept from the census it replaces, or taken from HAND), and
   render docs/sbcl-dependence.md from it. SBCL-VERSION, PLATFORMS,
   PLATFORM-NOTES and FACADE (:FILE F :PACKAGES P, FACADE-VERDICTS's) replace
   the census's own when given; MOVES, each (FROM NAME TO), are added to
   its :MOVES. Returns the census."
  (let* ((old (ignore-errors (read-census (census-file root))))
         (facade (or facade (getf old :facade)))
         (census (multiple-value-bind (uses facade-uses) (scan-with-facade root)
                   (list :sbcl-version (or sbcl-version (getf old :sbcl-version) (lisp-implementation-version))
                         :platforms (or platforms (getf old :platforms))
                         :platform-notes (or platform-notes (getf old :platform-notes))
                         :moves (remove-duplicates (append (getf old :moves) moves) :test #'equal :from-end t)
                         :facade facade
                         :platform-absent (getf old :platform-absent)
                         :checked (getf old :checked)
                         :entries (build-census uses old :hand hand :facade-uses facade-uses
                                                         :facade-file (getf facade :file))))))
    (write-census census (census-file root))
    (with-open-file (s (doc-file root) :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string (render census) s))
    census))

(defun record-check (&key (root *root*) (source "CHECK") (date (%today)) (platform (%platform)))
  "The version history's writer (internal record of 2026-12-07): this image's record against
   the census under ROOT (CHECK-RECORD) added to its :CHECKED (ADD-RECORD:
   the record of the same SBCL version and platform replaced), the census
   written and docs/sbcl-dependence.md re-rendered — nothing else in the
   census changes. CHECK calls it. Returns the record, or NIL when the
   census does not read."
  (let ((census (read-census (census-file root))))
    (when census
      (let* ((record (check-record census :date date :platform platform :source source))
             (census (list* :checked (add-record (getf census :checked) record) census)))
        (write-census census (census-file root))
        (with-open-file (s (doc-file root) :direction :output :if-exists :supersede :external-format :utf-8)
          (write-string (render census) s))
        record))))

(defun %site-file-p (file site)
  "True when SITE (`FILE (HEAD NAME)') is in FILE."
  (and (> (length site) (length file))
       (string= file site :end2 (length file))
       (char= (char site (length file)) #\Space)))

(defun query (&key concern file tier name (facade nil facade-p) census stream)
  "The door to the census (internal record of 2026-12-07, decision of 2026-12-07): the entries that
   answer every criterion given — CONCERN (a key of +CONCERNS+, e.g.
   :MEMORY); FILE (a path from the root, e.g. \"src/dom/scaffold.lisp\":
   the names that file reaches, directly or through a facade wrapper);
   TIER (:INTERNAL :EXTENSION :CONTRIB; a module is :CONTRIB); NAME (a
   name with or without its package, \"%SHRINK-VECTOR\" or
   \"sb-kernel::%shrink-vector\", a facade wrapper's name, or a module's,
   any case); FACADE (true: the names src/ reaches through
   src/host/facade.lisp; NIL given: the rest). With none, every entry.
   CENSUS is the census read from data/sbcl-dependence.sexp unless given.
   With STREAM, each answer is also printed there, a few lines each.

   Unit: one answer per census ENTRY — an SBCL name or a contrib module —
   never per site: a name a file reaches at three sites is one answer. An
   answer is a plist (:KEY :NAME :CONCERN :TIER :WRAPPERS :SITES :THROUGH
   :PURPOSE :ALTERNATIVE): :NAME as the trees write it, :WRAPPERS the
   facade's forms that name it, :SITES where the trees name it, :THROUGH
   where they reach it through a wrapper; in census order (by package,
   then name; the modules last)."
  (let* ((census (or census
                     (multiple-value-bind (c problems) (read-census)
                       (or c (error "The census does not read: ~{~a~^; ~}" problems)))))
         (facade-file (getf (getf census :facade) :file))
         (answers
           (loop for e in (getf census :entries)
                 for wrappers = (site-wrappers (getf e :sites) facade-file)
                 for e-tier = (if (getf e :module) :contrib (getf e :tier))
                 when (and (or (null concern) (eq concern (getf e :concern)))
                           (or (null tier) (eq tier e-tier))
                           (or (not facade-p) (if facade wrappers (not wrappers)))
                           (or (null file)
                               (some (lambda (s) (%site-file-p file s))
                                     (append (getf e :sites) (getf e :through))))
                           (or (null name)
                               (let ((bare (string-left-trim ":" (subseq name (or (position #\: name) 0)))))
                                 (or (string-equal name (entry-key e))
                                     (string-equal name (%written-name e))
                                     (and (not (find #\: name))
                                          (or (string-equal name (or (getf e :name) ""))
                                              (string-equal name (or (getf e :module) ""))
                                              (member name wrappers :test #'string-equal)))
                                     (and (find #\: name)
                                          (string-equal bare (or (getf e :name) ""))
                                          (string-equal (subseq name 0 (position #\: name))
                                                        (or (getf e :package) "")))))))
                   collect (list :key (entry-key e) :name (%written-name e)
                                 :concern (getf e :concern) :tier e-tier :wrappers wrappers
                                 :sites (getf e :sites) :through (getf e :through)
                                 :purpose (getf e :purpose) :alternative (getf e :alternative)))))
    (when stream
      (dolist (a answers)
        (format stream "~&~a  [~a; ~(~a~)]~@[  facade: ~{host:~(~a~)~^, ~}~]~%  for: ~a~@[~%  alternative: ~a~]~%  sites: ~{~a~^; ~}~@[~%  through the facade: ~{~a~^; ~}~]~%"
                (getf a :name) (concern-title (getf a :concern)) (getf a :tier) (getf a :wrappers)
                (getf a :purpose) (getf a :alternative) (getf a :sites) (getf a :through)))
      (format stream "~&~d answer~:p~%" (length answers)))
    answers))

(defun query-verdicts (census)
  "QUERY's cells on known entries of CENSUS (internal record of 2026-12-07): (KEY VERDICT
   MESSAGE) each — :CONCERN :MEMORY holds %SHRINK-VECTOR (through its
   facade wrapper) and internal record of 2026-12-07's weak vector; :FILE src/dom/scaffold.lisp
   holds both only through the facade (the weak vector since internal record of 2026-12-08),
   and NATIVE-NAMESTRING through it too (since internal record of 2026-12-12); :NAME \"%SHRINK-VECTOR\"
   is one answer, wrapped by %shrink-vector; :TIER :INTERNAL answers every
   internal entry; :FACADE T and :FACADE NIL split the census, and every
   wrapped answer has a site in the facade."
  (flet ((keys (answers) (mapcar (lambda (a) (getf a :key)) answers))
         (cell (label ok detail) (list (format nil "query: ~a" label) (if ok :pass :fail)
                                       (if ok label (format nil "~a — got ~s" label detail)))))
    (let* ((memory (query :concern :memory :census census))
           (scaffold (query :file "src/dom/scaffold.lisp" :census census))
           (shrink (query :name "%SHRINK-VECTOR" :census census))
           (internal (query :tier :internal :census census))
           (wrapped (query :facade t :census census))
           (bare (query :facade nil :census census))
           (facade-file (getf (getf census :facade) :file))
           (sv "SB-KERNEL::%SHRINK-VECTOR") (wv "SB-EXT::MAKE-WEAK-VECTOR")
           (nn "SB-EXT::NATIVE-NAMESTRING"))
      (list
       (cell ":concern :memory holds %SHRINK-VECTOR and MAKE-WEAK-VECTOR"
             (subsetp (list sv wv) (keys memory) :test #'string=) (keys memory))
       ;; internal record of 2026-12-08: the weak vector moved behind the facade (its home
       ;; moved at SBCL 2.6.11); internal record of 2026-12-12: NATIVE-NAMESTRING too, so
       ;; Clozure CL reads the file
       (cell ":file src/dom/scaffold.lisp holds %SHRINK-VECTOR, MAKE-WEAK-VECTOR and NATIVE-NAMESTRING through the facade"
             (flet ((answer (key) (find key scaffold :key (lambda (a) (getf a :key)) :test #'string=))
                    (in-scaffold (sites) (some (lambda (x) (%site-file-p "src/dom/scaffold.lisp" x)) sites)))
               (let ((s (answer sv)) (w (answer wv)) (n (answer nn)))
                 (and s w n
                      (in-scaffold (getf s :through)) (not (in-scaffold (getf s :sites)))
                      (in-scaffold (getf w :through)) (not (in-scaffold (getf w :sites)))
                      (in-scaffold (getf n :through)) (not (in-scaffold (getf n :sites)))
                      t)))
             (keys scaffold))
       (cell ":name \"%SHRINK-VECTOR\" is one answer, wrapped by the facade's %shrink-vector"
             (and (equal (keys shrink) (list sv))
                  (equalp (getf (first shrink) :wrappers) '("%shrink-vector")))
             shrink)
       (cell ":tier :internal answers every internal entry"
             (= (length internal) (count :internal (getf census :entries) :key (lambda (e) (getf e :tier))))
             (length internal))
       (cell ":facade t and :facade nil split the census; every wrapped answer has a facade site"
             (and (= (+ (length wrapped) (length bare)) (length (getf census :entries)))
                  (null (intersection (keys wrapped) (keys bare) :test #'string=))
                  (every (lambda (a) (some (lambda (s) (%site-file-p facade-file s)) (getf a :sites))) wrapped)
                  (plusp (length wrapped)))
             (list (length wrapped) (length bare)))))))

(defun history-verdicts (census)
  "The version history's cells on CENSUS (internal record of 2026-12-07): (KEY VERDICT MESSAGE)
   — :PASS when the pinned version has a record on some platform that finds
   no name missing, moved or changed in kind, and the matrix shows that
   column `ok' in every concern; :FAIL naming what is not so. The pin is
   the version the release is gated on: it must have been CHECKed."
  (let* ((pin (getf census :sbcl-version))
         (records (remove pin (getf census :checked) :key (lambda (r) (getf r :sbcl)) :test-not #'equal))
         (clean (remove-if (lambda (r) (or (getf r :missing) (getf r :moved) (getf r :kind-changed))) records))
         (entries (getf census :entries)))
    (cond ((null records)
           (list (list "census-history" :fail
                       (format nil "the pinned SBCL ~a has no record in the census's :checked — run (sbcl-dependence:check) on it" pin))))
          ((null clean)
           (list (list "census-history" :fail
                       (format nil "every record of the pinned SBCL ~a finds a name missing, moved or changed in kind: ~{~a~^; ~}"
                               pin (mapcar (lambda (r) (getf r :platform)) records)))))
          (t
           (let ((not-ok (loop for r in clean
                               append (loop for (key title) in +concerns+
                                            for cell = (matrix-cell r (remove key entries :key (lambda (e) (getf e :concern))
                                                                                          :test-not #'eq))
                                            unless (eql 0 (search "ok" cell))
                                              collect (format nil "~a ~a: ~a is `~a'" pin (getf r :platform) title cell)))))
             (if not-ok
                 (mapcar (lambda (m) (list "census-history" :fail m)) not-ok)
                 (list (list "census-history" :pass
                             (format nil "the pinned SBCL ~a is checked on ~{~a~^, ~}: ok in every concern"
                                     pin (mapcar (lambda (r) (getf r :platform)) clean))))))))))

(defun %dotted-definition-lines (text)
  "The lines of the Lisp source TEXT, read as code (comments, strings and
   character literals skipped), where a list's head is a symbol whose name
   begins DEF, a keyword too, and what follows it after a dot is a form:
   `(:default-collation . ,(lambda (ir) ...))'. SBCL 2.5.11 to 2.6.2 take
   such a list for a definition when naming the component of a lambda
   inside it, and fail to compile the file (lp#2143114, fixed in 2.6.3;
   internal record of 2026-12-08 S2). An atom after the dot, (:default . 3), encloses no
   lambda and is not counted."
  (let ((n (length text)) (i 0) (line 1) (hits '()))
    (flet ((at (k) (and (< k n) (char text k)))
           (blank-p (c) (member c '(#\Space #\Tab #\Newline #\Return #\Page))))
      (loop while (< i n)
            do (let ((c (char text i)))
                 (cond
                   ((char= c #\Newline) (incf line) (incf i))
                   ((char= c #\;)
                    (loop while (and (< i n) (char/= (char text i) #\Newline)) do (incf i)))
                   ((and (char= c #\#) (eql (at (1+ i)) #\|))
                    (incf i 2)
                    (loop with level = 1
                          while (and (< i n) (plusp level))
                          do (cond ((and (char= (char text i) #\|) (eql (at (1+ i)) #\#))
                                    (decf level) (incf i 2))
                                   ((and (char= (char text i) #\#) (eql (at (1+ i)) #\|))
                                    (incf level) (incf i 2))
                                   (t (when (char= (char text i) #\Newline) (incf line))
                                      (incf i)))))
                   ((and (char= c #\#) (eql (at (1+ i)) #\\))
                    (incf i 3)
                    (loop while (and (< i n) (not (%delimiter-p (char text i)))) do (incf i)))
                   ((char= c #\")
                    (incf i)
                    (loop while (and (< i n) (char/= (char text i) #\"))
                          do (when (char= (char text i) #\\) (incf i))
                             (when (and (< i n) (char= (char text i) #\Newline)) (incf line))
                             (incf i))
                    (incf i))
                   ((char= c #\()
                    (incf i)
                    (let* ((start (if (eql (at i) #\:) (1+ i) i))
                           (end (or (position-if #'%delimiter-p text :start start) n)))
                      (when (and (>= (- end start) 3) (string-equal "DEF" text :start2 start :end2 (+ start 3)))
                        (let ((k (or (position-if-not #'blank-p text :start end) n)))
                          (when (and (eql (at k) #\.) (or (null (at (1+ k))) (%delimiter-p (at (1+ k)))))
                            (let ((k (or (position-if-not #'blank-p text :start (1+ k)) n)))
                              (when (member (at k) '(#\, #\( #\# #\`))
                                (push line hits))))))))
                   (t (incf i)))))
      (nreverse hits))))

(defun dotted-definition-verdicts (&optional (root *root*))
  "(KEY VERDICT MESSAGE) for the trees under ROOT (SCANNED-DIRECTORIES):
   one :FAIL per line %DOTTED-DEFINITION-LINES finds, naming the file and
   the line, else one :PASS — the window reaches back to SBCL 2.5.11, which
   does not compile such a file (internal record of 2026-12-08 S2)."
  (let* ((base (namestring (truename root)))
         (hits (loop for dir in (scanned-directories)
                     for path = (merge-pathnames dir root)
                     when (probe-file path)
                       append (loop for file in (%lisp-files path)
                                    for rel = (if (eql 0 (search base file)) (subseq file (length base)) file)
                                    append (mapcar (lambda (line) (format nil "~a:~d" rel line))
                                                   (%dotted-definition-lines (%read-file file)))))))
    (if hits
        (mapcar (lambda (hit)
                  (list "dotted-definition" :fail
                        (format nil "~a: a list headed by a DEF... symbol with a form after its dot — SBCL 2.5.11 to 2.6.2 do not compile the file (lp#2143114); write it (cons :head form) (internal record of 2026-12-08)" hit)))
                hits)
        (list (list "dotted-definition" :pass
                    "no list in the trees headed by a DEF... symbol with a form after its dot, which SBCL 2.5.11 to 2.6.2 do not compile (lp#2143114, internal record of 2026-12-08)")))))

;;; ---------------------------------------------------------------- cells

(defun planted-verdicts ()
  "The judge proves itself first, on planted censuses and texts: (LABEL OK
   DETAIL) per cell."
  (let* ((site '("src/planted.lisp (defun planted)"))
         (pin (list :sbcl-version (lisp-implementation-version)))
         (missing (list :package "SB-IMPL" :name "NO-SUCH-NAME-P706" :written '(:internal)
                        :status :internal :home "SB-IMPL" :kinds '(:function) :sites site))
         (gc (list :package "SB-EXT" :name "GC" :written '(:external) :status :external
                   :home "SB-EXT" :kinds '(:function) :sites site))
         (gc-variable (list :package "SB-EXT" :name "GC" :written '(:external) :status :external
                            :home "SB-EXT" :kinds '(:variable) :sites site))
         ;; internal record of 2026-12-08: a kind lost that the uses never needed (SB-EXT:EXIT's
         ;; class at 2.6.11), and one they did
         (gc-unused-kind (list :package "SB-EXT" :name "GC" :written '(:external) :status :external
                               :home "SB-EXT" :kinds '(:function :variable) :used-as '(:function)
                               :sites site))
         (gc-used-kind (list :package "SB-EXT" :name "GC" :written '(:external) :status :external
                             :home "SB-EXT" :kinds '(:function :variable) :used-as '(:variable)
                             :sites site))
         (one-colon (list :package "SB-IMPL" :name "%FIND-SYMBOL" :written '(:external)
                          :status :internal :home "SB-IMPL" :kinds '(:function) :sites site))
         (elsewhere (list :package "SB-IMPL" :name "NO-SUCH-NAME-P706" :written '(:internal)
                          :feature '(:and :sbcl (:not :sbcl)) :sites site))
         (optional (list :package "SB-IMPL" :name "NO-SUCH-NAME-P706" :written '(:lookup)
                         :optional "planted: the site falls back" :sites site))
         (moved (list :moves '(("SB-VM" "CURRENT-SP" "SB-KERNEL"))))
         ;; upper case, and the code string's prefix by ~a, so this file's
         ;; own text holds no string of code a scan of it would count
         (text (format nil "(defun planted (x) \"sb-ext:gc in a docstring\" ; sb-ext:exit~% #| sb-ext:quit |# (SB-VM::CURRENT-SP) (SB-KERNEL:DYNAMIC-USAGE) #\\; (find-symbol \"SETTER\" \"SB-VM\") (uiop:symbol-call :sb-md5 :md5sum-sequence x) \"(~a:gc :full t)\")~%(eval-when (:compile-toplevel) (require :sb-posix))"
                       "sb-ext"))
         (uses (mapcar (lambda (u) (list* :file "src/planted.lisp" u)) (scan-text text)))
         ;; the facade guard's: every internal package guarded, or SB-UNIX only
         (facade (list :facade '(:file "src/host/facade.lisp" :packages :all)))
         (unix-only (list :facade '(:file "src/host/facade.lisp" :packages ("SB-UNIX"))))
         (quiet (format nil "(defun quiet () \"sb-kernel:%array-data in a docstring\" ; sb-unix:unix-open~% #| sb-vm::current-sp |# 1)"))
         (allowed (append (mapcar (lambda (u) (list* :file "src/host/facade.lisp" u)) (scan-text text))
                          (mapcar (lambda (u) (list* :file "tools/planted.lisp" u)) (scan-text text))
                          (mapcar (lambda (u) (list* :file "src/planted.lisp" u)) (scan-text quiet)))))
    (flet ((verdict (entry) (second (first (image-verdicts (append pin (list :entries (list entry))))))))
      ;; LIST*: the last element, internal record of 2026-12-19's, is itself a list of cells
      (list*
       (list "a census name SBCL does not have fails, naming its site"
             (let ((v (first (image-verdicts (append pin (list :entries (list missing)))))))
               (and (eq (second v) :fail) (search "src/planted.lisp" (third v)) t))
             (first (image-verdicts (append pin (list :entries (list missing))))))
       (list "a census name SBCL has, as the kind it had, passes" (eq (verdict gc) :pass) (verdict gc))
       (list "a census name that lost the kind it had fails" (eq (verdict gc-variable) :fail) (verdict gc-variable))
       (list "a lost kind the :used-as kinds do not name is a note" (eq (verdict gc-unused-kind) :note) (verdict gc-unused-kind))
       (list "a lost kind the :used-as kinds name fails" (eq (verdict gc-used-kind) :fail) (verdict gc-used-kind))
       (list "a one-colon name that is not external fails" (eq (verdict one-colon) :fail) (verdict one-colon))
       (list "a name read under a feature that does not hold is a skip" (eq (verdict elsewhere) :skip) (verdict elsewhere))
       (list "an optional name SBCL does not have is a note" (eq (verdict optional) :note) (verdict optional))
       (list "another SBCL version is a note, not a failure"
             (eq (second (version-verdict (list :sbcl-version "0.0.1"))) :note)
             (version-verdict (list :sbcl-version "0.0.1")))
       (list "the scan reads code only: a docstring, comments and a character are not uses; a lookup, a REQUIRE and a string of code for another image are"
             (equal (mapcar (lambda (u) (list (getf u :kind) (getf u :package) (getf u :name) (getf u :form)))
                            uses)
                    '((:internal "SB-VM" "CURRENT-SP" "planted") (:external "SB-KERNEL" "DYNAMIC-USAGE" "planted")
                      (:lookup "SB-VM" "SETTER" "planted") (:lookup "SB-MD5" "MD5SUM-SEQUENCE" "planted")
                      (:external "SB-EXT" "GC" "planted") (:module "SB-POSIX" "SB-POSIX" nil)))
             uses)
       (list "a name the trees use that the census does not hold fails freshness"
             (eq :fail (second (first (freshness-verdicts (list :entries (list gc)) uses))))
             (freshness-verdicts (list :entries (list gc)) uses))
       (list "a moved name still written the old way fails, naming the site"
             (let ((v (first (move-verdicts moved uses))))
               (and (eq (second v) :fail) (search "src/planted.lisp (defun planted)" (third v)) t))
             (move-verdicts moved uses))
       (list "a src/ file outside the facade naming an internal name fails, naming the file and the name"
             (let ((v (facade-verdicts facade uses)))
               (and (every (lambda (x) (eq (second x) :fail)) v)
                    (some (lambda (x) (and (search "src/planted.lisp (defun planted)" (third x))
                                           (search "SB-VM::CURRENT-SP" (third x))))
                          v)
                    t))
             (facade-verdicts facade uses))
       (list "the facade itself, tools/, and an internal name in a comment or a docstring pass the facade guard"
             (equal '(:pass) (mapcar #'second (facade-verdicts facade allowed)))
             (facade-verdicts facade allowed))
       (list "an internal package the facade does not yet guard passes it"
             (equal '(:pass) (mapcar #'second (facade-verdicts unix-only uses)))
             (facade-verdicts unix-only uses))
       ;; internal record of 2026-12-07: the calls through the facade
       (let* ((calls (mapcar (lambda (u) (list* :file "src/planted.lisp" u))
                             (remove :facade (scan-text (format nil "(defun planted () \"host:in-a-string\" ; host:in-a-comment~% (host:%shrink-vector v 1) (cl-xml-vocabularies/host::unix-open p 0 0))") :facade t)
                                     :key (lambda (u) (getf u :kind)) :test-not #'eq)))
              (through (through-sites '("src/host/facade.lisp (defun %shrink-vector)") calls "src/host/facade.lisp")))
         (list "with FACADE the scan reads a call through the facade by nickname or full name, not in a string or a comment; the call is a site of the name the wrapper wraps"
               (and (equal (mapcar (lambda (u) (getf u :name)) calls) '("%SHRINK-VECTOR" "UNIX-OPEN"))
                    (equal through '("src/planted.lisp (defun planted)")))
               (list calls through)))
       ;; internal record of 2026-12-07: the version history
       (let* ((shrink (list :package "SB-KERNEL" :name "%SHRINK-VECTOR" :written '(:external) :tier :internal
                            :concern :memory :sites site))
              (fake (list :sbcl "9.9.9-planted" :platform "planted" :date "2026-12-07" :source "planted"
                          :entries 2 :resolves '("SB-EXT::GC") :missing '("SB-KERNEL::%SHRINK-VECTOR")))
              (text (matrix-text (list :checked (list fake)
                                       :entries (list (list* :concern :memory gc) shrink))))
              (row (let ((at (search "| memory and the collector |" text)))
                     (and at (subseq text at (position #\Newline text :start at))))))
         (list "a planted record of a version in which %SHRINK-VECTOR is missing renders `missing' in the memory row and names it"
               (and row (search "**1 missing**" row)
                    (search "- SBCL 9.9.9-planted, planted: `sb-kernel:%shrink-vector` missing" text)
                    t)
               text))
       (let* ((old (list :sbcl "9.9.9-planted" :platform "planted" :date "2026-12-01" :entries 1))
              (other (list :sbcl "9.9.9-planted" :platform "elsewhere" :date "2026-12-01" :entries 1))
              (new (list :sbcl "9.9.9-planted" :platform "planted" :date "2026-12-07" :entries 1))
              (checked (add-record (add-record (list old other) new) new)))
         (list "a check of a version and platform already recorded replaces its record; another platform's stays"
               (equal checked (list new other))
               checked))
       (let ((r (check-record (append pin (list :entries (list gc missing elsewhere))) :platform "planted")))
         (list "a check records each name's state: resolves, missing, skipped"
               (and (equal (getf r :resolves) '("SB-EXT::GC"))
                    (equal (getf r :missing) '("SB-IMPL::NO-SUCH-NAME-P706"))
                    (equal (getf r :skipped) '("SB-IMPL::NO-SUCH-NAME-P706"))
                    (eql (getf r :entries) 3))
               r))
       ;; internal record of 2026-12-07: the concerns
       (let ((v (freshness-verdicts (list :entries (list (list* :purpose "planted" gc))) nil)))
         (list "an entry filed under no concern fails freshness, naming it"
               (some (lambda (x) (and (eq (second x) :fail) (search "SB-EXT::GC is filed under no concern" (third x)))) v)
               v))
       (let ((v (freshness-verdicts (list :entries (list (list* :purpose "planted" :concern :no-such-concern gc))) nil)))
         (list "an entry filed under an undeclared concern fails freshness, naming it"
               (some (lambda (x) (and (eq (second x) :fail) (search "SB-EXT::GC is filed under :NO-SUCH-CONCERN" (third x) :test #'char-equal))) v)
               v))
       (let* ((internal (list :package "SB-KERNEL" :name "DYNAMIC-USAGE" :tier :internal :concern :memory))
              (map '((:name "SB-KERNEL:DYNAMIC-USAGE" :part 3)))
              (good (architecture-verdicts (list :entries (list internal)) :rows map))
              (bad (architecture-verdicts (list :entries (list (list* :concern :text internal))) :rows map)))
         (list "a concern part 6's placement pairs passes the reconciliation; one it does not pair fails, naming the name"
               (and (equal '(:pass) (mapcar #'second good))
                    (eq (second (first bad)) :fail)
                    (search "SB-KERNEL:DYNAMIC-USAGE is filed under :text" (third (first bad)) :test #'char-equal)
                    t)
               (list good bad)))
       ;; internal record of 2026-12-19: the census's :PLATFORM-ABSENT is not a waiver — it
       ;; notes a listed name only where it is listed, only while absent
       (let* ((listed (lambda (key) (list :platform-absent (list (list "x86-64 Windows" key "planted")))))
              (v (lambda (census platform)
                   (first (image-verdicts (append pin census) :platform platform))))
              (absent-here (funcall v (append (funcall listed "SB-IMPL::NO-SUCH-NAME-P706") (list :entries (list missing)))
                                    "x86-64 Windows"))
              (absent-linux (funcall v (append (funcall listed "SB-IMPL::NO-SUCH-NAME-P706") (list :entries (list missing)))
                                     "x86-64 Linux"))
              (absent-macos (funcall v (append (funcall listed "SB-IMPL::NO-SUCH-NAME-P706") (list :entries (list missing)))
                                     "arm64 macOS"))
              (unlisted (funcall v (append (funcall listed "SB-IMPL::ANOTHER-NAME-P1170") (list :entries (list missing)))
                                 "x86-64 Windows"))
              (resolves (funcall v (append (funcall listed "SB-EXT::GC") (list :entries (list gc)))
                                 "x86-64 Windows"))
              (record (check-record (append pin (funcall listed "SB-IMPL::NO-SUCH-NAME-P706") (list :entries (list gc missing)))
                                    :platform "x86-64 Windows")))
         (list
          (list "a name the census lists absent on a platform is a note there, in state :platform-absent, naming its reason"
                (and (eq (second absent-here) :note) (eq (fourth absent-here) :platform-absent)
                     (search "planted" (third absent-here)) t)
                absent-here)
          (list "the same listed name, absent on another platform (Linux, macOS), fails there"
                (and (eq (second absent-linux) :fail) (eq (second absent-macos) :fail))
                (list absent-linux absent-macos))
          (list "an absent name the list does not name fails on the listed platform"
                (eq (second unlisted) :fail)
                unlisted)
          (list "a listed name that resolves on its platform fails: the list stays exactly what is absent"
                (and (eq (second resolves) :fail) (search "remove it from the list" (third resolves)) t)
                resolves)
          (list "a check records a listed absent name as :platform-absent, not :missing"
                (and (equal (getf record :platform-absent) '("SB-IMPL::NO-SUCH-NAME-P706"))
                     (null (getf record :missing))
                     (equal (getf record :resolves) '("SB-EXT::GC")))
                record)
          ;; internal record of 2026-12-19 S2: a listed name READ where it is absent is refused,
          ;; each reader conditional that excludes it there admitted; the
          ;; texts' package prefix by ~a, so this file holds no such read
          (let* ((census (funcall listed "SB-UNIX::UNIX-GETRUSAGE"))
                 (verdict (lambda (template)
                            (let ((uses (mapcar (lambda (u) (list* :file "test/planted.lisp" u))
                                                (scan-text (format nil template "sb-unix")))))
                              (second (first (platform-absent-read-verdicts census uses))))))
                 (found (mapcar verdict
                                '("(defun p () (~a:unix-getrusage 0))"
                                  "(defun p () #+sbcl (~a:unix-getrusage 0))"
                                  "(defun p () #-darwin (~a:unix-getrusage 0))"
                                  "#-win32 (defun p () (~a:unix-getrusage 0))"
                                  "(defun p () #+win32 -1 #-win32 (multiple-value-bind (a) (~a:unix-getrusage 0) a))"
                                  "(defun p () #+(or linux darwin) (~a:unix-getrusage 0))"
                                  "(defun p () #+unix ~a::unix-getrusage)"
                                  "(defun p () (run \"(~a:unix-getrusage 0)\"))"
                                  "(defun p () (find-symbol \"UNIX-GETRUSAGE\" \"SB-UNIX\"))"))))
            (list "a name the census lists absent on a platform, READ there bare, is refused — a reader conditional that excludes the platform admits it (internal record of 2026-12-19)"
                  (equal found '(:fail :fail :fail :pass :pass :pass :pass :pass :pass))
                  found))
          ;; internal record of 2026-12-08: the list SBCL 2.5.11-2.6.2 take for a definition
          ;; (lp#2143114), both ways — written dotted it is found, by line;
          ;; CONSed, with an atom after the dot, or in a comment, it is not
          (let* ((dotted (format nil "(defparameter +planted+~%  `((:default-x . ,(lambda (ir) ir))))"))
                 (consed (format nil "(defparameter +planted+~%  `(,(cons :default-x (lambda (ir) ir)) (:default-y . 3)))~%; `((:default-z . ,(lambda (ir) ir)))"))
                 (found (list (%dotted-definition-lines dotted) (%dotted-definition-lines consed))))
            (list "a list headed by a DEF... symbol with a form after its dot is found, by line; CONSed, with an atom after the dot, or in a comment, it is not (lp#2143114)"
                  (equal found '((2) nil))
                  found))))))))

(defun rule-ledger (&optional (census (read-census)))
  "The ledger of decision of 2026-12-09's rule, \"src/ names no SB- package outside
   the SBCL backend\" (internal record of 2026-12-09; docs/design/ccl-compatibility-layer.md):
   every census site in src/ that is not the backend (the census's :FACADE
   file), grouped by concern in +CONCERNS+'s order. One element per concern
   with a site: (KEY TITLE SITES NAMES FILES), SITES a list of (SITE NAME...)
   sorted by SITE, NAMES the census names it reaches, FILES the distinct
   files. REPORT-ONLY: the sites move behind the layer in later plans; until
   then this counts them and refuses nothing.

   Unit: one entry of SITES is a SITE — a top-level form of a src/ file
   (\"src/dom/scaffold.lisp (defun x)\"), named once however many SB- names
   it writes; a name is a census entry (PACKAGE::NAME). What the census does
   not see (:WEAKNESS and :SYNCHRONIZED keywords, external-format lists,
   #+sbcl) is not counted."
  (let ((backend (getf (getf census :facade) :file)))
    (loop for (key title) in +concerns+
          for found = '()
          do (dolist (e (getf census :entries))
               (when (eq (getf e :concern) key)
                 (dolist (site (getf e :sites))
                   (when (and (eql 0 (search "src/" site))
                              (not (and backend (eql 0 (search backend site)))))
                     (let ((cell (assoc site found :test #'equal)))
                       (if cell
                           (pushnew (entry-key e) (cdr cell) :test #'equal)
                           (push (list site (entry-key e)) found)))))))
          when found
            collect (let ((sites (sort (mapcar (lambda (c) (cons (car c) (sort (copy-list (cdr c)) #'string<)))
                                               found)
                                       #'string< :key #'car)))
                      (list key title sites
                            (sort (remove-duplicates (loop for s in sites append (copy-list (cdr s))) :test #'equal) #'string<)
                            (sort (remove-duplicates (mapcar (lambda (s) (subseq (car s) 0 (or (position #\Space (car s)) (length (car s)))))
                                                             sites)
                                                     :test #'equal)
                                  #'string<))))))

(defun cells (&key (root *root*) (file (census-file root)))
  "The census's cells for the dependency-pins label: (KEY VERDICT MESSAGE)
   each, VERDICT :PASS, :FAIL, :NOTE or :SKIP — the planted cells, the
   version, every census name against the image, the census against a
   fresh scan of ROOT, each move, the facade guard, the document against its rendering, and
   README against the pin."
  (multiple-value-bind (census problems) (read-census file)
    (append
     (loop for (label ok detail) in (planted-verdicts)
           collect (list label (if ok :pass :fail) (if ok label (format nil "~a: ~s" label detail))))
     (mapcar (lambda (p) (list "census" :fail p)) problems)
     (when census
       (multiple-value-bind (uses facade-uses) (scan-with-facade root)
         (append (list (version-verdict census))
                 (image-verdicts census)
                 (platform-absent-read-verdicts census uses)
                 (freshness-verdicts census uses facade-uses)
                 (move-verdicts census uses)
                 (facade-verdicts census uses)
                 (architecture-verdicts census :file (architecture-file root))
                 (query-verdicts census)
                 (sections-verdicts census)
                 (history-verdicts census)
                 (dotted-definition-verdicts root)
                 (list (render-verdict census (doc-file root))
                       (readme-verdict census (merge-pathnames "README.md" root)))))))))

(defun preflight (&key (stream *standard-output*) (file (census-file)))
  "RUN-ALL's question before anything loads: the version line, and every
   census name this SBCL does not resolve, with the files that read it.
   Returns the number of failures; never signals."
  (handler-case
      (multiple-value-bind (census problems) (read-census file)
        (if (null census)
            (progn (format stream "~&SBCL-DEPENDENCE: the census does not read: ~{~a~^; ~}~%" problems) 1)
            (let ((fails (remove :fail (image-verdicts census) :key #'second :test-not #'eq)))
              (format stream "~&SBCL-DEPENDENCE: ~a~%" (third (version-verdict census)))
              (when fails
                (format stream "~&SBCL-DEPENDENCE: ~d census name~:p do~:[es~;~] not resolve in this SBCL — the files named will not load:~%"
                        (length fails) (/= 1 (length fails)))
                (dolist (f fails) (format stream "~&SBCL-DEPENDENCE FAIL ~a~%" (third f))))
              (length fails))))
    (error (c) (format stream "~&SBCL-DEPENDENCE: the pre-flight could not run: ~a~%" c) 1)))

(defun check (&key (root *root*) (stream *standard-output*) (exit t) (record t) (source "CHECK"))
  "Step 1 of the UPGRADE: every census name against this image, before the
   systems load; one line per name that is not as it was at the pin. With
   RECORD (the default), the result is added to the census's version
   history (RECORD-CHECK, SOURCE saying how it was run: the record of this
   SBCL version and platform replaced) and docs/sbcl-dependence.md
   re-rendered. Before the systems load, a name read under a feature only
   they set (the NEON names, under :CL-XML-VOCABULARIES-SIMD) is skipped.
   With EXIT, leaves SBCL with status 1 when any fails, else 0; otherwise
   returns the number of failures."
  (multiple-value-bind (census problems) (read-census (census-file root))
    (let ((fails (length problems)))
      (dolist (p problems) (format stream "~&FAIL ~a~%" p))
      (when census
        (format stream "~&~a~%" (third (version-verdict census)))
        (loop for (nil verdict message) in (image-verdicts census)
              unless (eq verdict :pass)
                do (format stream "~&~a ~a~%" verdict message)
                   (when (eq verdict :fail) (incf fails)))
        (format stream "~&~d census entr~:@p, ~d failing~%" (length (getf census :entries)) fails)
        (when record
          (let ((r (record-check :root root :source source)))
            (format stream "~&recorded: SBCL ~a ~a ~a in the census's version history (docs/sbcl-dependence.md)~%"
                    (getf r :sbcl) (getf r :platform) (getf r :date)))))
      (if exit (sb-ext:exit :code (if (plusp fails) 1 0)) fails))))
