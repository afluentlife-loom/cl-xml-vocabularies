;;;; tools/name-grammar.lisp — the declared name grammar as an instrument
;;;; (decisions of 2026-11-20 and 2026-11-20, internal record of 2026-11-21): data/name-grammar.sexp read and
;;;; checked, every name a src/ form defines parsed by it, and the
;;;; REPORT-ONLY label over new names, in the crap-cc-ratchet mould.
;;;;
;;;; Usage, in an image with cl-xml-vocabularies/code-dom loaded (the gate's):
;;;;   (load "tools/name-grammar.lisp")
;;;;   (name-grammar:grammar-problems)               ; the data file's problems; NIL when it is sound
;;;;   (name-grammar:source-names)                   ; every name src/ defines, parsed: (values ROWS STATS)
;;;;   (name-grammar:parse-name "STREAM-OPEN-INPUT" '("function")
;;;;                            :file "src/dom/stream-source.lisp"
;;;;                            :lexicon (name-grammar:source-lexicon))
;;;;   (name-grammar:report-new :since "/tmp/past/")  ; names new since a past tree (its src/), not regular
;;;;   (name-grammar:emit-base :write t)             ; freeze today's not-regular names (data/name-grammar-base.sexp)
;;;;   (name-grammar:parameter-roles :report t)      ; every defparameter's role by its bindings (decision of 2026-11-15)
;;;;   (name-grammar:check)                          ; the gate's label: (values PASS FAIL)
;;;;
;;;; WHAT IT IS. The grammar is a read-only ABILITY (decision of 2026-11-20): it never
;;;; changes how CL reads, interns or compares a name, and nothing is renamed
;;;; to fit it. A name is read in four layers — SCOPE marker, ROLE affix,
;;;; DOMAIN, then SUBJECT / VERB / ASPECT in a declared SHAPE — and is
;;;; REGULAR when its marker is the one its role expects and an affix or a
;;;; shape reads it. The lexicons are read from the tree, from SOURCE alone
;;;; (code-dom; no system of the engine need be loaded): the subjects are the
;;;; classes, structures, records and conditions src/ defines and their
;;;; conc-names; the domains the package names, nicknames and local
;;;; nicknames src/ declares and its directories; both extended by the heads
;;;; the data file DECLARES, each only in the files it is declared for. A
;;;; registration — a definer call whose name is not a symbol, or a name
;;;; homed in a spec-named function library the data file declares by its
;;;; namespace (decision of 2026-11-15) — is outside the grammar (answer (d)) and is
;;;; never parsed.
;;;;
;;;; THE ROLES (answer (a), decision of 2026-11-15). A defparameter's role is read
;;;; from its BINDINGS across src/ and tools/, not from its spelling: rebound
;;;; by LET, LET* or PROGV (special, *x*), set but never rebound (tunable,
;;;; *x*), only read (constant-in-fact, +x+), never read (dead). The data
;;;; file declares the roles, their spellings and the classes; PARAMETER-
;;;; ROLES classes every defparameter SYMBOL and reports those spelled
;;;; against their role. Reported, never failed, nothing renamed. Decision
;;;; 780 (internal record of 2026-11-25): the host tunables the data file lists are tunables by
;;;; declaration; test/'s bindings are read apart and reported as
;;;; test-rebound, never as rebound; an INCF or DECF whose value is used
;;;; (its parent a call, a binding, a test) reads the place it sets.
;;;;
;;;; THE LABEL (`name-grammar', decision of 2026-11-20). Like crap-cc-ratchet it holds
;;;; a FROZEN BASE — every name not regular when the base was emitted — and
;;;; reads the tree against it; unlike it, it never fails on a name: a name
;;;; not regular and not in the base is REPORTED, per subsystem, and a base
;;;; name now regular or gone is reported as room to re-emit. It FAILS only
;;;; on itself: the data file malformed (it does not read as one form, a key
;;;; is missing, a declared head lacks what it abbreviates, its evidence or
;;;; its files, or names a file that does not exist), the base missing or
;;;; unreadable, or a tree it cannot see (too few names read: a ratchet that
;;;; cannot see the tree must say so rather than agree). Whether it ever
;;;; gates is David's question (internal record of 2026-11-21 R1).
;;;;
;;;; WHAT IT IS NOT. Not the census: internal record of 2026-11-20's and internal record of 2026-11-21's census reads
;;;; the IMAGE too (the accessors, constructors and predicates a class or
;;;; structure defines beside its own name, and what macros make) and the
;;;; type graph's classes; this reads source only, so its population is the
;;;; names a defining form spells, and its share differs from the census's
;;;; (internal record of 2026-11-21's record gives both).

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "CL-XML-VOCABULARIES/CODE-DOM")
    (asdf:load-system "cl-xml-vocabularies/code-dom")))

(defpackage #:name-grammar
  (:use #:cl)
  (:local-nicknames (#:cd #:cl-xml-vocabularies/code-dom)
                    (#:sp #:cl-xml-vocabularies/source-parse))
  (:export #:*grammar-file* #:*base-file* #:read-grammar #:grammar-problems
           #:source-lexicon #:parse-name #:source-names #:report-new
           #:emit-base #:read-base #:check #:parameter-roles))

(in-package #:name-grammar)

(defparameter *grammar-file* "data/name-grammar.sexp"
  "The declared grammar, relative to the project root. A caller REBINDS it
   (the label's falsification reads a planted copy), hence *x*.")

(defparameter *base-file* "data/name-grammar-base.sexp"
  "The label's frozen base, relative to the project root: every name not
   regular when (EMIT-BASE :WRITE T) last ran. Rebound like *GRAMMAR-FILE*.")

(defparameter +required-keys+
  '(:status :separator :scope :scope-expected :parameter-roles :rebinding-operators
    :rebinding-scope :role-spelling :setting-operators :binding-classes
    :host-tunables :test-rebinding-scope :value-reading-operators :value-using-parents
    :role-prefixes :role-suffixes :verbs :aspects :verb-over-nickname :subjects
    :domains :outside :domains-declared :undeclared :not-abbreviations :shapes
    :regular)
  "Every key the adopted grammar must give; a missing one is a malformed
   file, red.")

(defun root ()
  "The project root: the tree whose src/ is read and whose data/ holds the
   grammar."
  (asdf:system-source-directory :cl-xml-vocabularies))

(defun read-grammar (&optional (file *grammar-file*))
  "FILE (relative to the root) read as the grammar: (values PLIST PROBLEMS),
   PLIST the properties after :NAME-GRAMMAR, or NIL when the file does not
   read as exactly one (:NAME-GRAMMAR . PLIST) form; PROBLEMS the strings
   saying why. Read with *READ-EVAL* off, in the keyword package."
  (let ((path (merge-pathnames file (root))))
    (handler-case
        (with-open-file (in path :external-format :utf-8)
          (let* ((*read-eval* nil)
                 (*package* (find-package :keyword))
                 (form (read in nil in))
                 (more (read in nil in)))
            (cond ((eq form in) (values nil (list (format nil "~a is empty" file))))
                  ((not (eq more in))
                   (values nil (list (format nil "~a holds more than one form" file))))
                  ((not (and (consp form) (eq (first form) :name-grammar)))
                   (values nil (list (format nil "~a is not a (:NAME-GRAMMAR ...) form" file))))
                  ((not (and (listp (rest form)) (evenp (length (rest form)))))
                   (values nil (list (format nil "~a: the properties are not a plist" file))))
                  (t (values (rest form) nil)))))
      (error (e)
        (values nil (list (format nil "~a does not read: ~a" file e)))))))

(defun entry-problems (entry index)
  "The problems of one :DOMAINS-DECLARED ENTRY (the INDEXth): a plist with a
   :HEAD (upper case, no separator), :AS :DOMAIN or :CONC-NAME, what it
   :ABBREVIATES, its :EVIDENCE (FILE:LINE, FILE existing) and its :FILES
   (at least one, each existing under the root)."
  (let* ((head (and (listp entry) (evenp (length entry)) (getf entry :head)))
         (who (if (stringp head) head (format nil "declared entry ~d" index)))
         (problems '()))
    (flet ((bad (control &rest args)
             (push (format nil "~a: ~?" who control args) problems))
           (exists (file) (and (stringp file) (plusp (length file))
                               (probe-file (merge-pathnames file (root))))))
      (cond
        ((not (and (listp entry) (evenp (length entry))))
         (bad "not a plist"))
        (t
         (unless (and (stringp head) (plusp (length head))
                      (string= head (string-upcase head)) (not (find #\- head)))
           (bad "its :HEAD is not an upper-case segment: ~s" head))
         (unless (member (getf entry :as) '(:domain :conc-name))
           (bad ":AS is ~s, not :DOMAIN or :CONC-NAME" (getf entry :as)))
         (let ((what (getf entry :abbreviates)))
           (unless (and (stringp what) (plusp (length (string-trim " " what))))
             (bad "says nothing it :ABBREVIATES")))
         (let* ((ev (getf entry :evidence))
                (colon (and (stringp ev) (position #\: ev :from-end t))))
           (cond ((not (and colon (every #'digit-char-p (subseq ev (1+ colon)))
                            (< (1+ colon) (length ev))))
                  (bad "its :EVIDENCE ~s is not FILE:LINE" ev))
                 ((not (exists (subseq ev 0 colon)))
                  (bad "its :EVIDENCE file ~a does not exist" (subseq ev 0 colon)))))
         (let ((files (getf entry :files)))
           (if (not (and (consp files) (every #'stringp files)))
               (bad "declares no :FILES")
               (dolist (f files)
                 (unless (exists f) (bad "its file ~a does not exist" f))))))))
    (nreverse problems)))

(defparameter +binding-predicates+ '(:bound :set :defined-again :host-tunable :read :otherwise)
  "What a :BINDING-CLASSES entry's :WHEN may name (PARAMETER-ROLES).
   :HOST-TUNABLE holds for a symbol the grammar's :HOST-TUNABLES lists
   (decision of 2026-11-23).")

(defun role-problems (g file)
  "The problems of grammar G's parameter roles (decision of 2026-11-15): each
   :PARAMETER-ROLES entry a (ROLE \"what it is\") pair; each role spelled
   once in :ROLE-SPELLING by a marker :SCOPE declares; each
   :SETTING-OPERATORS entry (OPERATOR :PAIRS | :LIST | N); each
   :BINDING-CLASSES entry (CLASS :ROLE ROLE-OR-:NONE :WHEN (PREDICATE ...)),
   its role declared, its predicates among +BINDING-PREDICATES+; each
   :REBINDING-TABLES entry (FILE VARIABLE), FILE existing. Decision of 2026-11-23:
   each :HOST-TUNABLES entry a plist naming a *x* :NAME and the src/ :FILE
   (existing) that defines it, listed once; :TEST-REBINDING-SCOPE a list of
   directories; each :VALUE-READING-OPERATORS one of :SETTING-OPERATORS;
   :VALUE-USING-PARENTS a list of element names. Whether src/ defines each
   host tunable is the tree's question, asked by CHECK."
  (let* ((problems '())
         (roles (getf g :parameter-roles))
         (role-names (and (listp roles) (mapcar (lambda (r) (and (consp r) (first r))) roles)))
         (markers (mapcar (lambda (s) (and (consp s) (first s))) (getf g :scope))))
    (flet ((bad (control &rest args) (push (format nil "~a: ~?" file control args) problems)))
      (unless (and (consp roles)
                   (every (lambda (r) (and (consp r) (keywordp (first r)) (stringp (second r)))) roles))
        (bad ":PARAMETER-ROLES is not a list of (ROLE \"what it is\")"))
      (dolist (role role-names)
        (let ((spellings (remove-if-not (lambda (s) (and (consp s) (eq (first s) role))) (getf g :role-spelling))))
          (cond ((/= (length spellings) 1)
                 (bad "the role ~s is spelled ~d times in :ROLE-SPELLING, not once" role (length spellings)))
                ((not (member (second (first spellings)) markers))
                 (bad "the role ~s is spelled ~s, a marker :SCOPE does not declare"
                      role (second (first spellings)))))))
      (dolist (s (getf g :setting-operators))
        (unless (and (consp s) (stringp (first s))
                     (or (member (second s) '(:pairs :list)) (and (integerp (second s)) (>= (second s) 0))))
          (bad "a :SETTING-OPERATORS entry is not (OPERATOR :PAIRS | :LIST | N): ~s" s)))
      (let ((classes (getf g :binding-classes)))
        (unless (consp classes) (bad ":BINDING-CLASSES declares no class"))
        (dolist (c classes)
          (let* ((shaped (and (consp c) (keywordp (first c)) (listp (rest c)) (evenp (length (rest c)))))
                 (role (and shaped (getf (rest c) :role)))
                 (preds (and shaped (getf (rest c) :when))))
            (cond ((not shaped)
                   (bad "a :BINDING-CLASSES entry is not (CLASS :ROLE R :WHEN (...)): ~s" c))
                  ((not (or (eq role :none) (member role role-names)))
                   (bad "the class ~s names the role ~s, which :PARAMETER-ROLES does not declare" (first c) role))
                  ((not (and (consp preds) (subsetp preds +binding-predicates+)))
                   (bad "the class ~s's :WHEN ~s is not a list of ~{~s~^ ~}" (first c) preds +binding-predicates+))))))
      (dolist (tb (getf g :rebinding-tables))
        (unless (and (consp tb) (stringp (first tb)) (stringp (second tb))
                     (probe-file (merge-pathnames (first tb) (root))))
          (bad "a :REBINDING-TABLES entry is not (FILE VARIABLE) with FILE existing: ~s" tb)))
      ;; decision of 2026-11-23
      (let ((hosts (getf g :host-tunables)))
        (unless (listp hosts) (bad ":HOST-TUNABLES is not a list"))
        (when (listp hosts)
          (dolist (h hosts)
            (let ((name (and (listp h) (evenp (length h)) (getf h :name)))
                  (file (and (listp h) (evenp (length h)) (getf h :file))))
              (cond ((not (and (stringp name) (eql 0 (search "*" name)) (marked-name name)))
                     (bad "a :HOST-TUNABLES entry does not name a *x* special: ~s" h))
                    ((not (and (stringp file) (eql 0 (search "src/" file))
                               (probe-file (merge-pathnames file (root)))))
                     (bad "the host tunable ~a names no src/ :FILE that exists: ~s" name file))
                    ((< 1 (count-if (lambda (o) (and (listp o) (equal (getf o :name) name)
                                                     (equal (getf o :file) file)))
                                    hosts))
                     (bad "the host tunable ~a of ~a is listed twice" name file)))))))
      (unless (and (listp (getf g :test-rebinding-scope)) (every #'stringp (getf g :test-rebinding-scope)))
        (bad ":TEST-REBINDING-SCOPE is not a list of directories"))
      (dolist (op (getf g :value-reading-operators))
        (unless (and (stringp op) (assoc op (getf g :setting-operators) :test #'equal))
          (bad "the value-reading operator ~s is not one of :SETTING-OPERATORS" op)))
      (unless (and (listp (getf g :value-using-parents)) (every #'stringp (getf g :value-using-parents)))
        (bad ":VALUE-USING-PARENTS is not a list of code-DOM element names")))
    (nreverse problems)))

(defun library-problems (g file)
  "The problems of grammar G's spec-named libraries (decision of 2026-11-15, the
   :OUTSIDE rule's :LIBRARIES): each a plist naming its :SPEC, its
   :EVIDENCE (FILE:LINE, FILE existing) and its :NAMESPACE — a URI, or
   :NONE with the :HOME package and :WHY. Whether src/ registers each is
   the tree's question (LIBRARY-HOMES), asked by CHECK."
  (let ((problems '()))
    (dolist (lib (getf (getf g :outside) :libraries))
      (let* ((shaped (and (listp lib) (evenp (length lib))))
             (ns (and shaped (getf lib :namespace)))
             (who (if (stringp ns) ns (format nil "~a" (and shaped (getf lib :home))))))
        (flet ((bad (control &rest args) (push (format nil "~a: library ~a: ~?" file who control args) problems)))
          (cond
            ((not shaped) (bad "not a plist"))
            (t
             (unless (and (stringp (getf lib :spec)) (plusp (length (getf lib :spec))))
               (bad "names no :SPEC"))
             (let* ((ev (getf lib :evidence))
                    (colon (and (stringp ev) (position #\: ev :from-end t))))
               (unless (and colon (< (1+ colon) (length ev)) (every #'digit-char-p (subseq ev (1+ colon)))
                            (probe-file (merge-pathnames (subseq ev 0 colon) (root))))
                 (bad "its :EVIDENCE ~s is not FILE:LINE of a file that exists" ev)))
             (cond ((stringp ns))
                   ((eq ns :none)
                    (unless (and (stringp (getf lib :home)) (stringp (getf lib :why)))
                      (bad ":NAMESPACE :NONE without a :HOME and a :WHY")))
                   (t (bad ":NAMESPACE ~s is neither a URI nor :NONE" ns))))))))
    (nreverse problems)))

(defun grammar-problems (&optional (file *grammar-file*))
  "Every problem of the grammar FILE, as strings; NIL when it is sound: it
   reads as one (:NAME-GRAMMAR . PLIST) form, gives every +REQUIRED-KEYS+,
   is :ADOPTED, each declared head is well-formed and grounded in files that
   exist (ENTRY-PROBLEMS) and declared once, each :UNDECLARED head says why
   and is not also declared, the :OUTSIDE operators are strings, the
   parameter roles are sound (ROLE-PROBLEMS) and so are the spec-named
   libraries (LIBRARY-PROBLEMS)."
  (multiple-value-bind (g problems) (read-grammar file)
    (when g
      (dolist (k +required-keys+)
        (unless (get-properties g (list k))
          (push (format nil "~a: the key ~s is missing" file k) problems)))
      (unless (eq (getf g :status) :adopted)
        (push (format nil "~a: :STATUS is ~s, not :ADOPTED" file (getf g :status)) problems))
      (let ((declared (getf g :domains-declared)) (seen '()))
        (if (not (listp declared))
            (push (format nil "~a: :DOMAINS-DECLARED is not a list" file) problems)
            (loop for e in declared
                  for i from 0
                  do (setf problems (append (reverse (entry-problems e i)) problems))
                     (let ((h (and (listp e) (evenp (length e)) (getf e :head))))
                       (when (and (stringp h) (member h seen :test #'string=))
                         (push (format nil "~a: declared twice" h) problems))
                       (push h seen))))
        (let ((undeclared (getf g :undeclared)))
          (if (not (listp undeclared))
              (push (format nil "~a: :UNDECLARED is not a list" file) problems)
              (dolist (u undeclared)
                (let ((h (and (listp u) (evenp (length u)) (getf u :head))))
                  (cond ((not (stringp h))
                         (push (format nil "~a: an :UNDECLARED entry has no :HEAD" file) problems))
                        ((not (and (stringp (getf u :why)) (plusp (length (getf u :why)))))
                         (push (format nil "~a: undeclared without a :WHY" h) problems))
                        ((member h seen :test #'equal)
                         (push (format nil "~a: both declared and undeclared" h) problems))))))))
      (let ((ops (getf (getf g :outside) :operators)))
        (unless (and (consp ops) (every #'stringp ops))
          (push (format nil "~a: :OUTSIDE names no :OPERATORS" file) problems)))
      (setf problems (append (reverse (role-problems g file)) problems)
            problems (append (reverse (library-problems g file)) problems)))
    (nreverse problems)))

(defun segments (s)
  "S split at the grammar's separator, empty segments dropped."
  (remove "" (uiop:split-string s :separator "-") :test #'string=))

(defun join (segs) (format nil "~{~a~^-~}" segs))

(defclass lexicon ()
  ((grammar :initarg :grammar :reader lexicon-grammar
            :documentation "The grammar's plist (READ-GRAMMAR).")
   (subjects :initarg :subjects :reader lexicon-subjects
             :documentation "First segment -> the subject entries (segment lists), longest first.")
   (domains :initarg :domains :reader lexicon-domains
            :documentation "First segment -> the domain entries, longest first.")
   (declared :initarg :declared :reader lexicon-declared
             :documentation "First segment -> the declared heads: (SEGMENTS AS FILES HEAD).")
   (vocab :initarg :vocab :reader lexicon-vocab
          :documentation "Segment -> how many names spell it as a whole segment."))
  (:documentation "What one parse reads a name against: the grammar, the
   lexicons of subjects and domains read from the tree, the heads the
   grammar declares (each only in its files), and the segment counts the
   bare-p predicate test asks."))

(defun entry-table (texts)
  "TEXTS (names) as a lexicon table: first segment -> the entries' segment
   lists, longest first, a leading % dropped."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (text texts)
      (let ((segs (segments (string-left-trim "%" (string-upcase text)))))
        (when segs (pushnew segs (gethash (first segs) table) :test #'equal))))
    (maphash (lambda (k v) (setf (gethash k table) (sort v #'> :key #'length))) table)
    table))

(defun make-lexicon (grammar &key subjects domains names (declared t))
  "A LEXICON over GRAMMAR (a plist): SUBJECTS and DOMAINS the texts read
   from the tree, NAMES every name parsed (for the segment counts), and the
   grammar's :DOMAINS-DECLARED heads unless DECLARED is NIL (the
   falsification: the draft's lexicon)."
  (let ((vocab (make-hash-table :test 'equal))
        (decl (make-hash-table :test 'equal)))
    (dolist (n names)
      (dolist (s (segments (string-trim "%*+" n)))
        (incf (gethash s vocab 0))))
    (when declared
      (dolist (e (getf grammar :domains-declared))
        (let ((segs (segments (getf e :head))))
          (when segs
            (push (list segs (getf e :as) (getf e :files) (getf e :head))
                  (gethash (first segs) decl))))))
    (make-instance 'lexicon :grammar grammar
                            :subjects (entry-table subjects)
                            :domains (entry-table domains)
                            :declared decl :vocab vocab)))

(defun match-at (table segs i)
  "The longest entry of TABLE that SEGS spell from position I, or NIL."
  (when (< i (length segs))
    (find-if (lambda (entry)
               (and (<= (+ i (length entry)) (length segs))
                    (every #'string= entry (subseq segs i (+ i (length entry))))))
             (gethash (nth i segs) table))))

(defun lexicon-at (lexicon kind segs i file)
  "The longest entry of KIND (:SUBJECT or :DOMAIN) SEGS spell from I: the
   tree's lexicon, or a head the grammar declares AS that kind (a conc-name
   is a subject) for FILE — a declared head is read only in its own files.
   Second value: the declared head, when the entry is one."
  (let* ((plain (match-at (if (eq kind :subject) (lexicon-subjects lexicon) (lexicon-domains lexicon))
                          segs i))
         (as (if (eq kind :subject) :conc-name :domain))
         (decl (and (< i (length segs))
                    (find-if (lambda (d)
                               (destructuring-bind (dsegs das files head) d
                                 (declare (ignore head))
                                 (and (eq das as)
                                      (<= (+ i (length dsegs)) (length segs))
                                      (every #'string= dsegs (subseq segs i (+ i (length dsegs))))
                                      (member file files :test #'equal))))
                             (gethash (nth i segs) (lexicon-declared lexicon))))))
    (if (and decl (> (length (first decl)) (length plain)))
        (values (first decl) (fourth decl))
        (values plain nil))))

(defun scope-of (name)
  "NAME's scope marker and its stem: (values MARKER STEM), MARKER one of
   :SPECIAL (*x*), :CONSTANT (+x+), :INTERNAL (%x, %%x), :NONE."
  (let ((n (length name)))
    (cond ((and (> n 2) (char= (char name 0) #\*) (char= (char name (1- n)) #\*))
           (values :special (subseq name 1 (1- n))))
          ((and (> n 2) (char= (char name 0) #\+) (char= (char name (1- n)) #\+))
           (values :constant (subseq name 1 (1- n))))
          ((and (> n 2) (string= "%%" name :end2 2)) (values :internal (subseq name 2)))
          ((and (> n 1) (char= (char name 0) #\%)) (values :internal (subseq name 1)))
          (t (values :none name)))))

(defun expected-scopes (grammar roles)
  "The scope markers ROLES allow, by GRAMMAR's :SCOPE-EXPECTED: the
   variable-like role decides (constant over parameter over variable — a
   parameter carries +x+ or *x*, answer (a)); any other name is allowed no
   marker or the internal one."
  (let ((expected (getf grammar :scope-expected)))
    (flet ((has (r) (member r roles :test #'equal)))
      (cond ((has "constant") (rest (assoc :constant expected)))
            ((has "parameter") (rest (assoc :parameter expected)))
            ((or (has "variable") (has "global")) (rest (assoc :variable expected)))
            (t '(:none :internal))))))

(defun parse-name (name roles &key file lexicon)
  "NAME (a symbol's name) holding ROLES (strings: \"function\",
   \"parameter\", ...), defined in FILE, read by LEXICON's grammar. A plist:
   :SCOPE :SCOPE-OK :AFFIX :DOMAIN :SUBJECT :VERB :SHAPE :REGULAR, and
   :DECLARED, the declared head the reading used, if any. internal record of 2026-11-20's
   PARSE-NAME, the declared heads added (LEXICON-AT); a head that is a verb
   reads as the verb, never as a nickname spelled the same (answer (c))."
  (let* ((g (lexicon-grammar lexicon))
         (verbs (getf g :verbs))
         (vocab (lexicon-vocab lexicon)))
    (flet ((verb-p (seg) (member seg verbs :test #'string=))
           (aspect-p (seg)
             (or (and (member :digits (getf g :aspects)) (every #'digit-char-p seg))
                 (member seg (getf g :aspects) :test #'equal))))
      (multiple-value-bind (scope stem) (scope-of name)
        (let* ((segs (segments stem))
               (n (length segs))
               (prefix (and (> n 1) (second (assoc (first segs) (getf g :role-prefixes) :test #'equal))))
               (suffix (and (> n 1) (second (assoc (car (last segs)) (getf g :role-suffixes) :test #'equal))))
               (last-seg (car (last segs)))
               (bare-p (and (getf g :predicate-bare) (not suffix) last-seg (> (length last-seg) 2)
                            (char= #\P (char last-seg (1- (length last-seg))))
                            (not (verb-p last-seg))
                            (>= (gethash (subseq last-seg 0 (1- (length last-seg))) vocab 0) 3)
                            (< (gethash last-seg vocab 0) 3)))
               (content (if (eq suffix :predicate) (butlast segs) segs))
               (declared nil))
          (multiple-value-bind (s0 s0-decl) (lexicon-at lexicon :subject content 0 file)
            (multiple-value-bind (d0 d0-decl) (lexicon-at lexicon :domain content 0 file)
              (let* ((head-verb (and content (getf g :verb-over-nickname) (verb-p (first content))))
                     (domain (and d0 (not head-verb) (or (null s0) (> (length d0) (length s0))) d0))
                     (i (+ (length domain) (if (and prefix (not (verb-p (first content))) (null domain)) 1 0))))
                (when domain (setf declared d0-decl))
                (multiple-value-bind (subject s-decl) (lexicon-at lexicon :subject content i file)
                  (declare (ignore s0-decl))
                  (when (and subject s-decl) (setf declared s-decl))
                  (let* ((rest (and subject (remove-if #'aspect-p (nthcdr (+ i (length subject)) content))))
                         (verb (or (and subject (find-if #'verb-p rest))
                                   (and (< i (length content)) (verb-p (nth i content)) (nth i content))))
                         (later (and (not subject) verb
                                     (loop for j from (1+ i) below (length content)
                                           thereis (lexicon-at lexicon :subject content j file))))
                         (shape (cond ((null content) :none)
                                      (subject (cond ((null rest) :subject)
                                                     ((find-if #'verb-p rest) :subject-verb)
                                                     (t :subject-attribute)))
                                      (verb (if later :verb-subject :verb-object))
                                      (domain :domain-words)
                                      (t :none)))
                         (affix (or prefix suffix (and bare-p :predicate-bare)))
                         (scope-ok (and (member scope (expected-scopes g roles)) t)))
                    (list :scope scope :scope-ok scope-ok :affix affix
                          :domain (join domain) :subject (join (or subject later)) :verb verb
                          :shape shape :declared declared
                          :regular (and scope-ok (or affix (not (eq shape :none))) t))))))))))))

(defparameter +definers+
  '(("defun" . "function") ("defmacro" . "macro") ("defgeneric" . "generic")
    ("defmethod" . "method") ("defclass" . "class") ("defstruct" . "structure")
    ("define-record" . "structure") ("defvar" . "variable")
    ("defparameter" . "parameter") ("defconstant" . "constant") ("deftype" . "type")
    ("define-condition" . "condition") ("define-compiler-macro" . "compiler-macro")
    ("define-symbol-macro" . "symbol-macro") ("define-modify-macro" . "macro")
    ("define-setf-expander" . "setf-expander")
    ("define-method-combination" . "method-combination") ("defpackage" . "package"))
  "The code DOM's definer elements and the role each one's name takes
   (internal record of 2026-11-20's census-src.lisp).")

(defparameter +not-definers+
  '("DEFAULT" "DEFER" "DEFINED" "DEFINITION" "DEFINITE" "DEFLATE" "DEFINE-"
    "DEFINING" "DEFINER" "DEFUN-")
  "Operator prefixes beginning DEF that are ordinary words, not definers.")

(defun tag (n) (ignore-errors (cd:node-tag n)))

(defun attr (n key)
  (cdr (assoc key (ignore-errors (cd:node-attributes-alist n)) :test #'string=)))

(defun kids (n)
  "N's element children (the code DOM's nodes, no trivia)."
  (remove-if-not #'tag (ignore-errors (cd:node-children n))))

(defun leaf-text (n)
  "The text a leaf N spells — a symbol's or keyword's name, a string's
   value — or NIL."
  (let ((tg (tag n)))
    (cond ((member tg '("symbol" "keyword") :test #'equal) (attr n "name"))
          ((equal tg "string") (attr n "value"))
          (t nil))))

(defun definer-call-p (n)
  "N is a call whose operator is spelled as a definer: DEFINE-..., or DEF
   followed by a word none of +NOT-DEFINERS+ begins."
  (let ((op (and (equal (tag n) "call") (attr n "name"))))
    (and op (> (length op) 3)
         (or (and (> (length op) 7) (string= "DEFINE-" op :end2 7))
             (and (string= "DEF" op :end2 3)
                  (notany (lambda (p) (and (>= (length op) (length p)) (string= p op :end2 (length p))))
                          +not-definers+))))))

(defun conc-name-of (n)
  "The conc-name a defstruct or define-record element N declares, without
   its trailing separator: \"\" for (:conc-name nil), NIL when it declares
   none (the structure's own name is then its conc-name)."
  (dolist (k (kids n))
    (dolist (o (if (equal (tag k) "options") (kids k) (list k)))
      (when (and (member (tag o) '("call" "slot") :test #'equal)
                 (equal (attr o "name") "CONC-NAME"))
        (let ((text (leaf-text (first (kids o)))))
          (return-from conc-name-of
            (if (or (null text) (string-equal text "NIL")) "" (string-right-trim "-" text))))))))

(defun package-domains (n)
  "The domain texts a defpackage element N gives: its name's last segment
   (after the last / or .), its nicknames, its local nicknames."
  (let* ((name (or (attr n "name") ""))
         (tail (subseq name (1+ (max (or (position #\/ name :from-end t) -1)
                                     (or (position #\. name :from-end t) -1)))))
         (acc (list tail)))
    (dolist (k (kids n))
      (cond ((equal (attr k "name") "NICKNAMES")
             (dolist (x (kids k)) (let ((s (leaf-text x))) (when s (push s acc)))))
            ((equal (attr k "name") "LOCAL-NICKNAMES")
             (dolist (x (kids k)) (let ((s (attr x "name"))) (when s (push s acc)))))))
    (remove "" (mapcar #'string-upcase acc) :test #'string=)))

(defun subsystem (file)
  "src/DIR/... -> DIR; a file directly under src/ -> (top)."
  (let ((parts (uiop:split-string file :separator "/")))
    (if (> (length parts) 2) (second parts) "(top)")))

(defun written-prefix (node operator)
  "The package qualifier of the name the definer NODE (head OPERATOR, lower
   case) spells, AS WRITTEN — bars and a leading #: dropped — or NIL when
   it is unqualified: the code DOM keeps a definer's name as an attribute
   without its qualifier, so it is read from NODE's source text, its owned
   comments skipped by the search for the operator; a (SETF NAME) or (NAME
   OPTION ...) name is read at NAME."
  (let* ((text (or (ignore-errors (cd:source-text node)) ""))
         (start (search (format nil "(~a" operator) text :test #'char-equal))
         (n (length text))
         (i (if start (+ start 1 (length operator)) n)))
    (flet ((skip () (loop while (and (< i n) (member (char text i) '(#\Space #\Tab #\Newline #\Return)))
                          do (incf i))))
      (skip)
      (when (and (< i n) (char= (char text i) #\())
        (incf i)
        (when (and (<= (+ i 5) n) (string-equal "setf " text :start2 i :end2 (+ i 5)))
          (incf i 5))
        (skip))
      (let ((token (with-output-to-string (o)
                     (let ((bar nil))
                       (loop
                         (when (>= i n) (return))
                         (let ((c (char text i)))
                           (cond ((char= c #\|) (setf bar (not bar)))
                                 ((and (not bar) (member c '(#\Space #\Tab #\Newline #\Return #\( #\))))
                                  (return)))
                           (write-char c o))
                         (incf i))))))
        (let ((colon (let ((bar nil))
                       (dotimes (k (length token))
                         (let ((c (char token k)))
                           (when (char= c #\|) (setf bar (not bar)))
                           (when (and (not bar) (char= c #\:)) (return k)))))))
          (and colon (plusp colon)
               (remove #\| (string-left-trim "#" (subseq token 0 colon)))))))))

(defun file-facts (file path)
  "What FILE (relative; PATH where it is read) gives the parse: (values DEFS
   SUBJECTS DOMAINS HOMES). DEFS one plist per defining node outside a
   backquote (:NAME :SYMBOL-P :ROLE :OPERATOR :PACKAGE :FILE, and for a
   symbol name :FILE-PACKAGE and :PREFIX, its qualifier as written);
   SUBJECTS the names of the classes, structures, records and conditions it
   defines and their conc-names; DOMAINS what its defpackage forms name;
   HOMES what resolves a qualifier to a home (decision of 2026-11-15): a plist
   :NICKNAMES ((PACKAGE NICK TARGET) ...) from its defpackage forms,
   :PACKAGES the packages they define, :VOCABULARIES one (:NAME :FULL-NAME
   :URI) per define-xml-vocabulary form outside a backquote."
  (let ((dom (handler-bind ((warning #'muffle-warning)) (cd:file-to-dom path)))
        (pkg "?") (defs '()) (subjects '()) (domains '())
        (nicks '()) (packages '()) (vocabs '()))
    (labels ((walk (n quoted)
               (let* ((tg (tag n))
                      (definer (cdr (assoc tg +definers+ :test #'equal)))
                      (call (and (not definer) (definer-call-p n))))
                 (when (and (equal tg "call") (equal (attr n "name") "IN-PACKAGE"))
                   (setf pkg (string-upcase (or (leaf-text (first (kids n))) "?"))))
                 (when (and (equal tg "call") (equal (attr n "name") "DEFINE-XML-VOCABULARY") (not quoted))
                   (let ((plist (loop for (k v) on (rest (kids n)) by #'cddr
                                      when (equal (tag k) "keyword")
                                        append (list (intern (string-upcase (attr k "name")) :keyword) (leaf-text v)))))
                     (push (list :name (leaf-text (first (kids n))) :full-name (getf plist :full-name)
                                 :uri (getf plist :uri))
                           vocabs)))
                 (when (and (or definer call) (not quoted))
                   (let* ((first-kid (first (kids n)))
                          (name (if call (leaf-text first-kid) (or (attr n "name") (leaf-text first-kid))))
                          (symbol-p (if call (equal (tag first-kid) "symbol") (and name t))))
                     (push (list :name name :symbol-p symbol-p
                                 :role (or definer (format nil "define:~a" (attr n "name")))
                                 :operator (if call (attr n "name") (string-upcase tg))
                                 :package (or (and call (attr n "package")) pkg) :file file
                                 :file-package pkg
                                 :prefix (and symbol-p (not (equal definer "package"))
                                              (if call (attr first-kid "package") (written-prefix n tg))))
                           defs)
                     (when (and name (member definer '("class" "structure" "condition") :test #'equal))
                       (push name subjects)
                       (let ((conc (and (equal definer "structure") (conc-name-of n))))
                         (when (and conc (plusp (length conc))) (push conc subjects))))
                     (when (equal definer "package")
                       (setf domains (append (package-domains n) domains))
                       (when name (push name packages))
                       (dolist (k (kids n))
                         (when (equal (attr k "name") "LOCAL-NICKNAMES")
                           (dolist (x (kids k))
                             (let ((nick (attr x "name")) (target (leaf-text (first (kids x)))))
                               (when (and name nick target) (push (list name nick target) nicks)))))))))
                 (dolist (k (kids n))
                   (walk k (or quoted (equal tg "backquote")))))))
      (walk dom nil))
    (values (nreverse defs) subjects domains
            (list :nicknames nicks :packages packages :vocabularies vocabs))))

(defun resolve-home (prefix file-package tree)
  "The package a name written with qualifier PREFIX in a file in
   FILE-PACKAGE is homed in, as TREE (READ-TREE) declares packages: the
   file package's local nickname PREFIX, else a vocabulary whose name (its
   global nickname) is PREFIX, else PREFIX itself; unqualified, the file's
   package. Compared case-insensitively, as the code DOM upcases a
   package's name in IN-PACKAGE."
  (cond ((null prefix) file-package)
        ((third (find-if (lambda (k) (and (string-equal (first k) file-package) (string-equal (second k) prefix)))
                         (getf tree :nicknames))))
        ((getf (find prefix (getf tree :vocabularies) :key (lambda (v) (getf v :name)) :test #'string-equal)
               :full-name))
        (t prefix)))

(defun read-tree (root)
  "Every src/**/*.lisp under ROOT read with FILE-FACTS: a plist :DEFS
   :SUBJECTS :DOMAINS (the src/ directories among them) :FILES (read)
   :FAILED ((FILE . REASON) ...), and what resolves a home: :NICKNAMES
   :PACKAGES :VOCABULARIES. Each def with a symbol name carries its :HOME
   (RESOLVE-HOME)."
  (let* ((root (uiop:ensure-directory-pathname root))
         (files (sort (mapcar (lambda (p) (enough-namestring p root))
                              (directory (merge-pathnames "src/**/*.lisp" root)))
                      #'string<))
         (defs '()) (subjects '()) (domains '()) (failed '())
         (nicks '()) (packages '()) (vocabs '()))
    (dolist (file files)
      (handler-case
          (multiple-value-bind (d s m h) (file-facts file (namestring (merge-pathnames file root)))
            (setf defs (revappend d defs) subjects (append s subjects) domains (append m domains)
                  nicks (append (getf h :nicknames) nicks) packages (append (getf h :packages) packages)
                  vocabs (append (getf h :vocabularies) vocabs)))
        (error (e) (push (cons file (princ-to-string e)) failed))))
    (let ((tree (list :defs (nreverse defs) :subjects (remove-duplicates subjects :test #'string-equal)
                      :domains (remove-duplicates (append domains
                                                          (mapcar (lambda (f) (string-upcase (subsystem f))) files))
                                                  :test #'string-equal)
                      :files (- (length files) (length failed)) :failed (nreverse failed)
                      :nicknames nicks :packages packages :vocabularies vocabs)))
      (setf (getf tree :defs)
            (mapcar (lambda (d)
                      (if (getf d :symbol-p)
                          (list* :home (resolve-home (getf d :prefix) (getf d :file-package) tree) d)
                          d))
                    (getf tree :defs)))
      tree)))

(defun library-homes (grammar tree)
  "The homes of GRAMMAR's spec-named libraries (decision of 2026-11-15) in TREE
   (READ-TREE): (values HOMES PROBLEMS), HOMES ((HOME . LIBRARY) ...) —
   LIBRARY the namespace URI, or the :HOME of a :NONE library — and
   PROBLEMS a string for each library src/ does not register: a namespace
   no define-xml-vocabulary form gives a :URI, a :HOME no defpackage
   defines."
  (let ((homes '()) (problems '()))
    (dolist (lib (getf (getf grammar :outside) :libraries))
      (let ((ns (getf lib :namespace)))
        (if (stringp ns)
            (let ((vocab (find ns (getf tree :vocabularies) :key (lambda (v) (getf v :uri)) :test #'equal)))
              (if (and vocab (getf vocab :full-name))
                  (push (cons (getf vocab :full-name) ns) homes)
                  (push (format nil "library ~a: no define-xml-vocabulary in src/ gives that :URI" ns) problems)))
            (let ((home (getf lib :home)))
              (if (member home (getf tree :packages) :test #'string-equal)
                  (push (cons home home) homes)
                  (push (format nil "library ~a: no defpackage in src/ defines it" home) problems))))))
    (values (nreverse homes) (nreverse problems))))

(defun bare-name (name)
  "NAME without a (SETF ...) wrapper."
  (if (and (> (length name) 6) (string-equal "(SETF " name :end2 6))
      (string-trim " )" (subseq name 6))
      name))

(defun tree-names (tree &optional libraries)
  "TREE's (READ-TREE) defined NAMES: one plist per (package, name) —
   :NAME :PACKAGE :FILE (the first) :SUBSYSTEM :ROLES — from the forms whose
   name is a symbol, defpackage left out. Second value: the registrations
   (forms whose name is not a symbol, and names homed in one of LIBRARIES,
   LIBRARY-HOMES's ((HOME . LIBRARY) ...): outside the grammar, answer (d)
   and decision of 2026-11-15) as ((OPERATOR-OR-LIBRARY . COUNT) ...), a library's
   names counted once each."
  (let ((table (make-hash-table :test 'equal)) (order '()) (outside (make-hash-table :test 'equal))
        (registered (make-hash-table :test 'equal)))
    (dolist (d (getf tree :defs))
      (cond ((equal (getf d :role) "package"))
            ((not (and (getf d :symbol-p) (getf d :name)))
             (incf (gethash (getf d :operator) outside 0)))
            ((and libraries (assoc (getf d :home) libraries :test #'string-equal))
             (let ((key (list (getf d :home) (string-upcase (bare-name (getf d :name))))))
               (unless (gethash key registered)
                 (setf (gethash key registered) t)
                 (incf (gethash (cdr (assoc (getf d :home) libraries :test #'string-equal)) outside 0)))))
            (t
             (let* ((setf-p (string/= (bare-name (getf d :name)) (getf d :name)))
                    (name (string-upcase (bare-name (getf d :name))))
                    (role (if setf-p (format nil "setf-~a" (getf d :role)) (getf d :role)))
                    (key (cons (getf d :package) name))
                    (row (gethash key table)))
               (if row
                   (pushnew role (getf (cdr row) :roles) :test #'equal)
                   (let ((new (list :name name :package (getf d :package) :file (getf d :file)
                                    :subsystem (subsystem (getf d :file)) :roles (list role))))
                     (setf (gethash key table) (cons key new))
                     (push key order)))))))
    (values (mapcar (lambda (k) (cdr (gethash k table))) (nreverse order))
            (sort (loop for k being the hash-keys of outside using (hash-value v) collect (cons k v))
                  #'> :key #'cdr))))

(defun source-lexicon (&key (tree (read-tree (root))) (grammar (read-grammar)) (declared t))
  "The LEXICON the source gives: TREE's subjects and domains, its names'
   segment counts, GRAMMAR's declared heads unless DECLARED is NIL."
  (make-lexicon grammar :subjects (getf tree :subjects) :domains (getf tree :domains)
                        :names (mapcar (lambda (r) (getf r :name)) (tree-names tree))
                        :declared declared))

(defun source-names (&key (root (root)) (grammar (read-grammar)) (declared t))
  "Every name a src/ form under ROOT defines, parsed by GRAMMAR: (values
   ROWS STATS). ROWS are TREE-NAMES's plists with PARSE-NAME's added; STATS
   a plist :FILES :FAILED :NAMES :REGULAR :BY-DECLARED (regular by a
   declared head) :OUTSIDE (the registrations, by operator or spec-named
   library) :LIBRARIES (the libraries src/ registers) :LIBRARY-PROBLEMS
   (LIBRARY-HOMES's). DECLARED NIL reads without the declared heads. The
   lexicon's segment counts are read over every name a form spells, a
   library's among them, as before decision of 2026-11-15."
  (let* ((tree (read-tree root))
         (lexicon (source-lexicon :tree tree :grammar grammar :declared declared)))
    (multiple-value-bind (libraries library-problems) (library-homes grammar tree)
      (multiple-value-bind (names outside) (tree-names tree libraries)
        (let ((rows (mapcar (lambda (r)
                              (append r (parse-name (getf r :name) (getf r :roles)
                                                    :file (getf r :file) :lexicon lexicon)))
                            names)))
          (values rows
                  (list :files (getf tree :files) :failed (getf tree :failed)
                        :names (length rows)
                        :regular (count-if (lambda (r) (getf r :regular)) rows)
                        :by-declared (count-if (lambda (r) (and (getf r :regular) (getf r :declared))) rows)
                        :outside outside :libraries libraries :library-problems library-problems)))))))

(defun by-subsystem (rows)
  "ROWS' names grouped by subsystem: ((SUBSYSTEM NAME ...) ...), both
   sorted."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (r rows) (pushnew (getf r :name) (gethash (getf r :subsystem) table) :test #'string=))
    (sort (loop for k being the hash-keys of table using (hash-value v)
                collect (cons k (sort (copy-list v) #'string<)))
          #'string< :key #'car)))

(defun git-commit ()
  "The root's HEAD, short, or \"unknown\"."
  (or (ignore-errors
       (string-trim '(#\Newline #\Space)
                    (uiop:run-program (list "git" "-C" (namestring (root)) "rev-parse" "--short" "HEAD")
                                      :output :string)))
      "unknown"))

(defun emit-base (&key write (stream *standard-output*))
  "The label's BASE for the tree as it stands: every name the grammar does
   not read as regular, by subsystem, with its provenance. WRITE it to
   *BASE-FILE*, or print it. Rows are emitted, never typed: a name leaves
   the base only by a re-emit, after it became regular or went away.
   Returns (values NOT-REGULAR NAMES)."
  (multiple-value-bind (rows stats) (source-names)
    (let* ((irregular (remove-if (lambda (r) (getf r :regular)) rows))
           (groups (by-subsystem irregular))
           (provenance (list :measured (multiple-value-bind (s mi h d mo y) (get-decoded-time)
                                         (declare (ignore s))
                                         (format nil "~d-~2,'0d-~2,'0d ~2,'0d:~2,'0d" y mo d h mi))
                             :commit (git-commit) :names (getf stats :names)
                             :not-regular (length irregular) :files (getf stats :files))))
      (flet ((emit (o)
               (let ((*print-pretty* nil) (*print-case* :downcase))
                 (format o ";;;; data/name-grammar-base.sexp — the frozen BASE of the name-grammar~%~
                            ;;;; label (decision of 2026-11-20, internal record of 2026-11-21; tools/name-grammar.lisp): every name~%~
                            ;;;; a src/ form defines that data/name-grammar.sexp did not read as~%~
                            ;;;; regular when it was emitted, by subsystem. The label REPORTS a name~%~
                            ;;;; not regular and not here; it never fails on one. Emitted by~%~
                            ;;;; (name-grammar:emit-base :write t); a row is never typed by hand.~%~%")
                 (format o "(:name-grammar-base~% :provenance ~s~% :names~% (" provenance)
                 (loop for (sub . names) in groups
                       for first = t then nil
                       do (format o "~:[~%  ~;~](~s" first sub)
                          (loop for n in names
                                for k from 0
                                do (format o "~:[ ~;~%   ~]~s" (zerop (mod k 4)) n))
                          (format o ")"))
                 (format o "))~%"))))
        (if write
            (with-open-file (o (merge-pathnames *base-file* (root)) :direction :output
                                                                   :if-exists :supersede :external-format :utf-8)
              (emit o)
              (format stream "~&  name-grammar: wrote ~a: ~d of ~d names not regular~%"
                      *base-file* (length irregular) (getf stats :names)))
            (emit stream)))
      (values (length irregular) (getf stats :names)))))

(defun read-base (&optional (file *base-file*))
  "The base FILE as (values TABLE PROVENANCE PROBLEM): TABLE a name ->
   subsystem hash table; PROBLEM a string when the file is missing or does
   not read as one (:NAME-GRAMMAR-BASE ...) form (TABLE then NIL)."
  (handler-case
      (with-open-file (in (merge-pathnames file (root)) :external-format :utf-8)
        (let* ((*read-eval* nil) (*package* (find-package :keyword))
               (form (read in)))
          (if (not (and (consp form) (eq (first form) :name-grammar-base)))
              (values nil nil (format nil "~a is not a (:NAME-GRAMMAR-BASE ...) form" file))
              (let ((table (make-hash-table :test 'equal)))
                (dolist (group (getf (rest form) :names))
                  (dolist (n (rest group)) (setf (gethash n table) (first group))))
                (values table (getf (rest form) :provenance) nil)))))
    (error (e) (values nil nil (format nil "~a does not read: ~a" file e)))))

(defun report-booked (label rows stream &key (shown 12))
  "Print ROWS (names reported as not regular) per subsystem, most first,
   with the first SHOWN names of each, under LABEL."
  (let ((groups (sort (by-subsystem rows) #'> :key #'length)))
    (format stream "~&  ~a: ~d not regular, by subsystem:~{ ~{~a ~d~}~^,~}~%" label (length rows)
            (mapcar (lambda (g) (list (car g) (length (cdr g)))) groups))
    (dolist (g groups)
      (format stream "    ~a:~{ ~a~}~:[~; ...~]~%" (car g)
              (subseq (cdr g) 0 (min shown (length (cdr g)))) (> (length (cdr g)) shown)))))

(defun report-new (&key since (declared t) (stream *standard-output*) (shown 12))
  "The label's question asked of a PAST tree instead of the base: the names
   today's src/ defines whose name no form of SINCE's src/ defined (SINCE a
   directory holding that tree's src/, e.g. `git archive REV src | tar -x'),
   and of those the ones the grammar does not read as regular, per
   subsystem (DECLARED NIL: without the declared heads). Returns (values
   BOOKED NEW).

   Unit: names — one (package, symbol name) a src/ defining form spells,
   new when no form of the past tree spelled that symbol name."
  (let ((old (make-hash-table :test 'equal)))
    (dolist (d (getf (read-tree since) :defs))
      (when (and (getf d :symbol-p) (getf d :name))
        (setf (gethash (string-upcase (bare-name (getf d :name))) old) t)))
    (multiple-value-bind (rows stats) (source-names :declared declared)
      (let* ((new (remove-if (lambda (r) (gethash (getf r :name) old)) rows))
             (booked (remove-if (lambda (r) (getf r :regular)) new)))
        (format stream "~&  name-grammar: ~d names (~d regular); ~d new since ~a, ~d of them regular~%"
                (getf stats :names) (getf stats :regular) (length new) since
                (- (length new) (length booked)))
        (report-booked "new names" booked stream :shown shown)
        (values (length booked) (length new))))))

(defun marked-name (text)
  "TEXT's bare name, upcased, when it is spelled *x* or +x+ (a package
   qualifier dropped); else NIL."
  (let* ((colon (position #\: text :from-end t))
         (name (string-upcase (if colon (subseq text (1+ colon)) text)))
         (n (length name)))
    (and (> n 2)
         (or (and (char= (char name 0) #\*) (char= (char name (1- n)) #\*))
             (and (char= (char name 0) #\+) (char= (char name (1- n)) #\+)))
         name)))

(defun spelled-forms-text (path names)
  "Decision of 2026-11-25's prefilter of a file of the :TEST-REBINDING-SCOPE: the
   top-level forms of PATH that spell one of NAMES (an EQUAL table of bare
   names, src/'s defparameters) as a symbol, and every IN-PACKAGE form, as
   one text; NIL when no form spells one, so that file's code DOM is never
   built. Read by the lexical parse alone (SP:PARSE-FILE): of
   test/xqueryx-tests.lisp it takes 0.2 s where the code DOM takes 21 s
   (internal record of 2026-11-25 S1). A form dropped spells none of NAMES, so it holds no
   binding of one; the IN-PACKAGE forms keep each kept form's package."
  (let* ((source (sp:parse-file path))
         (text (sp:source-text source))
         (kept '())
         (spelled nil))
    (flet ((spells-p (form)
             (sp:map-nodes (lambda (n)
                             (when (and (eq (sp:node-kind n) :token) (sp:node-name n)
                                        (gethash (marked-name (sp:node-name n)) names))
                               (return-from spells-p t)))
                           (list form))
             nil)
           (in-package-p (form)
             (let ((head (and (eq (sp:node-kind form) :list)
                              (find-if-not (lambda (n) (member (sp:node-kind n) '(:comment :block-comment)))
                                           (sp:node-children form)))))
               (and head (eq (sp:node-kind head) :token) (equal (sp:node-name head) "IN-PACKAGE")))))
      (dolist (form (sp:source-forms source))
        (let ((spells (spells-p form)))
          (when spells (setf spelled t))
          (when (or spells (in-package-p form))
            (push (subseq text (sp:node-start form) (sp:node-end form)) kept)))))
    (and spelled (format nil "~{~a~%~}" (nreverse kept)))))

(defun binding-events (path grammar &key text)
  "Every event of a marked name (*x* or +x+) in the file PATH, as (NAME
   KIND FILE-PACKAGE WRITTEN-PACKAGE): KIND :DEFPARAMETER, :DEFVAR or
   :DEFCONSTANT (a defining form outside a backquote); :BOUND (a LET or
   LET* binding, or a symbol in the first argument of another of GRAMMAR's
   :REBINDING-OPERATORS, PROGV); :SET (the place of one of its
   :SETTING-OPERATORS); :READ (any other spelling of the symbol, or a
   string that is its name: the symbol read by name — and, decision of 2026-11-23,
   the place of one of its :VALUE-READING-OPERATORS whose form's parent
   element is one of its :VALUE-USING-PARENTS: (FORMAT NIL \"~D\" (INCF
   *X*)) sets *X* and reads it, a statement (INCF *X*) only sets it).
   WRITTEN-PACKAGE is the qualifier a symbol is written with, or NIL.
   TEXT, when given, is read in place of the file (SPELLED-FORMS-TEXT's
   forms of it, decision of 2026-11-25)."
  (let* ((dom (handler-bind ((warning #'muffle-warning))
                (if text (cd:text-to-dom text) (cd:file-to-dom path))))
         (rebinders (getf grammar :rebinding-operators))
         (let-tags (append (and (member "LET" rebinders :test #'string=) '("let"))
                           (and (member "LET*" rebinders :test #'string=) '("let-star"))))
         (setters (getf grammar :setting-operators))
         (value-readers (getf grammar :value-reading-operators))
         (value-parents (getf grammar :value-using-parents))
         (acc '()) (pkg "?"))
    (labels ((note (text kind &optional written)
               (let ((name (and text (marked-name text))))
                 (when name (push (list name kind pkg written) acc))))
             (symbols-below (n)
               (if (equal (tag n) "symbol") (list n) (mapcan #'symbols-below (kids n))))
             (walk (n quoted parent)
               (let* ((tg (tag n))
                      (ks (kids n))
                      (op (and (equal tg "call") (attr n "name")))
                      (setting (and op (assoc op setters :test #'string=)))
                      (used (and setting (member op value-readers :test #'string=)
                                 (member parent value-parents :test #'string=))))
                 (when (equal op "IN-PACKAGE")
                   (setf pkg (string-upcase (or (leaf-text (first ks)) "?"))))
                 (cond
                   ((member tg '("defparameter" "defvar" "defconstant") :test #'equal)
                    (unless quoted (note (attr n "name") (intern (string-upcase tg) :keyword)))
                    (dolist (k ks) (walk k quoted tg)))
                   ((member tg let-tags :test #'equal)
                    (dolist (k ks)
                      (if (equal (tag k) "bindings")
                          (dolist (b (kids k))
                            (if (equal (tag b) "binding")
                                (progn (note (attr b "name") :bound)
                                       (dolist (v (kids b)) (walk v quoted "binding")))
                                (walk b quoted "bindings")))
                          (walk k quoted tg))))
                   ((and op (not (member op '("LET" "LET*") :test #'string=))
                         (member op rebinders :test #'string=))
                    (when ks
                      (dolist (s (symbols-below (first ks))) (note (attr s "name") :bound (attr s "package")))
                      (dolist (k (rest ks)) (walk k quoted tg))))
                   (setting
                    (loop for k in ks
                          for i from 0
                          do (let ((place-p (case (second setting)
                                              (:pairs (evenp i))
                                              (:list (zerop i))
                                              (t (eql i (second setting))))))
                               (cond ((and place-p (equal (tag k) "symbol"))
                                      (note (attr k "name") :set (attr k "package"))
                                      (when used (note (attr k "name") :read (attr k "package"))))
                                     ((and place-p (eq (second setting) :list))
                                      (dolist (s (symbols-below k)) (note (attr s "name") :set (attr s "package"))))
                                     (t (walk k quoted tg))))))
                   ((equal tg "symbol") (note (attr n "name") :read (attr n "package")))
                   ((equal tg "string") (note (attr n "value") :read))
                   (t (dolist (k ks) (walk k (or quoted (equal tg "backquote")) tg)))))))
      (walk dom nil nil))
    (nreverse acc)))

(defun symbol-events (name pkg table)
  "NAME's events (TABLE: name -> (KIND FILE FILE-PACKAGE WRITTEN) ...) that
   are the symbol PKG::NAME's: all of them when every defining form of NAME
   is in one package; when NAME is defined in more than one — two symbols,
   a bare-name collision (internal record of 2026-11-23 S1: four) — those written with a
   qualifier naming PKG (its name, or the segment after its last /) or,
   unqualified, met in a file in PKG."
  (let* ((events (gethash name table))
         (pkgs (remove-duplicates
                (loop for e in events
                      when (member (first e) '(:defparameter :defvar :defconstant)) collect (third e))
                :test #'string-equal)))
    (if (<= (length pkgs) 1)
        events
        (remove-if-not (lambda (e)
                         (let ((w (fourth e)))
                           (if w
                               (or (string-equal w pkg)
                                   (string-equal w (subseq pkg (1+ (or (position #\/ pkg :from-end t) -1)))))
                               (string-equal (third e) pkg))))
                       events))))

(defun table-names (file variable)
  "The marked names the defvar or defparameter VARIABLE of FILE (relative
   to the root) lists as strings: a list a PROGV binds by name
   (:REBINDING-TABLES)."
  (let ((acc '()))
    (labels ((strings (n)
               (if (equal (tag n) "string") (list (attr n "value")) (mapcan #'strings (kids n))))
             (walk (n)
               (if (and (member (tag n) '("defparameter" "defvar") :test #'equal)
                        (string-equal (attr n "name") variable))
                   (setf acc (append (remove nil (mapcar #'marked-name (strings n))) acc))
                   (mapc #'walk (kids n)))))
      (walk (handler-bind ((warning #'muffle-warning))
              (cd:file-to-dom (namestring (merge-pathnames file (root)))))))
    acc))

(defun parameter-roles (&key (grammar (read-grammar)) report (stream *standard-output*))
  "Every defparameter SYMBOL src/ defines, given its ROLE by its bindings
   (answer (a), decision of 2026-11-15): GRAMMAR's :BINDING-CLASSES tried in order
   over the events BINDING-EVENTS reads in its :REBINDING-SCOPE (and the
   names its :REBINDING-TABLES list, bound by name), the first class whose
   :WHEN holds; that class's :ROLE spelled as :ROLE-SPELLING says. (values
   ROWS STATS): ROWS one plist per symbol, :NAME :PACKAGE :FILE :CLASS
   :ROLE :MARKER (:SPECIAL for *x*, :CONSTANT for +x+) :AGAINST (its
   marker is not its role's spelling, or it has no role); STATS :FILES
   :FAILED. REPORT prints the counts and the names spelled against their
   role. A report: nothing fails and nothing is renamed.

   Decision of 2026-11-23: a symbol its :HOST-TUNABLES lists (by name and defining
   file) satisfies :HOST-TUNABLE; the files of its :TEST-REBINDING-SCOPE
   are read into a table of their own, and a symbol one of them binds is
   marked :TEST-REBOUND on its row and reported under that heading — never
   :BOUND, never its class. STATS gives :TEST-FILES too. Decision of 2026-11-25: of
   each such file only the forms that spell a src/ defparameter's name are
   read (SPELLED-FORMS-TEXT), and a file with none is not read at all —
   STATS' :TEST-FILES-READ.

   Unit: one defparameter symbol — (package, name): a bare name defined in
   two packages is two."
  (let* ((root (root))
         (files (sort (loop for d in (getf grammar :rebinding-scope)
                            append (mapcar (lambda (p) (enough-namestring p root))
                                           (directory (merge-pathnames (format nil "~a**/*.lisp" d) root))))
                      #'string<))
         (test-files (sort (loop for d in (getf grammar :test-rebinding-scope)
                                 append (mapcar (lambda (p) (enough-namestring p root))
                                                (directory (merge-pathnames (format nil "~a**/*.lisp" d) root))))
                           #'string<))
         (table (make-hash-table :test 'equal)) (failed '())
         (test-table (make-hash-table :test 'equal)) (test-read 0)
         (hosts (getf grammar :host-tunables))
         (by-name (loop for (file variable) in (getf grammar :rebinding-tables)
                        append (ignore-errors (table-names file variable))))
         (spelling (getf grammar :role-spelling))
         (classes (getf grammar :binding-classes)))
    (dolist (file files)
      (handler-case
          (dolist (e (binding-events (namestring (merge-pathnames file root)) grammar))
            (push (list (second e) file (third e) (fourth e)) (gethash (first e) table)))
        (error (c) (push (cons file (princ-to-string c)) failed))))
    ;; decision of 2026-11-23 (b): test/'s events, in a table of their own — decision
    ;; 884: of each file only the forms that spell a src/ defparameter
    (let ((names (make-hash-table :test 'equal)))
      (loop for name being the hash-keys of table using (hash-value events)
            when (find-if (lambda (e) (and (eq (first e) :defparameter) (eql 0 (search "src/" (second e)))))
                          events)
              do (setf (gethash name names) t))
      (dolist (file test-files)
        (handler-case
            (let* ((path (namestring (merge-pathnames file root)))
                   (text (spelled-forms-text path names)))
              (when text
                (incf test-read)
                (dolist (e (binding-events path grammar :text text))
                  (push (list (second e) file (third e) (fourth e)) (gethash (first e) test-table)))))
          (error (c) (push (cons file (princ-to-string c)) failed)))))
    (let* ((params (remove-duplicates
                    (loop for name being the hash-keys of table using (hash-value events)
                          append (loop for e in events
                                       when (and (eq (first e) :defparameter) (eql 0 (search "src/" (second e))))
                                         collect (list name (third e) (second e))))
                    :test (lambda (a b) (and (string= (first a) (first b)) (string-equal (second a) (second b))))))
           (rows (sort (mapcar
                        (lambda (p)
                          (destructuring-bind (name pkg file) p
                            (let* ((events (symbol-events name pkg table))
                                   (holds (lambda (pred)
                                            (ecase pred
                                              (:bound (or (find :bound events :key #'first)
                                                          (member name by-name :test #'string=)))
                                              (:set (find :set events :key #'first))
                                              (:defined-again
                                               (> (count-if (lambda (e) (member (first e) '(:defparameter :defvar :defconstant)))
                                                            events)
                                                  1))
                                              (:host-tunable
                                               (find-if (lambda (h) (and (equal (getf h :name) name)
                                                                         (equal (getf h :file) file)))
                                                        hosts))
                                              (:read (find :read events :key #'first))
                                              (:otherwise t))))
                                   (class (find-if (lambda (c) (some holds (getf (rest c) :when))) classes))
                                   (role (and class (not (eq (getf (rest class) :role) :none))
                                              (getf (rest class) :role)))
                                   (marker (if (char= (char name 0) #\*) :special :constant))
                                   (expected (and role (second (assoc role spelling))))
                                   (test-bound
                                    (let ((both (make-hash-table :test 'equal)))
                                      (setf (gethash name both)
                                            (append (gethash name table) (gethash name test-table)))
                                      (some (lambda (e) (and (eq (first e) :bound)
                                                             (member e (gethash name test-table))))
                                            (symbol-events name pkg both)))))
                              (list :name name :package pkg :file file :class (first class) :role role
                                    :marker marker :against (not (eq expected marker))
                                    :test-rebound (and test-bound t)))))
                        params)
                       #'string< :key (lambda (r) (format nil "~a ~a" (getf r :name) (getf r :package))))))
      (when report
        (let ((*print-pretty* nil))
          (format stream "~&  name-grammar roles: ~d defparameter symbols in src/, their bindings read in ~d files of~{ ~a~}~
                          ~:[~;, ~:*~d failed~]; spelled against their role ~d~%"
                  (length rows) (- (length files) (length failed)) (getf grammar :rebinding-scope)
                  (and failed (length failed)) (count-if (lambda (r) (getf r :against)) rows))
          (dolist (marker '(:special :constant))
            (format stream "    ~:[+x+~;*x*~] ~d:~{ ~(~a~) ~d~^,~}~%" (eq marker :special)
                    (count marker rows :key (lambda (r) (getf r :marker)))
                    (loop for c in classes
                          for n = (count-if (lambda (r) (and (eq (getf r :marker) marker) (eq (getf r :class) (first c))))
                                            rows)
                          append (list (first c) n))))
          (dolist (c classes)
            (dolist (marker '(:special :constant))
              (let ((these (remove-if-not (lambda (r) (and (getf r :against) (eq (getf r :marker) marker)
                                                           (eq (getf r :class) (first c))))
                                          rows)))
                (when these
                  (format stream "    against: ~:[+x+~;*x*~] ~(~a~) ~d:~{ ~a~}~%" (eq marker :special) (first c)
                          (length these) (mapcar (lambda (r) (getf r :name)) these))))))
          ;; decision of 2026-11-23: its own headings, never a class
          (let ((tested (remove-if-not (lambda (r) (getf r :test-rebound)) rows))
                (declared (remove-if-not (lambda (r) (and (eq (getf r :class) :tunable)
                                                          (find-if (lambda (h) (and (equal (getf h :name) (getf r :name))
                                                                                    (equal (getf h :file) (getf r :file))))
                                                                   hosts)))
                                         rows)))
            (format stream "    test-rebound (bound in~{ ~a~}; reported apart, never as rebound) ~d:~{ ~a~}~%"
                    (getf grammar :test-rebinding-scope) (length tested) (mapcar (lambda (r) (getf r :name)) tested))
            (format stream "    host tunables (declared, :HOST-TUNABLES) ~d of ~d declared:~{ ~a~}~%"
                    (length declared) (length hosts) (mapcar (lambda (r) (getf r :name)) declared)))))
      (values rows (list :files (- (length files) (length failed)) :test-files (length test-files)
                         :test-files-read test-read :failed failed)))))

(defparameter +min-names+ 1000
  "Fewer names than this read from src/ is a tree the label cannot see
   (10,500 at internal record of 2026-11-21's base): a failure, never a quiet pass.")

(defun check (&key (stream *standard-output*))
  "The gate's label `name-grammar' (decision of 2026-11-20): (values PASS FAIL).
   FAILS only on itself — each problem of the data file (GRAMMAR-PROBLEMS),
   a missing or unreadable base, a tree it cannot see (fewer than
   +MIN-NAMES+ names, or a src/ file that did not read), a declared
   spec-named library src/ does not register (LIBRARY-HOMES), a declared
   host tunable that is no defparameter of its file (decision of 2026-11-23). Passes
   the data file, each declared head, the base, the tree, each library and
   each host tunable. A
   name not regular and not in the base is REPORTED per subsystem, never
   failed; a base name now regular or gone is reported as room to re-emit
   (EMIT-BASE); the defparameters' roles are REPORTED (PARAMETER-ROLES)."
  (let ((pass 0) (fail 0) (t0 (get-internal-real-time))
        (problems (grammar-problems)))
    (dolist (p problems)
      (incf fail)
      (format stream "~&  name-grammar: ~a~%" p))
    (when problems
      (format stream "~&  name-grammar: REFUSING — the data file is not sound; nothing parsed~%")
      (return-from check (values pass fail)))
    (incf pass (1+ (length (getf (read-grammar) :domains-declared))))
    (multiple-value-bind (base provenance problem) (read-base)
      (if problem
          (progn (incf fail)
                 (format stream "~&  name-grammar: ~a — emit it: (name-grammar:emit-base :write t)~%" problem))
          (incf pass))
      (multiple-value-bind (rows stats) (source-names)
        (cond ((or (< (getf stats :names) +min-names+) (getf stats :failed))
               (incf fail)
               (format stream "~&  name-grammar: REFUSING — ~d names from ~d files read, ~d failed~{ ~a~}~%"
                       (getf stats :names) (getf stats :files) (length (getf stats :failed))
                       (mapcar #'car (getf stats :failed))))
              (t (incf pass)))
        ;; decision of 2026-11-15: each declared spec-named library src/ registers
        (dolist (p (getf stats :library-problems))
          (incf fail)
          (format stream "~&  name-grammar: ~a~%" p))
        (incf pass (length (getf stats :libraries)))
        (format stream "~&  name-grammar: ~d names, ~d regular (~,1f%), ~d by a declared head; ~
                        ~d registrations outside the grammar; base ~a (~a)~%"
                (getf stats :names) (getf stats :regular)
                (if (plusp (getf stats :names)) (/ (* 100.0 (getf stats :regular)) (getf stats :names)) 0)
                (getf stats :by-declared)
                (reduce #'+ (getf stats :outside) :key #'cdr)
                (getf provenance :commit "none") (getf provenance :measured "never"))
        (when base
          (let ((booked (remove-if (lambda (r) (or (getf r :regular) (gethash (getf r :name) base))) rows))
                (now (make-hash-table :test 'equal)))
            (dolist (r rows) (unless (getf r :regular) (setf (gethash (getf r :name) now) t)))
            (report-booked "REPORT (not a failure): new names" booked stream)
            (let ((room (loop for k being the hash-keys of base unless (gethash k now) count t)))
              (when (plusp room)
                (format stream "~&  name-grammar: ~d base names now regular or gone — room to re-emit ~
                                (name-grammar:emit-base :write t)~%" room)))))))
    ;; decision of 2026-11-15: the parameter roles, REPORTED
    (let ((rows (parameter-roles :report t :stream stream)))
      ;; decision of 2026-11-23: each declared host tunable a defparameter src/ defines
      (dolist (h (getf (read-grammar) :host-tunables))
        (if (find-if (lambda (r) (and (equal (getf r :name) (getf h :name)) (equal (getf r :file) (getf h :file))))
                     rows)
            (incf pass)
            (progn (incf fail)
                   (format stream "~&  name-grammar: the host tunable ~a is no defparameter of ~a~%"
                           (getf h :name) (getf h :file))))))
    (format stream "~&  name-grammar: ~,1fs~%"
            (/ (- (get-internal-real-time) t0) internal-time-units-per-second))
    (values pass fail)))
