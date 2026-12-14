;;;; index.lisp — every docstring in src/, as a record, with resolution.
;;;;
;;;; THE READER IS THE CODE DOM, NOT A LINE SCANNER. `file-to-dom` hands
;;;; back each top-level form with its name, its lambda list and its
;;;; docstring as one node, which is what the grammar needs and what the
;;;; spec-cohesion line walker never had (it tracks the enclosing defun's
;;;; NAME and nothing else). The cost is the real reader: a file whose
;;;; package-local nicknames are not loaded loses the forms that use
;;;; them, with a warning per form. Measured 2026-09-03 with the engine
;;;; loaded: 274 files, 18 with warnings, 511 warnings, almost all
;;;; `Package NAV does not exist` and the paren cascade that follows.
;;;; Those files are REPORTED as abstentions, never silently partial —
;;;; see ABSTENTIONS and the gate suite.
;;;;
;;;; RESOLUTION HAS TWO TIERS, and the record says which. :LOADED — the
;;;; reading package can see a symbol of that name and it is fbound,
;;;; bound, a macro, a class or a type. :SOURCE — no such symbol is
;;;; visible, but a definer somewhere in src/ has that name; this is what
;;;; keeps a reference to an unloaded system from reading as a typo.
;;;; NIL — neither, and that is the ledger's subject.

(in-package #:cl-xml-vocabularies/docrecord)

(defparameter *definers*
  '("defun" "defmacro" "defmethod" "defgeneric" "defvar" "defparameter"
    "defconstant" "defclass" "define-condition" "deftype" "defstruct"
    "define-record")
  "Top-level form kinds a record is made from. The docstring is found
   POSITIONALLY per kind (FORM-DOCSTRING), not through the DOM's
   `docstring` child, because the DOM builds that child for six kinds
   and defgeneric/defclass/define-condition carry theirs as a
   (:documentation …) option.")

(defun claude-memory-directory (root)
  "Claude's auto-memory for the checkout at ROOT: ~/.claude/projects/SLUG/
   memory/, SLUG being the truename of ROOT's PRIMARY checkout with every
   character that is not alphanumeric replaced by a hyphen — Claude's own
   encoding of a session's working directory. A linked worktree's memory is
   its primary's, found through git's common directory; ROOT itself when git
   cannot say."
  (let* ((root (uiop:ensure-directory-pathname (truename root)))
         (common (ignore-errors
                  (string-trim '(#\Newline #\Space)
                               (uiop:run-program
                                (list "git" "-C" (namestring root) "rev-parse"
                                      "--path-format=absolute" "--git-common-dir")
                                :output :string))))
         (primary (or (and common (plusp (length common))
                           (ignore-errors
                            (truename (uiop:pathname-parent-directory-pathname
                                       (uiop:ensure-directory-pathname common)))))
                      root))
         (slug (substitute-if #\- (lambda (c) (not (alphanumericp c)))
                              (string-right-trim "/" (namestring primary)))))
    (merge-pathnames (format nil ".claude/projects/~A/memory/" slug)
                     (user-homedir-pathname))))

(defparameter *memory-directory*
  (claude-memory-directory (asdf:system-source-directory "cl-xml-vocabularies"))
  "Where `[[name]]` links resolve — Claude's auto-memory for this
   project, which is OUTSIDE the repository and specific to one machine.
   A link is checked against `<dir>/<name>.md` and
   `<dir>/narrative/<name>.md`; when the directory is absent every link
   reports :unknown rather than :missing, because absence of the memory
   is not evidence about the link.")

(defvar *records* nil "The cached index; see INDEX and REFRESH.")
(defvar *abstentions* nil "((rel-file . warning-count) ...) from the last build.")
(defvar *source-defs* nil "Hash of upcased bare definition names seen in src/.")
(defvar *all-definers* nil
  "Hash NAME -> ((rel-file kind package-name) ...) for EVERY definer in
   src/, documented or not — what a map needs to say `undocumented`
   about a definition by name, without introspection.")

(defun project-root ()
  "The project root, as ASDF resolves this system's source directory."  (asdf:system-source-directory :cl-xml-vocabularies))

;;; -------------------------------------------------------------------
;;; Forms
;;; -------------------------------------------------------------------

(defun form-docstring (form)
  "The documentation string of a definer FORM, by that kind's own
   convention, or NIL."
  (let ((head (and (consp form) (symbolp (first form)) (string-downcase (symbol-name (first form))))))
    (flet ((positional (n) (let ((tail (nthcdr n form)))
                             (and (stringp (first tail)) (first tail))))
           (option () (loop for x in form
                            when (and (consp x) (eq (first x) :documentation) (stringp (second x)))
                              return (second x))))
      (cond
        ((member head '("defun" "defmacro" "deftype") :test #'string=)
         ;; a lone string IS the body, not a docstring
         (let ((tail (nthcdr 3 form))) (and (stringp (first tail)) (rest tail) (first tail))))
        ((member head '("defvar" "defparameter" "defconstant") :test #'string=) (positional 3))
        ((string= head "defmethod")
         (let ((tail (cddr form)))
           (loop while (and tail (not (listp (first tail)))) do (pop tail)) ; qualifiers
           (pop tail)                                                       ; lambda list
           (and (stringp (first tail)) (rest tail) (first tail))))
        ((member head '("defstruct" "define-record") :test #'string=)
         (and (stringp (third form)) (third form)))
        (t (option))))))

(defun form-lambda-list (form)
  "Parameter NAMES (strings) of a defun/defmacro/deftype/defmethod FORM."
  (let* ((head (and (consp form) (symbolp (first form)) (string-downcase (symbol-name (first form)))))
         (ll (cond ((member head '("defun" "defmacro" "deftype") :test #'string=) (third form))
                   ((string= head "defmethod")
                    (let ((tail (cddr form)))
                      (loop while (and tail (not (listp (first tail)))) do (pop tail))
                      (first tail)))
                   (t nil))))
    (let ((names nil))
      (labels ((walk (x)
                 (cond ((and (symbolp x) x (not (keywordp x)) (char/= (char (symbol-name x) 0) #\&))
                        (push (symbol-name x) names))
                       ((consp x)
                        ;; (var default) / ((:key var) default) / destructuring
                        (if (and (consp (first x)) (keywordp (first (first x))))
                            (walk (second (first x)))
                            (walk (first x)))
                        (when (and (consp x) (consp (first x)) (not (keywordp (first (first x)))))
                          (mapc #'walk (rest (first x))))))))
        (when (listp ll) (mapc #'walk ll)))
      (nreverse names))))

(defun form-name (form)
  "The definer FORM's name as a string: a symbol's name, `(SETF X)`, or a defstruct's name from its options list."  (let ((n (second form)))
    (cond ((symbolp n) (symbol-name n))
          ((and (consp n) (eq (first n) 'setf) (symbolp (second n))) (format nil "(SETF ~A)" (symbol-name (second n))))
          ((consp n) (and (symbolp (first n)) (symbol-name (first n)))) ; defstruct (name opts)
          (t (princ-to-string n)))))

;;; -------------------------------------------------------------------
;;; Lines — the DOM keeps no positions, so the text is searched
;;; -------------------------------------------------------------------

(defun line-of (position text)
  "The 1-based line number of character POSITION in TEXT."  (1+ (count #\Newline text :end position)))

(defun locate-form (kind name docstring text)
  "Best-effort line in TEXT of the definer KIND NAME with DOCSTRING: the header `(kind name` as the
   source most likely spells it, else the docstring's own first line."
  (let* ((lower (string-downcase text))
         (header (format nil "(~A ~A" kind (string-downcase name)))
         (at (search header lower)))
    (or (and at (line-of at text))
        (let* ((first-line (subseq docstring 0 (or (position #\Newline docstring) (length docstring))))
               (cut (or (position-if (lambda (c) (member c '(#\" #\\))) first-line) (length first-line)))
               (probe (string-trim " " (subseq first-line 0 (min cut 40))))
               (at2 (and (>= (length probe) 8) (search probe text))))
          (and at2 (line-of at2 text))))))

;;; -------------------------------------------------------------------
;;; Resolution
;;; -------------------------------------------------------------------

(defun package-for (prefix reading-package)
  "PREFIX as READING-PACKAGE would read it: a package-local nickname
   first, then a global name."
  (or (and reading-package
           (cdr (assoc prefix (sb-ext:package-local-nicknames reading-package) :test #'string-equal)))
      (find-package (string-upcase prefix))))

(defun symbol-defined-p (sym)
  "Is SYM fbound, bound, a macro, a class, a special operator or a deftype'd type? The one test every resolution tier shares."  (or (fboundp sym) (boundp sym) (macro-function sym) (find-class sym nil)
      (special-operator-p sym)
      (eq (host:info :type :kind sym) :defined)))

(defun namespace-package-p (pkg)
  "Is PKG an XML-namespace package — a symbol home, never read into? Then
   `xs:decimal` read through the `xs` nickname names a VOCABULARY term,
   not a definition, even though the reader can intern it. The engine's
   own judgment, EQNAME:NAMESPACE-HOME-P (registered through CL-XML-XMLNS),
   asked here rather than restated: internal record of 2026-11-05's i54 repair added its
   registered arm beside a dotted-name arm (`com.afluentlife.fn`), and
   internal record of 2026-11-06 measured that arm answering only for code packages beyond
   the registered homes — `fdom:parent-node` (FXML.DOM) was read as
   vocabulary. A namespace first met in a document is registered when it
   is met, and since internal record of 2026-11-06 its package is never one named by a bare
   word such as the XSLT corpus's xmlns:…=\"XSL\" (namespace-alias-0902.xsl;
   i54: 21 ghosts once a suite before this one parsed it)."
  (cl-xml-vocabularies/eqname:namespace-home-p pkg))

(defun resolve-definition (prefix name reading-package)
  "(values TIER PACKAGE-NAME) for NAME, qualified by PREFIX or read in READING-PACKAGE — :loaded, :source, :package (NAME itself
   names a package) or NIL."
  (let* ((pkg (if prefix (package-for prefix reading-package) reading-package))
         (sym (and pkg (find-symbol (string-upcase name) pkg))))
    (cond ((and sym (symbol-defined-p sym)) (values :loaded (package-name (symbol-package sym))))
          ((and *source-defs* (gethash (string-upcase name) *source-defs*)) (values :source nil))
          ((and (null prefix) (find-package (string-upcase name))) (values :package nil))
          (t (values nil nil)))))

(defun link-status (name)
  "Whether the memory or narrative file NAME links to exists: :present, :missing, or :unknown when *MEMORY-DIRECTORY* itself is absent."  (cond ((not (probe-file *memory-directory*)) :unknown)
        ((or (probe-file (merge-pathnames (format nil "~A.md" name) *memory-directory*))
             (probe-file (merge-pathnames (format nil "narrative/~A.md" name) *memory-directory*)))
         :present)
        (t :missing)))

(defun fragment-status (link)
  "Whether the fragment LINK names resolves in its tracked document (the
   held revision's, when LINK carries one) —
   :present, :missing, or :unknown when spec-queries (the engine-backed
   resolver, tools/spec-queries.lisp) is not loaded. The rung above a
   section number: a fragment either resolves or does not."
  (let ((pointer (let ((p (find-package "SPEC-QUERIES"))) (and p (find-symbol "POINTER" p)))))
    (cond ((null pointer) :unknown)
          ((ignore-errors (funcall pointer
                                   (if (getf link :revision)
                                       (format nil "~(~A~)@~A" (getf link :key) (getf link :revision))
                                       (getf link :key))
                                   (getf link :fragment)))
           :present)
          (t :missing))))

;;; -------------------------------------------------------------------
;;; Building the index
;;; -------------------------------------------------------------------

(defun reading-package-of (form current)
  "CURRENT, or the package an (in-package …) FORM names."
  (if (and (consp form) (eq (first form) 'in-package))
      (or (find-package (second form)) (second form))
      current))

(defun make-record (kind name form docstring rel-file text reading-package)
  "One record for the definer KIND NAME with source FORM and DOCSTRING, in REL-FILE whose full TEXT locates the line, read in READING-PACKAGE.

   Resolution happens here and nowhere else: every backticked definition candidate from PARSE-DOCSTRING is resolved against the reading package and the source definition set, `prefix:name` is decided as symbol or vocabulary by whether PREFIX is a package the reader knows (and not a namespace package), and uppercase tokens that name a definition are kept as legacy typography."  (let* ((lambda-list (form-lambda-list form))
         (parsed (parse-docstring docstring :lambda-list lambda-list))
         (pkg (and (packagep reading-package) reading-package)))
    ;; resolve definition references, deciding vocabulary on the way
    (let ((definitions nil) (vocabulary nil))
      (dolist (d (getf parsed :definitions))
        (let ((prefix (getf d :prefix)))
          ;; `prefix:name` is a symbol iff PREFIX is a package the reading
          ;; package knows — by local nickname or globally. Otherwise it is
          ;; an XML QName, whatever the prefix spells.
          (if (and (getf d :qualified)
                   (let ((p (package-for prefix pkg)))
                     (or (null p) (namespace-package-p p))))
              (push (list :token (getf d :token) :prefix prefix :name (getf d :name)) vocabulary)
              (multiple-value-bind (tier home) (resolve-definition prefix (getf d :name) pkg)
                (push (list :token (getf d :token) :prefix prefix :name (getf d :name)
                            :resolved tier :home home)
                      definitions)))))
      ;; uppercase tokens that name a definition: legacy typography
      (let ((legacy nil))
        (dolist (tok (getf parsed :uppercase))
          (when (resolve-definition nil tok pkg) (push tok legacy)))
        (list :name name :kind (intern (string-upcase kind) :keyword)
              :file rel-file
              :line (locate-form kind name docstring text)
              :package (cond ((packagep reading-package) (package-name reading-package))
                             (reading-package (string reading-package))
                             (t nil))
              :lambda-list lambda-list
              :text docstring
              :definitions (nreverse definitions)
              :vocabulary (nreverse vocabulary)
              :code (getf parsed :code)
              :parameters (getf parsed :parameters)
              :uppercase-definitions (nreverse legacy)
              :citations (mapcar (lambda (c)
                                   (destructuring-bind (section kind value) c
                                     (case kind
                                       (:spec (list :section section :spec value))
                                       (:document (list :section section :document value))
                                       (t (list :section section
                                                :spec (cl-xml-vocabularies/spec-cohesion::file-path-spec rel-file)
                                                :by-directory t)))))
                                 (getf parsed :citations))
              :documents (mapcar (lambda (d) (list :path d :present (cl-xml-vocabularies/spec-cohesion::document-present-p d)))
                                 (getf parsed :documents))
              :spec-links (mapcar (lambda (l) (append l (list :resolved (fragment-status l))))
                                  (getf parsed :spec-links))
              :links (mapcar (lambda (l) (list :name l :status (link-status l))) (getf parsed :links))
              :dates (getf parsed :dates)
              :measured (getf parsed :measured)
              :history (getf parsed :history)
              :shas (getf parsed :shas))))))

(defun source-files (root-rel)
  "((absolute . project-relative) ...) for every .lisp under ROOT-REL,
   sorted, nothing skipped: a file the reader cannot fully read is an
   ABSTENTION to report, not a directory to leave out."
  (let* ((root (project-root))
         (files (directory (merge-pathnames (concatenate 'string root-rel "**/*.lisp") root))))
    (sort (mapcar (lambda (f) (cons f (enough-namestring f root))) files)
          #'string< :key #'cdr)))

(defun definer-forms (dom)
  "((kind name form) ...) for every top-level definer in DOM, plus the
   in-package forms, in file order."
  (let ((out nil))
    (dolist (node (cl-xml-vocabularies/code-dom:node-children dom) (nreverse out))
      (let* ((tag (cl-xml-vocabularies/code-dom:node-tag node))
             (form (cl-xml-vocabularies/code-dom:node-source-form node)))
        (cond ((member tag *definers* :test #'string=)
               (push (list tag (form-name form) form) out))
              ;; (DEFINE-RECORD was recognised here by its head while the
              ;; code DOM tagged it a `call'; the builder learnt it
              ;; 2026-10-06, so the first arm takes it.)
              ((and (consp form) (eq (first form) 'in-package))
               (push (list "in-package" nil form) out)))))))

(defun build-index (&key (root-rel "src/"))
  "Walk ROOT-REL, one record per documented definer. Sets *ABSTENTIONS*
   and *SOURCE-DEFS* as side effects and returns the records."
  (let ((records nil) (abstentions nil)
        (defs (make-hash-table :test 'equal))
        (doms nil))
    ;; pass 1: read every file, collect definition names for the :source tier.
    ;; EVERY file under ROOT-REL — not spec-cohesion's walker, which skips
    ;; its own directory and would have left `edge-spec-key` unresolvable
    ;; from any other package (measured: 0 records for extract.lisp).
    (let ((all (make-hash-table :test 'equal)))
      (dolist (pair (source-files root-rel))
        (destructuring-bind (abs . rel) pair
          (let ((warnings 0))
            (let ((dom (handler-bind ((warning (lambda (w) (incf warnings) (muffle-warning w))))
                         (cl-xml-vocabularies/code-dom:file-to-dom abs))))
              (when (plusp warnings) (push (cons rel warnings) abstentions))
              (let ((forms (definer-forms dom)) (pkg nil))
                (dolist (f forms)
                  (if (string= (first f) "in-package")
                      (setf pkg (reading-package-of (third f) pkg))
                      (when (second f)
                        (let* ((n (second f)) (colon (position #\: n :from-end t))
                               (bare (string-upcase (if colon (subseq n (1+ colon)) n))))
                          (setf (gethash bare defs) t)
                          (push (list rel (first f) (cond ((packagep pkg) (package-name pkg)) (pkg (string pkg)) (t nil)))
                                (gethash bare all))))))
                (push (list abs rel forms) doms))))))
      (setf *all-definers* all))
    (setf *source-defs* defs)
    ;; pass 2: records
    (dolist (entry (nreverse doms))
      (destructuring-bind (abs rel forms) entry
        (let ((text (with-open-file (s abs :external-format :utf-8)
                      (let ((str (make-string (file-length s))))
                        (subseq str 0 (read-sequence str s)))))
              (pkg nil))
          (dolist (f forms)
            (destructuring-bind (kind name form) f
              (if (string= kind "in-package")
                  (setf pkg (reading-package-of form pkg))
                  (let ((doc (form-docstring form)))
                    (when doc
                      (push (make-record kind name form doc rel text pkg) records)))))))))
    (setf *abstentions* (sort abstentions #'> :key #'cdr))
    (nreverse records)))

(defun index (&key refresh)
  "The cached records, built on first use or when REFRESH is true."
  (when (or refresh (null *records*))
    (setf *records* (build-index)))
  *records*)

(defun refresh ()
  "Rebuild the cached index from the tree; the same as (INDEX :REFRESH T)."
  (index :refresh t))

;;; -------------------------------------------------------------------
;;; Accessors and queries
;;; -------------------------------------------------------------------

(defun record-name (r)
  "The :name slot of record R — see MAKE-RECORD for what fills it."
  (getf r :name))
(defun record-kind (r)
  "The :kind slot of record R — see MAKE-RECORD for what fills it."
  (getf r :kind))
(defun record-file (r)
  "The :file slot of record R — see MAKE-RECORD for what fills it."
  (getf r :file))
(defun record-line (r)
  "The :line slot of record R — see MAKE-RECORD for what fills it."
  (getf r :line))
(defun record-package (r)
  "The :package slot of record R — see MAKE-RECORD for what fills it."
  (getf r :package))
(defun record-lambda-list (r)
  "The :lambda-list slot of record R — see MAKE-RECORD for what fills it."
  (getf r :lambda-list))
(defun record-text (r)
  "The :text slot of record R — see MAKE-RECORD for what fills it."
  (getf r :text))
(defun record-definitions (r)
  "The :definitions slot of record R — see MAKE-RECORD for what fills it."
  (getf r :definitions))
(defun record-vocabulary (r)
  "The :vocabulary slot of record R — see MAKE-RECORD for what fills it."
  (getf r :vocabulary))
(defun record-code (r)
  "The :code slot of record R — see MAKE-RECORD for what fills it."
  (getf r :code))
(defun record-parameters (r)
  "The :parameters slot of record R — see MAKE-RECORD for what fills it."
  (getf r :parameters))
(defun record-uppercase-definitions (r)
  "The :uppercase-definitions slot of record R — see MAKE-RECORD for what fills it."
  (getf r :uppercase-definitions))
(defun record-citations (r)
  "The :citations slot of record R — see MAKE-RECORD for what fills it."
  (getf r :citations))

(defun record-spec-links (r)
  "The :spec-links slot of record R — the XLink-shaped citations
   (:href :key :fragment :role :title :resolved), see MAKE-RECORD."
  (getf r :spec-links))

(defun record-documents (r)
  "The :documents slot of record R — see MAKE-RECORD for what fills it."
  (getf r :documents))
(defun record-links (r)
  "The :links slot of record R — see MAKE-RECORD for what fills it."
  (getf r :links))
(defun record-dates (r)
  "The :dates slot of record R — see MAKE-RECORD for what fills it."
  (getf r :dates))
(defun record-measured (r)
  "The :measured slot of record R — see MAKE-RECORD for what fills it."
  (getf r :measured))
(defun record-history (r)
  "The :history slot of record R — see MAKE-RECORD for what fills it."
  (getf r :history))
(defun record-shas (r)
  "The :shas slot of record R — see MAKE-RECORD for what fills it."
  (getf r :shas))

(defun records-for-file (rel-file &optional (records (index)))
  "The records of REL-FILE (project-relative), from RECORDS."  (remove rel-file records :key #'record-file :test-not #'string=))

(defun record-for (symbol &key kind (records (index)))
  "The record(s) documenting SYMBOL — matched by name and by the symbol's
   home package — optionally narrowed to KIND (:defun, :defvar, …), from RECORDS."
  (let ((name (symbol-name symbol))
        (pkg (and (symbol-package symbol) (package-name (symbol-package symbol)))))
    (remove-if-not (lambda (r)
                     (and (string= (record-name r) name)
                          (or (null pkg) (null (record-package r)) (string= pkg (record-package r)))
                          (or (null kind) (eq kind (record-kind r)))))
                   records)))

(defun unresolved-definitions (&optional (records (index)))
  "((file token count) ...) — backticked definition references that
   resolve in neither tier, over RECORDS, sorted by file then token."
  (let ((tally (make-hash-table :test 'equal)))
    (dolist (r records)
      (dolist (d (record-definitions r))
        (unless (getf d :resolved)
          (incf (gethash (cons (record-file r) (getf d :token)) tally 0)))))
    (let (rows)
      (maphash (lambda (k v) (push (list (car k) (cdr k) v) rows)) tally)
      (sort rows (lambda (a b) (or (string< (first a) (first b))
                                   (and (string= (first a) (first b)) (string< (second a) (second b)))))))))

(defun uppercase-definitions (&optional (records (index)))
  "How many uppercase tokens name a definition — the legacy typography —
   and over how many of RECORDS. Advisory; migrated by hand, never failed."
  (let ((uses 0) (recs 0))
    (dolist (r records (values uses recs))
      (let ((n (length (record-uppercase-definitions r))))
        (when (plusp n) (incf recs) (incf uses n))))))

(defun abstentions ()
  "((rel-file . warning-count) ...) — the files the code DOM could not fully read on the last build, building the index first if it has not been."
  (or *abstentions* (progn (index) *abstentions*)))

(defun report (&optional (stream *standard-output*) (records (index)))
  "Headline counts over RECORDS to STREAM, then the unresolved definition references in LEDGER
   form — the lines tools/docrecord-check.lisp carries."
  (let ((defs 0) (resolved 0) (vocab 0) (code 0) (cites 0) (docs 0) (links 0) (measured 0))
    (dolist (r records)
      (dolist (d (record-definitions r)) (incf defs) (when (getf d :resolved) (incf resolved)))
      (incf vocab (length (record-vocabulary r)))
      (incf code (length (record-code r)))
      (incf cites (length (record-citations r)))
      (incf docs (length (record-documents r)))
      (incf links (length (record-links r)))
      (incf measured (length (record-measured r))))
    (format stream "~&;; ~D records over ~D files; ~D files abstain (read warnings)~%"
            (length records) (length (remove-duplicates (mapcar #'record-file records) :test #'string=))
            (length (abstentions)))
    (format stream ";; definition refs ~D, resolved ~D (~,1F%); vocabulary ~D; code ~D~%"
            defs resolved (if (plusp defs) (* 100.0 (/ resolved defs)) 0) vocab code)
    (multiple-value-bind (uses recs) (uppercase-definitions records)
      (format stream ";; citations ~D; documents ~D; links ~D; measured ~D; uppercase-definition legacy ~D uses in ~D records~%"
              cites docs links measured uses recs))
    (let ((rows (unresolved-definitions records)))
      (format stream ";; unresolved definition refs: ~D pairs~%" (length rows))
      (dolist (row rows) (format stream "~&   (~S ~S ~D)~%" (first row) (second row) (third row)))
      (length rows))))
