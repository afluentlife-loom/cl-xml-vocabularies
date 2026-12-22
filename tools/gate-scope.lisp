;;;; tools/gate-scope.lisp — the SCOPED worker gate's selection (internal record of 2026-12-18, David #60).
;;;;
;;;; From a branch's diff against its base, the gate labels it can reach, each with why. The
;;;; rule is data/gate-scope.sexp; this file is its evaluator and names no suite, path or form
;;;; kind of its own. The chain:
;;;;   a changed file -> the labels whose run-all statement NAMES it (SUITE-TABLE: read from
;;;;   tools/verify-everything.lisp by code-query, never written by hand);
;;;;   -> its changed top-level forms (base and head read by the code DOM, compared by kind,
;;;;   name and text) -> the names they define -> for a function, cg:impact over the code graph;
;;;;   for every name, the forms that MENTION it (a special's readers, a macro's users, #'fn in a
;;;;   table), whose own names go round again -> the labels whose ROOTS that set holds (the
;;;;   entry functions their statement finds by FIND-SYMBOL, and the definitions and names in
;;;;   the files they load);
;;;;   a STRUCTURAL form (a kind the rule does not follow by name) -> every label whose systems'
;;;;   closure holds the file; when every label's does, the full gate;
;;;;   a file that is no Lisp -> the Lisp forms that name it -> as a mentioned name.
;;;; Plus :ALWAYS and the land shard.
;;;;
;;;; Needs, in the image: the code DOM (cl-xml-vocabularies/code-tools), the systems the gate
;;;; loads (so ASDF knows them and the code graph sees them), and CODE-GRAPH built.
;;;;
;;;; USAGE
;;;;   tools/play-worktree.sh gate NAME --scoped [--base REV] [--also L1,L2]   ; the instrument
;;;;   (load "tools/gate-scope.lisp")
;;;;   (defparameter *ctx* (gate-scope:prepare ROOT))   ; ~1 min: suite table, closures, mentions
;;;;   (gate-scope:select *ctx* BASE HEAD)        ; HEAD :worktree for the files on disk
;;;;   (gate-scope:report (gate-scope:select *ctx* BASE HEAD) :ctx *ctx*)
;;;;   (gate-scope:selection-labels SEL)          ; the labels, for run-all's targeted shard

(defpackage #:gate-scope
  (:use #:cl)
  (:export #:rule #:all-labels #:suite-table #:select #:select-changes #:report #:git-changes
           #:selection #:selection-full-p #:selection-labels #:selection-why #:selection-changes
           #:selection-full-why #:prepare #:*root*))

(in-package #:gate-scope)

(defvar *root* nil
  "The tree whose rule, suite table and files are read: a directory pathname.")

(defvar *rule-file* nil
  "When set, the rule's file, whatever tree is judged: how a tree from before the rule is
   judged by it (tools/play-worktree.sh gate NAME --scoped passes its own tree's).")

(defun rule (&optional (root *root*))
  "The rule — *RULE-FILE*, else data/gate-scope.sexp under ROOT — read with *READ-EVAL* off:
   a plist."
  (with-open-file (s (or *rule-file* (merge-pathnames "data/gate-scope.sexp" root)))
    (let ((*read-eval* nil)) (read s))))

(defun all-labels (&optional (root *root*))
  "Every label data/gate-shards.sexp partitions (its :BLOCKS, each block's first element its
   name), the land-time block's among them: the labels a full gate can report."
  (with-open-file (s (merge-pathnames "data/gate-shards.sexp" root))
    (let ((*read-eval* nil))
      (loop for block in (getf (read s) :blocks) append (rest block)))))

(defun land-time-labels (&optional (root *root*))
  "The labels of data/gate-shards.sexp's :LAND-TIME blocks: the land shard runs them, so a
   scoped gate (which always runs the land shard) leaves them out of its own label list."
  (with-open-file (s (merge-pathnames "data/gate-shards.sexp" root))
    (let* ((*read-eval* nil) (data (read s)))
      (loop for block in (getf data :blocks)
            when (member (first block) (getf data :land-time) :test #'string=)
              append (rest block)))))

(defun git (root &rest args)
  "git -C ROOT ARGS: its standard output as a string, or NIL when it fails."
  (multiple-value-bind (out err code)
      (uiop:run-program (list* "git" "-C" (namestring root) args)
                        :output :string :error-output :string :ignore-error-status t)
    (declare (ignore err))
    (and (eql code 0) out)))

(defun git-changes (root base head)
  "The files that differ between BASE and HEAD (HEAD :WORKTREE: the tree on disk, staged or
   not) as (STATUS PATH) lists, STATUS a character (A, M, D, T); a rename is its deletion and
   its addition (--no-renames), so each side's file is judged."
  (let ((out (if (eq head :worktree)
                 (git root "diff" "--no-renames" "--name-status" base)
                 (git root "diff" "--no-renames" "--name-status" base head))))
    (loop for line in (uiop:split-string (or out "") :separator '(#\Newline))
          for tab = (position #\Tab line)
          when tab
            collect (list (char line 0) (subseq line (1+ tab))))))

(defun file-text (root rev path)
  "PATH's text at REV (:WORKTREE: on disk), or NIL when it is not there."
  (if (eq rev :worktree)
      (let ((p (merge-pathnames path root)))
        (and (probe-file p) (ignore-errors (uiop:read-file-string p))))
      (git root "show" (format nil "~a:~a" rev path))))

(defun %cd (name &rest args)
  "Call the code DOM's NAME (cl-xml-vocabularies/code-dom), found at run time: this file
   reads before the code DOM loads."
  (apply (find-symbol name "CL-XML-VOCABULARIES/CODE-DOM") args))

(defun %q (node xpath)
  "code-query XPATH over NODE."
  (%cd "CODE-QUERY" node xpath))

(defun text-dom (text)
  "The code DOM of TEXT, a Lisp file's text, or NIL when the code DOM cannot read it."
  (uiop:with-temporary-file (:pathname p :stream s :direction :output :type "lisp")
    (write-string text s)
    (finish-output s)
    (close s)
    (ignore-errors (%cd "FILE-TO-DOM" (namestring p)))))

(defun top-forms (text)
  "TEXT's top-level forms as plists (:KIND :NAME :ARG :TEXT :KEY): KIND the code DOM's element
   name, or a call's head (IN-PACKAGE, DEFSYSTEM, DEFINE-PRODUCTION ...); NAME what it
   defines (the DOM's @name; for a call, its second element); ARG its second element's text
   (a method's specializers, a structure's options); TEXT its source; KEY what identifies it
   between two versions of the file (kind, name, a method's specializers, and an occurrence
   count). :UNREADABLE when the code DOM cannot read TEXT."
  (let ((dom (and text (text-dom text))))
    (if (null dom)
        :unreadable
        (let ((seen (make-hash-table :test #'equal))
              (start (find-symbol "SPAN-START" "CL-XML-VOCABULARIES/CODE-DOM"))
              (end (find-symbol "SPAN-END" "CL-XML-VOCABULARIES/CODE-DOM")))
          (loop for n in (%q dom "/file/*")
                for element = (%q n "name()")
                for call-p = (string= element "call")
                for kind = (if call-p (%q n "string(@name)") element)
                for arg = (%q n "string(*[2])")
                for name = (if call-p arg (%q n "string(@name)"))
                for base-key = (format nil "~a ~a~@[ ~a~]" kind name
                                       (and (string-equal kind "defmethod") arg))
                for k = (incf (gethash base-key seen 0))
                collect (list :kind kind :name name :arg arg
                              :text (subseq text (min (length text) (slot-value n start))
                                            (min (length text) (slot-value n end)))
                              :key (format nil "~a #~d" base-key k)))))))

(defun changed-forms (old-text new-text)
  "The top-level forms that differ between OLD-TEXT and NEW-TEXT (either NIL for a file added
   or deleted): every form of either side whose KEY the other side lacks or holds with other
   text, the new side's when both have it. :UNREADABLE when either side does not read."
  (let ((old (if old-text (top-forms old-text) '()))
        (new (if new-text (top-forms new-text) '())))
    (if (or (eq old :unreadable) (eq new :unreadable))
        :unreadable
        (let ((by-key (make-hash-table :test #'equal))
              (out '()))
          (dolist (f old) (setf (gethash (getf f :key) by-key) f))
          (dolist (f new)
            (let ((o (gethash (getf f :key) by-key)))
              (remhash (getf f :key) by-key)
              (unless (and o (string= (getf o :text) (getf f :text)))
                (push (if o (list* :old-text (getf o :text) f) f) out))))
          (maphash (lambda (k f) (declare (ignore k)) (push f out)) by-key)
          (nreverse out)))))

(defclass suite-entry ()
  ((label :initarg :label :reader entry-label)
   (systems :initform '() :accessor entry-systems
            :documentation "ASDF system names the label's region loads or names")
   (files :initform '() :accessor entry-files
          :documentation "paths from the root the region names: what it loads, runs or reads")
   (entries :initform '() :accessor entry-entries
            :documentation "\"PKG::NAME\" for each FIND-SYMBOL / SYMBOL-CALL the region makes")
   (statements :initform '() :accessor entry-statements
               :documentation "the run-all statement indexes the label was read from"))
  (:documentation "One label of verify-everything's suite table, as SUITE-TABLE reads it from
   run-all's body: what its statement loads, names and calls."))

(defun %unquote (s)
  "S without its surrounding double quotes, if it has them."
  (if (and (> (length s) 1) (char= (char s 0) #\") (char= (char s (1- (length s))) #\"))
      (subseq s 1 (1- (length s)))
      s))

(defun %ext (path)
  "PATH's extension (after the last dot of its last component), lower-cased, or NIL: read
   from the string, never parsed as a pathname (a scanned literal may not parse)."
  (let* ((name (subseq path (1+ (or (position #\/ path :from-end t) -1))))
         (dot (position #\. name :from-end t)))
    (and dot (plusp dot) (string-downcase (subseq name (1+ dot))))))

(defun %node-text (node text)
  "NODE's source, from TEXT (its file's text) by the node's span."
  (let ((start (slot-value node (find-symbol "SPAN-START" "CL-XML-VOCABULARIES/CODE-DOM")))
        (end (slot-value node (find-symbol "SPAN-END" "CL-XML-VOCABULARIES/CODE-DOM"))))
    (if (and start end) (subseq text (min start (length text)) (min end (length text))) "")))

(defparameter +path-scanner+
  "\"((?:tools|test|scxml|xforms|data|docs|specs|src|web-editor|swift-port|formal|xslt|pilot|interface-builder|object-xml)/[^\"~\\s\\\\]*)\""
  "A string literal that is a path from the root: what a region loads, runs or reads. A
   string holding a FORMAT directive (~) is a message, not a path.")

(defun region-facts (text)
  "From TEXT (a region's source): (values FILES SYSTEMS ENTRIES) — the path literals, the
   cl-xml-vocabularies systems ASDF knows that it names, and \"PKG::NAME\" for each
   (FIND-SYMBOL \"NAME\" \"PKG\") or (UIOP:SYMBOL-CALL PKG NAME) with both constant."
  (let ((files '()) (systems '()) (entries '()))
    (cl-ppcre:do-register-groups (p) (+path-scanner+ text)
      (pushnew p files :test #'string=))
    (cl-ppcre:do-register-groups (s) ("[:\"#](cl-xml-vocabularies[-a-z0-9]*(?:/[-a-z0-9]+)*)" text)
      (when (asdf:registered-system s) (pushnew s systems :test #'string=)))
    (cl-ppcre:do-register-groups (name pkg)
        ("(?i)\\(find-symbol\\s+\"([^\"]+)\"\\s+[\":#]*([-A-Za-z0-9/.]+)" text)
      (pushnew (format nil "~:@(~a::~a~)" pkg name) entries :test #'string=))
    (cl-ppcre:do-register-groups (pkg name)
        ("(?i)symbol-call\\s+[\":#]*([-A-Za-z0-9/.]+)\"?\\s+[\":#]*([-A-Za-z0-9*%+]+)" text)
      (pushnew (format nil "~:@(~a::~a~)" pkg name) entries :test #'string=))
    (values files systems entries)))

(defparameter +infrastructure-callers+ 5
  "A defun of verify-everything.lisp called from this many run-all statements or more is the
   gate's infrastructure (RUN-SUITE-FN, LOAD-SUITE, the case observer ...), not a label's own
   helper: its strings are no label's.")

(defun suite-table (&optional (root *root*))
  "verify-everything's suite table, READ from run-all's body: a hash table LABEL -> SUITE-ENTRY
   for every label of data/gate-shards.sexp a statement of run-all (or a helper defun of the
   same file it calls) holds as a string. A label's REGION is, from its string outwards, each
   enclosing form that holds no other label, and the label-free children of each that does
   (a WHEN's (LOAD-SUITE ...) test, a LET's path binding); a helper defun called from the
   region (not infrastructure, +INFRASTRUCTURE-CALLERS+) is part of it. Second value: the
   labels no statement holds."
  (let* ((path (merge-pathnames "tools/verify-everything.lisp" root))
         (text (uiop:read-file-string path))
         (dom (%cd "FILE-TO-DOM" (namestring path)))
         (known (let ((h (make-hash-table :test #'equal)))
                  (dolist (l (all-labels root) h) (setf (gethash l h) t))))
         (defuns (let ((h (make-hash-table :test #'equal)))
                   (dolist (d (%q dom "/file/defun") h)
                     (setf (gethash (%q d "string(@name)") h) d))))
         (statements (%q dom "/file/defun[@name='RUN-ALL']/body/let/body/*"))
         (callers (make-hash-table :test #'equal))
         (table (make-hash-table :test #'equal)))
    (labels ((labels-in (node)
               (remove-if-not (lambda (s) (gethash s known))
                              (mapcar #'%unquote (%q node "descendant-or-self::string/string()"))))
             (helpers (node)
               (remove-if-not (lambda (n) (and (gethash n defuns)
                                               (< (gethash n callers 0) +infrastructure-callers+)))
                              (remove-duplicates (%q node "descendant-or-self::call/string(@name)")
                                                 :test #'string=)))
             (region (string-node label top)
               (let ((out '()))
                 (dolist (a (reverse (%q string-node "ancestor::*")) out)
                   (if (every (lambda (s) (string= s label)) (labels-in a))
                       (push a out)
                       (dolist (c (%q a "*"))
                         (unless (labels-in c) (push c out))))
                   (when (eq a top) (return out)))))
             (with-helpers (nodes)
               (let ((seen '()) (todo (copy-list nodes)) (out '()))
                 (loop while todo
                       do (let ((n (pop todo)))
                            (push n out)
                            (dolist (h (helpers n))
                              (unless (member h seen :test #'string=)
                                (push h seen)
                                (push (gethash h defuns) todo)))))
                 out))
             (note (label nodes index)
               (let ((e (or (gethash label table)
                            (setf (gethash label table) (make-instance 'suite-entry :label label)))))
                 (multiple-value-bind (files systems entries)
                     (region-facts (format nil "~{~a~%~}"
                                           (mapcar (lambda (n) (%node-text n text)) nodes)))
                   (setf (entry-files e) (union (entry-files e) files :test #'string=)
                         (entry-systems e) (union (entry-systems e) systems :test #'string=)
                         (entry-entries e) (union (entry-entries e) entries :test #'string=))
                   (pushnew index (entry-statements e))))))
      ;; infrastructure: how many statements call each defun of the file
      (dolist (s statements)
        (dolist (n (remove-duplicates (%q s "descendant-or-self::call/string(@name)") :test #'string=))
          (when (gethash n defuns) (incf (gethash n callers 0)))))
      (loop for s in statements
            for index from 0
            do (dolist (str (%q s "descendant-or-self::string"))
                 (let ((label (%unquote (%q str "string()"))))
                   (when (gethash label known)
                     (note label (with-helpers (region str label s)) index))))
               ;; labels held by a helper the statement calls, not by the statement itself
               (dolist (h (helpers s))
                 (let ((d (gethash h defuns)))
                   (dolist (str (%q d "descendant::string"))
                     (let ((label (%unquote (%q str "string()"))))
                       (when (gethash label known)
                         (note label (append (with-helpers (region str label d))
                                             (and (null (remove label (labels-in s) :test #'string=))
                                                  (list s)))
                               index)))))))
      (values table
              (loop for l being the hash-keys of known unless (gethash l table) collect l)))))

(defun %project-system (designator root)
  "The ASDF system DESIGNATOR names (a dependency spec: a name, (:VERSION NAME ...),
   (:FEATURE F SPEC), (:REQUIRE NAME)) when it is defined under ROOT, else NIL."
  (let* ((name (cond ((and (consp designator) (eq (first designator) :version)) (second designator))
                     ((and (consp designator) (eq (first designator) :feature)) (third designator))
                     ((and (consp designator) (eq (first designator) :require)) (second designator))
                     ((consp designator) nil)
                     (t designator)))
         (system (and name (not (consp name)) (ignore-errors (asdf:find-system name nil))))
         (dir (and system (asdf:system-source-directory system))))
    (and dir (uiop:subpathp dir root) system)))

(defvar *closures* (make-hash-table :test #'equal)
  "SYSTEM-CLOSURE's answers, by (NAME . ROOT): ASDF's graph does not change under a run.")

(defun system-closure (name root)
  "The project systems NAME depends on, transitively, NAME among them: a list of names."
  (let ((key (cons (string-downcase (string name)) (namestring root))))
    (or (gethash key *closures*)
        (setf (gethash key *closures*)
              (let ((seen '()) (todo (list name)))
                (loop while todo
                      do (let ((s (%project-system (pop todo) root)))
                           (when (and s (not (member (asdf:component-name s) seen :test #'string=)))
                             (push (asdf:component-name s) seen)
                             (dolist (d (asdf:system-depends-on s)) (push d todo)))))
                seen)))))

(defun system-files (name root)
  "The source files of system NAME (its components, through modules) as paths from ROOT."
  (let ((out '()))
    (labels ((walk (c)
               (if (typep c 'asdf:parent-component)
                   (mapc #'walk (asdf:component-children c))
                   (let ((p (asdf:component-pathname c)))
                     (when (and p (uiop:subpathp p root))
                       (push (enough-namestring p root) out))))))
      (let ((s (%project-system name root)))
        (when s (walk s))))
    out))

(defun %own-systems (entry default-closure)
  "The systems ENTRY's statement names that DEFAULT-CLOSURE (the closure of the rule's
   :DEFAULT-SYSTEMS, loaded before every label) does not hold: what the label brings into the
   image itself, as a path literal brings a file (internal record of 2026-12-19: a net suite's test code comes only
   through its test system)."
  (and entry
       (remove-if (lambda (s) (member s default-closure :test #'string-equal))
                  (entry-systems entry))))

(defclass scope-context ()
  ((root :initarg :root :reader ctx-root)
   (rule :initarg :rule :reader ctx-rule)
   (table :initarg :table :reader ctx-table :documentation "SUITE-TABLE")
   (labels :initarg :labels :reader ctx-labels
           :documentation "the labels a scoped gate can select: ALL-LABELS less the land-time ones")
   (closure :initarg :closure :reader ctx-closure
            :documentation "label -> hash table of the files its systems' closure holds")
   (forms :initarg :forms :reader ctx-forms
          :documentation "vector of (FILE KIND NAME) for every indexed top-level form")
   (mentions :initarg :mentions :reader ctx-mentions
             :documentation "token (upper case, package prefix off) -> list of form indexes")
   (file-package :initarg :file-package :reader ctx-file-package
                 :documentation "file -> the package its first IN-PACKAGE names")
   (roots :initarg :roots :reader ctx-roots
          :documentation "label -> hash table of the bare names its region and files reach first")
   (label-files :initarg :label-files :reader ctx-label-files
                :documentation "label -> its files, with the files those name in turn")
   (tracked :initarg :tracked :reader ctx-tracked
            :documentation "file name -> how many tracked files carry it")
   (needs :initarg :needs :initform (make-hash-table :test #'equal) :reader ctx-needs
          :documentation "label -> ((LABEL WHY) ...): the labels whose systems its cells read
   by name and its own closure does not load (the rule's :NEEDS; internal record of 2026-12-19)"))
  (:documentation "What a selection reads, built once by PREPARE: the rule, the suite table,
   each label's closure and roots, and the mention index over the tree's Lisp."))

(defun tokens (text)
  "TEXT's tokens as a mention is matched, from its CODE: comments (; and #| |#) are skipped; a
   string literal that is one word gives it when it is path-like (holding a / or a .; also as
   its file name) or a symbol's upper-case name; outside strings, each run between Lisp
   delimiters. Upper-cased, package prefix off (a qualified one also as PKG:NAME)."
  (let ((out '()) (n (length text)) (i 0) (word (make-string-output-stream)))
    (labels ((emit (tok path-only)
               (when (> (length tok) 1)
                 (let* ((up (string-upcase tok))
                        (colon (position #\: up :from-end t))
                        (bare (if (and colon (< colon (1- (length up))) (not (find #\/ up)))
                                  (subseq up (1+ colon))
                                  up))
                        (slash (position #\/ up :from-end t)))
                   (when (or (not path-only) slash (find #\. up)
                             ;; an upper-case word in a string is a symbol's name, as
                             ;; FIND-SYMBOL and SYMBOL-CALL are given it
                             (and (string= tok up) (some #'alpha-char-p tok)
                                  (every (lambda (ch) (or (alphanumericp ch) (find ch "-*+%/:<>=")))
                                         tok)))
                     (push bare out)
                     ;; a qualified mention also as PKG:NAME (one colon), so a lookup can
                     ;; find it whatever package the mentioning file is in
                     (when (and colon (not slash) (< colon (1- (length up))) (plusp colon))
                       (push (concatenate 'string (string-right-trim ":" (subseq up 0 colon)) ":" bare)
                             out))
                     (when (and slash (< slash (1- (length up))))
                       (push (subseq up (1+ slash)) out))))))
             (flush () (emit (get-output-stream-string word) nil)))
      (loop while (< i n)
            do (let ((c (char text i)))
                 (cond ((char= c #\;)
                        (flush)
                        (setf i (or (position #\Newline text :start i) n)))
                       ((and (char= c #\#) (< (1+ i) n) (char= (char text (1+ i)) #\|))
                        (flush)
                        (let ((e (search "|#" text :start2 (+ i 2))))
                          (setf i (if e (+ e 2) n))))
                       ((and (char= c #\#) (< (1+ i) n) (char= (char text (1+ i)) #\\))
                        (flush)
                        (incf i 3))
                       ((char= c #\")
                        (flush)
                        (let ((j (1+ i)) (s (make-string-output-stream)))
                          (loop while (and (< j n) (char/= (char text j) #\"))
                                do (when (char= (char text j) #\\) (incf j))
                                   (when (< j n) (write-char (char text j) s))
                                   (incf j))
                          ;; a string is a mention only when it is one word: a path, a
                          ;; file name, a symbol's name — never prose (a docstring, a
                          ;; message), which names a file without reading it
                          (let ((w (get-output-stream-string s)))
                            (unless (find-if (lambda (ch) (member ch '(#\Space #\Tab #\Newline #\Return))) w)
                              (emit w t)))
                          (setf i (1+ j))))
                       ((find c '(#\Space #\Tab #\Newline #\Return #\( #\) #\' #\` #\, #\# #\|))
                        (flush)
                        (incf i))
                       (t (write-char c word) (incf i)))))
      (flush)
      out)))

(defun %bare (designator)
  "DESIGNATOR (\"PKG::NAME\", \"PKG:NAME\" or \"NAME\") as its upper-cased name alone."
  (let* ((up (string-upcase designator))
         (colon (position #\: up :from-end t)))
    (if colon (subseq up (1+ colon)) up)))

(defun %canon (designator &optional package)
  "DESIGNATOR (\"PKG::NAME\", \"PKG:NAME\", or a bare NAME read in PACKAGE, a package name)
   as \"HOME:NAME\": HOME the package's name in the image (a nickname resolved), else the
   package as spelled, upper-cased. NIL for a bare name with no package."
  (let* ((up (string-upcase designator))
         (colon (position #\: up))
         (pkg (if colon (subseq up 0 colon) (and package (string-upcase package))))
         (name (if colon (string-left-trim ":" (subseq up colon)) up))
         (k (and pkg (find-package pkg))))
    (and pkg (format nil "~a:~a" (if k (package-name k) pkg) name))))

(defun %add-roots (roots tokens package)
  "Add TOKENS (as TOKENS gives them, read in PACKAGE) to ROOTS, a hash table: a qualified
   token as its canonical PKG:NAME; a bare one, when PACKAGE is in the image, as the home of
   the symbol it reads as there (when there is one); when it is not, as the bare name under
   :WILD — matched only by a function of a package the image holds (a tools/ file may :USE
   the engine's packages)."
  (let ((k (and package (find-package package))))
    (dolist (tok tokens roots)
      (cond ((and (find #\: tok) (not (find #\/ tok)))
             (let ((c (%canon tok))) (when c (setf (gethash c roots) t))))
            (k (let ((s (find-symbol tok k)))
                 (when s
                   (setf (gethash (%canon (symbol-name s) (package-name (symbol-package s))) roots) t))))
            (t (setf (gethash (cons :wild tok) roots) t))))))

(defun label-needs (rule root table labels forms default-closure)
  "label -> ((LABEL WHY) ...) under the rule's :NEEDS: label L NEEDS label M when a source file
   of a system L brings (%OWN-SYSTEMS) names a system M brings, or a package that system's files
   define, and no system L's statement names (nor the default systems) has M's system in its
   closure — L's cells read M's test code by name and pass only in an image where M's suite
   loaded it (internal record of 2026-12-19 F6: net-http3's NAMES cell and CL-XML-VOCABULARIES/NET-HTTP-TEST).
   FORMS is PREPARE's vector of (FILE KIND NAME)."
  (let ((needs (make-hash-table :test #'equal))
        (texts (make-hash-table :test #'equal))
        (targets (make-hash-table :test #'equal)))
    (when (getf rule :needs)
      ;; a file's names are its code's TOKENS (comments and prose skipped: a docstring that
      ;; says "literate" reads no package), as a set
      (flet ((text (f)
               (multiple-value-bind (v found) (gethash f texts)
                 (if found
                     v
                     (setf (gethash f texts)
                           (let ((s (and (equal (%ext f) "lisp")
                                         (ignore-errors (uiop:read-file-string (merge-pathnames f root))))))
                             (and s (let ((h (make-hash-table :test #'equal)))
                                      (dolist (tok (tokens s) h) (setf (gethash tok h) t))))))))))
        ;; each label's targets: the systems it brings, and the packages their files define
        (dolist (m labels)
          (let ((own (%own-systems (gethash m table) default-closure)))
            (when own
              (setf (gethash m targets)
                    (cons own
                          (remove-duplicates
                           (loop for s in own
                                 for files = (system-files s root)
                                 append (loop for (f kind name) across forms
                                              when (and (member f files :test #'string=)
                                                        (member kind (getf rule :package-forms) :test #'string-equal))
                                                collect (string-upcase (string-trim "#:\"" name))))
                           :test #'string=))))))
        (dolist (l labels)
          (let* ((e (gethash l table))
                 (own (%own-systems e default-closure))
                 (loaded (and own
                              (reduce (lambda (acc s) (union acc (system-closure s root) :test #'string-equal))
                                      (union (entry-systems e) (getf rule :default-systems) :test #'string-equal)
                                      :initial-value '())))
                 (files (loop for s in own append (system-files s root))))
            (when own
              (maphash
               (lambda (m target)
                 (destructuring-bind (systems . packages) target
                   (unless (or (string= m l)
                               (some (lambda (s) (member s loaded :test #'string-equal)) systems))
                     (block found
                       (dolist (f files)
                         (let ((tx (text f)))
                           (when tx
                             (dolist (n (append systems packages))
                               (when (gethash (string-upcase n) tx)
                                 (push (list m (format nil "~a names ~a, which no system of ~a loads" f n l))
                                       (gethash l needs))
                                 (return-from found))))))))))
               targets))))))
    needs))

(defun prepare (&optional (root *root*))
  "Build the SCOPE-CONTEXT for ROOT (its files on disk; the image must hold the systems the
   gate loads). The mention index covers every tracked .lisp and .asd but those under the
   rule's :UNINDEXED prefixes."
  (let* ((root (uiop:ensure-directory-pathname root))
         (rule (rule root))
         (table (suite-table root))
         (land (land-time-labels root))
         (labels (remove-if (lambda (l) (member l land :test #'string=)) (all-labels root)))
         (closure (make-hash-table :test #'equal))
         (system-files (make-hash-table :test #'equal))
         (forms (make-array 0 :adjustable t :fill-pointer t))
         (mentions (make-hash-table :test #'equal))
         (file-package (make-hash-table :test #'equal))
         (roots (make-hash-table :test #'equal)) ; label -> canonical PKG:NAME or (:WILD . NAME)
         (label-files (make-hash-table :test #'equal))
         (tracked (make-hash-table :test #'equal))
         (all (uiop:split-string (or (git root "ls-files") "") :separator '(#\Newline)))
         (default-systems (getf rule :default-systems))
         (default-closure (reduce (lambda (acc s) (union acc (system-closure s root) :test #'string-equal))
                                  default-systems :initial-value '())))
    (dolist (f all)
      (when (plusp (length f)) (incf (gethash (file-namestring f) tracked 0))))
    ;; each label's closure: the files of every project system its systems depend on
    (dolist (l labels)
      (let ((e (gethash l table))
            (h (make-hash-table :test #'equal)))
        (dolist (s (union (and e (entry-systems e)) default-systems :test #'string-equal))
          (dolist (c (system-closure s root))
            (dolist (f (or (gethash c system-files)
                           (setf (gethash c system-files) (system-files c root))))
              (setf (gethash f h) t))))
        (setf (gethash l closure) h)))
    ;; the mention index
    (dolist (f all)
      (when (and (plusp (length f))
                 (member (%ext f) '("lisp" "asd") :test #'equal)
                 (notany (lambda (p) (uiop:string-prefix-p p f)) (getf rule :unindexed)))
        (let* ((text (ignore-errors (uiop:read-file-string (merge-pathnames f root))))
               (tops (and text (top-forms text))))
          (when (consp tops)
            (dolist (tf tops)
              (when (and (string-equal (getf tf :kind) "IN-PACKAGE") (not (gethash f file-package)))
                (setf (gethash f file-package)
                      (string-upcase (string-left-trim "#:" (getf tf :name)))))
              (let ((id (vector-push-extend (list f (getf tf :kind) (getf tf :name)) forms)))
                (dolist (tok (remove-duplicates (tokens (getf tf :text)) :test #'string=))
                  (push id (gethash tok mentions)))))))))
    ;; each label's files, with what those name (a tools file loading another), and its roots
    (dolist (l labels)
      (let* ((e (gethash l table))
             (files '())
             ;; its files: what its statement names, and with :OWN-SYSTEMS the source files
             ;; of each system it brings (%OWN-SYSTEMS) — a suite whose code comes through a
             ;; system, not a path (internal record of 2026-12-19: the net suites)
             (todo (and e (append (entry-files e)
                                  (and (getf rule :own-systems)
                                       (loop for s in (%own-systems e default-closure)
                                             append (or (gethash s system-files)
                                                        (setf (gethash s system-files) (system-files s root))))))))
             (r (make-hash-table :test #'equal)))
        (loop while todo
              do (let ((f (pop todo)))
                   ;; the gate's own files are no label's: a change to one is the full gate
                   (unless (or (member f files :test #'string=)
                               (assoc f (getf rule :full-gate) :test #'string=))
                     (push f files)
                     (when (and (equal (%ext f) "lisp")
                                (ignore-errors (probe-file (merge-pathnames f root))))
                       (let ((text (uiop:read-file-string (merge-pathnames f root))))
                         (cl-ppcre:do-register-groups (p) (+path-scanner+ text)
                           (when (and (equal (%ext p) "lisp")
                                      (ignore-errors (probe-file (merge-pathnames p root))))
                             (push p todo)))
                         (%add-roots r (tokens text) (gethash f file-package)))))))
        (when e
          (dolist (x (entry-entries e))
            ;; an entry's package may be a variable's name (PKG::RUN-MIGRATION-TESTS):
            ;; then its name is matched wild
            (let ((c (%canon x)))
              (if (find-package (subseq c 0 (position #\: c)))
                  (setf (gethash c r) t)
                  (setf (gethash (cons :wild (%bare x)) r) t)))))
        ;; with :SYSTEM-TREES, the source directory of each system the statement names
        ;; (not the root's): its fixtures and data are the label's, however they are read
        (when (and e (getf rule :system-trees))
          (dolist (s (entry-systems e))
            (let* ((system (%project-system s root))
                   (dir (and system (asdf:system-source-directory system)))
                   (rel (and dir (enough-namestring dir root))))
              (when (and rel (plusp (length rel)) (not (uiop:absolute-pathname-p rel)))
                (pushnew rel files :test #'string=)))))
        (setf (gethash l label-files) files
              (gethash l roots) r)))
    (make-instance 'scope-context :root root :rule rule :table table :labels labels
                                  :closure closure :forms forms :mentions mentions
                                  :file-package file-package :roots roots
                                  :label-files label-files :tracked tracked
                                  :needs (label-needs rule root table labels forms default-closure))))

(defclass selection ()
  ((base :initarg :base :reader selection-base)
   (head :initarg :head :reader selection-head)
   (changes :initarg :changes :reader selection-changes)
   (full-why :initform '() :accessor selection-full-why
             :documentation "why the full gate, when it is: one string per reason")
   (why :initform (make-hash-table :test #'equal) :reader selection-why
        :documentation "label -> the reasons it is selected, first found first")
   (functions :initform (make-hash-table :test #'equal) :reader selection-functions
              :documentation "bare function name -> the changed name it reaches")
   (land :initform t :accessor selection-land))
  (:documentation "A scoped gate's selection: the labels, each with why, or the full gate."))

(defun selection-full-p (sel)
  "Whether SEL is the full gate."
  (and (selection-full-why sel) t))

(defun selection-labels (sel)
  "SEL's labels, sorted (every label of the context it was made in, for the full gate)."
  (sort (loop for l being the hash-keys of (selection-why sel) collect l) #'string<))

(defun %pick (sel label fmt &rest args)
  "Select LABEL in SEL, the reason FMT/ARGS appended to its reasons (the first five kept)."
  (let ((reasons (gethash label (selection-why sel))))
    (when (< (length reasons) 5)
      (setf (gethash label (selection-why sel))
            (append reasons (list (apply #'format nil fmt args)))))))

(defun %add-needs (ctx sel)
  "Select, in SEL, every label a selected label NEEDS (CTX-NEEDS), transitively; SEL."
  (let ((todo (loop for l being the hash-keys of (selection-why sel) collect l)))
    (loop while todo
          do (let ((l (pop todo)))
               (dolist (row (gethash l (ctx-needs ctx)))
                 (destructuring-bind (m why) row
                   (unless (gethash m (selection-why sel)) (push m todo))
                   (%pick sel m "~a, selected, needs it: ~a" l why)))))
    sel))

(defun %structural (ctx sel file why)
  "FILE changed in a way no name follows (WHY): every label whose closure holds FILE; when
   every label's does, the full gate (it is loaded by every suite)."
  (let ((hit (remove-if-not (lambda (l) (gethash file (gethash l (ctx-closure ctx))))
                            (ctx-labels ctx))))
    (if (and hit (= (length hit) (length (ctx-labels ctx))))
        (push (format nil "~a: ~a, and every suite loads it" file why) (selection-full-why sel))
        (dolist (l hit) (%pick sel l "~a: ~a (its systems' closure holds it)" file why)))))

(defun %type-names (kind name arg text)
  "The names a type-defining form of KIND makes, besides NAME: a structure's constructor,
   copier, predicate and accessor prefix (its :CONC-NAME, else NAME-), a class's or
   condition's accessors, readers and writers. Each a bare upper-case name; a prefix ends in
   - and is matched as a prefix."
  (let ((up (string-upcase name)))
    (cond ((string-equal kind "defstruct")
           (let ((conc (cl-ppcre:register-groups-bind (c) ("(?i):conc-name\\s+#?:?([^\\s()]+)" arg)
                         (string-upcase c))))
             (list (concatenate 'string "MAKE-" up) (concatenate 'string "COPY-" up)
                   (concatenate 'string up "-P") (or conc (concatenate 'string up "-")))))
          ((member kind '("defclass" "define-condition") :test #'string-equal)
           (let ((out '()))
             (cl-ppcre:do-register-groups (a) ("(?i):(?:accessor|reader|writer)\\s+#?:?([^\\s()]+)" text)
               (pushnew (string-upcase a) out :test #'string=))
             out))
          (t '()))))

(defun %impact (designator)
  "cg:impact of DESIGNATOR as canonical PKG:NAME strings (%CANON), or NIL when its package is
   not in the image (a tools/ file's: no code-graph node), the graph does not know it (a name
   since removed), or refuses it. The graph is built on first need (cg:build, ~5 min)."
  (let* ((c (%canon designator))
         (f (find-symbol "IMPACT" "CODE-GRAPH"))
         (graph (find-symbol "*GRAPH*" "CODE-GRAPH")))
    (when (and f c (find-package (subseq c 0 (position #\: c))))
      (when (and graph (null (symbol-value graph)))
        (format t "~&SCOPE building the code graph (cg:build) for ~a~%" designator)
        (funcall (find-symbol "BUILD" "CODE-GRAPH")))
      (remove nil (mapcar #'%canon (handler-case (funcall f designator) (error () '())))))))

(defun %classify (rule kind)
  "KIND's class under RULE: :INERT, :PRECISE (a function), :MENTIONED (a variable or macro),
   :TYPE (a type whose made names are followed), :SYSTEM (an ASDF system definition),
   :PACKAGE (a package definition, followed by the names its change adds or drops), or
   :STRUCTURAL."
  (flet ((in (key) (member kind (getf rule key) :test #'string-equal)))
    (cond ((in :inert) :inert)
          ((in :precise) :precise)
          ((in :mentioned) :mentioned)
          ((in :type-kinds) :type)
          ((in :system-forms) :system)
          ((in :package-forms) :package)
          (t :structural))))

(defun %same-symbol-p (ctx name file mfile)
  "Whether an unqualified mention of NAME in MFILE can denote the NAME FILE defines: the same
   file; else, both files' packages in the image, the same symbol there; else MFILE's
   package not in the image (a tools/ file the gate loads later: it may :USE anything) —
   but a name defined in a package the image lacks is not seen from one it holds."
  (let* ((p1 (gethash file (ctx-file-package ctx)))
         (p2 (gethash mfile (ctx-file-package ctx)))
         (k1 (and p1 (find-package p1)))
         (k2 (and p2 (find-package p2))))
    (cond ((string= file mfile) t)
          ((and k1 k2)
           (let ((s (find-symbol name k1)))
             (and s (eq s (find-symbol name k2)))))
          ;; two packages the image lacks (tools/ files): the same package, by name
          ((and (null k1) (null k2)) (and p1 p2 (string= p1 p2)))
          ;; a tools/ file the gate loads later may :USE the engine's packages
          ((null k2) t)
          (t nil))))

(defun %qualified-keys (ctx name file)
  "The PKG:NAME tokens a qualified mention of the NAME FILE defines is indexed under: its
   package's name and nicknames (the package as FILE's IN-PACKAGE spells it, when the image
   lacks it)."
  (let* ((p (gethash file (ctx-file-package ctx)))
         (k (and p (find-package p))))
    (mapcar (lambda (pn) (concatenate 'string (string-upcase pn) ":" name))
            (cond (k (cons (package-name k) (package-nicknames k)))
                  (p (list p))
                  (t '())))))

(defun %same-package-p (ctx file mfile)
  "Whether MFILE can read FILE's symbols unqualified: the same file or package, or MFILE's
   package uses FILE's; MFILE's package not in the image (a tools/ file: it may :USE
   anything), unless FILE's is not either and they differ by name."
  (let* ((p1 (gethash file (ctx-file-package ctx)))
         (p2 (gethash mfile (ctx-file-package ctx)))
         (k1 (and p1 (find-package p1)))
         (k2 (and p2 (find-package p2))))
    (cond ((string= file mfile) t)
          ((and k1 k2) (or (eq k1 k2) (member k1 (package-use-list k2))))
          ((and (null k1) (null k2)) (and p1 p2 (string= p1 p2)))
          ((null k2) t)
          (t nil))))

(defun %mentioning (ctx name class file)
  "The indexes of the forms that mention NAME, as CLASS follows it: a :FILE (a path or file
   name) wherever it is written; a :PREFIX by any token it begins, qualified by its package
   or in a file that reads its package (%SAME-PACKAGE-P); any other
   name qualified by its package (%QUALIFIED-KEYS), or unqualified where it denotes the same
   symbol (%SAME-SYMBOL-P)."
  (let ((forms (ctx-forms ctx)))
    (case class
      (:file (gethash name (ctx-mentions ctx)))
      (:prefix
       ;; qualified (PKG:PREFIX...) anywhere; unqualified where FILE's package is read
       (let ((out '())
             (qualified (%qualified-keys ctx name file)))
         (maphash (lambda (tok ids)
                    (cond ((some (lambda (q) (uiop:string-prefix-p q tok)) qualified)
                           (setf out (union out ids)))
                          ((uiop:string-prefix-p name tok)
                           (setf out (union out (remove-if-not
                                                 (lambda (id) (%same-package-p ctx file (first (aref forms id))))
                                                 ids))))))
                  (ctx-mentions ctx))
         out))
      (t
       (union (loop for k in (%qualified-keys ctx name file)
                    append (gethash k (ctx-mentions ctx)))
              (remove-if-not (lambda (id) (%same-symbol-p ctx name file (first (aref forms id))))
                             (gethash name (ctx-mentions ctx))))))))

(defun %label-files-holding (ctx file)
  "The labels whose files (with those they name) hold FILE, or a directory prefix of it."
  (remove-if-not (lambda (l)
                   (some (lambda (f) (or (string= f file)
                                         (and (uiop:string-suffix-p f "/") (uiop:string-prefix-p f file))))
                         (gethash l (ctx-label-files ctx))))
                 (ctx-labels ctx)))

(defun select-changes (ctx changes base head)
  "The SELECTION for CHANGES ((STATUS PATH) lists, GIT-CHANGES) between BASE and HEAD, under
   CTX's rule. Each path: the full gate if the rule's :FULL-GATE names it; the labels whose
   files hold it; the rule's :FILE-LABELS rows; then, for Lisp, its changed forms by class
   (%CLASSIFY) and, for anything else, the forms that name it — every name followed through
   its mentions and, for a function, cg:impact, to the labels whose roots it reaches."
  (let* ((rule (ctx-rule ctx))
         (root (ctx-root ctx))
         (sel (make-instance 'selection :base base :head head :changes changes))
         (holding (make-hash-table :test #'equal))
         (todo '())
         (seen (make-hash-table :test #'equal))
         (reach (make-hash-table :test #'equal)))
    (labels ((holders (file)
               (multiple-value-bind (v found) (gethash file holding)
                 (if found v (setf (gethash file holding) (%label-files-holding ctx file)))))
             (follow (name class origin file &optional (depth 0))
               (push (list (string-upcase name) class origin file depth) todo))
             (follow-form (f path)
               (let ((kind (getf f :kind)) (name (getf f :name)))
                 (ecase (%classify rule kind)
                   (:inert nil)
                   (:precise (follow name :function (format nil "~a ~a in ~a" kind name path) path))
                   (:mentioned (follow name :name (format nil "~a ~a in ~a" kind name path) path))
                   (:type
                    (let ((origin (format nil "~a ~a in ~a" kind name path)))
                      (follow name :name origin path)
                      (dolist (n (%type-names kind name (getf f :arg) (getf f :text)))
                        (follow n (if (uiop:string-suffix-p n "-") :prefix :name) origin path))))
                   (:system
                    (let ((system (string-downcase (string-trim "#:\"" name))))
                      (dolist (l (ctx-labels ctx))
                        (let ((e (gethash l (ctx-table ctx))))
                          (when (some (lambda (s) (member system (system-closure s root) :test #'string-equal))
                                      (union (and e (entry-systems e)) (getf rule :default-systems)
                                             :test #'string-equal))
                            (%pick sel l "~a: the definition of system ~a" path system))))
                      (when (some (lambda (d) (member system (system-closure d root) :test #'string-equal))
                                  (getf rule :default-systems))
                        (push (format nil "~a: system ~a, which every suite loads" path system)
                              (selection-full-why sel)))))
                   (:package
                    ;; a symbol's home or visibility moves only for the names the change
                    ;; adds or drops; a load or read failure shows in the scoped gate's own
                    ;; load, which is not scoped
                    (let ((old (tokens (or (getf f :old-text) "")))
                          (new (tokens (getf f :text))))
                      (dolist (n (remove-if (lambda (n)
                                              ;; a feature expression's AND, a clause's keyword:
                                              ;; Common Lisp's names are no package's change
                                              (or (find-symbol n "COMMON-LISP") (find #\: n)
                                                  (find #\/ n) (find #\. n)))
                                            (set-exclusive-or old new :test #'string=)))
                        (follow n :name (format nil "~a ~a in ~a adds or drops ~a" kind name path n)
                                path 1))))
                   (:structural (%structural ctx sel path (format nil "~a ~a" kind name)))))))
      ;; each changed path
      (dolist (c changes)
        (destructuring-bind (status path) c
          (let ((full (find-if (lambda (row) (or (string= (first row) path)
                                                 (and (uiop:string-suffix-p (first row) "/")
                                                      (uiop:string-prefix-p (first row) path))))
                               (getf rule :full-gate))))
            (when full
              (push (format nil "~a: ~a" path (second full)) (selection-full-why sel))))
          (dolist (l (holders path)) (%pick sel l "its statement loads or names ~a" path))
          (dolist (row (getf rule :file-labels))
            (when (uiop:string-prefix-p (first row) path)
              (dolist (l (second row)) (%pick sel l "~a: ~a" path (third row)))))
          (cond
            ;; a tree no suite loads from, and no label names this file of it
            ((and (some (lambda (p) (uiop:string-prefix-p p path)) (getf rule :unindexed))
                  (null (holders path)))
             nil)
            ((member (%ext path) '("lisp" "asd") :test #'equal)
             (let ((forms (changed-forms (unless (char= status #\A) (file-text root base path))
                                         (unless (char= status #\D) (file-text root head path)))))
               (if (eq forms :unreadable)
                   (%structural ctx sel path "a side the code DOM cannot read")
                   (dolist (f forms) (follow-form f path)))))
            (t
             (let ((name (file-namestring path)))
               (follow path :file (format nil "the file ~a" path) path)
               (when (and (plusp (length name)) (= 1 (gethash name (ctx-tracked ctx) 0)))
                 (follow name :file (format nil "the file ~a" path) path)))))))
      ;; the full gate already: no name need be followed (nor the code graph built)
      (when (selection-full-why sel) (setf todo '()))
      ;; the names, through their mentions
      (loop while todo
            do (destructuring-bind (name class origin file depth) (pop todo)
                 (unless (gethash (list name class) seen)
                   (setf (gethash (list name class) seen) t)
                   (when (eq class :function)
                     (let* ((pkg (gethash file (ctx-file-package ctx)))
                            (key (or (%canon name pkg) (cons :wild name))))
                       (unless (gethash key reach) (setf (gethash key reach) origin))
                       (dolist (n (%impact (if pkg (format nil "~a::~a" pkg name) name)))
                         (unless (gethash n reach) (setf (gethash n reach) origin)))))
                   (dolist (id (%mentioning ctx name class file))
                     (destructuring-bind (mfile mkind mname) (aref (ctx-forms ctx) id)
                       (dolist (l (holders mfile))
                         (%pick sel l "~a mentions ~a (~a)" mfile name origin))
                       (unless (or (and (string= mfile file) (string-equal mname name))
                                   (member mkind (getf rule :not-uses) :test #'string-equal)
                                   (>= depth (getf rule :mention-depth 2)))
                         (let ((mclass (%classify rule mkind)))
                           (if (eq class :function)
                               ;; a function held by a variable (#'F in a table); a call
                               ;; through a macro's expansion is a code-graph edge already
                               (when (member mkind (getf rule :function-holders) :test #'string-equal)
                                 (follow mname :name origin mfile (1+ depth)))
                               (case mclass
                                 (:precise (follow mname :function origin mfile (1+ depth)))
                                 ((:mentioned :type) (follow mname :name origin mfile (1+ depth)))
                                 (:structural
                                  (%structural ctx sel mfile
                                               (format nil "~a ~a mentions ~a (~a)" mkind mname name origin))))))))))))
      ;; the labels whose roots the reached functions hold
      (dolist (l (ctx-labels ctx))
        (let ((roots (gethash l (ctx-roots ctx))))
          (block found
            (maphash (lambda (n origin)
                       (when (or (gethash n roots)
                                 ;; a function of a package the image holds, named bare in
                                 ;; a file whose package it does not (a tools/ file)
                                 (and (stringp n)
                                      (find-package (subseq n 0 (position #\: n)))
                                      (gethash (cons :wild (%bare n)) roots)))
                         (%pick sel l "it reaches ~a, which reaches the changed ~a"
                                (if (consp n) (cdr n) n) origin)
                         (return-from found)))
                     reach))))
      ;; the labels whose test systems a selected label's cells read (:NEEDS; internal record of 2026-12-19)
      (%add-needs ctx sel)
      ;; the judges of what is selected
      (dolist (row (getf rule :judges))
        (destructuring-bind (judge judged why) row
          (let ((hit (find-if (lambda (l) (gethash l (selection-why sel))) judged)))
            (when hit (%pick sel judge "it judges ~a, which is selected: ~a" hit why)))))
      ;; always
      (dolist (row (getf rule :always))
        (%pick sel (first row) "always: ~a" (second row)))
      (when (selection-full-p sel)
        (dolist (l (ctx-labels ctx)) (%pick sel l "the full gate")))
      (setf (selection-land sel) (getf rule :land))
      sel)))

(defun select (ctx base &optional (head :worktree))
  "The SELECTION for the diff from BASE to HEAD (:WORKTREE, the tree on disk) under CTX."
  (select-changes ctx (git-changes (ctx-root ctx) base head) base head))

(defun report (sel &key (stream *standard-output*) (ctx nil))
  "Print SEL: the full gate and why, or each selected label with its reasons; then the count
   (of CTX's labels, when given) and whether the land shard runs."
  (format stream "~&SCOPE ~a..~a: ~d changed file~:p~%" (selection-base sel)
          (selection-head sel) (length (selection-changes sel)))
  (if (selection-full-p sel)
      (progn (format stream "SCOPE FULL GATE, because:~%")
             (dolist (w (reverse (selection-full-why sel))) (format stream "  ~a~%" w)))
      (dolist (l (selection-labels sel))
        (format stream "  ~a~%~{      ~a~%~}" l (gethash l (selection-why sel)))))
  (format stream "SCOPE ~:[~d label~:p~@[ of ~d~]~;full gate~2*~]; land shard ~:[no~;yes~]~%"
          (selection-full-p sel) (length (selection-labels sel))
          (and ctx (length (ctx-labels ctx))) (selection-land sel))
  sel)

(defvar *here* (or *load-truename* *compile-file-truename*)
  "This file, as it was loaded: tools/load-without-reload.lisp is found beside it.")

(defun %load-system (name)
  "Load system NAME as the gate's tools do: through tools/load-without-reload.lisp's helper,
   which reloads no system already loaded (internal record of 2026-11-28; the direct-load guard, internal record of 2026-12-02)."
  (unless (find-package "CL-XML-VOCABULARIES/LOAD-WITHOUT-RELOAD")
    (load (merge-pathnames "load-without-reload.lisp" *here*)))
  (funcall (find-symbol "LOAD-WITHOUT-RELOAD" "CL-XML-VOCABULARIES/LOAD-WITHOUT-RELOAD") name))

(defun main (root base out &key rule-file (head "HEAD") also)
  "tools/play-worktree.sh gate NAME --scoped: in a pinned image of ROOT, load what the gate
   loads (the test system, code-tools, every system the suite table names), select for
   BASE..HEAD under the rule (RULE-FILE, else ROOT's), with the labels ALSO names, print the
   report, and write OUT: the
   run-all shard spec \"targeted.L1,L2,...\", or FULL. Prints SCOPE-SECONDS."
  (let* ((t0 (get-internal-real-time))
         (*root* (uiop:ensure-directory-pathname root))
         (*rule-file* rule-file))
    (%load-system "cl-xml-vocabularies/test")
    (%load-system "cl-xml-vocabularies/code-tools")
    (let ((systems '()))
      (maphash (lambda (l e) (declare (ignore l)) (setf systems (union systems (entry-systems e) :test #'string=)))
               (suite-table *root*))
      (dolist (s systems)
        (handler-case (%load-system s)
          (error (e) (format t "~&SCOPE could not load ~a (~a): its functions are no graph nodes~%" s e)))))
    (let* ((ctx (prepare *root*))
           (sel (select ctx base head)))
      ;; ALSO: labels asked for by name — the suites red on the base's last full gate, or
      ;; named by the brief (replay class e: a red the branch inherited, not caused)
      (dolist (l also)
        (if (member l (ctx-labels ctx) :test #'string=)
            (%pick sel l "asked for (--also): red on the base, or named by the brief")
            (format t "~&SCOPE --also ~a: no label a scoped gate runs (land-time, or unknown)~%" l)))
      ;; a label asked for brings what its cells need loaded, as a selected one does (internal record of 2026-12-19)
      (unless (selection-full-p sel) (%add-needs ctx sel))
      (report sel :ctx ctx)
      (with-open-file (o out :direction :output :if-exists :supersede)
        (if (selection-full-p sel)
            (write-line "FULL" o)
            (format o "targeted.~{~a~^,~}~%" (selection-labels sel))))
      (format t "~&SCOPE-SECONDS ~,1f~%" (/ (- (get-internal-real-time) t0) internal-time-units-per-second))
      sel)))
