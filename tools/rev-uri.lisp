;;;; tools/rev-uri.lisp — revision URIs: a file at a commit, and a definition
;;;; in it (docs/design-revision-uris.md; narrative revision-uris-2026-10).
;;;;
;;;;   rev:<repo>@<commit>/<path>#<pointer>
;;;;
;;;; The pointer is a W3C XPointer, parsed by this engine's own XPointer
;;;; module. For Lisp source it uses one scheme per NAMESPACE — function(),
;;;; method(), variable(), type(), package(), form() — and lines(a-b); for
;;;; XML, the module's element() / xmlns() / xpointer(). Parts are tried
;;;; left to right and the first that identifies something wins (XPointer
;;;; Framework §3.3), so `#function(p::f)lines(10-20)' falls back to lines.
;;;;
;;;; NOTHING IS READ. Lisp source is scanned LEXICALLY — strings, comments,
;;;; character literals, |…| — never through READ: an old commit's packages
;;;; are not in the image, and a #. in history must never evaluate.

;; SCANNER-KEY hashes with SB-MD5, which nothing here required: the file
;; loaded only where something else had already pulled the module in (a
;; bare image loading it for tools/form-address.lisp refused at READ,
;; 2026-10-02).
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-md5))

(defpackage #:rev-uri
  (:use #:cl)
  (:local-nicknames (#:xp #:cl-xml-vocabularies/xpointer)
                    (#:dom #:cl-xml-vocabularies/dom)
                    (#:sp #:cl-xml-vocabularies/source-parse))
  (:export #:rev-error #:parse-rev-uri #:resolve #:scan-forms #:find-definition #:form-pointers #:canonical-pointer #:canonicaliser
           #:encode-pointer #:decode-pointer
           #:definition-history #:definition-ages #:history-index #:format-history #:*extra-repositories*
           #:scanner-key #:*history-cache*
           #:rev-repo #:rev-commit #:rev-path #:rev-fragment))

(in-package #:rev-uri)

(define-condition rev-error (error)
  ((message :initarg :message :reader rev-error-message))
  (:report (lambda (c s) (format s "rev: ~a" (rev-error-message c)))))

(defun fail (fmt &rest args) (error 'rev-error :message (apply #'format nil fmt args)))

(defparameter *project-root*
  (merge-pathnames "../" (make-pathname :name nil :type nil :defaults #.(or *compile-file-truename* *load-truename*)))
  "The checkout this file is in: the repository named cl-xml-vocabularies.")

;;; ---------------------------------------------------------------------------
;;; The URI

(defstruct (rev (:constructor %make-rev)) repo commit path fragment)

(defun %percent-decode (s)
  (with-output-to-string (o)
    (loop with i = 0 while (< i (length s))
          do (let ((c (char s i)))
               (if (and (char= c #\%) (< (+ i 2) (length s)) (digit-char-p (char s (1+ i)) 16) (digit-char-p (char s (+ i 2)) 16))
                   (progn (write-char (code-char (parse-integer s :start (1+ i) :end (+ i 3) :radix 16)) o) (incf i 3))
                   (progn (write-char c o) (incf i)))))))

(defun parse-rev-uri (uri)
  "rev:<repo>@<commit>/<path>[#<pointer>] -> a REV. Percent-escapes are
   decoded in the path and the pointer."
  (unless (and (> (length uri) 4) (string= "rev:" uri :end2 4)) (fail "not a rev: URI: ~a" uri))
  (let* ((hash (position #\# uri))
         (body (subseq uri 4 hash))
         (at (position #\@ body))
         (slash (and at (position #\/ body :start at))))
    (unless (and at slash (> at 0) (> slash (1+ at)) (< (1+ slash) (length body)))
      (fail "expected rev:<repo>@<commit>/<path>: ~a" uri))
    (%make-rev :repo (subseq body 0 at) :commit (subseq body (1+ at) slash)
               :path (%percent-decode (subseq body (1+ slash)))
               :fragment (and hash (%percent-decode (subseq uri (1+ hash)))))))

;;; ---------------------------------------------------------------------------
;;; Repositories: this checkout, and the corpora of data/corpora.sexp

(defvar *extra-repositories* nil
  "((NAME . DIRECTORY) …): further repositories by name — how a test points
   rev: at a throwaway git repository with known commits.")

(defun corpus-entries ()
  (with-open-file (in (merge-pathnames "data/corpora.sexp" *project-root*))
    (let ((*read-eval* nil) (*package* (find-package "KEYWORD"))) (read in))))

(defun corpus-entry (repo)
  (unless (assoc repo *extra-repositories* :test #'string=) (%corpus-entry repo)))

(defun %corpus-entry (repo)
  (find repo (corpus-entries) :key (lambda (e) (string-downcase (symbol-name (getf e :name)))) :test #'string=))

(defun %git-dir-p (dir) (probe-file (merge-pathnames ".git" dir)))

(defun repo-clone (repo)
  "A local git checkout of REPO, or NIL."
  (cond ((assoc repo *extra-repositories* :test #'string=)
         (uiop:ensure-directory-pathname (cdr (assoc repo *extra-repositories* :test #'string=))))
        ((string= repo "cl-xml-vocabularies") *project-root*)
        (t (let ((e (corpus-entry repo)))
             (unless e (fail "unknown repository ~a" repo))
             (let ((d (merge-pathnames (concatenate 'string (getf e :path) "/") *project-root*)))
               (and (%git-dir-p d) d))))))

(defun git (dir &rest args)
  "(values STDOUT EXIT-CODE) of git ARGS in DIR."
  (multiple-value-bind (out err code)
      (uiop:run-program (list* "git" "-C" (namestring dir) args)
                        :output :string :error-output :string :ignore-error-status t
                        :external-format :utf-8)
    (declare (ignore err))
    (values out code)))

(defvar *commit-memo* (make-hash-table :test 'equal)
  "(REPO . COMMIT) -> full SHA. Commits are immutable, so the answer never
   changes; without this a directory's history asked git rev-parse once per
   file (measured: ~70 ms each, 24 of a warm report's 27 s on src/).")

(defun canonical-commit (repo commit)
  (let ((key (cons repo commit)))
    (or (gethash key *commit-memo*)
        (setf (gethash key *commit-memo*) (%canonical-commit repo commit)))))

(defun %canonical-commit (repo commit)
  ":WORKTREE, or COMMIT as a full SHA — from a local clone, else the
   corpus's pinned commit when COMMIT abbreviates it."
  (cond
    ((string= commit "WORKTREE")
     (unless (string= repo "cl-xml-vocabularies") (fail "WORKTREE names this checkout only, not ~a" repo))
     :worktree)
    ((not (every (lambda (c) (digit-char-p c 16)) commit)) (fail "not a commit: ~a" commit))
    ((< (length commit) 7) (fail "commit ~a is too short to be unambiguous (7 hex digits at least)" commit))
    (t (let ((clone (repo-clone repo)))
         (if clone
             (multiple-value-bind (out code) (git clone "rev-parse" "--verify" "--quiet" (format nil "~a^{commit}" commit))
               (unless (zerop code) (fail "~a has no commit ~a" repo commit))
               (string-trim '(#\Newline) out))
             (let ((pinned (getf (corpus-entry repo) :commit)))
               (if (and pinned (eql 0 (search (string-downcase commit) pinned)))
                   pinned
                   (fail "~a@~a: no local clone, and not the pinned commit" repo commit))))))))

(defun %cache-dir (repo commit)
  (let ((e (corpus-entry repo)))
    (when (and e (string= commit (getf e :commit)))
      (let* ((xdg (or (uiop:getenv "XDG_CACHE_HOME") (namestring (merge-pathnames ".cache/" (user-homedir-pathname)))))
             (d (uiop:ensure-directory-pathname
                 (format nil "~a/cl-xml-vocabularies/corpora/~a-~a" (string-right-trim "/" xdg) repo (subseq commit 0 12)))))
        (and (probe-file d) d)))))

(defvar *file-text-memo* nil
  "NIL, or a hash table (REPO COMMIT PATH) -> text that FILE-TEXT consults
   first and fills, for COMMITS only (a blob never changes). Bound per
   REQUEST by a caller that reads many files of one commit — and may be
   pre-filled from one `cat-file --batch' (%BLOB-TEXTS): the complete
   reltable at a commit read each component twice, ~70 ms a `cat-file', 60 s.")

(defun file-text (repo commit path)
  "The text of PATH in REPO at COMMIT (a full SHA or :WORKTREE): the corpus
   cache when it is the pinned commit (the cache is that tree after its
   :fill steps), else `git cat-file' in a local clone."
  (flet ((slurp (p) (and (probe-file p) (not (uiop:directory-pathname-p p))
                         (uiop:read-file-string p :external-format :utf-8))))
    (cond
      ((eq commit :worktree)
       (or (slurp (merge-pathnames path *project-root*)) (fail "no file ~a in the working tree" path)))
      ((let ((d (%cache-dir repo commit))) (and d (slurp (merge-pathnames path d)))))
      ((and *file-text-memo* (gethash (list repo commit path) *file-text-memo*)))
      ((repo-clone repo)
       (multiple-value-bind (out code) (git (repo-clone repo) "cat-file" "blob" (format nil "~a:~a" commit path))
         (unless (zerop code) (fail "~a@~a has no file ~a" repo (subseq commit 0 12) path))
         (when *file-text-memo* (setf (gethash (list repo commit path) *file-text-memo*) out))
         out))
      (t (fail "~a@~a/~a: not in the cache and no local clone" repo (subseq commit 0 12) path)))))

;;; ---------------------------------------------------------------------------
;;; The lexical scanner: top-level forms as trees of TOKEN strings
;;;
;;; A projection of cl-xml-vocabularies/source-parse, the project's one
;;; lexical reader of Lisp source, onto the item shapes below; until
;;; 2026-10-02 this file carried a reader of its own (narrative
;;; citation-graph-on-edit-2026-10). The items keep the TEXT as written:
;;; under :tokens comparison #\a and #\b must differ.

(defun skip-blank (text pos)
  "Past whitespace, ; comments and #| |# comments (nested)."
  (sp:skip-ignorable text pos))

(defun %operand (node)
  "The form a prefix node governs: its last child that is not a comment."
  (car (last (remove-if (lambda (c) (member (sp:node-kind c) '(:comment :block-comment)))
                        (sp:node-children node)))))

(defun %item (text node)
  "NODE as an item: a list of items, a token string, (:string S), (:char S),
:stray-close, or (:prefixed PREFIX ITEM)."
  (let ((raw (subseq text (sp:node-start node) (sp:node-end node))))
    (flet ((prefixed (prefix)
             (let ((form (%operand node)))
               (list :prefixed prefix (and form (%item text form))))))
      (case (sp:node-kind node)
        ((:list :vector)
         (loop for c in (sp:node-children node)
               unless (member (sp:node-kind c) '(:comment :block-comment))
                 collect (%item text c)))
        (:string (list :string (subseq raw 1 (if (sp:node-incomplete-p node)
                                                 (length raw)
                                                 (1- (length raw))))))
        (:char (list :char raw))
        ((:quote :backquote) (prefixed (subseq raw 0 1)))
        ((:unquote :unquote-splicing) (prefixed ","))
        ((:function :read-eval) (prefixed (subseq raw 0 2)))
        (:feature (let ((forms (remove-if (lambda (c) (member (sp:node-kind c) '(:comment :block-comment)))
                                          (sp:node-children node))))
                    (list :prefixed (subseq raw 0 2)
                          (and (second forms) (%item text (second forms))))))
        (:dispatch (if (member (char raw 1) '(#\S #\s #\P #\p #\A #\a #\C #\c))
                       (prefixed (subseq raw 0 2))
                       raw))
        (:label (let ((form (%operand node))) (if form (%item text form) raw)))
        (:error (if (char= (char raw 0) #\)) :stray-close raw))
        (t raw)))))

(defun read-item (text pos)
  "(values ITEM END) — a list of items, a token string, (:string S), or
   (:prefixed PREFIX ITEM) for ' ` , ,@ #' #+ #- #. #S and kin. Never
   evaluates anything."
  (multiple-value-bind (node end) (sp:read-node-at text pos)
    (values (and node (%item text node)) end)))

;;; ---------------------------------------------------------------------------
;;; Identities

(defun %unprefix (item)
  (loop while (and (consp item) (eq (first item) :prefixed)) do (setf item (third item)))
  item)

(defun %local (token)
  "TOKEN's symbol name, without its package, canonical case."
  (let* ((tok (if (and (> (length token) 1) (string= "#:" token :end2 2)) (subseq token 2) token))
         (colon (let ((in-bars nil) (last nil))
                  (loop for i from 0 below (length tok)
                        for c = (char tok i)
                        do (cond ((char= c #\|) (setf in-bars (not in-bars)))
                                 ((and (char= c #\:) (not in-bars)) (setf last i))))
                  last))
         (name (if colon (subseq tok (1+ colon)) tok)))
    (if (and (> (length name) 1) (char= (char name 0) #\|) (char= (char name (1- (length name))) #\|))
        name
        (string-downcase (remove #\\ name)))))

(defun %package-of (token default)
  "TOKEN's package as written (downcased), DEFAULT when unqualified;
   \"keyword\" for :name."
  (let ((colon (position #\: token)))
    (cond ((null colon) default)
          ((zerop colon) "keyword")
          ((and (= colon 1) (char= (char token 0) #\#)) default)
          (t (string-downcase (subseq token 0 colon))))))

(defun canonical-symbol (item pkg)
  "ITEM (a token, or a (setf token) list) as `package::name', `:kw', or
   `(setf package::name)'."
  (let ((item (%unprefix item)))
    (cond
      ((and (consp item) (stringp (first item)) (string-equal (first item) "setf") (stringp (second item)))
       (format nil "(setf ~a)" (canonical-symbol (second item) pkg)))
      ((stringp item)
       (let ((p (%package-of item pkg)))
         (if (string= p "keyword") (format nil ":~a" (%local item)) (format nil "~a::~a" p (%local item)))))
      ((and (consp item) (eq (first item) :string)) (format nil "~s" (second item)))
      ;; a list of KEYWORDS names a definition too — (define-sa-rule
      ;; (:text :extension-instruction-unavailable) …) — rendered as the
      ;; list (2026-10-02, citation-repair). A list of other symbols, (a b),
      ;; stays a name of another shape: anonymous, as the fixture asserts.
      ((and (consp item)
            (every (lambda (x) (and (stringp x) (> (length x) 1) (char= (char x 0) #\:))) item))
       (format nil "(~{~a~^ ~})" (mapcar (lambda (x) (canonical-symbol x pkg)) item)))
      (t nil))))

(defun %package-name-of (item)
  "The package an in-package / defpackage names: #:foo :foo \"FOO\" foo → foo."
  (let ((item (%unprefix item)))
    (cond ((stringp item) (%local item))
          ((and (consp item) (eq (first item) :string)) (string-downcase (second item))))))

(defparameter *namespaces*
  '(("defun" . "function") ("defmacro" . "function") ("defgeneric" . "function")
    ("defvar" . "variable") ("defparameter" . "variable") ("defconstant" . "variable")
    ("defclass" . "type") ("defstruct" . "type") ("define-record" . "type") ("define-condition" . "type") ("deftype" . "type")
    ("defmethod" . "method") ("defpackage" . "package"))
  "Definer -> the namespace scheme that addresses what it defines.")

(defun %specializer-key (s)
  "One specializer S (an item) as a method pointer writes it: a class by
   its LOCAL name; (eql V) WITH its value — `(eql :length)' — a keyword
   kept a keyword, a quoted symbol unquoted. Until 2026-10-03 every (eql V)
   was `eql', so compile-single-facet's seven (eql :facet) methods shared
   one pointer, and fifteen methods in all had an identity they could not
   be reached by."
  (let ((s (%unprefix s)))
    (cond ((stringp s) (%local s))
          ((and (consp s) (stringp (first s)) (string-equal (%local (first s)) "eql"))
           (let ((v (%unprefix (second s))))
             (format nil "(eql ~a)"
                     (cond ((and (stringp v) (plusp (length v)) (char= (char v 0) #\:)) (format nil ":~a" (%local v)))
                           ((stringp v) (%local v))
                           ((and (consp v) (eq (first v) :string)) (format nil "~s" (second v)))
                           (t "?")))))
          (t "eql"))))

(defun %specializers (lambda-list)
  (loop for p in (if (listp lambda-list) lambda-list nil)
        until (and (stringp p) (char= (char p 0) #\&))
        collect (if (consp p) (%specializer-key (second p)) "t")))

(defparameter *definer-identity-keywords*
  '(("define-validation-rule" :positional (2) :keyword ":name"))
  "Definers whose forms share a name by design and are told apart by parts
   the definer itself treats as identity: POSITIONAL arguments (by index in
   the form, the head 0) and a KEYWORD argument. A declared-domain table:
   one row per definer, found in the source. DEFINE-VALIDATION-RULE's
   docstring states it — a rule's identity is (CODE APPLIES-TO NAME) — so
   its pointer is form(define-validation-rule :xtse0020 \"sort\") or, named,
   form(define-validation-rule :xtse0010 \"…\" :content-model); a NIL part
   is left out. Added 2026-10-02 with :NAME alone (five XTSE0010 forms
   shared one pointer); APPLIES-TO joined 2026-10-03, when the two XTSE0020
   rules — told apart by APPLIES-TO only (NIL and \"sort\") — still shared
   one: the table had written down two thirds of the identity it cited.")

(defun %identity-keyword-value (form keyword)
  "The item after KEYWORD (a token, \":name\") in any list among FORM's parts
   after its name, or NIL."
  (loop for part in (cddr form)
        for p = (%unprefix part)
        when (consp p)
          do (let ((at (position-if (lambda (x) (and (stringp x) (string-equal x keyword))) p)))
               (when (and at (nth (1+ at) p))
                 (return (nth (1+ at) p))))))

(defun %identity-parts (form head pkg)
  "The identity parts beyond its name that HEAD's row of
   *DEFINER-IDENTITY-KEYWORDS* names in FORM, as canonical strings, in
   order: the positional arguments, then the keyword's value. A NIL or
   absent part is left out."
  (let ((row (cdr (assoc head *definer-identity-keywords* :test #'string=))))
    (when row
      (remove nil
              (append (loop for i in (getf row :positional)
                            for item = (nth i form)
                            for x = (%unprefix item)
                            unless (or (null item) (and (stringp x) (string-equal x "nil")))
                              collect (canonical-symbol item pkg))
                      (let ((k (getf row :keyword)))
                        (and k (let ((v (%identity-keyword-value form k))) (and v (list (canonical-symbol v pkg)))))))))))

(defun %form-record (item start end pkg)
  "(values RECORD PACKAGE-AFTER) for the top-level ITEM read from START to END."
  (let* ((form (%unprefix item))
         (head (and (consp form) (stringp (first form)) (%local (first form))))
         (name-item (and (consp form) (second form)))
         (ns (and head (cdr (assoc head *namespaces* :test #'string=))))
         ;; in-package is NAMED (by its package), as the literate scanner has it,
         ;; so form(n) counts the same anonymous forms as its form-N
         ;; Named, besides the definers: a top-level SETF of a variable is
         ;; named by it — (setf dom:*annotation-value-parser* (lambda …)) is
         ;; form(setf …::*annotation-value-parser*) — and a definer's name
         ;; may be a STRING, (define-xqx "unaryLookup" …). Both were
         ;; ordinals until 2026-10-02 (citation-repair, named-site: 17 of
         ;; the 20 citing sites the graph could address only by position).
         (named (and head
                     (or ns (string= head "in-package") (eql 0 (search "def" head))
                         (eql 0 (search "define-" head))
                         (and (string= head "setf") (stringp (%unprefix name-item))))
                     (or (stringp (%unprefix name-item))
                         (and (consp name-item) (stringp (first name-item)))
                         (and (consp name-item) (eq (first name-item) :string)))))
         (rec (list :start start :end end :head head :pkg pkg)))
    ;; a list in the name position — (defstruct (point …)), (defun (setf x))
    (when (consp (%unprefix name-item)) (setf (getf rec :listed-name) t))
    (when named
      (let* ((nm (if (member head '("defclass" "defstruct" "define-record") :test #'string=)
                     (let ((x (%unprefix name-item))) (if (and (consp x) (stringp (first x))) (first x) x))
                     name-item))
             (name (if (or (equal ns "package") (string= head "in-package"))
                       (%package-name-of nm)
                       (canonical-symbol nm pkg))))
        ;; a name of another shape — (define-x (a b) …) — has no symbol to
        ;; address: the form is anonymous (measured: src/xquery/actions.lisp)
        ;; a definer whose forms share a name by design adds the keyword
        ;; argument it treats as identity (*DEFINER-IDENTITY-KEYWORDS*)
        (let ((extra (and name (%identity-parts form head pkg))))
          (when extra
            (setf name (format nil "~a~{ ~a~}" name extra))))
        (when name
          (setf (getf rec :scheme) (or ns "form") (getf rec :name) name))))
    (when (equal head "defmethod")
      (let* ((rest (cddr form))
             (quals (loop while (and rest (stringp (first rest))) collect (%local (pop rest)))))
        (setf (getf rec :qualifiers) quals
              (getf rec :specializers) (%specializers (first rest)))))
    (values rec (if (equal head "in-package") (or (%package-name-of name-item) pkg) pkg))))

(defun scan-forms (text)
  "Every top-level form of TEXT, in order, as a plist: :start :end (char
   offsets), :head, :scheme (a namespace scheme, \"form\" for another named
   definer, or NIL for an anonymous form), :name (canonical), and for
   methods :qualifiers and :specializers. Tracks in-package."
  (let ((pos 0) (n (length text)) (pkg "common-lisp-user") (out '()))
    (loop
      (setf pos (skip-blank text pos))
      (when (>= pos n) (return (nreverse out)))
      (multiple-value-bind (item end) (read-item text pos)
        (unless (eq item :stray-close)
          (multiple-value-bind (rec next-pkg) (%form-record item pos end pkg)
            (push rec out) (setf pkg next-pkg)))
        (setf pos end)))))

(defun scan-definitions (text)
  "SCAN-FORMS' records, and the NAMED definitions inside each top-level
   EVAL-WHEN or PROGN (marked :NESTED T), in file order, through any
   EVAL-WHEN or PROGN nested in those. Their body forms are processed as
   top-level forms (CLHS 3.2.3.1), so a (defun f …) inside one is as much a
   definition as one outside it; until 2026-10-02 one in an eval-when could
   be addressed only as the eval-when's ordinal (citation-repair,
   named-site), and until internal record of 2026-11-18 one in a progn not at all (a census of
   src/, tools/ and test/ found none, so no pointer's answer moved). Only
   NAMED nested records are added, so form(n) ordinals — and
   FORM-POINTERS, one pointer per top-level form, which the literate tangle
   maps blocks by — are unchanged."
  (let ((records (scan-forms text)) (nested '()))
    (labels ((grouping-p (r) (member (getf r :head) '("eval-when" "progn") :test #'equal))
             (body (r)
               (let ((p (1+ (getf r :start)))
                     (end (1- (getf r :end))))
                 ;; past the head token, and an eval-when's situations list
                 (setf p (nth-value 1 (read-item text p)))
                 (when (equal (getf r :head) "eval-when")
                   (setf p (nth-value 1 (read-item text p))))
                 (loop
                   (setf p (skip-blank text p))
                   (when (>= p end) (return))
                   (multiple-value-bind (item item-end) (read-item text p)
                     (when (or (eq item :stray-close) (<= item-end p)) (return))
                     (let ((rec (%form-record item p item-end (getf r :pkg))))
                       (cond ((grouping-p rec) (body rec))
                             ((getf rec :scheme) (push (list* :nested t rec) nested))))
                     (setf p item-end))))))
      (dolist (r records)
        (when (grouping-p r) (body r))))
    (sort (append records (nreverse nested)) #'< :key (lambda (r) (getf r :start)))))

;;; ---------------------------------------------------------------------------
;;; Pointer parts against the scanned forms

(defun %designator (item)
  "A package designator ITEM — #:foo :foo \"FOO\" foo #:|Foo| — as the
   package's name: barred text keeps its case, the rest is downcased (the
   convention every name here is compared in)."
  (let ((item (%unprefix item)))
    (cond ((and (consp item) (eq (first item) :string)) (string-downcase (second item)))
          ((stringp item)
           (let ((local (%local item)))
             (if (and (> (length local) 1) (char= (char local 0) #\|))
                 (remove #\\ (subseq local 1 (1- (length local))))
                 local))))))

(defstruct (package-index (:constructor %make-package-index))
  "What a commit's defpackage forms say about package NAMES, read lexically:
   a name is compared EXPANDED, as XPath compares a QName by its namespace
   and never by its prefix (2026-10-03: `(defun fn:|dateTime| …)' in a file
   read in cl-xml-vocabularies/fn could be addressed only as fn::|dateTime|
   — FN, a two-faced nickname — and never as com.afluentlife.fn::|dateTime|)."
  (names (make-hash-table :test 'equal))
  (nicknames (make-hash-table :test 'equal))
  (local (make-hash-table :test 'equal)))

(defun %package-option (form key)
  "The arguments of every option of defpackage FORM headed KEY
   (\":nicknames\", \":local-nicknames\"), appended."
  (loop for part in (cddr form)
        for p = (%unprefix part)
        when (and (consp p) (stringp (first p)) (string-equal (first p) key))
          append (rest p)))

(defun index-package-forms (index text)
  "INDEX with the top-level defpackage / define-package forms of TEXT added:
   each package's name, its global :nicknames, its :local-nicknames."
  (let ((pos 0) (n (length text)))
    (loop
      (setf pos (skip-blank text pos))
      (when (>= pos n) (return index))
      (multiple-value-bind (item end) (read-item text pos)
        (let* ((form (%unprefix item))
               (head (and (consp form) (stringp (first form)) (%local (first form))))
               (name (and (member head '("defpackage" "define-package") :test #'equal)
                          (%designator (second form)))))
          (when name
            (setf (gethash name (package-index-names index)) t)
            (dolist (nick (%package-option form ":nicknames"))
              (let ((d (%designator nick)))
                (when d (setf (gethash d (package-index-nicknames index)) name))))
            (let ((pairs (loop for pair in (%package-option form ":local-nicknames")
                               for p = (%unprefix pair)
                               for nick = (and (consp p) (%designator (first p)))
                               for target = (and (consp p) (second p) (%designator (second p)))
                               when (and nick target) collect (cons nick target))))
              (when pairs (setf (gethash name (package-index-local index)) pairs)))))
        (when (<= end pos) (return index))
        (setf pos end)))))

(defvar *package-index-memo* (make-hash-table :test 'equal)
  "(REPO . COMMIT) -> PACKAGE-INDEX. A commit is immutable, so its index is
   too; the WORKTREE moves and is never memoised.")

(defun %blob-texts (clone commit paths)
  "The texts of PATHS at COMMIT in CLONE, from ONE `git cat-file --batch'
   (one cat-file per path cost ~70 ms each: 16 s for this tree's 224
   defpackage files). Output is read as latin-1 so a header's byte count
   indexes it; each blob is then decoded as UTF-8. A missing path is \"\"."
  (let* ((out (uiop:run-program (list "git" "-C" (namestring clone) "cat-file" "--batch")
                                :input (make-string-input-stream
                                        (format nil "~{~a~%~}" (mapcar (lambda (p) (format nil "~a:~a" commit p)) paths)))
                                :output :string :external-format :latin-1 :ignore-error-status t))
         (pos 0))
    (loop for p in paths
          collect (let* ((nl (position #\Newline out :start pos))
                         (header (uiop:split-string (subseq out pos nl) :separator " ")))
                    (if (and (= 3 (length header)) (string= (second header) "blob"))
                        (let* ((size (parse-integer (third header)))
                               (start (1+ nl)))
                          (setf pos (+ start size 1))
                          (sb-ext:octets-to-string (map '(vector (unsigned-byte 8)) #'char-code (subseq out start (+ start size)))
                                                   :external-format :utf-8))
                        (progn (setf pos (1+ nl)) ""))))))

(defparameter *reltable-path* "data/reltable.xml"
  "The commit's related-links table (tools/reltable.lisp writes it; the
   pre-commit hook keeps it current): which systems name a file, and what
   each depends on — the SCOPE a file's package prefixes are read in.")

(defun %xml-attribute (node namespace local)
  "NODE's attribute LOCAL in NAMESPACE (NIL: no namespace), or NIL."
  (dolist (a (dom:attributes node))
    (when (and (if namespace
                   (equal (dom:namespace-uri a) namespace)
                   (member (dom:namespace-uri a) '(nil "") :test #'equal))
               (string= (dom:local-name a) local))
      (return (dom:string-value a)))))

(defvar *memoise-worktree* nil
  "True inside one REQUEST that reads the working tree many times and holds
   it still meanwhile (the complete reltable: an index per file) — the
   WORKTREE's package index and table are then memoised too. Bind it WITH
   fresh *PACKAGE-INDEX-MEMO* and *RELTABLE-MEMO* tables, so the memo dies
   with the request: the working tree moves between requests.")

(defvar *reltable-memo* (make-hash-table :test 'equal)
  "(REPO . COMMIT) -> RELTABLE-SYSTEMS' answer (WORKTREE is not memoised).")

(defun reltable-systems (repo commit)
  "((NAME DEFINITION-HREF (COMPONENT …) (DEPENDENCY-HREF …)) …): the system
   rows of REPO's related-links table at COMMIT, components as paths — or NIL
   when the commit has no table (it predates it, or another repository)."
  (let ((key (cons repo commit)))
    (multiple-value-bind (hit found) (gethash key *reltable-memo*)
      (if (and found (or *memoise-worktree* (not (eq commit :worktree))))
          hit
          (let* ((text (handler-case (file-text repo commit *reltable-path*) (rev-error () nil)))
                 (doc (and text (ignore-errors (dom:parse-xml (coerce text '(simple-array character (*)))))))
                 (root (and doc (find :element (dom:child-nodes doc) :key #'dom:node-type)))
                 (xlink "http://www.w3.org/1999/xlink")
                 (systems
                   (and root
                        (loop for row in (dom:child-nodes root)
                              when (and (eq (dom:node-type row) :element) (string= (dom:local-name row) "system"))
                                collect (let (def comps deps)
                                          (dolist (c (dom:child-nodes row))
                                            (when (eq (dom:node-type c) :element)
                                              (let ((href (%xml-attribute c xlink "href")))
                                                (cond ((string= (dom:local-name c) "definition") (setf def href))
                                                      ((string= (dom:local-name c) "component") (push (%percent-decode href) comps))
                                                      ((string= (dom:local-name c) "dependency") (push href deps))))))
                                          (list (%xml-attribute row nil "name") def (nreverse comps) (nreverse deps)))))))
            (when (or *memoise-worktree* (not (eq commit :worktree))) (setf (gethash key *reltable-memo*) systems))
            systems)))))

(defun scope-files (systems path)
  "The Lisp sources whose defpackage forms can govern PATH: the components
   of every system in SYSTEMS (RELTABLE-SYSTEMS) that names PATH, and of
   every system those depend on, transitively — sorted. NIL when no system
   names PATH: a file outside every system has no scope to narrow to."
  (let ((by-definition (make-hash-table :test 'equal))
        (seen (make-hash-table :test 'equal))
        (files (make-hash-table :test 'equal)))
    (dolist (s systems) (setf (gethash (second s) by-definition) s))
    (labels ((visit (s)
               (unless (gethash (first s) seen)
                 (setf (gethash (first s) seen) t)
                 (dolist (c (third s)) (setf (gethash c files) t))
                 (dolist (d (fourth s))
                   (let ((ds (gethash d by-definition))) (when ds (visit ds)))))))
      (dolist (s systems)
        (when (member path (third s) :test #'string=) (visit s))))
    (sort (loop for f being the hash-keys of files collect f) #'string<)))

(defun package-index (repo commit &optional path)
  "The PACKAGE-INDEX of REPO at COMMIT (a full SHA or :WORKTREE): the files
   `git grep' finds a defpackage / define-package in, scanned lexically. NIL
   without a local clone — names are then compared as written. A package
   made at run time (a namespace package: make-package from a registry) has
   no form to find; it is still known as the TARGET of a local nickname.

   SCOPED by PATH when the commit's related-links table names it: only the
   files in its SCOPE-FILES — the systems that name PATH and their
   dependencies — so two packages of one name in different systems no
   longer collide by the order git grep lists them (measured 2026-10-03:
   corpus-cache, in tools/ and in a pilot fixture). Every defpackage in the
   commit otherwise: no table, or a file no system names."
  (let ((clone (ignore-errors (repo-clone repo))))
    (when clone
      (flet ((memo (key compute)
               (if (and (eq commit :worktree) (not *memoise-worktree*))
                   (funcall compute)
                   (multiple-value-bind (hit found) (gethash key *package-index-memo*)
                     (if found hit (setf (gethash key *package-index-memo*) (funcall compute)))))))
        (let* ((all (memo (list :paths repo commit)
                          (lambda ()
                            (loop for line in (uiop:split-string
                                               (apply #'git clone "grep" "-l" "-i" "-E" "\\((uiop:)?(defpackage|define-package)[[:space:]]"
                                                      (append (unless (eq commit :worktree) (list commit))
                                                              (list "--" "*.lisp" "*.asd")))
                                               :separator (string #\Newline))
                                  when (plusp (length line))
                                    collect (if (eq commit :worktree) line (subseq line (1+ (position #\: line))))))))
               (scope (and path (scope-files (reltable-systems repo commit) path)))
               (paths (if scope (remove-if-not (lambda (p) (member p scope :test #'string=)) all) all)))
          (memo (list :index repo commit paths)
                (lambda ()
                  (let ((index (%make-package-index)))
                    (dolist (text (if (eq commit :worktree)
                                      (mapcar (lambda (p) (handler-case (file-text repo commit p) (rev-error () ""))) paths)
                                      (%blob-texts clone commit paths))
                                  index)
                      (index-package-forms index text))))))))))

(defvar *package-index* nil
  "The PACKAGE-INDEX a scanned file's names are expanded against while a
   pointer is matched (RESOLVE binds it to the commit's), or NIL: names as
   written, which is all a caller holding only TEXT can have.")

(defun %written-package (reading prefix)
  "The package PREFIX names when written in a file read in package READING:
   READING's local nickname for it, else a global nickname, else PREFIX — a
   name — itself. The source's own namespace context, as its reader sees it."
  (if (null *package-index*)
      prefix
      (let* ((local (cdr (assoc prefix (gethash reading (package-index-local *package-index*)) :test #'string=)))
             (p (or local prefix)))
        (or (gethash p (package-index-nicknames *package-index*)) p))))

(defun %pointer-package (bindings prefix scheme)
  "The package PREFIX names in a POINTER: its xmlns() binding (BINDINGS, the
   xmlns() parts to its left — XPointer xmlns() Scheme), else PREFIX itself
   as a package NAME. A pointer has no reading package, so an unbound prefix
   that the index knows only as a NICKNAME is refused, as XPath refuses an
   undeclared prefix (XPST0081): it names nothing until xmlns() binds it."
  (let ((bound (cdr (assoc prefix bindings :test #'string=))))
    (cond (bound bound)
          ((and *package-index*
                (not (gethash prefix (package-index-names *package-index*)))
                (or (gethash prefix (package-index-nicknames *package-index*))
                    (loop for pairs being the hash-values of (package-index-local *package-index*)
                            thereis (assoc prefix pairs :test #'string=))))
           (fail "~a(): ~a is a nickname, not a package name — bind it, xmlns(~a=<package>), or write the full name"
                 scheme prefix prefix))
          (t prefix))))

(defun %expand-qualifiers (name expand)
  "NAME — a canonical name: p::x, (setf p::x), (:a :b), p::x :k — with each
   package qualifier P (the text before a `::') replaced by (funcall EXPAND
   P). A barred qualifier is passed without its bars; text inside |…| or
   \"…\" is otherwise untouched."
  (let ((n (length name)) (i 0))
    (flet ((qualifier-at-p (e) (and (< (1+ e) n) (char= (char name e) #\:) (char= (char name (1+ e)) #\:))))
      (with-output-to-string (o)
        (loop while (< i n)
              do (let ((c (char name i)))
                   (cond
                     ((member c '(#\| #\"))
                      (let ((e (or (position c name :start (1+ i)) (1- n))))
                        (if (and (char= c #\|) (qualifier-at-p (1+ e)))
                            (write-string (funcall expand (subseq name (1+ i) e)) o)
                            (write-string name o :start i :end (1+ e)))
                        (setf i (1+ e))))
                     ((member c '(#\( #\) #\Space #\:)) (write-char c o) (incf i))
                     (t (let ((e (or (position-if (lambda (ch) (member ch '(#\( #\) #\Space #\| #\" #\:))) name :start i) n)))
                          (if (qualifier-at-p e)
                              (write-string (funcall expand (subseq name i e)) o)
                              (write-string name o :start i :end e))
                          (setf i e))))))))))

(defun %xmlns-binding (body)
  "(PREFIX . PACKAGE) of xmlns(BODY), BODY `prefix=package'."
  (let ((eq (position #\= body)))
    (unless eq (fail "xmlns(~a): expected xmlns(prefix=package)" body))
    (cons (string-downcase (string-trim " " (subseq body 0 eq)))
          (%designator (string-trim " " (subseq body (1+ eq)))))))

(defun %body-items (body)
  "BODY (a scheme's data) read as a sequence of items, lexically."
  (let ((items '()) (pos 0) (n (length body)))
    (loop
      (setf pos (skip-blank body pos))
      (when (>= pos n) (return (nreverse items)))
      (multiple-value-bind (it end) (read-item body pos) (push it items) (setf pos end)))))

(defun %pointer-symbol (item scheme)
  "ITEM from a pointer as a canonical symbol; it must be package-qualified
   (or a keyword, or (setf …)) — a pointer has no in-package to lean on."
  (let ((x (%unprefix item)))
    (when (and (stringp x) (not (position #\: x)))
      (fail "~a(~a): qualify the symbol with its FULL package name (pkg::name)" scheme x))
    (or (canonical-symbol x "") (fail "~a(): not a symbol: ~s" scheme item))))

(defun %line-of (text offset) (1+ (count #\Newline text :end (min offset (length text)))))

(defun find-definition (forms scheme body &key bindings all)
  "The form SCHEME(BODY) identifies among FORMS (from SCAN-FORMS) — the LAST
   one, as the definition in force after the file loads — or NIL. With ALL,
   EVERY form it identifies, in file order: an editor must not take the last
   of several silently (internal record of 2026-11-18, tools/form-address.lisp), a reader may.

   Names compare EXPANDED: a record's qualifiers through its reading
   package's nicknames (%WRITTEN-PACKAGE), the pointer's through BINDINGS —
   ((PREFIX . PACKAGE) …), from xmlns() parts — (%POINTER-PACKAGE). So
   xmlns(f=com.afluentlife.fn)function(f::|dateTime|) finds a definition
   written fn:|dateTime|: neither prefix is compared, as in XPath."
  (let ((items (%body-items body)))
    (flet ((last-match (pred)
             (let ((pred (lambda (f)
                           (funcall pred (if (getf f :name)
                                             (list* :name (%expand-qualifiers (getf f :name)
                                                                              (lambda (p) (%written-package (getf f :pkg) p)))
                                                    f)
                                             f)))))
               (if all (remove-if-not pred forms) (find-if pred forms :from-end t))))
           (want-of (s) (and s (%expand-qualifiers s (lambda (p) (%pointer-package bindings p scheme))))))
      (cond
        ((member scheme '("function" "variable" "type") :test #'string=)
         (let ((want (want-of (%pointer-symbol (first items) scheme))))
           (last-match (lambda (f) (and (equal (getf f :scheme) scheme) (equal (getf f :name) want))))))
        ((string= scheme "package")
         (let ((want (%package-name-of (first items))))
           (last-match (lambda (f) (and (equal (getf f :scheme) "package") (equal (getf f :name) want))))))
        ((string= scheme "method")
         ;; specializers and qualifiers compare by LOCAL name: a source file's
         ;; unqualified `string' may be CL's, which only an image could say
         (let* ((want (want-of (%pointer-symbol (first items) scheme)))
                (quals (loop for x in (rest items) while (stringp x) collect (%local x)))
                (specs (find-if #'listp (rest items)))
                (want-specs (mapcar #'%specializer-key specs)))
           (last-match (lambda (f) (and (equal (getf f :scheme) "method") (equal (getf f :name) want)
                                        (equal (getf f :qualifiers) quals)
                                        (equal (getf f :specializers) want-specs))))))
        ((string= scheme "form")
         (let ((first-item (first items)))
           (if (and (stringp first-item) (every #'digit-char-p first-item))
               (let ((f (nth (parse-integer first-item) (remove-if (lambda (f) (getf f :scheme)) forms))))
                 (if (and all f) (list f) f))
               (let* ((head (%local first-item))
                      ;; every part after the head: the name, and for a
                      ;; *DEFINER-IDENTITY-KEYWORDS* definer its identity
                      ;; keyword's value — form(define-validation-rule
                      ;; :xtse0010 :content-model)
                      (want (if (member head '("in-package" "defpackage") :test #'string=)
                                (%package-name-of (second items))
                                (want-of (format nil "~{~a~^ ~}"
                                                 (mapcar (lambda (x) (canonical-symbol x "")) (rest items)))))))
                 (last-match (lambda (f) (and (equal (getf f :head) head) (equal (getf f :name) want))))))))))))

(defun canonical-pointer (repo commit path pointer &key forms (index nil index-p))
  "POINTER — as PATH WRITES it at COMMIT (FORM-POINTERS, a citation
   document's site: `function(fn::|dateTime|)') — with each package
   qualifier expanded to the package's NAME in PATH's scope, the form
   RESOLVE accepts with no xmlns() binding
   (`function(com.afluentlife.fn::|dateTime|)'). POINTER itself when it
   names no named definition (form(n)), or nothing in it is a nickname.
   FORMS: PATH's SCAN-DEFINITIONS, and INDEX: its PACKAGE-INDEX, when the
   caller has them — one scan and one index for a file's many pointers (the
   WORKTREE's index is not memoised)."
  (let* ((commit (canonical-commit repo commit))
         (open (position #\( pointer))
         (f (and open (char= (char pointer (1- (length pointer))) #\))
                 (let ((*package-index* nil))
                   (find-definition (or forms (scan-definitions (file-text repo commit path)))
                                    (subseq pointer 0 open)
                                    (subseq pointer (1+ open) (1- (length pointer))))))))
    (if (and f (getf f :name))
        (let ((*package-index* (if index-p index (package-index repo commit path))))
          (or (%record-pointer
               (list* :name (%expand-qualifiers (getf f :name) (lambda (p) (%written-package (getf f :pkg) p))) f))
              pointer))
        pointer)))

(defun canonicaliser (repo commit)
  "A function (PATH POINTER) -> CANONICAL-POINTER of POINTER in PATH, for
   many pointers of REPO at COMMIT (a full SHA, a ref, or WORKTREE) — the
   API a caller canonicalising a whole graph uses instead of rev-uri's
   internals.

   It OWNS the memos those internals need, for its own lifetime: each
   file's SCAN-DEFINITIONS, the related-links table, the commit's file
   texts, and one PACKAGE-INDEX per SCOPE (the index is keyed by its scoped
   file list, so files that share a scope share an index). Asked of
   CANONICAL-POINTER per pointer, the literate session's citation graph
   took 26.4 s against 1.4 s without it (2026-10-04): ~110 ms of index per
   pointer, the WORKTREE's index never memoised. Shared per scope through
   the internals it took 5.3 s; this is that, behind one name.

   The WORKTREE is read as it stands at each first read and then held:
   make one canonicaliser per REQUEST and drop it, never keep one across
   edits to the tree. A commit is immutable, so for a commit holding on to
   it is safe as well as cheap."
  (let ((commit (canonical-commit repo commit))
        (index-memo (make-hash-table :test 'equal))
        (reltable-memo (make-hash-table :test 'equal))
        (text-memo (make-hash-table :test 'equal))
        (forms-memo (make-hash-table :test 'equal)))
    (lambda (path pointer)
      ;; a pointer with no scheme data (form(n), a bare name) needs neither
      ;; a scan nor an index: CANONICAL-POINTER answers it as written
      (if (not (position #\( pointer))
          pointer
          (let ((*memoise-worktree* t)
                (*package-index-memo* index-memo)
                (*reltable-memo* reltable-memo)
                (*file-text-memo* text-memo))
            (canonical-pointer repo commit path pointer
                               :forms (or (gethash path forms-memo)
                                          (setf (gethash path forms-memo)
                                                (scan-definitions (file-text repo commit path))))
                               :index (package-index repo commit path)))))))

(defun encode-pointer (pointer &key digest)
  "POINTER — a CANONICAL revision-URI pointer, `function(com.afluentlife.fn::|dateTime|)'
   — as a TYPED ID: an NCName (so an xml:id, ID-typed with no DTD, and a
   naive #id pointer addresses it — XPointer Framework §3.2, XInclude, rev:)
   that DECODE-POINTER reverses exactly. [A-Za-z0-9.-] is kept; every other
   character is written _<decimal codepoint>_ — decimal, not hex, so pure
   XPath encodes and decodes it too (tools/typed-id/typed-id.sch does).
   function(script-pins::*exempt*) → function_40_script-pins_58__58__42_exempt_42__41_.
   DIGEST names one VERSION of the definition: the id of
   `<pointer>@<digest>', encoded the same way (the @ is _64_).
   Measured 2026-10-03 over src/ tools/ test/: 12,872 pointers round-trip,
   none collide, the longest is 142 characters."
  (with-output-to-string (o)
    (loop for c across (if digest (format nil "~a@~a" pointer digest) pointer)
          do (if (or (char<= #\A c #\Z) (char<= #\a c #\z) (char<= #\0 c #\9) (char= c #\.) (char= c #\-))
                 (write-char c o)
                 (format o "_~d_" (char-code c))))))

(defun decode-pointer (id)
  "(values POINTER DIGEST) of a typed ID (ENCODE-POINTER's), DIGEST NIL for a
   definition's bare id. Signals REV-ERROR for a string that is not one: a
   stray `_' that opens no escape, or a decoded text that is not
   `scheme(…)'."
  (let ((text (with-output-to-string (o)
                (let ((i 0) (n (length id)))
                  (loop while (< i n)
                        do (let ((c (char id i)))
                             (if (char= c #\_)
                                 (let ((end (position #\_ id :start (1+ i))))
                                   (unless (and end (> end (1+ i)) (every #'digit-char-p (subseq id (1+ i) end)))
                                     (fail "~a: not a typed id (a `_' at ~d opens no escape)" id i))
                                   (write-char (code-char (parse-integer id :start (1+ i) :end end)) o)
                                   (setf i (1+ end)))
                                 (progn (write-char c o) (incf i)))))))))
    (let* ((close (position #\) text :from-end t))
           (at (and close (position #\@ text :start close))))
      (unless (and close (position #\( text) (< (position #\( text) close)
                   (member (subseq text 0 (position #\( text))
                           '("function" "variable" "type" "method" "package" "form" "local") :test #'string=))
        (fail "~a: decodes to ~s, not a typed pointer" id text))
      (values (subseq text 0 (1+ close)) (and at (subseq text (1+ at)))))))

(defun %lines (text body)
  "(values SUBSTRING A B) for lines(A-B) / lines(A), 1-based inclusive."
  (let* ((dash (position #\- body))
         (a (ignore-errors (parse-integer body :end dash)))
         (b (if dash (ignore-errors (parse-integer body :start (1+ dash))) a))
         (total (1+ (count #\Newline text))))
    (unless (and a b (<= 1 a b)) (fail "lines(~a): expected A-B with 1 <= A <= B" body))
    (when (> a total) (return-from %lines nil))
    (let* ((b (min b total))
           (start (if (= a 1) 0 (1+ (loop with p = -1 repeat (1- a) do (setf p (position #\Newline text :start (1+ p))) finally (return p)))))
           (end (or (loop with p = -1 repeat b do (setf p (position #\Newline text :start (1+ p))) while p finally (return p)) (length text))))
      (values (subseq text start end) a b))))

(defun %scheme-data (s)
  "S escaped for an XPointer scheme's data: ^ doubled, and a parenthesis
   escaped when the whole is not balanced."
  (let* ((s (with-output-to-string (o) (loop for c across s do (when (char= c #\^) (write-char #\^ o)) (write-char c o))))
         (balanced (loop with d = 0 for c across s
                         do (case c (#\( (incf d)) (#\) (decf d)))
                         when (minusp d) return nil finally (return (zerop d)))))
    (if balanced s
        (with-output-to-string (o) (loop for c across s do (when (member c '(#\( #\))) (write-char #\^ o)) (write-char c o))))))

(defun %record-pointer (f)
  "The pointer of a NAMED record F (from SCAN-FORMS or SCAN-DEFINITIONS):
   function(p::f), method(p::m :q (s t)), form(head name), … — NIL for an
   anonymous record, whose pointer is its ordinal (FORM-POINTERS)."
  (let ((scheme (getf f :scheme)) (name (getf f :name)))
    (cond
      ((null scheme) nil)
      ((string= scheme "method")
       (format nil "method(~a~{ :~a~} (~{~a~^ ~}))" (%scheme-data name)
               (getf f :qualifiers) (getf f :specializers)))
      ((string= scheme "form") (format nil "form(~a ~a)" (getf f :head) (%scheme-data name)))
      (t (format nil "~a(~a)" scheme (%scheme-data name))))))

(defun form-pointers (text)
  "The pointer of every top-level form of TEXT, in order — the identity
   FIND-DEFINITION resolves back to that form: function(p::f),
   variable(p::*v*), type(p::c), method(p::m :q (s t)), package(p),
   form(head name) for any other named definer (in-package included), and
   form(n) for the n-th anonymous form."
  (let ((anon -1))
    (mapcar (lambda (f) (or (%record-pointer f) (format nil "form(~d)" (incf anon))))
            (scan-forms text))))

;;; ---------------------------------------------------------------------------
;;; Resolution

(defparameter *lisp-schemes* '("function" "method" "variable" "type" "package" "form"))
(defparameter *xml-types* '("xml" "xsl" "xslt" "xhtml" "sch" "xsd" "rng" "svg"))

(defun %parts (fragment)
  (let ((p (handler-case (xp:parse-pointer fragment)
             (error (e) (fail "bad pointer ~s: ~a" fragment e)))))
    (when (eq (first p) :shorthand)
      (return-from %parts (list (cons "shorthand" (second p)))))
    (mapcar (lambda (part) (let ((s (xp:pointer-scheme part)))
                             (cons (if (car s) (format nil "~a:~a" (car s) (cdr s)) (cdr s)) (xp:pointer-body part))))
            (second p))))

(defun %url (repo commit path lines)
  (let ((up (and (not (eq commit :worktree)) (getf (corpus-entry repo) :upstream))))
    (and up (format nil "~a/blob/~a/~a~@[#L~a~]~@[-L~a~]" up commit path (first lines) (second lines)))))

(defun %list-spans (text pos)
  "The (START . END) of each element of the list whose `(' is at POS in
   TEXT — positions, so a nested form's TEXT can be had, lexically."
  (let ((i (1+ pos)) (n (length text)) (out '()))
    (loop
      (setf i (skip-blank text i))
      (when (or (>= i n) (char= (char text i) #\))) (return (nreverse out)))
      (let ((end (nth-value 1 (read-item text i))))
        (push (cons i end) out)
        (setf i end)))))

(defun %local-span (text start name)
  "(START . END) of the first local function NAME — a binding of a labels,
   flet or macrolet — inside the form at START of TEXT, depth first; NIL
   when there is none. Names compare as symbol names do, case-insensitively;
   a local function has no package of its own to compare."
  (labels ((head (span) (let ((it (read-item text (car span)))) (and (consp it) (stringp (first it)) (first it))))
           (walk (pos)
             (when (and (< pos (length text)) (char= (char text pos) #\())
               (let* ((kids (%list-spans text pos))
                      (h (and kids (let ((it (read-item text (car (first kids))))) (and (stringp it) it)))))
                 (when (and h (member h '("labels" "flet" "macrolet") :test #'string-equal) (second kids)
                            (char= (char text (car (second kids))) #\())
                   (dolist (b (%list-spans text (car (second kids))))
                     (let ((bn (head b)))
                       (when (and bn (string-equal bn name)) (return-from %local-span b)))))
                 (dolist (k kids) (walk (car k)))))))
    (walk start)
    nil))

(defun %lisp-part (text parts &key (lisp-p t))
  "The first of PARTS (from %PARTS) that identifies something in TEXT, left
   to right (XPointer Framework §3.3): lines(), or — when LISP-P — a
   definition by namespace scheme. (values TARGET PART FIRST-LINE
   LAST-LINE), or NIL."
  ;; SCAN-DEFINITIONS: a definition inside a top-level eval-when resolves too
  (let ((forms (and lisp-p (scan-definitions text))) (bindings '()))
    (dolist (p parts)
      (destructuring-bind (scheme . body) p
        (cond
          ;; xmlns(p=package): binds P for the parts to its RIGHT (XPointer
          ;; xmlns() Scheme §3) and identifies nothing itself
          ((string= scheme "xmlns") (push (%xmlns-binding body) bindings))
          ((string= scheme "lines")
           (multiple-value-bind (s a b) (%lines text body)
             (when s (return (values s (format nil "lines(~a)" body) a b)))))
          ;; local(p::outer name): a labels / flet / macrolet function inside
          ;; a definition — what a definition MOVED FROM when it was
          ;; extracted (see %MOVED-FROM).
          ((and (string= scheme "local") forms)
           (let* ((sp (position #\Space (string-trim " " body) :from-end t))
                  (outer (and sp (find-definition forms "function" (subseq (string-trim " " body) 0 sp) :bindings bindings)))
                  (span (and outer (%local-span text (getf outer :start) (subseq (string-trim " " body) (1+ sp))))))
             (when span
               (return (values (subseq text (car span) (cdr span)) (format nil "local(~a)" body)
                               (%line-of text (car span)) (%line-of text (1- (cdr span))))))))
          ((member scheme *lisp-schemes* :test #'string=)
           (let ((f (and forms (find-definition forms scheme body :bindings bindings))))
             (when f
               (return (values (subseq text (getf f :start) (getf f :end)) (format nil "~a(~a)" scheme body)
                               (%line-of text (getf f :start)) (%line-of text (1- (getf f :end)))))))))))))

(defun resolve (uri)
  "(values TARGET INFO). TARGET is the file's text, the text of the form or
   lines the pointer identifies, or — for an XML pointer — the node. INFO:
   :repo :commit (full SHA or :worktree) :path :part (the pointer part that
   identified it) :lines (A B) :url (the shareable form, when the repo has
   an upstream). Signals REV-ERROR."
  (let* ((r (parse-rev-uri uri))
         (repo (rev-repo r)) (path (rev-path r))
         (commit (canonical-commit repo (rev-commit r)))
         (text (file-text repo commit path))
         (info (list :repo repo :commit commit :path path)))
    (unless (rev-fragment r)
      (return-from resolve (values text (append info (list :url (%url repo commit path nil))))))
    (let ((parts (%parts (rev-fragment r)))
          (type (string-downcase (or (pathname-type path) ""))))
      (when (and (eq commit :worktree) (assoc "lines" parts :test #'string=))
        (fail "lines() needs a pinned commit: the working tree moves (use a definition's identity)"))
      (flet ((done (target part a b)
               (return-from resolve
                 (values target (append info (list :part part :lines (and a (list a b))
                                                   :url (%url repo commit path (and a (list a b)))))))))
        ;; XML: the engine's XPointer resolver takes the non-lines() parts
        (when (member type *xml-types* :test #'string=)
          (let ((xml-parts (remove "lines" parts :key #'car :test #'string=)))
            (when xml-parts
              (let ((node (handler-case
                              ;; a SHORTHAND pointer is the bare name, not a
                              ;; scheme: written `shorthand(id)' it was an
                              ;; unknown scheme, skipped — #id never resolved
                              ;; through rev: (found 2026-10-03, literate links)
                              (xp:resolve-pointer-string
                               (if (string= (car (first xml-parts)) "shorthand")
                                   (cdr (first xml-parts))
                                   (format nil "~{~a~}" (mapcar (lambda (p) (format nil "~a(~a)" (car p)
                                                                                    (%escape (cdr p))))
                                                                xml-parts)))
                               (dom:parse-xml (coerce text '(simple-array character (*)))))
                            (xp:xpointer-unresolved () nil))))
                (when node (done node (format nil "~{~a~}" (mapcar (lambda (p) (format nil "~a(~a)" (car p) (cdr p))) xml-parts)) nil nil))))))
        (let* ((lisp-p (not (member type *xml-types* :test #'string=)))
               ;; names compare expanded, against THIS commit's packages —
               ;; those in this file's scope, when the commit's table has one
               (*package-index* (and lisp-p (package-index repo commit path))))
          (multiple-value-bind (target part a b) (%lisp-part text parts :lisp-p lisp-p)
            (when target (done target part a b))))
        (fail "no part of #~a identifies anything in ~a@~a/~a" (rev-fragment r) repo
              (if (eq commit :worktree) "WORKTREE" (subseq commit 0 12)) path)))))

(defun lisp-text-fragment (text fragment)
  "The text/x-lisp FRAGMENT interpreter (FN:REGISTER-TEXT-FRAGMENT-
   INTERPRETER): the part of TEXT — Lisp source — that FRAGMENT, a
   revision-URI pointer, identifies: a definition by namespace scheme or
   lines(). What an XInclude 1.1 fragid means under parse=\"text/x-lisp\"
   — §3.1 leaves a media type's fragid to the implementation — so the
   engine's XInclude resolves a literate pin with the same scanner rev:
   URIs use. Signals FN:TEXT-FRAGMENT-SYNTAX-ERROR for a pointer that does
   not parse, FN:TEXT-FRAGMENT-UNRESOLVED for one identifying nothing."
  (let ((parts (handler-case (%parts fragment)
                 (rev-error (e)
                   (error 'cl-xml-vocabularies/fn:text-fragment-syntax-error
                          :media-type "text/x-lisp" :fragment fragment :message (princ-to-string e))))))
    (or (%lisp-part text parts)
        (error 'cl-xml-vocabularies/fn:text-fragment-unresolved
               :media-type "text/x-lisp" :fragment fragment
               :message "no part of the pointer identifies anything in this text"))))

(cl-xml-vocabularies/fn:register-text-fragment-interpreter "text/x-lisp" #'lisp-text-fragment)

(defun %escape (body)
  "BODY re-escaped for an XPointer scheme's data (^ before ^ and unbalanced parens)."
  (with-output-to-string (o)
    (loop for c across body do (when (char= c #\^) (write-char #\^ o)) (write-char c o))))

;;; ---------------------------------------------------------------------------
;;; fn:doc, fn:unparsed-text and their kin: the rev: scheme handler
;;;
;;; One more handler in src/fn/uri-schemes.lisp's protocol (file:, zip:,
;;; http(s): are the others), registered when this system loads — the
;;; engine core never depends on it. fn:doc must return a DOCUMENT node, so
;;; a pointer has no place there (FODC0005); fn:unparsed-text is where it
;;; earns its keep: `unparsed-text("rev:…/f.lisp#function(p::x)")' is that
;;; definition's text at that commit. A relative reference inside a rev:
;;; document resolves against its rev: base by RFC 3986, so it stays at the
;;; same commit.

(defclass rev-scheme-handler (cl-xml-vocabularies/fn:uri-scheme-handler) ()
  (:documentation "Resolves rev:<repo>@<commit>/<path>[#<pointer>] (RESOLVE)."))

(defun %retrieve (uri code)
  "RESOLVE's target for URI, or err:CODE naming why it cannot be had."
  (handler-case (resolve uri)
    (rev-error (e) (error "err:~a — ~a: ~a" code uri (rev-error-message e)))))

(defmethod cl-xml-vocabularies/fn:handle-resource ((h rev-scheme-handler) uri)
  (let ((target (%retrieve uri "FOUT1170")))
    (unless (stringp target)
      (error "err:FOUT1170 — ~a: an XML pointer identifies a node, not text (fn:doc the file instead)" uri))
    (cl-xml-vocabularies/fn:make-resource (sb-ext:string-to-octets target :external-format :utf-8)
                                          :uri uri :charset "utf-8")))

(defmethod cl-xml-vocabularies/fn::handle-unparsed-text ((h rev-scheme-handler) uri encoding)
  (declare (ignore encoding))
  (let ((target (%retrieve uri "FOUT1170"))) (and (stringp target) target)))

(defmethod cl-xml-vocabularies/fn::handle-doc ((h rev-scheme-handler) uri)
  (when (position #\# uri)
    (error "err:FODC0005 — fn:doc(~a): a document URI takes no fragment; fn:unparsed-text returns what a pointer names" uri))
  (let ((doc (dom:parse-xml (coerce (%retrieve uri "FODC0002") '(simple-array character (*))))))
    (setf (dom:base-uri doc) uri)
    doc))

(defmethod cl-xml-vocabularies/fn::handle-doc-available ((h rev-scheme-handler) uri)
  (and (not (position #\# uri))
       (handler-case (progn (resolve uri) t) (rev-error () nil))))

(cl-xml-vocabularies/fn:register-uri-scheme-handler "rev" (make-instance 'rev-scheme-handler))

;;; ---------------------------------------------------------------------------
;;; A definition's history: following its identity back through the commits
;;;
;;; Old code tends to be stable code; what that needs is the date the
;;; DEFINITION last changed — not the file, and not the lines (git blame /
;;; log -L move with every edit above). Walk the commits that touched the
;;; file, newest first along the first parent (a merge does not interleave a
;;; branch's history) and across renames; resolve the same pointer at each;
;;; where a version differs from the one before it, that commit changed it.

;;; MEMOISED BY BLOB. A blob id names CONTENT, so what a blob's definitions
;;; are — each pointer with an md5 of its text and of its tokens — is
;;; computed once and kept: in memory, and on disk under the cache root in a
;;; directory named by SCANNER-KEY, a hash of the text of the scanner's own
;;; definitions (resolved through this module). Editing the scanner moves the
;;; key, so its stale answers are never read; editing anything else does not.
;;; One `git log --raw' per file then yields every commit's blob id, and a
;;; warm history is one git call per file plus cache reads.

(defparameter +scanner-definitions+
  '("function(rev-uri::skip-blank)" "function(rev-uri::%operand)" "function(rev-uri::%item)"
    "function(rev-uri::read-item)" "function(rev-uri::%unprefix)" "function(rev-uri::%local)"
    "function(rev-uri::%package-of)" "function(rev-uri::canonical-symbol)" "function(rev-uri::%package-name-of)" "function(rev-uri::%specializer-key)"
    "variable(rev-uri::*definer-identity-keywords*)" "function(rev-uri::%identity-parts)"
    "variable(rev-uri::*namespaces*)" "function(rev-uri::%specializers)" "function(rev-uri::%form-record)"
    "function(rev-uri::scan-forms)" "function(rev-uri::%scheme-data)" "function(rev-uri::form-pointers)"
    "function(rev-uri::%tokens)" "function(rev-uri::%blob-definitions-of-text)"
    "function(rev-uri::%moved-from)"
    ;; and what a cached history CONTAINS once moves are followed
    "function(rev-uri::%follow-moves)" "function(rev-uri::%local-history)"
    "function(rev-uri::%local-span)" "function(rev-uri::%list-spans)" "function(rev-uri::%history)")
  "The definitions whose text decides what a blob's definitions ARE.")

(defparameter *source-file* #.(or *compile-file-truename* *load-truename*))
(defvar *scanner-key* nil)
(defvar *history-cache* t
  "T: memoise on disk under the cache root as well as in memory; a directory
   pathname: on disk there; NIL: in memory only.")
(defvar *blob-memo* (make-hash-table :test 'equal))

(defun %md5 (string)
  (format nil "~(~{~2,'0x~}~)" (coerce (sb-md5:md5sum-string string :external-format :utf-8) 'list)))

(defun scanner-key (&optional (text (uiop:read-file-string *source-file*)))
  "The md5 of the scanner definitions' text in TEXT (this file by default)."
  (let ((forms (scan-forms text)))
    (%md5 (format nil "~{~a~^~%~}"
                  (mapcar (lambda (ptr)
                            (let* ((open (position #\( ptr))
                                   (f (find-definition forms (subseq ptr 0 open) (subseq ptr (1+ open) (1- (length ptr))))))
                              (unless f (error "rev-uri: scanner definition ~a not found" ptr))
                              (subseq text (getf f :start) (getf f :end))))
                          +scanner-definitions+)))))

(defun %history-cache-dir ()
  (when (pathnamep *history-cache*)
    (return-from %history-cache-dir
      (merge-pathnames (format nil "~a/" (or *scanner-key* (setf *scanner-key* (scanner-key))))
                       (uiop:ensure-directory-pathname *history-cache*))))
  (let ((xdg (or (uiop:getenv "XDG_CACHE_HOME") (namestring (merge-pathnames ".cache/" (user-homedir-pathname))))))
    (uiop:ensure-directory-pathname
     (format nil "~a/cl-xml-vocabularies/rev-uri/~a" (string-right-trim "/" xdg) (or *scanner-key* (setf *scanner-key* (scanner-key)))))))

(defun %moved-from (definition-text)
  "The revision URI a definition declares it was MOVED FROM, or NIL: a line
   `MOVED-FROM rev:…' in one of its string literals (its docstring, in
   practice), the URI running to the end of that line. Read from the token
   tree, so a comment that mentions the marker is not a declaration.

   An extraction moves code to a new identity, and a definition's history
   starts at its identity's birth — so every refactor that extracts code
   reset its age and churn to zero (narrative clause-churn-2026-10: the DOM
   scanner's DTD split stranded at least 13 edits). The moved definition
   says where it came from; DEFINITION-HISTORY follows the link. A
   declaration, not a guess by similarity: references are identities."
  (labels ((walk (x)
             (cond ((and (consp x) (eq (first x) :string))
                    (let ((i (search "MOVED-FROM rev:" (second x))))
                      (when i
                        (let* ((s (subseq (second x) (+ i 11)))
                               (end (or (position #\Newline s) (length s))))
                          (return-from %moved-from (string-trim '(#\Space #\Tab) (subseq s 0 end)))))))
                   ((and (consp x) (eq (first x) :prefixed)) (walk (third x)))
                   ((and (consp x) (not (keywordp (first x)))) (mapc #'walk x)))))
    (walk (%tokens definition-text))
    nil))

(defun %blob-definitions-of-text (text)
  "((POINTER TEXT-MD5 TOKENS-MD5 MOVED-FROM) …) for the top-level forms of
   TEXT; MOVED-FROM is %MOVED-FROM's answer, or NIL."
  (with-standard-io-syntax
    (let ((*print-readably* nil))
      (loop for f in (scan-forms text) for ptr in (form-pointers text)
            collect (let ((def (subseq text (getf f :start) (getf f :end))))
                      (list ptr (%md5 def) (%md5 (prin1-to-string (%tokens def))) (%moved-from def)))))))

(defun %blob-definitions (clone oid)
  "The definitions of blob OID (memoised; NIL for the null blob of a deletion)."
  (cond
    ((every (lambda (c) (char= c #\0)) oid) nil)
    ((gethash oid *blob-memo*))
    (t (let* ((file (and *history-cache* (merge-pathnames (format nil "~a/~a.sexp" (subseq oid 0 2) oid) (%history-cache-dir))))
              (cached (and file (probe-file file)
                           (ignore-errors (with-open-file (in file) (with-standard-io-syntax (let ((*read-eval* nil)) (read in))))))))
         (setf (gethash oid *blob-memo*)
               (or (and (consp cached) (eq (first cached) :blob) (equal (second cached) oid) (third cached))
                   (let ((defs (%blob-definitions-of-text (git clone "cat-file" "blob" oid))))
                     (when file
                       (ensure-directories-exist file)
                       (let ((tmp (make-pathname :type (format nil "tmp~36r" (random (expt 36 6))) :defaults file)))
                         (with-open-file (o tmp :direction :output :if-exists :supersede)
                           (with-standard-io-syntax (let ((*print-readably* nil)) (prin1 (list :blob oid defs) o))))
                         (rename-file tmp file)))
                     defs)))))))

(defun %file-log (clone commit path)
  "((SHA DATE SUBJECT PATH BLOB) …), newest first: the commits up to COMMIT
   that touched PATH, along the first parent, following renames — PATH the
   file's name and BLOB its content id in each."
  ;; --diff-merges=first-parent: a change that arrived through a MERGE is the
  ;; merge's change on the first-parent line (implied by --first-parent in git
  ;; >= 2.31; stated so it does not depend on that — both hosts, 2026-10-01,
  ;; print the merge's raw line either way)
  (let ((out (git clone "log" "--first-parent" "--diff-merges=first-parent" "--follow" "--raw" "--no-abbrev"
                  (format nil "--format=~cH%H%x09%ct%x09%s" (code-char 1)) commit "--" path)))
    (loop for chunk in (uiop:split-string out :separator (string (code-char 1)))
          for lines = (remove "" (uiop:split-string chunk :separator (string #\Newline)) :test #'string=)
          for raw = (find-if (lambda (l) (and (plusp (length l)) (char= (char l 0) #\:))) lines)
          when (and lines raw (> (length (first lines)) 1) (char= (char (first lines) 0) #\H))
            collect (destructuring-bind (sha date &optional (subject ""))
                        (uiop:split-string (subseq (first lines) 1) :separator (string #\Tab))
                      (let* ((fields (uiop:split-string raw :separator (string #\Tab)))
                             (meta (remove "" (uiop:split-string (first fields) :separator " ") :test #'string=)))
                        (list sha (parse-integer date) subject (car (last fields)) (fourth meta)))))))

(defun %tokens (text)
  "TEXT as its token tree: comments and whitespace gone, everything else kept."
  (nth-value 0 (read-item text 0)))

(defun %epoch () (encode-universal-time 0 0 0 1 1 1970 0))

(defun %history (versions compare complete)
  "VERSIONS of one definition, newest first (:commit :date :subject :path
   :text :tokens — md5s), back to its first absence or the walk's end."
  (flet ((key (v) (getf v (if (eq compare :tokens) :tokens :text))))
    (let* ((changes (loop for (v older) on versions
                          when (or (null older) (not (equal (key v) (key older))))
                            collect (append (list :commit (getf v :commit) :date (getf v :date)
                                                  :subject (getf v :subject) :path (getf v :path)
                                                  :event (if older :changed (if complete :born :oldest-seen)))
                                            ;; a birth that is a MOVE (%MOVED-FROM) — declared
                                            ;; in ANY version, newest first: a move annotated
                                            ;; after the fact is still a fact about the birth
                                            (let ((from (some (lambda (x) (getf x :moved-from)) versions)))
                                              (and (null older) complete from (list :moved-from from))))))
           (last-change (first changes)))
      (list :compare compare :history changes :changes (length changes)
            :last-change last-change :born (car (last changes)) :complete complete
            :age-days (floor (- (- (get-universal-time) (%epoch)) (getf last-change :date)) 86400)))))

(defun %uri-parts (uri)
  "(values REPO PATH COMMIT CLONE POINTER-PARTS) for a history request."
  (let* ((r (parse-rev-uri uri)) (repo (rev-repo r))
         (commit (canonical-commit repo (rev-commit r)))
         (clone (repo-clone repo)))
    (when (eq commit :worktree) (fail "history needs a commit, not WORKTREE"))
    (unless clone (fail "~a: history needs a local clone" repo))
    (values repo (rev-path r) commit clone (and (rev-fragment r) (%parts (rev-fragment r))))))

(defun %histories (clone commit path pointers compare limit)
  "POINTER -> history plist, for POINTERS (every definition of PATH at COMMIT
   when :ALL), from one walk of PATH's log and the blob memo."
  (let ((table (make-hash-table :test 'equal)) (gone (make-hash-table :test 'equal))
        (order nil) (complete t))
    (loop for (sha date subject p oid) in (%file-log clone commit path) for i from 0
          do (when (and limit (>= i limit)) (setf complete nil) (return))
             (let ((here (make-hash-table :test 'equal)))
               (dolist (d (%blob-definitions clone oid)) (setf (gethash (first d) here) d))
               (unless order
                 (setf order (if (eq pointers :all)
                                 (loop for d in (%blob-definitions clone oid)
                                       unless (eql 0 (search "form(" (first d))) collect (first d))
                                 pointers)))
               (dolist (ptr order)
                 (unless (gethash ptr gone)
                   (let ((d (gethash ptr here)))
                     (if d
                         (push (list :commit sha :date date :subject subject :path p :text (second d) :tokens (third d)
                                     :moved-from (fourth d))
                               (gethash ptr table))
                         (setf (gethash ptr gone) t)))))
               (unless (some (lambda (ptr) (not (gethash ptr gone))) order) (return))))
    (let ((out (make-hash-table :test 'equal)))
      (dolist (ptr order out)
        (let ((versions (nreverse (gethash ptr table))))
          (when versions
            (setf (gethash ptr out) (%history versions compare (or complete (gethash ptr gone))))))))))

(defun %local-history (repo path commit clone body compare)
  "The history plist of local(BODY) — a local function NAME inside the
   definition SYM, BODY being `SYM NAME' — as of COMMIT. A local function
   changes only when its outer definition does, so the outer's versions
   are a superset of its own: resolve the local at each, and stop at the
   first where it is absent (before its birth)."
  (let* ((sp (position #\Space (string-trim " " body) :from-end t))
         (outer (format nil "function(~a)" (subseq (string-trim " " body) 0 (or sp 0))))
         (oh (gethash outer (%histories clone commit path (list outer) compare nil)))
         (versions '()) (complete (and oh (getf oh :complete))))
    (unless oh (fail "local(~a): ~a identifies nothing in ~a@~a/~a" body outer repo (subseq commit 0 12) path))
    (dolist (e (getf oh :history))
      (let ((text (handler-case (resolve (format nil "rev:~a@~a/~a#local(~a)" repo (getf e :commit) (getf e :path) body))
                    (rev-error () nil))))
        (unless (stringp text) (setf complete t) (return))
        (with-standard-io-syntax
          (let ((*print-readably* nil))
            (push (list :commit (getf e :commit) :date (getf e :date) :subject (getf e :subject) :path (getf e :path)
                        :text (%md5 text) :tokens (%md5 (prin1-to-string (%tokens text))) :moved-from (%moved-from text))
                  versions)))))
    (unless versions (fail "local(~a) identifies nothing in ~a@~a/~a" body repo (subseq commit 0 12) path))
    (%history (nreverse versions) compare complete)))

(defparameter *move-depth-limit* 16
  "How many declared moves DEFINITION-HISTORY follows from one definition: a
   bound, so a link that points back at its own descendant ends.")

(defun %follow-moves (h compare &optional (depth 0))
  "H, its history continued through a declared move: when its birth carries
   :MOVED-FROM (a revision URI — %MOVED-FROM), the birth becomes a :MOVED
   event and the source's own history follows it, itself followed in turn.
   :CHANGES, :BORN and :COMPLETE then describe the code, not the identity;
   :LAST-CHANGE is untouched. A link that cannot be resolved leaves H as it
   was and says so under :MOVE-UNRESOLVED."
  (let* ((born (getf h :born)) (from (getf born :moved-from)))
    (if (or (null from) (not (eq (getf born :event) :born)) (>= depth *move-depth-limit*))
        h
        (let ((prior (handler-case (%pointer-history from compare (1+ depth))
                       (rev-error (e) (return-from %follow-moves
                                        (append (list :move-unresolved (rev-error-message e)) h))))))
          (let* ((moved (let ((b (copy-list born))) (setf (getf b :event) :moved) b))
                 (events (append (butlast (getf h :history)) (list moved) (getf prior :history)))
                 (out (copy-list h)))
            (setf (getf out :history) events
                  (getf out :changes) (length events)
                  (getf out :born) (getf prior :born)
                  (getf out :complete) (getf prior :complete))
            out)))))

(defun %written-pointer (repo commit path parts part)
  "PART's pointer as the file at COMMIT WRITES it — the identity the blob
   memo keeps (%BLOB-DEFINITIONS-OF-TEXT records names as written, so the
   memo stays a function of the blob) — when PART, read with the xmlns()
   parts before it and the commit's packages, identifies a named record;
   else NIL. A history then follows the written identity: a later rewrite of
   the prefix itself (fn: to com.afluentlife.fn:) reads as an absence."
  (let* ((text (file-text repo commit path))
         (*package-index* (package-index repo commit path))
         (bindings (loop for p in parts until (eq p part)
                         when (string= (car p) "xmlns") collect (%xmlns-binding (cdr p))))
         (f (find-definition (scan-forms text) (car part) (cdr part) :bindings bindings)))
    (and f (%record-pointer f))))

(defun %pointer-history (uri compare depth &optional limit)
  "The history plist of the definition or local function URI's pointer
   names, its declared moves followed (unless LIMIT stops the walk short)."
  (multiple-value-bind (repo path commit clone parts) (%uri-parts uri)
    (let ((local (find "local" parts :key #'car :test #'string=)))
      (if local
          (%follow-moves (append (list :pointer (format nil "local(~a)" (cdr local)) :repo repo :path path :as-of commit)
                                 (%local-history repo path commit clone (cdr local) compare))
                         compare depth)
          (let* ((part (or (find-if (lambda (p) (member (car p) *lisp-schemes* :test #'string=)) parts)
                           (fail "history needs a definition pointer: function(), variable(), method(), type(), package(), form() or local()")))
                 (ptr (or (%written-pointer repo commit path parts part)
                          (format nil "~a(~a)" (car part) (cdr part))))
                 (h (gethash ptr (%histories clone commit path (list ptr) compare limit))))
            (unless h (fail "~a identifies nothing in ~a@~a/~a" ptr repo (subseq commit 0 12) path))
            (let ((h (append (list :pointer ptr :repo repo :path path :as-of commit) h)))
              (if limit h (%follow-moves h compare depth))))))))

(defun definition-history (uri &key (compare :text) limit)
  "The history of the definition URI's pointer names, as of URI's commit:
   a plist — :pointer :repo :path :as-of :compare, :history (each version
   that CHANGED it, newest first: :commit :date :subject :path :event
   :changed, :born, :moved — a birth that declared where its code came
   from, followed — or :oldest-seen when LIMIT stopped the walk first),
   :last-change and :born, :changes, :age-days (since the last change),
   :complete. COMPARE :text counts any byte; :tokens ignores comments and
   whitespace. Memoised by blob (see SCANNER-KEY).

   The pointer may also be local(SYM NAME), a local function inside a
   definition — what an extracted definition declares it MOVED FROM
   (%MOVED-FROM, %FOLLOW-MOVES)."
  (%pointer-history uri compare 0 limit))

(defvar *ages-memo* (make-hash-table :test 'equal)
  "(REPO PATH LAST-TOUCH COMPARE) -> a file's definition histories.")

(defun %last-touch (clone commit path)
  "The newest first-parent commit up to COMMIT that touched PATH."
  ;; --no-patch: when the last touch is a MERGE, --diff-merges=first-parent
  ;; prints the merge's diff after the hash — 9253 characters, measured
  ;; 2026-10-03, which DEFINITION-AGES then used as a cache key and filename
  (string-trim '(#\Newline)
               (git clone "log" "-1" "--no-patch" "--first-parent" "--diff-merges=first-parent" "--format=%H" commit "--" path)))

(defun %last-touches (clone commit subdir)
  "PATH -> the newest first-parent commit up to COMMIT that touched it, for
   every path under SUBDIR — ONE git call for the whole directory."
  (let ((table (make-hash-table :test 'equal)) (sha nil))
    (dolist (line (uiop:split-string (git clone "log" "--first-parent" "--diff-merges=first-parent" "--name-only"
                                          (format nil "--format=~cH%H" (code-char 1)) commit "--" subdir)
                                     :separator (string #\Newline))
                  table)
      (cond ((and (> (length line) 1) (char= (char line 0) (code-char 1))) (setf sha (subseq line 2)))
            ((plusp (length line)) (unless (gethash line table) (setf (gethash line table) sha)))))))

(defun %ages-file (repo path last compare)
  (merge-pathnames (format nil "ages/~a/~a-~(~a~).sexp" (%md5 (format nil "~a/~a" repo path)) last compare)
                   (%history-cache-dir)))

(defun %as-of-now (h commit)
  "H with :as-of COMMIT and :age-days from its last change's date, now."
  (let ((h (copy-list h)))
    (setf (getf h :as-of) commit
          (getf h :age-days) (floor (- (- (get-universal-time) (%epoch)) (getf (getf h :last-change) :date)) 86400))
    h))

(defun definition-ages (uri &key (compare :text) limit last-touch)
  "Every definition of URI's file (URI has no pointer), each as DEFINITION-
   HISTORY's plist, from ONE walk of the file's history.

   CACHED PER FILE, keyed by the LAST COMMIT THAT TOUCHED IT (LAST-TOUCH, or
   asked of git): history up to URI's commit is history up to the file's
   last change before it, so commits elsewhere leave the entry good. Dates
   are kept, ages recomputed on read. A LIMITed (partial) walk is not
   cached."
  (multiple-value-bind (repo path commit clone) (%uri-parts uri)
    (flet ((compute ()
             (let ((hs (%histories clone commit path :all compare limit)) (out '()))
               ;; declared moves followed (unless LIMITed): an extraction
               ;; keeps the age and churn of the code it moved
               (maphash (lambda (ptr h)
                          (let ((h (append (list :pointer ptr :repo repo :path path :as-of commit) h)))
                            (push (if limit h (%follow-moves h compare)) out)))
                        hs)
               (sort out #'string< :key (lambda (h) (getf h :pointer))))))
      (if limit
          (compute)
          (let* ((last (or last-touch (%last-touch clone commit path)))
                 (key (list repo path last compare))
                 (file (and *history-cache* (%ages-file repo path last compare)))
                 (hit (or (gethash key *ages-memo*)
                          (and file (probe-file file)
                               (let ((v (ignore-errors (with-open-file (in file)
                                                         (with-standard-io-syntax (let ((*read-eval* nil)) (read in)))))))
                                 (and (consp v) (eq (first v) :ages) (equal (second v) key) (third v)))))))
            (unless hit
              (setf hit (compute))
              (when file
                (ensure-directories-exist file)
                (let ((tmp (make-pathname :type (format nil "tmp~36r" (random (expt 36 6))) :defaults file)))
                  (with-open-file (o tmp :direction :output :if-exists :supersede)
                    (with-standard-io-syntax (let ((*print-readably* nil)) (prin1 (list :ages key hit) o))))
                  (rename-file tmp file))))
            (setf (gethash key *ages-memo*) hit)
            (mapcar (lambda (h) (%as-of-now h commit)) hit))))))

(defun history-index (repo commit subdir &key (compare :tokens))
  "(PATH . DEFINITION-AGES) for every .lisp file under SUBDIR at COMMIT: the
   last-touching commits of them all from one git call, then a cache read
   per file that has not changed since its entry was written."
  (let* ((clone (or (repo-clone repo) (fail "~a: no local clone" repo)))
         (sha (canonical-commit repo commit))
         (touches (%last-touches clone sha subdir))
         (files (remove-if-not (lambda (f) (string= (pathname-type f) "lisp"))
                               (uiop:split-string (string-trim '(#\Newline) (git clone "ls-tree" "-r" "--name-only" sha subdir))
                                                  :separator (string #\Newline)))))
    (loop for f in files
          collect (cons f (definition-ages (format nil "rev:~a@~a/~a" repo sha f) :compare compare
                                                                                  :last-touch (gethash f touches))))))

(defun format-history (h &optional (stream t))
  (format stream "~&~a  ~a — ~d change~:p, last ~d day~:p ago~:[ (walk stopped by :limit)~;~]~%"
          (getf h :pointer) (getf h :path) (getf h :changes) (getf h :age-days) (getf h :complete))
  (dolist (c (getf h :history))
    (format stream "  ~a ~a ~(~a~)  ~a~%" (subseq (getf c :commit) 0 8)
            (multiple-value-bind (s m hh d mo y) (decode-universal-time (+ (getf c :date) (encode-universal-time 0 0 0 1 1 1970 0)) 0)
              (declare (ignore s m hh)) (format nil "~d-~2,'0d-~2,'0d" y mo d))
            (getf c :event) (getf c :subject))))
