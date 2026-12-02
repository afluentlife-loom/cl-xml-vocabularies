;;;; tools/sbcl-dependence.lisp — the census of every SBCL-specific name
;;;; src/, tools/ and test/ use, held against the running SBCL (internal record plan-0706,
;;;; decision 1205).
;;;;
;;;; WHY. The release is pinned to SBCL 2.6.9 because the code reaches past
;;;; SBCL's exported extensions into names SBCL does not promise to keep
;;;; (README). Until internal record plan-0706 the only record of which names was the code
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
;;;; one-colon name no longer external FAILS, naming its sites), the census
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

(defpackage #:cl-xml-vocabularies/sbcl-dependence
  (:use #:cl)
  (:export #:scan #:scan-text #:read-census #:regenerate #:render
           #:image-verdicts #:version-verdict #:freshness-verdicts
           #:move-verdicts #:render-verdict #:planted-verdicts
           #:cells #:check #:preflight #:*root*))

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

(defun scan-text (text &key asd (code-strings t))
  "Every use of an SBCL-specific name in the Lisp source TEXT, read as code:
   comments (; and #| |#), strings and character literals are skipped, so
   a name a docstring or a comment mentions is not a use — except a string
   of code for another image (one holding `(sb-' or `#'sb-', with
   CODE-STRINGS), whose names are read there. Each use is a plist (:KIND
   :PACKAGE :NAME :LINE :HEAD :FORM): :KIND :EXTERNAL (written PKG:NAME),
   :INTERNAL (PKG::NAME), :LOOKUP (found at run time, (FIND-SYMBOL \"NAME\"
   \"SB-PKG\") or (SYMBOL-CALL :SB-PKG :NAME)) or :MODULE (a REQUIRE of an
   SB- module; with ASD true, every SB- name a system definition gives,
   :REQUIRE or :DEPENDS-ON). :HEAD and :FORM are the enclosing top-level
   form's operator and name, the site the census records (lines move with
   every edit; a form's name does not)."
  (let ((uses '()) (i 0) (n (length text)) (line 1) (depth 0)
        (head nil) (form nil) (want 0) (recent '()))
    (labels ((peek (k) (and (< (+ i k) n) (char text (+ i k))))
             (advance () (when (char= (char text i) #\Newline) (incf line)) (incf i))
             (emit (kind package name)
               (push (list :kind kind :package package :name name :line line
                           :head head :form form)
                     uses))
             (note-token (kind text)
               ;; the top-level form's head and name
               (when (plusp want)
                 (cond ((not (eq kind :symbol)) (setf want 0))
                       ((= want 2) (setf head (string-downcase text) want 1))
                       (t (setf form (string-downcase text) want 0))))
               (when (eq kind :symbol)
                 (multiple-value-bind (package name internal) (%qualified text)
                   (when package (emit (if internal :internal :external) package name))))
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
                        ;; a string of code for another image (a child
                        ;; SBCL's --eval): its names are read there
                        (when (and code-strings (or (search "(sb-" string) (search "#'sb-" string)))
                          (dolist (u (scan-text string :code-strings nil))
                            (when (member (getf u :kind) '(:internal :external))
                              (emit (getf u :kind) (getf u :package) (getf u :name)))))
                        (note-token :string string))))
                   ((or (char= c #\() (and (char= c #\#) (eql (peek 1) #\()))
                    (when (char= c #\#) (advance))
                    (advance)
                    (note-token :open "(")
                    (when (zerop depth) (setf head nil form nil want 2))
                    (incf depth))
                   ((char= c #\))
                    (advance)
                    (setf depth (max 0 (1- depth)))
                    (note-token :close ")"))
                   ((and (char= c #\#) (member (peek 1) '(#\' #\+ #\- #\. #\p #\P)))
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
                      (note-token :symbol (subseq text start i)))))))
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

(defun scan (&optional (root *root*))
  "Every use SCAN-TEXT finds in the trees under ROOT, each plist with :FILE,
   the file's path relative to ROOT."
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
                                           (scan-text (%read-file file)))))))))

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

(defparameter +hand-fields+ '(:feature :optional :purpose :alternative :pending)
  "The fields of a census entry REGENERATE carries over from the census it
   replaces (or takes from its HAND argument): written by a person, not read
   off the trees or the image.")

(defun remove-pending (plist)
  "PLIST without :PENDING: an entry whose name is used is pending no more."
  (loop for (k v) on plist by #'cddr unless (eq k :pending) append (list k v)))

(defun build-census (uses old &key hand)
  "The census entries for USES (SCAN's), each name's image facts read from
   this image — kept from OLD's entry where the name's feature does not
   hold here — and its hand fields from HAND (an alist KEY to plist) over
   OLD's. A PENDING entry of OLD (a name a plan not yet on this tree will
   use) is kept while no use of it is found."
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
                             (remove-pending hf)))
       (loop for o in old-entries
             when (and (getf o :pending)
                       (not (assoc (entry-key o) (group-uses uses) :test #'string=)))
               collect o)))))

(defun write-census (census file)
  "Write CENSUS to FILE: a header saying what the file is and how it is
   made, then the one plist, an entry a line group."
  (with-open-file (s file :direction :output :if-exists :supersede :external-format :utf-8)
    (with-standard-io-syntax
      (let ((*package* (find-package :keyword)) (*print-case* :downcase)
            (*print-readably* nil) (*print-right-margin* 100))
        (format s ";;;; data/sbcl-dependence.sexp — the census of every SBCL-specific name src/,~%")
        (format s ";;;; tools/ and test/ use (internal record plan-0706, decision 1205), read by tools/sbcl-dependence.lisp~%")
        (format s ";;;; and held against the running SBCL by the dependency-pins label. It is~%")
        (format s ";;;; remade by (cl-xml-vocabularies/sbcl-dependence:regenerate), which keeps each~%")
        (format s ";;;; entry's :feature :optional :purpose :alternative and :pending, and the census's~%")
        (format s ";;;; :moves (each (FROM NAME TO): FROM::NAME moved to the exported TO:NAME); the rest~%")
        (format s ";;;; is read off the trees and the image. docs/sbcl-dependence.md is its rendering.~%")
        (format s "(:sbcl-version ~s~% :platforms ~s~% :platform-notes~% (~{~s~^~%  ~})~% :moves~% (~{~s~^~%  ~})~% :entries~% ("
                (getf census :sbcl-version) (getf census :platforms) (getf census :platform-notes)
                (getf census :moves))
        (loop for (e . more) on (getf census :entries)
              do (format s "(~{~s ~s~^~%   ~})" e)
                 (when more (format s "~%  ")))
        (format s "))~%")))))

;;; ---------------------------------------------------------------- judge

(defun image-verdicts (census)
  "Each census entry against this image: (KEY VERDICT MESSAGE), VERDICT
   :PASS, :FAIL (the package or the name missing; a kind the name had at
   the pin lost; a name the trees write with one colon no longer external
   in its package; a contrib module that does not REQUIRE), :NOTE (the
   name's status or home differs from the pin's, though every use still
   reads; or an :OPTIONAL name or module is missing, which its sites
   survive) or :SKIP (the entry's feature does not hold here: another
   platform's name). A failure names the sites: they are the files that
   will not load."
  ;; the modules first: a contrib's package exists once it is required
  (loop for e in (append (remove-if-not (lambda (e) (getf e :module)) (getf census :entries))
                         (remove-if (lambda (e) (getf e :module)) (getf census :entries)))
        for key = (entry-key e)
        for sites = (format nil "~{~a~^; ~}" (getf e :sites))
        collect
        (cond
          ((not (feature-holds-p (getf e :feature)))
           (list key :skip (format nil "~a is read only under ~a, which does not hold here"
                                   key (%feature-text (getf e :feature)))))
          ((getf e :module)
           (cond ((ignore-errors (require (string-downcase (getf e :module))) t)
                  (list key :pass (format nil "module ~a requires" (getf e :module))))
                 ((getf e :optional)
                  (list key :note (format nil "SBCL has no module ~a; optional at ~a: ~a"
                                          (getf e :module) sites (getf e :optional))))
                 (t (list key :fail (format nil "SBCL has no module ~a, which ~a require" (getf e :module) sites)))))
          (t
           (let* ((facts (image-facts (getf e :package) (getf e :name)))
                  (written (getf e :written)))
             (cond
               ((not (find-package (getf e :package)))
                (list key :fail (format nil "SBCL has no package ~a: ~a, read at ~a, does not resolve"
                                        (getf e :package) key sites)))
               ((and (null facts) (getf e :optional))
                (list key :note (format nil "SBCL ~a has no ~a; optional at ~a: ~a"
                                        (lisp-implementation-version) key sites (getf e :optional))))
               ((null facts)
                (list key :fail (format nil "SBCL ~a has no ~a (~(~{~a~^, ~}~) at the pin ~a), read at ~a"
                                        (lisp-implementation-version) key (getf e :kinds)
                                        (getf census :sbcl-version) sites)))
               ((and (member :external written) (not (eq (getf facts :status) :external)))
                (list key :fail (format nil "~a:~a is no longer external (~(~a~)): a one-colon read fails at ~a"
                                        (getf e :package) (getf e :name) (getf facts :status) sites)))
               ((set-difference (getf e :kinds) (getf facts :kinds))
                (list key :fail (format nil "~a is no longer ~(~{~a~^, ~}~) (now ~(~{~a~^, ~}~)), used as one at ~a"
                                        key (set-difference (getf e :kinds) (getf facts :kinds))
                                        (or (getf facts :kinds) '("only a symbol")) sites)))
               ((or (not (eq (getf facts :status) (getf e :status)))
                    (not (equal (getf facts :home) (getf e :home))))
                (list key :note (format nil "~a is ~(~a~) from ~a here, ~(~a~) from ~a at the pin; every use still reads"
                                        key (getf facts :status) (getf facts :home)
                                        (getf e :status) (getf e :home))))
               (t (list key :pass key))))))))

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

(defun freshness-verdicts (census uses)
  "The census against USES (a fresh SCAN): (KEY VERDICT MESSAGE) for every
   name used that the census does not hold, every entry whose ways of
   writing or sites differ from the trees', every entry no longer used
   (unless :PENDING), every pending entry now used, and every entry that
   says nothing of what it is for. One :PASS when there is none."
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
                          problems))))
    (dolist (e entries)
      (let ((key (entry-key e)))
        (unless (or (getf e :pending) (assoc key groups :test #'string=))
          (push (format nil "~a is in the census but no longer used — ~a" key regen) problems))
        (when (zerop (length (string-trim " " (or (getf e :purpose) ""))))
          (push (format nil "~a says nothing of what it is for (:purpose)" key) problems))))
    (if problems
        (mapcar (lambda (p) (list "census-fresh" :fail p)) (nreverse problems))
        (list (list "census-fresh" :pass
                    (format nil "the census holds every SBCL-specific name the trees use: ~d entries"
                            (length entries)))))))

(defun move-verdicts (census uses)
  "One verdict per move in the census's :MOVES, (FROM NAME TO): the
   two-colon spelling FROM::NAME a plan moved off to the exported TO:NAME
   (internal record plan-0706 S2) — :FAIL naming each site that still writes FROM::NAME,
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
   it was at ~a, and exits non-zero when any FAILS:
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
     fail when run.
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
   paragraph. The version line is a pass again.
" (getf census :sbcl-version) (getf census :platforms) (getf census :sbcl-version)))

(defun render (census)
  "docs/sbcl-dependence.md for CENSUS, as a string."
  (let* ((entries (getf census :entries))
         (names (remove-if (lambda (e) (or (getf e :module) (getf e :pending))) entries))
         (modules (remove-if-not (lambda (e) (getf e :module)) entries))
         (pending (remove-if-not (lambda (e) (getf e :pending)) entries))
         (packages (sort (remove-duplicates (mapcar (lambda (e) (getf e :package)) names) :test #'string=)
                         #'string<)))
    (with-output-to-string (s)
      (format s "# SBCL dependence

The release is built and gated on **SBCL ~a** (~{~a~^, ~}).
This document is the census of every SBCL-specific name `src/`, `tools/`
and `test/` use — the exported extensions and the internal names alike —
and what to do when SBCL changes. It is rendered from
`data/sbcl-dependence.sexp` by `tools/sbcl-dependence.lisp` (internal record plan-0706,
decision 1205), which also reads the trees: the dependency-pins label fails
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
        (format s "~%## Moved to exported names~%~%Internal spellings moved to the exported name of the same symbol (internal record plan-0706): the compiled code is the same, and the dependency-pins label refuses the old spelling anywhere in the trees.~%~%| Was | Now |~%|---|---|~%")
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

(defun readme-verdict (census &optional (file (merge-pathnames "README.md" *root*)))
  "(KEY VERDICT MESSAGE): :PASS when README FILE states the census's pinned
   SBCL version as exact (`2.6.9 exactly', README's own wording: `SBCL only,
   2.6.9 exactly') and points at docs/sbcl-dependence.md, else :FAIL naming
   what it lacks — so a pin moved in the census and not in README (UPGRADE
   step 6 half done) is red."
  (let* ((text (and (probe-file file) (%read-file file)))
         (stated (format nil "~a exactly" (getf census :sbcl-version)))
         (lacks (append (and (not (and text (search stated text))) (list (format nil "`~a'" stated)))
                        (and (not (and text (search "docs/sbcl-dependence.md" text)))
                             (list "a pointer to docs/sbcl-dependence.md")))))
    (if lacks
        (list "census-readme" :fail (format nil "~a does not give ~{~a~^ or ~}" (namestring file) lacks))
        (list "census-readme" :pass (format nil "~a states ~a and points at docs/sbcl-dependence.md"
                                            (namestring file) stated)))))

(defun regenerate (&key (root *root*) hand (sbcl-version nil) platforms platform-notes moves)
  "Remake the census under ROOT from a fresh SCAN and this image (hand
   fields kept from the census it replaces, or taken from HAND), and
   render docs/sbcl-dependence.md from it. SBCL-VERSION, PLATFORMS and
   PLATFORM-NOTES replace the census's own when given; MOVES, each (FROM
   NAME TO), are added to its :MOVES. Returns the census."
  (let* ((old (ignore-errors (read-census (census-file root))))
         (census (list :sbcl-version (or sbcl-version (getf old :sbcl-version) (lisp-implementation-version))
                       :platforms (or platforms (getf old :platforms))
                       :platform-notes (or platform-notes (getf old :platform-notes))
                       :moves (remove-duplicates (append (getf old :moves) moves) :test #'equal :from-end t)
                       :entries (build-census (scan root) old :hand hand))))
    (write-census census (census-file root))
    (with-open-file (s (doc-file root) :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string (render census) s))
    census))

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
         (uses (mapcar (lambda (u) (list* :file "src/planted.lisp" u)) (scan-text text))))
    (flet ((verdict (entry) (second (first (image-verdicts (append pin (list :entries (list entry))))))))
      (list
       (list "a census name SBCL does not have fails, naming its site"
             (let ((v (first (image-verdicts (append pin (list :entries (list missing)))))))
               (and (eq (second v) :fail) (search "src/planted.lisp" (third v)) t))
             (first (image-verdicts (append pin (list :entries (list missing))))))
       (list "a census name SBCL has, as the kind it had, passes" (eq (verdict gc) :pass) (verdict gc))
       (list "a census name that lost the kind it had fails" (eq (verdict gc-variable) :fail) (verdict gc-variable))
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
             (move-verdicts moved uses))))))

(defun cells (&key (root *root*) (file (census-file root)))
  "The census's cells for the dependency-pins label: (KEY VERDICT MESSAGE)
   each, VERDICT :PASS, :FAIL, :NOTE or :SKIP — the planted cells, the
   version, every census name against the image, the census against a
   fresh scan of ROOT, each move, the document against its rendering, and
   README against the pin."
  (multiple-value-bind (census problems) (read-census file)
    (append
     (loop for (label ok detail) in (planted-verdicts)
           collect (list label (if ok :pass :fail) (if ok label (format nil "~a: ~s" label detail))))
     (mapcar (lambda (p) (list "census" :fail p)) problems)
     (when census
       (let ((uses (scan root)))
         (append (list (version-verdict census))
                 (image-verdicts census)
                 (freshness-verdicts census uses)
                 (move-verdicts census uses)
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

(defun check (&key (root *root*) (stream *standard-output*) (exit t))
  "Step 1 of the UPGRADE: every census name against this image, before the
   systems load; one line per name that is not as it was at the pin. With
   EXIT, leaves SBCL with status 1 when any fails, else 0; otherwise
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
        (format stream "~&~d census entr~:@p, ~d failing~%" (length (getf census :entries)) fails))
      (if exit (sb-ext:exit :code (if (plusp fails) 1 0)) fails))))
