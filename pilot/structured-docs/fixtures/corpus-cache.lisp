;;;; tools/corpus-cache.lisp — the external test corpora as a SERVICE.
;;;;
;;;; The corpora (W3C qt3tests, xslt30-test, rdf-tests, Saxonica's
;;;; XT-Speedo …) are owned upstream. A copy on one machine is a CACHE that
;;;; saves network traffic, not state to keep in sync: data/corpora.sexp
;;;; pins each to a commit plus the FILL steps that turn that commit's tree
;;;; into the file set the suites read, and this file fills a read-only,
;;;; version-keyed cache from it:
;;;;
;;;;   $XDG_CACHE_HOME/cl-xml-vocabularies/corpora/<name>-<commit12>/
;;;;
;;;; Source, in order: `git archive COMMIT` from a local clone that has the
;;;; commit (no network), else codeload.github.com's tarball of COMMIT —
;;;; one request, immutable. Measured 2026-09-30: both reproduce the
;;;; existing checkout of all seven corpora byte for byte once the fill
;;;; steps run (qt3tests via the tarball: 30,499 files, digest 789e8982…).
;;;;
;;;; WHY A DIGEST AND A READ-ONLY TREE. The FILE SET is load-bearing:
;;;; scaffold-differential and c14n-parity sample every 12th **/*.xml under
;;;; xslt30-test, so one extra file moves the gate total (2026-08-29). A
;;;; fill is refused unless its tree digest equals the manifest's, the
;;;; digest is recorded in a `.corpus' marker, and the tree is made
;;;; read-only so a writer (XSpec's run outputs, a stray regeneration)
;;;; fails loudly instead of changing the service under every other user.
;;;;
;;;; NO DEPENDENCIES: no ASDF, no Quicklisp, so it answers on a tree where
;;;; the engine does not load. Shell tools used: git, curl, tar, unzip,
;;;; find, shasum, chmod.
;;;;
;;;;   tools/corpus.sh fill            # every manifest corpus missing from the cache
;;;;   tools/corpus.sh verify [NAME]   # recompute digests against the manifest
;;;;   tools/corpus.sh link DIR        # point DIR/<path> at the cache
;;;;   tools/corpus.sh path NAME       # print a corpus's cache directory

(defpackage #:corpus-cache
  (:use #:cl)
  (:export #:manifest #:corpus-root #:cached-root #:fill-corpus #:fill-all #:verify
           #:link-into #:marker-digest #:tree-digest #:main))

(in-package #:corpus-cache)

(defvar *project-root*
  (merge-pathnames "../" (make-pathname :name nil :type nil
                                        :defaults #.(or *compile-file-truename* *load-truename*)))
  "The checkout whose data/corpora.sexp is read: this SOURCE file's parent's
   parent. Captured at READ time: under ASDF this file is loaded as a FASL
   from ~/.cache, whose *LOAD-TRUENAME* names the cache, not the checkout.")

(defun %sh (command &key (error t))
  "Run COMMAND under /bin/sh; return its stdout. Signal on failure unless ERROR is NIL."
  (let* ((out (make-string-output-stream))
         (err (make-string-output-stream))
         (p (sb-ext:run-program "/bin/sh" (list "-c" command)
                                :output out :error err :search nil)))
    (when (and error (not (zerop (sb-ext:process-exit-code p))))
      (error "corpus-cache: `~a' failed (~a): ~a" command
             (sb-ext:process-exit-code p) (get-output-stream-string err)))
    (string-right-trim '(#\Newline) (get-output-stream-string out))))

(defun %q (s)
  "S as one single-quoted shell word."
  (with-output-to-string (o)
    (write-char #\' o)
    (loop for c across (namestring s)
          do (if (char= c #\') (write-string "'\\''" o) (write-char c o)))
    (write-char #\' o)))

(defun manifest ()
  (with-open-file (s (merge-pathnames "data/corpora.sexp" *project-root*))
    (let ((*read-eval* nil)) (read s))))

(defun entry (name)
  (or (find name (manifest) :key (lambda (e) (getf e :name)))
      (error "corpus-cache: no corpus ~s in data/corpora.sexp" name)))

(defun cache-root ()
  (let ((xdg (sb-ext:posix-getenv "XDG_CACHE_HOME")))
    (merge-pathnames "cl-xml-vocabularies/corpora/"
                     (if (and xdg (plusp (length xdg)))
                         (pathname (concatenate 'string (string-right-trim "/" xdg) "/"))
                         (merge-pathnames ".cache/" (user-homedir-pathname))))))

(defun cache-dir (e)
  (merge-pathnames (format nil "~(~a~)-~a/" (getf e :name) (subseq (getf e :commit) 0 12))
                   (cache-root)))

(defun tree-digest (dir)
  "SHA-256 over the sorted (path, content-hash) list of every regular file
   under DIR, ignoring .DS_Store, .git/ and the .corpus marker."
  (%sh (format nil "cd ~a && find . -type f ! -name .DS_Store ! -name .corpus ! -path './.git/*' -print0 ~
                    | LC_ALL=C sort -z | xargs -0 shasum -a 256 | shasum -a 256 | cut -d' ' -f1"
               (%q dir))))

(defun %file-count (dir)
  (parse-integer
   (%sh (format nil "cd ~a && find . -type f ! -name .DS_Store ! -name .corpus ! -path './.git/*' | wc -l"
                (%q dir)))))

(defun marker-digest (dir)
  "The digest recorded when DIR was filled, or NIL if DIR has no marker."
  (let ((m (probe-file (merge-pathnames ".corpus" dir))))
    (when m
      (with-open-file (s m)
        (let ((*read-eval* nil)) (getf (read s) :digest))))))

(defun cached-root (name)
  "The cache directory of corpus NAME when it has been filled, else NIL."
  (let ((dir (cache-dir (entry name))))
    (and (marker-digest dir) dir)))

(defun corpus-root (name &optional subpath)
  "THE RESOLVER: where the suites read corpus NAME (a keyword from
   data/corpora.sexp), with SUBPATH (\"xqueryx/\", \"data/\" …) merged on.

   The digest-checked cache when it has been filled; otherwise the legacy
   checkout at the manifest's :PATH under the project, so a tree that has
   not migrated still reads what it read before. It never fills — filling
   is an explicit act (tools/corpus.sh fill, play-worktree.sh new), not a
   side effect of loading a test system. The gate's check-corpora refuses
   a resolved root that is not the manifest's tree, so the fallback cannot
   silently run a gate against a drifted checkout."
  (let ((root (or (cached-root name)
                  (merge-pathnames (concatenate 'string (getf (entry name) :path) "/")
                                   *project-root*))))
    (if subpath (merge-pathnames subpath root) root)))

(defun %local-clone-with (e)
  "A local git checkout at the corpus's legacy path that has COMMIT, or NIL."
  (let ((dir (merge-pathnames (concatenate 'string (getf e :path) "/") *project-root*)))
    (and (probe-file (merge-pathnames ".git/" dir))
         (zerop (sb-ext:process-exit-code
                 (sb-ext:run-program "/bin/sh"
                                     (list "-c" (format nil "git -C ~a cat-file -e ~a^{commit} 2>/dev/null"
                                                        (%q dir) (getf e :commit)))
                                     :search nil)))
         dir)))

(defun %tarball-url (e)
  (let* ((up (string-right-trim "/" (getf e :upstream)))
         (repo (subseq up (length "https://github.com/"))))
    (format nil "https://codeload.github.com/~a/tar.gz/~a" repo (getf e :commit))))

(defun %apply-fill (dir steps)
  (dolist (step steps)
    (destructuring-bind (op arg) step
      (ecase op
        (:unzip (%sh (format nil "cd ~a && unzip -q ~a" (%q dir) (%q arg))))
        (:delete (%sh (format nil "rm -f ~a" (%q (merge-pathnames arg dir)))))))))

(defun fill-corpus (name &key (source :auto) (stream *standard-output*))
  "Fill NAME into the cache unless it is already there. SOURCE is :AUTO
   (local clone if it has the commit, else tarball), :GIT or :TARBALL.
   Refuses — leaving nothing behind — when the result's digest is not the
   manifest's."
  (let* ((e (entry name)) (final (cache-dir e)))
    (when (marker-digest final)
      (format stream "~&  ~(~a~): cached~%" name)
      (return-from fill-corpus final))
    (let* ((tmp (merge-pathnames (format nil ".tmp-~(~a~)-~a/" name (sb-unix:unix-getpid)) (cache-root)))
           (clone (and (member source '(:auto :git)) (%local-clone-with e)))
           (how (if clone :git :tarball)))
      (when (and (eq source :git) (not clone))
        (error "corpus-cache: no local clone of ~(~a~) has ~a" name (getf e :commit)))
      (%sh (format nil "rm -rf ~a; mkdir -p ~a" (%q tmp) (%q tmp)))
      (unwind-protect
           (progn
             (if (eq how :git)
                 (%sh (format nil "git -C ~a archive ~a | tar -x -C ~a" (%q clone) (getf e :commit) (%q tmp)))
                 (%sh (format nil "curl -fsSL ~a | tar -xz -C ~a --strip-components 1"
                              (%q (%tarball-url e)) (%q tmp))))
             (%apply-fill tmp (getf e :fill))
             (let ((digest (tree-digest tmp)) (files (%file-count tmp)))
               (when (and (getf e :digest) (string/= digest (getf e :digest)))
                 (error "corpus-cache: ~(~a~) filled from ~(~a~) has digest ~a, manifest says ~a — refusing"
                        name how digest (getf e :digest)))
               (with-open-file (o (merge-pathnames ".corpus" tmp) :direction :output)
                 (let ((*print-case* :downcase))
                   (prin1 (list :name name :commit (getf e :commit) :digest digest
                                :files files :source how) o)))
               (%sh (format nil "chmod -R a-w ~a && mv ~a ~a"
                            (%q tmp) (%q (string-right-trim "/" (namestring tmp)))
                            (%q (string-right-trim "/" (namestring final)))))
               (format stream "~&  ~(~a~): filled from ~(~a~), ~d files, digest ~a~@[ (NOT YET IN THE MANIFEST)~]~%"
                       name how files (subseq digest 0 16) (null (getf e :digest)))
               final))
        (%sh (format nil "chmod -R u+w ~a 2>/dev/null; rm -rf ~a" (%q tmp) (%q tmp)) :error nil)))))

(defun fill-all (&key (source :auto))
  (mapcar (lambda (e) (fill-corpus (getf e :name) :source source)) (manifest)))

(defun verify (&optional name (stream *standard-output*))
  "Recompute the digest of each cached corpus (or NAME) against the
   manifest. Returns the number of mismatches or missing corpora."
  (let ((bad 0))
    (dolist (e (if name (list (entry name)) (manifest)))
      (let* ((dir (cache-dir e)) (have (and (marker-digest dir) (tree-digest dir))))
        (cond ((null have) (incf bad) (format stream "~&  ~(~a~): NOT CACHED~%" (getf e :name)))
              ((string= have (getf e :digest))
               (format stream "~&  ~(~a~): ok ~a~%" (getf e :name) (subseq have 0 16)))
              (t (incf bad)
                 (format stream "~&  ~(~a~): DIGEST MISMATCH ~a, manifest ~a~%"
                         (getf e :name) (subseq have 0 16) (getf e :digest))))))
    bad))

(defun link-into (dir &key (stream *standard-output*))
  "Point DIR/<path> of every cached corpus at the cache (phase 1: the code
   still reads test/<corpus>/, which now resolves to the service). An
   existing real directory is left alone and reported, never removed."
  (dolist (e (manifest))
    (let* ((cache (cached-root (getf e :name)))
           (link (string-right-trim "/" (namestring (merge-pathnames (getf e :path) dir)))))
      (cond
        ((null cache) (format stream "~&  ~a: not cached, not linked~%" (getf e :path)))
        ((and (probe-file link)
              (zerop (length (%sh (format nil "test -L ~a && echo L" (%q link)) :error nil))))
         (format stream "~&  ~a: a real directory — left alone~%" (getf e :path)))
        (t (%sh (format nil "rm -f ~a && ln -s ~a ~a" (%q link)
                        (%q (string-right-trim "/" (namestring cache))) (%q link)))
           (format stream "~&  ~a -> cache~%" (getf e :path)))))))

(defun main (&rest args)
  (let ((cmd (first args)))
    (cond ((equal cmd "fill") (fill-all) 0)
          ((equal cmd "verify")
           (verify (and (second args) (intern (string-upcase (second args)) :keyword))))
          ((equal cmd "link") (link-into (pathname (concatenate 'string (string-right-trim "/" (second args)) "/"))) 0)
          ((equal cmd "path")
           (let ((r (cached-root (intern (string-upcase (second args)) :keyword))))
             (if r (progn (format t "~a~%" (namestring r)) 0) 1)))
          (t (format *error-output* "usage: corpus.sh fill | verify [NAME] | link DIR | path NAME~%") 2))))
