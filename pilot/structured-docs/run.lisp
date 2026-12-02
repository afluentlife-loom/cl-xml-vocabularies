;;;; pilot/structured-docs/run.lisp — run every comparison-pilot check; print one RESULT line each.
;;;;   CL_SOURCE_REGISTRY="$WT//:" sbcl --non-interactive --load pilot/structured-docs/run.lisp

(asdf:load-system "cl-xml-vocabularies/impl")
(load (merge-pathnames "fixtures/corpus-cache.lisp" (make-pathname :name nil :type nil :defaults *load-truename*)))
(load (merge-pathnames "doc-pilot.lisp" (make-pathname :name nil :type nil :defaults *load-truename*)))
(in-package #:doc-pilot)

(defmacro result (label &body body)
  `(format t "~&RESULT ~a: ~a~%" ,label (handler-case (progn ,@body) (error (e) (format nil "ERROR ~a" e)))))

(uiop:delete-directory-tree *out* :validate t :if-does-not-exist :ignore)
(defvar *src* (slurp *fixture*))
(defvar *segs* (scan *src*))

;;; 0. the scanner itself round-trips
(result "scanner round trip" (if (string= (assemble *segs*) *src*) "identical" "DIFFERS"))
(result "segments" (format nil "~{~a~^, ~}"
                           (loop for k in '(:form :comment :raw)
                                 collect (format nil "~(~a~) ~d" k (count k *segs* :key (lambda (s) (getf s :kind)))))))

;;; ---- OPTION A -------------------------------------------------------------
(defvar *xml* (a-extract *segs*))
(spit (merge-pathnames "A/corpus-cache.xml" *out*) *xml*)
(defvar *rendered* (a-render *xml*))
(result "A docs extracted" (format nil "~d docstrings -> ~d doc elements, ~d lead paragraphs"
                                   (count-if (lambda (s) (getf s :doc)) *segs*) (length *rendered*)
                                   (count-matches "class=\"lead\"" *xml*)))
(result "A rendered = original docstrings"
        (let ((bad (loop for s in *segs* for d = (getf s :doc)
                         when (and d (string/= d (cdr (assoc (getf s :uri) *rendered* :test #'string=))))
                           collect (getf s :uri))))
          (if bad (format nil "DIFFER: ~{~a~^ ~}" bad) "all equal")))
(defvar *a-synced* (assemble (a-sync *segs* *rendered*)))
(result "A round trip (.lisp -> xml -> render+sync -> .lisp)" (if (string= *a-synced* *src*) "byte-identical" "DIFFERS"))
(result "A parity guard on the clean tree" (or (a-parity *src* *xml*) "clean"))

;;; A edit loop
(result "A API: literal docstring"
        (nth-value 1 (a-edit-form *src* "tools/corpus-cache.lisp#corpus-cache:cache-root"
                                  "(defun cache-root () \"hand-written\" (user-homedir-pathname))"
                                  :doc "tools/corpus-cache.lisp#corpus-cache:cache-root")))
(result "A API: no :doc" (nth-value 1 (a-edit-form *src* "tools/corpus-cache.lisp#corpus-cache:cache-dir"
                                                   "(defun cache-dir (e) (cache-root))")))
(result "A API: unknown :doc" (nth-value 1 (a-edit-form *src* "tools/corpus-cache.lisp#corpus-cache:cache-dir"
                                                        "(defun cache-dir (e) (cache-root))"
                                                        :doc "tools/corpus-cache.lisp#corpus-cache:nope")))
(result "A API: a sanctioned edit, then the guard"
        (multiple-value-bind (new msg)
            (a-edit-form *src* "tools/corpus-cache.lisp#corpus-cache:marker-digest"
                         "(defun marker-digest (dir)
  (let ((m (probe-file (merge-pathnames \".corpus\" dir))))
    (when m (with-open-file (s m) (let ((*read-eval* nil)) (getf (read s) :digest))))))"
                         :doc "tools/corpus-cache.lisp#corpus-cache:marker-digest")
          (format nil "~a; guard ~a" msg (if new (or (a-parity new *xml*) "clean") "n/a"))))
(result "A guard: a hand-edited docstring"
        (a-parity (let ((i (search "The digest recorded when DIR was filled" *src*)))
                    (concatenate 'string (subseq *src* 0 i) "Hand-edited: t" (subseq *src* (1+ i))))
                  *xml*))
(result "A guard: a rename"
        (a-parity (let ((i (search "(defun marker-digest " *src*)))
                    (concatenate 'string (subseq *src* 0 i) "(defun marker-digest2 " (subseq *src* (+ i 21))))
                  *xml*))
(result "A error path" "unchanged from today: the .lisp is the compiled source, positions are native")

;;; ---- OPTION B -------------------------------------------------------------
(defvar *xhtml* (b-weave *segs*))
(spit (merge-pathnames "B/corpus-cache.xhtml" *out*) *xhtml*)
(defvar *tangled* (b-tangle *xhtml*))
(spit (merge-pathnames "B/corpus-cache.lisp" *out*) *tangled*)
(result "B woven" (format nil "~d prose div(s), ~d paragraphs, ~d code blocks, ~d raw fallbacks"
                          (count-matches "class=\"prose\"" *xhtml*) (count-matches "<p>" *xhtml*)
                          (count-matches "<code " *xhtml*) (count-matches "class=\"lisp-raw\"" *xhtml*)))
(result "B round trip (.lisp -> xhtml -> tangle via XSLT -> .lisp)" (if (string= *tangled* *src*) "byte-identical" "DIFFERS"))
(result "B parity guard on the clean tree" (or (b-parity *xhtml* *tangled*) "clean"))

;;; B edit loop
(result "B API: an edit that renames"
        (nth-value 1 (b-edit-block *xhtml* "tools/corpus-cache.lisp#corpus-cache:cache-dir"
                                   "(defun cache-dir2 (e) (cache-root))")))
(result "B API: unreadable code"
        (nth-value 1 (b-edit-block *xhtml* "tools/corpus-cache.lisp#corpus-cache:cache-dir"
                                   "(defun cache-dir (e) (cache-root)")))
(result "B API: a sanctioned edit, then the guard"
        (multiple-value-bind (new msg)
            (b-edit-block *xhtml* "tools/corpus-cache.lisp#corpus-cache:cached-root"
                          "(defun cached-root (name)
  \"The cache directory of corpus NAME when it has been filled, else NIL.\"
  (let ((dir (cache-dir (entry name))))
    (when (marker-digest dir) dir)))")
          (format nil "~a; guard ~a" msg (if new (or (b-parity new (b-tangle new)) "clean") "n/a"))))
(result "B guard: a raw edit to the tangled .lisp"
        (b-parity *xhtml* (let ((i (search "(defun cache-root ()" *tangled*)))
                            (concatenate 'string (subseq *tangled* 0 i) ";; raw
" (subseq *tangled* i)))))

;;; B error path: the historic weakness of literate programming
(defun compile-and-report (lisp-text)
  "Compile LISP-TEXT as a file; return the compiler's diagnostic text."
  (let ((p (merge-pathnames "B/probe.lisp" *out*)))
    (spit p lisp-text)
    (with-output-to-string (*error-output*)
      (let ((*standard-output* *error-output*))
        (handler-case (compile-file p :output-file (merge-pathnames "B/probe.fasl" *out*))
          (error (e) (format *error-output* "~&ERROR ~a~%" e)))))))
(result "B error path: semantic error -> section"
        (let* ((broken (b-edit-block *xhtml* "tools/corpus-cache.lisp#corpus-cache:cached-root"
                                     "(defun cached-root (name)
  (let ((dir (cache-dir (entry nmae))))
    (and (marker-digest dir) dir)))"))
               (diag (compile-and-report (b-tangle broken)))
               (at (search "in: DEFUN " diag))
               (name (and at (subseq diag (+ at 10) (position-if (lambda (c) (member c '(#\Space #\Newline))) diag :start (+ at 10)))))
               (lineat (search "line: " diag))
               (line (and lineat (parse-integer diag :start (+ lineat 6) :junk-allowed t))))
          (format nil "compiler says `in: DEFUN ~a`~@[, line ~a~] -> by NAME: #~a~@[; by LINE via the tangle map: ~a~]"
                  name line (id-safe (format nil "x#corpus-cache:~(~a~)" name))
                  (and line (b-line->block broken line)))))
(result "B error path: reader error -> section"
        (let* ((i (search "(defun cached-root (name)" *xhtml*))
               (end (search "]]></code>" *xhtml* :start2 i))
               (broken (concatenate 'string (subseq *xhtml* 0 (1- end)) (subseq *xhtml* end)))  ; drop one ")"
               (diag (compile-and-report (b-tangle broken)))
               (lineat (search "line: " diag))
               (line (and lineat (parse-integer diag :start (+ lineat 6) :junk-allowed t))))
          (format nil "~@[reader error at line ~a~] -> via the tangle map: ~a~@[ | diag: ~a~]"
                  line (and line (b-line->block broken line))
                  (and (not line) (subseq diag 0 (min 300 (length diag)))))))

;;; ---- the verification cache (both) --------------------------------------
(result "cache A: first / again / XML changed / renderer changed"
        (let ((f (lambda () (a-parity *src* *xml*))))
          (format nil "~a / ~a / ~a / ~a"
                  (nth-value 1 (cached-verify f *src* *xml* *a-render-xsl*))
                  (nth-value 1 (cached-verify f *src* *xml* *a-render-xsl*))
                  (nth-value 1 (cached-verify f *src* (concatenate 'string *xml* " ") *a-render-xsl*))
                  (nth-value 1 (cached-verify f *src* *xml* (concatenate 'string *a-render-xsl* " "))))))
(result "cache B: first / again / XHTML changed / tangle changed"
        (let ((f (lambda () (b-parity *xhtml* *tangled*))))
          (format nil "~a / ~a / ~a / ~a"
                  (nth-value 1 (cached-verify f *xhtml* *tangled* *b-tangle-xsl*))
                  (nth-value 1 (cached-verify f *xhtml* *tangled* *b-tangle-xsl*))
                  (nth-value 1 (cached-verify f (concatenate 'string *xhtml* " ") *tangled* *b-tangle-xsl*))
                  (nth-value 1 (cached-verify f *xhtml* *tangled* (concatenate 'string *b-tangle-xsl* " "))))))

;;; ---- ergonomics ------------------------------------------------------------
(result "sizes" (format nil "source ~d B; A xml ~d B (+ source ~d B); B xhtml ~d B"
                        (length *src*) (length *xml*) (length *src*) (length *xhtml*)))
