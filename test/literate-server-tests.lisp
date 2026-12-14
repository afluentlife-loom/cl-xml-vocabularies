;;;; test/literate-server-tests.lisp — the literate code server's cells
;;;; (internal record of 2026-11-30, decision of 2026-11-30), over a fixture tree so each runs in
;;;; milliseconds and none depends on what src/ says today.
;;;;
;;;;   ADDRESS    a form moved within its file keeps its URL and its page
;;;;              (but for its line numbers)
;;;;   VIEWS      the file view (forms by id, comments and docstrings as
;;;;              prose) and the form page (signature, docstring, citation
;;;;              with its canonical URL, raises, in-file callers, cases)
;;;;   LINKBASE   valid XLink (the engine's own checks), code → anchor and
;;;;              back, the anchor's page listing exactly its forms
;;;;   SNAPSHOT   published: no link to a record, a spec copy or an absent
;;;;              file; the same tree served locally links the record (the
;;;;              control that the filter, not the tree, removes it)
;;;;   CACHE      fill from specs/ read-only and digest-checked; a planted
;;;;              byte fails VERIFY naming its row; a row specs/ lacks is
;;;;              refused as a download; the manifest matches specs/
;;;;   FETCHED    a fetched row's copy (internal record of 2026-12-01): read-only and
;;;;              digest-checked, its section table read from the HTML, a
;;;;              § citation of its key resolved to its page; the fill
;;;;              refuses an absent fetched row offline; a redirect only on
;;;;              its own host; the manifest's fetched rows complete
;;;;   LEDGER     a posted note is one new row with its page's address, and
;;;;              the page shows it

;; SPEC-COPIES (tools/spec-copies.lisp, internal record of 2026-12-01): a cell that reaches a
;; spec copy this tree lacks skips by the copy's name
(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SPEC-COPIES")
    (asdf:load-system "cl-xml-vocabularies/spec-copies")))

(defpackage #:literate-server-tests
  (:use #:cl)
  (:local-nicknames (#:ls #:literate-server))
  (:export #:check))

(in-package #:literate-server-tests)

(defparameter +fixture-a+
  ";;;; a.lisp — a fixture. See src/fix/b.lisp, src/fix/absent.lisp and
;;;; internal record of 2026-11-30 (internal record of 2026-11-30).

(in-package #:cl-user)

(defun alpha (x)
  \"ALPHA, the first. Implements spec:xpath-31#id-primary-expressions; a
   wrong type raises XPTY0004.\"
  (error \"XPTY0004: ~a\" x))

;; beta calls alpha.
(defun beta ()
  \"BETA, the second.\"
  (alpha 1))
"
  "A source file with two definitions, one citing a spec anchor and raising a code.")

(defparameter +register+
  "(:measured \"fixture\" :rows ((\"qt3\" \"qt3\" \"fn/fixture.xml\" \"fixture-case-1\" \"pass\" \"XPTY0004\" NIL NIL)))"
  "A case register of one row, whose code alpha raises.")

(defun moved (text)
  "TEXT with beta's definition moved above alpha's."
  (let* ((a (search "(defun alpha" text))
         (b (search ";; beta calls" text))
         (alpha (subseq text a b))
         (beta (subseq text b)))
    (concatenate 'string (subseq text 0 a) beta (string #\Newline) (string-right-trim '(#\Newline) alpha) (string #\Newline))))

(defun write-file* (root rel text)
  (let ((p (merge-pathnames rel root)))
    (ensure-directories-exist p)
    (with-open-file (o p :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string text o))
    p))

(defvar *fixtures* nil
  "The directory this CHECK's fixture trees are written under, removed when it
   returns; NIL outside CHECK (the system temporary directory then).")

(defun fixture-root (name &key (a +fixture-a+) record)
  "A fresh fixture tree under the temporary directory: src/fix/a.lisp (A),
   src/fix/b.lisp, test/case-register.sexp, and, when RECORD, the record
   internal record of 2026-11-30."
  (let ((root (uiop:ensure-directory-pathname
               (merge-pathnames (format nil "literate-server-~a-~d/" name (random 1000000))
                                (or *fixtures* (uiop:temporary-directory))))))
    (write-file* root "src/fix/a.lisp" a)
    (write-file* root "src/fix/b.lisp" (format nil "(in-package #:cl-user)~%(defun gamma () 3)~%"))
    (write-file* root "test/case-register.sexp" +register+)
    (when record
      (write-file* root "docs/investigations/plan-0661-fixture.xml" "<record/>"))
    root))

(defun body (response) (apply #'concatenate 'string (third response)))

(defun get* (app path query)
  (funcall app (list :request-method :get :path-info path :query-string query)))

(defun post* (app path body)
  (let ((octets (babel:string-to-octets body :encoding :utf-8)))
    (funcall app (list :request-method :post :path-info path
                       :content-type "application/x-www-form-urlencoded"
                       :content-length (length octets)
                       :raw-body (flexi-streams:make-in-memory-input-stream octets)))))

(defun query (&rest pairs)
  (format nil "~{~a=~a~^&~}"
          (loop for (k v) on pairs by #'cddr collect k collect (quri:url-encode v))))

(defun pointer-of (root name)
  "The pointer of the form named NAME in the fixture's src/fix/a.lisp."
  (let ((xml (ls:project-file "src/fix/a.lisp" :root root)))
    (cl-ppcre:register-groups-bind (p)
        ((format nil "pointer=\"([^\"]*)\"[^>]*name=\"~a\"" name) xml)
      (cl-ppcre:regex-replace-all "&quot;" p "\""))))

(defun lines-out (page)
  "PAGE with every line number written as N."
  (cl-ppcre:regex-replace-all "(data-line=\"|class=\"line\">)[0-9]+" page "\\1N"))

(defun hrefs (page)
  (let (out)
    (cl-ppcre:do-register-groups (h) ("href=\"([^\"]*)\"" page) (push h out))
    (nreverse out)))

(defun check-views (note)
  "ADDRESS and VIEWS over the fixture."
  (let* ((root (fixture-root "views"))
         (app (ls:make-app :root root :feedback nil))
         (alpha (pointer-of root "alpha"))
         (beta (pointer-of root "beta")))
    (funcall note (and alpha beta (search "::alpha" alpha) (search "::beta" beta))
             "each form named by its pointer: ~a, ~a" alpha beta)
    (let* ((url (query "path" "src/fix/a.lisp" "pointer" beta))
           (before (get* app "/form" url))
           (moved-root (fixture-root "moved" :a (moved +fixture-a+)))
           (after (get* (ls:make-app :root moved-root :feedback nil) "/form" url)))
      (funcall note (and (= 200 (first before)) (= 200 (first after))
                         (equal (pointer-of moved-root "beta") beta))
               "ADDRESS: beta moved above alpha keeps its pointer and its URL resolves (~a, ~a)"
               (first before) (first after))
      (funcall note (and (string/= (body before) (body after))
                         (string= (lines-out (body before)) (lines-out (body after))))
               "ADDRESS: beta's page after the move is the page before but for its line numbers"))
    (let ((file (body (get* app "/file" (query "path" "src/fix/a.lisp")))))
      (funcall note (and (search "ALPHA, the first." file) (search "a fixture." file)
                         (search "(defun beta ()" file)
                         (search (format nil "id=\"~a\"" (ls::typed-id alpha)) file))
               "VIEWS: the file view has the comments and docstrings as prose and each form by its id"))
    ;; the citation URL is resolved through XPath 3.1's copy (internal record of 2026-12-01)
    (let ((form (body (get* app "/form" (query "path" "src/fix/a.lisp" "pointer" alpha)))))
      (funcall note (if (spec-copies:copy-present-p "xpath-31")
                        (and (search "(x)" form) (search "ALPHA, the first." form)
                             (search "https://www.w3.org/TR/xpath-31/#id-primary-expressions" form)
                             (search "XPTY0004" form) (search "fixture-case-1" form)
                             (search "beta" form))
                        (list :skip (spec-copies:absent-reason "xpath-31")))
               "VIEWS: alpha's form page has its signature, docstring, citation URL, raise, case and in-file caller"))
    (funcall note (= 404 (first (get* app "/form" (query "path" "src/fix/a.lisp"
                                                         "pointer" "function(cl-user::nothing)"))))
             "VIEWS: an address naming no form is 404")
    (funcall note (= 404 (first (get* app "/file" (query "path" "../a.lisp"))))
             "VIEWS: a path outside the tree is 404")))

(defun check-linkbase (note)
  "LINKBASE over the fixture. Its three cells about the fixture's resolved
   citation read XPath 3.1's copy, and ask for it (SPEC-COPIES, internal record of 2026-12-01):
   without it, each a skip naming the copy."
  (let* ((root (fixture-root "linkbase"))
         (xml (ls:linkbase :root root :files '("src/fix/a.lisp")))
         (doc (cl-xml-vocabularies/dom:parse-xml xml))
         (lacking (let ((why (spec-copies:skip-reason '("xpath-31"))))
                    (and why (list :skip why)))))
    (funcall note (null (cl-xml-vocabularies/xlink:xlink-violations-in-tree doc))
             "LINKBASE: the engine's XLink checks find no violation")
    (funcall note (or lacking
                      (and (search "xlink:href=\"https://www.w3.org/TR/xpath-31/#id-primary-expressions\"" xml)
                           (search "implemented-by" xml) (search "exercised-by" xml)))
             "LINKBASE: a spec locator with its canonical URL, arcs back to the code and to the case")
    (let ((page (body (get* (ls:make-app :root root :feedback nil) "/spec"
                            (query "key" "xpath-31" "anchor" "id-primary-expressions")))))
      (funcall note (or lacking (and (search "alpha" page) (not (search "beta" page))))
               "LINKBASE: the anchor's page lists the form that cites it and no other"))
    (let ((cov (ls:coverage xml)))
      (funcall note (or lacking (and (eql 1 (getf cov :fragment-resolved)) (eql 0 (getf cov :fragment-unresolved))))
               "LINKBASE: coverage counts the one fragment citation as resolved: ~s"
               (list :fragment-resolved (getf cov :fragment-resolved)
                     :fragment-unresolved (getf cov :fragment-unresolved))))))

(defun check-snapshot (note)
  "SNAPSHOT: the published view links no record, spec copy or absent file."
  (let* ((root (fixture-root "snapshot" :record t))
         (q (query "path" "src/fix/a.lisp"))
         (local (hrefs (body (get* (ls:make-app :root root :feedback nil) "/file" q))))
         (published (hrefs (body (get* (ls:make-app :root root :published t :feedback nil) "/file" q)))))
    (funcall note (find-if (lambda (h) (search "record?id=plan-0661" h)) local)
             "SNAPSHOT control: served locally, the record is linked")
    (funcall note (notany (lambda (h) (or (search "record" h) (search "investigations" h))) published)
             "SNAPSHOT: published, no link to a record (~d hrefs)" (length published))
    (funcall note (and (find-if (lambda (h) (search "src%2Ffix%2Fb.lisp" h)) published)
                       (notany (lambda (h) (search "absent.lisp" h)) (append local published)))
             "SNAPSHOT: a named file the tree holds is linked, one it lacks is not")
    (funcall note (notany (lambda (h) (search "specs/" h)) (append local published))
             "SNAPSHOT: no link to a spec copy in either mode")
    (funcall note (= 404 (first (get* (ls:make-app :root root :published t :feedback nil) "/record"
                                      (query "id" "plan-0661"))))
             "SNAPSHOT: published, the record route answers 404")))

(defun check-cache (note)
  "CACHE: the manifest against specs/, and a fill into a scratch cache. A
   cell that reads a specs/ copy this tree lacks is noted :SKIP naming it
   (SPEC-COPIES, internal record of 2026-12-01): the digest cell needs every row's copy, the
   fill's cells the two they seed from."
  (let* ((rows (ls:spec-manifest))
         (specs (merge-pathnames "specs/" (asdf:system-source-directory :cl-xml-vocabularies)))
         (cache (uiop:ensure-directory-pathname
                 (merge-pathnames (format nil "literate-server-cache-~d/" (random 1000000))
                                  (uiop:temporary-directory))))
         (small (loop for f in '("xptr-xmlns-rec03.xml" "xptr-element-rec03.xml")
                      collect (find f rows :key (lambda (r) (getf r :file)) :test #'string=)))
         (absent (list :key "absent" :file "absent-spec.xml" :url "https://www.w3.org/TR/absent/"
                       :sha256 (make-string 64 :initial-element #\0) :bytes 1 :licence :w3c-document))
         ;; a fetched row's copy lives in the cache, never specs/ (the
         ;; digest cell verifies seeded rows only), so only seeded rows count
         (lacking-all (spec-copies:skip-reason
                       (mapcar (lambda (r) (getf r :file)) (remove-if #'ls::fetched-p rows))))
         (lacking-small (spec-copies:skip-reason (mapcar (lambda (r) (getf r :file)) small))))
    (funcall note (and rows (every (lambda (r) (and (getf r :sha256) (getf r :licence)
                                                    (eql 0 (search "https://" (getf r :url)))))
                                   rows))
             "CACHE: every manifest row has a digest, a licence and an https URL (~d rows)" (length rows))
    (if lacking-all
        (funcall note :skip "CACHE: every seeded manifest row's digest is its specs/ file's — ~a" lacking-all)
        (funcall note (null (nth-value 1 (ls:verify-spec-cache :directory specs
                                                               :rows (remove-if #'ls::fetched-p rows))))
                 "CACHE: every seeded manifest row's digest is its specs/ file's"))
    (when lacking-small
      (dolist (cell '("CACHE: two rows filled from specs/, the absent one refused as a download"
                      "CACHE: the cached copy is read-only" "CACHE: the fill verifies"
                      "CACHE: a planted byte fails VERIFY naming its row"))
        (funcall note :skip "~a — ~a" cell lacking-small))
      (return-from check-cache nil))
    (multiple-value-bind (filled refused) (ls:fill-spec-cache :cache-root cache :rows (append small (list absent)))
      (funcall note (and (= 2 (length filled)) (= 1 (length refused))
                         (search "a download" (princ-to-string (first refused))))
               "CACHE: two rows filled from specs/, the absent one refused as a download: ~s" refused))
    (let ((copy (merge-pathnames "xptr-xmlns-rec03.xml" (ls::cache-dir (first small) cache))))
      (funcall note (and (probe-file copy) (not (ls::writable-p copy)))
               "CACHE: the cached copy is read-only")
      (funcall note (null (nth-value 1 (ls:verify-spec-cache :cache-root cache :rows small)))
               "CACHE: the fill verifies")
      (ls::make-writable copy)
      (with-open-file (o copy :direction :output :if-exists :append) (write-char #\Space o))
      (let ((failures (nth-value 1 (ls:verify-spec-cache :cache-root cache :rows small))))
        (funcall note (and (= 1 (length failures)) (search "xptr-xmlns-rec03.xml" (princ-to-string failures)))
                 "CACHE: a planted byte fails VERIFY naming its row: ~s" failures)))
    (ls::make-writable cache)
    (uiop:delete-directory-tree cache :validate t :if-does-not-exist :ignore)))

(defparameter +fixture-html+
  "<!DOCTYPE html>
<html><head><title>A fixture specification</title></head><body>
<h2>Table of Contents</h2>
<h3 id=\"parsing\"><span class=\"secno\">13.2</span> Parsing HTML documents</h3>
<section id=\"section-concepts\"><h2><bdi class=\"secno\">3. </bdi>Concepts</h2></section>
<h3><a id=\"id-update-primitives\" name=\"id-update-primitives\"></a>3.2.1 Update Primitives</h3>
<emu-clause id=\"sec-tostring-applied-to-the-number-type\"><h1><span class=\"secnum\">7.1.12.1</span>NumberToString ( m )</h1></emu-clause>
<h2><a name=\"Variable_Weighting\" href=\"#Variable_Weighting\">4 Variable Weighting</a></h2>
<a id=\"OWL_2_RL\" name=\"OWL_2_RL\"></a><h2> <span class=\"mw-headline\">4.3&#160;&#160; OWL 2 RL </span></h2>
<section id=\"section-3.2.2\"><h4 id=\"name-serialization-of-numbers\"><a href=\"#section-3.2.2\" class=\"section-number selfRef\">3.2.2. </a><a href=\"#name-serialization-of-numbers\" class=\"section-name selfRef\">Serialization of Numbers</a> <a href=\"#toc-section-3.2.2\" class=\"toc-link-back\">Skip to TOC</a></h4></section>
<pre><span class=\"h2\"><a href=\"#section-5\" id=\"section-5\" class=\"selflink\">5</a>.  Fragment Identifiers</span></pre>
</body></html>
"
  "A fetched specification's page in the shapes the fetched copies take: a
   WHATWG heading with its id and secno, a ReSpec section, an xmlspec empty
   anchor, an ecmarkup clause (no space after its number), a UTS named
   anchor, a MediaWiki export's headline (its anchor before it, no-break
   spaces), an xml2rfc section (its link back to the contents), an RFC
   rendered from its text (a span classed h2); a heading with no number.")

(defun check-fetched (note)
  "FETCHED: a fetched row's copy in a scratch cache — its section table, the
   § citation it resolves, its digest and permissions; the offline fill; the
   same-host rule; the manifest's fetched rows."
  (let* ((cache (uiop:ensure-directory-pathname
                 (merge-pathnames (format nil "literate-server-fx-~d/" (random 1000000 (make-random-state t)))
                                  (uiop:temporary-directory))))
         (staged (write-file* cache "staged/fixture-spec.html" +fixture-html+))
         (row (list :key "fixture-spec" :file "fixture-spec.html" :source :fetched
                    :url "https://specs.example/fixture/page.html" :retrieved "2026-12-01"
                    :sha256 (ls::sha256 staged)
                    :bytes (with-open-file (s staged :element-type '(unsigned-byte 8)) (file-length s))
                    :licence :w3c-document :licence-text "Copyright © a fixture."))
         (absent (list* :file "absent-fetched.html" :sha256 (make-string 64 :initial-element #\1)
                        (loop for (k v) on row by #'cddr unless (member k '(:file :sha256)) append (list k v)))))
    (unwind-protect
         (let ((copy (ls::install-fetched-copy staged row :cache-root cache)))
           (funcall note (and copy (probe-file copy) (not (ls::writable-p copy))
                              (null (nth-value 1 (ls:verify-spec-cache :cache-root cache :rows (list row)))))
                    "FETCHED: an installed copy is read-only and verifies")
           (let ((table (ls::cached-sections :fixture-spec :rows (list row) :cache-root cache))
                 (want '(("13.2" "parsing" "Parsing HTML documents")
                         ("3" "section-concepts" "Concepts")
                         ("3.2.1" "id-update-primitives" "Update Primitives")
                         ("7.1.12.1" "sec-tostring-applied-to-the-number-type" "NumberToString ( m )")
                         ("4" "Variable_Weighting" "Variable Weighting")
                         ("4.3" "OWL_2_RL" "OWL 2 RL")
                         ("3.2.2" "name-serialization-of-numbers" "Serialization of Numbers")
                         ("5" "section-5" "Fragment Identifiers"))))
             (funcall note (and (= (length want) (length table))
                                (every (lambda (w) (find w table :test (lambda (a b) (equal a (subseq b 0 3)))))
                                       want))
                      "FETCHED: the cached copy's section table, eight shapes: ~s" table))
           (let ((ls::*spec-rows* (list row)) (ls:*cache-root* cache))
             (let ((hit (ls::resolve-cite :spec-section "§7.1.12.1" :fixture-spec))
                   (miss (ls::resolve-cite :spec-section "§9.9" :fixture-spec)))
               (funcall note (and (eq :resolved (getf hit :status))
                                  (equal "https://specs.example/fixture/page.html#sec-tostring-applied-to-the-number-type"
                                         (getf hit :url)))
                        "FETCHED: a § citation of the fetched key resolves to its page's URL: ~s" hit)
               (funcall note (eq :no-section (getf miss :status))
                        "FETCHED: a number the copy lacks is :no-section: ~s" miss)))
           (ls::make-writable copy)
           (with-open-file (o copy :direction :output :if-exists :append) (write-char #\Space o))
           (funcall note (nth-value 1 (ls:verify-spec-cache :cache-root cache :rows (list row)))
                    "FETCHED: a planted byte in a fetched copy fails VERIFY")
           (multiple-value-bind (filled refused) (ls:fill-spec-cache :cache-root cache :rows (list absent))
             (funcall note (and (null filled) (= 1 (length refused))
                                ;; the fill's own refusal, not a failed download's
                                (search "— not fetched" (princ-to-string (first refused)))
                                (not (probe-file (ls::cache-dir absent cache))))
                      "FETCHED: the fill refuses an absent fetched row and fetches nothing: ~s" refused))
           (funcall note (and (ls::same-host-p "https://www.w3.org/TR/xquery-30/" "/TR/2014/REC-xquery-30-20140408/")
                              (ls::same-host-p "https://www.w3.org/TR/xpath-10/" "https://www.w3.org/TR/1999/REC-xpath-19991116/")
                              (not (ls::same-host-p "https://www.w3.org/TR/x/" "https://elsewhere.example/TR/x/"))
                              (not (ls::same-host-p "https://www.w3.org/TR/x/" "http://www.w3.org/TR/x/"))
                              (not (ls::same-host-p "https://www.w3.org/TR/x/" "//elsewhere.example/x")))
                    "FETCHED: a redirect is followed on its own host and scheme only")
           (let ((path (merge-pathnames "manifest.sexp" cache)))
             (ls::write-manifest-rows path (list row))
             (funcall note (equal (list row) (ls:spec-manifest :path path))
                      "FETCHED: a fetched row, its licence text included, round-trips the manifest"))
           (let ((fetched (remove-if-not #'ls::fetched-p (ls:spec-manifest))))
             (funcall note (and fetched
                                (every (lambda (r) (and (eql 0 (search "https://" (getf r :url)))
                                                        (getf r :retrieved) (= 64 (length (getf r :sha256)))
                                                        (integerp (getf r :bytes)) (getf r :licence)
                                                        (plusp (length (getf r :licence-text)))))
                                       fetched))
                      "FETCHED: every fetched manifest row has URL, date, digest, size, licence and its text (~d rows)"
                      (length fetched))))
      (ls::make-writable cache)
      (uiop:delete-directory-tree cache :validate t :if-does-not-exist :ignore))))

(defun check-ledger (note)
  "LEDGER: a note posted from a page is a row of the ledger and shown on the page."
  (let* ((root (fixture-root "ledger"))
         (ledger (merge-pathnames "data/literate-feedback.xml" root))
         (app (ls:make-app :root root :ledger ledger))
         (alpha (pointer-of root "alpha"))
         (address (ls:address "src/fix/a.lisp" alpha))
         (response (post* app "/feedback" (query "page" address "text" "say why alpha raises"))))
    (funcall note (= 303 (first response)) "LEDGER: the post answers 303 back to its page (~a)" (first response))
    (let ((rows (and (probe-file ledger)
                     (cl-ppcre:all-matches-as-strings "<note [^>]*>" (uiop:read-file-string ledger)))))
      (funcall note (and (= 1 (length rows)) (search "src/fix/a.lisp#" (first rows)))
               "LEDGER: one row, with the page's address: ~s" rows))
    (funcall note (search "say why alpha raises"
                          (body (get* app "/form" (query "path" "src/fix/a.lisp" "pointer" alpha))))
             "LEDGER: the form page shows the note")
    (funcall note (not (search "<form" (body (get* (ls:make-app :root root :published t :feedback nil) "/form"
                                                   (query "path" "src/fix/a.lisp" "pointer" alpha)))))
             "LEDGER: published without feedback, no note form")))

(defun check (&key verbose)
  "(values PASS FAIL): every group of cells, a group that signals one FAIL.
   A cell its group notes :SKIP or (:SKIP REASON) — it asked SPEC-COPIES for
   the copy it reads and this tree lacks it — is a skip naming the copy,
   never a pass
   (internal record of 2026-12-01); and a cell that FAILS after its group reached an absent copy
   (SPEC-COPIES:COPY-ABSENT, signalled through spec-queries even inside an
   IGNORE-ERRORS) is that skip too. The skips third, only when there are
   any."
  (let ((pass 0) (fail 0) (skip 0) (absent '())
        (*fixtures* (uiop:ensure-directory-pathname
                     (merge-pathnames (format nil "literate-server-cells-~d/" (random 100000000 (make-random-state t)))
                                      (uiop:temporary-directory)))))
    (flet ((note (ok fmt &rest args)
             ;; OK (:SKIP REASON): the cell asked for its copy and names it —
             ;; never a bare string, which a passing cell may answer with
             (cond ((or (eq ok :skip) (and (consp ok) (eq (car ok) :skip)) (and (not ok) absent))
                    (incf skip)
                    (format t "~&  skip ~?~@[ — ~{~a~^; ~}~]~%" fmt args
                            (if (consp ok)
                                (cdr ok)
                                (mapcar #'spec-copies:absent-reason (reverse absent)))))
                   (t
                    (if ok (incf pass) (incf fail))
                    (when (or verbose (not ok)) (format t "~&  ~:[FAIL~;ok  ~] ~?~%" ok fmt args))))))
      (unwind-protect
           (handler-bind ((spec-copies:copy-absent
                            (lambda (c) (pushnew (spec-copies:copy-absent-copy c) absent :test #'equal))))
             (dolist (cells '(check-views check-linkbase check-snapshot check-cache check-fetched check-ledger))
               (setf absent '())
               (handler-case (funcall cells #'note)
                 (error (e) (note nil "~(~a~) signalled: ~a" cells e)))))
        (uiop:delete-directory-tree *fixtures* :validate t :if-does-not-exist :ignore)))
    (if (plusp skip) (values pass fail skip) (values pass fail))))
