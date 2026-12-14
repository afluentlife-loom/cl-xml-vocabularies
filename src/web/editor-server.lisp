;;;; editor-server.lisp — minimal, moldable editor backend.
;;;;
;;;; A working editor-over-a-constrained-protocol: serves a front-end
;;;; (a plain <textarea> today; a vendored pinned Monaco dist later,
;;;; into the same #editor slot) and a NARROW, EVAL-FREE JSON protocol.
;;;;
;;;; SECURITY POSTURE (the keystone). The browser is treated as
;;;; untrusted edge; the trust boundary is this localhost protocol and
;;;; it is deliberately narrow:
;;;;   - No `eval`, ever, over any browser-reachable route. Arbitrary
;;;;     evaluation stays on the separate localhost-only stdio channel
;;;;     (the dev REPL/MCP), never exposed here.
;;;;   - Every `doc` parameter is path-confined to *DOCUMENT-ROOT* via
;;;;     SAFE-RESOLVE-DOC-PATH; `..`/absolute escapes are rejected (403).
;;;;   - A strict Content-Security-Policy with NO egress (connect-src
;;;;     'self' only) is set on the app shell, so even a compromised
;;;;     front-end dependency cannot exfiltrate. Containment over audit
;;;;     (we can't read a 5 MB minified bundle; we box it instead).
;;;;
;;;; PROTOCOL (v0 — eval-free, all GET/POST JSON):
;;;;   GET  /                      → app shell (index.html)
;;;;   GET  /static/<path>         → vendored front-end asset
;;;;   GET  /api/list              → {"files":[rel-path,...]}
;;;;   GET  /api/open?doc=<rel>    → {"ok":true,"content":...} | {"ok":false,...}
;;;;   POST /api/save?doc=<rel>    → (raw body = content) → {"ok":true}
;;;;   GET  /api/fragment?doc=&xpointer=  → {"ok":true,"content":<xhtml>}
;;;;
;;;; MOLDABLE BY DESIGN. Add verbs (transform, completion, the pairing
;;;; control-token + a websocket push channel for liveness) without
;;;; touching the boundary's shape. Swap the textarea for Monaco in the
;;;; same slot. The protocol stays eval-free as it grows.

(in-package #:cl-xml-vocabularies/web)

(defparameter *editor-static-root*
  (merge-pathnames "web-editor/"
                   (asdf:system-source-directory :cl-xml-vocabularies))
  "Directory holding the front-end app shell (index.html, client.js,
   editor.css) and a vendor/ subdir for a pinned Monaco dist.")

(defparameter *editor-csp*
  (concatenate 'string
    "default-src 'self'; "
    "script-src 'self'; "
    "style-src 'self' 'unsafe-inline'; "
    "img-src 'self' data:; "
    "font-src 'self'; "
    "connect-src 'self'; "       ; NO egress — kills exfiltration
    "worker-src 'self' blob:; "  ; Monaco language workers (when vendored)
    "object-src 'none'; "
    "base-uri 'none'; "
    "frame-ancestors 'none'")
  "Strict CSP for the app shell. `connect-src 'self'` is the no-egress
   guarantee. When a vendored Monaco ESM build is dropped in, this CSP
   suffices (the ESM build avoids 'unsafe-eval'; workers use blob:).")

(defparameter *editor-extensions*
  '("xsl" "xslt" "xhtml" "xml" "html" "lisp" "asd" "css" "md" "txt" "json"
    "sparql" "rq" "ttl" "nt")
  "File extensions exposed by /api/list as editable documents.")

(defparameter *editor-archive-extensions*
  '("docx" "xlsx" "pptx" "epub" "zip" "odt" "ods" "odp" "jar")
  "File extensions treated as browsable archives by the tree + /api/outline.")

(defun archive-ext-p (path)
  (member (string-downcase (or (pathname-type path) ""))
          *editor-archive-extensions* :test #'string=))

;;; ── minimal JSON encoding (no dependency — supply-chain-minimal) ───

(defun json-escape (s)
  (with-output-to-string (o)
    (loop for c across s do
      (case c
        (#\" (write-string "\\\"" o))
        (#\\ (write-string "\\\\" o))
        (#\Newline (write-string "\\n" o))
        (#\Return  (write-string "\\r" o))
        (#\Tab     (write-string "\\t" o))
        (t (if (< (char-code c) 32)
               (format o "\\u~4,'0X" (char-code c))
               (write-char c o)))))))

(defun json-string (s) (format nil "\"~A\"" (json-escape (or s ""))))

(defun json-string-array (strings)
  (format nil "[~{~A~^,~}]" (mapcar #'json-string strings)))

;;; ── request helpers ────────────────────────────────────────────────

(defun query-param (env name)
  (cdr (assoc name (parse-query-string (getf env :query-string)) :test #'string=)))

(defun read-request-body (env)
  "Read the raw request body as a UTF-8 string (for POST /api/save)."
  (let ((stream (getf env :raw-body))
        (len (getf env :content-length)))
    (cond
      ((or (null stream) (null len) (zerop len)) "")
      (t (let ((buf (make-array len :element-type '(unsigned-byte 8))))
           (read-sequence buf stream)
           (babel:octets-to-string buf :encoding :utf-8))))))

(defun resp (status content-type body &optional extra-headers)
  (list status (list* :content-type content-type extra-headers) (list body)))

(defun json-resp (status alist-or-string)
  "ALIST-OR-STRING: either a pre-built JSON string, or build {k:v,...}
   from an alist where values are already JSON-encoded strings."
  (resp status "application/json; charset=utf-8"
        (if (stringp alist-or-string)
            alist-or-string
            (format nil "{~{~A~^,~}}"
                    (loop for (k . v) in alist-or-string
                          collect (format nil "~A:~A" (json-string k) v))))))

;;; ── static serving (app shell + vendored front-end) ───────────────

(defparameter *content-types*
  '(("html" . "text/html; charset=utf-8")
    ("js"   . "text/javascript; charset=utf-8")
    ("mjs"  . "text/javascript; charset=utf-8")
    ("css"  . "text/css; charset=utf-8")
    ("json" . "application/json; charset=utf-8")
    ("svg"  . "image/svg+xml")
    ("ttf"  . "font/ttf") ("woff" . "font/woff") ("woff2" . "font/woff2")
    ("map"  . "application/json")))

(defun content-type-for (path)
  (or (cdr (assoc (string-downcase (or (pathname-type path) "")) *content-types*
                  :test #'string=))
      "application/octet-stream"))

(defun safe-static-path (rel)
  "Resolve REL under *EDITOR-STATIC-ROOT* with containment, like
   SAFE-RESOLVE-DOC-PATH but rooted at the front-end dir."
  (let* ((root (truename *editor-static-root*))
         (cand (merge-pathnames rel root)))
    (handler-case
        (let ((real (truename cand)))
          (when (alexandria:starts-with-subseq (namestring root) (namestring real))
            real))
      (file-error () nil))))

(defun serve-static (rel)
  (let ((path (safe-static-path rel)))
    (cond
      ((null path) '(404 (:content-type "text/plain") ("not found")))
      (t (resp 200 (content-type-for path)
               (uiop:read-file-string path)
               (list :content-security-policy *editor-csp*))))))

;;; ── api verbs (eval-free, path-confined) ───────────────────────────

(defparameter *editor-prune-dirs*
  '(".git" ".hg" ".svn" ".cache" ".claude" "node_modules" "vendor"
    "xsltforms-1" ".qlot" ".bundle-libs"
    ;; Vendored / conformance-fixture trees — not hand-edit targets here.
    ;; Remove an entry to expose that tree in the sidebar.
    "Saxon-HE-main" "test")
  "Directory basenames pruned from /api/list. Hidden dirs (leading dot)
   are pruned regardless. Keeps the file tree relevant and the walk fast.
   Project-tunable: rebind to surface or hide trees per your workflow.")

(defparameter *editor-list-cap* 4000
  "Maximum number of files returned by /api/list (guards the sidebar
   against an enormous tree). Truncation is signalled in the response.")

;;; READ vs WRITE ceilings are deliberately separate knobs. *DOCUMENT-ROOT*
;;; (set in fragment-endpoint) is the read/browse ceiling — everything the
;;; tree can list and every doc that can be opened lives under it.
;;; *EDITOR-WRITE-ROOT* is the (narrower-or-equal) write ceiling: saves are
;;; confined to it. Today both point at local-projects; later the read
;;; ceiling can widen (browse anything the user can) while writes stay
;;; narrow — "deliberately enable editing" = pointing the write root at the
;;; place you want to allow edits.
(defvar *editor-write-root* nil
  "Write-confinement ceiling. NIL means: identical to *DOCUMENT-ROOT*.
   Set it to a subdirectory to permit reads broadly but writes narrowly.")

(defun write-root ()
  (truename (or *editor-write-root* *document-root*)))

(defun dir-basename (d)
  "Last path segment of a directory pathname, as a string (or NIL)."
  (car (last (pathname-directory d))))

(defun prune-dir-p (d)
  "True if directory D should be hidden: a dotfile dir or in the denylist."
  (let ((n (dir-basename d)))
    (or (null n)
        (and (plusp (length n)) (char= (char n 0) #\.))
        (member n *editor-prune-dirs* :test #'string=))))

(defun tree-show-file-p (f)
  "True if file F should appear in the browser: editable text or a
   browsable archive. Keeps binaries/noise out of the pane."
  (let ((ext (string-downcase (or (pathname-type f) ""))))
    (or (member ext *editor-extensions* :test #'string=)
        (member ext *editor-archive-extensions* :test #'string=))))

(defun list-editable-files (root)
  "Walk ROOT collecting files whose type is in *EDITOR-EXTENSIONS*,
   pruning hidden directories and *EDITOR-PRUNE-DIRS*. Returns relative
   namestrings and a boolean: was the result truncated at the cap."
  (let* ((root (truename root))
         (root-ns (namestring root))
         (out '())
         (count 0)
         (truncated nil))
    (labels ((walk (dir)
               (when (< count *editor-list-cap*)
                 (dolist (f (ignore-errors (uiop:directory-files dir)))
                   (when (member (string-downcase (or (pathname-type f) ""))
                                 *editor-extensions* :test #'string=)
                     (if (< count *editor-list-cap*)
                         (let ((ns (namestring f)))
                           (when (alexandria:starts-with-subseq root-ns ns)
                             (push (subseq ns (length root-ns)) out)
                             (incf count)))
                         (setf truncated t))))
                 (dolist (sub (ignore-errors (uiop:subdirectories dir)))
                   (unless (prune-dir-p sub) (walk sub))))))
      (walk root))
    (values (sort out #'string<) truncated)))

(defun api-tree (env)
  "List ONE directory level under *DOCUMENT-ROOT* for the lazy file tree.
   PATH is a root-relative directory ('' = root). Returns subdirectories
   first, then browsable files, each carrying its root-relative path.
   PARENT is the relative path of the enclosing directory, or null at the
   root. Confined to *DOCUMENT-ROOT*; '..' escapes resolve outside and 403."
  (let* ((root (truename *document-root*))
         (root-ns (namestring root))
         (rel (string-left-trim "/" (or (query-param env "path") ""))))
    (handler-case
        (let* ((dir (truename (if (string= rel "")
                                  root
                                  (merge-pathnames
                                   (uiop:ensure-directory-pathname rel) root))))
               (dir-ns (namestring dir)))
          (cond
            ((not (alexandria:starts-with-subseq root-ns dir-ns))
             (json-resp 403 (list (cons "ok" "false")
                                  (cons "error" (json-string "outside root")))))
            (t
             (let* ((subdirs (sort (remove-if #'prune-dir-p
                                              (ignore-errors (uiop:subdirectories dir)))
                                   #'string< :key #'dir-basename))
                    (files (sort (remove-if-not #'tree-show-file-p
                                                (ignore-errors (uiop:directory-files dir)))
                                 #'string< :key #'file-namestring))
                    (dir-entries
                      (mapcar (lambda (d)
                                (format nil "{\"name\":~A,\"type\":\"dir\",\"path\":~A}"
                                        (json-string (dir-basename d))
                                        (json-string (subseq (namestring d) (length root-ns)))))
                              subdirs))
                    (file-entries
                      (mapcar (lambda (f)
                                (format nil "{\"name\":~A,\"type\":\"file\",\"path\":~A,\"archive\":~A}"
                                        (json-string (file-namestring f))
                                        (json-string (subseq (namestring f) (length root-ns)))
                                        (if (archive-ext-p f) "true" "false")))
                              files))
                    (parent (if (string= rel "")
                                "null"
                                (let ((pp (namestring
                                           (uiop:pathname-parent-directory-pathname dir))))
                                  (if (alexandria:starts-with-subseq root-ns pp)
                                      (json-string (subseq pp (length root-ns)))
                                      (json-string ""))))))
               (json-resp 200
                          (list (cons "ok" "true")
                                (cons "path" (json-string rel))
                                (cons "parent" parent)
                                (cons "entries"
                                      (format nil "[~{~A~^,~}]"
                                              (append dir-entries file-entries)))))))))
      (file-error ()
        (json-resp 404 (list (cons "ok" "false")
                             (cons "error" (json-string "no such directory"))))))))

(defun api-list ()
  "List editable documents under *DOCUMENT-ROOT* (relative paths)."
  (multiple-value-bind (files truncated) (list-editable-files *document-root*)
    (json-resp 200 (list (cons "files" (json-string-array files))
                         (cons "truncated" (if truncated "true" "false"))))))

(defun api-open (env)
  (let* ((doc (query-param env "doc"))
         (path (and doc (safe-resolve-doc-path doc))))
    (cond
      ((null doc) (json-resp 400 (list (cons "ok" "false")
                                       (cons "error" (json-string "missing doc")))))
      ((null path) (json-resp 403 (list (cons "ok" "false")
                                        (cons "error" (json-string "outside document root")))))
      (t (handler-case
             (json-resp 200 (list (cons "ok" "true")
                                  (cons "content"
                                        (json-string (uiop:read-file-string path)))))
           (file-error () (json-resp 404 (list (cons "ok" "false")
                                               (cons "error" (json-string "not found"))))))))))

(defun confine-save-path (doc)
  "Confine DOC (a relative path, possibly to a NOT-YET-EXISTING file)
   under *DOCUMENT-ROOT*. Unlike SAFE-RESOLVE-DOC-PATH (which truenames
   the file and so requires it to exist), this truenames the *parent
   directory* — which must exist and lie within the root — then appends
   the filename. This collapses any `..`/symlink escape in the directory
   portion before the prefix check, and additionally rejects a filename
   that itself carries directory components. Returns the absolute target
   pathname, or NIL if it would escape the root."
  (let* ((root (write-root))                 ; WRITE ceiling, not the read one
         (root-ns (namestring root))
         (merged (merge-pathnames doc root))
         (name (file-namestring merged)))
    (when (plusp (length name))
      (handler-case
          (let* ((dir (truename (make-pathname :name nil :type nil :version nil
                                               :defaults merged)))
                 (dir-ns (namestring dir)))
            (when (alexandria:starts-with-subseq root-ns dir-ns)
              (merge-pathnames name dir)))
        (file-error () nil)))))

(defun api-save (env &optional change-log)
  "POST /api/save: the body written to the file `doc' names under the write
   root. With CHANGE-LOG, whose pages may include that file, it is told: of what
   another hand had put there since it last read it, then of the save
   (REFRESH-DOCUMENT; internal record of 2026-12-04)."
  (let* ((doc (query-param env "doc"))
         (target (and doc (confine-save-path doc)))
         (content (read-request-body env)))
    (flet ((save ()
             (with-open-file (o target :direction :output
                                       :if-exists :supersede
                                       :if-does-not-exist :create
                                       :external-format :utf-8)
               (write-string content o))))
      (cond
        ((null doc) (json-resp 400 (list (cons "ok" "false")
                                         (cons "error" (json-string "missing doc")))))
        ((null target) (json-resp 403 (list (cons "ok" "false")
                                            (cons "error" (json-string "outside document root")))))
        (t (handler-case
               (progn
                 (if change-log
                     (refresh-document change-log (namestring target) #'save)
                     (save))
                 (json-resp 200 (list (cons "ok" "true"))))
             (error (c)
               (json-resp 500 (list (cons "ok" "false")
                                    (cons "error" (json-string (princ-to-string c))))))))))))

(defun api-fragment (env)
  "Reuse the XPointer fragment resolution, wrapped as JSON for the
   editor (vs the raw-xhtml fragment endpoint)."
  (let* ((doc (query-param env "doc"))
         (xptr (query-param env "xpointer"))
         (path (and doc (safe-resolve-doc-path doc))))
    (cond
      ((null path) (json-resp 403 (list (cons "ok" "false")
                                        (cons "error" (json-string "bad doc")))))
      (t (handler-case
             (let* ((d (dom:parse-file-with-base-uri path))
                    (r (if xptr
                           (cl-xml-vocabularies/xpointer:resolve-pointer-string xptr d)
                           ;; as the fragment endpoint answers it (internal record of 2026-12-06)
                           (xinclude:top-level-items d))))
               (if r
                   (json-resp 200 (list (cons "ok" "true")
                                        (cons "content" (json-string (serialize-result r)))))
                   (json-resp 404 (list (cons "ok" "false")
                                        (cons "error" (json-string "xpointer did not resolve"))))))
           ;; as the fragment endpoint answers it (internal record of 2026-12-04)
           (no-subresource (c)
             (json-resp 404 (list (cons "ok" "false")
                                  (cons "error" (json-string (princ-to-string c))))))
           ;; BEFORE the catch-all, which would answer 400. Added
           ;; 2026-08-30 with the same clause in fragment-endpoint.lisp:
           ;; XPointer Framework §3.2 and XPointer Framework §3.3 make an
           ;; unresolved pointer an ERROR, so RESOLVE-POINTER-STRING
           ;; signals where it used to return the NIL this `(if r ...)`
           ;; reads. Without this the 404 above became unreachable
           ;; through the pointer path and a fragment that is simply not
           ;; there started reporting 400 Bad Request.
           (cl-xml-vocabularies/xpointer:xpointer-unresolved ()
             (json-resp 404 (list (cons "ok" "false")
                                  (cons "error" (json-string "xpointer did not resolve")))))
           ;; The rest answer as the fragment endpoint does, and none
           ;; echoes a condition's REPORT: a scaffold error's and a file
           ;; error's both name the file's path on this server, which the
           ;; catch-all below sent to the client until 2026-10-02.
           (dom:scaffold-error (c)
             (json-resp 400 (list (cons "ok" "false")
                                  (cons "error" (json-string (malformed-doc-message c))))))
           (cl-xml-vocabularies/xpointer:xpointer-error (c)
             (json-resp 400 (list (cons "ok" "false")
                                  (cons "error" (json-string (format nil "xpointer error: ~A" c))))))
           (file-error ()
             (json-resp 404 (list (cons "ok" "false")
                                  (cons "error" (json-string "doc not found")))))
           (error () (json-resp 400 (list (cons "ok" "false")
                                          (cons "error" (json-string "fragment request failed"))))))))))

;;; ── archive outline (OOXML/zip contents) ──────────────────────────
;;;
;;; The outline pane is polymorphic on the selected file. For an archive
;;; (.docx/.xlsx/.epub/.zip …) it lists the inner parts; /api/member then
;;; opens one part's raw UTF-8 bytes into the editor. Reuses the project's
;;; own archive layer (cl-xml-vocabularies/archive) — no new dependency,
;;; same zip reader the fix-DSL uses. Future kinds (DOM tree, symbol list)
;;; slot into /api/outline's dispatch without changing the protocol shape.
;;; (*editor-archive-extensions* + archive-ext-p are defined near the top,
;;; ahead of the file tree which also consults them.)

(defun archive-entries (path)
  "List (NAME . SIZE) for every entry in the zip at PATH, in archive
   order. SIZE may be NIL if the backend can't report it."
  (let ((zip (cl-xml-vocabularies/archive::%open-zip path))
        (out '()))
    (unwind-protect
         (cl-xml-vocabularies/zip-order:do-zip-entries (name entry zip) ; archive order on every host (internal record of 2026-12-14)
           (push (cons name (ignore-errors (zip:zipfile-entry-size entry))) out))
      (zip:close-zipfile zip))
    (nreverse out)))

(defun archive-member-string (path part-name)
  "Raw UTF-8 text of PART-NAME inside the archive at PATH, or NIL if the
   archive has no such part. Reads only from the zip's own directory, so
   there is no filesystem traversal regardless of PART-NAME's contents."
  (let ((zip (cl-xml-vocabularies/archive::%open-zip path)))
    (unwind-protect
         (cl-xml-vocabularies/archive::%entry-string-by-name zip part-name)
      (zip:close-zipfile zip))))

(defun api-outline (env)
  "Contextual outline for the selected doc. Today: archive contents for
   OOXML/zip; everything else reports kind=none (the slot DOM-tree and
   symbol-list outlines will plug into later)."
  (let* ((doc (query-param env "doc"))
         (path (and doc (safe-resolve-doc-path doc))))
    (cond
      ((null path)
       (json-resp 403 (list (cons "ok" "false")
                            (cons "error" (json-string "bad doc")))))
      ((archive-ext-p path)
       (handler-case
           (let* ((entries (archive-entries path))
                  (arr (format nil "[~{~A~^,~}]"
                               (mapcar (lambda (e)
                                         (format nil "{\"name\":~A,\"size\":~A}"
                                                 (json-string (car e))
                                                 (or (cdr e) "null")))
                                       entries))))
             (json-resp 200 (list (cons "ok" "true")
                                  (cons "kind" (json-string "archive"))
                                  (cons "entries" arr))))
         (error (c)
           (json-resp 500 (list (cons "ok" "false")
                                (cons "error" (json-string (princ-to-string c))))))))
      (t (json-resp 200 (list (cons "ok" "true")
                              (cons "kind" (json-string "none"))
                              (cons "entries" "[]")))))))

(defun api-member (env)
  "Open one member (part) of an archive as raw UTF-8 text."
  (let* ((doc (query-param env "doc"))
         (part (query-param env "part"))
         (path (and doc (safe-resolve-doc-path doc))))
    (cond
      ((null path) (json-resp 403 (list (cons "ok" "false")
                                        (cons "error" (json-string "bad doc")))))
      ((not (archive-ext-p path))
       (json-resp 400 (list (cons "ok" "false")
                            (cons "error" (json-string "not an archive")))))
      ((null part) (json-resp 400 (list (cons "ok" "false")
                                        (cons "error" (json-string "missing part")))))
      (t (handler-case
             (let ((content (archive-member-string path part)))
               (if content
                   (json-resp 200 (list (cons "ok" "true")
                                        (cons "part" (json-string part))
                                        (cons "content" (json-string content))))
                   (json-resp 404 (list (cons "ok" "false")
                                        (cons "error" (json-string "no such part"))))))
           (error (c)
             (json-resp 400 (list (cons "ok" "false")
                                  (cons "error" (json-string (princ-to-string c)))))))))))

;;; ── app + server ───────────────────────────────────────────────────

(defun make-editor-app (&key change-log)
  "Clack handler for the editor. Dispatches the constrained protocol;
   anything not matched is 404. No route evaluates user input. CHANGE-LOG, the
   log of pages that include what is edited (MAKE-LIVE-APP), is told of each
   save."
  (answering-undecodable-queries
   (lambda (env)
     (let ((path (getf env :path-info))
           (method (getf env :request-method)))
       (cond
         ((and (eq method :get) (equal path "/"))
          (serve-static "index.html"))
         ((and (eq method :get) (alexandria:starts-with-subseq "/static/" path))
          (serve-static (subseq path (length "/static/"))))
         ((and (eq method :get) (equal path "/api/list"))    (api-list))
         ((and (eq method :get) (equal path "/api/tree"))    (api-tree env))
         ((and (eq method :get) (equal path "/api/open"))    (api-open env))
         ((and (eq method :post) (equal path "/api/save"))   (api-save env change-log))
         ((and (eq method :get) (equal path "/api/fragment")) (api-fragment env))
         ((and (eq method :get) (equal path "/api/outline"))  (api-outline env))
         ((and (eq method :get) (equal path "/api/member"))   (api-member env))
         (t '(404 (:content-type "text/plain") ("not found"))))))))

(defvar *editor-server* nil)

(defun default-document-root ()
  "The local-projects directory (parent of this project) — the current
   read/browse + write ceiling."
  (uiop:pathname-parent-directory-pathname
   (asdf:system-source-directory :cl-xml-vocabularies)))

(defun start-editor-server (&key (port 5050) (address "127.0.0.1")
                                 (document-root (default-document-root))
                                 (write-root nil)
                                 (static-root *editor-static-root*)
                                 change-log)
  "Start the editor server.

   DOCUMENT-ROOT is the read/browse ceiling — the file tree lists, and
   /api/open/outline/member read, only under it. Defaults to the
   local-projects directory.

   WRITE-ROOT is the write ceiling for /api/save; NIL means \"same as
   DOCUMENT-ROOT\". Set it narrower than DOCUMENT-ROOT to browse broadly
   but permit edits only in a chosen subtree (\"deliberately enable
   editing\"); later DOCUMENT-ROOT can widen to browse anything the user
   can reach while writes stay confined here.

   CHANGE-LOG, an OPEN-CHANGE-LOG's, is told of each save of a document it
   holds, whatever its own root (internal record of 2026-12-04).

   Binds to loopback (127.0.0.1) by default — a localhost dev tool, not a
   public service; do not expose it on a routable interface."
  (setf *document-root* (truename document-root)
        *editor-write-root* (and write-root (truename write-root))
        *editor-static-root* static-root
        *editor-server* (clack:clackup (make-editor-app :change-log change-log)
                                       :port port :address address))
  (format t "~&Editor on http://~A:~D/~%  read-root  ~A~%  write-root ~A~%"
          address port
          (namestring (truename document-root))
          (namestring (write-root)))
  *editor-server*)

(defun stop-editor-server ()
  (when *editor-server*
    (clack:stop *editor-server*) (setf *editor-server* nil) t))
