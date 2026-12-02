;;;; fragment-endpoint.lisp — Clack handler serving XPointer-resolved
;;;; fragments.
;;;;
;;;; Request shape:
;;;;
;;;;   GET /fragment?doc=<path>&xpointer=<expr>
;;;;
;;;; Response shape:
;;;;
;;;;   200 + application/xhtml+xml — the resolved fragment serialised
;;;;   404 — doc or xpointer didn't resolve
;;;;   400 — missing doc parameter, malformed xpointer
;;;;
;;;; Security: the `doc` parameter is resolved against
;;;; *DOCUMENT-ROOT* with an explicit containment check — requests
;;;; that escape the root via `..` or absolute paths are rejected.
;;;;
;;;; The endpoint reads the source document fresh for every request.
;;;; Caching belongs at the HTTP layer (intermediary proxies, browser)
;;;; via Cache-Control; we set a sensible default that callers can
;;;; override.

(in-package #:cl-xml-vocabularies/web)

(defparameter *document-root* (truename ".")
  "Filesystem directory that the `doc` query parameter is resolved
   against. Requests resolving outside this root are rejected with
   403. Set this before serving — defaults to the current working
   directory.")

(defparameter *fragment-cache-control* "public, max-age=300"
  "Cache-Control header value on successful fragment responses.
   5 minutes by default. Set to nil to omit the header.")

(defparameter *fragment-endpoint-path* "/fragment"
  "URL path that the endpoint listens on. Must match
   cl-xml-vocabularies/xinclude:*fragment-endpoint-path* for the
   htmx-rewrite output to reach this endpoint.")

(defun parse-query-string (qs)
  "Parse a URL query string 'a=1&b=2' into an alist."
  (when (and qs (plusp (length qs)))
    (loop for pair in (uiop:split-string qs :separator "&")
          for eq-pos = (position #\= pair)
          when eq-pos
            collect (cons (subseq pair 0 eq-pos)
                          (url-decode (subseq pair (1+ eq-pos)))))))

(defun url-decode (s)
  "Percent-decode S (UTF-8). Inverse of xinclude's url-encode."
  (with-output-to-string (out)
    (let ((i 0) (len (length s)) (octets (make-array 16
                                                     :element-type '(unsigned-byte 8)
                                                     :fill-pointer 0
                                                     :adjustable t)))
      (labels ((flush ()
                 (when (plusp (length octets))
                   (write-string (babel:octets-to-string octets :encoding :utf-8)
                                 out)
                   (setf (fill-pointer octets) 0))))
        (loop while (< i len) do
          (let ((c (char s i)))
            (cond
              ((char= c #\%)
               (when (>= (+ i 3) (1+ len))
                 (error "truncated %-escape in URL ~S" s))
               (let ((octet (parse-integer s :start (1+ i) :end (+ i 3) :radix 16)))
                 (vector-push-extend octet octets))
               (incf i 3))
              ((char= c #\+)
               (flush)
               (write-char #\Space out)
               (incf i))
              (t
               (flush)
               (write-char c out)
               (incf i))))
          finally (flush))))))

(defun safe-resolve-doc-path (doc-param)
  "Resolve DOC-PARAM (a relative path string) against *DOCUMENT-ROOT*,
   ensuring the result stays within the root. Returns the truename
   or NIL if outside the root."
  (let* ((root (truename *document-root*))
         (candidate (merge-pathnames doc-param root)))
    (handler-case
        (let ((real (truename candidate)))
          (when (alexandria:starts-with-subseq
                  (namestring root) (namestring real))
            real))
      (file-error () nil))))

(defun serialize-result (node)
  "Serialise NODE (a node of any navigator backend, or a list of them)
   to an XHTML string. A lone document node is written as it stands;
   anything else is wrapped in an XHTML `div' so multi-node sequences
   round-trip — the htmx consumer swaps the response into outerHTML, so
   the wrapper is not visible structurally as long as the htmx-rewrite
   emits a wrapping <div hx-…>. Only element and text items go inside
   the wrapper.

   Built through the sink protocol into a piece document and written by
   PIECE-TO-XML-STRING: no cxml-stp. Until 2026-10-02 this built and
   serialised an STP tree, over a document parsed into STP — and the
   web system's load graph never brought the STP navigator backend, so
   every request carrying an xpointer signalled
   NAVIGATOR-BACKEND-MISSING and only the whole-document path answered
   (narrative/stp-out-of-core-2026-10)."
  (let ((nodes (cond ((listp node) (remove nil node))
                     (node (list node))
                     (t nil))))
    (if (null nodes)
        ""
        (let ((builder (dom:make-piece-builder)))
          (let ((dom:*sink* builder))
            (if (and (null (rest nodes))
                     (eq (dom:node-type (first nodes)) :document))
                (dom:sink-copy (first nodes))
                (progn
                  (dom:sink-start-element "http://www.w3.org/1999/xhtml" "div" nil)
                  (dolist (n nodes)
                    (when (member (dom:node-type n) '(:element :text))
                      (dom:sink-copy n)))
                  (dom:sink-end-element))))
          (dom:piece-to-xml-string (dom:piece-builder-root builder))))))

(defun make-fragment-app ()
  "Return a Clack handler closure that serves /fragment requests.
   Unknown paths fall through with 404."
  (lambda (env)
    (let ((path (getf env :path-info))
          (method (getf env :request-method)))
      (cond
        ((and (eq method :get) (equal path *fragment-endpoint-path*))
         (handle-fragment-request (getf env :query-string)))
        (t
         '(404 (:content-type "text/plain") ("not found")))))))

(defun malformed-doc-message (condition)
  "What a reply may say about a doc that is not well-formed XML: the
   defect and its byte, from the SCAFFOLD-ERROR CONDITION — never its
   report, which names the file's path on this server."
  (format nil "doc is not well-formed XML: ~A at byte ~D"
          (dom:scaffold-error-message condition)
          (dom:scaffold-error-position condition)))

(defun handle-fragment-request (query-string)
  (let* ((params  (parse-query-string query-string))
         (doc-param (cdr (assoc "doc" params :test #'string=)))
         (xpointer-param (cdr (assoc "xpointer" params :test #'string=))))
    (cond
      ((null doc-param)
       '(400 (:content-type "text/plain")
         ("missing 'doc' query parameter")))
      (t
       (let ((resolved-path (safe-resolve-doc-path doc-param)))
         (cond
           ((null resolved-path)
            '(403 (:content-type "text/plain")
              ("doc resolves outside the configured document root")))
           (t
            (handler-case
                (let* ((doc (dom:parse-file-with-base-uri resolved-path))
                       (result (cond
                                 (xpointer-param
                                  (xpointer:resolve-pointer-string
                                    xpointer-param doc))
                                 (t (dom:document-element doc)))))
                  (cond
                    ((null result)
                     '(404 (:content-type "text/plain")
                       ("xpointer did not resolve")))
                    (t
                     (let ((body (serialize-result result)))
                       `(200 (:content-type "application/xhtml+xml; charset=utf-8"
                              ,@(when *fragment-cache-control*
                                  `(:cache-control ,*fragment-cache-control*)))
                         (,body))))))
              ;; BEFORE the general clause: HANDLER-CASE takes the first
              ;; matching, and XPOINTER-UNRESOLVED is a subtype of
              ;; XPOINTER-ERROR. Added 2026-08-30, when XPointer began
              ;; signalling for a pointer that identifies nothing
              ;; (Framework §3.2/§3.3) instead of returning NIL. Without
              ;; this the `(null result)` 404 below stopped being
              ;; reachable through the pointer path and a fragment that
              ;; simply is not there started reporting 400 Bad Request —
              ;; blaming the caller's syntax for a missing target.
              (xpointer:xpointer-unresolved ()
               '(404 (:content-type "text/plain")
                 ("xpointer did not resolve")))
              (xpointer:xpointer-error (c)
               `(400 (:content-type "text/plain")
                 (,(format nil "xpointer error: ~A" c))))
              ;; The document itself is not well-formed XML: the request
              ;; named a doc that cannot be served as a fragment source.
              ;; Until 2026-10-02 this escaped unhandled (cxml's error,
              ;; then the scaffold reader's). The reply names the defect
              ;; and its byte but not the server path the condition's
              ;; report carries.
              (dom:scaffold-error (c)
               `(400 (:content-type "text/plain")
                 (,(malformed-doc-message c))))
              (file-error ()
               '(404 (:content-type "text/plain")
                 ("doc not found")))))))))))

(defvar *server* nil
  "The running Clack handle, or NIL when stopped.")

(defun start-fragment-server (&key (port 5000)
                                   (document-root *document-root*))
  "Start a Clack server serving the fragment endpoint on PORT,
   resolving doc parameters against DOCUMENT-ROOT. Returns the
   handle."
  (setf *document-root* document-root)
  (setf *server*
        (clack:clackup (make-fragment-app) :port port))
  (format t "~&Fragment server listening on http://localhost:~D~A~%"
          port *fragment-endpoint-path*)
  *server*)

(defun stop-fragment-server ()
  "Stop the server started by START-FRAGMENT-SERVER."
  (when *server*
    (clack:stop *server*)
    (setf *server* nil)
    t))
