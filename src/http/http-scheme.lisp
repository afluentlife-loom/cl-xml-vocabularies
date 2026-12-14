;;;; http-scheme.lisp — an OPTIONAL http: / https: handler for the shared
;;;; resolver (RETRIEVE-RESOURCE, src/fn/uri-schemes.lisp).
;;;;
;;;; The engine resolves every fn: retrieval (fn:doc, fn:unparsed-text,
;;;; fn:stream-available …) and XInclude through one registry of scheme
;;;; handlers; file: and zip parts are built in. This system adds
;;;; http(s): — and ONLY when asked. Loading it registers nothing:
;;;; INSTALL does, UNINSTALL takes it away. That is deliberate. The gate
;;;; loads systems freely, and a handler that registered itself at load
;;;; time would turn every http URI any later suite touched into a
;;;; network call. Offline, the harness's mirror (test/resource-mirror/,
;;;; bound into *URI-RESOURCE-OVERRIDES*) answers instead.
;;;;
;;;; The transport is the system `curl' (uiop:run-program): no HTTP
;;;; client library is installed here, and a new dependency was not what
;;;; the user approved. What the transport says is KEPT — the final
;;;; response's Content-Type, split into media type and charset — because
;;;; an HTTP charset is F&O 3.1 §14.6.1's first source of an
;;;; unparsed-text resource's encoding ("external encoding information").

(defpackage #:cl-xml-vocabularies/http
  (:use #:cl)
  (:export #:install #:uninstall #:installed-p
           #:http-scheme-handler #:fetch #:parse-content-type #:final-header-block))

(in-package #:cl-xml-vocabularies/http)

(defparameter *timeout-seconds* 30
  "curl's --max-time for one retrieval.")

(defclass http-scheme-handler (cl-xml-vocabularies/fn:uri-scheme-handler) ()
  (:documentation "http: and https: through curl; see the file header."))

(defun final-header-block (headers)
  "The LAST response's header lines in HEADERS, the text curl -D writes:
   one block per response, redirects first. (status . alist)."
  (let* ((lines (mapcar (lambda (l) (string-right-trim '(#\Return) l))
                        (uiop:split-string headers :separator '(#\Newline))))
         (starts (loop for l in lines for i from 0
                       when (and (>= (length l) 5) (string= "HTTP/" l :end2 5)) collect i))
         (block (if starts (nthcdr (car (last starts)) lines) lines)))
    (cons (first block)
          (loop for l in (rest block)
                for colon = (position #\: l)
                when colon
                  collect (cons (string-downcase (string-trim " " (subseq l 0 colon)))
                                (string-trim " " (subseq l (1+ colon))))))))

(defun parse-content-type (value)
  "(values media-type charset) of a Content-Type header VALUE."
  (when value
    (let* ((parts (mapcar (lambda (p) (string-trim " " p))
                          (uiop:split-string value :separator '(#\;))))
           (charset (loop for p in (rest parts)
                          for eq = (position #\= p)
                          when (and eq (string-equal "charset" (string-trim " " (subseq p 0 eq))))
                            return (string-trim " \"" (subseq p (1+ eq))))))
      (values (string-downcase (first parts)) charset))))

(defun %status-ok-p (status-line)
  "Is STATUS-LINE a 2xx response?"
  (let ((sp (and status-line (position #\Space status-line))))
    (and sp (< (1+ sp) (length status-line))
         (char= (char status-line (1+ sp)) #\2))))

(defun fetch (uri)
  "URI's RESOURCE, or NIL when the retrieval fails (curl's exit status,
   or a final response that is not 2xx) — a resource error to the
   caller, never a crash."
  (uiop:with-temporary-file (:pathname headers :keep nil)
    (uiop:with-temporary-file (:pathname body :keep nil)
      (let ((status (nth-value 2 (uiop:run-program
                                  (list "curl" "-sSL" "--max-time"
                                        (princ-to-string *timeout-seconds*)
                                        "-D" (namestring headers)
                                        "-o" (namestring body) uri)
                                  :ignore-error-status t))))
        (when (eql status 0)
          (let ((head (final-header-block (uiop:read-file-string headers))))
            (when (%status-ok-p (car head))
              (multiple-value-bind (media-type charset)
                  (parse-content-type (cdr (assoc "content-type" (cdr head) :test #'string=)))
                (cl-xml-vocabularies/fn:make-resource
                 (cl-xml-vocabularies/fn::read-file-octets body)
                 :media-type media-type :charset charset :uri uri)))))))))

(defun trusted-fetch (uri function)
  "FETCH of URI once the read cell trusts the network:
   DOM:*TRUST-LOCAL-FILES* T. NIL trusts no retrieval and a directory only
   local files within it, so either is err:FODC0016 naming FUNCTION, before
   anything is fetched (internal record of 2026-11-09, review decision of 2026-11-09; the shape
   XLINK:*LINKBASE-TRUST* gives a sandboxed host, which `never touches the
   network')."
  (unless (eq cl-xml-vocabularies/dom:*trust-local-files* t)
    (error "err:FODC0016 — ~a: ~a is a network retrieval, and ~s is not T"
           function uri 'cl-xml-vocabularies/dom:*trust-local-files*))
  (fetch uri))

(defmethod cl-xml-vocabularies/fn:handle-resource ((h http-scheme-handler) uri)
  (trusted-fetch uri "http(s) retrieval"))

(defmethod cl-xml-vocabularies/fn::handle-doc-available ((h http-scheme-handler) uri)
  ;; untrusted, nothing is available and nothing is fetched (internal record of 2026-11-09)
  (and (eq cl-xml-vocabularies/dom:*trust-local-files* t) (fetch uri) t))

(defmethod cl-xml-vocabularies/fn::handle-doc ((h http-scheme-handler) uri)
  "A remote document, parsed UNTRUSTED: DOM:*TRUST-EXTERNAL* NIL, whatever
   trust the caller's door is in, so an external subset or entity the
   document names — which the scaffold reader would fetch from the LOCAL
   file system (%READ-EXTERNAL-TEXT) — is refused, FODC0016 at the door.
   Until internal record of 2026-11-09 (review decision of 2026-11-09, B-F8) the parse ran under the trust
   in force, T under 3.1, and a remote document could name a local file."
  (let ((r (trusted-fetch uri "fn:doc")))
    (and r (let ((cl-xml-vocabularies/dom:*trust-external* nil))
             (cl-xml-vocabularies/dom:parse-xml
              (coerce (cl-xml-vocabularies/fn:resource-octets r)
                      '(simple-array (unsigned-byte 8) (*))))))))

(defun install ()
  "Register the handler for http: and https:. Returns T."
  (let ((h (make-instance 'http-scheme-handler)))
    (cl-xml-vocabularies/fn:register-uri-scheme-handler "http" h)
    (cl-xml-vocabularies/fn:register-uri-scheme-handler "https" h))
  t)

(defun uninstall ()
  "Remove the http: and https: handlers INSTALL registered."
  (dolist (scheme '("http" "https"))
    (when (typep (cl-xml-vocabularies/fn:find-uri-scheme-handler scheme) 'http-scheme-handler)
      (cl-xml-vocabularies/fn::unregister-uri-scheme-handler scheme)))
  t)

(defun installed-p ()
  (typep (cl-xml-vocabularies/fn:find-uri-scheme-handler "http") 'http-scheme-handler))
