;;;; uri-schemes.lisp — URI scheme registry + concrete file:// handler
;;;;                    + the spec-level fn: URI functions that route
;;;;                    through it (doc, doc-available, collection,
;;;;                    unparsed-text, unparsed-binary).
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Why a registry rather than function-by-function URI handling
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; XPath/XSLT specifies several URI-resolving functions: doc(),
;;;; collection(), unparsed-text(), unparsed-binary(), doc-available().
;;;; Each takes a URI, each returns content of a different shape (XML
;;;; tree vs sequence vs string vs bytes), but all four share the
;;;; same fundamental dispatch: "what do I do with a URI of THIS
;;;; scheme?"
;;;;
;;;; A URI scheme is a contract about content access:
;;;;
;;;;   file://    bytes from the local filesystem
;;;;   archive:// bytes from inside an in-memory zip archive
;;;;   http://    bytes via an HTTP request (future)
;;;;   git://     blobs from a repository at a ref (future)
;;;;
;;;; Each scheme should know how to satisfy each of the four content
;;;; shapes, with sensible defaults when one isn't applicable. Rather
;;;; than five copies of "if scheme is X then ..." inside each fn:
;;;; function, we have ONE registry mapping scheme → handler, and
;;;; each fn: function dispatches to it. Adding a new scheme
;;;; (archive, http, git, ...) is one new handler class with five
;;;; method definitions; no fn: function is touched.
;;;;
;;;; The query architect's laziness/greediness control happens at
;;;; the URI level (?lazy=true, ?depth=N, ?select=glob) and at the
;;;; handler level (each handler advertises sensible defaults). The
;;;; runtime doesn't try to infer it.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Backwards compatibility
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; The xpath-runtime's :DOCUMENT-RESOLVER slot (added when we built
;;;; cl-archive-xpath) is still the front door for doc()-style
;;;; resolution. The scheme registry plugs in BEHIND that hook: when
;;;; this module is loaded, it installs DISPATCH-URI-RESOLVER as a
;;;; LATE-FALLBACK consulted by resolve-and-parse-document only after
;;;; the runtime's own document-resolver has had a chance to handle
;;;; the URI. Existing callers (cl-archive-xpath, anyone with a
;;;; custom resolver) keep working unchanged; new callers can either
;;;; use the runtime-slot mechanism (single closure) or register a
;;;; scheme handler (multi-scheme, composable).

(in-package #:cl-xml-vocabularies/fn)

;;; ╔══════════════════════════════════════════════════════════════════╗
;;; ║  1. The handler protocol                                         ║
;;; ╚══════════════════════════════════════════════════════════════════╝
;;;
;;; A scheme handler is a CLOS object implementing four generic
;;; functions, one per content shape. Each has a default method
;;; returning NIL, which means "I don't handle this URI for this
;;; content shape" — letting callers fall through to other handlers
;;; or to error.

(defclass uri-scheme-handler ()
  ()
  (:documentation
   "Abstract base for URI scheme handlers. Subclass and define
    methods on the four content-shape generics below.

    Handlers are typically singletons — one shared instance per
    scheme — but can carry per-instance state (a base directory,
    an archive reference, an HTTP session, etc.) when useful."))

(defgeneric handle-doc (handler uri)
  (:documentation
   "Resolve URI as an XML document. Return a document node the
    navigator protocol reads (the built-in handlers parse with the
    scaffold reader), or NIL if this handler doesn't claim the URI.")
  (:method ((h uri-scheme-handler) uri) (declare (ignore uri)) nil))

(defgeneric handle-doc-available (handler uri)
  (:documentation
   "Test whether HANDLE-DOC would succeed without actually parsing.
    Return T, NIL, or :UNKNOWN. Default :UNKNOWN — caller may treat
    that as 'try and see'.")
  (:method ((h uri-scheme-handler) uri) (declare (ignore uri)) :unknown))

(defgeneric handle-collection (handler uri)
  (:documentation
   "Resolve URI as a sequence of items. The shape of each item is
    handler-specific: typically document nodes (as HANDLE-DOC
    returns), but may be URI strings (which the caller then doc()s
    individually) or other
    nodes. Return a sequence (list) or NIL, and a second value FOUND,
    true when URI names a collection the handler has — so an EMPTY one
    (a directory with no matching file) is told from NO collection. A
    handler answering NIL without FOUND maps no collection to URI, and
    fn:collection raises FODC0002 (F&O 3.1 §14.6.3, fn:collection), as
    it does for a URI no handler claims; a non-empty answer is found by
    itself (internal record of 2026-11-27 R6: a NIL read as the empty collection, internal record of 2026-11-27
    F5 and internal record of 2026-11-27 F1).

    Laziness/greediness is the handler's call. The default file://
    handler returns an eager list of pathname URIs; for huge
    directories the URI may carry ?lazy=true to opt in to a
    streaming iterator (when the handler supports it).")
  (:method ((h uri-scheme-handler) uri) (declare (ignore uri)) nil))

(defgeneric handle-unparsed-text (handler uri encoding)
  (:documentation
   "Resolve URI as a string in the given encoding (a keyword like
    :utf-8 or NIL for handler default). Return a string or NIL.")
  (:method ((h uri-scheme-handler) uri encoding)
    (declare (ignore uri encoding))
    nil))

(defgeneric handle-unparsed-binary (handler uri)
  (:documentation
   "Resolve URI as a byte sequence. Return a (vector (unsigned-byte 8))
    or NIL.")
  (:method ((h uri-scheme-handler) uri) (declare (ignore uri)) nil))

(defstruct (resource (:constructor make-resource (octets &key media-type charset uri)))
  "A retrieved resource as a transport delivers it: the OCTETS, and what
   the transport says about them — MEDIA-TYPE and CHARSET (an HTTP
   Content-Type, a mirror's record of one, NIL for a plain file) — and
   the URI it was retrieved as. Decoding is the consumer's business
   (UNPARSED-TEXT-DECODE, a parser), so a transport's charset can reach
   F&O 3.1 §14.6.1's first rule, `external encoding information'."
  octets media-type charset uri)

(defgeneric handle-resource (handler uri)
  (:documentation
   "Retrieve URI as a RESOURCE (octets plus media type and charset), or
    NIL when HANDLER cannot. The shared door RETRIEVE-RESOURCE uses for
    fn:unparsed-text, fn:stream-available and XInclude; a handler that
    implements only the older string-returning generics still serves
    those through them.")
  (:method ((h uri-scheme-handler) uri)
    (declare (ignore uri))
    nil))

;;; ╔══════════════════════════════════════════════════════════════════╗
;;; ║  2. The registry                                                 ║
;;; ╚══════════════════════════════════════════════════════════════════╝

(defvar *uri-scheme-handlers* (make-hash-table :test 'equal)
  "Maps scheme string (lowercase, no trailing colon) to a
   URI-SCHEME-HANDLER instance. Populated via REGISTER-URI-SCHEME-HANDLER.")

(defun register-uri-scheme-handler (scheme handler)
  "Register HANDLER (a URI-SCHEME-HANDLER instance) for SCHEME (a
   string like \"file\" or \"archive\"). Replaces any prior handler
   for that scheme. Returns HANDLER."
  (check-type scheme string)
  (check-type handler uri-scheme-handler)
  (setf (gethash (string-downcase scheme) *uri-scheme-handlers*) handler))

(defun unregister-uri-scheme-handler (scheme)
  "Remove the handler for SCHEME. Returns T if a handler was
   removed, NIL if none was registered."
  (let ((scheme (string-downcase scheme)))
    (when (gethash scheme *uri-scheme-handlers*)
      (remhash scheme *uri-scheme-handlers*)
      t)))

(defun find-uri-scheme-handler (scheme)
  "Return the handler registered for SCHEME, or NIL."
  (and scheme (gethash (string-downcase scheme) *uri-scheme-handlers*)))

(defun parse-uri-scheme (uri)
  "Split URI into (values SCHEME REST). SCHEME is the scheme as a
   lowercase string (without trailing colon), or NIL when URI has
   no scheme. REST is everything after the colon (or the whole URI
   if no scheme).

   Examples:
     'file:///foo'        → 'file' '///foo'
     'archive:///x.docx'  → 'archive' '///x.docx'
     '/path/relative'     → NIL '/path/relative'
     'word/document.xml'  → NIL 'word/document.xml'

   Per RFC 3986, a URI scheme starts with an alphabetic character
   followed by alphanumeric or +.- characters. We accept that shape
   and reject anything that doesn't match — single-letter prefixes
   like 'C:' (Windows path) and false positives are filtered out."
  (let ((colon-pos (position #\: uri)))
    (cond
      ((or (null colon-pos) (zerop colon-pos))
       (values nil uri))
      ((not (alpha-char-p (char uri 0)))
       (values nil uri))
      ((every (lambda (c)
                (or (alphanumericp c) (find c "+-.")))
              (subseq uri 0 colon-pos))
       (values (string-downcase (subseq uri 0 colon-pos))
               (subseq uri (1+ colon-pos))))
      (t (values nil uri)))))

;;; ╔══════════════════════════════════════════════════════════════════╗
;;; ║  3. The dispatcher                                               ║
;;; ╚══════════════════════════════════════════════════════════════════╝
;;;
;;; The dispatcher functions are what fn:doc / fn:collection / etc.
;;; call. They look up the handler for the URI's scheme and invoke
;;; the right content-shape generic. NIL from a handler means "fall
;;; through" — the dispatcher doesn't error; the caller decides
;;; what to do with no result.

(defun dispatch-uri-doc (uri)
  "Look up the scheme handler for URI and ask for an XML document.
   Returns NIL when no handler claims the URI. A foreign document the
   handler answers is admitted (NAV:ADMIT-VALUE, internal record of 2026-11-19): the caller
   gets its own nodes back at the exits (NAV:ORIGIN-VALUE)."
  (multiple-value-bind (scheme rest) (parse-uri-scheme uri)
    (declare (ignore rest))
    (let ((handler (find-uri-scheme-handler scheme)))
      (when handler (cl-xml-vocabularies/dom:admit-value (handle-doc handler uri))))))

(defun dispatch-uri-doc-available (uri)
  (multiple-value-bind (scheme rest) (parse-uri-scheme uri)
    (declare (ignore rest))
    (let ((handler (find-uri-scheme-handler scheme)))
      ;; No handler is :UNKNOWN, not NO: fn:doc falls through to
      ;; RESOLVE-AND-PARSE-DOCUMENT for a scheme-less (relative) URI,
      ;; so doc-available must try the same path — F&O 3.1 §14.6.2,
      ;; "true iff fn:doc($uri) would succeed" (predicate-055,
      ;; document-1202; found by the Rust tier's step 39).
      (if handler (handle-doc-available handler uri) :unknown))))

(defun dispatch-uri-collection (uri)
  "The handler's collection for URI, its foreign documents admitted
   (NAV:ADMIT-VALUE, internal record of 2026-11-19), or NIL when no handler claims the URI;
   and a second value FOUND, true when the handler maps a collection to URI
   — its answer is non-empty, or it said so (HANDLE-COLLECTION's second
   value, internal record of 2026-11-27 R6)."
  (multiple-value-bind (scheme rest) (parse-uri-scheme uri)
    (declare (ignore rest))
    (let ((handler (find-uri-scheme-handler scheme)))
      (when handler
        (multiple-value-bind (items found) (handle-collection handler uri)
          (values (cl-xml-vocabularies/dom:admit-value items)
                  (and (or items found) t)))))))

(defun dispatch-uri-unparsed-text (uri encoding)
  (multiple-value-bind (scheme rest) (parse-uri-scheme uri)
    (declare (ignore rest))
    (let ((handler (find-uri-scheme-handler scheme)))
      (when handler (handle-unparsed-text handler uri encoding)))))

(defun dispatch-uri-unparsed-binary (uri)
  (multiple-value-bind (scheme rest) (parse-uri-scheme uri)
    (declare (ignore rest))
    (let ((handler (find-uri-scheme-handler scheme)))
      (when handler (handle-unparsed-binary handler uri)))))

;;; ╔══════════════════════════════════════════════════════════════════╗
;;; ║  4. The default file:// handler                                  ║
;;; ╚══════════════════════════════════════════════════════════════════╝
;;;
;;; file:// is the universal fallback. It handles three shapes:
;;;
;;;   handle-doc            — parse file as XML via cxml
;;;   handle-collection     — list directory contents matching a glob
;;;   handle-unparsed-text  — read file as string
;;;   handle-unparsed-binary— read file as byte vector
;;;
;;; The collection URI form supports query parameters:
;;;
;;;   file:///path/to/dir/?select=*.docx
;;;   file:///path/to/dir/?select=**/*.xml
;;;   file:///path/to/dir/?select=*.docx&recursive=true
;;;
;;; Default behaviour is non-recursive, returns a list of file:// URIs.
;;; The caller can then iterate and doc() / unparsed-text() each.

(defclass file-scheme-handler (uri-scheme-handler)
  ()
  (:documentation
   "Resolves file:// URIs against the local filesystem.

    Treated as the universal fallback — registered under the
    'file' scheme and consulted by all four content-shape generics.

    Security note: there's no sandboxing here. Callers running
    untrusted XPath expressions should either avoid registering
    this handler, or wrap it with a path-allowlist subclass."))

(defun parse-file-uri (uri)
  "Extract the local pathname from a file:// URI. Returns a CL
   pathname suitable for OPEN/PROBE-FILE.

   Strips the scheme + leading slashes per RFC 8089:
     file:///path/to/file → /path/to/file
     file://localhost/path → /path
     file:/path           → /path  (legacy, also accepted)

   The rule's inverse whole, DOM:FILE-URI-NATIVE-PATH-STRING, as a
   pathname: the authority and the query off (collection handlers parse
   the query themselves before reaching here), every escape decoded (RFC
   3986 §2.1: `dir%20with%20space' is `dir with space'; PATH-TO-FILE-URI
   writes them), and on Windows a first segment that is a drive letter the
   drive (file:///C:/d/a.txt and file://localhost/C:/d/a.txt are
   C:/d/a.txt; until internal record of 2026-12-16 they were /C:/d/a.txt, which Windows reads
   as \\C:\\d\\a.txt and never finds). One algorithm at the DOM layer since
   internal record of 2026-12-17, so the XSD layer below this one reads a file: URI by it too."
  (pathname (cl-xml-vocabularies/dom:file-uri-native-path-string uri)))

(defun file-uri-authority (uri)
  "The authority URI carries when it is read as a file: URI or a
   network-path reference: the text after a leading `//' (following
   `file:' when URI has that scheme) up to the next `/', `?' or `#' —
   \"\" for file:///p, \"localhost\" for file://localhost/p, \"h\" for
   file://h/p and for //h/p. NIL when there is no `//', so no authority
   (file:/p, a relative reference). spec:rfc-3986#section-3.2 (implements)
   “The authority component is preceded by a double slash (\"//\") and is
   terminated by the next slash (\"/\"), question mark (\"?\"), or number
   sign (\"#\") character, or by the end of the URI.”"
  (let ((s (if (and (>= (length uri) 5) (string-equal "file:" uri :end2 5))
               (subseq uri 5)
               uri)))
    (when (and (>= (length s) 2) (string= "//" s :end2 2))
      (subseq s 2 (or (position-if (lambda (c) (find c "/?#")) s :start 2)
                      (length s))))))

(defun local-file-authority-p (authority)
  "Does AUTHORITY (FILE-URI-AUTHORITY's answer) name this machine? Only
   when it is absent, empty or `localhost' (any case: a host name is
   case-insensitive). spec:rfc-3986#section-3.2.2 (implements) “the \"file\"
   URI scheme is defined so that no authority, an empty host, and
   \"localhost\" all mean the end-user's machine”; spec:rfc-8089#section-2
   (implements) “As a special case, the \"file-auth\" rule can match the
   string \"localhost\" that is interpreted as \"the machine from which the
   URI is being interpreted,\" exactly as if no authority were present.”
   Stricter than spec:rfc-8089#section-3 “or a fully qualified domain name
   that resolves to the machine from which the URI is being interpreted”,
   ON PURPOSE: no name is looked up, so no reference a document supplies
   causes a name-resolution query, and every other host name is refused."
  (or (null authority)
      (string= authority "")
      (string-equal authority "localhost")))

(defun network-path-reference-p (uri)
  "Is URI a network-path reference, `//host/…' with no scheme?
   spec:rfc-3986#section-4.2 (implements) “A relative reference that begins
   with two slash characters is termed a network-path reference”. Resolved
   against a file: base it keeps its own authority, so a read door reads it
   as the file: URI `file:' + URI, which meets the same rule
   (REFUSE-REMOTE-FILE-URI)."
  (and (>= (length uri) 2)
       (char= (char uri 0) #\/)
       (char= (char uri 1) #\/)))

(defun refuse-remote-file-uri (uri code function)
  "URI, a file: URI or a network-path reference a read door is about to turn
   into a path, once its authority names this machine (LOCAL-FILE-AUTHORITY-P)
   — else err:CODE, the door's own cannot-retrieve code, naming FUNCTION,
   before any file-system call. Until this rule the authority was dropped,
   so file://otherhost/p and //otherhost/p read the local /p. No reference
   a document or query supplies opens another host's file; a host that
   wants a network location names it itself (a directory root, a resolver)."
  (let ((authority (file-uri-authority uri)))
    (unless (local-file-authority-p authority)
      (error "err:~a — ~a: cannot retrieve ~s: its authority ~s names another host; a file: URI is read only when its authority is empty or \"localhost\""
             code function uri authority)))
  uri)

(defun local-file-uri-p (uri)
  "True when URI, read as a file: URI or a network-path reference, names
   this machine (no authority, an empty one, or `localhost'): the test the
   file: handler's methods ask before they answer, so a refused URI is
   NIL there and each door raises its own cannot-retrieve code."
  (local-file-authority-p (file-uri-authority uri)))

(defun unc-namestring-p (namestring)
  "Does NAMESTRING begin with two separators, `/' or `\\' in any mix? On
   Windows that is a UNC name — \\\\host\\share\\…, which the system resolves
   through its network redirectors — or one of the device namespaces
   (\\\\?\\…, \\\\.\\…): never a path on a local drive."
  (and (>= (length namestring) 2)
       (find (char namestring 0) "/\\")
       (find (char namestring 1) "/\\")
       t))

(defun windows-network-path-p (path &optional (windows (uiop:os-windows-p)))
  "Is PATH, about to be handed to the file system, a network path on Windows:
   its pathname device :UNC (SBCL's reading of a leading pair of
   separators) or its native namestring a UNC name (UNC-NAMESTRING-P)?
   NIL wherever WINDOWS is false — elsewhere a leading `//' is the local
   root. WINDOWS is a parameter, and PATH may be a native namestring, so a
   cell can ask the Windows answer on any host (a POSIX SBCL reads
   //host/share as /host/share: the pathname has lost what Windows sees)."
  (and windows
       (if (stringp path)
           (unc-namestring-p path)
           (or (eq (pathname-device path) :unc)
               (unc-namestring-p (uiop:native-namestring path))))))

(defun network-path-admitted-p (path &optional (windows (uiop:os-windows-p)))
  "May PATH be handed to the file system? Always, unless it is a Windows
   network path (WINDOWS-NETWORK-PATH-P); then only when the host has named
   a directory root that contains it (DOM:*TRUST-LOCAL-FILES* a directory,
   TRUST-ADMITS-PATH-P) — a network location is the host's to configure,
   never a document's or a query's to name. The default T admits none."
  (or (not (windows-network-path-p path windows))
      (let ((trust cl-xml-vocabularies/dom:*trust-local-files*))
        (and trust (not (eq trust t))
             (cl-xml-vocabularies/dom:trust-admits-path-p trust path)))))

(defun refuse-network-path (path code function)
  "PATH once NETWORK-PATH-ADMITTED-P — else err:CODE, the door's own
   cannot-retrieve code, naming FUNCTION, before the file system is asked.
   It closes on Windows what the authority rule cannot see: a file: URI with
   an empty authority whose path begins with two slashes
   (file:////host/share/x) and any path spelt as a UNC name.
   spec:rfc-8089#appendix-E.3.2 (implements) “It also further limits the
   definition of a \"local file URI\" by excluding any file URI with a path
   that encodes a UNC string.”"
  (unless (network-path-admitted-p path)
    (error "err:~a — ~a: cannot retrieve ~a: it is a network path, and no host-configured directory root contains it"
           code function path))
  path)

(defun local-file-uri-path (uri code function)
  "THE READ DOORS' reading of URI — a file: URI, or a network-path reference
   read as `file:' + URI (NETWORK-PATH-REFERENCE-P) — as the local path it
   names (PARSE-FILE-URI), once its authority names this machine
   (REFUSE-REMOTE-FILE-URI) and the path is no Windows network path
   (REFUSE-NETWORK-PATH); each refusal err:CODE naming FUNCTION, before any
   file-system call. Resolve first, then read: a relative reference reaches
   here already resolved."
  (let ((u (if (network-path-reference-p uri) (concatenate 'string "file:" uri) uri)))
    (refuse-network-path (parse-file-uri (refuse-remote-file-uri u code function))
                         code function)))

(defun %file-handler-path (uri)
  "The local path the file: handler's methods read for URI, or NIL when the
   authority rule (LOCAL-FILE-URI-P) or the network-path check
   (NETWORK-PATH-ADMITTED-P) refuses it — a NIL each door turns into its own
   cannot-retrieve code (FODC0002 for fn:doc and fn:collection, FOUT1170 for
   the unparsed-text family) or false (fn:doc-available,
   fn:unparsed-text-available)."
  (when (local-file-uri-p uri)
    (let ((path (parse-file-uri uri)))
      (and (network-path-admitted-p path) path))))

(defun refuse-untrusted-file (path function)
  "PATH, a local file a stylesheet or query asks to read, once
   DOM:*TRUST-LOCAL-FILES* admits it — else err:FODC0016 naming FUNCTION
   (DOM:REFUSE-UNTRUSTED-PATH), before the file is touched. The read cell's
   one door on the fn: side; every fall-through to the file system calls it
   (internal record of 2026-11-09, review decision of 2026-11-09). Under T, the default, it is one test."
  (cl-xml-vocabularies/dom:refuse-untrusted-path cl-xml-vocabularies/dom:*trust-local-files*
                                                 path function
                                                 'cl-xml-vocabularies/dom:*trust-local-files*))

(defun parse-uri-query-params (uri)
  "Extract the ?key=value&... portion of URI as an alist.
   Returns NIL if no query string is present."
  (let ((q (position #\? uri)))
    (when q
      (loop for pair in (cl-ppcre:split "&" (subseq uri (1+ q)))
            for eq-pos = (position #\= pair)
            when eq-pos
              collect (cons (subseq pair 0 eq-pos)
                            (subseq pair (1+ eq-pos)))))))

(defmethod handle-doc ((h file-scheme-handler) uri)
  (let ((path (let ((p (%file-handler-path uri))) (and p (refuse-untrusted-file p "fn:doc")))))
    (when (and path (probe-file path))
      (cl-xml-vocabularies/dom:parse-file-with-base-uri path))))

(defmethod handle-doc-available ((h file-scheme-handler) uri)
  (let ((path (%file-handler-path uri)))
    ;; a path the read cell refuses is not available — fn:doc would raise
    ;; FODC0016 — and is not probed (internal record of 2026-11-09); nor is one on another host
    (and path
         (cl-xml-vocabularies/dom:trust-admits-path-p cl-xml-vocabularies/dom:*trust-local-files* path)
         (probe-file path) t)))

(defun read-file-octets (path)
  "PATH's octets, or err:FOUT1170 when it cannot be read — the one file
   reader the resource layer uses."
  (handler-case
      (with-open-file (s (pathname path) :element-type '(unsigned-byte 8))
        (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
          (read-sequence v s)
          v))
    ;; a STREAM-ERROR too: SBCL opens a DIRECTORY without complaint and
    ;; fails on the read — json-doc('') resolves to the static base's
    ;; directory (QT3 json-doc-error-001, 2026-10-07)
    ((or file-error stream-error) ()
      (error "err:FOUT1170 — cannot retrieve ~a" path))))

(defmethod handle-resource ((h file-scheme-handler) uri)
  (let ((path (let ((p (%file-handler-path uri))) (and p (refuse-untrusted-file p "file: retrieval")))))
    (when (and path (probe-file path))
      (make-resource (read-file-octets path) :uri uri))))

(defmethod handle-unparsed-text ((h file-scheme-handler) uri encoding)
  (let ((path (%file-handler-path uri)))
    (when (and path (probe-file path))
      (with-open-file (s path :direction :input :element-type '(unsigned-byte 8))
        (let* ((bytes (make-array (file-length s) :element-type '(unsigned-byte 8))))
          (read-sequence bytes s)
          (unparsed-text-decode bytes path encoding))))))

(defmethod handle-unparsed-binary ((h file-scheme-handler) uri)
  (let ((path (%file-handler-path uri)))
    (when (and path (probe-file path))
      (with-open-file (s path :direction :input :element-type '(unsigned-byte 8))
        (let ((bytes (make-array (file-length s) :element-type '(unsigned-byte 8))))
          (read-sequence bytes s)
          bytes)))))

(defmethod handle-collection ((h file-scheme-handler) uri)
  (let* ((path (let ((p (%file-handler-path uri)))
                 (and p (refuse-untrusted-file p "fn:collection"))))
         (params (parse-uri-query-params uri))
         (select (cdr (assoc "select" params :test #'string=)))
         (recursive (let ((r (cdr (assoc "recursive" params :test #'string=))))
                      (and r (string-equal r "true")))))
    (when (uiop:directory-exists-p path)
      ;; No select: every FILE. The default was `*', which DIRECTORY reads
      ;; as files with NO type — a directory of a.xml, b.xml, c.xml was an
      ;; empty collection (QT3 collection-010, 2026-10-07). `*.*' also
      ;; returns subdirectories, which are no member resource.
      (let* ((pattern (or select "*.*"))
             (full-pattern (if recursive
                               (merge-pathnames
                                 (concatenate 'string "**/" pattern) path)
                               (merge-pathnames pattern path)))
             (matched (remove-if #'uiop:directory-pathname-p (directory full-pattern))))
        ;; Return list of file:// URIs — the caller doc()s each — and
        ;; FOUND: the directory exists, so an empty list is an empty
        ;; collection; a missing one answers NIL alone (internal record of 2026-11-27 F1)
        ;; (PATH-TO-FILE-URI, the one rendering: file:///C:/… on Windows,
        ;; where `file://' + the namestring put the drive in the authority)
        (values (mapcar #'path-to-file-uri matched)
                t)))))

;;; ╔══════════════════════════════════════════════════════════════════╗
;;; ║  4b. Archive parts — zip:file:/a.zip!/w/d.xml                    ║
;;; ╚══════════════════════════════════════════════════════════════════╝
;;;
;;; One URL parser for BOTH directions (2026-09-16): fn:doc & co. read
;;; a part through the ZIP-SCHEME-HANDLER below, xsl:result-document
;;; writes one through src/xslt/result-delivery.lisp, which used to
;;; own these definitions and now calls them here. Spellings: oXygen's
;;; `zip:file:/a.zip!/w/d.xml' (`jar:' is its alias), and Saxon's
;;; `archive:///a.zip!w/d.xml', which cl-archive-xpath registers its
;;; own reader for when it is loaded (its registration lands later
;;; and wins). PURI parses none of them — `!' is no URI character to
;;; it — so fn:resolve-uri resolves against an archive-part base HERE,
;;; before PURI sees the string.

(defparameter +archive-part-schemes+ '("zip" "jar" "archive")
  "The schemes naming a PART inside a zip archive: `zip:' and `jar:'
   wrap a file URI, oXygen's form (`zip:file:/a.zip!/w/d.xml'); Saxon's
   `archive:' carries the path directly (`archive:///a.zip!w/d.xml').
   Both put `!' between the archive and the part.")

(defun archive-part-scheme-p (scheme)
  (and scheme (member scheme +archive-part-schemes+ :test #'equal) t))

(defun parse-archive-part-uri (uri)
  "URI as (values ARCHIVE-PATHNAME PART-NAME SCHEME) when it names a
   zip archive part in any of +ARCHIVE-PART-SCHEMES+ — PART-NAME with
   no leading slash (`w/d.xml'), NIL when the URI names the archive
   itself (`zip:file:/a.zip!/') — or NIL when it is no archive URI."
  (multiple-value-bind (scheme rest) (parse-uri-scheme uri)
    (when (archive-part-scheme-p scheme)
      (let* ((bang (position #\! rest))
             (archive (if bang (subseq rest 0 bang) rest))
             (part (and bang (string-left-trim "/" (subseq rest (1+ bang)))))
             (path (if (alexandria:starts-with-subseq "file:" archive)
                       (parse-file-uri archive)
                       ;; archive:///path — an empty authority, then the path
                       (parse-file-uri (concatenate 'string "file:" archive)))))
        (values path
                (and part (plusp (length part)) part)
                scheme)))))

(defun make-archive-part-uri (scheme archive-pathname part)
  "The URI for PART of ARCHIVE-PATHNAME in SCHEME's spelling."
  (let ((path (namestring archive-pathname)))
    (if (equal scheme "archive")
        (format nil "archive://~a!~a" path part)
        (format nil "~a:file:~a!/~a" scheme path part))))

(defun merge-part-path (base-part href)
  "HREF (a relative reference) merged onto BASE-PART (the base URI's
   part, `w/x/' or `w/x/d.xml') the way RFC 3986 section 5.2 merges
   paths: the base's last segment dropped, `.' and `..' removed."
  (let* ((base-dir (let ((slash (and base-part (position #\/ base-part :from-end t))))
                     (if slash (subseq base-part 0 (1+ slash)) "")))
         (raw (concatenate 'string base-dir href))
         (out nil))
    (dolist (seg (uiop:split-string raw :separator "/"))
      (cond ((or (equal seg "") (equal seg ".")))
            ((equal seg "..") (pop out))
            (t (push seg out))))
    (format nil "~{~a~^/~}" (nreverse out))))

(defun resolve-against-archive-part (relative base)
  "RELATIVE resolved against BASE when BASE names an archive part or
   an archive (the zip: / jar: / archive: forms): the part path merged
   (MERGE-PART-PATH), the archive and the spelling kept. NIL when BASE
   is no archive URI, so the caller falls through to RFC 3986."
  (multiple-value-bind (archive part scheme) (parse-archive-part-uri base)
    (and archive
         (make-archive-part-uri scheme archive (merge-part-path part relative)))))

(defclass zip-scheme-handler (uri-scheme-handler)
  ()
  (:documentation
   "Reads the four content shapes out of a zip archive PART named by a
    zip: / jar: / archive: URI (2026-09-16). A document parsed from a
    part carries the part's URI as its base URI, so a relative
    reference from inside it (fn:resolve-uri, xsl:include) stays in
    the archive. Every call opens the archive afresh; fn:doc's own
    per-execution cache keeps a document parsed once per transform.
    No sandboxing, as the file handler: an untrusted expression can
    name any readable archive."))

(defun %archive-part-octets (uri)
  "The octets of the part URI names, or NIL when the archive or the
   part is absent."
  (multiple-value-bind (archive part) (parse-archive-part-uri uri)
    (when (and archive part (probe-file (refuse-untrusted-file archive "archive part retrieval")))
      (zip:with-zipfile (zf archive)
        (let ((entry (zip:get-zipfile-entry part zf)))
          (and entry (zip:zipfile-entry-contents entry)))))))

(defmethod handle-doc ((h zip-scheme-handler) uri)
  (let ((octets (%archive-part-octets uri)))
    (when octets
      (let ((doc (cl-xml-vocabularies/dom:parse-xml octets)))
        (setf (cl-xml-vocabularies/dom:base-uri doc) uri)
        doc))))

(defmethod handle-doc-available ((h zip-scheme-handler) uri)
  ;; an archive the read cell refuses holds no available part (internal record of 2026-11-09)
  (let ((archive (parse-archive-part-uri uri)))
    (and archive
         (cl-xml-vocabularies/dom:trust-admits-path-p cl-xml-vocabularies/dom:*trust-local-files* archive)
         (%archive-part-octets uri) t)))

(defmethod handle-resource ((h zip-scheme-handler) uri)
  (let ((octets (%archive-part-octets uri)))
    (and octets (make-resource octets :uri uri))))

(defmethod handle-unparsed-text ((h zip-scheme-handler) uri encoding)
  (let ((octets (%archive-part-octets uri)))
    (and octets (unparsed-text-decode octets uri encoding))))

(defmethod handle-unparsed-binary ((h zip-scheme-handler) uri)
  (%archive-part-octets uri))

(defmethod handle-collection ((h zip-scheme-handler) uri)
  "Every entry of the archive as a part URI in the same spelling —
   for `zip:file:/a.zip!/' and for `zip:file:/a.zip' alike — in archive
   order (ZIP-ORDER:DO-ZIP-ENTRIES), on every host (internal record of 2026-12-14)."
  (multiple-value-bind (archive part scheme) (parse-archive-part-uri uri)
    (declare (ignore part))
    (when (and archive (probe-file (refuse-untrusted-file archive "fn:collection")))
      (let (names)
        (zip:with-zipfile (zf archive)
          (cl-xml-vocabularies/zip-order:do-zip-entries (name entry zf)
            (declare (ignore entry))
            (push name names)))
        ;; …and FOUND: the archive exists (internal record of 2026-11-27 R6)
        (values (mapcar (lambda (name) (make-archive-part-uri scheme archive name))
                        (nreverse names))
                t)))))

;;; ╔══════════════════════════════════════════════════════════════════╗
;;; ║  5. The fn: URI functions                                        ║
;;; ╚══════════════════════════════════════════════════════════════════╝
;;;
;;; XPath 2.0+ gives us five URI-resolving functions. We define each
;;; here as a thin dispatcher. fn:document is already defined in
;;; context.lisp (XSLT 1.0 legacy semantics); fn:doc is the XPath
;;; 2.0 cleaner sibling.

(defun %override-entry (uri)
  "URI's entry in *URI-RESOURCE-OVERRIDES* — a path, or a plist with
   :path :media-type :charset — or NIL. The ONE read of the variable
   (URI-OVERRIDE, URI-OVERRIDE-METADATA; xquery context-table cites it)."
  (cdr (assoc uri *uri-resource-overrides* :test #'string=)))

(defun uri-override (uri)
  "The local path *URI-RESOURCE-OVERRIDES* maps URI onto, or NIL. An
   entry is (uri . path), or (uri :path P :media-type M :charset C)
   when the mirror knows what a transport would have said about the
   resource (URI-OVERRIDE-METADATA)."
  (let ((e (%override-entry uri)))
    (if (and (consp e) (keywordp (car e))) (getf e :path) e)))

(defun uri-override-metadata (uri)
  "(values media-type charset) an override entry records for URI, or
   NIL — what the transport said when the mirrored copy was fetched."
  (let ((e (%override-entry uri)))
    (when (and (consp e) (keywordp (car e)))
      (values (getf e :media-type) (getf e :charset)))))

(defun %absolutized-against-static-base (uri)
  "URI resolved against the static base URI, as a string, when URI is
   relative and the base is an absolute URI; NIL otherwise — including
   when fn:resolve-uri refuses the pair (FORG0002: `invalidURI%gg'),
   which here means only that no mapping can be keyed by it: the caller
   then finds none and raises its own FODC0002 or FOUT1170. The one
   resolution %OVERRIDE-KEY and %DECLARED-COLLECTION share, and the one
   discharge (registry: \"static-base absolutization\")."
  (unless (parse-uri-scheme uri)
    (let ((base (static-base-uri-string)))
      (when (and base (parse-uri-scheme base))
        (let ((abs (handler-case (fn:|resolve-uri| uri base) (error () nil))))
          (and abs (if (xt:typed-value-p abs) (xt:tv-value abs) abs)))))))

(defun %override-key (uri)
  "The key under which *URI-RESOURCE-OVERRIDES* holds URI: URI as written,
   or — for a relative URI — URI resolved against the static base URI
   (F&O 3.1 §14.6.1 resolves $href against the base URI from the static
   context), or NIL. A mirror is keyed by ABSOLUTE URIs, so until
   2026-10-07 a relative reference under a non-file static base (QT3's
   <static-base-uri uri=\"http://www.w3.org/fots/unparsed-text/\"/>) never
   found its resource; nor did the empty reference, which resolves to the
   base itself (fn-unparsed-text-027/028/031/032 and their -lines and
   -available twins)."
  (if (uri-override uri)
      uri
      (let ((abs (%absolutized-against-static-base uri)))
        (and abs (uri-override abs) abs))))

(defun relative-reference-pathname (uri)
  "The relative pathname a schemeless URI reference names: its %HH
   escapes decoded (RFC 3986 section 2.1: `%23' is the octet `#'), as
   PARSE-FILE-URI decodes a file: URI's path, and read as a NATIVE
   namestring, so that a decoded `*' or `?' is a character of the name
   and no wildcard. F&O 3.1 §14.6.1 resolves $href against the static
   base URI; it is a URI reference there, not a file name. Until
   2026-10-08 the reference was merged undecoded, so
   json-doc('…/n_structure_trailing_%23.json') looked for a file named
   with a percent sign (JSONTestSuite n_structure_trailing_%23)."
  (uiop:parse-native-namestring (%percent-decode uri)))

(defun retrieve-resource (uri)
  "URI as a RESOURCE, or NIL when nothing can retrieve it — THE shared
   resolver behind fn:unparsed-text, fn:stream-available and XInclude.
   In order:
   1. *URI-RESOURCE-OVERRIDES* — a harness's or sandbox's MIRROR: a
      local file standing for URI, with the media type and charset a
      transport reported when the copy was fetched (URI-OVERRIDE-
      METADATA);
   2. the handler registered for URI's scheme (HANDLE-RESOURCE): file:
      and zip parts built in, http(s): from the optional
      cl-xml-vocabularies/http system;
   3. a schemeless URI resolved against the runtime's base (F&O 3.1
      §14.6.1 resolves $href against the static base URI)."
  (let* ((key (%override-key uri))
         (path (and key (uri-override key))))
    (if path
        (multiple-value-bind (media-type charset) (uri-override-metadata key)
          (make-resource (read-file-octets path)
                         :media-type media-type :charset charset :uri key))
        (let* ((scheme (parse-uri-scheme uri))
               (handler (and scheme (find-uri-scheme-handler scheme))))
          (cond
            (handler (handle-resource handler uri))
            ;; a network-path reference keeps its authority when resolved
            ;; against a file: base, so it is that file: URI, which the file:
            ;; handler reads only when the authority names this machine
            ;; (%FILE-HANDLER-PATH); until then //host/p merged as /host/p
            ((network-path-reference-p uri)
             (handle-resource (find-uri-scheme-handler "file")
                              (concatenate 'string "file:" uri)))
            ((not (position #\: uri))
             (let ((base (static-base-local-path)))
               (when base
                 (let ((p (merge-pathnames (relative-reference-pathname uri) base)))
                   (when (and (network-path-admitted-p p)
                              (probe-file (refuse-untrusted-file p "file: retrieval")))
                     (make-resource (read-file-octets p) :uri uri))))))
            (t nil))))))

(defun doc-from-override (uri)
  "Parse (with caching) the local fixture an override maps URI to — URI
   as written, or a relative URI resolved against the static base
   (%OVERRIDE-KEY, the key RETRIEVE-RESOURCE uses too): doc(\"catalog.xml\")
   under the static base http://www.w3.org/2010/09/qt-fots-catalog/Walmsley/
   names the source mapped at that absolute URI (QT3 Walmsley d1e11215
   and four more, 2026-10-07). The document URI recorded is that
   absolute one."
  (let* ((key (%override-key uri))
         (path (and key (uri-override key))))
    (when path
      (or (gethash key *doc-by-uri-cache*)
          (setf (gethash key *doc-by-uri-cache*)
                (record-document-uri
                  (cl-xml-vocabularies/dom:parse-file-with-base-uri (pathname path))
                  key))))))

(defun note-available-document (doc)
  "Make DOC, a document node that was not fetched by fn:doc — the
   principal source of a transformation — the node fn:doc answers for
   its document URI in this execution scope (*DOCUMENTS-BY-URI*), under
   the URI fn:document-uri reports. Nothing for a non-document or one
   with no URI."
  (when (and *documents-by-uri* doc (cl-xml-vocabularies/dom:node-p doc)
             (eq (cl-xml-vocabularies/dom:node-type doc) :document))
    (let ((u (fn:|document-uri| doc)))
      (when u (setf (gethash (documents-by-uri-key (%doc-identity-key (%doc-cache-key (xt:tv-value u))))
                                 *documents-by-uri*) doc)))))

(defun %doc-cache-key (uri)
  "The execution-scope cache key fn:doc files URI under: a RELATIVE
   reference keys as the path it resolves to against the static base,
   anything else as written. Two modules' `doc('data.xml')' are two
   documents when their static bases differ (an included module's is
   its own — `(:static-base-uri URI ir)'); keyed as written, the
   second call answered the first's."
  (let ((base (and (plusp (length uri))
                   (not (position #\: uri))
                   (char/= (char uri 0) #\/)
                   (static-base-local-path))))
    (if base (namestring (merge-pathnames uri base)) uri)))

(defun %doc-identity-key (absolute)
  "The name fn:doc files the document of ABSOLUTE (%DOC-CACHE-KEY's answer) under
   in the execution-scope cache (*DOCUMENTS-BY-URI*): the file's TRUENAME when
   ABSOLUTE, a path or a file: URI, names a local file, else ABSOLUTE as it stands.
   F&O 3.1 §14.6.1 fn:doc: `Two calls on this function return the same document
   node if the same URI Reference (after resolution to an absolute URI Reference)
   is supplied to both calls' — and `v.xml' resolved against the static base and
   `file:///…/v.xml' are that one reference spelled two ways; and `the same document
   node may be returned if the implementation can determine that the two arguments
   refer to the same resource', which the truename determines. Keyed as spelled until
   internal record of 2026-12-06, doc('v.xml') is doc('file:///…/v.xml') was false; and fn:document,
   which keyed by the truename on a path of its own, answered a third node for the
   file: spelling (XSLT 3.0 §20.1 fn:document passes the URI to fn:doc). The file
   system is asked only for a path or a file: URI, and only while every local file
   is trusted (DOM:*TRUST-LOCAL-FILES* T, the default): under a narrower trust the
   spelling stands, and the read that follows meets the trust check itself
   (%DOCUMENT-PATH). UIOP:PROBE-FILE* answers NIL for what names no file."
  (let ((scheme (parse-uri-scheme absolute)))
    (or (and (plusp (length absolute))
             (or (null scheme) (equal scheme "file"))
             (eq cl-xml-vocabularies/dom:*trust-local-files* t)
             (let ((path (uiop:probe-file* (%document-path absolute))))
               (and path (namestring path))))
        absolute)))

(defun resource-identity (uri)
  "URI — an absolute URI, a path, or a relative reference with nothing to
   resolve it against — as the one string XSLT 3.0 §25.2's two rules
   compare (*WRITTEN-RESULT-URIS*): a file: URI or a path as file:///PATH,
   its authority dropped, its percent-escapes decoded and written again
   one way (PATH-TO-FILE-URI) and its dot segments removed — RFC 3986
   §6.2.2's syntax-based normalisation, so that a.xml, ./a.xml,
   sub/../a.xml and a%2Exml against one base are one URI; a relative
   reference its dot segments removed; any other URI as written. A URI
   alone: the file system is not asked, so two names of one file on a
   case-insensitive volume stay two (XSLT 3.0 §25.2 lets an
   implementation report those, and does not require it)."
  (let ((u (xdm-uri uri)))
    (cond ((null u) nil)
          ((and (>= (length u) 5) (string-equal "file:" u :end2 5))
           (let ((s (subseq u 5)))
             (when (and (>= (length s) 2) (string= "//" s :end2 2))
               (setf s (subseq s (or (position #\/ s :start 2) (length s)))))
             (let ((q (position-if (lambda (c) (find c "?#")) s)))
               (when q (setf s (subseq s 0 q))))
             (path-to-file-uri (%remove-dot-segments (%percent-decode s)))))
          ((null (parse-uri-scheme u)) (%remove-dot-segments u))
          (t u))))

(defun refuse-read-of-written-resource (uri function)
  "XTDE1500 when URI, a reference FUNCTION is about to read — resolved as
   fn:doc resolves it (%DOC-CACHE-KEY: a relative one against the static
   base) — names a resource this transformation's xsl:result-document has
   written (*WRITTEN-RESULT-URIS*). XSLT 3.0 §25.2: `It is a dynamic error
   for a stylesheet to write to an external resource and read from the
   same resource during a single transformation, if the same absolute URI
   is used to access the resource in both cases.' The other order, a write
   of a URI read earlier, is XSLT::%REFUSE-WRITE-OF-READ-RESOURCE's.
   Nothing outside a transformation, nor before its first write."
  (when (and *written-result-uris*
             (plusp (hash-table-count *written-result-uris*))
             (stringp uri) (plusp (length uri))
             (gethash (resource-identity (%doc-cache-key uri)) *written-result-uris*))
    (error "err:XTDE1500 — ~a: ~s was written by xsl:result-document in this ~
            transformation, and may not be read in it" function uri)))

(defun %refuse-invalid-doc-uri (uri who)
  "FODC0005 when URI is no valid URI reference — F&O 3.1 §14.6.1: \"If
   $uri is not a valid URI reference, an error is raised [err:FODC0005]\".
   A backslash is never one (a Windows path, `c:\\my\\doc\\books.xml',
   XSLT30TS stream-006 / non-stream-006), nor is a reference whose
   first segment starts with a colon (QT3 K2-SeqDocFunc-14, doc(':/')),
   nor anything %URI-REFERENCE-VALID refuses. An archive-part form
   (`zip:file:/a.zip!/…') is this engine's own and PURI cannot read it,
   so it passes. The engine attempted every such string as a path and
   answered FODC0002 until 2026-10-05."
  (unless (or (archive-part-scheme-p (parse-uri-scheme uri))
              (and (not (find #\\ uri))
                   (not (and (plusp (length uri)) (char= (char uri 0) #\:)))
                   (%uri-reference-valid uri)))
    (error "err:FODC0005 — ~a: ~s is not a valid URI reference" who uri)))

(defun %doc-with-fragment (uri hash)
  "fn:doc of URI, whose fragment identifier starts after position HASH.
   F&O 3.1 §14.6.1: \"The effect of a fragment identifier in the
   supplied URI is implementation-defined. One possible interpretation
   is to treat the fragment identifier as an ID attribute value, and to
   return a document node having the element with the selected ID value
   as its only child.\" That interpretation, read the way fn:document
   reads one (%DOCUMENT-FRAGMENT: a bare NCName is an XPointer shorthand
   pointer, the element whose ID it is). xsl:source-document obtains its
   document \"the same as for the doc function\", so
   `href=\"NEWS.xml#V1.79.1_Tools\"' is that section (XSLT30TS
   docbook-003/004, 2026-10-05; the whole reference went to the file
   system and failed FODC0002). An ID nothing carries is the empty
   sequence; any other fragment form is not recognised, FODC0002.
   Cached under the WHOLE reference: the same URI is the same document."
  (let ((key (documents-by-uri-key (%doc-cache-key uri)))
        (fragment (subseq uri (1+ hash))))
    (unless (%ncname-p fragment)
      (error "err:FODC0002 — fn:doc: the fragment identifier ~s is not a ~
              shorthand pointer (an NCName), the only kind recognised"
             fragment))
    (or (and *documents-by-uri* (gethash key *documents-by-uri*))
        (let* ((whole (fn:|doc| (subseq uri 0 hash)))
               (found (and whole (fn:|id| fragment whole)))
               (element (if (listp found) (first found) found))
               (doc (and element
                         (let ((builder (cl-xml-vocabularies/dom:make-piece-builder)))
                           (cl-xml-vocabularies/dom:pb-append-copy builder element)
                           (cl-xml-vocabularies/dom:piece-builder-root builder)))))
          (when doc
            (record-document-uri doc uri)
            (when *documents-by-uri*
              (setf (gethash key *documents-by-uri*) doc)))
          doc))))

(defun %doc-string (uri)
  "fn:doc of the string URI, once FN:|DOC| has ruled out the empty
   reference and an invalid one: a fragment identifier through
   %DOC-WITH-FRAGMENT (an archive-part form is the engine's own and
   keeps its `#'), else the execution-scope cache, then the override,
   the scheme dispatch and the file system. Split from FN:|DOC|
   2026-10-05 when the fragment arm took it into the CC band."
  ;; Only a reference the FILE SYSTEM answers — no scheme, or file: — is
  ;; read this way. A scheme with its own handler keeps its own fragment
  ;; semantics: rev: refuses one (FODC0005, the revision-URI suite), an
  ;; xpointer-carrying scheme resolves `#variable(…)' itself (the iri
  ;; suite), an archive part is the engine's own form. Taking every `#'
  ;; here turned both suites red (gate x30-next2, 2026-10-05).
  (let ((hash (position #\# uri))
        (scheme (parse-uri-scheme uri)))
    (when (and hash (or (null scheme) (equal scheme "file")))
      (return-from %doc-string (%doc-with-fragment uri hash))))
  ;; THE EXECUTION-SCOPE CACHE IS CONSULTED FIRST, ahead of the
  ;; override. It used to come second, which mattered once source
  ;; documents began to be PREPROCESSED (XSLT 3.0 §4.4 — see
  ;; *SOURCE-DOCUMENT-PREPROCESS*): the override path returned
  ;; before the cache was ever written, so an overridden document
  ;; was re-derived per call and `doc($u) is doc($u)' would have
  ;; failed the moment preprocessing produced a new tree. Within one
  ;; execution the override mapping does not change, so the cached
  ;; document IS the one the override would have produced; reading
  ;; the cache first costs nothing and makes identity hold for every
  ;; retrieval path alike.
  ;;
  ;; ABSOLUTE is the URI recorded for fn:document-uri: a relative
  ;; reference as the path %DOC-CACHE-KEY resolves it to — F&O 3.1 §2.6,
  ;; document-uri is "an absolute URI". Recorded as written until
  ;; 2026-10-06, so doc('a.xml')/document-uri() was "a.xml", and an
  ;; xsl:result-document writing back to it was not seen to name the
  ;; resource read (XSLT30TS error-1500a, XTDE1500).
  ;; KEY is the file's truename when ABSOLUTE names a local file
  ;; (%DOC-IDENTITY-KEY): one file, one document, however it is spelled
  ;; — and fn:document's read is this one (internal record of 2026-12-06).
  (let* ((absolute (%doc-cache-key uri))
         (key (documents-by-uri-key (%doc-identity-key absolute))))
  ;; a URI this transformation has written is XTDE1500 (XSLT 3.0 §25.2),
  ;; ahead of the cache: internal record of 2026-11-30
  (refuse-read-of-written-resource uri "fn:doc")
  (or (and *documents-by-uri* (gethash key *documents-by-uri*))
      (let ((doc (preprocess-source-document
                  ;; F&O 3.1 §14.6.1: FODC0002 "if the resource cannot be
                  ;; retrieved or cannot be parsed successfully as XML";
                  ;; the parser's own refusal escaped uncoded until
                  ;; 2026-10-07 (QT3 fn-doc-35, malformed UTF-8), its
                  ;; reason kept in the message.
                  (handler-case
                      (or (doc-from-override uri)
                          (record-document-uri
                           ;; A file: URI's file is read before any resolver
                           ;; (internal record of 2026-12-01, decision of 2026-11-29) — but the host's
                           ;; :DOCUMENT-RESOLVER is the caller's allow-list,
                           ;; which the read cell (DOM:*TRUST-LOCAL-FILES*)
                           ;; does not close (internal record of 2026-11-09, review decision of 2026-11-09):
                           ;; a path the cell refuses is the resolver's to
                           ;; answer, and FODC0016 only when it declines.
                           ;; fn:document asked the resolver first until
                           ;; internal record of 2026-12-06 routed it through this read
                           ;; (internal record of 2026-12-06).
                           (or (handler-case (dispatch-uri-doc uri)
                                 (cl-xml-vocabularies/dom:path-untrusted (c)
                                   (or (%resolver-document uri) (error c))))
                               ;; Fall through to legacy resolution for non-schemed
                               ;; URIs or when no handler claimed the scheme.
                               (resolve-and-parse-document uri))
                           absolute))
                    (cl-xml-vocabularies/dom:scaffold-error (c)
                      (error "err:FODC0002 — fn:doc: ~S is not well-formed XML: ~A" uri c))))))
        ;; RECORDED AGAIN, against the preprocessed node. Stripping
        ;; builds a new piece document, and fn:document-uri reads
        ;; *DOCUMENT-URIS* by node identity — so the tree the caller
        ;; is handed must be the one carrying the URI, not the
        ;; unstripped original that no longer escapes.
        (when doc (record-document-uri doc absolute))
        (when (and doc *documents-by-uri*)
          (setf (gethash key *documents-by-uri*) doc))
        doc))))

(defun %eqname-lexical-p (s)
  "Is S an EQName — a URIQualifiedName `Q{uri}local' or a QName `prefix:local'
   / `local' (each part an NCName, %NCNAME-P)? spec:fn-40#func-parse-xml “fn:parse-xml”: the
   xsd-validation option's `type' form is err:FODC0008 `if the string that
   follows \"type\" is not a valid EQName' (QT4 parse-xml-438, `type ?????';
   afl-fl C4, 2026-10-12)."
  (let ((close (and (> (length s) 2) (string= "Q{" s :end2 2) (position #\} s))))
    (if close
        (%ncname-p (subseq s (1+ close)))
        (let ((colon (position #\: s)))
          (if colon
              (and (%ncname-p (subseq s 0 colon)) (%ncname-p (subseq s (1+ colon))))
              (%ncname-p s))))))

(defun %xml-parse-option-names (document-p xslt-document)
  "The option names %XML-PARSE-OPTIONS' caller's section describes: XSLT
   4.0 spec:xslt-40#func-document “fn:document”'s (XSLT-DOCUMENT: fn:doc's with base-uri and
   schema, X42b), spec:fn-40#func-doc “fn:doc”'s (DOCUMENT-P), else
   spec:fn-40#func-parse-xml “fn:parse-xml”'s. Split out of %XML-PARSE-OPTIONS by the CC ratchet."
  (cond
    (xslt-document
     '("base-uri" "trust-external" "dtd-validation" "stable" "strip-space"
       "xinclude" "xsd-validation" "use-xsi-schema-location" "schema"
       "retain-location"))
    (document-p
     '("trust-external" "dtd-validation" "stable" "strip-space" "xinclude"
       "xsd-validation" "use-xsi-schema-location" "retain-location"))
    (t
     '("base-uri" "dtd-validation" "strip-space" "trust-external" "xinclude"
       "xsd-validation" "use-xsi-schema-location" "retain-location"))))

(defun %xml-parse-unsupported (map function xsd xsi schema xslt-document)
  "What of the options MAP asks this processor cannot do, as the message
   its caller's err:FODC0013 gives — or NIL. Split out of
   %XML-PARSE-OPTIONS by the CC ratchet (X42b, 2026-10-17). DTD validation
   is not among them since DTD validation V4 (2026-10-18): it is read as
   :DTD-VALIDATION and done (%REFUSE-DTD-INVALID). Nor, since 2026-10-20,
   an explicit trust-external false: the one fetch point refuses
   (%WITH-EXTERNAL-TRUST), so it is no longer FODC0013's `this processor's
   XML parser cannot refuse external resources'.

   fn:document's XSD validation (XSLT-DOCUMENT) is a validated copy —
   spec:xslt-40#func-document “fn:document”, `The effect of requesting validation is the same as
   invoking the document function without validation, and then applying
   the instruction xsl:copy-of to the result' — which this processor has
   (*DOCUMENT-VALIDATION-HOOK*); with the xsi: schemas, fn:doc's own
   validation (*XSD-VALIDATION-HOOK*, %DOCUMENT-WITH-OPTIONS) where that
   layer is installed; not a schema chosen by role. Until 2026-10-29 the
   xsi: request was refused here even with the hook installed (XSLT 4.0
   document-4065; internal record of 2026-10-29 S5)."
  (declare (ignore map function))
  (cond ((and xslt-document xsd (string/= xsd "skip") xsi (null *xsd-validation-hook*))
         "XSD validation with use-xsi-schema-location was requested; this processor validates against the static context's schemas only")
        ((and xslt-document schema (plusp (length schema)))
         "a schema chosen by role was requested; this processor validates against the static context's schemas only")
        ((and (not xslt-document) xsd (string/= xsd "skip") (null *xsd-validation-hook*))
         "XSD validation while parsing was requested; this processor validates only through a validate expression")))

(defun %xml-parse-options (options function &key document-p xslt-document)
  "The $options of fn:doc / fn:doc-available (DOCUMENT-P) or fn:parse-xml /
   fn:parse-xml-fragment, spec:fn-40#func-doc “fn:doc” and spec:fn-40#func-parse-xml “fn:parse-xml”, read once for all
   four (afl-fl C4, 2026-10-12): a plist (:STRIP-SPACE :ALL|:NONE|:CONDITIONAL
   :XINCLUDE B :DTD-VALIDATION B :BASE-URI S :UNSUPPORTED MESSAGE), or NIL
   for no options.
   Unknown keys and mistyped values are err:XPTY0004 (%OPTIONS-MAP and the
   typed readers, spec:fn-40#options “Options”); an xsd-validation value outside
   skip/strict/lax/`type Q{…}…' is err:FODC0008 (`if the value of the
   xsd-validation option is not one of the permitted values').

   WHAT THIS PROCESSOR CANNOT DO IS SAID, NOT IGNORED — :UNSUPPORTED names
   it and the caller raises err:FODC0013 (`if processor does not have access
   to an XML parser supporting the requested options, for example the
   ability to perform DTD validation or XInclude processing or to prevent
   access to external entities'; fn:doc-available answers false): XSD
   validation where no layer installed *XSD-VALIDATION-HOOK* (with it,
   :XSD-VALIDATION and :USE-XSI-SCHEMA-LOCATION are read and done,
   %XSD-VALIDATED; item 03, 2026-10-20). trust-external is :TRUST-EXTERNAL, T or NIL
   when given, :ABSENT when not, and %WITH-EXTERNAL-TRUST applies it at
   the one fetch point. DECIDED 2026-10-20 (David, issue #30, `yes, go
   ahead as suggested'; docs/backlog/dtd-validation.xhtml, the FODC0016
   doors): under 4.0 an ABSENT trust-external means FALSE — the draft's
   default, by #30's rule that trust only gets stricter inward — and a
   needed external resource is err:FODC0016; under 3.1 nothing changes.
   That replaces the older decision recorded here (afl-fl, 2026-10-12): an
   absent trust-external kept this engine's reading of external entities,
   the backwards-compatible behaviour the draft allowed `when no explicit
   options are supplied', and an explicit false was FODC0013, the scaffold
   reader then having no way to refuse. retain-location may be ignored (`The implementation may
   ignore the request'); use-xsi-schema-location only matters to XSD
   validation; stable is honoured by returning the same node. dtd-validation
   is DONE, since DTD validation V4 (2026-10-18): :DTD-VALIDATION, which
   fn:doc, fn:document and fn:parse-xml answer with err:FODC0007 for an
   invalid document (%REFUSE-DTD-INVALID); fn:parse-xml-fragment ignores it
   (F&O 4.0: `DTD validation is not invoked (an external general parsed
   entity cannot contain a DOCTYPE declaration').
"
  (let ((map (%options-map options (%xml-parse-option-names document-p xslt-document) function)))
    (when map
      (let ((xsd (%option-string map "xsd-validation" function))
            (strip (%option-string map "strip-space" function '("all" "none" "conditional")))
            (xsi (%option-boolean map "use-xsi-schema-location" function nil))
            (schema (and xslt-document (%option-string map "schema" function))))
        (%option-boolean map "retain-location" function nil)
        (when (or document-p xslt-document) (%option-boolean map "stable" function t))
        (when (and xsd (not (member xsd '("skip" "strict" "lax") :test #'string=))
                   (not (and (> (length xsd) 5) (string= "type " xsd :end2 5)
                             (%eqname-lexical-p (string-trim " " (subseq xsd 5))))))
          (error "err:FODC0008 — ~a: ~s is not a permitted value of the xsd-validation option"
                 function xsd))
        (list :strip-space (cond ((null strip) (if (or document-p xslt-document) :conditional :none))
                                 ((string= strip "all") :all)
                                 ((string= strip "none") :none)
                                 (t :conditional))
              :xinclude (%option-boolean map "xinclude" function nil)
              :dtd-validation (%option-boolean map "dtd-validation" function nil)
              :base-uri (and (not document-p) (%option-string map "base-uri" function nil "xs:anyURI"))
              :xsd-validation (and xsd (string/= xsd "skip") xsd)
              :use-xsi-schema-location xsi
              :trust-external (%option-boolean map "trust-external" function :absent)
              :unsupported (%xml-parse-unsupported map function xsd xsi schema xslt-document))))))

(defvar *external-trust-door* nil
  "True inside a door %WITH-EXTERNAL-TRUST has opened: a door entered from
   another with no options of its own (fn:doc-available's fetch through
   fn:doc, fn:doc with options re-entering fn:doc) inherits the outer
   decision instead of making the default one again.")

(defun external-refusal-code (condition &optional code-30)
  "The code a door raises CONDITION, a refused fetch
   (DOM:EXTERNAL-RESOURCE-UNTRUSTED), under — the level in force
   (CK:*LANGUAGE-VERSION*) deciding (decision of 2026-12-01, internal record of 2026-12-01):

   - the condition's own code when it is not FODC0016: an unbased
     identifier's FODC0002 (internal record of 2026-11-22), at every level;
   - FODC0016 under 4.0, F&O 4.0's code, spec:fn-40#func-doc “fn:doc”:
     `A dynamic error is raised [err:FODC0016] if external resources are
     required (for example, external entities) that are not available
     because the trust-external option is not set to true' — a code F&O
     3.1 does not define;
   - otherwise CODE-30, the code the door's own 3.0 specification gives a
     resource that cannot be retrieved: F&O 3.1's FODC0002 at fn:doc and
     its kin, spec:fn-31#func-doc “fn:doc”: `A dynamic error is raised
     [err:FODC0002] if the resource cannot be retrieved or cannot be parsed
     successfully as XML'; XSLT 3.0's XTSE0165 at an xsl:include or
     xsl:import module (XSLT::%PARSE-MODULE).

   A door whose 3.0 specification defines no code for a refused fetch
   names no CODE-30 and keeps FODC0016: fn:parse-xml (F&O 3.1's FODC0006
   is for a string that is not well-formed), XLink, the principal source.
   Until internal record of 2026-12-01 every door raised FODC0016 at every level."
  (let ((own (cl-xml-vocabularies/dom:external-resource-refusal-code condition)))
    (cond ((string/= own "FODC0016") own)
          ((eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0) own)
          (code-30 code-30)
          (t own))))

(defun %with-external-trust (opts function fetch &key (refused nil refused-p) code-30)
  "FETCH called under the trust-external OPTS asks (%XML-PARSE-OPTIONS'
   :TRUST-EXTERNAL; OPTS NIL is no options), bound for the one fetch point
   as DOM:*TRUST-EXTERNAL*. spec:fn-40#func-doc “fn:doc” and spec:fn-40#func-parse-xml “fn:parse-xml”: `A dynamic
   error is raised [err:FODC0016] if external resources are required (for
   example, external entities) that are not available because the
   trust-external option is not set to true.'

   An ABSENT option is false under 4.0 (CK:*LANGUAGE-VERSION* :4.0) and true
   under 3.1, where nothing changes; inside another door it inherits that
   door's decision (*EXTERNAL-TRUST-DOOR*). The trust bound is the request
   AND the trust already in force: an inner scope may make trust stricter,
   never looser (David, 2026-10-20, issue #30). A refused fetch
   (DOM:EXTERNAL-RESOURCE-UNTRUSTED) is err:FODC0016 naming FUNCTION — or,
   given REFUSED, that value (fn:doc-available's false). Under 3.1 a door
   that gives CODE-30 raises that instead (EXTERNAL-REFUSAL-CODE: fn:doc's
   and fn:document's FODC0002; internal record of 2026-12-01). Its extent is an
   ENGINE door (DOM:*ENGINE-REFUSAL-DOOR*): a host door inside it —
   DOM:PARSE-XML — lets the refusal reach this one as itself (internal record of 2026-11-22).

   And under the validation policy OPTS give the read (%WITH-OPTIONS-READ-POLICY):
   this is the one function fn:doc, fn:document, fn:doc-available and fn:parse-xml
   all call with their options, and every read a call makes runs inside it
   (internal record of 2026-12-07, decision of 2026-12-07)."
  (let ((requested (getf opts :trust-external :absent))
        (read (lambda () (%with-options-read-policy opts fetch))))
    (if (and (eq requested :absent) *external-trust-door*)
        (funcall read)
        (handler-case
            (let ((*external-trust-door* t)
                  (cl-xml-vocabularies/dom:*engine-refusal-door* t)
                  (cl-xml-vocabularies/dom:*trust-external*
                    (and cl-xml-vocabularies/dom:*trust-external*
                         (if (eq requested :absent)
                             (not (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0))
                             requested))))
              (funcall read))
          (cl-xml-vocabularies/dom:external-resource-untrusted (c)
            (if refused-p
                refused
                ;; FODC0016, CODE-30 under 3.1 (internal record of 2026-12-01), or an unbased
                ;; identifier's FODC0002 (internal record of 2026-11-22)
                (error "err:~a — ~a: ~a" (external-refusal-code c code-30) function c)))))))

(defun nested-code-trusted-p (options function)
  "Whether the code FUNCTION (fn:transform, fn:load-xquery-module) loads
   runs with its caller's trust: the `trusted' option of OPTIONS (a map, or
   a one-item sequence of one). spec:fn-40#func-transform “fn:transform” and
   spec:fn-40#func-load-xquery-module “fn:load-xquery-module” declare it
   `Type: xs:boolean' (%OPTION-BOOLEAN: XPTY0004 otherwise) with `Default:
   false()' — under 4.0 an ABSENT option is false; under 3.1, whose option
   tables have no such key, the option is not read and the nested code keeps
   the caller's trust, the reading the trust-external option has (David,
   2026-10-20, issue #30; internal record of 2026-11-09, review decision of 2026-11-09)."
  (if (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
      (let* ((options (if (and (consp options) (null (cdr options))) (car options) options))
             (requested (if options (%option-boolean options "trusted" function :absent) :absent)))
        ;; xs:boolean admits no empty sequence: present and empty is the
        ;; coercion's XPTY0004, not absence (internal record of 2026-11-15: QT4
        ;; fn-load-xquery-module-523)
        (when (and (eq requested :absent)
                   (xm:xdm-map-p options)
                   (nth-value 1 (xm:map-lookup options "trusted")))
          (coded-error "err:XPTY0004 — ~a: the option \"trusted\" must be an xs:boolean, not the empty sequence"
                 function))
        (if (eq requested :absent) nil requested))
      t))

(defun %untrusted-function-item (fi)
  "A copy of the function item FI that runs FI at the strictest trust
   (DOM:CALL-WITH-NESTED-CODE-TRUST NIL) WHENEVER it is invoked: its name,
   arity, signature and annotations are FI's, its body a closure over FI.
   Equivalent only to itself, as a closure with no description is. A marked
   item marked again only narrows what is already NIL.

   The door runs both ways, because trust is the CODE's —
   spec:xquery-40#id-security-resources “External Resources and Security”:
   `The static context includes a boolean property called trusted', and
   untrusted code may reach only what has `been made explicitly available
   by a trusted caller'. So a function item in ARGS — a callback, doc#1 —
   runs at the trust of the caller that passed it
   (MARK-CALLER-FUNCTION-ITEMS), and one in the RESULT — an inline
   function, doc(?), function-lookup(#fn:doc, 1) the untrusted code made —
   is marked as the item itself is (internal record of 2026-11-15: QT4 fn-load-xquery-module-518,
   -522, -533, -534, -574)."
  (let ((marked (copy-xpath-function-item fi)))
    (setf (xpath-function-item-body marked)
          (lambda (&rest args)
            (let ((caller (cl-xml-vocabularies/dom:current-code-trust)))
              (mark-untrusted-function-items
               (cl-xml-vocabularies/dom:call-with-nested-code-trust
                nil (lambda ()
                      (invoke-function-item
                       fi (mapcar (lambda (a) (mark-caller-function-items a caller)) args)))))))
          (xpath-function-item-closure-env marked) nil
          (xpath-function-item-equivalence marked) nil)
    marked))

(defun %map-function-items (value wrap)
  "VALUE with every function item in it replaced by (FUNCALL WRAP item):
   the items of a sequence, the values of a map and the members of an
   array, at any depth. Anything else is VALUE's own, and a sequence, map or
   array holding no function item comes back as itself. The one walk both
   edges of the trust door take (MARK-UNTRUSTED-FUNCTION-ITEMS,
   MARK-CALLER-FUNCTION-ITEMS; internal record of 2026-11-15)."
  (labels ((walk (v)
             (cond ((xpath-function-item-p v) (values (funcall wrap v) t))
                   ((xm:xdm-map-p v) (walk-map v))
                   ((and (vectorp v) (not (stringp v))) (walk-items v (coerce v 'list) (lambda (l) (coerce l 'vector))))
                   ((consp v) (walk-items v v #'identity))
                   (t (values v nil))))
           (walk-items (v items rebuild)
             (let ((changed nil))
               (let ((out (mapcar (lambda (x) (multiple-value-bind (y c) (walk x) (when c (setf changed t)) y))
                                  items)))
                 (if changed (values (funcall rebuild out) t) (values v nil)))))
           (walk-map (m)
             (let ((b (xm:make-map-builder)) (changed nil))
               (xm:do-map (k x m)
                 (multiple-value-bind (y c) (walk x)
                   (when c (setf changed t))
                   (xm:map-builder-put b k y)))
               (if changed (values (xm:map-builder-finish b) t) (values m nil)))))
    (values (walk value))))

(defun mark-untrusted-function-items (value)
  "VALUE, an XDM value UNTRUSTED nested code hands back to its caller, with
   every function item in it replaced by one that runs at the strictest
   trust whenever invoked (%UNTRUSTED-FUNCTION-ITEM): the items of a
   sequence, the values of a map and the members of an array, at any depth
   (%MAP-FUNCTION-ITEMS). Anything else — nodes, atomic items, lazy ranges —
   is VALUE's own, and a map or array holding no function item comes back
   as itself. F&O 4.0's `trusted' option bounds what the nested code may
   reach; a function it returns is the nested code, so the caller invoking
   it later cannot run it at the caller's own trust (decision of 2026-11-09,
   internal record of 2026-11-09; fn:load-xquery-module's functions are marked the same way by
   MODULE-FUNCTION-ITEM)."
  (%map-function-items value #'%untrusted-function-item))

(defun mark-caller-function-items (value trust)
  "VALUE, an XDM value a caller hands INTO untrusted code — an argument of
   a marked function item, a value of fn:load-xquery-module's options —
   with every function item in it replaced by a copy that runs at TRUST
   (DOM:CURRENT-CODE-TRUST, captured at the door) whenever invoked, so a
   callback or a doc#1 keeps the trust of the code that made it.
   spec:xquery-40#id-security-resources “External Resources and Security”:
   untrusted code is `unable to access external resources unless these have
   been made explicitly available by a trusted caller' (internal record of 2026-11-15: QT4
   fn-load-xquery-module-518, -532, -574, -605). The copy is equivalent only
   to itself, as %UNTRUSTED-FUNCTION-ITEM's is.

   It is the same door the other way: its ARGS come from the untrusted
   code, so a function item among them — the module's own doc#1 — is
   marked untrusted (MARK-UNTRUSTED-FUNCTION-ITEMS), and its RESULT goes
   back into it, marked at TRUST again (QT4 fn-load-xquery-module-573)."
  (%map-function-items
   value
   (lambda (fi)
     (let ((marked (copy-xpath-function-item fi)))
       (setf (xpath-function-item-body marked)
             (lambda (&rest args)
               (mark-caller-function-items
                (cl-xml-vocabularies/dom:call-with-code-trust
                 trust (lambda ()
                         (invoke-function-item fi (mapcar #'mark-untrusted-function-items args))))
                trust))
             (xpath-function-item-closure-env marked) nil
             (xpath-function-item-equivalence marked) nil)
       marked))))

(defun %strip-all-whitespace (doc)
  "DOC with every whitespace-only text node removed `unless … within the
   scope of the attribute xml:space=\"preserve\"' — spec:fn-40#func-parse-xml “fn:parse-xml”'s
   strip-space \"all\" (the XSD-validation exception cannot arise: this
   processor does not validate while parsing, %XML-PARSE-OPTIONS). Built by
   the one filtered copy the XSLT strip uses, DOM:PB-FILTERED-BLIT, with the
   \"all\" decision as its KEEP-P; the closest xml:space decides
   (%INHERITED-XML-ATTRIBUTE). The copy keeps DOC's base URI (afl-fl C4,
   2026-10-12)."
  (let ((builder (cl-xml-vocabularies/dom:make-piece-builder)))
    (cl-xml-vocabularies/dom:pb-filtered-blit
     builder doc
     :keep-p (lambda (node)
               (or (not (eq (cl-xml-vocabularies/dom:node-type node) :text))
                   (find-if-not (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return)))
                                (cl-xml-vocabularies/dom:string-value node))
                   (let ((parent (cl-xml-vocabularies/dom:parent-node node)))
                     (and parent
                          (equal (%inherited-xml-attribute parent "space") "preserve"))))))
    (let ((copy (cl-xml-vocabularies/dom:piece-builder-root builder))
          (base (cl-xml-vocabularies/dom:base-uri doc)))
      (when base (setf (cl-xml-vocabularies/dom:base-uri copy) base))
      copy)))

(defun %xinclude-element-p (doc)
  "Does DOC hold an xi:include element (XInclude's namespace,
   http://www.w3.org/2001/XInclude)? The question spec:fn-40#func-parse-xml “fn:parse-xml”'s
   xinclude option turns on: `If there are xi:include elements and no
   XInclude processor is available then a dynamic error is raised'
   (%REFUSE-UNEXPANDED-XINCLUDE, afl-fl C4, 2026-10-12); and whether
   there is anything for %EXPAND-XINCLUDE to expand (internal record of 2026-11-26)."
  (block found
    (walk-all-nodes doc
                    (lambda (node)
                      (when (and (eq (cl-xml-vocabularies/dom:node-type node) :element)
                                 (equal (cl-xml-vocabularies/dom:local-name node) "include")
                                 (equal (cl-xml-vocabularies/dom:namespace-uri node)
                                        "http://www.w3.org/2001/XInclude"))
                        (return-from found t))))
    nil))

(defun %refuse-unexpanded-xinclude (doc function)
  "err:FODC0013 when DOC holds an xi:include element (%XINCLUDE-ELEMENT-P)
   and the xinclude option asked for it to be expanded while no XInclude
   processor is installed (*XINCLUDE-HOOK* NIL: an image without the
   XInclude system; %EXPAND-XINCLUDE). A document with no xi:include is
   unaffected by the option. DOC is returned (afl-fl C4, 2026-10-12;
   every image refused so until internal record of 2026-11-26)."
  (when (%xinclude-element-p doc)
    (error "err:FODC0013 — ~a: the document has an xi:include element and this processor has no XInclude processor"
           function))
  doc)

(defun %expand-xinclude (doc base-uri function)
  "DOC with its xi:include elements expanded, as the xinclude option of
   spec:fn-40#func-doc “fn:doc” and spec:fn-40#func-parse-xml “fn:parse-xml”
   asks: `Any xi:include elements are expanded.' By the XInclude processor
   the XInclude system installs (*XINCLUDE-HOOK*), BASE-URI the base its
   hrefs resolve against and FUNCTION the door in its errors; without one,
   err:FODC0013 (%REFUSE-UNEXPANDED-XINCLUDE). A document holding no
   xi:include is DOC itself: there is nothing to expand.

   Called inside the door's %WITH-EXTERNAL-TRUST: the processor fetches
   each included resource only as trust-external and the read cell admit
   (F&O 4.0's trust-external covers `documents referenced using …
   XInclude elements'), so a refused fetch is err:FODC0016 at the door
   (internal record of 2026-11-26, decision of 2026-11-25)."
  (cond ((not (%xinclude-element-p doc)) doc)
        (*xinclude-hook* (funcall *xinclude-hook* doc base-uri function))
        (t (%refuse-unexpanded-xinclude doc function))))

(defun %refuse-dtd-invalid (why function)
  "err:FODC0007 when WHY, a DTD invalidity (DOM:DTD-INVALIDITY), is not NIL.
   spec:fn-40#func-doc “fn:doc”: `A dynamic error is raised [err:FODC0007] if DTD
   validation is carried out and the supplied content is not valid against
   the relevant DTD.'"
  (when why
    (error "err:FODC0007 — ~a: the document is not valid against its DTD: ~a" function why)))

(defvar *document-variants* (host:make-hash-table* :test #'eq :weakness :key)
  "A document fn:doc returned -> plist of the variants its options ask for
   (:ALL its strip-space \"all\" copy, :NONE its unstripped twin where a host
   strips by default). spec:fn-40#func-doc “fn:doc”: with stable true `two calls on this
   function within the same execution scope return the same document node
   if … the same values for the other options are supplied to both calls'
   — so a variant is made once per document and handed back after; keyed
   weakly on the document, it lives as long as the execution scope's own
   cache keeps that document (afl-fl C4, 2026-10-12).")

(defvar *dtd-valid-documents* (host:make-hash-table* :test #'eq :weakness :key :synchronized t)
  "The documents a validating fetch (%WITH-DTD-VALIDATION) read and judged
   valid. A later call with dtd-validation that finds one in the execution
   scope's cache needs no second reading: fn:doc-available(U, V) then
   fn:doc(U, V) parse once (streamed validation SD2b, 2026-10-19). Keyed
   weakly on the node, so it lives as long as the document does.")

(defun %dtd-resource-how (uri &optional (route :doc))
  "(values HOW PATH) for the resource URI names, under the dtd-validation
   option, asked of the sources the fetch asks IN THE FETCH'S ORDER, so the
   document judged is the document returned (internal record of 2026-12-01, decision of 2026-11-29):
   HOW :READ when a file this processor reads answers (PATH), the one kind
   it validates; :RESOLVER when the runtime's document resolver answers a
   document for URI; :MISSING otherwise — a resolver that declines (NIL)
   leaves the engine's own resolution, and the fetch's err:FODC0002 for a
   resource that cannot be retrieved (spec:fn-40#func-doc “fn:doc”).

   ROUTE names the fetch. :DOCUMENT, fn:document's (RESOLVE-AND-PARSE-
   DOCUMENT): the resolver first, through the function that fetch asks it
   through (%RESOLVER-DOCUMENT), then the file. :DOC, fn:doc's and
   fn:doc-available's (%DOC-STRING), asks two sources ahead of those: an
   override's fixture (DOC-FROM-OVERRIDE), then a file: URI's file (the
   file: scheme handler). Another scheme's handler (zip:, jar:, archive:,
   rev:) is not asked: :MISSING, its document fetched unjudged (internal record of 2026-12-01
   F1). Until internal record of 2026-12-01 the file came first for both routes, so a URI a
   resolver and a file both answered was judged as the file and returned
   from the resolver, and an override's fixture was fetched unjudged; until
   internal record of 2026-11-29 the resolver's presence was read and its answer never asked
   (internal record of 2026-11-27 F2, decision of 2026-11-28)."
  (let* ((key (and (eq route :doc) (%override-key uri)))
         (fixture (and key (uri-override key)))
         (scheme (parse-uri-scheme uri)))
    (cond (fixture (values :read (pathname fixture)))
          ((and (eq route :doc) scheme (string-equal scheme "file")
                (probe-file (%document-path uri)))
           (values :read (%document-path uri)))
          ((%resolver-document uri) (values :resolver nil))
          (t (let ((path (%document-path uri)))
               (if (probe-file path) (values :read path) (values :missing nil)))))))

(defun %dtd-resource-invalidity (uri)
  "(values WHY HOW) for the resource URI names, judged by the validating
   reader (DOM:DTD-INVALIDITY) over the file itself: HOW :READ with WHY its
   invalidity or NIL, :RESOLVER when the document resolver supplies it
   (no file this processor reads; asked where fn:doc's fetch asks it,
   %DTD-RESOURCE-HOW), :MISSING otherwise. Judged before the document is fetched, because a document a
   non-validating read refuses may still be judged — XML 1.0's erratum E13,
   `Even internal parameter entity references are enough to make undeclared
   entities into mere validity errors rather than well-formedness errors'
   (W3C rmt-e3e-13) — and then fetched as it always is: the tree is the same
   tree, since validation decides only accept or refuse and XDM 4.0 keeps
   no attribute types (DTD validation V4, 2026-10-18)."
  (multiple-value-bind (how path) (%dtd-resource-how uri)
    (values (and (eq how :read) (cl-xml-vocabularies/dom:dtd-invalidity (pathname path))) how)))

(defun %with-dtd-validation (uri function fetch &optional (route :doc))
  "The document FETCH (a function of no arguments) reads for URI, judged
   against its DTD DURING that read: the dtd-validation option of fn:doc
   and fn:document. spec:fn-40#func-doc “fn:doc”: `A dynamic error is raised
   [err:FODC0007] if DTD validation is carried out and the supplied
   content is not valid against the relevant DTD.' The fetch's parse is a
   validating one (DOM:*DTD-VALIDATION-SINK*, streamed validation step D4),
   whose refusal leaves before the document is cached; a document this
   execution scope already holds was parsed without one, and is judged by
   the separate reading (DOM:DTD-INVALIDITY). A document only a resolver
   supplies — it answers one for URI — no file this processor reads, is
   err:FODC0013; a missing file a resolver declines is the fetch's
   err:FODC0002 (%DTD-RESOURCE-HOW). FUNCTION names the caller, ROUTE its
   fetch — :DOC for fn:doc's, :DOCUMENT for fn:document's — whose sources
   %DTD-RESOURCE-HOW asks in that fetch's order (internal record of 2026-12-01)."
  (multiple-value-bind (how path) (%dtd-resource-how uri route)
    (case how
      (:resolver
       (error "err:FODC0013 — ~a: DTD validation of ~s: this processor validates the documents it reads from files"
              function uri))
      (:read
       (let* ((judged nil)
              (doc (let ((cl-xml-vocabularies/dom:*dtd-validation-sink*
                           (lambda (findings)
                             (setf judged t)
                             (%refuse-dtd-invalid (cl-xml-vocabularies/dom:dtd-findings-invalidity findings)
                                                  function))))
                     (funcall fetch))))
         (cond (judged (when doc (setf (gethash doc *dtd-valid-documents*) t)))
               ;; already in the scope: judged when it was read, or not
               ((and doc (gethash doc *dtd-valid-documents*)))
               (t (%refuse-dtd-invalid (cl-xml-vocabularies/dom:dtd-invalidity (pathname path)) function)))
         doc))
      (t (funcall fetch)))))

(defun %xsd-validated (doc opts function)
  "DOC as OPTS' xsd-validation asks (%XML-PARSE-OPTIONS' :XSD-VALIDATION,
   NIL for skip): the validated copy *XSD-VALIDATION-HOOK* answers, else
   DOC. spec:fn-40#func-doc “fn:doc” and spec:fn-40#func-parse-xml “fn:parse-xml”, `the same as invoking the doc
   function without validation, and then applying an XQuery validate
   expression to the result, with corresponding options' — so after the
   parse and its whitespace options; an invalid document is the hook's
   err:FODC0014. FUNCTION names the caller (item 03, 2026-10-20)."
  (let ((xsd (getf opts :xsd-validation)))
    (if (and doc xsd *xsd-validation-hook*)
        (funcall *xsd-validation-hook* doc xsd (getf opts :use-xsi-schema-location) function)
        doc)))

(defun %doc-with-options (uri opts)
  "fn:doc(URI, $options) for OPTS, %XML-PARSE-OPTIONS' plist: err:FODC0013
   for what this processor cannot do, then the document fn:doc(URI) returns
   as %APPLY-DOC-OPTIONS shapes it and %XSD-VALIDATED validates it."
  (when (getf opts :unsupported)
    (error "err:FODC0013 — fn:doc: ~a" (getf opts :unsupported)))
  (%xsd-validated
   (%apply-doc-options (if (getf opts :dtd-validation)
                           (%with-dtd-validation uri "fn:doc" (lambda () (fn:|doc| uri)))
                           (fn:|doc| uri))
                       uri opts "fn:doc")
   opts "fn:doc"))

(defun %apply-doc-options (doc uri opts function)
  "DOC, the document read from URI, as OPTS ask: as it is for strip-space
   \"conditional\" (the default: a host's external control, XSLT's
   xsl:strip-space, is already applied by PREPROCESS-SOURCE-DOCUMENT); for
   \"none\" under such a host the document read without it; for \"all\"
   every whitespace-only text node stripped (%STRIP-ALL-WHITESPACE); and
   with xinclude true its xi:include elements expanded (%EXPAND-XINCLUDE,
   against the document's own base URI) BEFORE \"all\" strips it, so the
   included content is stripped too (internal record of 2026-11-26; err:FODC0013 until then).
   Variants are made once per document (*DOCUMENT-VARIANTS*), so `doc($u,
   $o) is doc($u, $o)' holds and different strip-space or xinclude values
   give different nodes (QT4 fn-doc-40-043, fn-doc-40-044). Shared by
   fn:doc and XSLT's fn:document, whose options are fn:doc's (X42b,
   2026-10-17); FUNCTION names the caller in its errors."
  (let ((strip (getf opts :strip-space)))
    (flet ((variant (doc key make)
             (or (getf (gethash doc *document-variants*) key)
                 (let ((v (funcall make)))
                   (setf (getf (gethash doc *document-variants*) key) v)
                   v))))
      (when doc
        (let* ((read (if (and (eq strip :none) *source-document-preprocess*)
                         (variant doc :none (lambda ()
                                              (let ((*source-document-preprocess* nil)
                                                    (*documents-by-uri* nil))
                                                (fn:|doc| uri))))
                         doc))
               (expanded (if (getf opts :xinclude)
                             (variant read :xinclude
                                      (lambda ()
                                        (%expand-xinclude read (cl-xml-vocabularies/dom:base-uri read)
                                                          function)))
                             read)))
          (if (eq strip :all)
              (variant expanded :all (lambda () (%strip-all-whitespace expanded)))
              expanded))))))

(defun %document-with-options (doc uri opts)
  "DOC, a document fn:document read from URI, as its options map OPTS asks
   (%XML-PARSE-OPTIONS :XSLT-DOCUMENT): fn:doc's options
   (%APPLY-DOC-OPTIONS — spec:xslt-40#func-document “fn:document”'s table is spec:fn-40#func-doc “fn:doc”'s with
   base-uri and schema), then xsd-validation through
   *DOCUMENT-VALIDATION-HOOK*. The validated copy is made once per document
   and mode (*DOCUMENT-VARIANTS*), so stable's `multiple calls return the
   same document node' holds for it too (X42b, 2026-10-17).

   With use-xsi-schema-location true the validation is fn:doc's
   (%XSD-VALIDATED, *XSD-VALIDATION-HOOK*): spec:xslt-40#func-document “fn:document” gives
   fn:document fn:doc's options, and spec:fn-40#func-doc “fn:doc”'s
   use-xsi-schema-location, `XSD validation uses the schema components
   referenced using xsi:schemaLocation or xsi:noNamespaceSchemaLocation
   attributes in addition to the schema components present in the static
   context', has its one owner there, which assembles them (internal record of 2026-10-29 S5,
   2026-10-29)."
  (let ((doc (%apply-doc-options doc uri opts "fn:document"))
        (xsd (getf opts :xsd-validation)))
    (cond ((or (null doc) (null xsd)) doc)
          ((and (getf opts :use-xsi-schema-location) *xsd-validation-hook*)
           (%xsd-validated doc opts "fn:document"))
          ((null *document-validation-hook*)
           (error "err:FODC0013 — fn:document: XSD validation needs an XSLT transformation"))
          ;; the validated copies under one variant key, by mode string
          (t (let ((hit (assoc xsd (getf (gethash doc *document-variants*) :xsd) :test #'string=)))
               (if hit
                   (cdr hit)
                   (let ((copy (funcall *document-validation-hook* doc xsd)))
                     (push (cons xsd copy) (getf (gethash doc *document-variants*) :xsd))
                     copy)))))))

(defun %doc-of (uri)
  "fn:doc(URI) with no options, inside FN:|DOC|'s %WITH-EXTERNAL-TRUST
   (split from FN:|DOC| 2026-10-20); a URI it rewrites goes round FN:|DOC|
   again, which inherits the decision."
  (cond
    ((null uri) nil)
    ;; The EMPTY reference under a stamped static base — an xml:base, or
    ;; an included module's own (`(:static-base-uri URI ir)', a STRING in
    ;; the runtime's slot) — is THAT base: doc('') in an included module
    ;; is the included module (XSLT30TS document-1003/1004). Decided
    ;; before the cache, whose "" entry is the principal's.
    ((and (stringp uri) (zerop (length uri))
          *xpath-runtime* (stringp (xpath-runtime-xslt-base-uri *xpath-runtime*)))
     (fn:|doc| (xpath-runtime-xslt-base-uri *xpath-runtime*)))
    ((and (stringp uri) (%refuse-invalid-doc-uri uri "fn:doc") nil))
    ((stringp uri) (%doc-string uri))
    ((cl-xml-vocabularies/dom:node-p uri)
     (fn:|doc| (cl-xml-vocabularies/dom:string-value uri)))
    ;; An xs:anyURI — fn:resolve-uri's own result — promotes to the
    ;; xs:string $uri declares (XPath 3.1 §B.1 URI type promotion;
    ;; XSLT30TS document-0701, doc(resolve-uri(…))).
    ((and (xt:typed-value-p uri) (stringp (xt:tv-value uri)))
     (fn:|doc| (xt:tv-value uri)))
    (t (error "fn:doc: ~S is not a URI" uri))))

(defun fn:|doc| (uri &optional options)
  ;; node-safe: takes a URI/string argument; the node
  ;; protocol appears only to PRODUCE or to accept a node as a
  ;; convenience whose atomization is the same string.
  "fn:doc($uri as xs:string?) as document-node()?
   F&O 3.1 §14.6.1. Resolves URI to an XML document tree.

   Empty/NIL URI returns NIL (XSLT 1.0's document('') self-reference
   is fn:document specific; fn:doc has no special-case for empty
   URI). A URI with no scheme falls through to the runtime's
   document-resolver, then to the file-based fallback in
   resolve-and-parse-document.

   spec:fn-40#func-doc “fn:doc”'s $options (a 4.0 host only — the 3.1 signature refuses
   fn:doc#2, XPST0017): read by %XML-PARSE-OPTIONS, applied by
   %DOC-WITH-OPTIONS (afl-fl C4, 2026-10-12). They are read before the
   empty-sequence answer, so a mistyped option is refused even for ().
   The read is made under trust-external (%WITH-EXTERNAL-TRUST: absent is
   false under 4.0, and a needed external resource is err:FODC0016;
   2026-10-20) — under 3.1 F&O 3.1's err:FODC0002, the resource that
   cannot be retrieved (EXTERNAL-REFUSAL-CODE; internal record of 2026-12-01)."
  (let ((opts (and options (%xml-parse-options options "fn:doc" :document-p t))))
    (%with-external-trust opts "fn:doc"
                          (lambda ()
                            (if opts
                                (and uri (%doc-with-options uri opts))
                                (%doc-of uri)))
                          :code-30 "FODC0002")))

(defun fn:|default-collation| ()
  "fn:default-collation() as xs:string — F&O 3.1 §15.7:
   'Returns the value of the default collation property from the
   static context.'

   Reads COLLATION:*DEFAULT-COLLATION*, the carrier the XSLT compiler
   ([xsl:]default-collation, XSLT 3.0 §3.4) and the XQueryX translator
   (DefaultCollationDecl, XQuery 3.1 §4.4) stamp each expression with. Until
   2026-09-02 this returned the codepoint URI as a literal — its own
   docstring said the static context carried no override, and that
   was true because no carrier existed; XSLT30TS collations-1004/1005
   pin both halves (implicit default, and first recognised of a list)."
  (cl-xml-vocabularies/collation:default-collation-uri))

(defun %stamp-static-base (doc &optional base-uri)
  "DOC, with the static base URI of the call recorded as its base URI, and
   returned. F&O 3.1 §14.7.1: the static base URI of the fn:parse-xml call
   is used \"as the base URI of the document node that is returned\", and
   F&O 3.1 §14.7.2 says the same of fn:parse-xml-fragment. The base is
   recorded in the form the runtime stores it, so fn:base-uri renders it
   through XDM-URI exactly as fn:static-base-uri does and the two compare
   equal (QT3 parse-xml-007). Until 2026-10-10 neither door set it.

   And its document URI ABSENT: F&O 3.1 §14.7.1 `The document URI of the
   returned node is ·absent·.' FN:|document-uri| answers a parsed
   document's base URI unless the document is marked
   DOM:CONSTRUCTED-DOCUMENT-P — the flag whose one reader is that
   function, meaning `no document URI however good its base' — so the
   base stamped here would otherwise have become its document URI too
   (QT3 parse-xml-011 went red that way while this was written).

   BASE-URI, when given, is spec:fn-40#func-parse-xml “fn:parse-xml”'s base-uri option, which
   `Determines the base URI … It defaults to the static base URI of the
   function call' (afl-fl C4, 2026-10-12)."
  (let ((b (or base-uri (and *xpath-runtime* (xpath-runtime-xslt-base-uri *xpath-runtime*)))))
    (when b
      (setf (cl-xml-vocabularies/dom:base-uri doc) (if (pathnamep b) (namestring b) b)))
    (setf (cl-xml-vocabularies/dom:constructed-document-p doc) t)
    doc))

(defun %parse-xml-text (s)
  "S parsed by the scaffold reader under the static base of the call:
   F&O 3.1 §14.7.1 uses that base \"as the base URI used by the XML parser
   to resolve relative entity references within the document\" — here the
   local file it names (STATIC-BASE-LOCAL-FILE), which DOM:PARSE-XML's
   :LOCATION resolves an external entity's SYSTEM literal against (QT3
   parse-xml-010). The one parse fn:parse-xml and fn:parse-xml-fragment
   share, so the two doors cannot part on it (2026-10-10). S is coerced to
   (simple-array character (*)) — the character-runes rod-dispatch hazard
   transform-string hit (gap 24 bug 2)."
  (cl-xml-vocabularies/dom:parse-xml (coerce s '(simple-array character (*)))
                                     :location (static-base-local-file)))

(defun %parse-xml-input-string (arg)
  "fn:parse-xml's (and fn:parse-xml-fragment's) $value as the text the
   parser reads. spec:fn-40#func-parse-xml “fn:parse-xml”: `If it is supplied as a binary value, an
   optional byte order mark or XML declaration may contain the input
   encoding, and the input will be processed like a resource retrieved by
   the fn:doc function' — so an xs:hexBinary or xs:base64Binary goes through
   the decoder fn:doc's octets go through, the scaffold reader's own
   DOM::%TO-UTF8 (UTF-16 by byte order mark or Appendix F autodetection,
   ISO-8859-1 by declaration, UTF-8 checked), its declaration rewritten to
   match; the UTF-8 that comes back is the string. A string is returned as
   it is. Reached with a binary value under a 4.0 host only: the 3.1
   signature's xs:string? refuses one at the call door, XPTY0004 (afl-fl
   C4, 2026-10-12)."
  (if (or (xt:hex-binary-p arg) (xt:base64-binary-p arg))
      (text:decode-octets
       (cl-xml-vocabularies/dom::%to-utf8
        (coerce (xt:binary-octets arg) '(simple-array (unsigned-byte 8) (*)))))
      (to-xpath-string arg)))

(defun %call-relabelling-ill-formed-input (thunk relabel)
  "THUNK's value; an ERROR it signals that refuses the INPUT goes to RELABEL
   (a function of the condition that signals err:FODC0006), and an engine
   refusal keeps its own code. fn:parse-xml's and fn:parse-xml-fragment's one
   reading of `not well-formed' (internal record of 2026-12-07, internal record of 2026-12-07 F2).

   F&O 3.1 FODC0006 (spec:fn-31#ERRFODC0006): `Raised by fn:parse-xml if the
   supplied string is not a well-formed and namespace-well-formed XML
   document; or if DTD validation is requested and the document is not valid
   against its DTD.' XPath 3.1 XPDY0130: `An implementation-dependent limit
   has been exceeded.' The record limit's refusal (IN-MEMORY-TREE-LIMIT-
   EXCEEDED, internal record of 2026-12-07) is an ERROR so that try/catch and xsl:try catch it as
   err:XPDY0130 (decision of 2026-12-07); a well-formed document past the limit is not
   malformed, so it is DECLINED here and reaches the catch with its own code.
   The engine's other refusals (QUOTA-EXCEEDED, HOST-REFUSED,
   EXTERNAL-RESOURCE-UNTRUSTED) are SERIOUS-CONDITIONs that no ERROR handler
   sees. Everything else the reader raises refuses the input — a
   SCAFFOLD-ERROR, and a SIMPLE-ERROR for an external DTD subset it cannot
   read — and is re-labelled as before. Until 2026-12-07 a HANDLER-CASE on
   ERROR re-labelled the limit too: `try { parse-xml(…) } catch
   err:XPDY0130' did not catch, and the user was told the input was
   malformed. HANDLER-BIND, so a declined condition keeps its frames. The
   document depth limit's refusal (DOM:IMPLEMENTATION-LIMIT-EXCEEDED,
   internal record of 2026-12-15) is declined the same way: a document deeper than the limit
   is well-formed too."
  (handler-bind ((error (lambda (c)
                          (unless (typep c '(or cl-xml-vocabularies/dom:in-memory-tree-limit-exceeded
                                                cl-xml-vocabularies/dom:implementation-limit-exceeded))
                            (funcall relabel c)))))
    (funcall thunk)))

(defun %parse-xml-under-options (arg opts)
  "fn:parse-xml's document for ARG under OPTS, %XML-PARSE-OPTIONS' plist,
   once FN:|PARSE-XML| has refused what is unsupported. Called inside
   %WITH-EXTERNAL-TRUST, so every parse made here, the validating one and
   DTD-INVALIDITY's, fetches under the call's trust-external (split from
   FN:|PARSE-XML| 2026-10-20)."
  (cond
    ((null arg) nil)
    (t
     (let* ((s (%parse-xml-input-string arg))
            ;; under dtd-validation the one parse is a validating one
            ;; (DOM:*DTD-VALIDATION-SINK*, streamed validation step D4),
            ;; its findings kept here and judged once the parse is done
            (findings :unjudged)
            (doc (let ((cl-xml-vocabularies/dom:*dtd-validation-sink*
                         (and (getf opts :dtd-validation)
                              (lambda (f) (setf findings f)))))
                   (%call-relabelling-ill-formed-input
                    (lambda () (%parse-xml-text s))
                    (lambda (c)
                      (error "err:FODC0006 — fn:parse-xml: not a well-formed XML document: ~a"
                             c))))))
       ;; xinclude: expanded against the base the returned document takes,
       ;; the base-uri option or the static base (internal record of 2026-11-26)
       (when (getf opts :xinclude)
         (setf doc (%expand-xinclude doc (or (getf opts :base-uri) (static-base-local-file))
                                     "fn:parse-xml")))
       ;; spec:fn-40#func-parse-xml “fn:parse-xml”: FODC0007 `if DTD validation is requested and
       ;; the supplied string has no DTD or is not valid against the DTD'
       (when (getf opts :dtd-validation)
         (%refuse-dtd-invalid (if (eq findings :unjudged)
                                  (cl-xml-vocabularies/dom:dtd-invalidity
                                   (coerce s '(simple-array character (*))) :location (static-base-local-file))
                                  (cl-xml-vocabularies/dom:dtd-findings-invalidity findings))
                              "fn:parse-xml"))
       (%stamp-static-base (%xsd-validated (if (eq (getf opts :strip-space) :all)
                                               (%strip-all-whitespace doc)
                                               doc)
                                           opts "fn:parse-xml")
                           (getf opts :base-uri))))))

(defun fn:|parse-xml| (&optional (arg nil) options)
  "fn:parse-xml($arg as xs:string?) as document-node(element(*))?
   F&O 3.1 §14.7.1. Empty sequence in => empty sequence out; a
   string that is not a namespace-well-formed XML document raises
   err:FODC0006. Parses through the scaffold reader — the same
   parser as fn:doc's filesystem path — so results navigate
   identically (2026-08-19; before that, cxml into an STP builder),
   under the static base of the call (%PARSE-XML-TEXT,
   %STAMP-STATIC-BASE).

   spec:fn-40#func-parse-xml “fn:parse-xml” (afl-fl C4, 2026-10-12; a 4.0 host only — the 3.1
   signature refuses fn:parse-xml#2 and a binary $value): $value may be
   binary (%PARSE-XML-INPUT-STRING), and $options (%XML-PARSE-OPTIONS)
   may name the base URI, strip whitespace (%STRIP-ALL-WHITESPACE) or ask
   for what this processor cannot do (err:FODC0013). The parse is made
   under trust-external (%WITH-EXTERNAL-TRUST: absent is false under 4.0,
   and a needed external resource is err:FODC0016; 2026-10-20)."
  (let ((opts (and options (%xml-parse-options options "fn:parse-xml"))))
    (when (getf opts :unsupported)
      (error "err:FODC0013 — fn:parse-xml: ~a" (getf opts :unsupported)))
    (%with-external-trust opts "fn:parse-xml"
                          (lambda () (%parse-xml-under-options arg opts)))))

(defun %fragment-mark-end (s)
  "The index in S, fn:parse-xml-fragment's string, past a leading U+FEFF —
   1 when S begins with one, else 0. A leading U+FEFF is the byte-order
   mark, as fn:parse-xml's reader takes it (internal record of 2026-11-16, decision of 2026-11-15): XML
   1.0 §4.3.3, `an encoding signature, not part of either the markup or the
   character data'. The one place the fragment reader says where its text
   declaration may begin: %FRAGMENT-PROLOG-END checks the declaration there
   and %PARSE-XML-FRAGMENT-DOCUMENT reads its version there (internal record of 2026-11-16,
   decision of 2026-11-16)."
  (if (and (plusp (length s)) (char= (char s 0) (code-char #xFEFF))) 1 0))

(defun %fragment-prolog-end (s)
  "Validate a leading TextDecl and refuse a DOCTYPE; return the index
   at which the fragment's CONTENT begins.

   XML 1.0 §4.3.1:

       TextDecl ::= '<?xml' VersionInfo? EncodingDecl S? '?>'

   A text declaration is NOT an XML declaration and the differences are
   the whole of this function:

     · EncodingDecl is MANDATORY here, where an XMLDecl's is optional;
     · `standalone` is DISALLOWED here, belonging only to an XMLDecl;
     · VersionInfo is OPTIONAL here, where an XMLDecl's is required.

   And an external general parsed entity may contain no doctypedecl at
   all, so a leading DOCTYPE is refused outright.

   WHY THIS REPLACED A STRIP. The first version (b322ca1) found the
   declaration and skipped it WITHOUT LOOKING AT IT, and its docstring
   argued the strip was behaviourally inert — true of the cases then in
   hand, and wrong about the ones that were not: the corpus tests
   exactly these three refusals (parse-xml-fragment-016/017/020, all
   expecting err:FODC0006, all answering a document node). The strip
   was not inert; it was the place the validation belonged, standing
   empty.

   Raises err:FODC0006 DIRECTLY rather than relying on the caller's
   translation, because that handler wraps only the parse — a
   condition signalled here would otherwise escape untranslated."
  (let* ((n (length s))
         ;; A leading U+FEFF is the byte-order mark, as fn:parse-xml's
         ;; reader takes it (internal record of 2026-11-16, decision of 2026-11-15): XML 1.0 §4.3.3, `an
         ;; encoding signature, not part of either the markup or the
         ;; character data'. The text declaration is looked for after it and
         ;; the content begins after it; a second U+FEFF is character data.
         ;; %FRAGMENT-MARK-END says where (internal record of 2026-11-16).
         (i (%fragment-mark-end s)))
    ;; TextDecl, if present (XML 1.0 §4.3.1 [77]), checked by the XML
    ;; reader's own text-declaration rules (DOM:CHECK-TEXT-DECLARATION, X46):
    ;; the version optional, then the encoding, required; no standalone;
    ;; every S of the grammar, around each Eq too. `<?xmlfoo?>' is a PI and
    ;; not one. Its own substring reading stood here until 2026-10-17. The
    ;; declaration is ASCII, so the octet offset past it is its character
    ;; offset.
    (let ((next (cl-xml-vocabularies/dom:check-text-declaration
                 (text:encode-string s :start i)
                 (lambda (m) (error "err:FODC0006 — fn:parse-xml-fragment: ~a" m)))))
      (when next (incf i next)))
    ;; doctypedecl: never legal in an external general parsed entity.
    ;; Detected in PROLOG POSITION only — after the text declaration and
    ;; any whitespace — which is where the production would place it. A
    ;; `<!DOCTYPE` buried in content is not sought here: distinguishing
    ;; one from the same characters inside a comment or CDATA needs the
    ;; parser, and guessing would refuse valid fragments. Stated rather
    ;; than left looking complete.
    (let ((j i))
      (loop while (and (< j n)
                       (member (char s j) '(#\Space #\Tab #\Newline #\Return)))
            do (incf j))
      (when (and (<= (+ j 9) n) (string= "<!DOCTYPE" s :start2 j :end2 (+ j 9)))
        (error "err:FODC0006 — fn:parse-xml-fragment: an external general ~
                parsed entity must not contain a document type declaration")))
    i))

(defun %parse-xml-fragment-document (arg)
  "ARG, fn:parse-xml-fragment's $value, parsed as an external general
   parsed entity into a piece document (FN:|PARSE-XML-FRAGMENT|'s docstring
   says how), NOT yet stamped with a base URI; NIL for (). Split out
   2026-10-12 (afl-fl C4) so the 4.0 options apply to the document it
   returns; a binary $value is read as %PARSE-XML-INPUT-STRING reads it.

   THE BODY IS READ UNDER ITS TEXT DECLARATION'S VERSION (internal record of 2026-11-14,
   decision of 2026-11-13). XML 1.1 §4.3.4: \"Each entity, including the document
   entity, can be separately declared as XML 1.0 or XML 1.1. The version
   declaration appearing in the document entity determines the version of
   the document as a whole.\" The wrapper stands for the document entity, so
   when the text declaration says version=\"1.1\" the wrapper carries
   `<?xml version=\"1.1\"?>' and 1.1's rules — the NEL, LS and CR NEL of
   XML 1.1 §2.11 among them — hold on the body, as fn:parse-xml applies them to a 1.1
   document. Until then the declaration was cut off and the body read as
   1.0 (internal record of 2026-11-14 Q1). The version is read by DOM:XML-DECLARATION-VALUE,
   the engine's one reader of a pseudo-attribute, after
   %FRAGMENT-PROLOG-END has checked the declaration — from where that check
   began, past a leading U+FEFF (%FRAGMENT-MARK-END; internal record of 2026-11-16, decision
   536). Read from octet 0 until then, a 1.1 declaration behind the mark
   was not seen and the body was read as 1.0 (its NEL kept, internal record of 2026-11-16's
   residual) where fn:parse-xml reads 1.1."
  (cond
    ((null arg) nil)
    (t
     (let* ((s (%parse-xml-input-string arg))
            (body (subseq s (%fragment-prolog-end s)))
            (version (cl-xml-vocabularies/dom:xml-declaration-value
                      (let ((from (%fragment-mark-end s)))
                        (text:encode-string s :start from :end (min (+ from 200) (length s))))
                      "version"))
            (wrapped (concatenate 'string
                                  (if (equal version "1.1") "<?xml version=\"1.1\"?>" "")
                                  "<parse-xml-fragment-wrapper>"
                                  body "</parse-xml-fragment-wrapper>")))
       ;; the record limit's refusal, of the scaffold or of the piece
       ;; build's SINK-COPY (:CONSTRUCTED), keeps XPDY0130 (internal record of 2026-12-07)
       (%call-relabelling-ill-formed-input
        (lambda ()
          (let* ((scaffold (%parse-xml-text wrapped))
                 (wrapper (first (cl-xml-vocabularies/dom:child-nodes scaffold)))
                 (builder (cl-xml-vocabularies/dom:make-piece-builder)))
            (let ((cl-xml-vocabularies/dom:*sink* builder))
              (dolist (child (cl-xml-vocabularies/dom:child-nodes wrapper))
                (cl-xml-vocabularies/dom:sink-copy child)))
            (cl-xml-vocabularies/dom:piece-builder-root builder)))
        (lambda (c)
          (error "err:FODC0006 — fn:parse-xml-fragment: not a well-formed ~
                  external general parsed entity: ~a"
                 c)))))))

(defun fn:|parse-xml-fragment| (&optional (arg nil) options)
  ;; node-safe: the parameter is a STRING; the node protocol appears
  ;; only to PRODUCE the result tree (child-nodes of the discarded
  ;; wrapper, sink-copy into the builder). :atomic is the right
  ;; convention, which is what boundary-control's node-protocol
  ;; detector reads this marker to mean.
  "fn:parse-xml-fragment($arg as xs:string?) as document-node()?
   F&O 3.0 §14.9.2. Empty sequence in => empty sequence out; a string
   that is not a namespace-well-formed external general parsed entity
   raises err:FODC0006.

   THE DIFFERENCE FROM FN:PARSE-XML is the shape of the result, not
   the parser: F&O 3.1 §14.7.2's @own-notes own Notes put it as parse-xml's children
   being `exactly one element node and no text nodes`, where a
   fragment's document node `can have any number (including zero) of
   element and text nodes among its children`.

   HOW: wrap in a synthetic element, parse with the scaffold reader —
   the same parser fn:parse-xml and fn:doc use, so a fragment
   navigates identically to a document — then re-root, replacing the
   document's children with the wrapper's and discarding the wrapper.
   The wrapper's NAME cannot collide with anything: it is in no
   namespace, declares nothing, and is destroyed before the document
   is returned, so it is never visible and never inherited from.

   WHY A PIECE DOCUMENT. A scaffold document is a slice over the
   source and cannot be re-rooted; a piece document holds text and
   several elements at top level natively. That is the same
   requirement, for the same reason, that moved XSLT's temporary-tree
   builder onto piece documents (see MAKE-RTF-BUILDER) — no new
   capability is invented here.

   AND WHY IT IS BUILT, NOT MUTATED. The obvious route — parse, then
   splice the wrapper away with PD-REPLACE-CHILDREN — is REFUSED at
   runtime whenever this function is reached the way users reach it:
   `pd-check-edit` errors while `*document-order-index*` is bound, and
   evaluating an XPath expression binds it. The refusal is global, not
   per-document, so a freshly parsed tree is no more editable than the
   context document. Measured 2026-08-28: every case passed when the
   function was called directly and every case raised FODC0006 through
   the evaluator — a UNIFORM answer, which is the signature of a
   harness or implementation fault rather than a set of case
   failures. So the nodes are COPIED INTO A BUILDER via SINK-COPY,
   which is the same door xsl:copy-of goes through mid-transform and
   is therefore known to be legal inside an evaluation.

   WELL-FORMEDNESS IS THE SCANNER'S, NOT RE-IMPLEMENTED: measured, it
   already refuses undefined entities, mismatched tags and undeclared
   prefixes, and already admits predefined entities, character
   references, comments, PIs and CDATA. FODC0006 is a translation of
   those refusals.

   Whitespace outside the text declaration is significant — including
   before the first element — which falls out of parsing the fragment
   as element content rather than as a document.

   THE BASE URI, on both doors at once. F&O 3.1 §14.7.2 @base-uri-not-set says the static
   base URI is used, and fn:parse-xml's F&O 3.1 §14.7.1 says the same.
   Both left it NIL until 2026-10-10, deliberately — setting it on ONE
   would rebuild the two-door split these arcs keep closing — and both
   now take it from the same owners: %PARSE-XML-TEXT parses, and
   %STAMP-STATIC-BASE stamps the document returned (here the piece root,
   not the discarded scaffold).

   spec:fn-40#func-parse-xml-fragment “fn:parse-xml-fragment” (afl-fl C4, 2026-10-12; a 4.0 host only): a binary
   $value and the $options fn:parse-xml takes, through the same owners —
   %PARSE-XML-INPUT-STRING, %XML-PARSE-OPTIONS, %STRIP-ALL-WHITESPACE, the
   base-uri option to %STAMP-STATIC-BASE. The parse itself is
   %PARSE-XML-FRAGMENT-DOCUMENT."
  (let ((opts (and options (%xml-parse-options options "fn:parse-xml-fragment"))))
    (when (getf opts :unsupported)
      (error "err:FODC0013 — fn:parse-xml-fragment: ~a" (getf opts :unsupported)))
    (let ((doc (%parse-xml-fragment-document arg)))
      ;; spec:fn-40#func-parse-xml-fragment “fn:parse-xml-fragment”:
      ;; `XInclude processing is not invoked' — so an xinclude true over an
      ;; xi:include asks for what this function does not do: err:FODC0013,
      ;; with an XInclude processor installed or not (internal record of 2026-11-26)
      (when (and doc (getf opts :xinclude) (%xinclude-element-p doc))
        (error "err:FODC0013 — fn:parse-xml-fragment: the fragment has an xi:include element, and XInclude processing is not invoked by fn:parse-xml-fragment"))
      (and doc
           (%stamp-static-base (if (eq (getf opts :strip-space) :all)
                                   (%strip-all-whitespace doc)
                                   doc)
                               (getf opts :base-uri))))))

(defun %fetch-succeeds-p (fetch)
  "Does FETCH (a function of no arguments) return a document? Any error it
   raises is the answer NO: fn:doc-available's whole question, F&O 3.1
   §14.6.2's `true iff fn:doc($uri) would succeed'. The one catch-all both
   of its routes share — the plain fetch and, under dtd-validation, the
   validating one (SD2b, 2026-10-19) — so the discharge registry
   (test/discipline-guards.lisp, guard 5) counts it once."
  (handler-case (and (funcall fetch) t)
    (error () nil)))

(defun %doc-available-with-options (uri opts)
  "fn:doc-available(URI, $options) for OPTS, %XML-PARSE-OPTIONS' plist —
   spec:fn-40#func-doc-available “fn:doc-available”, `true if and only if a call on fn:doc($source, $options)
   would return a document node': false for an unsupported option, a
   document not available at all, one dtd-validation judges invalid or
   cannot judge, or xi:include elements whose expansion fails or is
   refused (internal record of 2026-11-26; until then any xi:include at all). Split out of
   FN:|DOC-AVAILABLE| by the CC ratchet (DTD validation V4, 2026-10-18).
   Under dtd-validation it asks fn:doc's own question, the fetch
   %WITH-DTD-VALIDATION makes — one parse, a validating one — and reads any
   error it raises (FODC0007, FODC0013, FODC0002) as false; it had asked a
   plain fetch, then a second, validating reading (streamed validation
   SD2b, 2026-10-19)."
  (and uri (not (getf opts :unsupported))
       (if (getf opts :dtd-validation)
           (%fetch-succeeds-p
            (lambda () (%with-dtd-validation uri "fn:doc-available" (lambda () (fn:|doc| uri)))))
           (eq (fn:|doc-available| uri) :true))
       ;; xinclude: fn:doc's own expansion (%APPLY-DOC-OPTIONS), any error
       ;; read as false; a refused fetch reaches FN:|DOC-AVAILABLE|'s
       ;; trust door, which answers false (internal record of 2026-11-26)
       (or (not (getf opts :xinclude))
           (%fetch-succeeds-p (lambda () (%apply-doc-options (fn:|doc| uri) uri opts "fn:doc-available"))))
       ;; xsd-validation: fn:doc's own validation (%XSD-VALIDATED), any
       ;; error it raises (FODC0014, FODC0008) read as false (item 03)
       (or (not (getf opts :xsd-validation))
           (%fetch-succeeds-p (lambda () (%xsd-validated (fn:|doc| uri) opts "fn:doc-available"))))))

(defun %doc-available-of (uri)
  "fn:doc-available(URI) with no options, inside FN:|DOC-AVAILABLE|'s
   %WITH-EXTERNAL-TRUST (split from FN:|DOC-AVAILABLE| 2026-10-20): its
   fetch through FN:|DOC| inherits the decision, and a refused one reaches
   the door, which answers false."
  (xt:xpath-bool
    (cond
      ((null uri) nil)
      ((and (stringp uri) (uri-override uri)) t)
      ((stringp uri)
       (let ((avail (dispatch-uri-doc-available uri)))
         (cond
           ;; a scheme's `it is there' is not `fn:doc would return it' when
           ;; the read is untrusted: the document may need an external
           ;; resource, so it is fetched (a refusal reaches the door: false)
           ((eq avail t)
            (or cl-xml-vocabularies/dom:*trust-external*
                (%fetch-succeeds-p (lambda () (fn:|doc| uri)))))
           ;; a file: or zip: `not there' under a host :DOCUMENT-RESOLVER is
           ;; not `fn:doc would fail': a path the read cell refuses is the
           ;; resolver's to answer (%DOC-STRING, internal record of 2026-12-06), and doc-available
           ;; is true iff fn:doc would return a document node (F&O 3.1 §14.6.2
           ;; fn:doc-available), so the read is asked; any other scheme's NIL
           ;; (a network mock's refusal) stands
           ((null avail)
            (and (member (parse-uri-scheme uri) '("file" "zip") :test #'equal)
                 *xpath-runtime* (xpath-runtime-document-resolver *xpath-runtime*)
                 (%fetch-succeeds-p (lambda () (fn:|doc| uri)))))
           ;; :unknown — try the actual fetch
           (t (%fetch-succeeds-p (lambda () (fn:|doc| uri)))))))
      ((cl-xml-vocabularies/dom:node-p uri)
       (eq (fn:|doc-available| (cl-xml-vocabularies/dom:string-value uri))
           :true))
      ;; xs:anyURI promotes to xs:string, as at FN:|DOC| (XSLT30TS
      ;; document-1201, doc-available(resolve-uri(…))).
      ((and (xt:typed-value-p uri) (stringp (xt:tv-value uri)))
       (eq (fn:|doc-available| (xt:tv-value uri)) :true))
      (t nil))))

(defun fn:|doc-available| (uri &optional options)
  ;; node-safe: takes a URI/string argument; the node
  ;; protocol appears only to PRODUCE or to accept a node as a
  ;; convenience whose atomization is the same string.
  "fn:doc-available($uri as xs:string?) as xs:boolean
   F&O 3.1 §14.6.2. True iff fn:doc($uri) would succeed.
   Returns :true/:false — bare NIL from a boolean producer reads
   as the EMPTY SEQUENCE at value-comparison seams (gap-32); the
   signature is xs:boolean, not xs:boolean?, so even empty input
   yields false.

   spec:fn-40#func-doc-available “fn:doc-available”'s $options (afl-fl C4, 2026-10-12): read as fn:doc reads
   them (%XML-PARSE-OPTIONS) — a mistyped one is still raised — and `true
   if and only if a call on fn:doc($source, $options) would return a
   document node': so false where fn:doc would raise FODC0013 for an
   unsupported option, or where an xi:include it is asked to expand fails
   (internal record of 2026-11-26; until then any xi:include) —
   and, since 2026-10-20, false where fn:doc would raise FODC0016: under
   trust-external (%WITH-EXTERNAL-TRUST) a refused fetch answers false."
  (let ((opts (and options (%xml-parse-options options "fn:doc-available" :document-p t))))
    (%with-external-trust opts "fn:doc-available"
                          (lambda ()
                            (if opts
                                (xt:xpath-bool (%doc-available-with-options uri opts))
                                (%doc-available-of uri)))
                          :refused (xt:xpath-bool nil))))

(defun %collection-member-uris (uri)
  "The member URIs of collection URI, or NIL when none is found:
   *AVAILABLE-COLLECTIONS* first (a declared collection, keyed by the URI
   as written); then the handler for URI's scheme; then a SCHEMELESS URI
   resolved against the static base as a file: URI, so
   `uri-collection('.?select=*.xml')' globs the stylesheet's directory
   (merge-097)."
  (or (cdr (assoc uri *available-collections* :test #'string=))
      (dispatch-uri-collection uri)     ; the scheme's handler
      (let ((base (static-base-local-path)))
        ;; schemeless: no `:' — or a native absolute path, whose `C:' on
        ;; Windows is a drive and not a scheme (internal record of 2026-12-17)
        (when (and base (or (not (position #\: uri))
                            (cl-xml-vocabularies/dom:native-absolute-path-string-p uri)))
          (let* ((q (position #\? uri))
                 (path (subseq uri 0 (or q (length uri))))
                 (dir (uiop:ensure-directory-pathname (merge-pathnames path base))))
            (dispatch-uri-collection
             ;; PATH-TO-FILE-URI: on Windows file:///C:/…, not file://C:/…
             (concatenate 'string (path-to-file-uri dir) (if q (subseq uri q) ""))))))))

(defun %as-any-uris (members)
  "MEMBERS with each string tagged xs:anyURI — fn:uri-collection is
   xs:anyURI* (F&O 3.1 §14.6.4); plain strings answered `instance of
   xs:string' (QT3 function-literal-374/376, 2026-09-28)."
  (mapcar (lambda (m) (if (stringp m) (xt:make-typed-value :type :anyuri :value m) m))
          members))

(defun %collection-member-node (member &optional xml-options)
  "A declared collection's MEMBER URI as a node: the document it names,
   or — with a fragment identifier — the element of that document whose
   ID it is (`doc15.xml#frag2' is <a xml:id=\"frag2\"/>: XSLT30TS
   collection-004/005). Read with the trust already in force
   (*EXTERNAL-TRUST-DOOR*): fn:collection has no trust-external option,
   so fn:doc's 4.0 default is not its own. XML-OPTIONS, fn:collection's
   `xml-options' (`options as defined for the fn:doc function'), is given
   to fn:doc when present (internal record of 2026-11-04 S3).

   The member's read is an ENGINE door of its own (decision of 2026-11-22): a fetch
   the trust refuses (DOM:EXTERNAL-RESOURCE-UNTRUSTED) is fn:collection's
   `err:FODC0016 — fn:collection: member \"URI\": REPORT' — under its own
   code, an unbased identifier's FODC0002 — bound as
   DOM:*ENGINE-REFUSAL-DOOR*, so DOM:PARSE-XML's host door lets it reach
   this one as itself. Until internal record of 2026-11-22 the refusal was raised there, named
   `dom:parse-xml' and the member unnamed. spec:fn-40#func-collection
   “fn:collection”'s xml-options are `options as defined for the fn:doc
   function', and spec:fn-40#func-doc “fn:doc” raises err:FODC0016 `if
   external resources are required (for example, external entities) that
   are not available because the trust-external option is not set to
   true'."
  (let ((hash (position #\# member))
        (*external-trust-door* t))
    (flet ((doc (uri) (if xml-options (fn:|doc| uri xml-options) (fn:|doc| uri))))
      (handler-case
          (let ((cl-xml-vocabularies/dom:*engine-refusal-door* t))
            (if hash
                (first (fn:|id| (subseq member (1+ hash)) (doc (subseq member 0 hash))))
                (doc member)))
        (cl-xml-vocabularies/dom:external-resource-untrusted (c)
          ;; under 3.1 F&O 3.1's FODC0002 (EXTERNAL-REFUSAL-CODE; internal record of 2026-12-01)
          (error "err:~a — fn:collection: member ~s: ~a"
                 (external-refusal-code c "FODC0002") member c))))))

(defun %item-collection-p (entry)
  "Is ENTRY, an *AVAILABLE-COLLECTIONS* entry, a collection of ITEMS —
   (URI :ITEMS . ITEMS) — rather than a list of member URIs? XPath 3.1
   §2.1.2: `Available collections. This is a mapping of strings to
   sequences of items' — a host may declare the items themselves (a test
   catalogue's <collection> holding a <query>, 2026-10-09)."
  (and (consp entry) (eq (second entry) :items)))

(defun %collection-resources (entry &optional opts)
  "The items fn:collection answers for a declared ENTRY of
   *AVAILABLE-COLLECTIONS*: an item collection's ITEMS as they stand, or
   each member URI retrieved as a document (%COLLECTION-MEMBER-NODES). The
   one reader of an entry's shape for fn:collection, default or named.
   Until 2026-10-09 every entry was a URI list, so a collection of
   integers, strings or maps could not be declared and read () (QT3
   cbcl-collection-002..004, UseCaseR31-026/027). OPTS is
   %COLLECTION-OPTIONS' plist: `match' keeps the members whose URI matches
   (%MATCHING-MEMBERS)."
  (if (%item-collection-p entry)
      (%matching-members (cddr entry) opts)
      (%collection-member-nodes (%matching-members (cdr entry) opts) opts)))

(defun %collection-member-nodes (members opts)
  "Each member URI of MEMBERS retrieved as a document (%COLLECTION-MEMBER-
   NODE, with OPTS' :XML-OPTIONS). Under :IGNORE-ERRORS, `resources that
   cannot be processed without error are skipped, rather than causing the
   function call to fail' (spec:fn-40#func-collection “fn:collection”, internal record of 2026-11-04 S3); without it
   the first error is the call's."
  (let ((xml (getf opts :xml-options)))
    (if (getf opts :ignore-errors)
        (loop for m in members
              for node = (handler-case (%collection-member-node m xml) (error () nil))
              when node collect node)
        (mapcar (lambda (m) (%collection-member-node m xml)) members))))

(defun %member-uri (member)
  "The resource URI of a collection MEMBER: a URI as written, a node's
   document URI (else its base URI), or NIL for an item that has none."
  (cond ((stringp member) member)
        ((xt:typed-value-p member)
         (and (eq (xt:tv-type member) :anyuri) (xt:unwrap member)))
        ((cl-xml-vocabularies/dom:node-p member)
         (let ((d (xt:unwrap (fn:|document-uri| member))))
           (if (stringp d) d (let ((b (xt:unwrap (fn:|base-uri| member)))) (and (stringp b) b)))))
        (t nil)))

(defun %matching-members (members opts)
  "MEMBERS whose resource URI (%MEMBER-URI) matches OPTS' :MATCH under
   :MATCH-FLAGS, `as defined by the rules of fn:matches'
   (spec:fn-40#func-collection “fn:collection”, spec:fn-40#func-uri-collection “fn:uri-collection”); every member when there is no
   :MATCH. A member with no URI matches nothing."
  (let ((pattern (getf opts :match)))
    (if (null pattern)
        members
        (remove-if-not (lambda (m)
                         (let ((uri (%member-uri m)))
                           (and uri (effective-boolean-value
                                     (fn:|matches| uri pattern (or (getf opts :match-flags) ""))))))
                       members))))

(defun %collection-uri-with-options (uri opts)
  "URI as the scheme handler is asked for it: with OPTS' :RECURSIVE, the
   file handler's query parameter recursive=true added, `the directory is
   to be expanded recursively' (spec:fn-40#func-collection “fn:collection”). A declared
   collection has no sub-collections and is never asked this way."
  (if (getf opts :recursive)
      (concatenate 'string uri (if (position #\? uri) "&" "?") "recursive=true")
      uri))

(defun %declared-collection (uri)
  "The *AVAILABLE-COLLECTIONS* entry for URI, or NIL: under URI as written,
   else — a relative URI — under URI resolved against the static base URI.
   F&O 3.1 §14.6.3 maps `the absolutized URI', and a catalog declares its
   collections by absolute URI (QT3 simple-collection-1:
   collection(\"collection1\") under the static base
   http://www.w3.org/2010/09/qt-fots-catalog/)."
  (or (assoc uri *available-collections* :test #'string=)
      (let ((abs (%absolutized-against-static-base uri)))
        (and abs (assoc abs *available-collections* :test #'string=)))))

(defun %collection-option-rows (name)
  "(KEY TYPE LABEL SLOT) for each option of the options table NAME
   (\"collection\" or \"uri-collection\"), TYPE and LABEL its `Type:' in
   spec:fn-40#func-collection “fn:collection” and spec:fn-40#func-uri-collection “fn:uri-collection”, SLOT the plist key %COLLECTION-OPTIONS
   gives the value under when this engine acts on it (NIL when it does
   not). The keys a table lacks are refused before these rows are read."
  (let ((uri-p (string= name "uri-collection")))
    `(("stable" :boolean "xs:boolean" nil)
      ("form" ,(if uri-p :string? :string) ,(if uri-p "xs:string?" "xs:string") nil)
      ("recursive" :boolean "xs:boolean" :recursive)
      ("ignore-errors" :boolean "xs:boolean" :ignore-errors)
      ("match" :string? "xs:string?" :match)
      ("match-flags" :string "xs:string" :match-flags)
      ("file-extensions" :map "map(xs:string, xs:string)" nil)
      ("xml-options" :map "map(*)" :xml-options)
      ("json-options" :map "map(*)" nil)
      ("text-options" :map "map(*)" nil)
      ("html-options" :map "map(*)" nil)
      ("csv-options" :map "map(*)" nil))))

(defun %collection-option-type-p (v type)
  "Is the option value V (one item, or NIL for the empty sequence) of TYPE:
   :boolean, :string, :string? (also the empty sequence) or :map?"
  (ecase type
    (:boolean (and (member v (list (xt:xpath-bool t) (xt:xpath-bool nil))) t))
    (:string (stringp (xt:unwrap v)))
    (:string? (or (null v) (stringp (xt:unwrap v))))
    (:map (xm:xdm-map-p v))))

(defun %collection-options (options name function)
  "OPTIONS, fn:collection's or fn:uri-collection's $options (NAME is the
   function's options table, \"collection\" or \"uri-collection\"), as a
   plist of the options this engine acts on: :RECURSIVE, :IGNORE-ERRORS,
   :MATCH, :MATCH-FLAGS, :XML-OPTIONS. spec:fn-40#func-collection “fn:collection”, the draft of
   28 October 2026: `The option parameter conventions apply' — so an
   undescribed key is %OPTIONS-MAP-40's XPTY0004, and every described
   option's value is checked against its `Type:' (%COLLECTION-OPTION-ROWS),
   XPTY0004 when it is not one. The others are accepted and do not change
   the answer: `stable' (this engine's collections are stable either way —
   a member is fn:doc's document, which fn:doc returns again), `form' and
   `file-extensions' (implementation-defined hints), and the json-, text-,
   html- and csv-options (every member is retrieved as XML: `xml-options'
   is passed to fn:doc). FUNCTION names the caller in the errors."
  (let ((map (%options-map-40 options name function))
        (out '()))
    (loop for (key type label slot) in (%collection-option-rows name)
          when (and map (xm:map-has-key-p map key))
            do (let* ((raw (xm:map-lookup map key))
                      (v (if (and (consp raw) (null (cdr raw))) (car raw) raw)))
                 (unless (%collection-option-type-p v type)
                   (coded-error "err:XPTY0004 — ~a: the ~a option is ~a, not ~s" function key label v))
                 (when slot
                   (setf (getf out slot)
                         (case type
                           (:boolean (effective-boolean-value v))
                           (:map v)
                           (t (xt:unwrap v)))))))
    out))

(defun fn:|collection| (&optional uri options)
  ;; node-safe: takes a URI/string argument; the node
  ;; protocol appears only to PRODUCE or to accept a node as a
  ;; convenience whose atomization is the same string.
  "fn:collection($source as xs:anyURI? := (), $options as map(*)? := {})
   as item()*  (spec:fn-40#func-collection “fn:collection”; F&O 3.1
   §14.6.3's fn:collection($uri as xs:string?) is its one-argument form).
   Returns the sequence of nodes in the collection identified by URI.

   Each handler decides the shape of its return — typically a
   list of URI strings (which the caller then doc()s individually)
   or a list of pre-parsed document nodes. The XPath engine treats
   strings as atomic items in sequences, which is what XPath query
   authors usually want when iterating collections.

   No-argument call returns the DEFAULT collection: a declared one
   (the \"\" entry of *AVAILABLE-COLLECTIONS*, which a test catalog's
   <collection uri=\"\"> supplies) retrieved as documents.

   F&O 3.1 §14.6.3's errors, both FODC0002: `if no URI is supplied and
   the value of the default collection is absent', and `if available node
   collections provides no mapping for the absolutized URI' — a URI that
   is neither declared nor claimed by a scheme handler. Until 2026-10-07
   both answered the empty sequence (QT3 fn-collection-2/3, collection-
   900..903, K2-SeqCollectionFunc-1/2, cbcl-collection-001); a handler's
   answer, empty or not, still stands, the handler being what knows
   whether its collection exists — and it says so: a NIL without
   HANDLE-COLLECTION's second value FOUND maps no collection, FODC0002
   (internal record of 2026-11-27 R6; a NIL was the empty sequence until then).

   THE OPTIONS, the draft of 28 October 2026 (`An options parameter has
   been added to the function', Issues 285 2600 PR 2918; internal record of 2026-11-04 S3),
   read by %COLLECTION-OPTIONS. `recursive': `whether resources contained
   in sub-collections are to be included' — a directory is listed
   recursively (the file handler's recursive=true). `match' and
   `match-flags': `resources will only be included in the returned
   collection if the resource URI matches the regular expression, as
   defined by the rules of fn:matches' — a member's URI; an item of a
   collection of ITEMS has none, so none matches. `ignore-errors': `resources
   that cannot be processed without error are skipped, rather than causing
   the function call to fail'. `xml-options': `options as defined for the
   fn:doc function', given to fn:doc for each member."
  (let* ((source (if (xt:typed-value-p uri) (xt:unwrap uri) uri))
         (opts (%collection-options options "collection" "fn:collection")))
    (cond
      ((null source)
       (let ((default (assoc "" *available-collections* :test #'string=)))
         (if default
             (%collection-resources default opts)
             (error "err:FODC0002 — fn:collection: no default collection is available"))))
      ;; A DECLARED collection (*AVAILABLE-COLLECTIONS*) lists XML
      ;; sources, retrieved as documents. Any other is its scheme
      ;; handler's answer as it stands — F&O 3.1 §14.6.3 types the
      ;; result item()*, and an archive's parts are URIs because not
      ;; every part is XML (tools/result-delivery-guard.lisp).
      ((stringp source)
       (let ((declared (%declared-collection source))
             (listed (%collection-uri-with-options source opts)))
         (cond (declared (%collection-resources declared opts))
               ;; …unless it maps no collection to the URI: a NIL without
               ;; FOUND (DISPATCH-URI-COLLECTION) is FODC0002, as for a URI
               ;; no handler claims — an http handler's protocol-default NIL
               ;; read as the empty sequence until internal record of 2026-11-27 R6
               ;; (K2-SeqCollectionFunc-1 under any such handler)
               ((find-uri-scheme-handler (parse-uri-scheme source))
                (multiple-value-bind (members found) (dispatch-uri-collection listed)
                  (cond ((not found)
                         (error "err:FODC0002 — fn:collection: no collection is mapped to ~S" source))
                        ;; a file: directory is the directory its native
                        ;; path names, and answers what that answers: its
                        ;; documents (internal record of 2026-12-17; until then the file
                        ;; handler's member URIs as strings, where the
                        ;; native spelling of the same directory answered
                        ;; documents — CLL1). spec:fn-40#func-collection
                        ;; (implements) “This function takes an xs:anyURI
                        ;; as argument and returns a sequence of items
                        ;; obtained by resolving this URI according to the
                        ;; mapping specified in available collections”
                        ((equal (parse-uri-scheme source) "file")
                         (%collection-member-nodes (%matching-members members opts) opts))
                        (t (%matching-members members opts)))))
               ;; a schemeless URI naming a local directory (or a glob in
               ;; one), as fn:uri-collection resolves it — its documents
               (t (let ((members (%collection-member-uris listed)))
                    (if members
                        (%collection-member-nodes (%matching-members members opts) opts)
                        (error "err:FODC0002 — fn:collection: no collection is mapped to ~S" source)))))))
      ((cl-xml-vocabularies/dom:node-p source)
       (fn:|collection| (cl-xml-vocabularies/dom:string-value source) options))
      (t (error "fn:collection: ~S is not a URI" source)))))

(defun fn:|uri-collection| (&optional uri options)
  ;; node-safe, same convention as fn:|collection| above.
  "fn:uri-collection($source as xs:anyURI? := (), $options as map(*)? := {})
   as xs:anyURI*  (spec:fn-40#func-uri-collection “fn:uri-collection”; F&O 3.1 §14.6.4's
   fn:uri-collection($arg as xs:string?) is its one-argument form).
   Returns the URIs of the resources in a
   collection, distinct from fn:collection (F&O 3.1 §14.6.3), which
   returns the resources themselves. UNTIL 2026-08-25 this symbol had
   NO function bound at all — every call, right- or wrong-arity
   alike, raised a raw UNCAUGHT SB-KERNEL:UNDEFINED-FUNCTION instead
   of any XPath error, which happened to still satisfy a QT3 case
   whose assertion was merely `<error/>` (any code), invisible until
   task_b55fa495's code-mismatch census compared codes against 7 gate
   cases that specifically pin the right code — XPST0017 for the
   wrong arity, err:FODC0002 for every collection-retrieval failure
   this fix actually raises (task_8c75f7f5). The corpus's own
   any-of also accepts a second, more specific resource-error code
   for two of those cases, which this fix does not distinguish
   FODC0002 from — narrower than a genuine implementation would be,
   sufficient for the declared codes it is checked against.

   No-argument or empty-sequence calls use the DEFAULT collection;
   this engine has none configured and raises err:FODC0002 rather
   than silently returning an empty sequence. fn:collection did return
   the empty sequence there until 2026-10-07, when the QT3 collection
   cases demonstrated the defect; it raises FODC0002 now too.

   THE OPTIONS, the draft of 28 October 2026 (`An options parameter has
   been added', Issues 285 2600; internal record of 2026-11-04 S3), %COLLECTION-OPTIONS' five:
   `recursive' lists a directory recursively, `match' and `match-flags'
   keep the URIs that match `as defined by the rules of fn:matches', and
   `stable' and `form' are accepted without changing the answer."
  (let* ((source (if (xt:typed-value-p uri) (xt:unwrap uri) uri))
         (opts (%collection-options options "uri-collection" "fn:uri-collection")))
    (cond
      ((null source)
       ;; a DECLARED default (the "" entry) answers its member URIs
       (let ((default (assoc "" *available-collections* :test #'string=)))
         ;; a collection of ITEMS (%ITEM-COLLECTION-P) is in the available
         ;; collections only, not the available URI collections (XPath 3.1
         ;; §2.1.2 keeps two mappings), so it maps no URIs: FODC0002
         (if (and default (not (%item-collection-p default)))
             (%as-any-uris (%matching-members (cdr default) opts))
             (error "err:FODC0002 — fn:uri-collection: no default collection is available"))))
      ((and (stringp source) (%item-collection-p (%declared-collection source)))
       (error "err:FODC0002 — fn:uri-collection: ~S is a collection of items, with no URIs" source))
      ((stringp source)
       (%as-any-uris
        (%matching-members
         (or (if (assoc source *available-collections* :test #'string=)
                 (%collection-member-uris source)
                 (%collection-member-uris (%collection-uri-with-options source opts)))
             (error "err:FODC0002 — fn:uri-collection: collection ~S could not be retrieved" source))
         opts)))
      ((cl-xml-vocabularies/dom:node-p source)
       (fn:|uri-collection| (cl-xml-vocabularies/dom:string-value source) options))
      (t (coded-error "err:XPTY0004 — fn:uri-collection: ~S is not a URI" source)))))

(defun xml-char-code-p (code)
  "Is CODE a permitted XML character — the Char production of the RUN's XML
   version (*XML-CHARACTER-VERSION*), as PERMITTED-CODEPOINT-P answers: XML
   1.0 §2.2's ranges, and the C0 controls #x1-#x1F too in a 1.1 run
   (decision of 2026-12-08, internal record of 2026-12-08; XML 1.0 always until then). The one test
   behind fn:unparsed-text's FOUT1190 and fn:json-doc's replacement of what
   it refuses (JSON-READ-STRING); extracted from UNPARSED-TEXT-XML-CHARS on
   2026-10-08.

   Under 4.0 the C0 controls XML 1.1 admits are permitted too, whatever the
   version (PERMITTED-UNDER-40-P, internal record of 2026-11-14):
   spec:fn-40#func-unparsed-text “fn:unparsed-text” (implements)
   `It is no longer automatically an error
   if the resource (after decoding) contains a codepoint that is not valid
   in XML. Instead, the codepoint must be a permitted character.'"
  (permitted-codepoint-p code))

(defun unparsed-text-xml-chars (s where)
  "S, the decoded text of an unparsed-text resource named WHERE — or
   err:FOUT1190 when it holds a character XML does not permit (F&O 3.1
   §14.6.1: `the resulting characters are not permitted XML
   characters'). A NUL was returned as text until
   unparsed-text-lines-004/006 asked (2026-09-27). Every retrieval path
   (UNPARSED-TEXT-READ-FILE, the file: scheme handler) goes through it.

   A TYPED SCAN (internal record of 2026-11-29 R2, decision of 2026-11-29): over a simple character
   string — what the decoder returns — a character in XML 1.0 §2.2's Char
   ranges is accepted inline and only any other is asked of
   XML-CHAR-CODE-P, which adds what 4.0 permits besides; a full call per
   character through POSITION-IF-NOT was most of what fn:unparsed-text
   cost XT-Speedo's regex cases besides the buffer (internal record of 2026-11-29 F2). The
   same refusal at the same offset."
  (let ((bad (if (typep s '(simple-array character (*)))
                 (locally (declare (type (simple-array character (*)) s))
                   (loop for i of-type fixnum below (length s)
                         for code of-type fixnum = (char-code (schar s i))
                         unless (or (<= #x20 code #xD7FF) (= code #xA) (= code #x9) (= code #xD)
                                    (<= #xE000 code #xFFFD) (<= #x10000 code #x10FFFF)
                                    (xml-char-code-p code))
                           return i))
                 (position-if-not (lambda (ch) (xml-char-code-p (char-code ch))) s))))
    (when bad
      (error "err:FOUT1190 — fn:unparsed-text: ~a holds U+~4,'0X at offset ~d, ~
              which is not a permitted XML character"
             where (char-code (char s bad)) bad))
    s))

(defun babel-encoding-for-name (name)
  "The babel encoding an encoding NAME (as an XML declaration writes it,
   case-insensitively) denotes, or NIL when this processor does not
   support it. The judgment alone, without a refusal: fn:unparsed-text
   raises FOUT1190 on NIL (%UNPARSED-TEXT-BABEL-ENCODING), EXPath Binary's
   decode-string / encode-string bin:unknown-encoding — one table, each
   caller its own code (extracted 2026-10-23, intel-ex E2)."
  (let ((n (string-downcase (string-trim " " name))))
    (or (cdr (assoc n '(("utf-8" . :utf-8) ("utf-16" . :utf-16)
                        ("iso-8859-1" . :latin-1) ("latin1" . :latin-1) ("latin-1" . :latin-1)
                        ("us-ascii" . :ascii) ("ascii" . :ascii) ("iso-646" . :ascii))
                    :test #'string=))
        ;; babel's own list, asked rather than probed: no handler
        ;; around GET-CHARACTER-ENCODING, which signals for a name it
        ;; does not know.
        (let ((k (find-symbol (string-upcase n) :keyword)))
          (and k (member k (babel-encodings:list-character-encodings)) k)))))

(defun infer-octets-encoding (octets encoding)
  "(VALUES NAME START): the effective encoding and start position of
   OCTETS given the encoding name ENCODING (a string, or NIL when absent or
   empty) — EXPath Binary 4.0's bin:infer-encoding rules (its 6.1), in
   order, the candidate E being fn:upper-case($encoding):
     1. UTF-8 if E is UTF-8 or absent and the octets open EF BB BF;
     2. UTF-16LE if E is UTF-16, UTF-16LE or absent and they open FF FE;
     3. UTF-16BE if E is UTF-16, UTF-16BE or absent and they open FE FF;
     4. UTF-16BE if E is UTF-16;
     5. the original value of $encoding if E is present;
     6. UTF-8 (no heuristics here).
   START is the octet after a byte order mark rules 1-3 evaluated, else 0.
   The judgment alone, without a refusal: whether NAME is supported is
   BABEL-ENCODING-FOR-NAME's, and each caller raises its own code —
   bin:infer-encoding / bin:decode-string bin:unknown-encoding, EXPath
   File 4.0's file:read-text (\"determined by invoking bin:infer-encoding
   with the octets of the file\") file:unknown-encoding. Here so that File
   need not load Binary (intel-e40 X2, 2026-10-24)."
  (let ((e (and encoding (string-upcase encoding))))
    (flet ((opens (&rest marks)
             (and (>= (length octets) (length marks))
                  (every #'= marks (subseq octets 0 (length marks)))))
           (is (&rest names) (member e names :test #'equal)))
      (cond ((and (is nil "UTF-8") (opens #xEF #xBB #xBF)) (values "UTF-8" 3))
            ((and (is nil "UTF-16" "UTF-16LE") (opens #xFF #xFE)) (values "UTF-16LE" 2))
            ((and (is nil "UTF-16" "UTF-16BE") (opens #xFE #xFF)) (values "UTF-16BE" 2))
            ((is "UTF-16") (values "UTF-16BE" 0))
            (e (values encoding 0))
            (t (values "UTF-8" 0))))))

(defun %unparsed-text-babel-encoding (name where)
  "The babel encoding an encoding NAME (as an XML declaration writes it)
   denotes, or err:FOUT1190 — `if the processor does not support the
   specified encoding' (F&O 3.1 §14.6.1). The judgment is
   BABEL-ENCODING-FOR-NAME's."
  (or (babel-encoding-for-name name)
      (error "err:FOUT1190 — fn:unparsed-text: ~a names encoding ~s, which this processor does not support"
             where name)))

(defun %unparsed-text-bom (octets)
  "(values encoding bom-length) for a byte-order mark at the start of
   OCTETS, or NIL."
  (flet ((at (&rest bytes) (and (>= (length octets) (length bytes))
                                (every #'= bytes (subseq octets 0 (length bytes))))))
    (cond ((at #xEF #xBB #xBF) (values :utf-8 3))
          ((at #xFE #xFF) (values :utf-16be 2))
          ((at #xFF #xFE) (values :utf-16le 2))
          (t nil))))

(defun %unparsed-text-xml-declared-encoding (octets start)
  "The encoding named by an XML declaration at START of OCTETS, or NIL —
   read by the XML reader's own DOM:XML-DECLARATION-VALUE (X46,
   2026-10-17): a regex behind a bare `<?xml' took `<?xml-stylesheet …
   encoding=\"…\"?>' for the declaration."
  (cl-xml-vocabularies/dom:xml-declaration-value octets "encoding" start))

(defparameter +unparsed-text-xml-extensions+
  '("xml" "xsl" "xslt" "xsd" "svg" "xhtml" "rdf")
  "File extensions read as an XML media type (text/xml, application/xml,
   or a */*+xml convention) when UNPARSED-TEXT-ENCODING decides how a
   file's encoding is recognised: a file has no media type of its own,
   so the extension stands in for one.")

(defun %xml-media-type-p (media-type)
  "Is MEDIA-TYPE text/xml, application/xml, or a text/*+xml or
   application/*+xml type (F&O 3.1 §14.6.1's list)? Parameters ignored."
  (let ((mt (string-downcase (string-trim " " (subseq media-type 0 (or (position #\; media-type)
                                                                       (length media-type)))))))
    (or (member mt '("text/xml" "application/xml") :test #'string=)
        (and (or (%starts-with-ci mt "text/") (%starts-with-ci mt "application/"))
             (>= (length mt) 4)
             (string= "+xml" mt :start2 (- (length mt) 4))))))

(defun %starts-with-ci (s prefix)
  (and (>= (length s) (length prefix)) (string-equal prefix s :end2 (length prefix))))

(defun %resource-extension (where)
  "The extension of the resource WHERE names, lowercased, or \"\": a
   pathname's type, or — a URI string — the last path segment's, read
   LEXICALLY, without its query or fragment. A URI is not a namestring:
   SBCL's PATHNAME parses `*' as a wildcard, and the pattern it makes is
   no string, so every unparsed-text of a URI holding one died here — a
   revision URI's `#variable(p::*v*)', which names every special variable,
   among them (found 2026-10-01 pinning literate blocks)."
  (if (pathnamep where)
      (string-downcase (or (pathname-type where) ""))
      (let* ((s (princ-to-string where))
             (end (or (position-if (lambda (c) (member c '(#\# #\?))) s) (length s)))
             (slash (position #\/ s :end end :from-end t))
             (seg (subseq s (if slash (1+ slash) 0) end))
             (dot (position #\. seg :from-end t)))
        (if dot (string-downcase (subseq seg (1+ dot))) ""))))

(defun %json-octet-encoding (octets)
  "The UTF-16 or UTF-32 encoding the zero bytes among the first four
   OCTETS of a JSON text show, or NIL (UTF-8). F&O 3.1 §17.5.2: \"Unless
   external encoding information is available, the function must assume
   that the encoding is one of UTF-8, UTF-16, or UTF-32, and must
   distinguish these cases by examination of the initial octets of the
   resource.\" A JSON text begins with two ASCII characters, so the
   pattern is RFC 4627 section 3's: 00 00 00 xx UTF-32BE, xx 00 00 00
   UTF-32LE, 00 xx 00 xx UTF-16BE, xx 00 xx 00 UTF-16LE — and a length
   the encoding's code unit divides, so a UTF-8 text holding a NUL
   (`[' NUL `]', three octets) is not read as UTF-16 (JSONTestSuite
   n_structure_null-byte-outside-string). A text of one character, two
   octets in UTF-16, shows only its first pair. Until 2026-10-08 json-doc
   read every BOM-less resource as UTF-8 (JSONTestSuite
   i_string_utf16BE_no_BOM, i_string_utf16LE_no_BOM)."
  (let ((n (length octets)))
    (labels ((z (i) (and (< i n) (zerop (aref octets i))))
             (nz (i) (and (< i n) (plusp (aref octets i))))
             (pair-p (zero other)
               ;; the first two code units each an ASCII character
               (and (funcall zero 0) (funcall other 1)
                    (or (= n 2) (and (funcall zero 2) (funcall other 3))))))
      (cond ((not (evenp n)) nil)
            ((and (zerop (mod n 4)) (z 0) (z 1) (z 2) (nz 3)) :utf-32be)
            ((and (zerop (mod n 4)) (nz 0) (z 1) (z 2) (z 3)) :utf-32le)
            ((pair-p #'z #'nz) :utf-16be)
            ((pair-p #'nz #'z) :utf-16le)
            (t nil)))))

(defun unparsed-text-encoding (octets where declared &key charset media-type json)
  "(values babel-encoding skip) for the resource WHERE whose OCTETS are
   read, DECLARED being the $encoding argument (a string) or NIL — F&O
   3.1 §14.6.1's order:
   - EXTERNAL encoding information first: CHARSET, what the transport
     (an HTTP Content-Type, a mirror's record of one) said;
   - then, for an XML media type — MEDIA-TYPE when the transport gave
     one, else the file's extension (+UNPARSED-TEXT-XML-EXTENSIONS+) —
     the encoding is recognised as XML 1.0 specifies: a byte-order mark,
     else the XML declaration, else UTF-8; $encoding does not override it;
   - otherwise $encoding if present (utf-16 takes its byte order from a
     BOM, big-endian without one);
   - otherwise the implementation-defined heuristic here: a byte-order
     mark (UTF-8, or UTF-16 either way round);
   - with JSON (fn:json-doc), the initial octets' pattern of zero bytes
     (%JSON-OCTET-ENCODING): UTF-16 or UTF-32 either way round;
   - otherwise UTF-8. For json-doc it is ASSUMED — the third value, true
     only here and only with JSON: the case err:FOUT1200 names
     (UNPARSED-TEXT-UNDECODABLE).
   SKIP is the byte-order mark's length, which is not part of the text.

   DECLARED IS JUDGED FIRST, whichever source then decides:
   spec:fn-40#func-unparsed-text “fn:unparsed-text” raises err:FOUT1190 `if the value of the encoding option is not
   a valid encoding name, if the processor does not support the specified
   encoding' — a property of the option, not of the candidate chosen. Until
   2026-10-28 an unsupported name went unread when a charset decided, which
   no test could reach while the QT3 driver dropped the catalogue's
   resource encodings (internal record of 2026-10-28 S12: QT3/QT4 fn-unparsed-text-036 and
   their -lines/-available twins, -40-013)."
  (when declared (%unparsed-text-babel-encoding declared where))
  (multiple-value-bind (bom bom-length) (%unparsed-text-bom octets)
    (let ((xml-p (if media-type
                     (%xml-media-type-p media-type)
                     (member (%resource-extension where)
                             +unparsed-text-xml-extensions+ :test #'string=))))
      (cond
        (charset (%unparsed-text-declared-encoding charset where bom bom-length))
        ((and xml-p bom) (values bom bom-length))
        (xml-p
         (let ((name (%unparsed-text-xml-declared-encoding octets 0)))
           (values (if name (%unparsed-text-babel-encoding name where) :utf-8) 0)))
        (declared (%unparsed-text-declared-encoding declared where bom bom-length))
        (bom (values bom bom-length))
        ((and json (%json-octet-encoding octets)) (values (%json-octet-encoding octets) 0))
        ;; ASSUMED under F&O 4.0 for every reader: spec:fn-40#id-element-layouts “Element Layouts” there raises
        ;; err:FOUT1200 `if the encoding candidate is absent and the string
        ;; representation of the retrieved resource contains octets that
        ;; cannot be decoded into Unicode characters using the encoding
        ;; determined by bin:infer-encoding' (QT4 fn-csv-doc-bom-005)
        (t (values :utf-8 0 (or json (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0))))))))

(defun %unparsed-text-declared-encoding (name where bom bom-length)
  "(values babel-encoding skip) for an encoding NAME given from outside
   the octets — $encoding, or a transport's charset. utf-16 takes its
   byte order from a BOM (big-endian without one); a BOM that agrees is
   skipped."
  (let ((enc (%unparsed-text-babel-encoding name where)))
    (cond ((and (eq enc :utf-16) (member bom '(:utf-16be :utf-16le))) (values bom bom-length))
          ((eq enc :utf-16) (values :utf-16be 0))
          ((and (eq enc :utf-8) (eq bom :utf-8)) (values :utf-8 3))
          (t (values enc 0)))))

(defun unparsed-text-undecodable (where enc assumed)
  "Refuse the octets of WHERE, which do not decode as ENC: err:FOUT1190,
   octets \"that cannot be decoded into Unicode characters using the
   specified encoding\" (F&O 3.1 §14.6.1). ASSUMED — fn:json-doc's UTF-8,
   taken because no $encoding, no external information and no octet
   pattern named another (UNPARSED-TEXT-ENCODING's third value) — is
   err:FOUT1200 instead, the code F&O 3.1 defines for \"$encoding is
   absent and the processor cannot infer the encoding using external
   information and the encoding is not UTF-8\"; F&O 3.1 §17.5.2 lets
   json-doc raise any error fn:unparsed-text defines. The corpus accepts
   only FOUT1200 there (JSONTestSuite i_string_invalid_utf-8 and nine
   more, FOUT1190 until 2026-10-08). fn:unparsed-text keeps FOUT1190 for
   the same octets under 3.1: its corpus accepts either (QT3
   fn-unparsed-text-038, bug 21885), and engine-gaps pins FOUT1190 there.
   Under 4.0 every reader is ASSUMED when no encoding was given
   (UNPARSED-TEXT-ENCODING; spec:fn-40#id-element-layouts “Element Layouts”, 2026-10-14)."
  (if assumed
      (error "err:FOUT1200 — ~a is not UTF-8, and no encoding was given or can be inferred"
             where)
      (error "err:FOUT1190 — fn:unparsed-text: cannot decode ~a as ~(~a~)" where enc)))

(defun unparsed-text-decode (octets where declared &key charset media-type json fallback)
  "OCTETS of the resource WHERE as fn:unparsed-text's string: the
   encoding UNPARSED-TEXT-ENCODING infers (DECLARED is $encoding or NIL),
   CHARSET / MEDIA-TYPE being what a transport said (RETRIEVE-RESOURCE),
   the byte-order mark dropped, err:FOUT1190 for octets that do not
   decode and for a character XML does not permit
   (UNPARSED-TEXT-XML-CHARS). Every retrieval path — a schemeless path,
   the file: and zip part schemes — decodes here.

   JSON is fn:json-doc's reading (F&O 3.1 §17.5.2): \"rather than raising
   an error as fn:unparsed-text#1 does\", characters XML does not permit
   are KEPT, for parse-json's reader to hand to its fallback as escapes
   (JSON-HANDLE-RAW-INVALID) or refuse where the grammar admits none
   (2026-10-08; FOUT1190 before).

   FALLBACK is F&O 4.0's option (spec:fn-40#func-unparsed-text “fn:unparsed-text”): `If $fallback is true,
   any character that cannot be decoded or that is not a permitted
   character is replaced by the Unicode replacement character' — babel's
   lenient decoding, which writes U+FFFD, and the same character for one
   XML does not permit (X41d, 2026-10-17)."
  (multiple-value-bind (enc skip assumed)
      (unparsed-text-encoding octets where declared
                              :charset charset :media-type media-type :json json)
    (let ((s (if fallback
                 (babel:octets-to-string octets :start skip :encoding enc :errorp nil)
                 (handler-case (babel:octets-to-string octets :start skip :encoding enc :errorp t)
                   (error () (unparsed-text-undecodable where enc assumed))))))
      (let ((s (if (and (plusp (length s)) (char= (char s 0) (code-char #xFEFF))) (subseq s 1) s)))
        (cond (json s)
              (fallback (substitute-if (code-char #xFFFD)
                                       (lambda (ch) (not (xml-char-code-p (char-code ch))))
                                       s))
              (t (unparsed-text-xml-chars s where)))))))

(defun unparsed-text-read-file (path enc)
  "Read PATH as text for fn:unparsed-text: its octets (READ-FILE-OCTETS,
   FOUT1170 when unreadable), decoded by UNPARSED-TEXT-DECODE under the
   encoding ENC names (a string, or NIL to infer it)."
  (unparsed-text-decode (read-file-octets path) path enc))

(defun %unparsed-text (uri encoding &key json fallback)
  "FN:|UNPARSED-TEXT|'s retrieval and decoding of URI, ENCODING its
   $encoding — and, with JSON, fn:json-doc's (F&O 3.1 §17.5.2: the same
   resource read as fn:unparsed-text reads it, \"except that\" characters
   XML does not permit are kept; UNPARSED-TEXT-DECODE). Split out of
   FN:|UNPARSED-TEXT| on 2026-10-08 so that json-doc retrieves through the
   one resolver rather than calling the function and inheriting its
   FOUT1190."
  (cond
    ((null uri) nil)
    ((stringp uri)
     ;; ENC is the $encoding NAME as given, or NIL: with none the
     ;; encoding is INFERRED (UNPARSED-TEXT-ENCODING — the XML rules for
     ;; an XML resource, else a byte-order mark, else UTF-8), which a
     ;; default of utf-8 here used to pre-empt (unparsed-text-2001's
     ;; UTF-16 file failed to decode).
     (let ((enc (cond
                  ((null encoding) nil)
                  ((stringp encoding) encoding)
                  (t (princ-to-string encoding)))))
       ;; THE SHARED RESOLVER (RETRIEVE-RESOURCE): a mirror entry, a
       ;; scheme handler, or a schemeless path against the base — with
       ;; whatever the transport said about the octets, so its charset
       ;; is F&O 3.1 §14.6.1's external encoding information. A handler that
       ;; speaks only the older string protocol (cl-archive-xpath's
       ;; archive:) is still asked through it.
       ;; a URI this transformation has written is XTDE1500 (XSLT 3.0
       ;; §25.2): internal record of 2026-11-30
       (refuse-read-of-written-resource uri "fn:unparsed-text")
       (let ((r (retrieve-resource uri)))
         (cond (r (unparsed-text-decode (resource-octets r) uri enc
                                        :charset (resource-charset r)
                                        :media-type (resource-media-type r)
                                        :json json :fallback fallback))
               ((dispatch-uri-unparsed-text uri enc))
               (t (error "err:FOUT1170 — fn:unparsed-text: cannot retrieve ~a" uri))))))
    ((cl-xml-vocabularies/dom:node-p uri)
     (%unparsed-text (cl-xml-vocabularies/dom:string-value uri) encoding :json json :fallback fallback))
    ;; an xs:anyURI promotes to the xs:string the signature declares
    ;; (XPath 3.1 §B.1 type promotion), as FN:|DOC| already takes it;
    ;; refused until 2026-10-06 (XSLT30TS catalog-005b: unparsed-text of
    ;; an attribute typed xs:anyURI by the catalog's schema)
    ((and (xt:typed-value-p uri) (stringp (xt:tv-value uri)))
     (%unparsed-text (xt:tv-value uri) encoding :json json :fallback fallback))
    (t (error "fn:unparsed-text: ~S is not a URI" uri))))

(defun %unparsed-text-options (options function
                               &optional (described '("encoding" "normalize-newlines" "fallback")))
  "The $options argument of fn:unparsed-text, -lines or -available as
   (values ENCODING NORMALIZE-NEWLINES FALLBACK). spec:fn-40#func-unparsed-text “fn:unparsed-text”: `The
   $options argument, for backwards compatibility reasons, may be supplied
   either as a map, or as a string. Supplying a value $S that is not a map
   is equivalent to supplying the map { \"encoding\": $S }. After that
   substitution, the option parameter conventions apply' — the options
   DESCRIBED (fn:unparsed-text's three; fn:unparsed-text-lines describes
   encoding and fallback only), read by spec:fn-40#options “Options”'s owners (%OPTIONS-MAP
   and its readers). A value that is neither a map nor a string fails the
   declared type (xs:string | map(*))?: err:XPTY0004. Under 3.1 the
   argument is an atomized $encoding string. X41d, 2026-10-17."
  (let ((o (if (and (consp options) (null (cdr options))) (car options) options)))
    (if (xm:xdm-map-p o)
        (let ((m (%options-map o described function)))
          (values (%option-string m "encoding" function nil "xs:string?")
                  (%option-boolean m "normalize-newlines" function nil)
                  (%option-boolean m "fallback" function nil)))
        (let ((s (if (xt:typed-value-p o) (xt:unwrap o) o)))
          (unless (or (null s) (stringp s))
            (coded-error "err:XPTY0004 — ~a: $options must be a string or a map, not ~s" function o))
          (values s nil nil)))))

(defun %newlines-normalized (s)
  "S with each CR LF pair and each lone CR as one LF — spec:fn-40#func-unparsed-text “fn:unparsed-text”'s
   normalize-newlines: `The character U+000D (CARRIAGE RETURN) and the
   character pair (U+000D (CARRIAGE RETURN) , U+000A (NEWLINE) ) are
   converted to the single character U+000A (NEWLINE)'. NIL stays NIL."
  (if (or (null s) (not (find #\Return s)))
      s
      (with-output-to-string (out)
        (loop with n = (length s)
              with i = 0
              while (< i n)
              do (let ((c (char s i)))
                   (cond ((char/= c #\Return) (write-char c out))
                         (t (write-char #\Newline out)
                            (when (and (< (1+ i) n) (char= (char s (1+ i)) #\Newline))
                              (incf i))))
                   (incf i))))))

(defun fn:|unparsed-text| (uri &optional options)
  ;; node-safe: takes a URI/string argument; the node
  ;; protocol appears only to PRODUCE or to accept a node as a
  ;; convenience whose atomization is the same string.
  "fn:unparsed-text($source as xs:string?, $options as (xs:string |
   map(*))? := {}) as xs:string? — XPath/XSLT 2.0 §16.3.2, and
   spec:fn-40#func-unparsed-text “fn:unparsed-text”'s $options (%UNPARSED-TEXT-OPTIONS). Returns the URI's content
   as a string."
  (multiple-value-bind (encoding normalize-newlines fallback)
      (%unparsed-text-options options "fn:unparsed-text")
    (let ((s (%unparsed-text uri encoding :fallback fallback)))
      (if normalize-newlines (%newlines-normalized s) s))))

(defun fn:|unparsed-text-available| (uri &optional encoding)
  "fn:unparsed-text-available($uri, $encoding) — true iff
   fn:unparsed-text would succeed. Returns :true/:false — a bare
   NIL from a boolean producer reads as the EMPTY SEQUENCE at
   value-comparison seams (gap-32).

   spec:fn-40#func-unparsed-text-available “fn:unparsed-text-available”: false when the call `would fail with a non-recoverable
   dynamic error' — so a type error in ENCODING, which F&O 4.0 lets be an
   $options map, is raised here first (%UNPARSED-TEXT-OPTIONS; X41d)."
  (%unparsed-text-options encoding "fn:unparsed-text-available")
  (if (handler-case (and (fn:|unparsed-text| uri encoding) t)
        (error () nil))
      :true :false))

(defun fn:|unparsed-text-lines| (uri &optional options)
  "fn:unparsed-text-lines($href, $encoding?) as xs:string* — F&O 3.1
   §14.6.6 @func-unparsed-text-lines, which defines it as
   `fn:tokenize(fn:unparsed-text($href, $encoding), '\\r\\n|\\r|\\n')
   [not(position()=last() and .='')]'. Written as that expression: the
   same retrieval, decoding and errors as fn:unparsed-text (FOUT1170,
   FOUT1190), then the same split — and a resource ending in a newline
   gives no empty last line.

   spec:fn-40#func-unparsed-text-lines “fn:unparsed-text-lines” describes two options, encoding and fallback
   (%UNPARSED-TEXT-OPTIONS), and defines the result through
   `unparsed-text($source, map:put($options, 'normalize-newlines',
   true()))' split at `\\n' — the same lines (X41d, 2026-10-17)."
  (multiple-value-bind (encoding normalize-newlines fallback)
      (%unparsed-text-options options "fn:unparsed-text-lines" '("encoding" "fallback"))
    (declare (ignore normalize-newlines))
    (let* ((text (%unparsed-text uri encoding :fallback fallback))
           (lines (and text (fn:|tokenize| text "\\r\\n|\\r|\\n"))))
      (if (and lines (string= (car (last lines)) ""))
          (butlast lines)
          lines))))

(defun %octets-at-p (octets i s)
  "Do OCTETS hold the ASCII string S at I?"
  (and (<= (+ i (length s)) (length octets))
       (loop for c across s for k from i
             always (= (char-code c) (aref octets k)))))

(defun %octets-skip-past (octets i s)
  "The index just after the next ASCII string S at or after I, or NIL."
  (let ((p (search (map 'vector #'char-code s) octets :start2 i)))
    (and p (+ p (length s)))))

(defun %octets-skip-doctype (octets i)
  "The index just after a DOCTYPE declaration whose body starts at I —
   its closing `>' at bracket depth zero, quoted literals and comments
   in the internal subset stepped over — or NIL if it never closes."
  (let ((depth 0))
    (loop
      (when (>= i (length octets)) (return nil))
      (let ((c (code-char (aref octets i))))
        (cond ((member c '(#\" #\'))
               (let ((close (position (aref octets i) octets :start (1+ i))))
                 (unless close (return nil))
                 (setf i (1+ close))))
              ((and (plusp depth) (%octets-at-p octets i "<!--"))
               (setf i (or (%octets-skip-past octets i "-->") (return nil))))
              ((char= c #\[) (incf depth) (incf i))
              ((char= c #\]) (decf depth) (incf i))
              ((and (char= c #\>) (zerop depth)) (return (1+ i)))
              (t (incf i)))))))

(defun %octets-start-tag-p (octets i)
  "Does a start tag begin at I — `<' then a name-start character (an
   ASCII letter, `_', `:', or any non-ASCII octet of a multi-byte one)?"
  (and (< (1+ i) (length octets))
       (= (aref octets i) 60)
       (let ((c (code-char (aref octets (1+ i)))))
         (or (alpha-char-p c) (char= c #\_) (char= c #\:)
             (> (char-code c) 127)))))

(defun %octets-closed-start-tag (octets i)
  "OCTETS up to and including the start tag at I, then its end tag — or
   the tag alone when it is an empty-element tag; NIL if the tag never
   closes. Quoted attribute values may hold `>'."
  (let ((quote-byte nil) (end nil))
    (loop for k from (1+ i) below (length octets)
          for b = (aref octets k)
          do (cond (quote-byte (when (= b quote-byte) (setf quote-byte nil)))
                   ((member b '(34 39)) (setf quote-byte b))
                   ((= b 62) (setf end k) (return))))
    (when end
      (let* ((name-end (or (position-if (lambda (b) (member b '(32 9 10 13 47 62)))
                                        octets :start (1+ i))
                           end))
             (head (subseq octets 0 (1+ end))))
        (if (= (aref octets (1- end)) 47)
            head
            (concatenate '(vector (unsigned-byte 8))
                         head #(60 47) (subseq octets (1+ i) name-end) #(62)))))))

(defun xml-first-start-tag-prefix (octets)
  "OCTETS cut after the document's FIRST element start tag, with that
   element closed — or NIL when no start tag follows a prolog this scan
   can step over. The prolog is whitespace, the XML declaration and
   processing instructions (`<?…?>'), comments (`<!--…-->') and one
   DOCTYPE, whose internal subset is skipped with its brackets, quotes
   and comments honoured. Markup delimiters are ASCII, so the scan runs
   on octets for any ASCII-compatible encoding; the parser that reads
   the prefix decodes it (STREAM-AVAILABLE)."
  (let ((i (if (and (>= (length octets) 3)
                    (= (aref octets 0) #xEF) (= (aref octets 1) #xBB) (= (aref octets 2) #xBF))
               3 0)))
    (loop
      (setf i (or (position-if-not (lambda (b) (member b '(32 9 10 13))) octets :start i)
                  (return nil)))
      (setf i (cond ((%octets-at-p octets i "<?") (%octets-skip-past octets i "?>"))
                    ((%octets-at-p octets i "<!--") (%octets-skip-past octets i "-->"))
                    ((%octets-at-p octets i "<!DOCTYPE") (%octets-skip-doctype octets (+ i 9)))
                    ((%octets-start-tag-p octets i)
                     (return (%octets-closed-start-tag octets i)))
                    (t nil)))
      (unless i (return nil)))))

(defun %stream-available-path (uri)
  "(values PATH READABLE) for fn:stream-available's string URI: PATH the
   local file it names — an override, a file: URI, or a schemeless one
   against the base — or NIL when it names none (a registered handler may
   still retrieve it: RETRIEVE-RESOURCE, http(s) when that optional system
   is loaded); READABLE false when there is a PATH the read cell refuses
   (DOM:*TRUST-LOCAL-FILES*, unprobed; an override's path is the host's own
   and admitted; internal record of 2026-11-09) or that does not exist. Split from
   FN:|STREAM-AVAILABLE| when the trust check took it into the CC band."
  (let ((path (or (uri-override uri)
                  ;; a file: URI on this machine (%FILE-HANDLER-PATH); one on
                  ;; another host, or a network-path reference //host/p
                  ;; (file://host/p once resolved), is NIL here and NIL from
                  ;; RETRIEVE-RESOURCE, so false
                  (and (string= (or (parse-uri-scheme uri) "") "file")
                       (%file-handler-path uri))
                  (and (not (network-path-reference-p uri))
                       (let ((base (static-base-local-path)))
                         (if (and base (not (position #\: uri)))
                             (merge-pathnames uri base)
                             (and (not (position #\: uri)) (pathname uri))))))))
    (values path
            (or (null path)
                (and (or (uri-override uri)
                         (cl-xml-vocabularies/dom:trust-admits-path-p
                          cl-xml-vocabularies/dom:*trust-local-files* path))
                     (probe-file path)
                     t)))))

(defun fn:|stream-available| (uri)
  "fn:stream-available($uri as xs:string?) as xs:boolean — XSLT 3.0
   §18.1.3 @func-stream-available. True when the resource can be
   retrieved and is well-formed `at least as far as the end of the first
   element start tag' (prolog (EmptyElemTag | STag)); the REC's note has
   the parser retrieve what the DOCTYPE references on the way. So the
   octets up to that tag, closed, are PARSED — with the file as LOCATION
   for the DTD's external identifiers — and a later defect (a truncated
   file, a second top-level element) does not make it false, while a
   file with no element at all, or one that is not XML, does. The empty
   sequence is false. The URI resolves as fn:unparsed-text's does: an
   override, a file: URI, or a schemeless one against the base."
  (xt:xpath-bool
   ;; $uri is xs:string?: the call atomizes it (the default :atomic
   ;; convention), so a node never arrives here.
   (let ((uri (if (consp uri) (car uri) uri)))
     (and (stringp uri)
          (multiple-value-bind (path readable) (%stream-available-path uri)
            (and readable
                 (handler-case
                     (let* ((octets (if path
                                        (read-file-octets path)
                                        (let ((r (retrieve-resource uri)))
                                          (and r (resource-octets r)))))
                            (prefix (and octets (xml-first-start-tag-prefix octets))))
                       (and prefix
                            (cl-xml-vocabularies/dom:parse-xml
                             (coerce prefix '(simple-array (unsigned-byte 8) (*)))
                             :location path)
                            t))
                   (error () nil))))))))

;; fn:unparsed-binary (XSLT 3.0) requires registering 'unparsed-binary'
;; in the com.afluentlife.fn package's external-symbols list. The
;; HANDLE-UNPARSED-BINARY method is implemented in case that
;; registration arrives later; until then no XPath-callable
;; entry exists. Library-internal callers can use
;; DISPATCH-URI-UNPARSED-BINARY directly.

;;; ╔══════════════════════════════════════════════════════════════════╗
;;; ║  6. Default registration                                         ║
;;; ╚══════════════════════════════════════════════════════════════════╝
;;;
;;; Register the file:// handler at load time. Other handlers
;;; (cl-archive-xpath's archive://, future http://, etc.) register
;;; themselves when their library is loaded.

(register-uri-scheme-handler "file" (make-instance 'file-scheme-handler))
;; The archive-part spellings. cl-archive-xpath, when loaded, registers
;; its own `archive' reader afterwards and wins that one.
(let ((zip-handler (make-instance 'zip-scheme-handler)))
  (dolist (scheme +archive-part-schemes+)
    (register-uri-scheme-handler scheme zip-handler)))

(defun %uri-components (s)
  "S split per RFC 3986 appendix B — (values SCHEME AUTHORITY PATH QUERY
   FRAGMENT), an undefined component NIL (an empty one \"\").

   Named groups, so an absent component is the unset group and an empty
   one the empty string, with no presence registers to count. The
   appendix's `.' is any character: the fragment matches in single-line
   mode, so every string splits. With `.*' a fragment holding a newline
   could not reach `$', the scan answered NIL and this function signalled
   a Lisp TYPE-ERROR. fn:resolve-uri never reached that: it refuses such a
   string as FORG0002 first. Any other caller would have."
  (heddle:with-captures (scheme authority (path :required) query fragment)
      ('(:sequence
         :modeless-start-anchor
         (:greedy-repetition 0 1 (:sequence (:named-register scheme (:greedy-repetition 1 nil (:inverted-char-class #\: #\/ #\? #\#))) #\:))
         (:greedy-repetition 0 1 (:sequence "//" (:named-register authority (:greedy-repetition 0 nil (:inverted-char-class #\/ #\? #\#)))))
         (:named-register path (:greedy-repetition 0 nil (:inverted-char-class #\? #\#)))
         (:greedy-repetition 0 1 (:sequence #\? (:named-register query (:greedy-repetition 0 nil (:inverted-char-class #\#)))))
         (:greedy-repetition 0 1 (:sequence #\# (:named-register fragment (:group (:flags :single-line-mode-p) (:greedy-repetition 0 nil :everything)))))
         :modeless-end-anchor)
       s)
    (values scheme authority path query fragment)))

(defun %remove-dot-segments (path)
  "RFC 3986 §5.2.4, the remove_dot_segments loop over PATH."
  (let ((in path) (out '()))
    (flet ((prefix-p (p) (and (>= (length in) (length p)) (string= p in :end2 (length p)))))
      (loop while (plusp (length in))
            do (cond ((prefix-p "../") (setf in (subseq in 3)))
                     ((prefix-p "./") (setf in (subseq in 2)))
                     ((prefix-p "/./") (setf in (subseq in 2)))
                     ((string= in "/.") (setf in "/"))
                     ((prefix-p "/../") (setf in (subseq in 3)) (pop out))
                     ((string= in "/..") (setf in "/") (pop out))
                     ((or (string= in ".") (string= in "..")) (setf in ""))
                     (t (let ((end (or (position #\/ in :start 1) (length in))))
                          (push (subseq in 0 end) out)
                          (setf in (subseq in end)))))))
    (format nil "~{~a~}" (reverse out))))

(defun %merge-reference-path (base-authority base-path ref-path)
  "RFC 3986 §5.2.3: REF-PATH, a relative-path reference, merged with the
   base's path."
  (if (and base-authority (string= base-path ""))
      (concatenate 'string "/" ref-path)
      (concatenate 'string
                   (subseq base-path 0 (1+ (or (position #\/ base-path :from-end t) -1)))
                   ref-path)))

(defun %rfc3986-resolve (ref base)
  "The target URI of reference REF against BASE — RFC 3986 §5.2.2 (the
   strict algorithm) and RFC 3986 §5.3 recomposition. Replaces PURI's MERGE-URIS,
   which kept the dot segments of an absolute-path reference
   (resolve-uri('/./.', …) — XSLT30TS resolve-uri-022/023) and gave a
   bare authority the path \"/\" (`//g' became http://g/, base-uri-006)."
  (multiple-value-bind (rs ra rp rq rf) (%uri-components ref)
    (multiple-value-bind (bs ba bp bq) (%uri-components base)
      (multiple-value-bind (ts ta tp tq)
          (cond (rs (values rs ra (%remove-dot-segments rp) rq))
                (ra (values bs ra (%remove-dot-segments rp) rq))
                ((string= rp "") (values bs ba bp (or rq bq)))
                ((char= (char rp 0) #\/) (values bs ba (%remove-dot-segments rp) rq))
                (t (values bs ba (%remove-dot-segments (%merge-reference-path ba bp rp)) rq)))
        (with-output-to-string (o)
          (when ts (format o "~a:" ts))
          (when ta (format o "//~a" ta))
          (write-string tp o)
          (when tq (format o "?~a" tq))
          (when rf (format o "#~a" rf)))))))

(defun %leiri-check-form (u)
  "U with the characters a LEIRI admits beyond a URI — space and
   `<>\"{}|\\^`' (the W3C LEIRI Working Group Note, 2008) — percent-encoded, for a
   URI parser's validity check. Never the value returned."
  (if (notany (lambda (c) (find c " <>\"{}|\\^`")) u)
      u
      (with-output-to-string (o)
        (loop for c across u
              do (if (find c " <>\"{}|\\^`")
                     (format o "%~2,'0X" (char-code c))
                     (write-char c o))))))

(defun %uri-reference-chars-p (u)
  "Is every character of U one RFC 3986's generic syntax admits — an
   unreserved or reserved character, a `%' followed by two hex digits —
   or a non-ASCII one (an IRI's ucschar)? The character-level half of
   validity, for the strings PURI's stricter grammar refuses."
  (loop with n = (length u)
        for i from 0 below n
        for c = (char u i)
        always (cond ((> (char-code c) 127) t)
                     ((alphanumericp c) t)
                     ((char= c #\%)
                      (and (< (+ i 2) n)
                           (digit-char-p (char u (+ i 1)) 16)
                           (digit-char-p (char u (+ i 2)) 16)))
                     (t (find c "-._~:/?#[]@!$&'()*+,;=")))))

(defun %uri-reference-valid (u)
  "fn:resolve-uri's validity test of U: the PURI URI object, :ABSOLUTE,
   or NIL for no URI reference.
   - PURI VALIDATES (its parse refuses what is no URI reference), and a
     second `#' — a fragment holds none (RFC 3986 §3.5) — is refused
     beside it (resolve-uri-018/019).
   - LEIRIs are accepted: the characters a LEIRI admits and a URI does
     not (a space, `<>\"{}|\\^`') are percent-encoded for PURI's check
     ONLY (%LEIRI-CHECK-FORM), and the string resolved is the one given
     — whether to accept them is implementation-defined (QT3
     fn-resolve-uri-32 allows either answer; XSLT30TS type-functions-0304
     resolves \"two organizations\", as Saxon does). Refused until
     2026-10-05.
   - PURI also refuses a `:' in the path of an absolute URI —
     `business-enforcement::link-chain.common', `x:a:b' — which RFC 3986
     §3.3's pchar admits (type-functions-0304); such a string, WITH a
     scheme, is checked at the character level instead and answers
     :ABSOLUTE."
  (and (<= (count #\# u) 1)
       (let ((checked (%leiri-check-form u)))
         (or (handler-case (puri:parse-uri checked)
               (puri:uri-parse-error () nil))
             (and (parse-uri-scheme u)
                  (%uri-reference-chars-p checked)
                  :absolute)))))

(defun %resolution-base (base-s)
  "BASE-S, fn:resolve-uri's base string, as the resolution uses it. Its
   fragment identifier — in a valid IRI `#' only ever delimits one — is,
   under XPath 3.1, FORG0002: F&O 3.1 §6.1 refuses a $base that `is not a
   suitable IRI to use as input to the chosen resolution algorithm (for
   example, … if it contains a fragment identifier)' (QT3 fn-resolve-uri-26;
   until 2026-10-08 the merge dropped it). Under 4.0 it is dropped:
   spec:fn-40#func-resolve-uri “fn:resolve-uri”, `In XPath 4.0, attempting to resolve against an
   absolute URI that includes a fragment identifier is no longer an error,
   the fragment identifier is simply ignored' (PR 426; QT4
   fn-resolve-uri-26a/-26b were FORG0002 until 2026-10-28, internal record of 2026-10-28 S10).
   NIL stays NIL."
  (let ((hash (and base-s (position #\# base-s))))
    (cond ((null hash) base-s)
          ((eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
           (subseq base-s 0 hash))
          (t (error "err:FORG0002 — fn:resolve-uri: the base ~s has a fragment identifier"
                    base-s)))))

(defun %note-opaque-base (rel base)
  "Note a relative reference REL resolved against BASE, a base URI that is not
   hierarchical (`urn:doi:1'), against which nothing resolves (internal record of 2026-12-03)."
  (let ((scheme (and base (plusp (length rel)) (not (parse-uri-scheme rel))
                     (parse-uri-scheme base))))
    (when (and scheme (< (1+ (length scheme)) (length base))
               (char/= #\/ (char base (1+ (length scheme)))))
      (cl-xml-vocabularies/dom:note-conformance :opaque-base-uri))))

(defun fn:|resolve-uri| (relative &optional base)
  "fn:resolve-uri($relative as xs:string?, $base as xs:string?) =>
   xs:anyURI? — RFC 3986 §5.2 resolution (%RFC3986-RESOLVE). Empty $relative =>
   empty. Absent $base falls back to the runtime's static base URI;
   no base at all with a relative input raises err:FONS0005.
   Unparseable inputs raise err:FORG0002.

   Returns an xs:anyURI-TAGGED value, not a bare string — the
   signature above already promised xs:anyURI?; XSLT30TS
   base-uri-007 asserts `resolve-uri(...) instance of xs:anyURI?`
   directly. Found via the Swift/Saxon/CL differential, 2026-08-19."
  (when relative
    (let* ((rel (to-xpath-string relative))
           (base-s (if base
                       (to-xpath-string base)
                       (static-base-uri-string))))
      (%note-opaque-base rel base-s)
      ;; An archive-part form (`zip:file:/a.zip!/w/d.xml' and kin) is no
      ;; URI to PURI (`!' — "illegal URI"), so it is decided BEFORE PURI
      ;; sees either string: an absolute one stands, a relative one
      ;; merges into the base's part (RESOLVE-AGAINST-ARCHIVE-PART) —
      ;; the base URI of a document fn:doc read out of an archive.
      (when (archive-part-scheme-p (parse-uri-scheme rel))
        (return-from fn:|resolve-uri| (xt:make-typed-value :type :anyuri :value rel)))
      (when (and base-s (null (parse-uri-scheme rel)))
        (let ((in-archive (resolve-against-archive-part rel base-s)))
          (when in-archive
            (return-from fn:|resolve-uri|
              (xt:make-typed-value :type :anyuri :value in-archive)))))
      ;; Validity is %URI-REFERENCE-VALID's; the merge is %RFC3986-RESOLVE's.
      (flet ((valid (u) (%uri-reference-valid u)))
        (let ((rel-uri (valid rel)))
          (unless rel-uri
            (error "err:FORG0002 — fn:resolve-uri: invalid URI: ~s" rel))
          ;; F&O 3.1 §6.1: "The following rules apply in order: … If
          ;; $relative is an absolute IRI (as defined above), then it is
          ;; returned unchanged." — BEFORE $base is consulted, so neither its
          ;; validity nor its absence can refuse an absolute $relative. Until
          ;; 2026-10-04 the base was validated first, and
          ;; `resolve-uri("http://www.examples.com", "")' was FORG0002 "the
          ;; base \"\" is not an absolute URI" (QT3 fn-resolve-uri-5, -16..-19
          ;; and siblings — 10 of the set's 11 failures). The base refusals
          ;; below keep holding where the base IS used: a relative $relative.
          (when (or (eq rel-uri :absolute) (puri:uri-scheme rel-uri))
            (return-from fn:|resolve-uri| (xt:make-typed-value :type :anyuri :value rel)))
          (unless (or (null base-s) (valid base-s))
            (error "err:FORG0002 — fn:resolve-uri: invalid URI: ~s / ~s"
                   rel base-s))
          ;; F&O 3.1 §6.1: a $base that is not an absolute URI is
          ;; FORG0002 — a relative path (QT3 CombinedErrorCodes FORG0009,
          ;; `resolve-uri('../../', '../../')') and an absolute PATH alike
          ;; (XSLT30TS resolve-uri-017, `/html/base/'). The engine's own
          ;; bases reach here as file: URIs (XDM-URI), which is what made
          ;; the second refusable (2026-09-29).
          (when (and base base-s (null (parse-uri-scheme base-s)))
            (error "err:FORG0002 — fn:resolve-uri: the base ~s is not an absolute URI"
                   base-s))
          ;; a fragment in the base: 3.1's FORG0002, 4.0 drops it
          (setf base-s (%resolution-base base-s))
          (xt:make-typed-value
           :type :anyuri
           :value (cond
                    ((null base-s)
                     (error "err:FONS0005 — fn:resolve-uri: no base URI available"))
                    (t (%rfc3986-resolve rel base-s)))))))))

(defun fn:|static-base-uri| ()
  "fn:static-base-uri() => xs:anyURI? — the static context's base
   URI when one is known (XSLT sets it from the stylesheet).

   Tagged xs:anyURI, not a bare string — XSLT30TS base-uri-008
   asserts `static-base-uri() instance of xs:anyURI?` directly.
   Found via the Swift/Saxon/CL differential, 2026-08-19."
  (let ((b (cl-xml-vocabularies/fn::xpath-runtime-xslt-base-uri
             cl-xml-vocabularies/fn:*xpath-runtime*)))
    (when b (xt:make-typed-value :type :anyuri :value (xdm-uri b)))))

;;; F&O 3.1 §5.3.5, third arm: a RELATIVE collation URI 'is resolved
;;; against the base-URI from the static context'. The collation module
;;; sits beneath this runtime, so it asks through a hook; the base it
;;; gets is exactly fn:static-base-uri's (Arc 3 of the collation census,
;;; 2026-09-02).
(setf cl-xml-vocabularies/collation:*relative-collation-base*
      (lambda ()
        ;; Through fn:static-base-uri itself, so the two cannot drift
        ;; (and so the context table's anchor on that function's own
        ;; carrier read stays unique).
        (let ((b (fn:|static-base-uri|)))
          (and b (xt:tv-value b)))))

(defun fn:|json-doc| (href &optional options)
  "fn:json-doc($href as xs:string?, $options as map(*)?) =>
   item()? — F&O 3.1 §17.5.2: parse-json(unparsed-text($href)), except
   that characters XML does not permit reach parse-json rather than
   raising (%UNPARSED-TEXT's JSON reading). Its options are parse-json's
   (`as defined by fn:parse-json'), checked before the retrieval
   (%OPTIONS-MAP-40, X45a)."
  (%options-map-40 options "json-doc" "fn:json-doc")
  (when href
    (fn:|parse-json| (%unparsed-text href nil :json t) options)))

(defvar *profile-closed-cells* '()
  "Specials of layers that load after this file, each a capability the
   transform-untrusted profile binds to NIL for its extent: the XSLT layer's
   XSLT:*DYNAMIC-EVALUATION-ENABLED* (xsl:evaluate off, XTDE3175; internal record of 2026-12-17),
   added there. A layer not loaded closes nothing.")

;;; ===================================================================
;;; The transform-untrusted profile
;;; ===================================================================
;;;
;;; One call a host makes around code it does not trust — a stylesheet, a
;;; query, an expression, and the documents they read — that binds every
;;; cell the engine bounds untrusted input with, and nothing else: outside
;;; it every default is as it was. It never loosens a cell the host has
;;; already tightened.

(defun call-with-transform-untrusted-profile
    (thunk &key (trust-local-files nil)
                (quota '(:deadline-ms 30000 :memory-bytes 1073741824))
                (document-depth-limit 2000)
                (picture-width-limit 10000)
                (numeric-digit-limit 100000)
                (document-new-namespace-limit 1000)
                (document-new-name-limit 10000))
  "Call THUNK under the transform-untrusted profile, and return its values:
     - local files: DOM:*TRUST-LOCAL-FILES* is TRUST-LOCAL-FILES — NIL by
       default, so no local file is read and no result delivered (FODC0016),
       or a directory the host admits; DOM:*TRUST-EXPATH-FILE* and
       DOM:*TRUST-EXTERNAL* are NIL (no EXPath File, no external entities);
     - the environment and dynamic evaluation: DOM:*TRUST-ENVIRONMENT* is NIL
       (fn:environment-variable and fn:available-environment-variables
       answer none) and every cell of *PROFILE-CLOSED-CELLS* NIL —
       xsl:evaluate disabled, XTDE3175, unless the host passes
       :enable-dynamic-evaluation to a TRANSFORM inside (internal record of 2026-12-17);
     - an evaluation quota, QUOTA (DOM:MAKE-EVALUATION-QUOTA's keys; 30 s of
       wall time and a 1 GB ledger by default; NIL for none), unless the
       host has already armed one, which then stands;
     - DOM:*DOCUMENT-DEPTH-LIMIT*, FN:*PICTURE-WIDTH-LIMIT* and
       XNUM:*NUMERIC-DIGIT-LIMIT* each at most the value given (by default
       their own defaults: 2,000 levels, 10,000 characters, 100,000 digits),
       or the host's when that is tighter;
     - what one parsed document may leave in the image:
       DOM:*DOCUMENT-NEW-NAMESPACE-LIMIT* and DOM:*DOCUMENT-NEW-NAME-LIMIT*
       at most the value given (1,000 namespace names and 10,000 names new
       to the image; no limit outside the profile; internal record of 2026-12-17).
   Each limit refuses with its own code: XPDY0130 for the quota, the depth,
   the width and the names, the numeric cap its door's
   (XNUM:*NUMERIC-DIGIT-LIMIT*).
   Opt-in: nothing outside the call changes."
  (flet ((tighter (current given)
           (cond ((null given) current)
                 ((null current) given)
                 (t (min current given)))))
    (let ((cl-xml-vocabularies/dom:*trust-local-files* trust-local-files)
          (cl-xml-vocabularies/dom:*trust-expath-file* nil)
          (cl-xml-vocabularies/dom:*trust-external* nil)
          (cl-xml-vocabularies/dom:*trust-environment* nil)
          (cl-xml-vocabularies/dom:*evaluation-quota*
            (or cl-xml-vocabularies/dom:*evaluation-quota*
                (and quota (apply #'cl-xml-vocabularies/dom:make-evaluation-quota quota))))
          (cl-xml-vocabularies/dom:*document-depth-limit*
            (tighter cl-xml-vocabularies/dom:*document-depth-limit* document-depth-limit))
          (*picture-width-limit* (tighter *picture-width-limit* picture-width-limit))
          (xn:*numeric-digit-limit* (tighter xn:*numeric-digit-limit* numeric-digit-limit))
          (cl-xml-vocabularies/dom:*document-new-namespace-limit*
            (tighter cl-xml-vocabularies/dom:*document-new-namespace-limit*
                     document-new-namespace-limit))
          (cl-xml-vocabularies/dom:*document-new-name-limit*
            (tighter cl-xml-vocabularies/dom:*document-new-name-limit* document-new-name-limit)))
      (progv *profile-closed-cells* (make-list (length *profile-closed-cells*))
        (funcall thunk)))))

(defmacro with-transform-untrusted-profile ((&rest options) &body body)
  "BODY under the transform-untrusted profile, OPTIONS being
   CALL-WITH-TRANSFORM-UNTRUSTED-PROFILE's keys: the host's one opt-in."
  `(call-with-transform-untrusted-profile (lambda () ,@body) ,@options))
