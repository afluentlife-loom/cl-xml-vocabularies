;;;; core.lisp — the XInclude engine core, over the engine's OWN documents.
;;;;
;;;; Decision of 2026-11-25 (David, 2026-11-25): a spec feature is a thin facade that
;;;; answers the specification exactly, over a core whose machinery is an
;;;; engine API in its own right, so that our own uses are other POLICIES
;;;; over the same core rather than forks of the spec path. This file is
;;;; that core for XML Inclusions (XInclude) Version 1.0 (Second Edition);
;;;; resolver.lisp is the facade (XInclude 1.0's eager resolution),
;;;; htmx-rewrite.lisp a second policy, and lazy inclusion (internal record of 2026-11-25) the
;;;; next.
;;;;
;;;; ── The steps, each a generic function a caller can drive or replace
;;;;
;;;;   INCLUDE-ELEMENT-P     is this node an include      XInclude 1.0 §3.1
;;;;   READ-INCLUDE          its attributes and base      XInclude 1.0 §4.1
;;;;   INCLUDE-WANTED-P      WHEN to resolve it           the spec: always
;;;;   CHECK-INCLUSION-LOOP  the inclusion chain          XInclude 1.0 §4.2.7
;;;;   ACQUIRE               the resource, fetched/read   XInclude 1.0 §4.2
;;;;   RETAIN-DOCUMENT       WHAT is kept between uses    one parse per run
;;;;   SELECT-INCLUDED       the top-level included items XInclude 1.0 §4.2.1
;;;;   FIXUP-ATTRIBUTES      xml:base and xml:lang        XInclude 1.0 §4.5.5
;;;;   EMIT-INCLUDED         the splice                   XInclude 1.0 §4.5
;;;;   FALL-BACK             xi:fallback                  XInclude 1.0 §4.4
;;;;   PROCESS-INCLUDE       the composition of the above, per include
;;;;   COPY-INTO             the walk: a node copied, its includes processed
;;;;   PROCESS-DOCUMENT      a whole document, into a NEW one
;;;;
;;;; ── The representation: the engine's own, and a copy rather than a splice
;;;;
;;;; Until internal record of 2026-11-25 this system parsed with fxml, MUTATED the host in place
;;;; and serialised with fxml, so nothing it built was a node the evaluator
;;;; could see, and none of its steps could be reached without the rest.
;;;; Now a resource is read by the engine's scaffold reader
;;;; (DOM:PARSE-FILE-WITH-BASE-URI, or DOM:PARSE-XML over what fn:'s shared
;;;; resolver retrieves), selected through XPointer's navigator, and the
;;;; result is BUILT with a piece builder: XInclude 1.0 §4.5 defines the
;;;; result infoset as "a copy of the source infoset" with each xi:include
;;;; replaced, which is exactly a builder's walk — and leaves the source
;;;; untouched. A subtree holding no include is blitted whole
;;;; (DOM:PB-APPEND-COPY); only an include's ancestors and the top-level
;;;; included items that take a fixup attribute are rebuilt element by
;;;; element (COPY-ELEMENT).

(in-package #:cl-xml-vocabularies/xinclude)

(defparameter +xinclude-namespace-uri+ "http://www.w3.org/2001/XInclude")

(defparameter +xml-namespace-uri+ "http://www.w3.org/XML/1998/namespace")

(defparameter *include-loop-limit* 128
  "Maximum DEPTH of the inclusion chain: how many xi:include elements'
   content may be in process around one include (XInclude 1.0 §4.2.7
   defines the chain; it sets no limit). A backstop behind
   CHECK-INCLUSION-LOOP, which stops every loop XInclude 1.0 §4.2.7 names
   at its first repetition: this bounds what a policy that replaces the
   chain check lets through (CHECK-INCLUSION-DEPTH). It never bounds how
   many includes a document has: until internal record of 2026-11-26 it counted every
   expansion of a run, and so refused any document of more than 128
   xi:include elements (internal record of 2026-11-25 F4).")

(define-condition xinclude-error (error)
  ((message :initarg :message :reader xinclude-error-message))
  (:report (lambda (c s) (write-string (xinclude-error-message c) s))))

(define-condition xinclude-unresolved (xinclude-error)
  ((href :initarg :href :reader xinclude-unresolved-href)
   (xpointer :initarg :xpointer :reader xinclude-unresolved-xpointer)))

(define-condition xinclude-loop (xinclude-error)
  ((location :initarg :location :reader xinclude-loop-location)
   (pointer :initarg :pointer :reader xinclude-loop-pointer))
  (:documentation
   "XInclude 1.0 §4.2.7: an xi:include whose include location and xpointer
    were already processed in the inclusion chain — a FATAL error, never a
    resource error, so never a fallback. Until internal record of 2026-11-25 nothing named it:
    a loop ran to *INCLUDE-LOOP-LIMIT* and said only that the limit was
    exceeded."))

(defun xinclude-error (fmt &rest args)
  (error 'xinclude-error :message (apply #'format nil fmt args)))

;;; ── Resource errors, and the half of XInclude that recovers from them
;;;
;;; XInclude 1.0 §4.4 @fallback-behaviour ("Fallback Behavior", anchor `fallback`)
;;; distinguishes a *resource error* — the resource
;;; could not be fetched, could not be parsed, or the xpointer
;;; identified nothing — from a *fatal error*. Only the first kind is
;;; recoverable, and xi:fallback is how it recovers.

(deftype xinclude-resource-error ()
  "The condition types that are RESOURCE errors per XInclude 1.0 §4.4 @resource-error-types.

   Deliberately not `error'. What the narrow type protects is
   RESOLVE-HREF-RELATIVE-TO's and RETRIEVE-REMOTE's fatal XINCLUDE-ERRORs
   — an unsupported remote scheme, or an href-less include with no base
   URI. Those are implementation limits, not resource errors, and under
   `error' each would quietly render xi:fallback instead of saying that
   the engine cannot do HTTP. `unsupported remote href is fatal' in
   tools/xinclude-conformance.lisp is the case that holds this line. An
   inclusion loop (XINCLUDE-LOOP) and the inclusion chain's depth limit
   are fatal for the same reason, and PROCESS-INCLUDE checks both OUTSIDE the recovery
   handler besides."
  '(or file-error
       stream-error
       ;; A target that is not well-formed: the engine's own reader's
       ;; refusal (FXML:XML-PARSE-ERROR until internal record of 2026-11-25). Recoverable here
       ;; as it was before the reader changed — `malformed target falls
       ;; back', tools/xinclude-conformance.lisp.
       cl-xml-vocabularies/dom:scaffold-error
       xinclude-unresolved
       ;; An xpointer that identifies nothing. XPointer Framework §3.2
       ;; and XPointer Framework §3.3 make that an ERROR rather than an
       ;; empty result (the document is named twice on purpose: the
       ;; citation scanner looks back only 40 characters from a section
       ;; sign, so a second § on the next line would otherwise resolve
       ;; against THIS file's spec, which is XInclude), so
       ;; since 2026-08-30 RESOLVE-POINTER-STRING signals where it used
       ;; to return NIL. XInclude §4.4 @recoverable-so-fallback-fires makes it recoverable, so it
       ;; belongs here.
       ;;
       ;; XPOINTER-UNRESOLVED specifically, NOT XPOINTER-ERROR: its other
       ;; subtype is XPOINTER-SYNTAX-ERROR, and a malformed pointer is a
       ;; broken xi:include, not a resource that could not be fetched.
       ;; Rendering xi:fallback for it would report the author's typo as
       ;; a successfully degraded include.
       xpointer:xpointer-unresolved
       ;; The same line for TEXT (XInclude 1.1 fragid, 2026-10-01): a
       ;; fragment that identifies nothing or fails its integrity check is
       ;; a resource error; one that cannot be read is fatal
       ;; (TEXT-PART turns that into an XINCLUDE-ERROR).
       cl-xml-vocabularies/fn:text-fragment-unresolved))

;;; ── Reading the tree: the navigator, never a backend

(defun element-attribute (element local &optional (uri ""))
  "ELEMENT's attribute LOCAL in namespace URI as a string, or NIL when
   it is absent. Absent and empty are kept apart: @parse defaults only
   when it is absent."
  (let ((attribute (find-if (lambda (a)
                              (and (equal (dom:local-name a) local)
                                   (equal (or (dom:namespace-uri a) "") uri)))
                            (dom:attributes element))))
    (and attribute (dom:string-value attribute))))

(defun xi-element-p (node local)
  "Is NODE the XInclude namespace's element LOCAL?"
  (and (eq (dom:node-type node) :element)
       (equal (dom:namespace-uri node) +xinclude-namespace-uri+)
       (equal (dom:local-name node) local)))

(defun find-fallback-child (include-node)
  (find-if (lambda (n) (xi-element-p n "fallback"))
           (dom:child-nodes include-node)))

(defun node-prefix (node)
  "NODE's prefix, from its qualified name, or NIL."
  (let* ((qname (dom:qualified-name node))
         (colon (and (stringp qname) (position #\: qname))))
    (and colon (subseq qname 0 colon))))

(defun document-element (document)
  (find :element (dom:child-nodes document) :key #'dom:node-type))

(defun language-of (node)
  "NODE's language property, XInclude 1.0 §4.5.6: the xml:lang in effect
   on it (the engine's own reading, fn:lang's), xml:lang=\"\" giving no
   value, NIL for none."
  (let ((lang (cl-xml-vocabularies/fn::%effective-xml-lang node)))
    (and lang (plusp (length lang)) lang)))

(defun non-empty (string)
  "STRING, or NIL when it is NIL or empty: a document with no base URI
   answers either."
  (and string (plusp (length string)) string))

;;; ── The processor and the include it reads

(defclass xinclude-processor ()
  ((documents :initform (make-hash-table :test 'equal)
              :reader processor-documents
              :documentation "The acquired documents RETAIN-DOCUMENT keeps,
               by include location, for one processor's life.")
   (depth :initform 0 :accessor processor-depth
          :documentation "How many includes' content is being processed
          now: the inclusion chain's depth, CHECK-INCLUSION-DEPTH's.")
   (fixup-base :initarg :fixup-base :initform t :reader fixup-base-p
               :documentation "XInclude 1.0 §4.5: a processor `may, at user
               option, suppress xml:base and/or xml:lang fixup'.")
   (fixup-language :initarg :fixup-language :initform t
                   :reader fixup-language-p))
  (:documentation
   "An XInclude processor: the state of one run (what is retained, how deep
    the inclusion chain is) and the class every step's generic dispatches
    on. Its own methods ARE XInclude 1.0 (Second Edition) — the facade,
    RESOLVE, makes one and calls PROCESS-DOCUMENT. A policy that is not the
    specification's (resolve only some includes, retain nothing, resolve
    later) is a subclass with a method on the step it changes."))

(defclass include-request ()
  ((node :initarg :node :reader include-node)
   (href :initarg :href :reader include-href)
   (parse :initarg :parse :reader include-parse)
   (kind :initarg :kind :reader include-kind)
   (pointer :initarg :pointer :reader include-pointer)
   (encoding :initarg :encoding :reader include-encoding)
   (base :initarg :base :reader include-base)
   (chain :initarg :chain :reader include-chain)
   (content-base :initform nil :accessor include-content-base))
  (:documentation
   "One xi:include as READ-INCLUDE reads it: NODE, its href, parse (and
    KIND, :XML or :TEXT), the POINTER it applies, its encoding; BASE, the
    base its href resolves against; CHAIN, the (location . pointer) pairs
    already processed above it (XInclude 1.0 §4.2.7). CONTENT-BASE is the
    acquired document's base, set once it is acquired: the base its own
    includes resolve against."))

;;; ── Locating and reading an include

(defgeneric include-element-p (processor node)
  (:documentation
   "Is NODE an xi:include? XInclude 1.0 §3.1: the element `include' in the
    namespace http://www.w3.org/2001/XInclude.")
  (:method ((processor xinclude-processor) node)
    (xi-element-p node "include")))

(defun parse-kind (parse)
  "How PARSE says the resource is processed: :XML or :TEXT, or NIL for a
   value this processor does not handle. XInclude 1.1 §3.1: `xml' is
   application/xml and `text' is text/plain, and any other value is a
   media type — an XML one (application/xml, text/xml, *+xml) is processed
   as XML, a text/* one as text, which is what lets a media type choose
   how a fragid is read (FN:TEXT-FRAGMENT)."
  (let ((p (string-downcase (string-trim " " (subseq parse 0 (or (position #\; parse) (length parse)))))))
    (cond ((member p '("xml" "application/xml" "text/xml") :test #'string=) :xml)
          ((alexandria:ends-with-subseq "+xml" p) :xml)
          ((or (string= p "text") (alexandria:starts-with-subseq "text/" p)) :text))))

(defun choose-pointer (kind xpointer fragid)
  "The pointer an include applies, from its xpointer and fragid
   (XInclude 1.1 §3.1.1). For XML either is an XPointer, and when both are
   given and differ — a recoverable error — xpointer is used. For text,
   xpointer is a FATAL error, and fragid is the media type's fragment
   identifier (FN:TEXT-FRAGMENT)."
  (ecase kind
    (:xml (or xpointer fragid))
    (:text (when xpointer
             (xinclude-error "xi:include: xpointer with text processing is a fatal error (XInclude 1.1 §3.1.1); use fragid"))
           fragid)))

(defgeneric read-include (processor node base chain)
  (:documentation
   "NODE, an xi:include, as an INCLUDE-REQUEST: its attributes read (XInclude
    1.0 §3.1), BASE the base URI its href resolves against (XInclude 1.0
    §4.1), CHAIN the inclusion chain above it. A parse value this processor
    cannot process, and an xpointer with text processing, are FATAL here,
    before anything is fetched.")
  (:method ((processor xinclude-processor) node base chain)
    (let* ((parse (or (element-attribute node "parse") "xml"))
           (kind (or (parse-kind parse)
                     (xinclude-error "xi:include parse=~s is not processed here: xml, text, or an XML or text media type (XInclude 1.1 §3.1)" parse))))
      (make-instance 'include-request
                     :node node :base base :chain chain
                     :href (element-attribute node "href")
                     :parse parse :kind kind
                     ;; XInclude 1.1 §3.1.1: xpointer, fragid, or both
                     :pointer (choose-pointer kind (element-attribute node "xpointer")
                                              (element-attribute node "fragid"))
                     :encoding (element-attribute node "encoding")))))

(defgeneric include-wanted-p (processor include)
  (:documentation
   "Is INCLUDE resolved now? WHEN to resolve, as a policy: XInclude 1.0
    resolves every include, so the specification's processor answers T; a
    policy answering NIL leaves the xi:include in the result as it is,
    xi:fallback and all, for something later to resolve.")
  (:method ((processor xinclude-processor) include)
    (declare (ignore include))
    t))

(defun resolve-href-relative-to (href base-pathname)
  "Resolve HREF (a relative or absolute URI string) against
   BASE-PATHNAME (the containing document's source path).
   Returns a pathname.

   A file: href, or a network-path reference (//host/p, which keeps its
   authority when resolved), whose authority names another host is
   refused, fatally like an unsupported remote scheme
   (FN::LOCAL-FILE-URI-P); until then file://host/p read the local /p and
   //host/p the local /host/p. On Windows a network path is refused
   wherever it comes from (FN::NETWORK-PATH-ADMITTED-P)."
  (when (and href
             (or (alexandria:starts-with-subseq "file:" href)
                 (cl-xml-vocabularies/fn::network-path-reference-p href))
             (not (cl-xml-vocabularies/fn::local-file-uri-p href)))
    (xinclude-error "xi:include of a file on another host is not read: ~A" href))
  (let ((path (%resolve-href-relative-to href base-pathname)))
    (unless (cl-xml-vocabularies/fn::network-path-admitted-p path)
      (xinclude-error "xi:include of a network path is not read: ~A" path))
    path))

;;; ── The include location

(defun %resolve-href-relative-to (href base-pathname)
  "RESOLVE-HREF-RELATIVE-TO's reading of HREF (a relative or absolute URI
   string) against BASE-PATHNAME (the containing document's source path),
   once the authority rule has admitted it. Returns a pathname."
  (cond
    ((null href)
     (or base-pathname
         (xinclude-error "xi:include without href requires a base URI")))
    ;; a file: href by internal record of 2026-12-16's rule's inverse (FN::PARSE-FILE-URI): the
    ;; authority off, escapes decoded, and on Windows file:///C:/… the drive
    ;; path C:/… — until internal record of 2026-12-17 (subseq href 5), ///C:/… on Windows and an
    ;; undecoded %20 everywhere (measured on Windows: internal record of 2026-12-15's xi:include cell)
    ((alexandria:starts-with-subseq "file:" href)
     (cl-xml-vocabularies/fn::parse-file-uri href))
    ((or (alexandria:starts-with-subseq "http:" href)
         (alexandria:starts-with-subseq "https:" href))
     (xinclude-error "remote xi:include not yet supported: ~A" href))
    ((and (plusp (length href)) (char= (char href 0) #\/))
     ;; absolute path
     (parse-namestring href))
    (t
     ;; relative path — merge against base
     (let ((base-dir (and base-pathname
                          (make-pathname :defaults base-pathname
                                         :name nil :type nil))))
       (merge-pathnames href (or base-dir (host:default-directory)))))))

(defun remote-href-p (href)
  "Is HREF retrieved through a URI-scheme handler rather than read as a
   file? http: and https: (a handler may or may not be installed — RETRIEVE-
   REMOTE says which), and any other scheme but file: that has a handler or
   a mirror entry: rev: (tools/rev-uri.lisp), the archive-part schemes.
   Until 2026-10-01 only http/https, so `rev:…' was merged as a relative
   file path and failed as a missing file. A scheme is two or more
   characters before the colon, so a drive letter is not one."
  (let ((colon (and href (position #\: href))))
    (and colon (> colon 1)
         (alpha-char-p (char href 0))
         (every (lambda (c) (or (alphanumericp c) (member c '(#\+ #\- #\.)))) (subseq href 0 colon))
         (let ((scheme (string-downcase (subseq href 0 colon))))
           (and (string/= scheme "file")
                (or (member scheme '("http" "https") :test #'string=)
                    (cl-xml-vocabularies/fn:find-uri-scheme-handler scheme)
                    (cl-xml-vocabularies/fn::uri-override href))
                t)))))

(defun location-key (path)
  "PATH as the absolute namestring the inclusion chain and the retained
   documents are keyed by."
  (namestring (merge-pathnames path)))

(defun include-location (include)
  "INCLUDE's include location, XInclude 1.0 §4.1: its href itself when a
   URI-scheme handler retrieves it (REMOTE-HREF-P), else the file it names
   resolved against the include's base, as an absolute namestring."
  (let ((href (include-href include)))
    (if (remote-href-p href)
        href
        (location-key (resolve-href-relative-to href (include-base include))))))

(defgeneric check-inclusion-loop (processor include)
  (:documentation
   "XInclude 1.0 §4.2.7: `it is a fatal error to process another xi:include
    element with an include location and xpointer attribute value that have
    already been processed in the inclusion chain' — XINCLUDE-LOOP. Only
    parse=\"xml\" is chained: text inclusion of the including document is
    legal. Returns the (location . pointer) pair INCLUDE adds to the chain
    its content is processed under, or NIL for text.")
  (:method ((processor xinclude-processor) include)
    (when (eq (include-kind include) :xml)
      (let ((key (cons (include-location include) (include-pointer include))))
        (when (member key (include-chain include) :test #'equal)
          (error 'xinclude-loop
                 :location (car key) :pointer (cdr key)
                 :message (format nil "xi:include loop: ~A~@[ with xpointer ~S~] is already being included (XInclude 1.0 §4.2.7)"
                                  (car key) (cdr key))))
        key))))

(defun check-inclusion-depth (processor include)
  "Is INCLUDE within *INCLUDE-LOOP-LIMIT* of the document? Its depth is
   one more than PROCESSOR-DEPTH, the includes whose content is in process
   around it; past the limit, a FATAL XINCLUDE-ERROR — an implementation
   limit, never a resource error, and never XINCLUDE-LOOP, which only
   CHECK-INCLUSION-LOOP names (XInclude 1.0 §4.2.7). The depth is the
   processor's own count, not the length of INCLUDE-CHAIN, so it bounds a
   policy whose chain check adds no link. How many includes a document has
   is never counted."
  (when (>= (processor-depth processor) *include-loop-limit*)
    (xinclude-error "xi:include ~A: the inclusion chain is deeper than *include-loop-limit* (~D)"
                    (include-href include) *include-loop-limit*)))

;;; ── Acquiring the resource

(defgeneric retain-document (processor location loader)
  (:documentation
   "The document acquired from LOCATION, read by LOADER (a function of no
    arguments) when it is not already retained. WHAT is retained, as a
    policy: the specification's processor keeps each document for its own
    life, so repeated includes of one location share one parse — and each
    is still COPIED into the result, so they share no node. A policy that
    must bound memory retains less, or evicts.")
  (:method ((processor xinclude-processor) location loader)
    (let ((documents (processor-documents processor)))
      (or (gethash location documents)
          (setf (gethash location documents) (funcall loader))))))

(defun missing-resource (include)
  (error 'xinclude-unresolved
         :href (include-href include) :xpointer (include-pointer include)
         :message (format nil "xi:include: ~A does not exist" (include-location include))))

(defun retrieve-remote (href)
  "The RESOURCE a remote HREF retrieves, through the SHARED resolver
   fn: uses (CL-XML-VOCABULARIES/FN:RETRIEVE-RESOURCE, 2026-09-27): a
   mirror entry in *URI-RESOURCE-OVERRIDES*, or the handler registered
   for the scheme (cl-xml-vocabularies/http's, when installed).

   Two failures, kept apart on purpose. NOTHING able to retrieve the
   scheme at all — no mirror entry, no handler — is the engine's limit,
   not the resource's, and stays a FATAL XINCLUDE-ERROR: xi:fallback
   must not report a missing capability as a gracefully degraded include
   (`unsupported remote href is fatal', tools/xinclude-conformance.lisp).
   A retriever that exists and FAILS — the server unreachable, a 404 — is
   a resource error, XINCLUDE-UNRESOLVED, so xi:fallback runs, as
   XInclude 1.0 §4.4 @recoverable-so-fallback-fires says it should."
  (let ((scheme (subseq href 0 (position #\: href))))
    (unless (or (cl-xml-vocabularies/fn::uri-override href)
                (cl-xml-vocabularies/fn:find-uri-scheme-handler scheme))
      (xinclude-error "remote xi:include not yet supported: ~A (no handler is registered for ~A:, and no mirror maps it)"
                      href scheme))
    (let ((r (handler-case (cl-xml-vocabularies/fn:retrieve-resource href)
               (error (c)
                 (error 'xinclude-unresolved
                        :message (format nil "xi:include: ~A could not be retrieved: ~A" href c)
                        :href href :xpointer nil)))))
      (or r (error 'xinclude-unresolved
                   :message (format nil "xi:include: ~A could not be retrieved" href)
                   :href href :xpointer nil)))))

(defun acquire-remote (processor include)
  "ACQUIRE for a remote href (RETRIEVE-REMOTE): text decoded by the shared
   decoder under the transport's charset and the include's encoding
   attribute; XML read by the engine's reader from the retrieved octets,
   its base URI the href."
  (let ((href (include-href include)))
    (ecase (include-kind include)
      (:text
       (let ((r (retrieve-remote href)))
         (cl-xml-vocabularies/fn:unparsed-text-decode
          (cl-xml-vocabularies/fn:resource-octets r) href (include-encoding include)
          :charset (cl-xml-vocabularies/fn:resource-charset r)
          :media-type (cl-xml-vocabularies/fn:resource-media-type r))))
      (:xml
       (retain-document processor href
                        (lambda ()
                          (let ((document (dom:parse-xml
                                           (cl-xml-vocabularies/fn:resource-octets
                                            (retrieve-remote href)))))
                            (setf (dom:base-uri document) href)
                            document)))))))

(defun acquire-local (processor include)
  "ACQUIRE for a file: a resource that does not exist is a RESOURCE error
   (XInclude 1.0 §4.2, XInclude 1.0 §4.3: `the resource doesn't exist'),
   asked before anything reads it — the text path's reader turned a
   missing file into a fatal err:FOUT1170 until internal record of 2026-11-25. Text through
   the decoder fn:unparsed-text uses (XInclude 1.0 §4.3's encoding
   attribute; F&O 3.1 §14.6.1's inference when absent); XML through the
   engine's scaffold reader, the document carrying its base URI."
  (let ((path (resolve-href-relative-to (include-href include) (include-base include))))
    (unless (probe-file path)
      (missing-resource include))
    (ecase (include-kind include)
      (:text
       (cl-xml-vocabularies/fn:unparsed-text-decode
        (cl-xml-vocabularies/fn::read-file-octets path) path (include-encoding include)))
      (:xml
       (retain-document processor (location-key path)
                        (lambda () (dom:parse-file-with-base-uri path)))))))

(defgeneric acquire (processor include)
  (:documentation
   "INCLUDE's resource: for parse=\"xml\" an engine document (XInclude 1.0
    §4.2, the acquired infoset), for text its characters as a string
    (XInclude 1.0 §4.3). A file through the engine's own reader, any other
    scheme through fn:'s shared resolver. A resource that cannot be had is
    an XINCLUDE-RESOURCE-ERROR.")
  (:method ((processor xinclude-processor) include)
    (if (remote-href-p (include-href include))
        (acquire-remote processor include)
        (acquire-local processor include))))

;;; ── Selecting the top-level included items

(defun text-part (text parse fragid)
  "TEXT, or the part of it FRAGID identifies under the media type PARSE
   names. A fragment that cannot be read is FATAL — the author's error, as
   a malformed XPointer is; one that identifies nothing or fails its
   integrity check is a resource error (XINCLUDE-RESOURCE-ERROR), so
   xi:fallback runs."
  (if fragid
      (handler-case (cl-xml-vocabularies/fn:text-fragment text fragid parse)
        (cl-xml-vocabularies/fn:text-fragment-syntax-error (c)
          (xinclude-error "xi:include fragid: ~a" c)))
      text))

(defun resolved-to-nodes (resolved)
  "Coerce an xpointer resolution result into a list of nodes."
  (cond
    ((null resolved) nil)
    ((listp resolved) resolved)
    (t (list resolved))))

(defgeneric select-included (processor include acquired)
  (:documentation
   "The top-level included items of INCLUDE from ACQUIRED, ACQUIRE's
    answer, as a list: for text one string, its fragment when the include
    has a fragid; for XML the nodes its XPointer identifies (XInclude 1.0
    §4.2.2, in document order), else the document element. Nothing
    identified is a resource error.")
  (:method ((processor xinclude-processor) include acquired)
    (let ((pointer (include-pointer include)))
      (ecase (include-kind include)
        (:text (list (text-part acquired (include-parse include) pointer)))
        (:xml
         (or (resolved-to-nodes
              (if pointer
                  (xpointer:resolve-pointer-string pointer acquired)
                  (document-element acquired)))
             (error 'xinclude-unresolved
                    :href (include-href include) :xpointer pointer
                    :message (format nil "xi:include xpointer ~S returned empty against href=~A"
                                     pointer (include-href include)))))))))

;;; ── Fixing up, copying, splicing

(defun base-fixup (include node)
  "XInclude 1.0 §4.5.5, Base URI Fixup: `Each element information item in
   the top-level included items which has a different base URI than its
   include parent has an attribute information item added to its
   attributes property' — xml:base, `equal to either the base URI of the
   element, or an equivalent URI reference relative to the base URI of
   the include parent'. The include's href is that relative reference: it
   was resolved against the include parent's base to fetch the resource.

   One deviation, and it is the catalog's: the section ends `If an
   xml:base attribute information item is already present, it is
   replaced by the new attribute', where Xerces — and XSLT30TS
   base-uri-052, which asserts Xerces' answer and says so — leave an
   element's own xml:base in place. This does the same. Answers the
   attribute as FIXUP-ATTRIBUTES does, or NIL."
  (let ((href (include-href include)))
    (when (and href (plusp (length href))
               (null (element-attribute node "base" +xml-namespace-uri+)))
      (list (cons (list "xml" "base" +xml-namespace-uri+) href)))))

(defun language-fixup (include node)
  "XInclude 1.0 §4.5.6, Language Fixup: a top-level included element whose
   language property differs from its include parent's (case-insensitively,
   RFC 3066), or that has one when its include parent is the document,
   takes an xml:lang `equal to the language property of the element. If
   the language property has no value, the normalized value is the empty
   string.' Not done before internal record of 2026-11-25. Answers the attribute as
   FIXUP-ATTRIBUTES does, or NIL."
  (let ((own (language-of node))
        (parent (dom:parent-node (include-node include))))
    (when (if (and parent (eq (dom:node-type parent) :element))
              (not (equalp own (language-of parent)))
              own)
      (list (cons (list "xml" "lang" +xml-namespace-uri+) (or own ""))))))

(defgeneric fixup-attributes (processor include node)
  (:documentation
   "The attributes a top-level included element NODE takes from INCLUDE:
    a list of ((prefix local uri) . value), xml:base (XInclude 1.0 §4.5.5)
    then xml:lang (XInclude 1.0 §4.5.6), each unless the processor
    suppresses it (FIXUP-BASE-P, FIXUP-LANGUAGE-P). They are added first
    and replace an attribute of the same name.")
  (:method ((processor xinclude-processor) include node)
    (append (and (fixup-base-p processor) (base-fixup include node))
            (and (fixup-language-p processor) (language-fixup include node)))))

(defun holds-include-p (processor node)
  "Does NODE's subtree hold an element INCLUDE-ELEMENT-P names, outside
   any xi:fallback? One that does not is copied whole, by the blit. An
   xi:fallback met outside an xi:include is copied as it stands, as it
   was before internal record of 2026-11-25."
  (some (lambda (child)
          (and (eq (dom:node-type child) :element)
               (not (xi-element-p child "fallback"))
               (or (include-element-p processor child)
                   (holds-include-p processor child))))
        (dom:child-nodes node)))

(defun inherited-bindings (node top)
  "The namespace bindings the copy of NODE inherits from its copied parent:
   its source parent's in-scope bindings, unless NODE is TOP — a
   top-level included item, or the document element — whose copy declares
   all of its own."
  (let ((parent (and (not top) (dom:parent-node node))))
    (and parent (eq (dom:node-type parent) :element)
         (dom:in-scope-namespace-bindings parent))))

(defun added-attribute-p (attribute added)
  "Does ADDED, FIXUP-ATTRIBUTES' answer, name ATTRIBUTE — so the fixup
   replaces it?"
  (find-if (lambda (entry)
             (and (equal (second (car entry)) (dom:local-name attribute))
                  (equal (third (car entry)) (or (dom:namespace-uri attribute) ""))))
           added))

(defun copy-element (processor builder node base chain &key top added)
  "Copy the element NODE into BUILDER. Whole, by the blit, when it holds
   no include and takes no ADDED attribute; else rebuilt: its name, the
   namespace bindings its copied parent does not already give it, ADDED
   (FIXUP-ATTRIBUTES' answer) first, its own attributes but those ADDED
   replaces, then its children through COPY-INTO under BASE and CHAIN."
  (if (and (null added) (not (holds-include-p processor node)))
      (dom:pb-append-copy builder node)
      (let ((inherited (inherited-bindings node top)))
        (dom:pb-start-element builder (node-prefix node) (dom:local-name node)
                              (dom:namespace-uri node))
        (dolist (binding (dom:in-scope-namespace-bindings node))
          (unless (or (equal (car binding) "xml")
                      (equal (cdr (assoc (car binding) inherited :test #'string=))
                             (cdr binding)))
            (dom:pb-declare-namespace builder (car binding) (cdr binding) :errorp nil)))
        (loop for ((prefix local uri) . value) in added
              do (dom:pb-add-attribute builder prefix local uri value))
        (dolist (attribute (dom:attributes node))
          (unless (added-attribute-p attribute added)
            (dom:pb-add-attribute builder (node-prefix attribute) (dom:local-name attribute)
                                  (dom:namespace-uri attribute) (dom:string-value attribute))))
        (dolist (child (dom:child-nodes node))
          (copy-into processor builder child base chain))
        (dom:pb-end-element builder))))

(defgeneric copy-into (processor builder node base chain)
  (:documentation
   "Copy NODE into BUILDER, processing the includes in it: an include
    through PROCESS-INCLUDE, an element through COPY-ELEMENT, a document
    child by child, anything else as it is. BASE is the base URI NODE's
    includes resolve against, CHAIN the inclusion chain above them.")
  (:method ((processor xinclude-processor) builder node base chain)
    (case (dom:node-type node)
      (:document
       (dolist (child (dom:child-nodes node))
         (copy-into processor builder child base chain)))
      (:element
       (if (include-element-p processor node)
           (process-include processor builder node base chain)
           (copy-element processor builder node base chain)))
      (t (dom:pb-append-copy builder node)))))

(defun copy-included (processor builder include item chain)
  "One top-level included ITEM into BUILDER: a string as a text node; an
   element with its FIXUP-ATTRIBUTES; anything else through COPY-INTO. Its
   own includes resolve against the acquired document's base, under CHAIN."
  (let ((base (include-content-base include)))
    (cond
      ((stringp item) (dom:pb-append-text builder item))
      ((and (eq (dom:node-type item) :element)
            (not (include-element-p processor item)))
       (copy-element processor builder item base chain
                     :top t :added (fixup-attributes processor include item)))
      (t (copy-into processor builder item base chain)))))

(defgeneric emit-included (processor builder include items chain)
  (:documentation
   "The splice, XInclude 1.0 §4.5: ITEMS, SELECT-INCLUDED's answer, copied
    into BUILDER where INCLUDE stood, each with its fixups, the includes
    inside them processed under CHAIN (INCLUDE's own chain with INCLUDE
    added) — OUTSIDE PROCESS-INCLUDE's recovery handler, so a nested
    include's failure can never trigger this include's fallback.")
  (:method ((processor xinclude-processor) builder include items chain)
    (dolist (item items)
      (copy-included processor builder include item chain))))

(defgeneric fall-back (processor builder include condition)
  (:documentation
   "XInclude 1.0 §4.4: on a resource error (CONDITION), INCLUDE is replaced
    by the result of processing its xi:fallback's CHILDREN as the include
    parent's content — an empty xi:fallback removes it. With no
    xi:fallback the resource error is fatal: XINCLUDE-UNRESOLVED.")
  (:method ((processor xinclude-processor) builder include condition)
    (declare (ignore condition))
    (let ((fallback (find-fallback-child (include-node include))))
      (if fallback
          (dolist (child (dom:child-nodes fallback))
            (copy-into processor builder child (include-base include) (include-chain include)))
          (error 'xinclude-unresolved
                 :href (include-href include) :xpointer (include-pointer include)
                 :message (format nil "xi:include unresolved: href=~A xpointer=~A"
                                  (include-href include) (include-pointer include)))))))

(defgeneric process-include (processor builder node base chain)
  (:documentation
   "The xi:include NODE into BUILDER: READ-INCLUDE; unless INCLUDE-WANTED-P,
    NODE copied as it stands; else CHECK-INCLUSION-LOOP and
    CHECK-INCLUSION-DEPTH, then ACQUIRE and SELECT-INCLUDED under the
    recovery handler — a resource error goes to FALL-BACK — and
    EMIT-INCLUDED outside it, one deeper in the inclusion chain. An
    xi:fallback's content is the include parent's, so FALL-BACK runs at
    the include's own depth.")
  (:method ((processor xinclude-processor) builder node base chain)
    (let ((include (read-include processor node base chain)))
      (if (not (include-wanted-p processor include))
          (dom:pb-append-copy builder node)
          (let ((link (check-inclusion-loop processor include)))
            (check-inclusion-depth processor include)
            (multiple-value-bind (items failure)
                (handler-case
                    (let ((acquired (acquire processor include)))
                      (unless (stringp acquired)
                        (setf (include-content-base include)
                              (non-empty (dom:base-uri acquired))))
                      (select-included processor include acquired))
                  (xinclude-resource-error (c) (values nil c)))
              (if failure
                  (fall-back processor builder include failure)
                  (progn
                    (incf (processor-depth processor))
                    (unwind-protect
                         (emit-included processor builder include items
                                        (if link (cons link chain) chain))
                      (decf (processor-depth processor)))))))))))

(defgeneric process-document (processor document &key base-uri)
  (:documentation
   "DOCUMENT (an engine document or element) with its includes processed,
    as a NEW piece document — the result infoset, XInclude 1.0 §4.5, `a
    copy of the source infoset'; DOCUMENT is untouched. BASE-URI (default:
    DOCUMENT's own) is the base its includes resolve against, the result's
    base URI, and the first link of the inclusion chain.")
  (:method ((processor xinclude-processor) document &key base-uri)
    (let* ((base (let ((b (or base-uri (non-empty (dom:base-uri document)))))
                   (and b (namestring b))))
           (chain (and base (list (cons (location-key base) nil))))
           (builder (dom:make-piece-builder)))
      (copy-into processor builder document base chain)
      (let ((result (dom:piece-builder-root builder)))
        (when base
          (setf (dom:base-uri result) base))
        result))))
