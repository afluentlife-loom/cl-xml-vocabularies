;;;; result-delivery.lisp — delivering secondary results to a URI
;;;;
;;;; XSLT 3.0 §25.1 on a secondary result: "The raw result may be
;;;; serialized to a sequence of octets (which may then, optionally, be
;;;; saved to a persistent storage location). The decision whether or
;;;; not to serialize the raw result depends on the processor and on
;;;; the way it is invoked. This is implementation-defined, and it is
;;;; not controlled by anything in the stylesheet." And on href: "If
;;;; it is relative, then it is resolved against the base output URI.
;;;; … If the implementation provides an API to access secondary
;;;; results, then it must allow a secondary result to be identified
;;;; by means of the absolutized value of the href attribute."
;;;;
;;;; Until 2026-09-16 a transform DELIVERED nothing: the registry (href
;;;; as written → finished tree, or raw text) came back to the caller
;;;; and stopped there. This file is the OUTBOUND mirror of the inbound
;;;; URI scheme registry (src/fn/uri-schemes.lisp, fn:doc's door): one
;;;; scheme → one handler class, and a delivery has two moments —
;;;; DELIVER-RESULT-DOCUMENT per result while every result is still in
;;;; memory, COMMIT-DELIVERY once per handler at the end — so a failure
;;;; anywhere before the commits leaves no target half-written, and a
;;;; zip archive that receives several parts is rewritten ONCE.
;;;;
;;;; Two backends here: `file' (an href resolved against the base
;;;; output URI, written with its directories created), and the zip
;;;; archive PART — `zip:file:/path/archive.zip!/word/document.xml',
;;;; oXygen's URL form (`jar:' is its alias), and Saxon's
;;;; `archive:///path/archive.zip!word/document.xml', which the inbound
;;;; side (cl-archive-xpath) already reads. Parts the transform did not
;;;; write pass through byte for byte; the archive is created when it
;;;; does not exist. Credentialled targets (WebDAV, git, ftp) are the
;;;; same protocol with a handler the HOST constructs — the stylesheet
;;;; never sees a credential, and the allow-list of writable targets
;;;; lives in the handler, not in the engine.

(in-package #:cl-xml-vocabularies/xslt)

;;; ------------------------------------------------------------------
;;; The protocol
;;; ------------------------------------------------------------------

(defclass result-delivery-handler ()
  ()
  (:documentation
   "One delivery of secondary results to one URI scheme: made fresh by
    DELIVER-RESULT-DOCUMENTS for each transform that delivers, given
    each result through DELIVER-RESULT-DOCUMENT (buffer it), and told
    once through COMMIT-DELIVERY (write it all) — the two moments that
    keep a failed transform from leaving a half-written target."))

(defgeneric open-delivery (handler)
  (:documentation "Prepare HANDLER for a delivery; returns HANDLER.")
  (:method ((handler result-delivery-handler)) handler))

(defgeneric deliver-result-document (handler uri octets spec)
  (:documentation
   "Take one secondary result: URI is the ABSOLUTIZED href (XSLT 3.0
    §25.1), OCTETS the result serialized under SPEC (its effective
    output definition, or NIL for the xml defaults). A handler buffers
    here and writes in COMMIT-DELIVERY."))

(defgeneric commit-delivery (handler)
  (:documentation "Write everything HANDLER buffered. Called once, last.")
  (:method ((handler result-delivery-handler)) nil))

(defvar *result-delivery-schemes* (make-hash-table :test 'equal)
  "URI scheme (lowercase string) → the RESULT-DELIVERY-HANDLER class
   that delivers to it. An href with no scheme is `file'.")

(defun register-result-delivery-scheme (scheme class-name)
  "Route secondary results whose absolutized href has SCHEME to a fresh
   instance of CLASS-NAME per delivery."
  (setf (gethash (string-downcase scheme) *result-delivery-schemes*) class-name))

;;; ------------------------------------------------------------------
;;; URIs: archive parts, and absolutizing an href
;;; ------------------------------------------------------------------

(defun parse-archive-part-uri (uri)
  "The public door of CL-XML-VOCABULARIES/FN::PARSE-ARCHIVE-PART-URI —
   the one parser both directions share since the inbound zip: handler
   (2026-09-16): (values ARCHIVE-PATHNAME PART-NAME SCHEME), or NIL."
  (cl-xml-vocabularies/fn::parse-archive-part-uri uri))

(defun absolutize-result-uri (href base-output-uri)
  "The absolutized href of a secondary result (XSLT 3.0 §25.1): HREF
   itself when it carries a scheme; otherwise HREF resolved against
   BASE-OUTPUT-URI — inside the archive when the base names an archive
   part or an archive (`zip:file:/a.zip!/w/' + `d.xml' is the part
   `w/d.xml'), by fn:resolve-uri for any other base; and HREF as it is
   when there is no base (a relative path, for the file handler)."
  (cond
    ((cl-xml-vocabularies/fn::parse-uri-scheme href) href)
    ((null base-output-uri) href)
    (t (or (cl-xml-vocabularies/fn::resolve-against-archive-part href base-output-uri)
           (cl-xml-vocabularies/fn::to-xpath-string
            (fn-ns:|resolve-uri| href (cl-xml-vocabularies/fn:xdm-uri base-output-uri)))))))

;;; ------------------------------------------------------------------
;;; Octets: the result serialized under its own definition
;;; ------------------------------------------------------------------

(defun output-encoding-keyword (spec)
  "SPEC's encoding as the keyword the encoder takes; :UTF-8 with no
   spec. Serialization 3.1 §3: `[ERR SESU0007] It is an error if the
   serializer does not support the encoding'."
  (let* ((name (if spec (xslt-output-spec-encoding spec) "UTF-8"))
         (key (intern (string-upcase name) :keyword)))
    (if (member key (babel:list-character-encodings))
        key
        (xslt-error "SESU0007 — xsl:result-document: the ~S encoding is not supported" name))))

(defun result-document-octets (result spec compiled)
  "RESULT serialized under SPEC (SERIALIZE-RESULT) as octets in SPEC's
   encoding."
  (babel:string-to-octets (serialize-result result spec compiled)
                          :encoding (output-encoding-keyword spec)))

;;; ------------------------------------------------------------------
;;; The driver
;;; ------------------------------------------------------------------

(defun deliver-result-documents (registry compiled &key base-output-uri)
  "Deliver every secondary result in REGISTRY (href as written → tree
   or raw text, as TRANSFORM returns it) to its absolutized href: one
   handler per scheme used, each result serialized under its own
   effective output definition (EFFECTIVE-OUTPUT-SPEC), every handler
   committed after every result has been delivered. The principal
   result — the registry's \"\" entry when an href-less
   xsl:result-document produced it raw — is the caller's, never
   delivered. Returns the absolutized URIs delivered, in href order."
  (let ((handlers (make-hash-table :test 'equal))
        (entries nil))
    (maphash (lambda (href result)
               (when (plusp (length href)) (push (cons href result) entries)))
             registry)
    (setf entries (sort entries #'string< :key #'car))
    (loop for (href . result) in entries
          for uri = (absolutize-result-uri href base-output-uri)
          for scheme = (or (cl-xml-vocabularies/fn::parse-uri-scheme uri) "file")
          for handler = (or (gethash scheme handlers)
                            (let ((class (gethash scheme *result-delivery-schemes*)))
                              (unless class
                                (xslt-error "xsl:result-document: no delivery handler for the ~S scheme (~A)"
                                            scheme uri))
                              (setf (gethash scheme handlers)
                                    (open-delivery (make-instance class)))))
          for spec = (effective-output-spec result compiled)
          do (deliver-result-document handler uri (result-document-octets result spec compiled) spec)
          collect uri)
    ;; Every result serialized and buffered: now, and only now, write.
    (maphash (lambda (scheme handler)
               (declare (ignore scheme))
               (commit-delivery handler))
             handlers)
    (mapcar (lambda (e) (absolutize-result-uri (car e) base-output-uri)) entries)))

;;; ------------------------------------------------------------------
;;; The file backend
;;; ------------------------------------------------------------------

(defclass file-result-delivery (result-delivery-handler)
  ((pending :initform nil :accessor file-delivery-pending))
  (:documentation "Secondary results as files: `file:' URIs and bare
   paths, written at commit with their directories created."))

(defun result-uri-pathname (uri)
  "The pathname a `file:' URI or a bare path names."
  (if (cl-xml-vocabularies/fn::parse-uri-scheme uri)
      (cl-xml-vocabularies/fn::parse-file-uri uri)
      (pathname uri)))

(defmethod deliver-result-document ((h file-result-delivery) uri octets spec)
  "Buffer one result for its file — once DOM:*TRUST-LOCAL-FILES* admits the
   path (FN::REFUSE-UNTRUSTED-FILE: FODC0016 otherwise). Refused HERE, while
   every result is still in memory, so a refused delivery writes nothing at
   all (internal record plan-0147, review decision 35)."
  (declare (ignore spec))
  (push (cons (cl-xml-vocabularies/fn::refuse-untrusted-file (result-uri-pathname uri) "xsl:result-document delivery")
              octets)
        (file-delivery-pending h)))

(defmethod commit-delivery ((h file-result-delivery))
  (loop for (path . octets) in (reverse (file-delivery-pending h))
        do (ensure-directories-exist path)
           (with-open-file (out path :direction :output
                                     :element-type '(unsigned-byte 8)
                                     :if-exists :supersede
                                     :if-does-not-exist :create)
             (write-sequence octets out)))
  (setf (file-delivery-pending h) nil))

;;; ------------------------------------------------------------------
;;; The zip archive part backend
;;; ------------------------------------------------------------------

(defclass zip-result-delivery (result-delivery-handler)
  ((archives :initform (make-hash-table :test 'equal)
             :accessor zip-delivery-archives
             :documentation "archive namestring → alist (part . octets), newest first"))
  (:documentation "Secondary results as PARTS of zip archives: each
   archive rewritten once at commit — its other entries passing through
   byte for byte, the delivered parts replaced or added — to a
   temporary file beside it, then renamed over it; an absent archive is
   created. This is the same pass-through rule ARCHIVE:SAVE-PACKAGE
   applies to an OPC package, for any zip at all."))

(defmethod deliver-result-document ((h zip-result-delivery) uri octets spec)
  (declare (ignore spec))
  (multiple-value-bind (archive part) (parse-archive-part-uri uri)
    (unless part
      (xslt-error "xsl:result-document: ~A names no part inside the archive" uri))
    ;; the archive, once the read cell admits it — before anything is
    ;; buffered, so a refused delivery writes nothing (internal record plan-0147)
    (cl-xml-vocabularies/fn::refuse-untrusted-file archive "xsl:result-document delivery")
    (let ((key (namestring archive)))
      (setf (gethash key (zip-delivery-archives h))
            (cons (cons part octets)
                  (remove part (gethash key (zip-delivery-archives h))
                          :key #'car :test #'equal))))))

(defun %write-zip-entry (writer name octets)
  "One entry into WRITER — the explicit write date is the workaround
   ARCHIVE::%WRITE-PART records: the library's default computes
   FILE-WRITE-DATE of the data, an error for a stream."
  (flexi-streams:with-input-from-sequence (in octets)
    (zip:write-zipentry writer name in :deflate t :file-write-date (get-universal-time))))

(defun rewrite-zip-archive (archive-pathname parts)
  "ARCHIVE-PATHNAME rewritten with PARTS (alist part-name → octets)
   replaced or added and every other entry passed through unchanged;
   created when absent. Written to a temporary file beside the archive
   and renamed over it, so a reader never sees a partial archive."
  (let ((tmp (make-pathname :type (format nil "~a.tmp~d" (or (pathname-type archive-pathname) "zip")
                                          (random 1000000))
                            :defaults archive-pathname)))
    (ensure-directories-exist archive-pathname)
    (zip:with-output-to-zipfile (out tmp :if-exists :supersede)
      (when (probe-file archive-pathname)
        (zip:with-zipfile (zf archive-pathname)
          (zip:do-zipfile-entries (name entry zf)
            (unless (assoc name parts :test #'equal)
              (%write-zip-entry out name (zip:zipfile-entry-contents entry))))))
      (loop for (name . octets) in (reverse parts)
            do (%write-zip-entry out name octets)))
    (rename-file tmp archive-pathname)
    archive-pathname))

(defmethod commit-delivery ((h zip-result-delivery))
  (maphash (lambda (archive parts)
             (rewrite-zip-archive (pathname archive) parts))
           (zip-delivery-archives h))
  (clrhash (zip-delivery-archives h)))

(register-result-delivery-scheme "file" 'file-result-delivery)
(dolist (scheme cl-xml-vocabularies/fn::+archive-part-schemes+)
  (register-result-delivery-scheme scheme 'zip-result-delivery))
