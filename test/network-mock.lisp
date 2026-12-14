;;;; test/network-mock.lisp — the corpus drivers' network: a deterministic
;;;; response table, per case, and a refusal by name for every other http(s)
;;;; URI (internal record of 2026-11-27, decision of 2026-11-27; designed and prototyped in internal record of 2026-11-27 (d),
;;;; internal record of 2026-11-27 part 3).
;;;;
;;;; Nothing here fetches anything. The table, test/network-mock.sexp, holds
;;;; the only bodies the mock answers: files the corpora ship. A URI no entry
;;;; answers for the running case is REFUSED BY NAME — logged with the case
;;;; (*NETWORK-MOCK-REFUSALS*) and answered as an absent transport answers:
;;;; NIL for a document, resource or text, so the engine raises its own
;;;; FODC0002 or FOUT1170, and false from an -available function — except a
;;;; collection, whose refusal SIGNALS FODC0002 (internal record of 2026-11-27 F5).
;;;;
;;;; TWO DOORS. (i) The scheme registry: WITH-NETWORK-MOCK binds a copy of
;;;; the registry with NETWORK-MOCK-HANDLER for http and https around a test
;;;; set, so fn:doc, fn:unparsed-text and their siblings, fn:json-doc and
;;;; fn:collection reach it after *URI-RESOURCE-OVERRIDES*. (ii) The XSLT
;;;; document() resolver, which fn:document asks instead of the registry
;;;; (FN::RESOLVE-AND-PARSE-DOCUMENT; internal record of 2026-11-27 F7):
;;;; NETWORK-MOCK-DOCUMENT-RESOLVER wraps the catalogue's, for every case
;;;; (internal record of 2026-11-29).
;;;;
;;;; PER CASE. An entry names the cases it answers (*NETWORK-MOCK-CASE*,
;;;; bound by the drivers per case): a catalogue maps a URI for some cases
;;;; and not for others on purpose — QT4 fn-unparsed-text-available-012a
;;;; expects a URI its siblings' environment maps to be unavailable (internal record of 2026-11-27
;;;; F8) — so no entry is global. An entry whose body no suite ships says so
;;;; (:status :unshipped; decision of 2026-11-27, no capture), and its cases are
;;;; skipped with that reason (NETWORK-MOCK-UNSHIPPED).

(in-package #:cl-xml-vocabularies/test)

(defvar *network-mock-table* :unread
  "test/network-mock.sexp, read once (NETWORK-MOCK-TABLE): a list of
   plists (:uri :cases :status :media-type :body (:corpus :file) :reason).")

(defvar *network-mock-case* nil
  "The name of the corpus case running, bound by the drivers per case: the
   key the table's entries are scoped by. NIL outside a case, where no entry
   answers and every remote URI is refused.")

(defvar *network-mock-refusals* '()
  "Every refusal the mock made in this image, newest first, as (OP URI
   CASE): the log a refusal BY NAME writes.")

(defun network-mock-table ()
  "The response table, read from test/network-mock.sexp once."
  (when (eq *network-mock-table* :unread)
    (setf *network-mock-table*
          (with-open-file (in (asdf:system-relative-pathname :cl-xml-vocabularies "test/network-mock.sexp"))
            (let ((*read-eval* nil)) (read in)))))
  *network-mock-table*)

(defun %network-mock-key (uri)
  "URI without its fragment identifier: the table is keyed by resource."
  (subseq uri 0 (or (position #\# uri) (length uri))))

(defun network-mock-entry (uri &optional (case *network-mock-case*))
  "The table's entry answering URI for CASE, or NIL."
  (and (stringp uri) case
       (let ((key (%network-mock-key uri)))
         (find-if (lambda (e)
                    (and (string= (getf e :uri) key)
                         (member case (getf e :cases) :test #'string=)))
                  (network-mock-table)))))

(defun network-mock-unshipped (case)
  "The reason CASE cannot run under the mock — a URI it retrieves whose body
   no suite ships (an entry of :status :unshipped naming it) — or NIL."
  (let ((e (find-if (lambda (e)
                      (and (eq (getf e :status) :unshipped)
                           (member case (getf e :cases) :test #'string=)))
                    (network-mock-table))))
    (and e (format nil "~a: ~a" (getf e :uri) (getf e :reason)))))

(defun %network-mock-body-path (entry)
  "ENTRY's body: a file a corpus ships, or NIL for an entry with none."
  (let ((body (getf entry :body)))
    (and body (eql (getf entry :status) 200)
         (merge-pathnames (getf body :file) (corpus-cache:corpus-root (getf body :corpus))))))

(defun network-mock-refuse (op uri)
  "Refuse URI for OP by name: logged with the case, NIL answered."
  (push (list op uri *network-mock-case*) *network-mock-refusals*)
  nil)

(defun network-mock-document (uri op)
  "The document the table answers URI with for the running case, its base
   URI the URI asked for (its fragment dropped); else URI refused for OP."
  (let ((path (%network-mock-body-path (network-mock-entry uri))))
    (if path
        (let ((d (cl-xml-vocabularies/dom:parse-file-with-base-uri path)))
          (setf (nav:base-uri d) (%network-mock-key uri))
          d)
        (network-mock-refuse op uri))))

(defclass network-mock-handler (cl-xml-vocabularies/fn:uri-scheme-handler) ()
  (:documentation "The corpus drivers' http and https transport: the response
   table answers for the running case, every other URI is refused by name."))

(defmethod cl-xml-vocabularies/fn::handle-doc ((h network-mock-handler) uri)
  (network-mock-document uri :doc))

(defmethod cl-xml-vocabularies/fn::handle-doc-available ((h network-mock-handler) uri)
  (if (%network-mock-body-path (network-mock-entry uri))
      t
      (network-mock-refuse :doc-available uri)))

(defmethod cl-xml-vocabularies/fn:handle-resource ((h network-mock-handler) uri)
  (let* ((e (network-mock-entry uri))
         (path (%network-mock-body-path e)))
    (if path
        (cl-xml-vocabularies/fn:make-resource (cl-xml-vocabularies/fn::read-file-octets path)
                                              :uri uri :media-type (getf e :media-type))
        (network-mock-refuse :resource uri))))

(defmethod cl-xml-vocabularies/fn::handle-unparsed-text ((h network-mock-handler) uri encoding)
  ;; a body is served as a resource (HANDLE-RESOURCE), decoded by the engine
  (declare (ignore encoding))
  (network-mock-refuse :unparsed-text uri))

(defmethod cl-xml-vocabularies/fn::handle-unparsed-binary ((h network-mock-handler) uri)
  (let ((path (%network-mock-body-path (network-mock-entry uri))))
    (if path
        (cl-xml-vocabularies/fn::read-file-octets path)
        (network-mock-refuse :unparsed-binary uri))))

(defmethod cl-xml-vocabularies/fn::handle-collection ((h network-mock-handler) uri)
  ;; a handler's NIL was the empty sequence (internal record of 2026-11-27 F5): the refusal
  ;; signals, whatever fn:collection makes of a NIL
  (network-mock-refuse :collection uri)
  (error "err:FODC0002 — fn:collection: the network mock maps no collection to ~s (refused by name, nothing fetched)" uri))

(defun call-with-network-mock (thunk)
  "THUNK with http and https answered by NETWORK-MOCK-HANDLER: a COPY of
   the scheme registry is bound, so nothing outlives the call and a handler
   registered outside it is untouched."
  (let ((registry (make-hash-table :test 'equal))
        (h (make-instance 'network-mock-handler)))
    (maphash (lambda (k v) (setf (gethash k registry) v))
             cl-xml-vocabularies/fn::*uri-scheme-handlers*)
    (setf (gethash "http" registry) h
          (gethash "https" registry) h)
    (let ((cl-xml-vocabularies/fn::*uri-scheme-handlers* registry))
      (funcall thunk))))

(defmacro with-network-mock (() &body body)
  "BODY — a corpus test set — under the network mock (CALL-WITH-NETWORK-MOCK)."
  `(call-with-network-mock (lambda () ,@body)))

(defun network-mock-document-resolver (inner)
  "fn:document's door to the table, for EVERY case: a resolver asking INNER
   (the catalogue's own, or NIL) first, then the table for the running
   case (*NETWORK-MOCK-CASE*), and refusing any other http(s) URI by name;
   any other URI is left to the file system (NIL). Until internal record of 2026-11-29 only a
   case the table answers had it, because the engine read a resolver's
   presence (FN::%DTD-RESOURCE-HOW answered :RESOLVER for a missing file
   under dtd-validation, FODC0013 where FODC0002 is due: XSLT 4.0
   document-4012a; internal record of 2026-11-27 F2). It asks the answer now, so this
   resolver's NIL is the engine's own resolution (decision of 2026-11-28)."
  (lambda (uri)
    (cond ((and inner (funcall inner uri)))
          ((and (stringp uri)
                (or (eql 0 (search "http://" uri)) (eql 0 (search "https://" uri))))
           (network-mock-document uri :xslt-document)))))
