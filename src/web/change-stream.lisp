;;;; change-stream.lisp — a CHANGE-LOG told to a page: server-sent events
;;;; (internal record of 2026-12-04, decision of 2026-12-03).
;;;;
;;;; THE FORMAT is the WHATWG HTML Living Standard's, its section `Server-sent
;;;; events' (https://html.spec.whatwg.org/multipage/server-sent-events.html):
;;;; `Parsing an event stream' (#parsing-an-event-stream) the lines,
;;;; `Interpreting an event stream' (#event-stream-interpretation) the fields,
;;;; `The Last-Event-ID header' (#the-last-event-id-header) the resumption. The
;;;; tree holds no tracked copy of that page, so it is cited by name.
;;;;
;;;; Request shape:
;;;;
;;;;   GET /changes?assembly=<path>[&since=<id>][&records=yes]
;;;;
;;;;   assembly  the document whose includes the page shows as stubs
;;;;   since     the REVISION-ID the page was made at: what the stream begins
;;;;             after. A reconnecting EventSource sends Last-Event-ID, which is
;;;;             later, and is read in its place. With neither, what is told
;;;;             begins now.
;;;;   records   `yes' for the edits themselves beside each fragment
;;;;
;;;; Response shape: 400 no assembly, or one that is not well-formed; 403
;;;; outside the document root (the fragment endpoint's containment); else 200
;;;; text/event-stream, not ended until the client goes or the log is closed:
;;;;
;;;;   id: 7-k3x9w2ab                 one block a change set, its id the
;;;;   event: change                  revision; a set that touched no include of
;;;;   data: {"revision":7,           the assembly is its id alone, which moves
;;;;          "document":"units.xml", what a reconnect names and raises no event
;;;;          "fragments":[{"doc":"units.xml","xpointer":"C1","changes":[…]}]}
;;;;
;;;;   event: resync                  fetch everything again: reason `gap', what
;;;;   data: {"revision":9,           was missed is not retained or is another
;;;;          "reason":"gap"}         server's; `assembly', the page's own
;;;;                                  document changed
;;;;
;;;; `data' is one line. A fragment's `doc' and `xpointer' are its include's
;;;; href and xpointer, what the stub asked for; without `changes' it must be
;;;; fetched again, whatever `records' said (TOUCHED-RECORDS). `changes' are
;;;; EDIT-RECORDs, applied in order; one with "merge":false leaves the text
;;;; under its parent unmerged, and a later `merge-text' merges it (internal record of 2026-12-04).

(in-package #:cl-xml-vocabularies/web)

(defparameter *changes-endpoint-path* "/changes"
  "URL path of the change stream.")

(defparameter *stream-heartbeat* 15
  "Seconds a stream is silent before a comment line is sent, by which a
   connection that is gone is found, and a proxy kept from dropping a quiet one:
   the interval the standard advises authors to use.")

(defparameter *live-includes-script*
  (merge-pathnames "src/web/live-includes.js" (asdf:system-source-directory :cl-xml-vocabularies))
  "The page's script, served at /live-includes.js: both clients.")

(defun event-block (log revision &optional event data)
  "One block of the stream: its id REVISION's, and EVENT with DATA, one line of
   JSON, or the id alone."
  (format nil "id: ~a~%~@[event: ~a~%~]~@[data: ~a~%~]~%" (revision-id log revision) event data))

(defun fragment-json (fragment records-p)
  (json-object "doc" (json-string (touched-href fragment))
               "xpointer" (and (touched-pointer fragment) (json-string (touched-pointer fragment)))
               "changes" (and records-p (touched-records fragment)
                              (format nil "[~{~a~^,~}]" (touched-records fragment)))))

(defun stream-since (log assembly since records-p)
  "(values TEXT REVISION): what the stream says of ASSEMBLY to who has SINCE (a
   revision, :UNKNOWN, or NIL for who asks from now on), and the revision it
   then has. TEXT is \"\" when there is nothing. LOG's lock is held by the
   caller."
  (let ((now (log-revision log)))
    (values
     (if (null since)
         (event-block log now)
         (let ((sets (sets-since log assembly since)))
           (if (keywordp sets)
               (event-block log now "resync"
                            (json-object "revision" (format nil "~d" now)
                                         "reason" (json-string (string-downcase sets))))
               (with-output-to-string (out)
                 (dolist (set sets)
                   (let ((fragments (cdr (assoc assembly (set-touched set)))))
                     (write-string
                      (if fragments
                          (event-block log (set-revision set) "change"
                                       (json-object
                                        "revision" (format nil "~d" (set-revision set))
                                        "document" (json-string (set-name set))
                                        "fragments" (format nil "[~{~a~^,~}]"
                                                            (loop for f in fragments
                                                                  collect (fragment-json f records-p)))))
                          (event-block log (set-revision set)))
                      out)))))))
     now)))

(defun next-stream-text (log assembly since records-p)
  "As STREAM-SINCE, when there is something to say; else LOG's next set is
   waited for, and a comment line answered after *STREAM-HEARTBEAT* seconds of
   none. NIL once LOG is closed."
  (host:with-mutex ((log-lock log))
    (loop
      (cond ((log-closed-p log) (return nil))
            ((not (eql since (log-revision log)))
             (return (stream-since log assembly since records-p)))
            ;; a time-out answers the heartbeat; HOST:CONDITION-WAIT holds the
            ;; lock again on every host, a time-out included (POSIX's
            ;; pthread_cond_timedwait; host-differences condition-wait-timeout-mutex)
            ((not (host:condition-wait (log-changed log) (log-lock log)
                                       :timeout *stream-heartbeat*))
             (return (values (format nil ":~%~%") since)))))))

(defun change-stream-response (log assembly since records-p)
  "A Clack streaming response: ASSEMBLY's changes after SINCE until the client
   goes, found at a write that fails, or LOG is closed. It holds its server
   thread for as long."
  (lambda (responder)
    (let ((write (funcall responder '(200 (:content-type "text/event-stream; charset=utf-8"
                                           :cache-control "no-store")))))
      (handler-case
          (progn
            ;; how long an EventSource waits before it connects again
            (funcall write (format nil "retry: 1000~%~%"))
            (loop
              (multiple-value-bind (text revision) (next-stream-text log assembly since records-p)
                (unless text
                  (funcall write nil :close t)
                  (return))
                (funcall write text)
                (setf since revision))))
        ;; the client is gone
        (stream-error () nil)))))

(defun call-with-assembly (log name function)
  "FUNCTION's answer for LOG's LIVE-ASSEMBLY of NAME, opened, called under LOG's
   lock; or the refusal: 400 with no NAME or a document that cannot be read, 403
   for one that is no file under the root. No reply names a path of this
   server's."
  (host:with-mutex ((log-lock log))
    (if (null name)
        '(400 (:content-type "text/plain") ("missing 'assembly' query parameter"))
        (handler-case
            (let ((assembly (open-assembly log name)))
              (if assembly
                  (funcall function assembly)
                  '(403 (:content-type "text/plain")
                    ("assembly resolves outside the configured document root"))))
          (dom:scaffold-error (c)
            `(400 (:content-type "text/plain") (,(malformed-doc-message c))))))))

(defun handle-changes-request (log env)
  "The change stream's answer to ENV, a Clack request (the file's head)."
  (call-with-assembly
   log (query-param env "assembly")
   (lambda (assembly)
     (let ((last (gethash "last-event-id" (getf env :headers))))
       (change-stream-response log assembly
                               (named-revision log (if (and last (plusp (length last)))
                                                       last
                                                       (query-param env "since")))
                               (equal "yes" (query-param env "records")))))))

(defun handle-live-fragment-request (log env)
  "The fragment endpoint's answer over LOG's root, with the revision it is of in
   a Live-Revision header: read under LOG's lock, so no edit is in the text and
   not in the revision, and a client that applies edits applies none twice. Not
   to be cached: the stub that asks again asks because it changed."
  (host:with-mutex ((log-lock log))
    (let ((*document-root* (log-root log))
          (*fragment-cache-control* nil))
      (destructuring-bind (status headers body) (handle-fragment-request (getf env :query-string))
        (list status
              (list* :cache-control "no-store" :live-revision (revision-id log) headers)
              body)))))

(defun live-page-text (log assembly updates)
  "ASSEMBLY's document as a page: its includes live stubs of UPDATES
   (XINCLUDE:REWRITE-TO-HTMX), its document element naming the change stream
   from this revision on (data-xi-changes), so a set made before the page has
   connected is told when it does. The scripts are the document's own to name.
   LOG's lock is held by the caller."
  (let ((page (xinclude:rewrite-to-htmx (dom:parse-file-with-base-uri (assembly-path assembly))
                                        :updates updates)))
    (dom:pd-set-attribute (dom:document-element page) nil "data-xi-changes" ""
                          (format nil "~a?assembly=~a&since=~a~:[~;&records=yes~]"
                                  *changes-endpoint-path* (xinclude:url-encode (assembly-name assembly))
                                  (revision-id log) (eq updates :apply)))
    (dom:piece-to-xml-string page :method :xhtml :omit-xml-declaration t
                                  :doctype-system "about:legacy-compat")))

(defun handle-live-page-request (log env)
  "GET /live?assembly=<path>[&client=coarse|fine]: the page (LIVE-PAGE-TEXT),
   its stubs htmx's or the script's; the change stream's refusals."
  (let ((updates (cdr (assoc (or (query-param env "client") "coarse")
                             '(("coarse" . :refetch) ("fine" . :apply)) :test #'string=))))
    (if updates
        (call-with-assembly
         log (query-param env "assembly")
         (lambda (assembly)
           (resp 200 "text/html; charset=utf-8" (live-page-text log assembly updates)
                 '(:cache-control "no-store"))))
        (resp 400 "text/plain" "client is coarse or fine"))))

(defun make-live-app (log)
  "A Clack handler over LOG: the fragment endpoint, the change stream, the page
   and its script. It only reads: sets are made by COMMIT-CHANGES. Any other
   request is answered 404, and one whose query string cannot be decoded 400."
  (answering-undecodable-queries
   (lambda (env)
     (let ((path (getf env :path-info)))
       (cond ((not (eq :get (getf env :request-method)))
              '(404 (:content-type "text/plain") ("not found")))
             ((equal path *fragment-endpoint-path*) (handle-live-fragment-request log env))
             ((equal path *changes-endpoint-path*) (handle-changes-request log env))
             ((equal path "/live") (handle-live-page-request log env))
             ((equal path "/live-includes.js")
              (resp 200 (content-type-for *live-includes-script*)
                    (uiop:read-file-string *live-includes-script* :external-format :utf-8)
                    '(:cache-control "no-store")))
             (t '(404 (:content-type "text/plain") ("not found"))))))))
