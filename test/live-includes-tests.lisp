;;;; test/live-includes-tests.lisp — change told through XInclude (internal record of 2026-12-04):
;;;; which includes an edit touches, and the event stream that names them.
;;;;
;;;; THE MAPPING (src/xinclude/live.lisp) is held two ways: by cells, one edit
;;;; and the answer for one pointer each; and by the oracle of
;;;; test/live-includes-corpus.lisp — after every change set of a seeded run
;;;; every fragment is serialised again from the document as its file would
;;;; hold it, and each that changed must have been named. A control judges the
;;;; same runs by containment alone, and must be caught missing some.

(defpackage #:live-includes-tests
  (:use #:cl)
  (:local-nicknames (#:dom #:cl-xml-vocabularies/dom)
                    (#:xi #:cl-xml-vocabularies/xinclude)
                    (#:web #:cl-xml-vocabularies/web)
                    (#:corpus #:live-includes-corpus))
  (:export #:run))

(in-package #:live-includes-tests)

(defvar *pass*)
(defvar *fail*)

(defun check (label want got)
  (cond ((equal want got) (incf *pass*))
        (t (incf *fail*)
           (format t "~&  live-includes FAIL ~a~%    want ~s~%    got  ~s~%" label want got))))

(defun node-at (document pointer)
  "The one node POINTER, an XPointer, identifies in DOCUMENT."
  (cl-xml-vocabularies/xpointer:resolve-pointer-string pointer document))

(defparameter *mapping-cells*
  '(;; an edit inside, and beside
    ("text inside a shorthand fragment" "s1"
     ((:replace-value "xpointer(//*[@id='s1']/*[2]/text()[1])" :value "new")) :inside)
    ("text in another section" "s1" ((:replace-value "xpointer(//*[@id='s2']/*[2]/text())" :value "new")) nil)
    ("text in a fragment's own nested section" "s2"
     ((:replace-value "xpointer(//*[@id='s3']/*[2]/text())" :value "new")) :inside)
    ("text after a nested section, for the nested one" "s3"
     ((:replace-value "xpointer(//*[@id='p2']/text())" :value "new")) nil)
    ("an attribute of the identified element" "s1" ((:replace-value "xpointer(//*[@id='s1']/@class)" :value "cold")) :inside)
    ("the identified element renamed" "s1"
     ((:rename "s1" :value ("" "div" "http://www.w3.org/1999/xhtml"))) :inside)
    ("a sibling put after it" "s1" ((:insert-after "s1" :content "<p>x</p>")) nil)
    ;; the pointer moves: no edit is inside
    ("an element() step, a sibling put before" "element(/1/2/1)"
     ((:insert-before "s1" :content "<p>x</p>")) :nodes)
    ("an element() step, a text put before" "element(/1/2/1)"
     ((:insert-before "s1" :content "words")) nil)
    ("an element() step, a later sibling deleted" "element(/1/2/1)" ((:delete "s2")) nil)
    ("an element() step past the end begins to identify" "element(/1/2/6)"
     ((:insert-into "element(/1/2)" :content "<p>x</p><p>y</p>")) :nodes)
    ("an ID given to an earlier element" "s2"
     ((:insert-attributes "element(/1/1)" :attribute "id=\"s2\"")) :nodes)
    ("the ID renamed away" "s2" ((:replace-value "xpointer(//*[@id='s2']/@id)" :value "other")) :nodes)
    ("an ID that was nowhere" "ghost" ((:insert-into "s1" :content "<p id=\"ghost\">x</p>")) :nodes)
    ("another element's ID changed" "s2" ((:replace-value "xpointer(//*[@id='s1']/@id)" :value "other")) nil)
    ("the identified element replaced by its equal" "p2"
     ((:replace-node "p2" :content "<p id=\"p2\">epsilon</p>")) :nodes)
    ("a chain's first part begins to identify" "element(/1/2/6)element(s1)"
     ((:insert-into "element(/1/2)" :content "<p>x</p><p>y</p>")) :nodes)
    ;; an xpointer() predicate
    ("a predicate begins to hold" "xpointer(//*[@class='hot'])"
     ((:insert-attributes "p2" :attribute "class=\"hot\"")) :nodes)
    ("a predicate on a string ceases to hold" "xpointer(//*[local-name()='p'][contains(., 'alpha')])"
     ((:replace-value "xpointer(//*[@id='s3']/*[2]/text())" :value "new")) :nodes)
    ("a predicate read elsewhere" "xpointer(//*[@id='s1'][//*[@id='p2'] = 'epsilon'])"
     ((:replace-value "xpointer(//*[@id='p2']/text())" :value "new")) :nodes)
    ("an expression an edit leaves as it was" "xpointer(//*[@class='hot'])"
     ((:replace-value "xpointer(//*[@id='p2']/text())" :value "new")) nil)
    ("an atomic answer" "xpointer(count(//*[local-name()='p']))" ((:delete "p2")) :nodes)
    ("an expression in error" "xpointer(//*[)" ((:delete "p2")) nil)
    ("a malformed pointer" "element(" ((:delete "p2")) nil)
    ;; the scope round it, and a text node beside the edit
    ("an ancestor's attribute in a new namespace" "s1"
     ((:insert-attributes "element(/1/2)" :attribute "xmlns:r=\"urn:r\" r:b=\"2\"")) :scope)
    ("an ancestor's attribute in a namespace already in scope" "s1"
     ((:insert-attributes "element(/1/2)" :attribute "xmlns:d=\"urn:d\" d:b=\"2\"")) nil)
    ("an ancestor renamed into a new prefix" "element(/1/2/1)"
     ((:rename "element(/1/2)" :value ("t" "body" "urn:t"))) :scope)
    ("a text node merged with one put beside it" "xpointer(//*[@id='p2']/text())"
     ((:insert-after "xpointer(//*[@id='p2']/text())" :content "words")) :scope)
    ;; a set of edits
    ("an edit inside a node a later edit takes out" "s2"
     ((:replace-value "xpointer(//*[@id='s3']/*[2]/text())" :value "new") (:delete "s3")) :inside)
    ("an edit inside, then the fragment gone" "s3"
     ((:replace-value "xpointer(//*[@id='s3']/*[2]/text())" :value "new") (:delete "s2")) :nodes)
    ("the whole document, any edit" nil ((:delete "p2")) :inside)
    ;; the document node's own children (decision of 2026-12-04, internal record of 2026-12-05): told as a
    ;; root replacement is, to every include of the root element or in it; NIL
    ;; until internal record of 2026-12-05. The whole document's nodes are its top-level items
    ;; (internal record of 2026-12-06), the new comment among them: other nodes, :NODES; :DOCUMENT
    ;; until internal record of 2026-12-06
    ("the whole document, a comment after it" nil ((:insert-after "element(/1)" :content "<!-- c -->")) :nodes)
    ("a section, a comment before the document element" "s1"
     ((:insert-before "element(/1)" :content "<!-- c -->")) :document)
    ("a section, a comment put after the document element and taken out again" "s1"
     ((:insert-after "element(/1)" :content "<!-- c -->") (:delete "xpointer(/comment()[last()])")) :document)
    ("a section, an edit inside it and a comment after the document element" "s1"
     ((:replace-value "xpointer(//*[@id='s1']/@class)" :value "cold") (:insert-after "element(/1)" :content "<!-- c -->"))
     :document)
    ("no edit" "s1" () nil))
  "(LABEL POINTER EDITS HOW): EDITS, each DOM:APPLY-CHANGE's with its target an
   XPointer and its content text, made as one set over the corpus's document;
   HOW what XI:INCLUDE-TOUCHED-P answers for POINTER.")

(defun edit-arguments (document edit)
  "DOM:APPLY-CHANGE's arguments for EDIT as the cells write one, its target
   found in DOCUMENT as it stands now."
  (destructuring-bind (kind target &key content attribute (value nil valuep)) edit
    (append (list kind (node-at document target))
            (and content (list :content (corpus::snippet-nodes content)))
            (and attribute (list :content (corpus::attribute-nodes attribute)))
            (and valuep (list :value value)))))

(defun check-mapping-cells ()
  (loop for (label pointer edits how) in *mapping-cells*
        do (let* ((document (corpus:parse-text corpus:+source+))
                  (watched (xi:watch-address "units.xhtml" pointer document))
                  (effects (loop for edit in edits
                                 for change = (apply #'dom:apply-change (edit-arguments document edit))
                                 when change collect (xi:change-effect change))))
             (check label how (xi:include-touched-p watched document effects)))))

(defun corpus-run (seeds sets judge)
  "The corpus's runs 1 to SEEDS, up to SETS change sets each, every pointer
   judged after every set by JUDGE (XI:INCLUDE-TOUCHED-P or a control) and by
   the oracle: the fragments judged, those whose text changed, those that did
   and JUDGE named none of, and those named whose text did not. A run ends at
   a document that does not read back (a rename no update facility allows)."
  (let ((judged 0) (changed 0) (missed 0) (unchanged 0))
    (loop for seed from 1 to seeds
          do (let* ((document (corpus:parse-text corpus:+source+))
                    (random (corpus:make-random seed))
                    (watches (loop for (nil pointer) in corpus:*pointers*
                                   collect (xi:watch-address "units.xhtml" pointer document)))
                    (texts (loop for (nil pointer) in corpus:*pointers*
                                 collect (corpus:fragment-text pointer document))))
               (dotimes (s sets)
                 (let* ((effects (loop repeat (1+ (corpus:next-random random 3))
                                       for change = (apply #'dom:apply-change (corpus:random-edit document random))
                                       when change collect (xi:change-effect change)))
                        (written (handler-case (corpus:parse-text (dom:piece-to-xml-string document))
                                   (dom:scaffold-error () (return)))))
                   (setf texts
                         (loop for watched in watches
                               for was in texts
                               for text = (corpus:fragment-text (xi:watched-pointer watched) written)
                               for named = (funcall judge watched document effects)
                               do (incf judged)
                                  (cond ((equal text was) (when named (incf unchanged)))
                                        (t (incf changed) (unless named (incf missed))))
                               collect text))))))
    (list judged changed missed unchanged)))

(defun check-corpus ()
  "No missed change over 40 runs, the fragments named whose text did not change
   as many as they are, and containment alone caught."
  (destructuring-bind (judged changed missed unchanged) (corpus-run 40 25 #'xi:include-touched-p)
    (format t "~&  live-includes corpus: ~d judged, ~d changed, ~d missed, ~d named with the text as it was~%"
            judged changed missed unchanged)
    (check "corpus: fragments that changed" t (< 5000 changed judged))
    (check "corpus: no missed change" 0 missed)
    ;; measured, not chosen: an edit inside that cancels itself, other nodes
    ;; with the same text, a scope the text does not show (s1-census.txt 4). A
    ;; mapping that names more than it must moves it.
    (check "corpus: named with the text as it was" 191 unchanged))
  (destructuring-bind (judged changed missed unchanged)
      (corpus-run 40 25 (lambda (watched document effects)
                          (let ((was (xi:watched-nodes watched)))
                            (xi:include-touched-p watched document effects)
                            (some (lambda (e) (xi::inside-any-p (car e) was)) effects))))
    (declare (ignore judged changed unchanged))
    (check "control: containment alone is caught missing changes" t (plusp missed))))

;;;; ── The change log and its stream ────────────────────────────────────
;;;;
;;;; In a directory of the run's own: units.xhtml, the corpus's document, and
;;;; host.xhtml, an include of it for every pointer. The stream is read through
;;;; the Clack handler with a writer that ends it, and over a socket once.

(defun host-text (pointers &optional (href "units.xhtml"))
  (format nil "<html xmlns=\"http://www.w3.org/1999/xhtml\" xmlns:xi=\"http://www.w3.org/2001/XInclude\"><head><title>host</title><script src=\"/live-includes.js\"/></head><body>~{<xi:include href=\"~a\"~@[ xpointer=\"~a\"~]/>~}</body></html>"
          (loop for pointer in pointers append (list href pointer))))

(defun write-text (path text)
  (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string text out))
  path)

(defun call-with-root (function &key (pointers (mapcar #'second corpus:*pointers*)) (window 1000))
  "FUNCTION called with a log over a new directory holding the corpus's document
   and a host of POINTERS' includes, and that directory; the directory deleted."
  (let ((root (uiop:ensure-directory-pathname
               (merge-pathnames (format nil "live-includes-~d-~36r/" (sb-unix:unix-getpid)
                                        (random (expt 36 8) (make-random-state t)))
                                (uiop:temporary-directory)))))
    (ensure-directories-exist (merge-pathnames "in/" root))
    (unwind-protect
         (progn
           (write-text (merge-pathnames "outside.xhtml" root) corpus:+source+)
           (write-text (merge-pathnames "in/units.xhtml" root) corpus:+source+)
           (write-text (merge-pathnames "in/host.xhtml" root) (host-text pointers))
           (let ((log (web:open-change-log :root (merge-pathnames "in/" root) :window window)))
             (funcall function log (merge-pathnames "in/" root))))
      (uiop:delete-directory-tree root :validate (lambda (d) (search "live-includes-" (namestring d)))))))

(defun get-response (log path query &optional last-event-id)
  "The live handler's answer to GET PATH?QUERY, with a Last-Event-ID or none."
  (let ((headers (make-hash-table :test 'equal)))
    (when last-event-id (setf (gethash "last-event-id" headers) last-event-id))
    (funcall (web:make-live-app log)
             (list :request-method :get :path-info path :query-string query :headers headers))))

(defun stream-text (log query &optional last-event-id)
  "What the change stream first says to GET /changes?QUERY, as the client that
   read it and went; the response itself when it is no stream."
  (let ((response (get-response log "/changes" query last-event-id))
        (text ""))
    (if (functionp response)
        (let ((web:*stream-heartbeat* 0.02))
          (funcall response
                   (lambda (head)
                     (assert (and (= 200 (first head)) (search "text/event-stream" (getf (second head) :content-type))))
                     (lambda (chunk &key close)
                       (declare (ignore close))
                       (unless (eql 0 (search "retry:" chunk))
                         (setf text chunk)
                         ;; the client goes: the next write fails
                         (error 'end-of-file :stream *standard-output*)))))
          text)
        response)))

(defun interpret-stream (text)
  "TEXT as an EventSource reads it (the HTML Living Standard's `Interpreting an
   event stream'): (values EVENTS LAST-ID), each event (TYPE DATA ID), dispatched
   at a blank line when its data is not empty; a block without data moves the
   last event ID and dispatches nothing."
  (let ((events '()) (type "") (data '()) (id ""))
    (dolist (line (uiop:split-string text :separator '(#\Newline)))
      (let* ((colon (position #\: line))
             (field (subseq line 0 colon))
             (value (if colon (string-left-trim " " (subseq line (1+ colon))) "")))
        (cond ((string= line "")
               (when data
                 (push (list (if (string= type "") "message" type)
                             (format nil "~{~a~^~%~}" (reverse data)) id)
                       events))
               (setf type "" data '()))
              ((string= field "event") (setf type value))
              ((string= field "data") (push value data))
              ((string= field "id") (setf id value)))))
    (values (nreverse events) id)))

(defun read-json (text)
  "TEXT, a JSON value with no number but integers, which is what the stream
   writes: (:obj (NAME . VALUE) …), (:arr VALUE …), a string, an integer or
   :FALSE."
  (let ((i 0))
    (labels ((peek () (char text i))
             (next () (prog1 (char text i) (incf i)))
             (want (c) (assert (char= c (next))))
             (items (close read)
               (loop until (char= (peek) close)
                     collect (funcall read)
                     do (when (char= (peek) #\,) (next))
                     finally (next)))
             (text-value ()
               (want #\")
               (with-output-to-string (out)
                 (loop for c = (next)
                       until (char= c #\")
                       do (write-char
                           (if (char/= c #\\)
                               c
                               (let ((e (next)))
                                 (case e
                                   (#\n #\Newline) (#\r #\Return) (#\t #\Tab)
                                   (#\u (prog1 (code-char (parse-integer text :start i :end (+ i 4) :radix 16))
                                          (incf i 4)))
                                   (t e))))
                           out))))
             (value ()
               (case (peek)
                 (#\{ (next) (cons :obj (items #\} (lambda ()
                                                     (let ((name (text-value)))
                                                       (want #\:)
                                                       (cons name (value)))))))
                 (#\[ (next) (cons :arr (items #\] #'value)))
                 (#\" (text-value))
                 (#\f (assert (eql i (search "false" text :start2 i)))
                  (incf i 5)
                  :false)
                 (t (multiple-value-bind (n end) (parse-integer text :start i :junk-allowed t)
                      (setf i end)
                      n)))))
      (prog1 (value) (assert (= i (length text)))))))

(defun get-json (object name)
  "The member NAME of OBJECT, as READ-JSON reads one; an array as the
   list of its items."
  (let ((value (cdr (assoc name (rest object) :test #'equal))))
    (if (and (consp value) (eq (first value) :arr)) (rest value) value)))

(defun told (log query &optional last-event-id)
  "What the stream first says, read: ((TYPE REVISION WHAT) …), WHAT a resync's
   reason or the pointers of the fragments named; then the last event ID's
   revision."
  (multiple-value-bind (events id) (interpret-stream (stream-text log query last-event-id))
    (append (loop for (type data) in events
                  for json = (read-json data)
                  collect (list type (get-json json "revision")
                                (or (get-json json "reason")
                                    (mapcar (lambda (f) (get-json f "xpointer")) (get-json json "fragments")))))
            (list (parse-integer id :junk-allowed t)))))

(defun commit-cells (log &rest edits)
  "EDITS, as the mapping's cells write them, one set of edits of units.xhtml."
  (web:commit-changes log "units.xhtml"
                      (lambda (document edit)
                        (dolist (e edits) (apply edit (edit-arguments document e))))))

(defparameter +p2-text+ "xpointer(//*[@id='p2']/text())")

(defun check-stream ()
  "One event a set, its id the revision; resumption, the window, other ids."
  (call-with-root
   (lambda (log root)
     (declare (ignore root))
     (flet ((id (revision) (web:revision-id log revision))
            (p2 (text) (commit-cells log `(:replace-value ,+p2-text+ :value ,text))))
       (check "with no id, from now on" '(0) (told log "assembly=host.xhtml"))
       (check "a set's revision" 1 (p2 "one"))
       (check "a set that touched no include" 2
              (commit-cells log '(:insert-into "element(/1/1)" :content "<meta/>")))
       (check "which raises no event and moves the last event ID" '(2) (told log "assembly=host.xhtml" (id 1)))
       (check "the third" 3 (commit-cells log '(:delete "element(s1/1)")))
       (check "the sets after a revision, the untouched one its id alone"
              '(("change" 1 ("s2")) ("change" 3 ("s1")) 3)
              (told log "assembly=host.xhtml" (id 0)))
       (check "resumed after one" '(("change" 3 ("s1")) 3) (told log "assembly=host.xhtml" (id 1)))
       (check "resumed after the last touched nothing" '(("change" 3 ("s1")) 3)
              (told log "assembly=host.xhtml" (id 2)))
       (check "`since' of the page" '(("change" 3 ("s1")) 3)
              (told log (format nil "assembly=host.xhtml&since=~a" (id 2))))
       (check "Last-Event-ID is later than the page" '(("change" 3 ("s1")) 3)
              (told log (format nil "assembly=host.xhtml&since=~a" (id 0)) (id 2)))
       (check "an empty Last-Event-ID is none" '(("change" 3 ("s1")) 3)
              (told log (format nil "assembly=host.xhtml&since=~a" (id 2)) ""))
       (check "nothing new is a comment line" (format nil ":~%~%")
              (stream-text log "assembly=host.xhtml" (id 3)))
       (check "another server's revision" '(("resync" 3 "gap") 3)
              (told log "assembly=host.xhtml" "2-otherlog"))
       (check "no revision of this one" '(("resync" 3 "gap") 3) (told log "assembly=host.xhtml" (id 9)))
       (check "no id at all" '(("resync" 3 "gap") 3) (told log "assembly=host.xhtml" "x"))
       ;; the window is three: 1 is dropped at the fourth set
       (p2 "four")
       (check "at the window's edge" '(("change" 3 ("s1")) ("change" 4 ("s2")) 4)
              (told log "assembly=host.xhtml" (id 1)))
       (check "past the window" '(("resync" 4 "gap") 4) (told log "assembly=host.xhtml" (id 0)))
       (check "an assembly opened after the revision" '(("resync" 4 "gap") 4)
              (told log "assembly=units.xhtml" (id 3)))))
   :pointers '("s1" "s2") :window 3))

(defun check-containment ()
  "No event names, and no set changes, a document outside the root; no reply
   names a path of the server's."
  (call-with-root
   (lambda (log root)
     (flet ((status (query) (let ((r (stream-text log query))) (if (consp r) (first r) r)))
            ;; an edit any document could take, so only the name can be refused
            (refused (name) (handler-case (web:commit-changes log name
                                                              (lambda (d edit)
                                                                (funcall edit :insert-attributes (dom:document-element d)
                                                                         :content (corpus::attribute-nodes "title=\"x\""))))
                              (web:source-refused () :refused))))
       (write-text (merge-pathnames "broken.xhtml" root) "<a><b></a>")
       (write-text (merge-pathnames "reaches.xhtml" root)
                   (host-text '("s1") "../outside.xhtml"))
       ;; through the host interface (internal record of 2026-12-16): naming SB-POSIX:SYMLINK
       ;; stopped this file READING on SBCL for Windows, which has none; there
       ;; HOST:SYMLINK refuses, no link is made, and the two link cells below
       ;; meet a name that is not there — refused all the same, the escape
       ;; through a link not exercised on that host
       (handler-case
           (cl-xml-vocabularies/host:symlink (namestring (merge-pathnames "../outside.xhtml" root))
                                             (namestring (merge-pathnames "link.xhtml" root)))
         ;; only where the host makes no link; anywhere else a failure stands
         (error (e) (unless (member :win32 *features*) (error e))))
       (check "no assembly" 400 (status ""))
       (check "an assembly outside the root" 403 (status "assembly=../outside.xhtml"))
       (check "by an absolute path" 403 (status "assembly=/etc/hostname"))
       (check "by a symbolic link" 403 (status "assembly=link.xhtml"))
       (check "the root itself" 403 (status "assembly="))
       (check "one that is not there" 403 (status "assembly=none.xhtml"))
       (check "one that is not well-formed" 400 (status "assembly=broken.xhtml"))
       (check "its reply names no path" nil (search (namestring root) (first (third (stream-text log "assembly=broken.xhtml")))))
       (check "an assembly that includes from outside is opened" '(0) (told log "assembly=reaches.xhtml"))
       (check "and watches nothing" '()
              (web::assembly-watches (gethash (namestring (truename (merge-pathnames "reaches.xhtml" root)))
                                              (web::log-assemblies log))))
       (check "no set of a document outside" '(:refused :refused :refused)
              (list (refused "../outside.xhtml") (refused "link.xhtml") (refused "none.xhtml")))
       (check "the one outside is as it was" corpus:+source+
              (uiop:read-file-string (merge-pathnames "../outside.xhtml" root)))))
   :pointers '("s1")))

(defun check-commits ()
  "All of a set or none; the file what the document is; a file another hand
   changed; the assembly's own document."
  (call-with-root
   (lambda (log root)
     (let ((units (merge-pathnames "units.xhtml" root)))
       (flet ((file () (uiop:read-file-string units))
              (id (revision) (web:revision-id log revision))
              (p2 (text) (commit-cells log `(:replace-value ,+p2-text+ :value ,text))))
         (told log "assembly=host.xhtml")
         (check "an error inside a set is the caller's" :caught
                (handler-case (commit-cells log `(:replace-value ,+p2-text+ :value "gone") '(:delete "nowhere"))
                  (cl-xml-vocabularies/xpointer:xpointer-unresolved () :caught)))
         (check "and leaves the file" corpus:+source+ (file))
         (check "a set that would leave no document" :refused
                (handler-case (web:commit-changes log "units.xhtml" (lambda (d edit) (funcall edit :delete (dom:document-element d))))
                  (web:source-refused () :refused)))
         (check "and leaves the file too" corpus:+source+ (file))
         (check "a set of no edits has no revision" nil (commit-cells log))
         (check "neither published" '(0) (told log "assembly=host.xhtml"))
         (check "the document is as it was: the next set is the first, and its edit the only one"
                (list 1 (let ((at (search "epsilon" corpus:+source+)))
                          (concatenate 'string (subseq corpus:+source+ 0 at) "zeta" (subseq corpus:+source+ (+ at 7)))))
                (list (p2 "zeta") (file)))
         (check "the endpoint answers it, not to be cached, with its revision"
                (list 200 "no-store" (id 1) t)
                (destructuring-bind (status headers (body)) (get-response log "/fragment" "doc=units.xhtml&xpointer=p2")
                  (list status (getf headers :cache-control) (getf headers :live-revision) (and (search "zeta" body) t))))
         ;; another hand
         (check "a file nobody changed" nil (web:refresh-document log "units.xhtml"))
         (write-text units (let* ((text (file)) (at (search "delta" text)))
                             (concatenate 'string (subseq text 0 at) "DELTA" (subseq text (+ at 5)))))
         (check "a file another hand changed is a set" 2 (web:refresh-document log "units.xhtml"))
         (check "that names the fragments whose text differs, to be fetched" '(("change" 2 ("s1")) 2)
                (told log "assembly=host.xhtml&records=yes" (id 1)))
         (write-text units (let* ((text (file)) (at (search "gamma" text)))
                             (concatenate 'string (subseq text 0 at) "GAMMA" (subseq text (+ at 5)))))
         (check "one found by a commit is a set before it" 4 (p2 "eta"))
         (check "and is kept" '(t t) (list (and (search "GAMMA" (file)) t) (and (search "eta</p>" (file)) t)))
         (check "both told" '(("change" 3 ("s1")) ("change" 4 ("s2")) 4) (told log "assembly=host.xhtml" (id 2)))
         ;; the assembly's own document
         (check "a set of the assembly's own document" 5
                (web:commit-changes log "host.xhtml"
                                    (lambda (d edit) (funcall edit :delete (node-at d "element(/1/2/1)")))))
         (check "the page is to be fetched again" '(("resync" 5 "assembly") 5) (told log "assembly=host.xhtml" (id 3)))
         (commit-cells log '(:delete "element(s1/1)"))
         (check "its includes are read again" '(6) (told log "assembly=host.xhtml" (id 5)))
         ;; a DOCTYPE
         (write-text (merge-pathnames "typed.xhtml" root) "<!DOCTYPE a [<!ENTITY e 'x'>]><a>&e;</a>")
         (check "a document with a DOCTYPE is refused, and kept"
                '(:refused "<!DOCTYPE a [<!ENTITY e 'x'>]><a>&e;</a>")
                (list (handler-case (web:commit-changes log "typed.xhtml"
                                                        (lambda (d edit) (funcall edit :insert-into (dom:document-element d)
                                                                                  :content (corpus::snippet-nodes "words"))))
                        (web:source-refused () :refused))
                      (uiop:read-file-string (merge-pathnames "typed.xhtml" root)))))))
   :pointers '("s1" "s2")))

(defun check-edit-sets ()
  "internal record of 2026-12-06 (decision of 2026-12-05): a commit is one edit set (DOM::WITH-EDIT-SET),
   not a copy of the document. E1 a set of two edits takes no copy
   (DOM::PD-CHECKPOINT) and opens one set; a failing one the same, and leaves
   the file and the document as they were."
  (call-with-root
   (lambda (log root)
     (let ((copies 0) (sets 0)
           (units (merge-pathnames "units.xhtml" root)))
       (sb-int:encapsulate 'dom::pd-checkpoint 'plan-0791-count
                           (lambda (f d) (incf copies) (funcall f d)))
       (sb-int:encapsulate 'dom::call-with-edit-set 'plan-0791-count
                           (lambda (f &rest a) (incf sets) (apply f a)))
       (unwind-protect
            (progn
              (check "internal record of 2026-12-06 E1 a commit: one edit set, no copy" '(1 1 0)
                     (list (commit-cells log `(:replace-value ,+p2-text+ :value "zeta")
                                         '(:delete "element(s1/1)"))
                           sets copies))
              (setf sets 0 copies 0)
              (let ((file (uiop:read-file-string units)))
                (check "internal record of 2026-12-06 E1 a failing commit: one edit set, no copy, the file and the document kept"
                       (list :caught 1 0 file 2)
                       (list (handler-case (commit-cells log `(:replace-value ,+p2-text+ :value "gone")
                                                         '(:delete "nowhere"))
                               (cl-xml-vocabularies/xpointer:xpointer-unresolved () :caught))
                             sets copies (uiop:read-file-string units)
                             (commit-cells log `(:replace-value ,+p2-text+ :value "eta"))))))
         (sb-int:unencapsulate 'dom::pd-checkpoint 'plan-0791-count)
         (sb-int:unencapsulate 'dom::call-with-edit-set 'plan-0791-count))))
   :pointers '("s1" "s2")))

(defun check-history-view ()
  "internal record of 2026-12-06 (decisions of 2026-12-05, 2026-12-05): the change log a view of the document's
   edit history (DOM::DOCUMENT-EDIT-HISTORY). E2 each set of edits names the
   history's set it is, labelled with the log's document, and a file changed
   by another hand names none; E3 an edit a savepoint inside the set rolled
   back is told to no reader: the set names the fragment its kept edit
   touched, not the one the undone edit did."
  (call-with-root
   (lambda (log root)
     (let ((document nil))
       (told log "assembly=host.xhtml")
       (flet ((history () (dom::document-edit-history (dom::pn-document document))))
         (web:commit-changes log "units.xhtml"
                             (lambda (d edit)
                               (setf document d)
                               (apply edit (edit-arguments d `(:replace-value ,+p2-text+ :value "zeta")))))
         (check "internal record of 2026-12-06 E2 a set names its edit-history set, labelled with the log's document"
                '(1 (1 (:change-log "units.xhtml") (:replace-value)))
                (list (web::set-history (first (web::log-sets log)))
                      (let ((h (first (history))))
                        (list (getf h :revision) (getf h :label) (mapcar #'dom:change-kind (getf h :changes))))))
         (write-text (merge-pathnames "units.xhtml" root)
                     (let* ((text (uiop:read-file-string (merge-pathnames "units.xhtml" root))) (at (search "delta" text)))
                       (concatenate 'string (subseq text 0 at) "DELTA" (subseq text (+ at 5)))))
         (check "internal record of 2026-12-06 E2 a file another hand changed: a set that names no history"
                '(2 nil) (list (web:refresh-document log "units.xhtml") (web::set-history (first (web::log-sets log)))))
         (check "internal record of 2026-12-06 E3 an edit a savepoint rolled back inside the set is told to no reader"
                '(3 (("change" 3 ("s2")) 3))
                (list (web:commit-changes log "units.xhtml"
                                          (lambda (d edit)
                                            (apply edit (edit-arguments d `(:replace-value ,+p2-text+ :value "eta")))
                                            (handler-case (dom::with-edit-set ()
                                                            (apply edit (edit-arguments d '(:delete "element(s1/2)")))
                                                            (error "internal record of 2026-12-06 savepoint"))
                                              (simple-error () nil))))
                      (told log "assembly=host.xhtml" (web:revision-id log 2)))))))
   :pointers '("s1" "s2")))

(defun save-text (app doc text)
  "The status of the editor server APP's answer to TEXT saved as DOC."
  (let ((octets (babel:string-to-octets text :encoding :utf-8)))
    (first (funcall app (list :request-method :post :path-info "/api/save" :query-string (format nil "doc=~a" doc)
                              :raw-body (flexi-streams:make-in-memory-input-stream octets)
                              :content-length (length octets) :headers (make-hash-table :test 'equal))))))

(defun check-saves ()
  "The editor server's save beside a log (internal record of 2026-12-04): told, with what another
   hand wrote since the log last read the file; what changed nothing is not."
  (call-with-root
   (lambda (log root)
     (let* ((web:*document-root* root) (web::*editor-write-root* nil)
            (app (web:make-editor-app :change-log log))
            (units (merge-pathnames "units.xhtml" root)))
       (flet ((told-since (revision) (told log "assembly=host.xhtml" (web:revision-id log revision)))
              (edited (old new)
                (let* ((text (uiop:read-file-string units)) (at (search old text)))
                  (concatenate 'string (subseq text 0 at) new (subseq text (+ at (length old)))))))
         (told log "assembly=host.xhtml")
         (check "a save with nothing changed tells nothing" '(200 0)
                (list (save-text app "units.xhtml" (uiop:read-file-string units)) (web::log-revision log)))
         (check "a save is told, the fragment whose text differs to be fetched" '(200 (("change" 1 ("s2")) 1))
                (list (save-text app "units.xhtml" (edited "epsilon" "zeta")) (told-since 0)))
         (let ((saved (edited "zeta" "eta")))
           (write-text units (edited "delta" "DELTA"))
           (check "a file another hand changed between two saves: told as it was, then the save that took it away"
                  '(200 (("change" 2 ("s1")) ("change" 3 ("s1" "s2")) 3) t)
                  (list (save-text app "units.xhtml" saved) (told-since 1) (string= saved (uiop:read-file-string units)))))
         (write-text units (edited "gamma" "GAMMA"))
         (check "another hand's change saved again as it is: told once" '(200 (("change" 4 ("s1")) 4))
                (list (save-text app "units.xhtml" (uiop:read-file-string units)) (told-since 3)))
         (check "a text that is not well-formed is saved, told by no set, and no fragment" '(200 4 "<a><b></a>" 400)
                (list (save-text app "units.xhtml" "<a><b></a>") (web::log-revision log) (uiop:read-file-string units)
                      (first (get-response log "/fragment" "doc=units.xhtml&xpointer=s1"))))
         (check "the next that is says what differs from the last that was" '(200 (("change" 5 ("s1" "s2")) 5))
                (list (save-text app "units.xhtml" corpus:+source+) (told-since 4)))
         (check "the page's own document" '(200 (("resync" 6 "assembly") 6))
                (list (save-text app "host.xhtml" (host-text '("s1"))) (told-since 5)))
         (check "a file no page includes, and a new one" '(200 200 6)
                (list (save-text app "other.xml" "<a/>") (save-text app "other.xml" "<b/>") (web::log-revision log)))
         (check "a save outside the root is refused, and told to no one" '(403 6)
                (list (save-text app "../outside.xhtml" "<a/>") (web::log-revision log)))
         ;; a set asked for while the file is being written: it waits, and is made
         ;; of what was saved, where one made meanwhile would be written over
         (let ((saved (edited "alpha units" "ALPHA units")) (set nil))
           (web:refresh-document log "units.xhtml"
                                 (lambda ()
                                   (setf set (sb-thread:make-thread
                                              (lambda () (commit-cells log `(:replace-value ,+p2-text+ :value "beside")))))
                                   (sleep 0.3)
                                   (write-text units saved)))
           (check "a set made beside a save loses neither" '(8 t t)
                  (list (sb-thread:join-thread set)
                        (and (search "ALPHA units" (uiop:read-file-string units)) t)
                        (and (search "beside" (uiop:read-file-string units)) t))))
         (check "an editor with no log saves as it did" '(200 "<c/>")
                (list (save-text (web:make-editor-app) "other.xml" "<c/>")
                      (uiop:read-file-string (merge-pathnames "other.xml" root)))))))
   :pointers '("s1" "s2")))

(defparameter +no-node-body+
  "xpointer identifies no subresource: its result holds an item that is not a node")

(defparameter *refused-requests*
  `(;; a pointer that answers what is no node (internal record of 2026-12-04 F7), alone and among nodes
    ("doc=units.xhtml&xpointer=xpointer(count(//*))" 404 ,+no-node-body+)
    ("doc=units.xhtml&xpointer=xpointer('text')" 404 ,+no-node-body+)
    ("doc=units.xhtml&xpointer=xpointer(true())" 404 ,+no-node-body+)
    ("doc=units.xhtml&xpointer=xpointer((1,2))" 404 ,+no-node-body+)
    ("doc=units.xhtml&xpointer=xpointer((//*[@id='s1'],1))" 404 ,+no-node-body+)
    ("doc=units.xhtml&xpointer=xpointer(map{})" 404 ,+no-node-body+)
    ("doc=units.xhtml&xpointer=xpointer([1,2])" 404 ,+no-node-body+)
    ("doc=units.xhtml&xpointer=xpointer(count%231)" 404 ,+no-node-body+)
    ;; a doc that names no document (internal record of 2026-12-04 F7: the empty one)
    ("doc=" 400 "empty 'doc' query parameter: it names no document")
    ("doc=.&xpointer=s1" 404 "doc names a directory, not a document")
    ("doc=sub/" 404 "doc names a directory, not a document")
    ("doc=%5B" 403 "doc resolves outside the configured document root")
    ;; an expression that fails: its code
    ("doc=units.xhtml&xpointer=xpointer(1 div 0)" 400 "[FOAR0001]")
    ("doc=units.xhtml&xpointer=xpointer(nothing())" 400 "[XPST0017]")
    ;; a query that cannot be read
    ("doc=%zz" 400 "the query string is not percent-encoded UTF-8: %zz")
    ("doc=%4" 400 "the query string is not percent-encoded UTF-8: %4")
    ("doc=%ff%fe" 400 "the query string is not percent-encoded UTF-8: %ff%fe")
    ("doc=units.xhtml&xpointer=%zz" 400 "the query string is not percent-encoded UTF-8: %zz")
    ;; and what was answered before
    ("doc=units.xhtml&xpointer=s9" 404 "xpointer did not resolve")
    ("xpointer=s1" 400 "missing 'doc' query parameter"))
  "(QUERY STATUS WORDS): a request of the fragment endpoint, and what its answer's
   body holds.")

(defun check-refusals ()
  "No request of the fragment endpoint reaches the client as a Lisp error: each
   has a status and a body naming why, the same from the endpoint and the live
   one, and no body names a path of the server's (internal record of 2026-12-04)."
  (call-with-root
   (lambda (log root)
     (ensure-directories-exist (merge-pathnames "sub/" root))
     (let* ((web:*document-root* root) (plain (web:make-fragment-app)) (editor (web:make-editor-app)))
       (flet ((answer (app path query)
                (handler-case
                    (destructuring-bind (status headers (body))
                        (funcall app (list :request-method :get :path-info path :query-string query
                                           :headers (make-hash-table :test 'equal)))
                      (declare (ignore headers))
                      (list status body))
                  (error (c) (list :raised (princ-to-string (type-of c)))))))
         (loop for (query status words) in *refused-requests*
               for (got body) = (answer plain "/fragment" query)
               do (check (format nil "refused: ~a" query) (list status t nil t)
                         (list got (and (search words body) t) (search (namestring root) body)
                               (equal (list got body) (answer (web:make-live-app log) "/fragment" query)))))
         (check "the editor's fragment: the same error in its JSON"
                (list 404 (format nil "{\"ok\":false,\"error\":\"~a\"}" +no-node-body+))
                (answer editor "/api/fragment" "doc=units.xhtml&xpointer=xpointer(count(//*))"))
         (check "a query that cannot be read, of every handler" '(400 400 400 400 400)
                (append (loop for path in '("/api/fragment" "/api/open" "/api/outline")
                              collect (first (answer editor path "doc=%zz")))
                        (loop for path in '("/changes" "/live")
                              collect (first (answer (web:make-live-app log) path "assembly=%zz")))))
         ;; an include of such a pointer: named when its answer changes
         (check "an include whose pointer answers a number is told when it changes" '(("change" 1 ("xpointer(count(//*))")) 1)
                (progn (told log "assembly=host.xhtml")
                       (commit-cells log '(:delete "element(s1/1)"))
                       (told log "assembly=host.xhtml" (web:revision-id log 0)))))))
   :pointers '("xpointer(count(//*))")))

(defun element-attributes (page class)
  "((NAME . VALUE) …) of each element of PAGE, an XML text, whose class is CLASS."
  (loop for node in (corpus::nodes-under (corpus:parse-text page))
        for attributes = (and (eq (dom:node-type node) :element)
                              (loop for a in (dom:attributes node)
                                    collect (cons (dom:local-name a) (dom:string-value a))))
        when (equal class (cdr (assoc "class" attributes :test #'string=)))
          collect attributes))

(defun check-pages ()
  "The page and its stubs, coarse and fine; a set between the page and its
   stream; the script."
  (call-with-root
   (lambda (log root)
     (flet ((page (query)
              (destructuring-bind (status headers (body)) (get-response log "/live" query)
                (declare (ignore headers))
                (if (= status 200) body status)))
            (stream-query (page)
              (let* ((text (dom:string-value
                            (find "data-xi-changes" (dom:attributes (dom:document-element (corpus:parse-text page)))
                                  :key #'dom:local-name :test #'equal))))
                (subseq text (length "/changes?")))))
       (let ((coarse (page "assembly=host.xhtml"))
             (fine (page "assembly=host.xhtml&client=fine")))
         (check "a coarse stub asks again at the event, and stays"
                '(("hx-get" . "/fragment?doc=units.xhtml&xpointer=s1") ("hx-trigger" . "load, xinclude-changed")
                  ("hx-swap" . "innerHTML") ("hx-sync" . "this:replace") ("class" . "xinclude-stub")
                  ("data-xi-doc" . "units.xhtml") ("data-xi-pointer" . "s1"))
                (first (element-attributes coarse "xinclude-stub")))
         (check "a fine stub has its address and no htmx"
                '(("class" . "xinclude-stub") ("data-xi-doc" . "units.xhtml") ("data-xi-pointer" . "s1"))
                (first (element-attributes fine "xinclude-stub")))
         (check "the whole document's stub names no pointer"
                '(("class" . "xinclude-stub") ("data-xi-doc" . "units.xhtml"))
                (second (element-attributes fine "xinclude-stub")))
         (check "a stub with no updates is as it was"
                '(("hx-get" . "/fragment?doc=units.xhtml&xpointer=s1") ("hx-trigger" . "load")
                  ("hx-swap" . "outerHTML") ("class" . "xinclude-stub"))
                (first (element-attributes (xi:serialize-to-string
                                            (xi:rewrite-to-htmx-file (merge-pathnames "host.xhtml" root)))
                                           "xinclude-stub")))
         (check "every stub's address is one the log watches"
                (xi:include-addresses (dom:parse-file-with-base-uri (merge-pathnames "host.xhtml" root)))
                (loop for stub in (element-attributes fine "xinclude-stub")
                      collect (cons (cdr (assoc "data-xi-doc" stub :test #'string=))
                                    (cdr (assoc "data-xi-pointer" stub :test #'string=)))))
         (commit-cells log `(:replace-value ,+p2-text+ :value "between"))
         (check "a set made before the page connects is told"
                '(("change" 1 (nil)) 1) (told log (stream-query coarse)))
         (check "the fine page's stream brings the edits" '(t nil)
                (mapcar (lambda (page) (and (search "\"changes\":" (stream-text log (stream-query page))) t))
                        (list fine coarse)))
         (check "a page is written as HTML reads it" '(0 t)
                (list (search "<!DOCTYPE html SYSTEM \"about:legacy-compat\">" coarse)
                      (and (search "<script src=\"/live-includes.js\"></script>" coarse) t))))
       (check "no other client" 400 (page "assembly=host.xhtml&client=other"))
       (check "no page outside the root" 403 (page "assembly=../outside.xhtml"))
       (check "the script" '(200 t)
              (destructuring-bind (status headers (body)) (get-response log "/live-includes.js" nil)
                (declare (ignore headers))
                (list status (and (search (format nil "'~a'" xi:*htmx-update-event*) body) t))))
       (check "nothing is written by a request" '(404 404)
              (loop for path in '("/fragment" "/changes")
                    collect (first (funcall (web:make-live-app log)
                                            (list :request-method :post :path-info path :query-string "doc=units.xhtml"
                                                  :headers (make-hash-table))))))))
   :pointers '("s1" nil)))

(defun apply-record (fragment record)
  "RECORD (WEB::EDIT-RECORD's, read) applied to FRAGMENT, a document holding
   what the endpoint answered: what the fine client does, over the engine's own
   edits."
  (flet ((name (json) (mapcar (lambda (m) (get-json json m)) '("prefix" "local" "uri")))
         (attribute (json) (first (dom:attributes
                                   (let ((b (dom:make-piece-builder)))
                                     (dom:pb-start-element b nil "e" "")
                                     (dom:pb-add-attribute b (let ((p (get-json json "prefix"))) (and (plusp (length p)) p))
                                                           (get-json json "local") (get-json json "uri") (get-json json "value"))
                                     (dom:pb-end-element b)
                                     (dom:document-element (dom:piece-builder-root b)))))))
    (let* ((kind (intern (string-upcase (get-json record "kind")) :keyword))
           (node (reduce (lambda (n i) (nth i (dom:child-nodes n))) (get-json record "path")
                         :initial-value (dom:document-element fragment)))
           (on (get-json record "attribute"))
           (target (if on
                       (find-if (lambda (a) (equal (rest (dom::node-name-parts a)) (rest (name on)))) (dom:attributes node))
                       node))
           (attributes (mapcar #'attribute (get-json record "attributes")))
           (content (get-json record "content"))
           (value (get-json record "value")))
      (case kind
        ;; what an editor does beside an edit (internal record of 2026-12-04)
        (:merge-text (dom:merge-text-under target))
        (:declare-namespace (dom:declare-namespace target (get-json value "prefix") (get-json value "uri")))
        (t (apply #'dom:apply-change kind target
                  (append (and (or attributes content)
                               (list :content (or attributes
                                                  (dom:child-nodes (dom:document-element (corpus:parse-text content))))))
                          (and value (list :value (if (stringp value) value (name value))))
                          (and (eq :false (get-json record "merge")) (list :merge nil)))))))))

(defun endpoint-text (log pointer)
  "The live fragment endpoint's fragment for POINTER of units.xhtml, or NIL
   where it answers none."
  (destructuring-bind (status headers (body))
      (get-response log "/fragment" (format nil "doc=units.xhtml~@[&xpointer=~a~]" (and pointer (xi::url-encode pointer))))
    (declare (ignore headers))
    (and (= status 200) body)))

(defun check-receiver (seeds sets)
  "A page over the corpus's runs, through commits and the stream. COARSE: each
   fragment as last fetched, fetched again when an event names it. FINE: each a
   document the event's records are applied to, fetched again only when there
   are none. After every set both hold what the endpoint answers."
  (let ((judged 0) (stale 0) (wrong 0) (applied 0) (fetched 0) (out-of-order 0) (shown nil))
    (loop for seed from 1 to seeds
          do (call-with-root
              (lambda (log root)
                (declare (ignore root))
                (told log "assembly=host.xhtml")
                (let* ((random (corpus:make-random seed))
                       (pointers (mapcar #'second corpus:*pointers*))
                       (last (web:revision-id log 0))
                       (coarse (mapcar (lambda (p) (cons p (endpoint-text log p))) pointers))
                       (fine (mapcar (lambda (c) (cons (car c) (and (cdr c) (corpus:parse-text (cdr c))))) coarse)))
                  (dotimes (s sets)
                    (handler-case
                        (web:commit-changes log "units.xhtml"
                                            (lambda (document edit)
                                              (dotimes (e (1+ (corpus:next-random random 3)))
                                                (apply edit (corpus:random-edit document random)))))
                      ;; a rename no update facility allows: nothing changed
                      (web:source-refused () nil))
                    (multiple-value-bind (events id)
                        (interpret-stream (stream-text log "assembly=host.xhtml&records=yes" last))
                      (unless (string= id (web:revision-id log)) (incf out-of-order))
                      (setf last (if (string= id "") last id))
                      (dolist (event events)
                        (dolist (named (get-json (read-json (second event)) "fragments"))
                          (let* ((pointer (get-json named "xpointer"))
                                 (held (assoc pointer fine :test #'equal))
                                 (records (get-json named "changes")))
                            (setf (cdr (assoc pointer coarse :test #'equal)) (endpoint-text log pointer))
                            (cond (records
                                   (incf applied)
                                   (dolist (record records) (apply-record (cdr held) record)))
                                  (t (incf fetched)
                                     (let ((text (endpoint-text log pointer)))
                                       (setf (cdr held) (and text (corpus:parse-text text))))))))))
                    (loop for pointer in pointers
                          for now = (endpoint-text log pointer)
                          for document = (cdr (assoc pointer fine :test #'equal))
                          do (incf judged)
                             (unless (equal now (cdr (assoc pointer coarse :test #'equal))) (incf stale))
                             (let ((holds (and document (dom:piece-to-xml-string document))))
                               (unless (equal now holds)
                                 (incf wrong)
                                 (unless shown
                                   (setf shown t)
                                   (format t "~&  live-includes receiver: seed ~d set ~d ~s~%    endpoint ~a~%    holds    ~a~%"
                                           seed s pointer now holds)))))))))
          finally (format t "~&  live-includes receiver: ~d fragments judged, ~d named with their edits, ~d to be fetched~%"
                          judged applied fetched))
    (check "receiver: fragments with edits, and to be fetched" '(t t) (list (plusp applied) (plusp fetched)))
    (check "receiver: every stream ends at the log's revision" 0 out-of-order)
    (check "receiver: coarse, no fragment is stale" 0 stale)
    (check "receiver: fine, each holds what the endpoint answers" 0 wrong)))

(defun free-port ()
  "A port nothing listens on now."
  (let ((socket (usocket:socket-listen "127.0.0.1" 0)))
    (unwind-protect (usocket:get-local-port socket)
      (usocket:socket-close socket))))

(defun connect-local (port)
  "A socket connected to PORT: tried for ten seconds, since CLACKUP answers
   before its server listens."
  (loop repeat 200
        do (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
             (handler-case (progn (sb-bsd-sockets:socket-connect socket #(127 0 0 1) port)
                                  (return socket))
               (sb-bsd-sockets:connection-refused-error ()
                 (sb-bsd-sockets:socket-close socket)
                 (sleep 0.05))))
        finally (error "nothing listens on port ~d" port)))

(defun read-ids (port n &optional last-event-id)
  "The first N ids a client of the stream on PORT reads, then it goes; :ENDED
   after the last when the server ended the stream first, :SILENT when it said
   nothing for ten seconds."
  (let ((socket (connect-local port))
        (ids '()))
    (unwind-protect
         (let ((stream (sb-bsd-sockets:socket-make-stream socket :input t :output t :buffering :full :timeout 10
                                                                 :external-format :utf-8 :element-type 'character)))
           (format stream "GET /changes?assembly=host.xhtml HTTP/1.1~c~%Host: 127.0.0.1~c~%~@[Last-Event-ID: ~a~c~%~]~c~%"
                   #\Return #\Return last-event-id #\Return #\Return)
           (finish-output stream)
           (handler-case
               (loop while (< (length ids) n)
                     do (let ((line (read-line stream nil nil)))
                          (cond ((or (null line)
                                     ;; the last chunk, of no bytes
                                     (string= "0" (string-right-trim '(#\Return) line)))
                                 (push :ended ids)
                                 (return))
                                ((eql 0 (search "id: " line))
                                 (push (parse-integer line :start 4 :junk-allowed t) ids)))))
             ;; the read's time-out
             (stream-error () (push :silent ids)))
           (nreverse ids))
      (sb-bsd-sockets:socket-close socket :abort t))))

(defun check-socket ()
  "The stream over a socket: sets from two threads, each client told all of them
   once and in order; a client that went resumed; the log closed."
  (call-with-root
   (lambda (log root)
     (declare (ignore root))
     (let* ((port (free-port))
            ;; the caller has loaded clack-handler-hunchentoot: Clack looks a
            ;; server's handler up by a package nothing the web system depends
            ;; on brings in
            (server (clack:clackup (web:make-live-app log) :server :hunchentoot :port port
                                                           :address "127.0.0.1" :silent t :debug nil)))
       (flet ((writer (text)
                (sb-thread:make-thread
                 (lambda ()
                   (dotimes (i 50) (commit-cells log `(:replace-value ,+p2-text+ :value ,(format nil "~a~d" text i)))))))
              (reader (n &optional last)
                (sb-thread:make-thread (lambda () (read-ids port n last)))))
         (unwind-protect
              (progn
                (told log "assembly=host.xhtml")
                (let ((readers (loop repeat 3 collect (reader 100 (web:revision-id log 0))))
                      (writers (list (writer "a") (writer "b"))))
                  (mapc #'sb-thread:join-thread writers)
                  (check "two writers, three clients: each told every set once, in order"
                         (loop repeat 3 collect (loop for i from 1 to 100 collect i))
                         (mapcar #'sb-thread:join-thread readers)))
                (check "a client that read 40 and went is resumed" (loop for i from 41 to 100 collect i)
                       (read-ids port 60 (web:revision-id log 40)))
                (let ((waiting (reader 2 (web:revision-id log 99))))
                  (sleep 0.2)
                  (web:close-change-log log)
                  (check "a closed log ends its streams" '(100 :ended) (sb-thread:join-thread waiting))))
           (web:close-change-log log)
           (clack:stop server)))))
   :pointers '("s1" "s2")))

(defun answered-items (text)
  "TEXT, a fragment the endpoint answered in its wrapper, as (KIND NAME-OR-STRING)
   for each item in it: an element's local name, another node's string."
  (mapcar (lambda (n)
            (list (dom:node-type n)
                  (if (eq (dom:node-type n) :element) (dom:local-name n) (dom:string-value n))))
          (dom:child-nodes (dom:document-element (corpus:parse-text text)))))

(defparameter +beside-root+ "<!--c--><?p d?><r><a>t</a></r><!--e-->"
  "A document with comments and a processing instruction beside its root element.")

(defun check-top-level ()
  "What an include with no pointer includes, and what a change beside the root
   element tells (decisions of 2026-12-05 and 2026-12-05, internal record of 2026-12-06): XInclude 1.0 §4.2.1, the
   top-level included items are the document's children but a document type
   declaration."
  ;; decision of 2026-12-05: an edit OF a node beside the root element is a :DOCUMENT
  ;; change too; a processing instruction renamed there was told to no include
  ;; of the root element until internal record of 2026-12-06
  (let* ((document (corpus:parse-text (concatenate 'string corpus:+source+ "<?p d?>")))
         (watched (xi:watch-address "units.xhtml" "s1" document))
         (instruction (find :processing-instruction (dom:child-nodes document) :key #'dom:node-type)))
    (check "a section, the processing instruction after the document element renamed" :document
           (xi:include-touched-p watched document
                                 (list (xi:change-effect (dom:apply-change :rename instruction :value '(nil "q" nil)))))))
  (call-with-root
   (lambda (log root)
     (let ((units (merge-pathnames "units.xhtml" root)))
       (check "the endpoint, no pointer, an unchanged answer where nothing is beside the root element"
              (web::serialize-result (list (dom:document-element (corpus:parse-text corpus:+source+))))
              (endpoint-text log nil))
       (write-text units +beside-root+)
       (check "the endpoint, no pointer: the comments and processing instruction beside the root element, in order"
              '((:comment "c") (:processing-instruction "d") (:element "r") (:comment "e"))
              (answered-items (endpoint-text log nil)))
       (check "the endpoint, xpointer(/comment()): the comments beside the root element"
              '((:comment "c") (:comment "e"))
              (answered-items (endpoint-text log "xpointer(/comment())")))
       (check "the editor server's /api/fragment, no pointer, answers as the endpoint"
              (list 200 t)
              (let ((web:*document-root* root) (web::*editor-write-root* nil))
                (destructuring-bind (status headers (body))
                    (funcall (web:make-editor-app)
                             (list :request-method :get :path-info "/api/fragment" :query-string "doc=units.xhtml"
                                   :headers (make-hash-table :test 'equal)))
                  (declare (ignore headers))
                  (list status (and (search (web::json-string (endpoint-text log nil)) body) t)))))
       (write-text units "<!DOCTYPE r><!--c--><r/><?p d?>")
       (check "the endpoint, no pointer, a DOCTYPE: not among the items"
              '(((:comment "c") (:element "r") (:processing-instruction "d")) nil)
              (let ((text (endpoint-text log nil)))
                (list (answered-items text) (search "DOCTYPE" text))))
       (write-text units corpus:+source+)
       (told log "assembly=host.xhtml")
       (write-text units (concatenate 'string corpus:+source+ "<!-- c -->"))
       (check "another hand's comment after the root element: the include with no pointer told"
              t
              (and (web:refresh-document log "units.xhtml")
                   (member nil (third (first (told log "assembly=host.xhtml" (web:revision-id log 0)))))
                   t))
       ;; decision of 2026-12-05: told as an edit beside the root element is (:DOCUMENT)
       (check "another hand's comment after the root element: the include of an element in it told too"
              '("s1")
              (remove nil (third (first (told log "assembly=host.xhtml" (web:revision-id log 0))))))
       (write-text units corpus:+source+)
       (check "another hand's comment taken away again: the include of an element in it told"
              '("s1")
              (and (web:refresh-document log "units.xhtml")
                   (remove nil (third (first (told log "assembly=host.xhtml" (web:revision-id log 1)))))))))
   :pointers '(nil "s1")))

(defun run ()
  "The label live-includes: (values PASS FAIL). An error in one part is a red
   cell of it, and the next parts run."
  (let ((*pass* 0) (*fail* 0))
    (loop for (part . arguments) in '((check-mapping-cells) (check-corpus) (check-stream) (check-containment)
                                      (check-commits) (check-edit-sets) (check-history-view) (check-saves) (check-top-level) (check-refusals) (check-pages) (check-receiver 12 20) (check-socket))
          do (handler-case (apply part arguments)
               (error (c) (check (format nil "~(~a~) runs to its end" part) :ran (princ-to-string c)))))
    (format t "~&  live-includes: ~d pass, ~d fail~%" *pass* *fail*)
    (values *pass* *fail*)))
