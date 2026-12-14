;;;; change-log.lisp — documents edited in sets, and what each set touched
;;;; (internal record of 2026-12-04, decision of 2026-12-03).
;;;;
;;;; A CHANGE-LOG owns the documents under one root that are edited through it.
;;;; COMMIT-CHANGES makes one set of edits of one document, each through
;;;; DOM:APPLY-CHANGE (internal record of 2026-12-03): all of them or none, the file written before
;;;; anyone is told, then one CHANGE-SET with the next revision. It is
;;;; xforms/src/form-feed.lisp's feed for files — consecutive revisions, every
;;;; reader in one order, the sets after R for who asks SINCE R — with three
;;;; things a feed out of process needs:
;;;;   THE WINDOW. The last WINDOW sets are retained. Who asks for what is past
;;;;     them, or for another log's revision, is told to fetch whole
;;;;     (SETS-SINCE).
;;;;   THE TOKEN. A revision is named R-TOKEN (REVISION-ID), TOKEN the log's
;;;;     own: a server started again counts from 0, and a client's R from
;;;;     before would otherwise be answered with other sets' revisions.
;;;;   THE LOCK. One, held by a commit from the first edit to the last reader
;;;;     woken, and by whoever reads a document and the revision it is at.
;;;;
;;;; WHO EDITS. Every editor of the engine's documents edits through
;;;; DOM:APPLY-CHANGE, so a set is what is edited while its function runs,
;;;; whoever asked: the function's own EDIT, an XQuery Update list, a form over
;;;; the document (internal record of 2026-12-04). A DOM:CHANGE-RECORDER is asked before each edit,
;;;; while the target has its address (EDIT-RECORDER).
;;;;
;;;; WHAT A SET TOUCHED is asked for each ASSEMBLY opened: a document whose
;;;; xi:includes are stubs on a page (LIVE-ASSEMBLY). For each include whose
;;;; fragment the set touched (XINCLUDE:INCLUDE-TOUCHED-P) the set keeps its
;;;; address and, when edits inside the fragment are all that changed, the edits
;;;; as RECORDS a receiver applies in place (EDIT-RECORD).
;;;;
;;;; A FILE CHANGED BY ANOTHER HAND is seen at the next commit, or when
;;;; REFRESH-DOCUMENT is called, as the editor server's save calls it
;;;; (START-EDITOR-SERVER's CHANGE-LOG): there are no change records, so each fragment's
;;;; text is compared, before and after.

(in-package #:cl-xml-vocabularies/web)

(define-condition source-refused (error)
  ((name :initarg :name :reader source-refused-name)
   (why :initarg :why :reader source-refused-why))
  (:report (lambda (c stream)
             (format stream "~a cannot be edited live: ~a" (source-refused-name c) (source-refused-why c))))
  (:documentation "A commit that made no change: the document is outside the
   root, or its file could not be written as what it would then hold."))

(defclass live-document ()
  ((name :initarg :name :reader live-name :documentation "Its path from the log's root, as events name it.")
   (path :initarg :path :reader live-path :documentation "Its file's truename.")
   (document :initarg :document :accessor live-root :documentation "Its document, in edit mode.")
   (octets :initarg :octets :accessor live-octets :documentation "Its file as last read or written.")
   (doctype :initarg :doctype :accessor live-doctype-p :documentation "Does that hold a DOCTYPE?"))
  (:documentation "A document a CHANGE-LOG edits."))

(defclass live-assembly ()
  ((name :initarg :name :reader assembly-name)
   (path :initarg :path :reader assembly-path)
   (opened :initarg :opened :reader assembly-opened
           :documentation "The revision it was opened at: no set before it was asked what it touched here.")
   (watches :initform '() :accessor assembly-watches
            :documentation "(LIVE-DOCUMENT . XINCLUDE:WATCHED-INCLUDE) for each include under the root."))
  (:documentation "A document whose includes are told of changes."))

(defclass touched-fragment ()
  ((href :initarg :href :reader touched-href)
   (pointer :initarg :pointer :reader touched-pointer)
   (records :initarg :records :initform nil :reader touched-records
            :documentation "The edits inside it, EDIT-RECORDs in order, when applying them in place gives what the endpoint answers now; NIL when it must be fetched again."))
  (:documentation "One include's fragment a change set touched."))

(defclass change-set ()
  ((revision :initarg :revision :reader set-revision)
   (name :initarg :name :reader set-name :documentation "The document it changed, LIVE-NAME.")
   (touched :initarg :touched :reader set-touched
            :documentation "(LIVE-ASSEMBLY . WHAT) for each assembly it touched: WHAT a list of TOUCHED-FRAGMENTs, or :ASSEMBLY when it changed the assembly's own document.")
   (history :initarg :history :initform nil :reader set-history
            :documentation "The revision of the document's edit history (DOM::DOCUMENT-EDIT-HISTORY) whose set this is: its change records there, in the order made (internal record of 2026-12-06). NIL for a file changed by another hand, which no edit made."))
  (:documentation "One set of edits, applied and written."))

(defclass change-log ()
  ((root :initarg :root :reader log-root :documentation "The directory every name is under, a truename.")
   (token :initarg :token :reader log-token)
   (window :initarg :window :reader log-window :documentation "How many sets are retained.")
   (revision :initform 0 :accessor log-revision)
   (sets :initform '() :accessor log-sets :documentation "The retained CHANGE-SETs, newest first.")
   (documents :initform (make-hash-table :test 'equal) :reader log-documents)
   (assemblies :initform (make-hash-table :test 'equal) :reader log-assemblies)
   (closed :initform nil :accessor log-closed-p)
   (lock :initform (host:make-mutex :name "change-log") :reader log-lock)
   (changed :initform (host:make-waitqueue :name "change-log") :reader log-changed
            :documentation "Broadcast at each set and when the log is closed."))
  (:documentation "The documents edited under one root and the sets of edits
   made of them (the file's head)."))

(defun open-change-log (&key (root *document-root*) (window 1000))
  "A CHANGE-LOG of the documents under ROOT, a directory, retaining the last
   WINDOW change sets."
  (make-instance 'change-log
                 :root (truename root) :window window
                 :token (string-downcase (format nil "~36r" (random (expt 36 8) (make-random-state t))))))

(defun close-change-log (log)
  "End LOG: every stream waiting on it ends."
  (host:with-mutex ((log-lock log))
    (setf (log-closed-p log) t)
    (host:condition-broadcast (log-changed log)))
  nil)

(defun resolve-under-root (log name)
  "The truename of the file NAME names from LOG's root, or NIL when it is
   outside it or no file: the fragment endpoint's own containment
   (SAFE-RESOLVE-DOC-PATH)."
  (let* ((*document-root* (log-root log))
         (path (and name (safe-resolve-doc-path name))))
    (and path (pathname-name path) path)))

(defun parse-live (octets path)
  "OCTETS, the content of the file PATH, as a document in edit mode."
  (let ((document (dom:pd-from-scaffold (dom:parse-xml octets :location path))))
    (setf (dom:base-uri document) (namestring path))
    document))

(defun holds-doctype-p (octets)
  "Do OCTETS hold the characters of a document type declaration's start? Asked
   of a file as it is read; one in a comment answers true as well, and that file
   is then not edited."
  (and (search "<!DOCTYPE" (babel:octets-to-string octets :encoding :utf-8 :errorp nil)) t))

(defun same-octets-p (a b)
  "Are A and B, files' contents, the same? MISMATCH over the type both have:
   EQUALP takes each octet as a number."
  (declare (type (simple-array (unsigned-byte 8) (*)) a b))
  (and (= (length a) (length b)) (not (mismatch a b))))

(defun ensure-live-document (log path)
  "LOG's LIVE-DOCUMENT of the file PATH, a truename under its root: read when
   first asked for."
  (let ((key (namestring path)))
    (or (gethash key (log-documents log))
        (let ((octets (alexandria:read-file-into-byte-vector path)))
          (setf (gethash key (log-documents log))
                (make-instance 'live-document
                               :name (subseq key (length (namestring (log-root log))))
                               :path path :octets octets :doctype (holds-doctype-p octets)
                               :document (parse-live octets path)))))))

(defun assembly-includes (log path)
  "(LIVE-DOCUMENT . WATCHED-INCLUDE) for each include of the document at PATH
   whose href names an XML file under LOG's root. Its stub asks the fragment
   endpoint by that href, so it is read from the root as the endpoint reads it.
   Any other include — outside the root, remote, missing, not XML — is named by
   no event."
  (loop for (href . pointer) in (xinclude:include-addresses (dom:parse-file-with-base-uri path))
        for target = (resolve-under-root log href)
        for live = (and target (handler-case (ensure-live-document log target)
                                 ;; not well-formed, or an external entity
                                 ;; the trust refuses: no fragment either
                                 (error () nil)))
        when live collect (cons live (xinclude:watch-address href pointer (live-root live)))))

(defun open-assembly (log name)
  "LOG's LIVE-ASSEMBLY of the document NAME, or NIL when that is outside the
   root or no file. LOG's lock is held by the caller. From the first call on,
   each change set is asked what it touched here."
  (let ((path (resolve-under-root log name)))
    (when path
      (or (gethash (namestring path) (log-assemblies log))
          (let ((assembly (make-instance 'live-assembly :name name :path path :opened (log-revision log))))
            (setf (assembly-watches assembly) (assembly-includes log path))
            ;; held from now on, so that a change of it by another hand is seen
            (ensure-live-document log path)
            (setf (gethash (namestring path) (log-assemblies log)) assembly))))))

(defun json-object (&rest pairs)
  "A JSON object of PAIRS, a name and its value's JSON text each, those whose
   value is NIL left out."
  (format nil "{~{~a~^,~}}"
          (loop for (name json) on pairs by #'cddr
                when json collect (format nil "~a:~a" (json-string name) json))))

(defun name-json (parts &optional value)
  "PARTS, (PREFIX LOCAL URI), as a JSON object; with VALUE, an attribute."
  (destructuring-bind (prefix local uri) parts
    (json-object "prefix" (json-string prefix) "local" (json-string local) "uri" (json-string uri)
                 "value" (and value (json-string value)))))

(defun content-text (nodes)
  "NODES, an edit's content, as the XML text of one element holding them:
   each declares the namespaces it needs, and text beside text is one node."
  (let ((builder (dom:make-piece-builder)))
    (dom:pb-start-element builder nil "content" "")
    (dolist (node nodes) (dom:pb-append-copy builder node))
    (dom:pb-end-element builder)
    (dom:piece-to-xml-string (dom:piece-builder-root builder))))

(defun edit-record (kind target &key content value (merge t))
  "A function of a path (XINCLUDE:EDIT-PLACES) answering the RECORD of an edit
   there: DOM:CHANGE-RECORDER's arguments as JSON, asked BEFORE the edit, which
   is when TARGET has its name and its place. `kind' is its kind in lower case;
   `path' is the target's, or its owner's with `attribute' its name;
   `attributes' are attributes to write, `content' the XML text of one element
   whose children are the nodes to put in (CONTENT-TEXT); `value' a string, for
   a rename the new name, for a namespace declared its `prefix' and `uri'. A
   receiver applies them in order, each as DOM:APPLY-CHANGE does with its
   defaults: adjacent text merged and empty text dropped at once, an attribute
   already there updated. `merge': false is an edit that leaves the text under
   its parent as it falls, an empty text node kept too, since the paths after it
   count those nodes; `merge-text' then merges what is under its path, once
   (internal record of 2026-12-04)."
  (let* ((on-attribute (eq (dom:node-type target) :attribute))
         (attribute (and on-attribute (name-json (dom::node-name-parts target))))
         (attributes (and content (eq (dom:node-type (first content)) :attribute)
                          (format nil "[~{~a~^,~}]"
                                  (loop for a in content
                                        collect (name-json (dom::node-name-parts a) (dom:string-value a))))))
         (inserts (and (not attributes) (not on-attribute)
                       (not (member kind '(:delete :replace-value :rename :merge-text :declare-namespace)))
                       (json-string (content-text content))))
         (written (ecase kind
                    (:rename (name-json value))
                    (:declare-namespace (json-object "prefix" (json-string (first value)) "uri" (json-string (second value))))
                    (:replace-value (json-string value))
                    ((:insert-before :insert-after :insert-into :insert-into-as-first :insert-into-as-last
                      :insert-attributes :delete :replace-node :replace-element-content :merge-text)
                     nil)))
         ;; an edit of no child, and a string written in no text node, merge nothing
         (unmerged (not (or merge on-attribute (member kind '(:rename :insert-attributes))
                            (and (eq kind :replace-value) (not (eq (dom:node-type target) :text)))))))
    (lambda (path)
      (json-object "kind" (json-string (string-downcase kind))
                   "path" (format nil "[~{~d~^,~}]" path)
                   "attribute" attribute "attributes" attributes
                   "content" inserts "value" written
                   "merge" (and unmerged "false")))))

(defun publish-set (log live touched &optional history)
  "The next revision, a CHANGE-SET of LIVE's document that touched TOUCHED
   (SET-TOUCHED's form) and is HISTORY's set of the document's edit history
   (NIL: no edit's), retained, the oldest past the window dropped, and every
   stream woken. An assembly whose own document it is reads its includes
   again. LOG's lock is held by the caller. Answers the revision."
  (loop for assembly being the hash-values of (log-assemblies log)
        when (equal (assembly-path assembly) (live-path live))
          do (setf touched (acons assembly :assembly (remove assembly touched :key #'car))
                   (assembly-watches assembly) (assembly-includes log (assembly-path assembly))))
  (push (make-instance 'change-set :revision (incf (log-revision log))
                                   :name (live-name live) :touched touched :history history)
        (log-sets log))
  (let ((past (nthcdr (1- (log-window log)) (log-sets log))))
    (when past (setf (cdr past) nil)))
  (host:condition-broadcast (log-changed log))
  (log-revision log))

(defun touched-by (log live judge)
  "SET-TOUCHED's form: for each assembly, the TOUCHED-FRAGMENTs of its includes
   of LIVE's document, JUDGE answering for a WATCHED-INCLUDE whether the set
   touched it and the records of the edits inside it."
  (loop for assembly being the hash-values of (log-assemblies log)
        for fragments = (loop for (document . watched) in (assembly-watches assembly)
                              when (eq document live)
                                append (multiple-value-bind (touched records) (funcall judge watched)
                                         (when touched
                                           (list (make-instance 'touched-fragment
                                                                :href (xinclude:watched-href watched)
                                                                :pointer (xinclude:watched-pointer watched)
                                                                :records records)))))
        when fragments collect (cons assembly fragments)))

(defun nodes-text (nodes)
  "The fragment endpoint's text for NODES, or :NONE where it answers none."
  (cond ((null nodes) :none)
        ((every #'dom:node-p nodes) (serialize-result nodes))
        (t nodes)))

(defun beside-root (document)
  "Each of DOCUMENT's children beside its root element — a comment or processing
   instruction — as its kind, name and string, in order: what a reading compares
   to tell a change there (REREAD-DOCUMENT), whatever the fragments' texts say."
  (loop for node in (dom:child-nodes document)
        unless (eq (dom:node-type node) :element)
          collect (list (dom:node-type node) (dom:local-name node) (dom:string-value node))))

(defun of-root-element-p (nodes document)
  "Is one of NODES DOCUMENT's root element, or in it?"
  (let ((element (dom:document-element document)))
    (and element
         (some (lambda (n)
                 (and (dom:node-p n)
                      (loop for m = n then (dom:parent-node m) while m thereis (eq m element))))
               nodes))))

(defun reread-document (log live)
  "LIVE's file read again when it is not what LOG last read or wrote; the
   revision of the set that tells it, or NIL when it is. With no change records,
   a fragment is touched when its text differs, and is to be fetched again; and
   when the document's children beside its root element differ — a comment or
   processing instruction put, taken or changed there — so is every fragment of
   the root element or in it, as an edit there is told (XINCLUDE:INCLUDE-TOUCHED-P's
   :DOCUMENT; decision of 2026-12-05, internal record of 2026-12-06: until then such a reading told only the
   fragments whose text moved). LOG's lock is held by the caller; a file that
   does not parse changes nothing and is the caller's error."
  (let ((octets (alexandria:read-file-into-byte-vector (live-path live))))
    (unless (same-octets-p octets (live-octets live))
      (let* ((before (parse-live (live-octets live) (live-path live)))
             (after (parse-live octets (live-path live)))
             (beside (not (equal (beside-root before) (beside-root after)))))
        (setf (live-root live) after
              (live-octets live) octets
              (live-doctype-p live) (holds-doctype-p octets))
        (publish-set log live
                     (touched-by log live
                                 (lambda (watched)
                                   (let* ((was (nodes-text (xinclude:rewatch watched before)))
                                          (now (xinclude:rewatch watched after)))
                                     (or (not (equal was (nodes-text now)))
                                         (and beside (of-root-element-p now after)))))))))))

(defun refresh-document (log name &optional write)
  "Tell LOG that the file NAME may have been changed by another hand: the
   revision of the set that tells it, or NIL when it was not, or when nothing
   LOG holds reads it. With WRITE, a function that changes the file, it is
   called under LOG's lock between two such readings, so no set is made beside
   it: what a third hand had put there is told before WRITE takes it away, then
   what WRITE left (internal record of 2026-12-04). A text that is not well-formed is then told by
   no set; the fragment endpoint answers 400 for it, and the next reading of one
   that is tells what differs from the last that was."
  (host:with-mutex ((log-lock log))
    (flet ((reread ()
             (let* ((path (resolve-under-root log name))
                    (live (and path (gethash (namestring path) (log-documents log)))))
               (and live (reread-document log live)))))
      (if write
          (flet ((reread () (handler-case (reread) (dom:scaffold-error () nil))))
            (reread)
            (funcall write)
            (reread))
          (reread)))))

(defun write-live (live)
  "LIVE's document written to its file, once what is to be written reads back:
   the constraints on what may be whose content are an editor's own
   (DOM:APPLY-CHANGE), and one that kept none could leave a file nobody reads."
  (let ((octets (dom:piece-to-xml-octets (live-root live))))
    (handler-case (dom:parse-xml octets :location (live-path live))
      (error (c) (error 'source-refused :name (live-name live)
                                        :why (format nil "the edits leave no well-formed document (~a)" c))))
    (with-open-file (out (live-path live) :direction :output :if-exists :supersede
                                          :element-type '(unsigned-byte 8))
      (write-sequence octets out))
    (setf (live-octets live) octets)))

(defun editable-document (log name)
  "LOG's LIVE-DOCUMENT of NAME as its file is now, to be edited; or
   SOURCE-REFUSED: outside the root, no file, or one with a DOCTYPE, which the
   engine's serialiser does not write back (its entities would be expanded and
   its IDs plain attributes)."
  (let ((path (resolve-under-root log name)))
    (unless path
      (error 'source-refused :name name :why "it is no file under the document root"))
    (let ((live (ensure-live-document log path)))
      (reread-document log live)
      (when (live-doctype-p live)
        (error 'source-refused :name name :why "its DOCTYPE would not be written back"))
      live)))

(defun one-name-twice-p (element)
  "Has ELEMENT two attributes of one name? An update list may leave it so until
   it is done (XQUF 3.0 §8.2.3), and a record's address, a name, is then of
   neither."
  (let ((names (mapcar (lambda (a) (rest (dom::node-name-parts a))) (dom:attributes element))))
    (loop for (name . others) on names thereis (member name others :test #'equal))))

(defun sayable-p (kind target value)
  "Can a record say the edit of KIND, TARGET and VALUE? Not a scope kept from what
   it is under, which no text of a document has; and not an element renamed into
   another default namespace than the one in scope at it: the endpoint's wrapper
   gives a fragment XHTML's, so an element in no namespace declares there what
   it does not in its document."
  (not (or (eq kind :isolate-namespaces)
           (and (eq kind :rename) (eq (dom:node-type target) :element)
                (destructuring-bind (prefix local uri) value
                  (declare (ignore local))
                  (and (string= prefix "")
                       (not (equal uri (or (dom:namespace-uri-for-prefix target "") "")))))))))

(defun edit-recorder (document watches)
  "A DOM:CHANGE-RECORDER of the edits of DOCUMENT, whoever makes them, and of no
   other tree — a copy an expression edits, a node taken out already. Each is
   told as (EFFECT (WATCHED . RECORDS) …): XINCLUDE:CHANGE-EFFECT's answer, NIL
   for what is made beside an edit, whose effect is that edit's; and for each of
   WATCHES whose fragment the edit is in, its records there, or :FETCH when none
   can say it (SAYABLE-P, ONE-NAME-TWICE-P)."
  (make-instance
   'dom:change-recorder
   :before
   (lambda (kind target &rest arguments &key value &allow-other-keys)
     (when (eq (dom:root target) document)
       (let* ((places (loop for watched in watches
                            for paths = (xinclude:edit-places watched kind target)
                            when paths collect (cons watched paths)))
              (record (and places (sayable-p kind target value) (apply #'edit-record kind target arguments)))
              ;; the element whose attributes it edits
              (holder (cond ((eq (dom:node-type target) :attribute) (dom:parent-node target))
                            ((eq kind :insert-attributes) target))))
         (lambda (change)
           (let ((said (and record (not (and holder (one-name-twice-p holder))))))
             (cons (and (not (member kind '(:merge-text :declare-namespace :isolate-namespaces)))
                        (xinclude:change-effect change))
                   (loop for (watched . paths) in places
                         collect (cons watched (if said (mapcar record paths) '(:fetch))))))))))))

(defun told-fragment (watched document told)
  "TOUCHED-BY's JUDGE once the edits TOLD, an EDIT-RECORDER's, newest first, are
   made of DOCUMENT: whether they touched WATCHED's fragment, and the records of
   those inside it when they are all that changed and each can be said."
  (let* ((effects (remove nil (mapcar #'car told)))
         (how (xinclude:include-touched-p watched document effects))
         (records (and (eq how :inside)
                       (loop for (nil . fragments) in (reverse told)
                             append (cdr (assoc watched fragments :test #'eq))))))
    (values how (and (not (member :fetch records)) records))))

(defun commit-changes (log name function)
  "One set of edits of the document NAME, and the revision it is. FUNCTION is
   called with the document and a function EDIT, which makes one edit now and
   answers its DOM:CHANGE: (EDIT KIND TARGET &key CONTENT VALUE), with
   DOM:APPLY-CHANGE's arguments and its defaults. An edit any other editor makes
   of the document while FUNCTION runs is one of the set as well, since all are
   made by DOM:APPLY-CHANGE: an XQuery Update list whose targets are the
   document's nodes, and the actions of a form whose instance data it is
   (internal record of 2026-12-04). The file is written, then the set published. Any way out of
   FUNCTION but its return, and a document that would not be written
   (SOURCE-REFUSED), leaves the document and the file as they were and publishes
   nothing; so does a set of no edits, which answers NIL. FUNCTION runs under
   LOG's lock, so it calls nothing else of LOG's. The document is another object
   once another hand has changed the file (REREAD-DOCUMENT): what keeps its
   nodes from one set to the next, as a form does, asks that it is the same."
  (host:with-mutex ((log-lock log))
    (let* ((live (editable-document log name))
           (document (live-root live))
           (watches (loop for assembly being the hash-values of (log-assemblies log)
                          append (loop for (of . watched) in (assembly-watches assembly)
                                       when (eq of live) collect watched)))
           (recorder (edit-recorder document watches))
           (pd (dom::pn-document document))
           (before (getf (first (dom::document-edit-history pd)) :revision)))
      ;; one edit set (internal record of 2026-12-06, decision of 2026-12-05): any way out of it but its
      ;; return rolls the edits back by the journal, a refused write included;
      ;; an XQuery Update list inside it is a savepoint of it. Until internal record of 2026-12-06
      ;; a whole-document copy (DOM::PD-CHECKPOINT) restored by DOM::PD-RESTORE.
      (dom::with-edit-set (:documents (list pd) :label (list :change-log (live-name live)))
        (let ((dom:*change-recorder* recorder))
          (funcall function document #'dom:apply-change))
        (when (dom:recorder-told recorder) (write-live live)))
      ;; a VIEW of the edit history (internal record of 2026-12-06, decision of 2026-12-05): what the
      ;; recorder was told is what the set kept, a savepoint rolled back inside
      ;; it told of none (CALL-WITH-EDIT-SET); the change set names the
      ;; history's set, the newest, which is all a reader since R needs of it
      (when (dom:recorder-told recorder)
        (let ((kept (getf (first (dom::document-edit-history pd)) :revision)))
          (publish-set log live
                       (touched-by log live
                                   (lambda (watched)
                                     (told-fragment watched document (dom:recorder-told recorder))))
                       (and kept (not (eql kept before)) kept)))))))

(defun revision-id (log &optional (revision (log-revision log)))
  "REVISION as LOG names it to a client, R-TOKEN."
  (format nil "~d-~a" revision (log-token log)))

(defun named-revision (log id)
  "The revision ID names, a REVISION-ID of LOG's; :UNKNOWN for another log's,
   or any other string; NIL for NIL or none."
  (when (and id (plusp (length id)))
    (let ((dash (position #\- id)))
      (or (and dash (plusp dash) (every #'digit-char-p (subseq id 0 dash))
               (string= (subseq id (1+ dash)) (log-token log))
               (parse-integer id :end dash))
          :unknown))))

(defun sets-since (log assembly since)
  "The CHANGE-SETs after SINCE, a revision, oldest first, each asked what it
   touched in ASSEMBLY; or why they cannot be told, and everything is to be
   fetched again: :GAP when SINCE is none of LOG's revisions, is past the window
   or is before ASSEMBLY was opened, :ASSEMBLY when one changed ASSEMBLY's own
   document. LOG's lock is held by the caller."
  (let ((sets (and (integerp since)
                   (loop for set in (log-sets log)
                         while (> (set-revision set) since) collect set))))
    (cond ((not (and (integerp since)
                     (<= (assembly-opened assembly) since (log-revision log))
                     (= (length sets) (- (log-revision log) since))))
           :gap)
          ((some (lambda (set) (eq :assembly (cdr (assoc assembly (set-touched set))))) sets)
           :assembly)
          (t (reverse sets)))))
