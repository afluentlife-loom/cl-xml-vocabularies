;;;; tools/event-store.lisp — AN APPEND-ONLY XML EVENT STORE (internal record of 2026-12-17 S1-S5).
;;;;
;;;; THE FILE. DIR/NAME.xent is a sequence of <event> elements (data/events.rnc),
;;;; one per line, with no document element: an external parsed entity, never
;;;; closed, so it is never rewritten. An append is ONE event, validated ALONE
;;;; against the grammar, written with one write and fsync'd: its cost does not
;;;; depend on the file's size. A line with no line feed at its end is a TORN
;;;; tail (a writer died mid-write, or is writing now): readers stop before it;
;;;; the next writer, holding the lock, truncates it away. DIR/NAME.000001.xent
;;;; ... are earlier SEGMENTS, renamed out of the way by ROTATE; sequence
;;;; numbers run on across them.
;;;;
;;;; THE GUARANTEES (S2), an event store's conventional ones. Every event has a
;;;; store-wide SEQ and a VERSION within its STREAM (a worker, a landing). An
;;;; append names the version it expects the stream to be at (or :ANY, or
;;;; :NO-STREAM) and is REFUSED (:CONFLICT) when another writer got there
;;;; first: optimistic concurrency, the lock held only for the one append (read
;;;; what others appended since, check, write, fsync), never across appends.
;;;; An append's idempotency KEY makes a retry a no-op (:DUPLICATE, the first
;;;; append's seq), within the stream's latest +KEY-WINDOW+ keys. Each event
;;;; carries its type's SCHEMA version; DEFINE-UPCASTER registers the step from
;;;; one version to the next, and reads apply them, so old events are read in
;;;; the current shape and never rewritten. Several processes on one host:
;;;; the lock is lockf(3) on DIR/NAME.lock. One store object per thread.
;;;;
;;;; CHECKPOINTS AND FOLLOWING (S3). DIR/NAME.checkpoint.xml holds the index
;;;; (seq, where reading resumes, each stream's version and keys) and
;;;; projections' states at their seqs: OPEN-STORE reads only what came after
;;;; it, PROJECT starts from a projection's snapshot. FOLLOW delivers each new
;;;; event exactly once, in order, as it is appended, across rotations: it
;;;; trusts sequence numbers, not files.
;;;;
;;;; VIEWS BY URI (S4). events:/DIR/NAME is the store as a well-formed
;;;; document (<events> around the complete events, the torn tail left out);
;;;; ?upto=SEQ names an immutable cut; ?projection=P a projection's view;
;;;; ?checkpoint the checkpoint. A view is a FILE this writes, line by line
;;;; (memory: one event), so the engine's streaming reader can read it as it
;;;; reads any file; a cut's file is kept, the same bytes every time
;;;; (DIR/NAME.views/). REGISTER-EVENTS-SCHEME makes doc(), XInclude and
;;;; streamed xsl:source-document resolve it.
;;;;
;;;; PROJECTIONS (S5) are folds: PROJECTION-STEP over the events one at a
;;;; time, the state the size of the streams, not the log. LIFECYCLE is the
;;;; one the worker machine reads: where every stream is (an event's `to'
;;;; field moves it), how long each state has held each stream (lead time per
;;;; stage), and which non-final state holds the oldest wait (the constraint).
;;;;
;;;;   sbcl --load tools/event-store.lisp --eval '(event-store:main)' \
;;;;        --end-toplevel-options COMMAND ARGS...
;;;;
;;;;   append DIR NAME STREAM TYPE EXPECTED [k=V ...] [:key=K] [:by=W]
;;;;                                       EVENT-STORE APPENDED|DUPLICATE|CONFLICT|INVALID ...
;;;;   view   DIR NAME [UPTO]              the view's path (written)
;;;;   project DIR NAME [UPTO]             EVENT-STORE PROJECTION ... (lifecycle)
;;;;   checkpoint DIR NAME                 EVENT-STORE CHECKPOINT seq ...
;;;;   rotate DIR NAME                     EVENT-STORE ROTATED segment ...
;;;;   check                               the cells (H1-H5); EVENT-STORE CHECK pass N fail M

(eval-when (:compile-toplevel :load-toplevel :execute)
  (load (merge-pathnames "load-without-reload.lisp" #.(or *compile-file-truename* *load-truename*))))

(handler-bind ((warning #'muffle-warning))
  (load-without-reload:load-without-reload "cl-xml-vocabularies")
  (load-without-reload:load-without-reload "cl-xml-vocabularies/relaxng"))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix))

(defpackage #:event-store
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom)
                    (#:rng #:cl-xml-vocabularies/relaxng)
                    (#:fn #:cl-xml-vocabularies/fn))
  (:export #:+namespace+ #:event #:event-seq #:event-at #:event-stream #:event-version #:event-type
           #:event-schema #:event-key #:event-by #:event-reconstructed-p #:event-fields #:event-field
           #:event-offset #:event-store #:open-store #:store-seq #:store-directory #:store-name
           #:stream-version #:append-event #:map-events #:read-events #:rotate #:follow
           #:write-checkpoint #:define-upcaster #:projection #:projection-name #:projection-initial
           #:projection-step #:projection-xml #:projection-restore #:project #:lifecycle
           #:lifecycle-where #:lifecycle-constraint #:lifecycle-lead-times #:lifecycle-history
           #:view-path #:view-uri #:register-events-scheme #:parse-time #:format-time #:main #:check
           #:live-path #:segment-path #:checkpoint-path #:store-corrupt #:*events-grammar-path*))

(in-package #:event-store)

(defparameter +namespace+ "urn:cl-xml-vocabularies:events"
  "The store's namespace (data/events.rnc).")

(defparameter *root*
  (uiop:pathname-parent-directory-pathname (uiop:pathname-directory-pathname *load-truename*))
  "The tree this file was loaded from: the grammar is read from it.")

(defparameter *events-grammar-path* "data/events.rnc"
  "The store's grammar, from the tree's root.")

(defparameter +key-window+ 64
  "How many of a stream's latest idempotency keys an append is checked against.")

(define-condition store-corrupt (error)
  ((store :initarg :store :reader store-corrupt-store)
   (why :initarg :why :reader store-corrupt-why))
  (:report (lambda (c s) (format s "event store ~a is corrupt: ~a"
                                 (store-name (store-corrupt-store c)) (store-corrupt-why c))))
  (:documentation "A complete line that is not the next event: never repaired silently."))

;;; ---- events ------------------------------------------------------------------

(defclass event ()
  ((seq :initarg :seq :reader event-seq)
   (at :initarg :at :reader event-at :documentation "xsd:dateTime, UTC")
   (stream :initarg :stream :reader event-stream)
   (version :initarg :version :reader event-version)
   (type :initarg :type :reader event-type)
   (schema :initarg :schema :initform 1 :reader event-schema)
   (key :initarg :key :initform nil :reader event-key)
   (by :initarg :by :initform nil :reader event-by)
   (reconstructed :initarg :reconstructed :initform nil :reader event-reconstructed-p)
   (fields :initarg :fields :initform '() :accessor event-fields :documentation "((NAME . VALUE) ...) in order")
   (offset :initarg :offset :initform nil :reader event-offset :documentation "its line's byte offset in its segment"))
  (:documentation "One event of a store (data/events.rnc's `event')."))

(defmethod print-object ((e event) stream)
  (print-unreadable-object (e stream :type t)
    (format stream "~d ~a v~d ~a" (event-seq e) (event-stream e) (event-version e) (event-type e))))

(defun event-field (event name)
  "The value of EVENT's field NAME, or NIL."
  (cdr (assoc name (event-fields event) :test #'string=)))

(defun parse-time (text)
  "The universal time of TEXT, an xsd:dateTime in UTC (YYYY-MM-DDTHH:MM:SS,
   any fraction and the Z ignored); NIL when it is not one."
  (handler-case
      (encode-universal-time (parse-integer text :start 17 :end 19) (parse-integer text :start 14 :end 16)
                             (parse-integer text :start 11 :end 13) (parse-integer text :start 8 :end 10)
                             (parse-integer text :start 5 :end 7) (parse-integer text :start 0 :end 4) 0)
    (error () nil)))

(defun format-time (universal-time)
  "UNIVERSAL-TIME as an xsd:dateTime in UTC: YYYY-MM-DDTHH:MM:SSZ."
  (multiple-value-bind (s mi h d mo y) (decode-universal-time universal-time 0)
    (format nil "~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0dZ" y mo d h mi s)))

(defun escape (text)
  "TEXT for an attribute value or element content on ONE line: & < > \" and
   the line ends and tab as character references."
  (with-output-to-string (o)
    (loop for c across text
          do (case c
               (#\& (write-string "&amp;" o)) (#\< (write-string "&lt;" o)) (#\> (write-string "&gt;" o))
               (#\" (write-string "&quot;" o)) (#\Newline (write-string "&#10;" o))
               (#\Return (write-string "&#13;" o)) (#\Tab (write-string "&#9;" o))
               (t (write-char c o))))))

(defun render-event (event)
  "EVENT as its line (no line feed): the namespace declared on it, so the line
   is an element on its own."
  (with-output-to-string (o)
    (format o "<event xmlns=\"~a\" seq=\"~d\" at=\"~a\" stream=\"~a\" version=\"~d\" type=\"~a\" schema=\"~d\""
            +namespace+ (event-seq event) (escape (event-at event)) (escape (event-stream event))
            (event-version event) (escape (event-type event)) (event-schema event))
    (when (event-key event) (format o " key=\"~a\"" (escape (event-key event))))
    (when (event-by event) (format o " by=\"~a\"" (escape (event-by event))))
    (when (event-reconstructed-p event) (write-string " reconstructed=\"true\"" o))
    (write-char #\> o)
    (loop for (k . v) in (event-fields event)
          do (format o "<d k=\"~a\">~a</d>" (escape k) (escape (princ-to-string v))))
    (write-string "</event>" o)))

(defun attr (node name)
  "The value of NODE's unqualified attribute NAME, or NIL."
  (loop for a in (nav:attributes node)
        when (and (member (nav:namespace-uri a) '(nil "") :test #'equal)
                  (string= (nav:local-name a) name))
          return (nav:string-value a)))

(defun element-children (node name)
  "NODE's element children in the store's namespace named NAME."
  (remove-if-not (lambda (c)
                   (and (eq (nav:node-type c) :element)
                        (equal (nav:namespace-uri c) +namespace+)
                        (string= (nav:local-name c) name)))
                 (nav:child-nodes node)))

(defun element-event (root &optional offset)
  "The EVENT ROOT, a parsed <event> element, is."
  (unless (and (equal (nav:namespace-uri root) +namespace+) (string= (nav:local-name root) "event"))
    (error "not an event: ~a" (nav:local-name root)))
  (make-instance 'event
                 :seq (parse-integer (attr root "seq")) :at (attr root "at") :stream (attr root "stream")
                 :version (parse-integer (attr root "version")) :type (attr root "type")
                 :schema (parse-integer (attr root "schema")) :key (attr root "key") :by (attr root "by")
                 :reconstructed (equal (attr root "reconstructed") "true") :offset offset
                 :fields (loop for d in (element-children root "d")
                               collect (cons (attr d "k") (nav:string-value d)))))

(defun parse-event (line &optional offset)
  "The EVENT LINE, one line of a store, holds."
  (element-event (nav:document-element (nav:parse-xml line)) offset))

;;; ---- upcasting (S2) ------------------------------------------------------------

(defvar *upcasters* (make-hash-table :test 'equal)
  "(TYPE . SCHEMA) -> a function of an event of that type at that schema
   version returning it at SCHEMA + 1.")

(defun define-upcaster (type from function)
  "Register FUNCTION as the step of TYPE's events from schema version FROM to
   FROM + 1: a function of the event returning the new fields (an alist); the
   event read is then those fields at FROM + 1. Returns FUNCTION."
  (setf (gethash (cons type from) *upcasters*) function))

(defun upcast (event)
  "EVENT in its type's current schema: every registered step from its
   version applied in turn. The stored line is never rewritten."
  (loop for step = (gethash (cons (event-type event) (event-schema event)) *upcasters*)
        while step
        do (setf event (make-instance 'event :seq (event-seq event) :at (event-at event)
                                             :stream (event-stream event) :version (event-version event)
                                             :type (event-type event) :schema (1+ (event-schema event))
                                             :key (event-key event) :by (event-by event)
                                             :reconstructed (event-reconstructed-p event)
                                             :offset (event-offset event)
                                             :fields (funcall step event))))
  event)

;;; ---- the store ----------------------------------------------------------------

(defclass event-store ()
  ((directory :initarg :directory :reader store-directory)
   (name :initarg :name :reader store-name)
   (seq :initform 0 :accessor store-seq :documentation "the last seq read")
   (segment :initform 1 :accessor store-segment
            :documentation "the segment reading resumes in: the live file until it is rotated to this number")
   (offset :initform 0 :accessor store-offset :documentation "bytes of that segment read: a line's end")
   (versions :initform (make-hash-table :test 'equal) :reader store-versions)
   (recent :initform (make-hash-table :test 'equal) :reader store-recent
           :documentation "stream -> ((KEY SEQ VERSION) ...), newest first, at most +KEY-WINDOW+")
   (grammar :initform nil :accessor store-grammar))
  (:documentation "An open event store: DIR/NAME's files and what has been read of them."))

(defmethod print-object ((s event-store) stream)
  (print-unreadable-object (s stream :type t)
    (format stream "~a at ~d" (store-name s) (store-seq s))))

(defun store-file (store suffix)
  (merge-pathnames (format nil "~a~a" (store-name store) suffix) (store-directory store)))

(defun live-path (store) (store-file store ".xent"))
(defun segment-path (store k) (store-file store (format nil ".~6,'0d.xent" k)))
(defun lock-path (store) (store-file store ".lock"))
(defun checkpoint-path (store) (store-file store ".checkpoint.xml"))
(defun views-directory (store) (uiop:ensure-directory-pathname (store-file store ".views")))

(defun segment-file (store k)
  "The file segment K is in now: its rotated file when it has been rotated,
   else the live file (K the live one's number until it is rotated)."
  (let ((rotated (segment-path store k)))
    (if (probe-file rotated) rotated (live-path store))))

(defun stream-version (store stream)
  "STREAM's version as far as STORE has read: 0 for a stream with no event."
  (gethash stream (store-versions store) 0))

(defun utf8-length (string)
  "The octets of STRING in UTF-8."
  (loop for c across string
        sum (let ((code (char-code c)))
              (cond ((< code #x80) 1) ((< code #x800) 2) ((< code #x10000) 3) (t 4)))))

(defun map-complete-lines (function path start)
  "FUNCTION of (LINE OFFSET) for each COMPLETE line of PATH from byte START —
   one ending in a line feed; a last line without one, a torn or unfinished
   tail, is not given. Memory: one line. Returns the byte offset after the
   last complete line (START when PATH does not exist)."
  (with-open-file (in path :external-format '(:utf-8 :replacement #\?) :if-does-not-exist nil)
    (if (null in)
        start
        (progn
          (file-position in start)
          (let ((offset start))
            (loop (multiple-value-bind (line missing) (read-line in nil nil)
                    (when (or (null line) missing) (return offset))
                    (funcall function line offset)
                    (incf offset (1+ (utf8-length line))))))))))

(defun index-event (store event)
  "EVENT, the next one read, into STORE's index; a sequence or version out
   of step is STORE-CORRUPT."
  (let ((stream (event-stream event)))
    (unless (= (event-seq event) (1+ (store-seq store)))
      (error 'store-corrupt :store store :why (format nil "seq ~d after ~d" (event-seq event) (store-seq store))))
    (unless (= (event-version event) (1+ (stream-version store stream)))
      (error 'store-corrupt :store store
                            :why (format nil "stream ~a version ~d after ~d (seq ~d)" stream (event-version event)
                                         (stream-version store stream) (event-seq event))))
    (setf (store-seq store) (event-seq event)
          (gethash stream (store-versions store)) (event-version event))
    (when (event-key event)
      (let ((keys (cons (list (event-key event) (event-seq event) (event-version event))
                        (gethash stream (store-recent store)))))
        (when (> (length keys) +key-window+) (setf keys (subseq keys 0 +key-window+)))
        (setf (gethash stream (store-recent store)) keys)))))

(defun catch-up (store)
  "Read what was appended since STORE last read — the rest of its segment,
   any segment rotated since, then the live file — into its index. O(what
   is new)."
  (flet ((index-line (line offset) (index-event store (parse-event line offset))))
    (loop
      (let* ((k (store-segment store))
             (rotated (probe-file (segment-path store k)))
             (end (map-complete-lines #'index-line (or rotated (live-path store)) (store-offset store))))
        (setf (store-offset store) end)
        (if (and rotated (probe-file (segment-path store k)))
            (setf (store-segment store) (1+ k) (store-offset store) 0)
            (return store))))))

(defun posix-only (what)
  "The store's refusal on a host whose SBCL lacks WHAT, a POSIX call the
   store's durability or its lock rests on. SBCL for Windows builds none of
   truncate(2), lockf(3) and fsync(2) (the census's :platform-absent), so on
   Windows their names are not read — this file reads there — and the store
   refuses by name when it would call one (internal record of 2026-12-19 F4, internal record of 2026-12-19 S2)."
  (error "event-store: ~a is POSIX-only and SBCL for Windows does not build it; the store's lock and durability rest on it" what))

(defun repair-tail (store)
  "Under the lock, after CATCH-UP: the live file's bytes past its last
   complete line — a torn tail — truncated away. Returns the bytes removed."
  (let* ((path (live-path store))
         (length (with-open-file (in path :element-type '(unsigned-byte 8) :if-does-not-exist nil)
                   (and in (file-length in)))))
    (if (and length (> length (store-offset store)))
        (progn #-win32 (sb-posix:truncate (namestring path) (store-offset store))
               #+win32 (posix-only "truncate(2)")
               (- length (store-offset store)))
        0)))

(defun call-with-store-lock (store function)
  "FUNCTION called holding STORE's lock: lockf(3) on DIR/NAME.lock, released
   when its descriptor is closed, whatever happens."
  #+win32 (posix-only "lockf(3)")
  (let ((path (lock-path store)))
    (ensure-directories-exist path)
    (let ((fd (sb-posix:open (namestring path) (logior sb-posix:o-rdwr sb-posix:o-creat) #o644)))
      (unwind-protect
           (progn #-win32 (sb-posix:lockf fd sb-posix:f-lock 0)
                  (funcall function))
        (sb-posix:close fd)))))

(defmacro with-store-lock ((store) &body body)
  "BODY holding STORE's lock (CALL-WITH-STORE-LOCK)."
  `(call-with-store-lock ,store (lambda () ,@body)))

(defun write-durably (path line)
  "LINE and a line feed appended to PATH in one write, then fsync'd."
  #+win32 (posix-only "fsync(2)")
  (with-open-file (o path :direction :output :if-exists :append :if-does-not-exist :create
                          :external-format :utf-8)
    (write-string line o)
    (write-char #\Newline o)
    (finish-output o)
    #-win32 (sb-posix:fsync (sb-sys:fd-stream-fd o))))

(defun store-grammar* (store)
  "The grammar events are validated against, compiled once per store."
  (or (store-grammar store)
      (setf (store-grammar store)
            ;; the compact-syntax compiler is not exported; landing-machine and
            ;; scxml/test/golden.lisp reach it the same way
            (rng::compile-compact (uiop:read-file-string (merge-pathnames *events-grammar-path* *root*))))))

(defun event-invalid (store line)
  "NIL when LINE is one event valid on its own against data/events.rnc;
   else why."
  (handler-case
      (multiple-value-bind (ok failure)
          (rng:validate (store-grammar* store) (nav:document-element (nav:parse-xml line)))
        (if ok nil (or (getf failure :message) "invalid")))
    (error (e) (format nil "unreadable: ~a" e))))

(defun open-store (directory name &key (checkpoint t))
  "The store DIRECTORY/NAME, read: from its checkpoint (when CHECKPOINT and
   it has one) and then what came after it. Nothing is written. A relative
   DIRECTORY is merged with the process's working directory here, once: CL's
   RENAME-FILE merges a relative new name with the OLD file's directory, so a
   relative store renamed its checkpoint and segments to DIR/DIR/... (internal record of 2026-12-19
   S3 met it in landing-machine; internal record of 2026-12-19 S2 fixes it for every caller)."
  (let* ((dir (uiop:ensure-directory-pathname directory))
         (store (make-instance 'event-store
                               :directory (if (uiop:absolute-pathname-p dir)
                                              dir
                                              (merge-pathnames dir (uiop:getcwd)))
                               :name name)))
    (when checkpoint (load-checkpoint store))
    (catch-up store)))

(defun append-event (store stream type &key (expected-version :any) fields key by at (schema 1) reconstructed)
  "Append an event of TYPE to STREAM with FIELDS ((NAME . VALUE) ...): under
   the lock, what others appended is read first and a torn tail removed; then
   a KEY already among the stream's latest is a retry (:DUPLICATE, nothing
   written); EXPECTED-VERSION (:ANY, :NO-STREAM, or the version the caller
   last read) not the stream's is a lost race (:CONFLICT, nothing written);
   an event the grammar refuses is :INVALID. Else one line written and
   fsync'd: :APPENDED. (values STATUS SEQ VERSION DETAIL): SEQ and VERSION
   the event's (for :DUPLICATE the first append's), for :CONFLICT VERSION the
   stream's actual version, DETAIL an :INVALID's why."
  (check-type expected-version (or (member :any :no-stream) (integer 0)))
  (with-store-lock (store)
    (catch-up store)
    (repair-tail store)
    (let ((current (stream-version store stream)))
      (when key
        (let ((hit (find key (gethash stream (store-recent store)) :key #'first :test #'string=)))
          (when hit (return-from append-event (values :duplicate (second hit) (third hit))))))
      (unless (case expected-version (:any t) (:no-stream (zerop current)) (t (= expected-version current)))
        (return-from append-event (values :conflict nil current)))
      (let* ((event (make-instance 'event :seq (1+ (store-seq store)) :at (or at (format-time (get-universal-time)))
                                          :stream stream :version (1+ current) :type type :schema schema
                                          :key key :by by :reconstructed reconstructed :fields fields
                                          :offset (store-offset store)))
             (line (render-event event))
             (why (event-invalid store line)))
        (when why (return-from append-event (values :invalid nil current why)))
        (write-durably (live-path store) line)
        (index-event store event)
        (incf (store-offset store) (1+ (utf8-length line)))
        (values :appended (event-seq event) (event-version event))))))

(defvar *segment* nil
  "While MAP-EVENTS calls its function: the segment number the event was
   read from. *LINE-END* (below) is the byte after its line there: together,
   where a read resumes after it.")

(defvar *line-end* nil
  "While MAP-EVENTS calls its function: the byte after the event's line in *SEGMENT*.")

(defun map-events (function store &key (after 0) upto (upcast t) (from-segment 1) (from-offset 0))
  "FUNCTION on each event of STORE with AFTER < seq <= UPTO, in order, read
   from disk one line at a time (memory: one event), upcast unless UPCAST is
   NIL; FROM-SEGMENT and FROM-OFFSET start the read there (a checkpoint's
   position) instead of at the first segment. A segment rotated while it is
   read is read on to its end. Returns the last seq given."
  (let ((last after))
    (block read
      (flet ((visit (line offset)
               (let ((e (parse-event line offset)))
                 (when (and upto (> (event-seq e) upto)) (return-from read))
                 (when (> (event-seq e) after)
                   (let ((*line-end* (+ offset 1 (utf8-length line))))
                     (funcall function (if upcast (upcast e) e)))
                   (setf last (event-seq e))))))
        (loop with k = from-segment and offset = from-offset
              do (let* ((rotated (probe-file (segment-path store k)))
                        (end (let ((*segment* k))
                               (map-complete-lines #'visit (or rotated (live-path store)) offset))))
                   (cond (rotated (incf k) (setf offset 0))
                         ;; the live file, rotated while it was read: read its rest as segment K
                         ((probe-file (segment-path store k)) (setf offset end))
                         (t (return)))))))
    last))

(defun read-events (store &rest keys &key after upto upcast)
  "MAP-EVENTS' events as a list — for a small store or a short range only."
  (declare (ignore after upto upcast))
  (let ((events '()))
    (apply #'map-events (lambda (e) (push e events)) store keys)
    (nreverse events)))

(defun rotate (store)
  "Rename the live file to the next segment's (DIR/NAME.00000K.xent), under
   the lock, after removing a torn tail: appends go on in a new live file,
   sequence numbers running on. Returns K."
  (with-store-lock (store)
    (catch-up store)
    (repair-tail store)
    (let ((k (store-segment store)))
      (when (probe-file (live-path store))
        (rename-file (live-path store) (segment-path store k))
        (setf (store-segment store) (1+ k) (store-offset store) 0))
      k)))

(defun follow (function store &key (after 0) (poll 0.02) (idle-timeout 5) stop)
  "FUNCTION on each event of STORE with seq > AFTER, exactly once and in
   order, as it is appended — across rotations — until STOP (a function of
   the event just given) answers true, or IDLE-TIMEOUT seconds pass with
   nothing new. Positions are found by sequence number: a segment is read to
   its end before the next, and the live file that was rotated while it was
   read is read on as its segment. Returns the last seq given."
  (let ((last after) (k 1) (offset 0) (idle 0))
    (loop
      (let* ((rotated (probe-file (segment-path store k)))
             (got nil))
        (setf offset
              (map-complete-lines
               (lambda (line off)
                 (let ((e (parse-event line off)))
                   (cond ((<= (event-seq e) last))
                         ((= (event-seq e) (1+ last))
                          (funcall function (upcast e))
                          (setf last (event-seq e) got t)
                          (when (and stop (funcall stop e)) (return-from follow last)))
                         (t (error 'store-corrupt :store store
                                                  :why (format nil "follow: seq ~d after ~d" (event-seq e) last))))))
               (or rotated (live-path store)) offset))
        (cond (rotated (incf k) (setf offset 0))
              ((probe-file (segment-path store k)))   ; rotated under us: read it on from OFFSET
              (got (setf idle 0))
              (t (sleep poll)
                 (incf idle poll)
                 (when (>= idle idle-timeout) (return last))))))))

;;; ---- checkpoints (S3) ----------------------------------------------------------

(defun write-checkpoint (store &key projections)
  "DIR/NAME.checkpoint.xml: STORE's index at its seq (caught up under the
   lock) and PROJECTIONS' states, each (PROJECTION STATE SEQ SEGMENT OFFSET),
   written to a temporary file and renamed over the old. Returns the seq."
  (with-store-lock (store)
    (catch-up store)
    (let ((text (with-output-to-string (o)
                  (format o "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%<checkpoint xmlns=\"~a\" store=\"~a\" seq=\"~d\" segment=\"~d\" offset=\"~d\" at=\"~a\">~%"
                          +namespace+ (escape (store-name store)) (store-seq store) (store-segment store)
                          (store-offset store) (format-time (get-universal-time)))
                  (let ((streams (sort (loop for s being the hash-keys of (store-versions store) collect s) #'string<)))
                    (dolist (s streams)
                      (format o "  <stream id=\"~a\" version=\"~d\">" (escape s) (stream-version store s))
                      (loop for (k seq v) in (gethash s (store-recent store))
                            do (format o "<key k=\"~a\" seq=\"~d\" version=\"~d\"/>" (escape k) seq v))
                      (format o "</stream>~%")))
                  (loop for (p state seq segment offset) in projections
                        do (format o "  <projection name=\"~a\" seq=\"~d\" segment=\"~d\" offset=\"~d\">"
                                   (projection-name p) seq segment offset)
                           (projection-xml p state o)
                           (format o "</projection>~%"))
                  (format o "</checkpoint>~%")))
          (tmp (store-file store (format nil ".checkpoint.~d.tmp" (random 1000000000 (make-random-state t))))))
      (with-open-file (o tmp :direction :output :if-exists :supersede :external-format :utf-8)
        (write-string text o)
        (finish-output o)
        #-win32 (sb-posix:fsync (sb-sys:fd-stream-fd o))
        #+win32 (posix-only "fsync(2)"))
      (rename-file tmp (checkpoint-path store))
      (store-seq store))))

(defun checkpoint-element (store)
  "STORE's checkpoint, parsed, or NIL."
  (let ((path (checkpoint-path store)))
    (and (probe-file path)
         (nav:document-element (nav:parse-xml (uiop:read-file-string path :external-format :utf-8))))))

(defun load-checkpoint (store)
  "STORE's index set from its checkpoint, when it has one. Returns its seq or NIL."
  (let ((root (checkpoint-element store)))
    (when root
      (setf (store-seq store) (parse-integer (attr root "seq"))
            (store-segment store) (parse-integer (attr root "segment"))
            (store-offset store) (parse-integer (attr root "offset")))
      (dolist (s (element-children root "stream"))
        (let ((id (attr s "id")))
          (setf (gethash id (store-versions store)) (parse-integer (attr s "version"))
                (gethash id (store-recent store))
                (loop for k in (element-children s "key")
                      collect (list (attr k "k") (parse-integer (attr k "seq")) (parse-integer (attr k "version")))))))
      (store-seq store))))

;;; ---- projections (S5) ------------------------------------------------------------

(defclass projection ()
  ((name :initarg :name :reader projection-name))
  (:documentation "A fold over a store's events: PROJECTION-INITIAL, then
   PROJECTION-STEP for each event; PROJECTION-XML writes its state, which
   PROJECTION-RESTORE reads back from a checkpoint."))

(defgeneric projection-initial (projection))
(defgeneric projection-step (projection state event))
(defgeneric projection-xml (projection state stream))
(defgeneric projection-restore (projection element))

(defun project (store projection &key upto (checkpoint t))
  "PROJECTION's state after STORE's events up to UPTO (all, by default):
   from its snapshot in the checkpoint when there is one at a seq no later
   than UPTO (and CHECKPOINT), reading on from the snapshot's position; else
   from zero. (values STATE SEQ FROM SEGMENT OFFSET): SEQ the last event
   folded, FROM the seq it started after, SEGMENT and OFFSET where the next
   read would begin — what a checkpoint keeps beside the state."
  (let* ((root (and checkpoint (checkpoint-element store)))
         (snap (and root (find (projection-name projection) (element-children root "projection")
                               :key (lambda (p) (attr p "name")) :test #'string=)))
         (use (and snap (or (null upto) (<= (parse-integer (attr snap "seq")) upto))))
         (state (if use (projection-restore projection snap) (projection-initial projection)))
         (from (if use (parse-integer (attr snap "seq")) 0))
         (seq from)
         (segment (if use (parse-integer (attr snap "segment")) 1))
         (offset (if use (parse-integer (attr snap "offset")) 0)))
    (map-events (lambda (e)
                  (setf state (projection-step projection state e)
                        seq (event-seq e) segment *segment* offset *line-end*))
                store :after from :upto upto :from-segment segment :from-offset offset)
    (values state seq from segment offset)))

;;; THE LIFECYCLE projection: per stream its state (an event's `to' field
;;; moves it there), since when, its last seq and its event types in order;
;;; per state the exits from it, their seconds and the longest. Three views:
;;; where every stream is, the constraint (the non-final state whose oldest
;;; wait is longest, at the time of the last event folded), lead time per
;;; stage.

(defclass lifecycle (projection)
  ((final :initarg :final :initform '() :reader lifecycle-final
          :documentation "states nothing waits in (landed, abandoned ...)"))
  (:default-initargs :name "lifecycle")
  (:documentation "Where every stream is, the constraint and lead time per stage, in one fold."))

(defclass lifecycle-state ()
  ((streams :initform (make-hash-table :test 'equal) :reader ls-streams
            :documentation "stream -> (STATE SINCE SEQ COUNT), SINCE a universal time, COUNT its events")
   (stages :initform (make-hash-table :test 'equal) :reader ls-stages
           :documentation "state -> (EXITS SECONDS MAX)")
   (last-at :initform nil :accessor ls-last-at))
  (:documentation "A LIFECYCLE projection's state: the size of the streams and states, not the log."))

(defmethod projection-initial ((p lifecycle)) (make-instance 'lifecycle-state))

(defmethod projection-step ((p lifecycle) state event)
  ;; per stream (STATE SINCE SEQ COUNT): a count, never the events' list — the
  ;; first version kept each stream's event types, and its heap grew with the
  ;; log (H5: 33 MB at 10^5 events, 125 MB at 10^6)
  (let* ((at (parse-time (event-at event)))
         (to (event-field event "to"))
         (entry (gethash (event-stream event) (ls-streams state))))
    (destructuring-bind (&optional old since seq (count 0)) entry
      (declare (ignore seq))
      (when (and to old since at (string/= to old))
        (let ((stage (or (gethash old (ls-stages state)) (list 0 0 0)))
              (held (max 0 (- at since))))
          (setf (gethash old (ls-stages state))
                (list (1+ (first stage)) (+ (second stage) held) (max (third stage) held)))))
      (setf (gethash (event-stream event) (ls-streams state))
            (list (or to old) (if (and to (not (equal to old))) at (or since at)) (event-seq event) (1+ count))))
    (setf (ls-last-at state) at)
    state))

(defun lifecycle-where (state)
  "((STREAM STATE SINCE SEQ) ...), sorted by stream."
  (sort (loop for s being the hash-keys of (ls-streams state) using (hash-value v)
              collect (list s (first v) (second v) (third v)))
        #'string< :key #'first))

(defun lifecycle-history (state stream)
  "(values STATE-ID EVENTS LAST-SEQ) of STREAM: where it is, how many events
   it has, its last seq — never its events (the fold is bounded by streams)."
  (let ((entry (gethash stream (ls-streams state))))
    (values (first entry) (or (fourth entry) 0) (third entry))))

(defun lifecycle-constraint (projection state)
  "((STATE WAITING OLDEST-SECONDS OLDEST-STREAM) ...), the non-final states
   holding streams, the longest oldest wait first (the drum), waits measured
   to the last event folded. Ties keep the order the states first appear in
   among the streams sorted by name, and the oldest stream is the first by
   name among the longest waiting — the order data/event-projections.xsl
   gives, so the two folds can be compared row for row."
  (let ((now (ls-last-at state)) (rows '()))
    (loop for (stream st since) in (lifecycle-where state)
          unless (member st (lifecycle-final projection) :test #'equal)
            do (let ((row (assoc st rows :test #'equal))
                     (wait (if (and now since) (- now since) 0)))
                 (if row
                     (progn (incf (second row))
                            (when (> wait (third row)) (setf (third row) wait (fourth row) stream)))
                     (setf rows (append rows (list (list st 1 wait stream)))))))
    (stable-sort rows #'> :key #'third)))

(defun lifecycle-lead-times (state)
  "((STATE EXITS SECONDS MEAN MAX) ...), sorted by state."
  (sort (loop for st being the hash-keys of (ls-stages state) using (hash-value r)
              collect (destructuring-bind (n sum mx) r (list st n sum (if (plusp n) (round sum n) 0) mx)))
        #'string< :key #'first))

(defmethod projection-xml ((p lifecycle) state stream)
  (loop for (s st since seq) in (lifecycle-where state)
        do (format stream "<where stream=\"~a\" state=\"~a\" since=\"~a\" seq=\"~d\" events=\"~d\"/>"
                   (escape s) (escape (or st "")) (if since (format-time since) "") seq
                   (nth-value 1 (lifecycle-history state s))))
  (loop for (st n sum mean mx) in (lifecycle-lead-times state)
        do (format stream "<stage state=\"~a\" exits=\"~d\" seconds=\"~d\" mean=\"~d\" max=\"~d\"/>"
                   (escape st) n sum mean mx))
  (loop for (st n wait who) in (lifecycle-constraint p state)
        for first = t then nil
        do (format stream "<waiting state=\"~a\" streams=\"~d\" oldest-seconds=\"~d\" oldest=\"~a\"~:[~; drum=\"true\"~]/>"
                   (escape st) n wait (escape (or who "")) first))
  (when (ls-last-at state) (format stream "<last at=\"~a\"/>" (format-time (ls-last-at state)))))

(defmethod projection-restore ((p lifecycle) element)
  (let ((state (make-instance 'lifecycle-state)))
    (dolist (w (element-children element "where"))
      (setf (gethash (attr w "stream") (ls-streams state))
            (list (let ((s (attr w "state"))) (if (string= s "") nil s))
                  (parse-time (attr w "since")) (parse-integer (attr w "seq"))
                  (parse-integer (attr w "events")))))
    (dolist (s (element-children element "stage"))
      (setf (gethash (attr s "state") (ls-stages state))
            (list (parse-integer (attr s "exits")) (parse-integer (attr s "seconds")) (parse-integer (attr s "max")))))
    (let ((last (first (element-children element "last"))))
      (when last (setf (ls-last-at state) (parse-time (attr last "at")))))
    state))

;;; ---- views by URI (S4) -----------------------------------------------------------

(defun write-view (store path upto live)
  "The view of STORE's events up to UPTO (the store's last seq when NIL, so
   a live view is a cut too: what had been appended when it was read) written
   to PATH line by line, memory one event: <events> around the complete
   events. Written to a temporary file and renamed, so a reader never sees
   half a view. Returns the last seq in it."
  (ensure-directories-exist path)
  (let ((last (if upto (min upto (store-seq store)) (store-seq store)))
        (tmp (make-pathname :type (format nil "~d.tmp" (random 1000000000 (make-random-state t))) :defaults path)))
    (with-open-file (o tmp :direction :output :if-exists :supersede :external-format :utf-8)
      (format o "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%<events xmlns=\"~a\" store=\"~a\" upto=\"~d\" live=\"~:[false~;true~]\">~%"
              +namespace+ (escape (store-name store)) last live)
      (map-events (lambda (e) (write-string (render-event e) o) (terpri o)) store :upto last :upcast nil)
      (format o "</events>~%"))
    (rename-file tmp path)
    last))

(defun view-path (store &key upto projection)
  "The file of STORE's view: a cut's (UPTO given) is written once and kept —
   the same bytes every time; the live view (no UPTO) is written afresh to a
   file of its own each time. PROJECTION, a projection, gives its view at
   the cut instead. Returns the pathname."
  (cond (projection
         (multiple-value-bind (state seq) (project store projection :upto upto)
           (let ((path (merge-pathnames (format nil "~a.~a.~:[live-~d~;~d~].xml" (store-name store)
                                                (projection-name projection) upto (or upto (random 1000000000)))
                                        (views-directory store))))
             (when (or (null upto) (not (probe-file path)))
               (ensure-directories-exist path)
               (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
                 (format o "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%<projection xmlns=\"~a\" store=\"~a\" name=\"~a\" upto=\"~d\" live=\"~:[false~;true~]\">"
                         +namespace+ (escape (store-name store)) (projection-name projection) seq (null upto))
                 (projection-xml projection state o)
                 (format o "</projection>~%")))
             path)))
        (upto
         (let ((path (merge-pathnames (format nil "~a.upto-~d.xml" (store-name store) upto) (views-directory store))))
           (unless (probe-file path) (write-view store path upto nil))
           path))
        (t (let ((path (merge-pathnames (format nil "~a.live-~d.xml" (store-name store) (random 1000000000))
                                        (views-directory store))))
             (write-view store path nil t)
             path))))

(defun view-uri (store &key upto projection checkpoint)
  "The events: URI of STORE's view (VIEW-PATH's arguments), or of its checkpoint."
  (format nil "events:~a~@[?upto=~d~]~@[~a~]" (namestring (store-file store ""))
          upto (cond (checkpoint (if upto "&checkpoint" "?checkpoint"))
                     (projection (format nil "~:[?~;&~]projection=~a" upto (projection-name projection))))))

(defvar *projections* (list (cons "lifecycle" (lambda () (make-instance 'lifecycle))))
  "Projection name -> a function making one, for ?projection=NAME.")

(defun parse-events-uri (uri)
  "(values DIRECTORY NAME UPTO PROJECTION CHECKPOINT-P) of an events: URI
   (events:/DIR/NAME or events:///DIR/NAME, ?upto=N, &projection=P, &checkpoint),
   or NIL when URI is not one."
  (when (and (> (length uri) 7) (string-equal "events:" uri :end2 7))
    (let* ((rest (subseq uri 7))
           (q (position #\? rest))
           (path (string-left-trim "/" (subseq rest 0 q)))
           (params (and q (uiop:split-string (subseq rest (1+ q)) :separator "&")))
           (file (pathname (concatenate 'string "/" path))))
      (flet ((param (name)
               (let ((p (find-if (lambda (x) (or (string= x name)
                                                 (and (> (length x) (length name))
                                                      (string= (format nil "~a=" name) x :end2 (1+ (length name))))))
                                 params)))
                 (and p (if (find #\= p) (subseq p (1+ (position #\= p))) t)))))
        (values (make-pathname :name nil :type nil :defaults file)
                (file-namestring file)
                (let ((u (param "upto"))) (and (stringp u) (parse-integer u)))
                (let ((p (param "projection"))) (and (stringp p) p))
                (and (param "checkpoint") t))))))

(defun events-uri-path (uri)
  "The file an events: URI's view is in (written when it is not yet), or NIL."
  (multiple-value-bind (dir name upto projection checkpoint-p) (parse-events-uri uri)
    (when name
      (let ((store (open-store dir name :checkpoint t)))
        (cond (checkpoint-p (and (probe-file (checkpoint-path store)) (checkpoint-path store)))
              (projection (let ((make (cdr (assoc projection *projections* :test #'string=))))
                            (and make (view-path store :upto upto :projection (funcall make)))))
              (t (view-path store :upto upto)))))))

(defclass events-scheme-handler (fn:uri-scheme-handler) ()
  (:documentation "The events: scheme: a store's views as well-formed resources (internal record of 2026-12-17 S4)."))

(defmethod fn:handle-resource ((h events-scheme-handler) uri)
  (let ((path (events-uri-path uri)))
    (and path
         (fn:make-resource (with-open-file (in path :element-type '(unsigned-byte 8))
                             (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8))))
                               (read-sequence v in) v))
                           :media-type "application/xml" :charset "utf-8" :uri uri))))

(defmethod fn::handle-doc ((h events-scheme-handler) uri)
  ;; not exported from FN; the scheme registry's own handlers define it the same way
  (let ((path (events-uri-path uri)))
    (and path (nav:parse-xml (uiop:read-file-string path :external-format :utf-8)))))

(defmethod fn::handle-doc-available ((h events-scheme-handler) uri)
  (multiple-value-bind (dir name) (parse-events-uri uri)
    (and name (or (probe-file (merge-pathnames (format nil "~a.xent" name) dir))
                  (probe-file (merge-pathnames (format nil "~a.000001.xent" name) dir)))
         t)))

(defun register-events-scheme ()
  "Register the events: scheme (FN:REGISTER-URI-SCHEME-HANDLER), and let a
   streamed xsl:source-document read an events: href from its view's file
   (the XSLT engine's *STREAM-SOURCE-RESOLVER*, any resolver already there
   asked for every other href). Returns the handler."
  (let* ((resolver-symbol (find-symbol "*STREAM-SOURCE-RESOLVER*" "CL-XML-VOCABULARIES/XSLT"))
         (previous (and resolver-symbol (symbol-value resolver-symbol))))
    (when (and resolver-symbol (not (get resolver-symbol 'events-scheme)))
      (setf (symbol-value resolver-symbol)
            (lambda (href)
              (if (parse-events-uri href)
                  (events-uri-path href)
                  (and previous (funcall previous href))))
            (get resolver-symbol 'events-scheme) t))
    (fn:register-uri-scheme-handler "events" (make-instance 'events-scheme-handler))))

;;; ---- the command line ---------------------------------------------------------

(defun command-args ()
  "The arguments after sbcl's --end-toplevel-options."
  (rest sb-ext:*posix-argv*))

(defun parse-expected (text)
  (cond ((string-equal text "any") :any)
        ((string-equal text "no-stream") :no-stream)
        (t (parse-integer text))))

(defun main (&optional (args (command-args)) (stream *standard-output*))
  "The command line (the file's header). Every answer is one EVENT-STORE
   line; anything that signals is `EVENT-STORE ERROR why'."
  (handler-case
      (destructuring-bind (command &rest rest) args
        (cond ((string= command "append")
               (destructuring-bind (dir name stream-id type expected &rest pairs) rest
                 (let ((store (open-store dir name)) (fields '()) key by)
                   (dolist (p pairs)
                     (let ((i (or (position #\= p) (error "not k=V: ~s" p))))
                       (cond ((string= ":key" p :end2 i) (setf key (subseq p (1+ i))))
                             ((string= ":by" p :end2 i) (setf by (subseq p (1+ i))))
                             (t (push (cons (subseq p 0 i) (subseq p (1+ i))) fields)))))
                   (multiple-value-bind (status seq version detail)
                       (append-event store stream-id type :expected-version (parse-expected expected)
                                                          :fields (nreverse fields) :key key :by by)
                     (format stream "~&EVENT-STORE ~a ~a seq ~a version ~a~@[: ~a~]~%" status stream-id seq version detail)))))
              ((string= command "view")
               (destructuring-bind (dir name &optional upto) rest
                 (format stream "~&EVENT-STORE VIEW ~a~%"
                         (namestring (view-path (open-store dir name) :upto (and upto (parse-integer upto)))))))
              ((string= command "project")
               (destructuring-bind (dir name &optional upto) rest
                 (let ((p (make-instance 'lifecycle)))
                   (multiple-value-bind (state seq) (project (open-store dir name) p :upto (and upto (parse-integer upto)))
                     (format stream "~&EVENT-STORE PROJECTION lifecycle at ~d~%" seq)
                     (loop for (s st since) in (lifecycle-where state)
                           do (format stream "  where ~a ~a since ~a~%" s st (and since (format-time since))))
                     (loop for (st n wait who) in (lifecycle-constraint p state)
                           do (format stream "  waiting ~a: ~d stream~:p, oldest ~d s (~a)~%" st n wait who))
                     (loop for (st n sum mean mx) in (lifecycle-lead-times state)
                           do (format stream "  stage ~a: ~d exit~:p, mean ~d s, max ~d s~%" st n mean mx))))))
              ((string= command "checkpoint")
               (destructuring-bind (dir name) rest
                 (let* ((store (open-store dir name)) (p (make-instance 'lifecycle)))
                   (multiple-value-bind (state seq from segment offset) (project store p)
                     (declare (ignore from))
                     (format stream "~&EVENT-STORE CHECKPOINT seq ~d~%"
                             (write-checkpoint store :projections (list (list p state seq segment offset))))))))
              ((string= command "rotate")
               (destructuring-bind (dir name) rest
                 (format stream "~&EVENT-STORE ROTATED segment ~d~%" (rotate (open-store dir name)))))
              ((string= command "check")
               (multiple-value-bind (pass fail) (check :stream stream)
                 (format stream "~&EVENT-STORE CHECK pass ~d fail ~d~%" pass fail)))
              (t (error "no command ~s" command))))
    (error (e) (format stream "~&EVENT-STORE ERROR ~a~%" (substitute #\Space #\Newline (princ-to-string e))))))

(defun stress-child (directory name id appends streams &optional unlocked)
  "One writer of the stress cell (internal record of 2026-12-17 H2), run in a process of its
   own: APPENDS appends, the J-th to stream s(ID+J mod STREAMS), each with
   the version this process last read and a key of its own; a :CONFLICT is
   a lost race — read again and retry. Prints one STRESS line: the appends
   accepted per stream, the conflicts, and BAD, the conflicts whose actual
   version was the one expected (a refusal with no reason: must be 0).
   UNLOCKED (the falsification, never the cell) plants the lock out: each
   append then reads, checks and writes with nothing excluding the others."
  (when unlocked
    (setf (fdefinition 'call-with-store-lock) (lambda (store function) (declare (ignore store)) (funcall function))))
  (let ((store (open-store directory name :checkpoint nil))
        (accepted (make-hash-table :test 'equal)) (conflicts 0) (bad 0))
    ;; the barrier: loaded, say so, and wait for the parent's go — so the
    ;; writers race rather than run one after another as each finishes loading
    (with-open-file (o (merge-pathnames (format nil "ready-~d" id) directory) :direction :output :if-exists :supersede)
      (write-line "ready" o))
    (loop repeat 6000 until (probe-file (merge-pathnames "go" directory)) do (sleep 0.01))
    (dotimes (j appends)
      (let ((stream (format nil "s~d" (mod (+ id j) streams)))
            (key (format nil "c~d-~d" id j)))
        (loop (catch-up store)
              (let ((expected (stream-version store stream)))
                (multiple-value-bind (status seq version) (append-event store stream "stress.append" :expected-version expected
                                                                                                    :key key :by (format nil "c~d" id)
                                                                                                    :fields (list (cons "j" j)))
                  (declare (ignore seq))
                  (case status
                    ((:appended :duplicate) (incf (gethash stream accepted 0)) (return))
                    (:conflict (incf conflicts) (when (eql version expected) (incf bad)))
                    (t (format t "~&STRESS ~d ERROR ~a~%" id status) (return))))))))
    (format t "~&STRESS ~d accepted~{ ~a=~d~} conflicts ~d bad ~d~%" id
            (loop for s being the hash-keys of accepted using (hash-value n) append (list s n)) conflicts bad)
    (finish-output)))

(defun run-stress (directory name &key (writers 4) (appends 40) (streams 3) (deadline 300) unlocked)
  "WRITERS processes running STRESS-CHILD at once on DIRECTORY/NAME, each a
   fresh SBCL loading this file (this image's runtime; the environment, and
   with it the tree's CL_SOURCE_REGISTRY, inherited). Waits for all, killing
   any past DEADLINE seconds. Returns the STRESS lines' plists: (:ID :ACCEPTED
   ((STREAM . N) ...) :CONFLICTS :BAD), one per writer that answered."
  (ensure-directories-exist (uiop:ensure-directory-pathname directory))
  (let* ((file (namestring (merge-pathnames "tools/event-store.lisp" *root*)))
         (children
           (loop for id from 0 below writers
                 collect (uiop:launch-program
                          (list (uiop:native-namestring cl-xml-vocabularies/host:*runtime-pathname*)
                                "--dynamic-space-size" "1024" "--noinform" "--disable-ldb"
                                "--end-runtime-options" "--non-interactive"
                                "--eval" "(setf *compile-verbose* nil *load-verbose* nil)"
                                "--load" file
                                "--eval" (format nil "(event-store::stress-child ~s ~s ~d ~d ~d ~s)"
                                                 (namestring directory) name id appends streams unlocked))
                          :output :stream :error-output nil)))
         (start (get-universal-time)))
    ;; every writer loaded (its ready file), then all go at once
    (loop until (or (loop for id from 0 below writers
                          always (probe-file (merge-pathnames (format nil "ready-~d" id) directory)))
                    (> (- (get-universal-time) start) deadline))
          do (sleep 0.05))
    (with-open-file (o (merge-pathnames "go" directory) :direction :output :if-exists :supersede)
      (write-line "go" o))
    (loop while (and (some #'uiop:process-alive-p children) (< (- (get-universal-time) start) deadline))
          do (sleep 0.2))
    (dolist (c children) (when (uiop:process-alive-p c) (uiop:terminate-process c :urgent t)))
    (loop for c in children
          for line = (find-if (lambda (l) (search "STRESS " l))
                              (uiop:split-string (uiop:slurp-stream-string (uiop:process-info-output c))
                                                 :separator '(#\Newline)))
          when (and line (search " accepted" line))
            collect (let* ((words (uiop:split-string (subseq line (search "STRESS " line)) :separator " "))
                           (acc (subseq words 3 (position "conflicts" words :test #'string=))))
                      (list :id (parse-integer (second words))
                            :accepted (loop for w in acc for i = (position #\= w)
                                            when i collect (cons (subseq w 0 i) (parse-integer w :start (1+ i))))
                            :conflicts (parse-integer (nth (1+ (position "conflicts" words :test #'string=)) words))
                            :bad (parse-integer (nth (1+ (position "bad" words :test #'string=)) words)))))))

(defun lifecycle-rows (projection state)
  "The LIFECYCLE views as rows, the shape STREAMED-LIFECYCLE reads
   data/event-projections.xsl's output into: (:WHERE STREAM STATE SINCE),
   (:STAGE STATE EXITS SECONDS MAX), (:WAITING STATE STREAMS OLDEST-SECONDS
   OLDEST DRUM-P)."
  (append (loop for (s st since) in (lifecycle-where state)
                collect (list :where s st (and since (format-time since))))
          (loop for (st n sum nil mx) in (lifecycle-lead-times state)
                collect (list :stage st n sum mx))
          (loop for (st n wait who) in (lifecycle-constraint projection state)
                for first = t then nil
                collect (list :waiting st n wait who first))))

(defun ensure-view-systems ()
  "The XSLT and XInclude systems, loaded when a cell needs them (the store
   itself needs neither)."
  (handler-bind ((warning #'muffle-warning))
    (load-without-reload:load-without-reload "cl-xml-vocabularies/xslt")
    (load-without-reload:load-without-reload "cl-xml-vocabularies/xinclude")))

(defun streamed-lifecycle (uri &key final)
  "data/event-projections.xsl run on URI (a view), streamed: (values ROWS
   DEGRADES), ROWS as LIFECYCLE-ROWS gives them, DEGRADES the engine's
   stream-degrade counts for the run (none when it streamed)."
  (ensure-view-systems)
  (let* ((xslt (find-package "CL-XML-VOCABULARIES/XSLT"))
         (sheet (nav:parse-xml (uiop:read-file-string (merge-pathnames "data/event-projections.xsl" *root*))))
         (text (progn (funcall (find-symbol "RESET-STREAM-COUNTERS" xslt))
                      (funcall (find-symbol "TRANSFORM-TO-STRING" xslt) sheet nil
                               :parameters (list (cons "href" uri)
                                                 (cons "final" (format nil "~{~a~^ ~}" final)))
                               :initial-template "xsl:initial-template")))
         (degrades (getf (funcall (find-symbol "STREAM-COUNTERS" xslt)) :degrades))
         (root (nav:document-element (nav:parse-xml text))))
    (values
     (loop for c in (nav:child-nodes root)
           when (eq (nav:node-type c) :element)
             collect (let ((n (nav:local-name c)))
                       (cond ((string= n "where") (list :where (attr c "stream") (attr c "state") (attr c "since")))
                             ((string= n "stage") (list :stage (attr c "state") (parse-integer (attr c "exits"))
                                                        (parse-integer (attr c "seconds")) (parse-integer (attr c "max"))))
                             (t (list :waiting (attr c "state") (parse-integer (attr c "streams"))
                                      (parse-integer (attr c "oldest-seconds")) (attr c "oldest")
                                      (equal (attr c "drum") "true"))))))
     degrades)))

(defun check (&key (stream *standard-output*) (stress t) (writers 4) (appends 40))
  "The store's cells (internal record of 2026-12-17 H1-H5), in scratch directories under the
   system's temporary directory, removed after. THE FILE (H1): every line one
   event valid alone; an append leaves the earlier bytes as they were; the
   file cut at EVERY byte inside its last event reads as the events before
   it, and the next append removes the torn bytes; a complete line that is
   not the next event is corrupt, not repaired. THE GUARANTEES (H2): a stale
   expected version and :NO-STREAM on a stream that exists are conflicts, a
   retried key a duplicate, nothing written for either; an invalid event
   written nowhere; a schema-1 event read through its upcaster at schema 2,
   its line unchanged; and with STRESS, WRITERS processes appending at once
   lose no update. CHECKPOINTS AND FOLLOWING (H3): a projection resumed from
   its checkpoint equals its replay from zero; a follower given every event
   once, in order, while the writer appends and rotates under it. VIEWS (H4):
   the view at a cut is the replay to it, the same bytes after later appends
   and when written again, the torn tail never in it; doc() and XInclude of
   an events: URI. PROJECTIONS (H5): the lifecycle views of a planted log;
   the streamed XSLT fold equal to the Lisp fold with no degrade.
   (values PASS FAIL)."
  (let ((pass 0) (fail 0)
        (base (uiop:ensure-directory-pathname
               (format nil "~aevent-store-~d/" (uiop:temporary-directory) (random 1000000000 (make-random-state t))))))
    (labels ((cell (ok fmt &rest args)
               (if ok (incf pass)
                   (progn (incf fail) (format stream "~&  [event-store FAIL] ~?~%" fmt args))))
             (fresh (name) (open-store (merge-pathnames (format nil "~a/" name) base) name :checkpoint nil))
             (bytes (path) (with-open-file (in path :element-type '(unsigned-byte 8) :if-does-not-exist nil)
                             (and in (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8))))
                                       (read-sequence v in) v))))
             (put-bytes (path v) (ensure-directories-exist path)
               (with-open-file (o path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
                 (write-sequence v o)))
             (lines (path) (with-open-file (in path :external-format :utf-8)
                             (loop for l = (read-line in nil nil) while l collect l)))
             (seqs (store) (mapcar #'event-seq (read-events store))))
      (unwind-protect
           (progn
             ;; ---- H1: THE FILE ----
             (let ((s (fresh "file")))
               (dotimes (i 5)
                 (append-event s (if (evenp i) "w/a" "w/b") "cell.step" :fields (list (cons "i" i) (cons "note" "a <b> & \"c\"
d"))))
               (cell (every (lambda (l) (null (event-invalid s l))) (lines (live-path s)))
                     "every line of the file is one event, valid alone")
               (let ((before (bytes (live-path s))))
                 (append-event s "w/a" "cell.step")
                 (let ((after (bytes (live-path s))))
                   (cell (and (> (length after) (length before)) (equalp before (subseq after 0 (length before))))
                         "an append leaves the earlier bytes as they were")))
               ;; the torn tail at every byte inside the last event
               (let* ((all (bytes (live-path s)))
                      (start (1+ (position 10 all :end (1- (length all)) :from-end t)))
                      (bad '()))
                 (loop for cut from (1+ start) below (length all)   ; up to and without its line feed
                       for dir = (merge-pathnames (format nil "torn-~d/" cut) base)
                       for path = (merge-pathnames "torn.xent" dir)
                       do (put-bytes path (subseq all 0 cut))
                          (let ((store (open-store dir "torn" :checkpoint nil)))
                            (unless (and (equal (seqs store) '(1 2 3 4 5))
                                         (eq :appended (append-event store "w/c" "cell.after"))
                                         (= (length (bytes path)) (+ start (1+ (utf8-length (car (last (lines path)))))))
                                         (equal (seqs (open-store dir "torn" :checkpoint nil)) '(1 2 3 4 5 6))
                                         (every (lambda (l) (null (event-invalid store l))) (lines path)))
                              (push cut bad)))
                          (uiop:delete-directory-tree dir :validate t))
                 (cell (null bad) "the file cut at every byte inside its last event (~d cuts): read as the five before, repaired by the next append; failed at ~s"
                       (- (length all) start 1) (reverse bad)))
               ;; a complete line that is not the next event: corrupt
               (let* ((dir (merge-pathnames "corrupt/" base)) (path (merge-pathnames "corrupt.xent" dir)))
                 (put-bytes path (bytes (live-path s)))
                 (with-open-file (o path :direction :output :if-exists :append)
                   (format o "<event xmlns=\"~a\" seq=\"99\" at=\"2026-12-17T00:00:00Z\" stream=\"x\" version=\"1\" type=\"t\" schema=\"1\"/>~%" +namespace+))
                 (cell (handler-case (progn (open-store dir "corrupt" :checkpoint nil) nil) (store-corrupt () t))
                       "a complete line out of sequence is STORE-CORRUPT, not repaired")))
             ;; ---- H2: THE GUARANTEES ----
             (let ((s (fresh "guard")))
               (append-event s "w/a" "cell.one" :expected-version :no-stream :key "k1")
               (append-event s "w/a" "cell.two" :expected-version 1)
               (let ((before (bytes (live-path s))))
                 (cell (equal '(:conflict nil 2) (multiple-value-list (append-event s "w/a" "cell.three" :expected-version 1)))
                       "a stale expected version is a :CONFLICT naming the actual version")
                 (cell (eq :conflict (append-event s "w/a" "cell.three" :expected-version :no-stream))
                       ":NO-STREAM on a stream that exists is a :CONFLICT")
                 (cell (equal '(:duplicate 1 1) (multiple-value-list (append-event s "w/a" "cell.one" :expected-version :no-stream :key "k1")))
                       "a retried key is a :DUPLICATE naming the first append")
                 (cell (eq :invalid (append-event s "not a stream" "cell.x"))
                       "an event the grammar refuses is :INVALID")
                 (cell (equalp before (bytes (live-path s))) "a conflict, a duplicate or an invalid event writes nothing"))
               (cell (eq :appended (append-event s "w/b" "cell.one" :key "k1")) "a key is a stream's: the same key on another stream is appended")
               ;; upcasting
               (append-event s "w/u" "cell.renamed" :fields '(("old" . "v")))
               (let ((*upcasters* (make-hash-table :test 'equal)))
                 (define-upcaster "cell.renamed" 1 (lambda (e) (list (cons "new" (event-field e "old")))))
                 (let ((e (car (last (read-events s)))))
                   (cell (and (= 2 (event-schema e)) (equal "v" (event-field e "new")) (null (event-field e "old")))
                         "a schema-1 event is read through its upcaster at schema 2: ~s" (event-fields e)))
                 (cell (search "schema=\"1\"><d k=\"old\">v</d>" (car (last (lines (live-path s)))))
                       "its stored line is unchanged")))
             (when stress
               (let* ((dir (merge-pathnames "stress/" base))
                      (results (run-stress dir "stress" :writers writers :appends appends))
                      (store (open-store dir "stress" :checkpoint nil))
                      (accepted (make-hash-table :test 'equal)))
                 (dolist (r results)
                   (loop for (st . n) in (getf r :accepted) do (incf (gethash st accepted 0) n)))
                 (format stream "~&  event-store stress: ~d writers x ~d appends, ~d conflicts retried~%"
                         writers appends (reduce #'+ results :key (lambda (r) (getf r :conflicts))))
                 (cell (= writers (length results)) "every writer answered (~d of ~d)" (length results) writers)
                 (cell (= (store-seq store) (* writers appends)) "~d events for ~d appends: none lost, none doubled"
                       (store-seq store) (* writers appends))
                 (cell (loop for st being the hash-keys of accepted using (hash-value n)
                             always (= n (stream-version store st)))
                       "every stream's version is the appends accepted for it")
                 (cell (zerop (reduce #'+ results :key (lambda (r) (getf r :bad))))
                       "every conflict named a version other than the one expected")
                 (cell (every (lambda (l) (null (event-invalid store l))) (lines (live-path store)))
                       "every line written by the concurrent writers is one valid event")))
             ;; ---- H3: CHECKPOINTS AND FOLLOWING ----
             (let ((s (fresh "cp")) (p (make-instance 'lifecycle :final '("landed"))))
               (dotimes (i 12)
                 (append-event s (format nil "w/~d" (mod i 3)) "cell.move" :fields (list (cons "to" (format nil "st~d" (mod i 4))))
                                                                         :at (format-time (+ 3975000000 (* 60 i)))))
               (multiple-value-bind (state seq from segment offset) (project s p)
                 (declare (ignore from))
                 (write-checkpoint s :projections (list (list p state seq segment offset))))
               (rotate s)
               (dotimes (i 7)
                 (append-event s (format nil "w/~d" (mod i 4)) "cell.move" :fields (list (cons "to" (format nil "st~d" (mod (+ i 2) 5))))
                                                                         :at (format-time (+ 3975001000 (* 60 i)))))
               (multiple-value-bind (resumed seq from) (project (open-store (store-directory s) "cp") p)
                 (let ((whole (project (open-store (store-directory s) "cp" :checkpoint nil) p :checkpoint nil)))
                   (cell (and (= from 12) (= seq 19)) "the projection resumed from its checkpoint (after ~d, to ~d)" from seq)
                   (cell (equal (lifecycle-rows p resumed) (lifecycle-rows p whole))
                         "resumed from the checkpoint = replayed from zero"))))
             (let* ((s (fresh "follow")) (got '()) (n 40))
               (dotimes (i 3) (append-event s "w/f" "cell.f"))
               (follow (lambda (e)
                         (push (event-seq e) got)
                         ;; the writer, acting from inside the reader: two appends per event
                         ;; read, a rotation every seventh, while the follower has the file open
                         (when (< (store-seq s) n) (append-event s "w/f" "cell.f"))
                         (when (< (store-seq s) n) (append-event s "w/f" "cell.f"))
                         (when (zerop (mod (event-seq e) 7)) (rotate s)))
                       s :after 1 :idle-timeout 0.2 :stop (lambda (e) (= (event-seq e) n)))
               (cell (equal (reverse got) (loop for i from 2 to n collect i))
                     "the follower is given every event after 1 once, in order, across ~d rotations: ~s"
                     (1- (store-segment s)) (reverse got)))
             ;; ---- H4: VIEWS ----
             (let ((s (fresh "view")))
               (dotimes (i 8) (append-event s (format nil "w/~d" (mod i 2)) "cell.v" :fields (list (cons "to" (format nil "s~d" i)))))
               (let* ((path (view-path s :upto 5))
                      (text (uiop:read-file-string path))
                      (doc (nav:parse-xml text))
                      (events (element-children (nav:document-element doc) "event")))
                 (cell (equal (mapcar (lambda (e) (event-seq (element-event e))) events) '(1 2 3 4 5))
                       "the view at 5 holds events 1-5")
                 (cell (equal (subseq (lines (live-path s)) 0 5) (subseq (lines path) 2 7))
                       "its events are the stored lines, byte for byte")
                 (append-event s "w/0" "cell.v")
                 (cell (string= text (uiop:read-file-string (view-path s :upto 5))) "the cut is the same after a later append")
                 (delete-file path)
                 (cell (string= text (uiop:read-file-string (view-path s :upto 5))) "the cut written again is the same bytes"))
               (with-open-file (o (live-path s) :direction :output :if-exists :append) (write-string "<event xmlns=\"urn:" o))
               (let* ((live (view-path (open-store (store-directory s) "view" :checkpoint nil)))
                      (root (nav:document-element (nav:parse-xml (uiop:read-file-string live)))))
                 (cell (and (equal "9" (attr root "upto")) (equal "true" (attr root "live"))
                            (= 9 (length (element-children root "event"))))
                       "the live view is well formed, the torn tail left out"))
               (register-events-scheme)
               (ensure-view-systems)
               (let ((uri (view-uri s :upto 4))
                     (eval (find-package "CL-XML-VOCABULARIES/EVAL")))
                 (cell (eql 4 (funcall (find-symbol "EVALUATE-XPATH" eval)
                                       (format nil "count(doc('~a')/*/*)" uri)))
                       "doc() of an events: cut")
                 (cell (eql 4 (let* ((xi (find-package "CL-XML-VOCABULARIES/XINCLUDE"))
                                     (d (nav:parse-xml (format nil "<r xmlns:xi='http://www.w3.org/2001/XInclude'><xi:include href='~a'/></r>" uri))))
                                (funcall (find-symbol "EVALUATE-XPATH" eval) "count(/r/*/*)"
                                         :environment (funcall (find-symbol "MAKE-ENVIRONMENT" eval)
                                                               :context-item (funcall (find-symbol "RESOLVE" xi) d)))))
                       "XInclude of an events: cut")))
             ;; ---- H5: PROJECTIONS ----
             (let ((s (fresh "life")) (p (make-instance 'lifecycle :final '("landed"))))
               (loop for (stream to hh mm) in '(("w/a" "proposed" 10 0) ("w/b" "proposed" 10 5) ("w/a" "briefed" 10 10)
                                                ("w/b" "briefed" 10 20) ("w/a" "launched" 10 30) ("w/c" "proposed" 10 40)
                                                ("w/c" "landed" 10 50) ("w/a" "working" 11 0) ("w/c" nil 11 30))
                     do (append-event s stream "cell.life" :fields (and to (list (cons "to" to)))
                                                           :at (format-time (encode-universal-time 0 mm hh 17 12 2026 0))))
               (let ((state (project s p)))
                 (cell (equal (lifecycle-rows p state)
                              '((:where "w/a" "working" "2026-12-17T11:00:00Z") (:where "w/b" "briefed" "2026-12-17T10:20:00Z")
                                (:where "w/c" "landed" "2026-12-17T10:50:00Z")
                                (:stage "briefed" 1 1200 1200) (:stage "launched" 1 1800 1800) (:stage "proposed" 3 2100 900)
                                (:waiting "briefed" 1 4200 "w/b" t) (:waiting "working" 1 1800 "w/a" nil)))
                       "the planted log's lifecycle: ~s" (lifecycle-rows p state))
                 (register-events-scheme)
                 (multiple-value-bind (rows degrades) (streamed-lifecycle (view-uri s) :final '("landed"))
                   (cell (equal rows (lifecycle-rows p state)) "the streamed XSLT fold = the Lisp fold: ~s" rows)
                   (cell (null degrades) "the streamed fold did not degrade: ~s" degrades)))))
        (uiop:delete-directory-tree base :validate t :if-does-not-exist :ignore)))
    (values pass fail)))
