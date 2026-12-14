;;;; tools/gate-results.lisp — the gate's results as an XML EVENT STREAM.
;;;;
;;;; narrative gate-results-stream-2026-10. David, 2026-10-07: write test
;;;; results to an XML stream rather than a log, so they can be read LIVE;
;;;; and "serialisers shouldn't be the only sink" — a growing DOM is apt.
;;;;
;;;; The producer emits the SINK protocol (src/dom/sink.lisp), not text, so
;;;; every consumer is a sink that already exists:
;;;;
;;;;   octet-sink    the durable FILE, written as events arrive and flushed
;;;;                 to disk each time a suite closes — `tail -f'-able, and
;;;;                 what a ledger reads instead of parsing the log;
;;;;   piece-builder the GROWING TREE — queryable while the gate runs
;;;;                 (CALL-WITH-RESULTS-TREE), the finished document at the
;;;;                 end;
;;;;   tee-sink      one event stream to both.
;;;;
;;;; Grammar: tools/gate-results/gate-results.rnc. Ordered for streaming:
;;;; what is known only when an element ENDS (a suite's counts, the totals)
;;;; is a child written just before it closes.
;;;;
;;;; THE STREAM MUST NEVER FAIL THE GATE. Every emission runs under one
;;;; handler; a sink that raises disables the stream for the rest of the
;;;; run, with one line in the log naming why. The gate's text log is
;;;; untouched — this is a second channel, not a replacement, until a
;;;; reader of it has been trusted.
;;;;
;;;; CONCURRENCY. Every emission holds *RESULTS*' lock, and so does a
;;;; reader inside CALL-WITH-RESULTS-TREE: a reader sees the tree between
;;;; events, never during one. The piece document's columns grow by
;;;; VECTOR-PUSH-EXTEND, which may move them, so a lock-free reader is not
;;;; yet safe (narrative: the fence design, deferred).

(defpackage #:gate-results
  (:use #:cl)
  (:local-nicknames (#:dom #:cl-xml-vocabularies/dom))
  (:export #:+namespace+ #:*results* #:open-results #:close-results
           #:start-gate #:start-suite #:end-suite #:check #:runtime-crash #:cases #:lower-limit #:peak #:total
           #:results-enabled-p #:results-disabled-reason #:results-file
           #:call-with-results-tree #:suite-emitted-p))

(in-package #:gate-results)

(defparameter +namespace+ "urn:cl-xml-vocabularies:gate-results")

(defstruct (results (:constructor %make-results) (:conc-name r-))
  (lock (sb-thread:make-mutex :name "gate-results"))
  (sink nil)
  (octets nil)
  (builder nil)
  (stream nil)
  (file nil)
  (open-suite nil)
  ;; Labels already written as a <suite>, so the summary writes only the
  ;; entries that reached the gate outside RUN-SUITE-FN.
  (emitted (make-hash-table :test 'equal))
  (disabled nil))

(defvar *results* nil
  "The open results stream, or NIL — when NIL every entry point below is a
   no-op, so the hooks in the gate cost one variable read.")

(defun results-enabled-p (&optional (r *results*))
  (and r (null (r-disabled r))))

(defun results-disabled-reason (&optional (r *results*))
  (and r (r-disabled r)))

;;; ------------------------------------------------------------------
;;; Text that is safe inside an XML 1.0 document

(defun xml-safe (string &optional (limit 2000))
  "STRING with every character XML 1.0 cannot carry (the C0 controls but
   tab, LF and CR; the surrogates; U+FFFE/FFFF) replaced by U+FFFD, cut to
   LIMIT characters. A check's printed value is arbitrary — a NUL in a
   failing string must not make the record unreadable."
  (let* ((s (if (> (length string) limit)
                (concatenate 'string (subseq string 0 limit) "…")
                string)))
    (map 'string (lambda (c)
                   (let ((code (char-code c)))
                     (if (or (member code '(9 10 13))
                             (<= #x20 code #xD7FF)
                             (<= #xE000 code #xFFFD)
                             (<= #x10000 code #x10FFFF))
                         c
                         (code-char #xFFFD))))
         s)))

(defun printed (value)
  (xml-safe (let ((*print-length* 20) (*print-level* 5)
                  (*print-readably* nil) (*print-pretty* nil))
              (handler-case (prin1-to-string value)
                (error () "#<unprintable>")))))

(defun timestamp (&optional (time (get-universal-time)))
  "TIME as an xsd:dateTime in UTC."
  (multiple-value-bind (s m h day mon yr) (decode-universal-time time 0)
    (format nil "~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0dZ" yr mon day h m s)))

;;; ------------------------------------------------------------------
;;; Emission

(defmacro emitting ((r) &body body)
  "Run BODY's sink calls under R's lock, unless R is absent or disabled. A
   condition from any sink disables R for good and is reported once."
  (let ((g (gensym "R")))
    `(let ((,g ,r))
       (when (results-enabled-p ,g)
         (sb-thread:with-mutex ((r-lock ,g))
           (handler-case (progn ,@body)
             (error (c)
               (setf (r-disabled ,g) (princ-to-string c))
               (format t "~&  [gate-results: stream disabled — ~a]~%"
                       (let ((s (substitute #\Space #\Newline (princ-to-string c))))
                         (subseq s 0 (min 120 (length s))))))))))))

(defun %start (r local &rest attributes)
  (let ((sink (r-sink r)))
    (dom:%sink-start-element sink +namespace+ local "")
    (loop for (name value) on attributes by #'cddr
          when value
            do (dom:%sink-attribute sink "" name "" value))))

(defun %end (r) (dom:%sink-end-element (r-sink r)))

(defun %leaf (r local &rest attributes)
  (apply #'%start r local attributes)
  (%end r))

(defun %text-element (r local string)
  (%start r local)
  (dom:%sink-text (r-sink r) string)
  (%end r))

(defun %flush (r)
  "The file up to date: the octet sink's chunk, then the stream's buffer."
  (dom:octet-sink-finish (r-octets r))
  (finish-output (r-stream r)))

;;; ------------------------------------------------------------------
;;; The entry points

(defun open-results (file)
  "Open a results stream writing FILE and building the growing tree;
   returns it (bind it as *RESULTS*). FILE's directory is created."
  (ensure-directories-exist file)
  (let* ((stream (open file :direction :output :if-exists :supersede
                            :element-type '(unsigned-byte 8)))
         (octets (dom:make-octet-sink :out stream))
         (builder (dom:make-piece-builder)))
    (%make-results :sink (dom:make-tee-sink octets builder)
                   :octets octets :builder builder
                   :stream stream :file file)))

(defun results-file (&optional (r *results*)) (and r (r-file r)))

(defun start-gate (&key commit host lisp kind (r *results*))
  "The root element. Declares the namespace once, here. KIND names a run
   that is not a gate — \"complement\" for the complement pass (afl-tog
   T5); absent means a gate."
  (emitting (r)
    (%start r "gate" "commit" commit "host" host "lisp" lisp
            "started" (timestamp) "kind" kind)
    (dom:%sink-namespace (r-sink r) "" +namespace+)
    (%flush r)))

(defun start-suite (label &key (r *results*) live)
  "Open <suite name=LABEL>. LIVE NIL marks a suite written from the
   summary rather than as it ran."
  (emitting (r)
    (%start r "suite" "name" label "started" (timestamp)
            "live" (if live nil "false"))
    (setf (r-open-suite r) label
          (gethash label (r-emitted r)) t)
    (%flush r)))

(defun end-suite (pass fail &key skip booked seconds error (r *results*))
  "The open suite's <result>, then close it — and flush, so a reader
   tailing the file sees the suite the moment it finished. BOOKED, the
   failures a booking accounts for (counted apart from PASS since
   internal record of 2026-11-09), is written only for a suite that books them."
  (emitting (r)
    (when (r-open-suite r)
      (%leaf r "result"
             "pass" (princ-to-string (or pass 0))
             "fail" (princ-to-string (or fail 0))
             "skip" (and skip (princ-to-string skip))
             "booked" (and booked (princ-to-string booked))
             "seconds" (and seconds (format nil "~,3f" seconds))
             "error" (and error (xml-safe (princ-to-string error) 400)))
      (%end r)
      (setf (r-open-suite r) nil)
      (%flush r))))

(defun check (name passed &key expected actual (r *results*))
  "One assertion inside the open suite. Outside a suite it is dropped:
   the grammar has no place for it, and a check with no suite names no
   owner."
  (emitting (r)
    (when (r-open-suite r)
      (%start r "check" "name" (xml-safe (princ-to-string name) 400)
              "outcome" (if passed "pass" "fail"))
      (unless passed
        (%text-element r "expected" (printed expected))
        (%text-element r "actual" (printed actual)))
      (%end r))))

(defun runtime-crash (attempt &key status log reason retried (r *results*))
  "One death of a suite's CHILD SBCL inside the open suite (verify-
   everything's RUN-SUITE-IN-CHILD-RETRYING, the x86-64 Linux machine day9 item 00): which
   ATTEMPT, its exit STATUS, the LOG kept as evidence, RETRIED when the
   next attempt passed; REASON — the fatal line — as text. Counting them
   across gates is the runtime's crash rate."
  (emitting (r)
    (when (r-open-suite r)
      (%start r "runtime-crash" "attempt" (princ-to-string attempt)
              "status" (and status (xml-safe status 200))
              "log" (and log (xml-safe log 400))
              "retried" (and retried "true"))
      (dom:%sink-text (r-sink r) (xml-safe (or reason "") 400))
      (%end r))))

(defun cases (corpus set records &key (r *results*))
  "One corpus test SET's per-case records, inside the open suite: a
   <cases corpus= set=> whose <pass> lists the passing cases' names, one
   token each, and one <case> for every other outcome (afl-tog T1,
   2026-10-22). RECORDS is the harness's ((NAME OUTCOME CODE REASON) …),
   OUTCOME one of :pass :fail :refused :skipped :excluded, each non-pass
   record optionally followed by its CLASS and CAUSE (test/cause-classes.lisp,
   afl-tog T2), written as class= and cause=, and its DIGEST, the wrong
   value's (written digest=; internal record of 2026-11-29). A passing name
   with whitespace in it (none in the four corpora; 754 of xsd-test's 758
   and 167 of xsd-migration-test's 237, internal record of 2026-11-11) is written as a <case>, so the
   list stays lossless; so is a pass recorded with its CODE (a raise no
   comparison fixed, internal record of 2026-11-29). Outside a suite it is dropped, as a CHECK is."
  (emitting (r)
    (when (r-open-suite r)
      ;; a passing case may be recorded as its name alone (the harness's
      ;; NOTE-CASE, which keeps a set's measured consing small)
      (setf records (mapcar (lambda (rec) (if (stringp rec) (list rec :pass nil nil) rec))
                            records))
      (%start r "cases" "corpus" corpus "set" (xml-safe set 400))
      (flet ((listed-p (name outcome code)
               (and (eq outcome :pass)
                    (null code)
                    (plusp (length name))
                    (notany (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return)))
                            name))))
        (let ((listed (loop for (name outcome code) in records
                            when (listed-p name outcome code) collect name)))
          (when listed
            (%text-element r "pass" (xml-safe (format nil "~{~a~^ ~}" listed)
                                              most-positive-fixnum))))
        (loop for (name outcome code reason class cause digest) in records
              unless (listed-p name outcome code)
                do (%leaf r "case" "name" (xml-safe name 400)
                          "outcome" (string-downcase (symbol-name outcome))
                          "code" (and code (xml-safe code 200))
                          "reason" (and reason (xml-safe (if (symbolp reason)
                                                             (string-downcase (symbol-name reason))
                                                             (princ-to-string reason))
                                                         400))
                          "class" (and class (string-downcase (symbol-name class)))
                          "cause" (and cause (xml-safe (princ-to-string cause) 400))
                          "digest" digest)))
      (%end r))))

(defun lower-limit (causes cases &key complement (r *results*))
  "The gate's <lower-limit>: the distinct gap causes and the cases they hold
   over this gate's outcomes and the latest complement pass (COMPLEMENT, its
   start), written by RUN-ALL just before <peak> (afl-tog T6, 2026-10-22).
   Optional in the grammar: a gate without per-case records has none."
  (emitting (r)
    (%leaf r "lower-limit" "causes" (princ-to-string causes) "cases" (princ-to-string cases)
           "complement" complement)))

(defun peak (dynamic-mb heap-mb percent &key samples interval warning (r *results*))
  "The gate's <peak>: the largest sampled dynamic usage, of the heap, and
   whether it crossed the warning threshold — written by RUN-ALL just
   before <total> (afl-fd FD2, 2026-10-16). Optional in the grammar: a
   gate from before it, or a merged shard stream, has none."
  (emitting (r)
    (apply #'%leaf r "peak"
           "dynamic-mb" (princ-to-string dynamic-mb)
           "heap-mb" (princ-to-string heap-mb)
           "percent" (princ-to-string percent)
           (append (and samples (list "samples" (princ-to-string samples)))
                   (and interval (list "interval" (format nil "~,2F" interval)))
                   (and warning (list "warning" "true"))))))

(defun total (pass fail skip &key booked (r *results*))
  "The gate's <total>, then close <gate> and the file. BOOKED, the run's
   booked failures (apart from PASS since internal record of 2026-11-09), when it has any."
  (emitting (r)
    (%leaf r "total" "pass" (princ-to-string pass) "fail" (princ-to-string fail)
           "skip" (princ-to-string skip)
           "booked" (and booked (plusp booked) (princ-to-string booked))
           "status" (if (zerop fail) "GREEN" "RED"))
    (%end r)
    (%flush r)))

(defun suite-emitted-p (label &optional (r *results*))
  (and r (gethash label (r-emitted r))))

(defun close-results (&optional (r *results*))
  "Close the file. Safe to call twice, and on a disabled stream."
  (when (and r (r-stream r) (open-stream-p (r-stream r)))
    (sb-thread:with-mutex ((r-lock r))
      (ignore-errors (dom:octet-sink-finish (r-octets r)))
      (close (r-stream r)))))

(defun call-with-results-tree (fn &optional (r *results*))
  "Call FN on the growing tree's document node, between events. NIL when
   there is no stream."
  (when r
    (sb-thread:with-mutex ((r-lock r))
      (funcall fn (dom:piece-builder-root (r-builder r))))))
