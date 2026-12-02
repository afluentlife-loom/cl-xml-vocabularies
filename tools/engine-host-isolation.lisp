;;;; tools/engine-host-isolation.lisp — THE ENGINE HOST'S CONCURRENCY TEST,
;;;; EXTENDED TO THE ENGINE'S GLOBALLY WRITTEN STATE (internal record plan-0384, decision
;;;; 640). internal record plan-0371's pin ran pairs of real requests on two threads and
;;;; found them SAME as serially; that says nothing about a special no
;;;; request of the pair happened to write and read. This test makes every
;;;; such special written by one request and read by an overlapping one.
;;;;
;;;; THE PROBE. An optional extension's function, Q{urn:internal record plan-0384:probe}w()
;;;; and r(), on EVAL:*EXTENSION-FUNCTION-PROVIDERS*. For one special S and
;;;; one door (XPath, XQuery, XSLT), request A — ENGINE-HOST:XML-QUERY on a
;;;; thread of its own — calls w(), which writes S inside A's extent the way
;;;; the engine writes it (a hash table gets an entry under a marker key,
;;;; any other value is SETF'd to a marker of its type) and HOLDS until B has
;;;; read; request B, on a second thread, calls r(), which looks for the
;;;; write. The CELL is SEEN or ISOLATED, with whether the write reached
;;;; S's global value; the global value is restored after.
;;;;
;;;; THE EXPECTATION is the specials census's: a special WITH-ENGINE-SCOPE
;;;; binds fresh must be ISOLATED on every door, its global value untouched;
;;;; one the census keeps SHARED must be SEEN (shared by design, for the
;;;; reason the census gives). Two-sided: an isolated shared special is red
;;;; as surely as a seen fresh one. THE PINS beside the cells hold what a
;;;; shared special is shared FOR, so binding one fresh goes red there.
;;;;
;;;; Usage (an image with cl-xml-vocabularies/impl, /xquery and /xslt-stp;
;;;; tools/engine-host.lisp and tools/specials-census.lisp loaded first):
;;;;   (engine-host-isolation:check)  => (values PASS REPORT)

;; The host this file drives (ENGINE-HOST:XML-QUERY, ENGINE-HOST-JSON:GETK)
;; and the specials census it reads, loaded here when nothing has loaded
;; them yet, as its siblings load
;; engine-host-json.lisp: so the file LOADs cold on its own
;; (tools/cold-compile-guard.lisp), and the label's own load first is kept.
(let ((here (or *load-truename* *compile-file-truename*)))
  (unless (find-package "SPECIALS-CENSUS")
    (load (merge-pathnames "specials-census.lisp" here)))
  (unless (find-package "ENGINE-HOST")
    (load (merge-pathnames "engine-host.lisp" here))))

(defpackage #:engine-host-isolation
  (:use #:cl)
  (:export #:cells #:check #:pins #:install-probe #:*doors* #:*target*))

(in-package #:engine-host-isolation)

(defparameter *probe-uri* "urn:plan-0384:probe"
  "The namespace of the probe's two functions, w() and r().")

(defparameter *target* "docs/as-attribute-domain.xml"
  "The document every probe request runs over: small, so a request is the
   probe's call and little else.")

(defparameter *doors* '(:xpath :xquery :xslt)
  "The host's three languages, each reaching the engine through its own
   entry points (EVAL-IR-WITH-ENVIRONMENT; EVAL-S-XQUERY-1 and EVAL-MODULE-1;
   %COMPILE-STYLESHEET and CALL-WITH-TRANSFORM-SCOPE).")

(defparameter *hold-seconds* 20
  "How long request A holds after its write, waiting for B's read.")

(defstruct pair
  "One cell's shared state, read by both threads: the special, the marker
   key and value A writes, the two semaphores, and what B saw."
  symbol key marker written read seen)

(defvar *pair* nil
  "The PAIR under test: SETF'd on the global value, which both request
   threads read (a thread does not inherit the creator's bindings).")

(defun probe-local (name)
  "The local name of NAME when NAME is one of the probe's functions
   (\"w\" or \"r\"), else NIL. NAME is the spelling the front end gives:
   a string, (:QFUNC Q L) or (Q L), or a symbol."
  (let ((local (cond ((symbolp name) (and name (symbol-name name)))
                     ((stringp name) name)
                     ((and (consp name) (eq (first name) :qfunc)) (third name))
                     ((consp name) (second name)))))
    (and (stringp local)
         (search *probe-uri* (let ((*package* (find-package "KEYWORD"))) (prin1-to-string name)))
         (find local '("w" "r") :test #'string-equal))))

(defun probe-resolve (name arity)
  "The extension channel's resolver: (values :WRITE|:READ T) for the
   probe's two nullary functions."
  (let ((local (and (zerop arity) (probe-local name))))
    (if local
        (values (if (string-equal local "w") :write :read) t)
        (values nil nil))))

(defun marked-p (value pair)
  "Does VALUE hold PAIR's write: the marker under the marker key of a hash
   table, a number at or above a numeric marker, else the marker itself."
  (let ((marker (pair-marker pair)))
    (cond ((hash-table-p value) (eq (gethash (pair-key pair) value) marker))
          ((numberp marker) (and (realp value) (>= value marker)))
          (t (eql value marker)))))

(defun written-p (pair)
  "Does the value of PAIR's special, as this thread sees it, hold A's
   write? A counter's marker is a number far above any count, and the
   reader may have counted on from it: at or above it is the write."
  (marked-p (symbol-value (pair-symbol pair)) pair))

(defun write-special (pair)
  "Write PAIR's special as the engine writes it: an entry under the marker
   key of a hash table, else the variable itself SETF'd to the marker."
  (let* ((s (pair-symbol pair))
         (value (symbol-value s)))
    (if (hash-table-p value)
        (setf (gethash (pair-key pair) value) (pair-marker pair))
        (setf (symbol-value s) (pair-marker pair)))))

(defun probe-apply (entry arg-irs env)
  "The extension channel's applier. :WRITE writes the special, signals and
   holds until the reader has looked; :READ records whether it sees the
   write and releases the writer. Answers a string."
  (declare (ignore arg-irs env))
  (let ((pair *pair*))
    (ecase entry
      (:write (write-special pair)
       (sb-thread:signal-semaphore (pair-written pair))
       (sb-thread:wait-on-semaphore (pair-read pair) :timeout *hold-seconds*)
       "w")
      (:read (setf (pair-seen pair) (if (written-p pair) :seen :isolated))
       (sb-thread:signal-semaphore (pair-read pair))
       "r"))))

(defun install-probe ()
  "Register the probe's row on the GLOBAL value of the extension channel
   (outside any request), once."
  (cl-xml-vocabularies/eval:register-extension-function-provider
   :plan-0384-probe #'probe-resolve #'probe-apply))

(defun door-request (door local)
  "The XML-QUERY arguments (TARGET LANGUAGE TEXT) of a request through DOOR
   calling the probe's function LOCAL. The stylesheet is version 1.0: XSLT's
   compiler refuses a call to a function it cannot see XPST0017 `unless XSLT
   1.0 behavior is enabled' (XSLT 3.0 §24.1.2), and under it the call is
   left to run time, where the extension channel answers it."
  (let ((call (format nil "Q{~a}~a()" *probe-uri* local)))
    (ecase door
      ((:xpath :xquery) (list *target* (string-downcase door) call))
      (:xslt (list *target* "xslt"
                   (format nil "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='1.0'><xsl:output method='text'/><xsl:template match='/'><xsl:value-of select='~a'/></xsl:template></xsl:stylesheet>"
                           call))))))

(defun request-thread (door local)
  "A thread running one probe request through DOOR, telemetry off; it
   answers XML-QUERY's status."
  (sb-thread:make-thread
   (lambda ()
     (handler-case
         (engine-host-json:getk (apply #'engine-host:xml-query
                                       (append (door-request door local) (list :telemetry nil :tag "isolation")))
                                "status")
       (serious-condition (c) (format nil "died: ~a" c))))
   :name "engine-host-isolation request"))

(defun cell (symbol door)
  "One cell: SYMBOL written by request A through DOOR and read by an
   overlapping request B. Answers (:SEEN|:ISOLATED|:NO-WRITE GLOBAL-P
   A-STATUS B-STATUS), GLOBAL-P whether the write is on the global value
   once both have ended; the global value restored after."
  (let* ((saved (sb-ext:symbol-global-value symbol))
         (pair (make-pair :symbol symbol :key (list :plan-0384-key)
                          :marker (if (numberp saved) 1000003 (list :plan-0384-marker))
                          :written (sb-thread:make-semaphore) :read (sb-thread:make-semaphore))))
    (setf *pair* pair)
    (unwind-protect
         (let* ((a (request-thread door "w"))
                (wrote (sb-thread:wait-on-semaphore (pair-written pair) :timeout *hold-seconds*))
                (b (and wrote (request-thread door "r")))
                (b-status (if b (sb-thread:join-thread b :default "no-join") "not-run"))
                (a-status (progn (sb-thread:signal-semaphore (pair-read pair)) ; B is done, read or dead
                                 (sb-thread:join-thread a :default "no-join")))
                (global (marked-p (sb-ext:symbol-global-value symbol) pair)))
           ;; B dead before its read, with A's write on the global value:
           ;; the write reached B and broke it (a provider list SETF'd to the
           ;; marker leaves B no function to call) — SEEN, the worst way
           (list (cond ((not wrote) :no-write)
                       ((pair-seen pair))
                       ((and global (not (equal b-status "ok"))) :seen-broken)
                       (t :no-read))
                 global a-status b-status))
      (let ((g (sb-ext:symbol-global-value symbol)))
        (when (hash-table-p g) (remhash (pair-key pair) g))
        (when (hash-table-p saved) (remhash (pair-key pair) saved)))
      (setf (sb-ext:symbol-global-value symbol) saved)
      (setf *pair* nil))))

(defun cells (symbols &key (doors *doors*))
  "Every cell of SYMBOLS × DOORS: (SYMBOL DOOR . CELL's answer)."
  (install-probe)
  (loop for s in symbols
        nconc (loop for door in doors collect (list* s door (cell s door)))))

(defun target-uri ()
  "*TARGET*'s file: URI."
  (format nil "file://~a" (namestring (merge-pathnames *target* (asdf:system-source-directory "cl-xml-vocabularies")))))

(defun xpath-string (text &optional context)
  "TEXT through EVAL:EVALUATE-XPATH (one outermost entry), CONTEXT the
   context item, the answer as a string."
  (princ-to-string (cl-xml-vocabularies/eval:evaluate-xpath
                    text :environment (cl-xml-vocabularies/eval:make-environment :context-item context))))

(defparameter *pins*
  '((:caller-owned-message-sink
     "a caller's xsl:message sink holds the message its transform wrote")
    (:caller-owned-provenance
     "a caller's *RESULT-PROVENANCE* table maps the result its transform built")
    (:compile-to-run
     "a 4.0 function's optional parameter, filed by the compile, is known to a later prepared transform")
    (:object-keyed-output-spec
     "a principal xsl:result-document's method, filed against the result, governs its serialization after the transform")
    (:object-keyed-document-uri
     "a document fetched by one entry answers its document-uri through another")
    (:identity-allocator
     "a document built by an entry advances the global creation counter, so the next tree orders after it"))
  "(KEY WHAT) for each pin: why a special stays shared, held as an answer.")

(defun run-pin (key)
  "Run the pin KEY: (values PASS DETAIL)."
  (ecase key
    (:caller-owned-message-sink
     (let ((sink (make-array 0 :adjustable t :fill-pointer 0)))
       (let ((cl-xml-vocabularies/xslt:*xsl-message-sink* sink))
         (engine-host:xml-query *target* "xslt"
                                "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='3.0'><xsl:output method='text'/><xsl:template match='/'><xsl:message>pin</xsl:message><xsl:value-of select='1'/></xsl:template></xsl:stylesheet>"
                                :telemetry nil :tag "isolation-pin"))
       (values (= 1 (length sink)) (format nil "~d message(s) in the caller's sink" (length sink)))))
    (:caller-owned-provenance
     (let ((table (make-hash-table :test 'eq)))
       ;; provenance is noted on the STP sink only (NOTE-PROVENANCE), as
       ;; the XSLT 3.0 driver runs it: :RESULT-SINK :TREE
       (let ((cl-xml-vocabularies/xslt::*result-provenance* table))
         (cl-xml-vocabularies/xslt::transform
          (cl-xml-vocabularies/dom:parse-xml
           "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='3.0'><xsl:template match='/'><out><xsl:value-of select='1'/></out></xsl:template></xsl:stylesheet>")
          (cl-xml-vocabularies/dom:parse-xml "<a/>")
          :result-sink :tree))
       (values (plusp (hash-table-count table)) (format nil "~d result node(s) with provenance" (hash-table-count table)))))
    (:compile-to-run
     (let* (;; a 4.0 function is the 4.0 processor level's (decision 1078,
            ;; internal record plan-0639: at 3.0 a version 4.0 stylesheet is forwards
            ;; compatible, required="no" an attribute it ignores)
            (cl-xml-vocabularies/eval::*xslt-processor-version* :4.0)
            (compiled (cl-xml-vocabularies/xslt:compile-stylesheet
                       (cl-xml-vocabularies/dom:parse-xml
                        "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' xmlns:xs='http://www.w3.org/2001/XMLSchema' xmlns:f='urn:internal record plan-0384:f' version='4.0'><xsl:output method='text'/><xsl:function name='f:add' as='xs:integer'><xsl:param name='a' as='xs:integer'/><xsl:param name='b' as='xs:integer' required='no' select='2'/><xsl:sequence select='$a + $b'/></xsl:function><xsl:template match='/'><xsl:value-of select='f:add(1)'/></xsl:template></xsl:stylesheet>")))
            (source (cl-xml-vocabularies/dom:parse-xml "<a/>"))
            (text (handler-case
                      (multiple-value-bind (result c) (cl-xml-vocabularies/xslt:transform-prepared compiled source :finish :raw)
                        (cl-xml-vocabularies/xslt::serialize-result result (cl-xml-vocabularies/xslt::xslt-stylesheet-output-spec c) c))
                    (error (e) (format nil "error: ~a" e)))))
       (values (equal text "3") (format nil "f:add(1) answered ~s" text))))
    (:object-keyed-output-spec
     ;; TRANSFORM-TO-STRING serializes after TRANSFORM has returned, reading
     ;; the spec CALL-WITH-TRANSFORM-SCOPE's thunk filed (*RESULT-OUTPUT-SPECS*);
     ;; called directly, not through the host, whose request is one scope
     (let ((text (handler-case
                     (cl-xml-vocabularies/xslt:transform-to-string
                      (cl-xml-vocabularies/dom:parse-xml
                       "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='3.0'><xsl:template match='/'><xsl:result-document method='text'><out>x</out></xsl:result-document></xsl:template></xsl:stylesheet>")
                      (cl-xml-vocabularies/dom:parse-xml "<a/>"))
                   (error (e) (format nil "error: ~a" e)))))
       (values (equal text "x") (format nil "serialized ~s" text))))
    (:object-keyed-document-uri
     (let* ((doc (cl-xml-vocabularies/eval:evaluate-xpath
                  (format nil "doc('~a')" (target-uri))
                  :environment (cl-xml-vocabularies/eval:make-environment)))
            (uri (xpath-string "string(document-uri(.))" doc)))
       (values (equal uri (target-uri)) (format nil "document-uri ~s" uri))))
    (:identity-allocator
     (let* ((before (sb-ext:symbol-global-value 'cl-xml-vocabularies/dom::*document-creation-counter*))
            (doc (cl-xml-vocabularies/dom:parse-xml "<a/>"))
            (after (sb-ext:symbol-global-value 'cl-xml-vocabularies/dom::*document-creation-counter*)))
       (declare (ignore doc))
       (values (> after before) (format nil "global creation counter ~d -> ~d" before after))))))

(defun pins ()
  "Every pin of *PINS*: (KEY PASS DETAIL WHAT); a pin that signals fails,
   its condition the detail."
  (loop for (key what) in *pins*
        collect (multiple-value-bind (pass detail)
                    (handler-case (run-pin key)
                      (error (e) (values nil (format nil "signalled: ~a" e))))
                  (list key (and pass t) detail what))))

(defun expected-cell (symbol)
  "What SYMBOL's cells must be: :ISOLATED when the census binds it fresh,
   :SEEN when it judges it shared, NIL when it does not judge it."
  (let ((judgment (second (assoc (string-downcase (symbol-name symbol)) specials-census:*engine-scope*
                                 :test #'string=))))
    (cond ((null judgment) nil)
          ((eq judgment :fresh) :isolated)
          (t :seen))))

(defun check ()
  "The cells of every eval-time special the census finds written to its
   global value (SPECIALS-CENSUS:GLOBALLY-WRITTEN) through each door, each
   against its *ENGINE-SCOPE* judgment — a fresh one ISOLATED with its
   global value untouched, a shared one SEEN (a reader broken by the write
   saw it) — and every pin. Returns (values PASS REPORT)."
  (let* ((symbols (mapcar #'first (specials-census:globally-written)))
         (cells (cells symbols))
         (wrong (loop for (s door seen global) in cells
                      for want = (expected-cell s)
                      unless (case want
                               (:isolated (and (eq seen :isolated) (not global)))
                               (:seen (member seen '(:seen :seen-broken))))
                        collect (format nil "~(~a~) ~(~a~): ~(~a~)~:[~; on the global value~], want ~(~a~)"
                                        s door seen global (or want "a judgment"))))
         (pins (pins))
         (failed (remove-if #'second pins)))
    (values (and (null wrong) (null failed))
            (format nil "engine-host-isolation: ~d cells (~d specials × ~d doors), ~d as judged; ~d of ~d pins~@[~%  cells wrong:~%    ~{~a~^~%    ~}~]~@[~%  pins failed:~%    ~{~a~^~%    ~}~]"
                    (length cells) (length symbols) (length *doors*) (- (length cells) (length wrong))
                    (- (length pins) (length failed)) (length pins)
                    wrong
                    (mapcar (lambda (p) (format nil "~(~a~): ~a" (first p) (third p))) failed)))))
