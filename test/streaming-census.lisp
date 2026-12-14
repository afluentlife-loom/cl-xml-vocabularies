;;;; streaming-census.lisp — every streaming case of the XSLT 3.0 catalogue, measured
;;;;
;;;; F0 of docs/backlog/full-streaming.xhtml (intel-fs, 2026-10-21). David:
;;;; "Will need full streaming to fully test validation." Streamed validation
;;;; is exercised only where the engine actually streams, so the census says,
;;;; case by case, where it does and where it does not:
;;;;
;;;;   WHICH CASES  the catalogue's own declaration — a test-set or test-case
;;;;                whose <dependencies> declare <feature value="streaming"/>
;;;;                on the satisfied side — never a set-name prefix.
;;;;   PER CASE     the result; the ROUTE (a stream document opened, or the
;;;;                tree, and why); the degrades by reason (*STREAM-DEGRADES*,
;;;;                reset per case) with their event counts, and the harness's
;;;;                own holds as `driver: …' reasons; validation by where it
;;;;                ran — XSD and DTD taps attached to a stream, and tree
;;;;                validations (XSD:VALIDATE-INSTANCE).
;;;;
;;;; MEASURE-STREAMING-CENSUS measures (4.5 min over the 2,900 cases);
;;;; WRITE-STREAMING-CENSUS prints test/streaming-census.sexp, the tracked
;;;; artifact (do not edit it by hand); RUN-STREAMING-CENSUS-GATE is the gate
;;;; suite `streaming-census': each reason's case and event counts are
;;;; CEILINGS (a count may fall, never rise), a reason the artifact does not
;;;; book is red, a booked pass that fails is red.
;;;;
;;;;   (asdf:load-system "cl-xml-vocabularies/xquery")
;;;;   (ql:quickload "cl-xml-vocabularies/test" :silent t)
;;;;   (load "test/streaming-census.lisp")
;;;;   (write-streaming-census (measure-streaming-census) :measured "…")
;;;;   (run-streaming-census-gate)

(in-package #:cl-xml-vocabularies/test)

;;; ------------------------------------------------------------------
;;; Which cases: the catalogue's declaration
;;; ------------------------------------------------------------------

(defun streaming-declared-p (element)
  "Does ELEMENT (a test-set or test-case) declare <feature value=\"streaming\">
   on the satisfied side? satisfied=\"false\" (system-property-013) is a
   case written for a processor WITHOUT the feature: not a streaming case."
  (let ((deps (find-first-child element "dependencies")))
    (and deps
         (some (lambda (f) (and (equal (attr f "value") "streaming")
                                (not (equal (attr f "satisfied") "false"))))
               (find-children deps "feature"))
         t)))

(defun streaming-census-cases-of (ts-root)
  "The test-case elements of the test-set element TS-ROOT that are
   streaming cases: every one when the set declares the feature, else
   those that declare it themselves."
  (let ((set-wide (streaming-declared-p ts-root)))
    (remove-if-not (lambda (tc) (or set-wide (streaming-declared-p tc)))
                   (find-children ts-root "test-case"))))

(defun streaming-census-sets ()
  "Every catalogue test-set with at least one streaming case, in catalogue
   order, as (NAME PATH ROOT CASES)."
  (loop for (name . path) in (parse-catalog)
        for root = (nav:document-element (parse-xml-file path))
        for cases = (streaming-census-cases-of root)
        when cases collect (list name path root cases)))

;;; ------------------------------------------------------------------
;;; Per case: the counters, read around one run
;;; ------------------------------------------------------------------

(defvar *census-counts* nil
  "While a census case runs, a plist of what the encapsulations saw:
   :OPENED stream documents, :XSD-STREAM and :DTD-STREAM validating taps
   attached to one, :TREE-VALIDATIONS.")

(defun %census-tap-kind (tap)
  (flet ((of (name package)
           (let* ((s (find-symbol name package)) (c (and s (find-class s nil))))
             (and c (typep tap c)))))
    (cond ((of "XSD-VALIDATING-TAP" "CL-XML-VOCABULARIES/XSD") :xsd-stream)
          ((of "DTD-VALIDATING-TAP" "CL-XML-VOCABULARIES/DOM") :dtd-stream))))

(defun %census-degrade-kind (ctx)
  ":WHOLE-DOCUMENT when the degrade on CTX snapshots the document node or
   the document element — a stream node at depth 0 or 1 — else NIL."
  (let ((node (cl-xml-vocabularies/xslt::transform-context-context-node ctx)))
    (and (nav:stream-node-p node) (<= (nav:stn-depth node) 1) :whole-document)))

(defparameter +census-encapsulations+
  '((cl-xml-vocabularies/dom:open-stream-document . :opened)
    (cl-xml-vocabularies/dom:stream-add-fold-tap . :tap)
    (cl-xml-vocabularies/xsd:validate-instance . :tree-validations)
    (cl-xml-vocabularies/xslt::stream-degrade-context . :degrade)
    (cl-xml-vocabularies/xslt::stream-snapshot . :snapshot)
    (cl-xml-vocabularies/xslt::%sw-new-capture . :capture)
    (note-case-value . :value))
  "What the census counts, by the function that does it. A degrade's
   snapshot whose context is the document node or the document element
   (depth 0 or 1) holds the whole document: :WHOLE-DOCUMENT (FR,
   2026-10-21; XSLT 3.0 §19.10's test, memory `for practical purposes
   independent of the size of the source document'). The walk's OWN copies
   of the document node or element — a snapshot of the context node taken
   as a kernel's copy, outside any degrade, and a capture of a copied
   element — hold it too, with no degrade: :WHOLE-COPY (internal record of 2026-12-02 S1, the
   blind spot of docs/backlog/full-streaming.xhtml S1: a variable bound to
   snapshot(/) held the whole document unseen). The value the driver notes
   for the case register (NOTE-CASE-VALUE: the raw result, else the result
   tree, as the assertions see it) is kept, not counted: :VALUE, the row's
   :MD5 (internal record of 2026-12-07, decision of 2026-12-07).")

(defvar *census-in-degrade* nil
  "True inside a degrade (STREAM-DEGRADE-CONTEXT): its snapshot is counted
   as :WHOLE-DOCUMENT, not again as :WHOLE-COPY.")

(defun %census-whole-copy-kind (key args)
  ":WHOLE-COPY when the call ARGS of the :SNAPSHOT or :CAPTURE function is
   the walk's own copy of the document node or the document element — a
   stream node at depth 0 or 1 — outside a degrade; a capture under
   absorption (a string value, not a copy) is not one. Else NIL."
  (flet ((shallow-p (node) (and (nav:stream-node-p node) (<= (nav:stn-depth node) 1))))
    (and (not *census-in-degrade*)
         (ecase key
           (:snapshot (shallow-p (first args)))
           (:capture (and (not (eq (cl-xml-vocabularies/xslt::sw-usage (first args)) :absorption))
                          (shallow-p (second args)))))
         :whole-copy)))

(defun call-with-census-counting (thunk)
  "THUNK with +CENSUS-ENCAPSULATIONS+ in place, removed whatever happens."
  (unwind-protect
       (progn
         (loop for (fn . key) in +census-encapsulations+
               do (let ((key key))
                    (sb-int:encapsulate
                     fn 'streaming-census
                     (lambda (f &rest args)
                       (when *census-counts*
                         (let ((k (case key
                                    (:tap (%census-tap-kind (second args)))
                                    (:degrade (%census-degrade-kind (first args)))
                                    ((:snapshot :capture) (%census-whole-copy-kind key args))
                                    (:value (setf (getf *census-counts* :value) (list (first args)))
                                     nil)
                                    (t key))))
                           (when k (incf (getf *census-counts* k 0)))))
                       (if (eq key :degrade)
                           (let ((*census-in-degrade* t)) (apply f args))
                           (apply f args))))))
         (funcall thunk))
    (loop for (fn) in +census-encapsulations+
          do (sb-int:unencapsulate fn 'streaming-census))))

(defun census-count-opened (thunk)
  "(values OPENED VALUE): the stream documents THUNK opened, and its value."
  (let ((*census-counts* (list :opened 0)))
    (let ((v (call-with-census-counting thunk)))
      (values (getf *census-counts* :opened 0) v))))

(defun census-count-whole-document (thunk)
  "(values WHOLE-DOCUMENT VALUE): the degrades THUNK took whose snapshot
   held the whole document (%CENSUS-DEGRADE-KIND), and its value."
  (let ((*census-counts* (list :opened 0)))
    (let ((v (call-with-census-counting thunk)))
      (values (getf *census-counts* :whole-document 0) v))))

(defun %census-reason (reason)
  "REASON with its white space collapsed: a reason that prints an IR list
   breaks lines by the pretty printer's margin, which no census should
   depend on."
  (let ((out (make-string-output-stream)) (space nil))
    (loop for ch across (princ-to-string reason)
          do (if (member ch '(#\Space #\Newline #\Tab #\Return))
                 (setf space t)
                 (progn (when space (write-char #\Space out)) (setf space nil)
                        (write-char ch out))))
    (string-trim " " (get-output-stream-string out))))

(defparameter +census-driver-reasons+
  '((:held-validated . "driver: a validated principal source read as a tree")
    (:held-xinclude . "driver: an XIncluded principal source read as a tree")
    (:selection . "driver: a selection over a streamed principal source read as a tree"))
  "The harness's holds of a source the catalogue declares streaming=\"true\"
   (*XSLT30-STREAM-ROUTE*), as reasons beside the engine's.")

(defun census-why (opened route result expected-codes)
  "Why a case did not stream (NIL when it did): :DRIVER-HELD (the harness
   read a declared-streaming source as a tree), :STATIC-ERROR (the case
   expects a static error and got it: XSLT 3.0 §19.10 refuses a construct
   that is not guaranteed-streamable before anything runs), :SKIP, or
   :NOT-REQUESTED (no streamable mode or source-document ran: XSLT 3.0
   §27.5 obliges streaming only where it is requested)."
  (cond ((plusp opened) nil)
        ((eq result :skip) :skip)
        ((assoc route +census-driver-reasons+) :driver-held)
        ((and (eq result :pass)
              (some (lambda (c) (search "XTSE" c)) expected-codes))
         :static-error)
        (t :not-requested)))

(defun census-value-md5 (noted)
  "The row's :MD5: NOTED, a list of the value NOTE-CASE-VALUE was given (NIL
   when the case noted none — a static error, a raise, a skip), as the MD5
   of its CASE-VALUE-RENDERING in UTF-8, 32 lower-case hex digits; NIL for
   no value. The digest internal record of 2026-12-02 added to the census and internal record of 2026-12-07's
   re-print lost (internal record of 2026-12-07, decision of 2026-12-07): a re-measure that keeps every
   other column can still say whether a case's output moved."
  (when noted
    (require :sb-md5)
    (format nil "~(~{~2,'0x~}~)"
            (coerce (uiop:symbol-call :sb-md5 :md5sum-sequence
                                      (sb-ext:string-to-octets (case-value-rendering (first noted))
                                                               :external-format :utf-8))
                    'list))))

(defun census-measure-case (set ts-root tc ts-dir)
  "One census row: (NAME :SET SET :RESULT R :OPENED N :WHY W :DEGRADES
   ((REASON . EVENTS) …) :XSD-STREAM N :DTD-STREAM N :TREE-VALIDATIONS N
   :WHOLE-DOCUMENT N :WHOLE-COPY N :MD5 M), M the digest of the case's
   output (CENSUS-VALUE-MD5)."
  (cl-xml-vocabularies/xslt::reset-stream-counters)
  (let* ((*census-counts* (list :opened 0))
         (*xslt30-stream-route* nil)
         (result (multiple-value-bind (ok) (test-dependencies-ok-p ts-root)
                   (if ok
                       (handler-case (run-single-test-case ts-root tc ts-dir)
                         (error () :fail))
                       :skip)))
         (degrades (loop for (r . n) in (getf (cl-xml-vocabularies/xslt::stream-counters) :degrades)
                         collect (cons (%census-reason r) n)))
         (driver (cdr (assoc *xslt30-stream-route* +census-driver-reasons+)))
         (opened (getf *census-counts* :opened 0)))
    (when driver (push (cons driver 1) degrades))
    (list (attr tc "name") :set set :result result :opened opened
          :why (census-why opened *xslt30-stream-route* result (expected-error-codes tc))
          :degrades (sort degrades #'string< :key #'car)
          :xsd-stream (getf *census-counts* :xsd-stream 0)
          :dtd-stream (getf *census-counts* :dtd-stream 0)
          :tree-validations (getf *census-counts* :tree-validations 0)
          :whole-document (getf *census-counts* :whole-document 0)
          :whole-copy (getf *census-counts* :whole-copy 0)
          :md5 (census-value-md5 (getf *census-counts* :value)))))

(defun measure-streaming-census (&key sets)
  "The census rows for every streaming case (or those of the set names
   SETS), in catalogue order."
  (call-with-census-counting
   (lambda ()
     (loop for (name path root cases) in (streaming-census-sets)
           when (or (null sets) (member name sets :test #'equal))
             nconc (let ((ts-dir (make-pathname :defaults path :name nil :type nil))
                         (heddle:*regex-dialect* (test-set-regex-dialect root))
                         (*current-test-set-name* name)
                         (*greedy-tally* (cons 0 0)))
                     (mapcar (lambda (tc) (census-measure-case name root tc ts-dir)) cases))))))

;;; ------------------------------------------------------------------
;;; The summary: the ceilings
;;; ------------------------------------------------------------------

(defun census-ceilings (rows)
  "((REASON :CASES N :EVENTS M) …), most cases first, then by name."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (row rows)
      (loop for (r . n) in (getf (cdr row) :degrades)
            do (let ((cell (or (gethash r table) (setf (gethash r table) (list 0 0)))))
                 (incf (first cell)) (incf (second cell) n))))
    (sort (loop for r being the hash-keys of table using (hash-value (c e))
                collect (list r :cases c :events e))
          (lambda (a b) (or (> (third a) (third b))
                            (and (= (third a) (third b)) (string< (first a) (first b))))))))

(defun %census-tally (rows key)
  (let ((alist '()))
    (dolist (row rows)
      (let ((v (getf (cdr row) key)))
        (let ((cell (assoc v alist))) (if cell (incf (cdr cell)) (push (cons v 1) alist)))))
    (sort alist #'> :key #'cdr)))

(defparameter +census-spec-held-cases+
  '(("XSLT 3.0 §11.9.2 Deep Copy: `The xsl:copy-of instruction can be used to construct a copy of a sequence of nodes … with each new node containing copies of all the children, attributes, and (by default) namespaces of the original node, recursively' — under xsl:source-document the context is the document node, so a validated or typed copy of `.' or `*' IS the whole document, held as a value"
     "si-copy-of-101" "si-copy-of-102" "si-copy-of-105" "si-copy-of-106" "si-copy-of-107"
     "si-copy-of-108" "si-copy-of-109" "si-copy-of-110" "si-copy-of-121" "si-copy-of-122"
     "si-copy-of-125" "si-copy-of-126" "si-copy-of-127" "si-copy-of-128")
    ("XSLT 3.0 §18.4 fn:snapshot: `For parentless nodes, the effect of snapshot($x) is identical to the effect of copy-of($x)' — under xsl:source-document the context is the document node, which is parentless, so `snapshot(.)' IS a copy of the whole document, held as a value (S1, the x86-64 Linux machine day13, 2026-10-24)"
     "sf-snapshot-0311"))
  "Whole-document cases whose snapshot the specification makes the answer,
   each group under its citation, read case by case (the x86-64 Linux machine day8,
   2026-10-22). CENSUS-SUMMARY counts them apart
   (:WHOLE-DOCUMENT-SPEC-HELD): the drain's remaining work is
   :WHOLE-DOCUMENT less these. A case is named here only when every
   whole-document degrade it takes is of this kind. G13 (the x86-64 Linux machine day9,
   2026-10-22) took si-copy-of-111, -112 and -115 off the list: a
   validated xsl:copy-of of copy-of(/*/*) copies each child of the
   document element, which the walk now delivers one at a time, so it
   never was the whole document — booked here, it had read as correct.")

(defun census-summary (rows)
  "The census's totals: sets, cases, results, routes, why, validation, and
   the cases holding the whole document in a degrade — and of those, the
   ones the specification makes correct (+CENSUS-SPEC-HELD-CASES+). A
   count a row does not carry is zero."
  (flet ((count-if* (pred) (count-if pred rows))
         (g (row k) (getf (cdr row) k))
         (n (row k) (or (getf (cdr row) k) 0)))
    (list :sets (length (remove-duplicates (mapcar (lambda (r) (g r :set)) rows) :test #'equal))
          :cases (length rows)
          :results (%census-tally rows :result)
          :streamed (count-if* (lambda (r) (plusp (n r :opened))))
          :why (remove nil (%census-tally rows :why) :key #'car)
          :degrading (count-if* (lambda (r) (g r :degrades)))
          :whole-document (count-if* (lambda (r) (plusp (n r :whole-document))))
          :whole-document-spec-held
          (count-if* (lambda (r)
                       (and (plusp (n r :whole-document))
                            (some (lambda (group) (member (first r) (rest group) :test #'string=))
                                  +census-spec-held-cases+))))
          ;; the walk's own copies of the document, no degrade (internal record of 2026-12-02)
          :whole-copy (count-if* (lambda (r) (plusp (n r :whole-copy))))
          :validation
          (list :xsd-stream (count-if* (lambda (r) (plusp (n r :xsd-stream))))
                :dtd-stream (count-if* (lambda (r) (plusp (n r :dtd-stream))))
                :tree (count-if* (lambda (r) (plusp (n r :tree-validations))))
                :xsd-stream-and-degraded (count-if* (lambda (r) (and (plusp (n r :xsd-stream)) (g r :degrades))))))))

;;; ------------------------------------------------------------------
;;; The XQuery side, measured
;;; ------------------------------------------------------------------

(defparameter +census-xquery-sets+
  '("fn/doc.xml" "fn/parse-xml.xml" "fn/parse-xml-fragment.xml" "fn/collection.xml"
    "fn/uri-collection.xml" "fn/doc-available.xml")
  "The QT3 sets of the functions through which an XQuery or XPath reads a
   document: if any path streamed, it would be one of these.")

(defun census-xquery-side ()
  "(:SETS N :CASES-RUN N :STREAM-DOCUMENTS-OPENED N): the QT3 sets above
   run with the XQuery band on, every stream document opened counted."
  (let ((*census-counts* (list :opened 0)) (run 0))
    (call-with-census-counting
     (lambda ()
       (let ((*qt3-run-xquery-band* t))
         (dolist (f +census-xquery-sets+)
           (incf run (or (ignore-errors
                          (values (run-qt3-test-set (corpus-cache:corpus-root :qt3tests f))))
                         0))))))
    (list :sets (length +census-xquery-sets+) :cases-run run
          :stream-documents-opened (getf *census-counts* :opened 0))))

;;; ------------------------------------------------------------------
;;; The artifact
;;; ------------------------------------------------------------------

(defun streaming-census-path ()
  (asdf:system-relative-pathname "cl-xml-vocabularies" "test/streaming-census.sexp"))

(defun write-streaming-census (rows &key (path (streaming-census-path)) (measured "unstated")
                                         (xquery-side (census-xquery-side)))
  "Print the census of ROWS to PATH: the header, the summary, the
   CEILINGS, and one line per case, its output's :MD5 with it
   (CENSUS-MEASURE-CASE). Re-measure and re-print; never edit."
  (with-open-file (s path :direction :output :if-exists :supersede :external-format :utf-8)
    (with-standard-io-syntax
      (let ((*print-pretty* nil) (*print-readably* nil))
        (format s ";;;; test/streaming-census.sexp — the streaming cases of the XSLT 3.0 catalogue (test/streaming-census.lisp).~%")
        (format s ";;;; Measured ~a. Printed by WRITE-STREAMING-CENSUS; do not edit by hand — re-measure and re-print.~%" measured)
        (format s ";;;; :CEILINGS hold each reason's case and event counts (docs/backlog/full-streaming.xhtml, F0).~%")
        (format s ";;;; A case's :MD5 digests its output as the assertions saw it (CENSUS-VALUE-MD5); NIL, no output.~%")
        (format s "(:corpus :xslt30-test~% :measured ~s~% :summary ~s~% :xquery-side ~s~% :sets ~s~% :ceilings~% (~%"
                measured (census-summary rows) xquery-side
                (remove-duplicates (mapcar (lambda (r) (getf (cdr r) :set)) rows) :test #'equal :from-end t))
        (dolist (c (census-ceilings rows)) (format s "  ~s~%" c))
        (format s " )~% :cases~% (~%")
        (dolist (row rows) (format s "  ~s~%" row))
        (format s " ))~%"))))
  path)

(defun read-streaming-census (&optional (path (streaming-census-path)))
  (with-open-file (s path :external-format :utf-8)
    (with-standard-io-syntax (let ((*read-eval* nil)) (read s)))))

;;; ------------------------------------------------------------------
;;; The judgement: ceilings, new reasons, pass -> fail
;;; ------------------------------------------------------------------

(defun streaming-census-judge (booked rows)
  "Judge measured ROWS against the BOOKED census plist. Returns a list of
   (OK LABEL DETAIL): one per booked ceiling (red when its case or event
   count rose), one per reason the booking does not hold (red), one for
   the booked passes (red naming each that no longer passes), and one
   listing the ceilings that fell (green: re-print to lower them)."
  (let* ((ceilings (getf booked :ceilings))
         (measured (census-ceilings rows))
         (findings '()) (fell '()))
    (dolist (c ceilings)
      (destructuring-bind (reason &key cases events) c
        (let* ((m (find reason measured :key #'first :test #'string=))
               (mc (if m (getf (cdr m) :cases) 0))
               (me (if m (getf (cdr m) :events) 0)))
          (when (or (< mc cases) (< me events)) (push reason fell))
          (push (list (and (<= mc cases) (<= me events))
                      (format nil "ceiling ~a" reason)
                      (format nil "cases ~d/~d events ~d/~d" mc cases me events))
                findings))))
    (dolist (m measured)
      (unless (find (first m) ceilings :key #'first :test #'string=)
        (push (list nil (format nil "new reason ~a" (first m))
                    (format nil "cases ~d events ~d, not booked" (getf (cdr m) :cases) (getf (cdr m) :events)))
              findings)))
    (let ((lost (loop for b in (getf booked :cases)
                      for m = (find (first b) rows :key #'first :test #'string=)
                      when (and (eq (getf (cdr b) :result) :pass)
                                (or (null m) (not (eq (getf (cdr m) :result) :pass))))
                        collect (first b))))
      (push (list (null lost) "booked passes still pass" (format nil "~d lost~@[: ~{~a~^ ~}~]" (length lost) lost))
            findings))
    (push (list t "ceilings that fell (re-print to lower)" (format nil "~d~@[: ~{~a~^; ~}~]" (length fell) (reverse fell)))
          findings)
    ;; the cases holding the whole document in a degrade (FR), a ceiling
    ;; once booked
    (let ((cap (getf (getf booked :summary) :whole-document)))
      (when cap
        (let ((n (getf (census-summary rows) :whole-document)))
          (push (list (<= n cap) "ceiling: cases snapshotting the whole document"
                      (format nil "~d/~d" n cap))
                findings))))
    ;; the walk's own whole-document copies (internal record of 2026-12-02): a ceiling, and the
    ;; column still SEES each case booked in it — a counter that went blind
    ;; reads 0 everywhere and would pass the ceiling alone
    (let ((cap (getf (getf booked :summary) :whole-copy)))
      (when cap
        (let ((n (getf (census-summary rows) :whole-copy))
              (unseen (loop for b in (getf booked :cases)
                            for m = (find (first b) rows :key #'first :test #'string=)
                            when (and m (plusp (or (getf (cdr b) :whole-copy) 0))
                                      (zerop (or (getf (cdr m) :whole-copy) 0)))
                              collect (first b))))
          (push (list (<= n cap) "ceiling: cases the walk copies the whole document in"
                      (format nil "~d/~d" n cap))
                findings)
          (push (list (null unseen) "booked whole-copy cases still counted"
                      (format nil "~d unseen~@[: ~{~a~^ ~}~]" (length unseen) unseen))
                findings))))
    (nreverse findings)))

(defun run-streaming-census-gate (&key (rows nil rows-p) (booked (read-streaming-census)) verbose)
  "The gate suite: measure the census (or judge ROWS) against the booked
   artifact, with a CONTROL first — one planted reason and one planted
   pass->fail must each come back red, or the zero below means nothing.
   Returns (values PASS FAIL)."
  (format t "~&--- streaming census: ceilings by reason (F0) ---~%")
  (let ((pass 0) (fail 0))
    (flet ((check (ok label detail)
             (if ok (incf pass) (incf fail))
             (when (or verbose (not ok)) (format t "  ~:[FAIL~;ok  ~] ~a — ~a~%" ok label detail))))
      ;; the control, on a literal booking
      (let* ((b (list :ceilings '(("r" :cases 1 :events 1))
                      :cases '(("c" :set "s" :result :pass :degrades (("r" . 1))))))
             (planted (streaming-census-judge b '(("c" :set "s" :result :fail :degrades (("r" . 1) ("q" . 1)))))))
        (check (and (find-if (lambda (f) (and (not (first f)) (search "new reason q" (second f)))) planted)
                    (find-if (lambda (f) (and (not (first f)) (search "booked passes" (second f)))) planted))
               "CONTROL: a planted reason and a planted pass->fail are red" ""))
      (let ((rows (if rows-p rows (measure-streaming-census))))
        (format t "  ~s~%" (census-summary rows))
        (dolist (f (streaming-census-judge booked rows))
          (apply #'check f))))
    (format t "  streaming census: ~d pass, ~d fail~%" pass fail)
    (values pass fail)))

(defparameter +streaming-drain-memory-proofs+
  '(("G1" :select "empty(account/t[@v = '-1'])")
    ("F1" :select "empty(account/t ! (if (string(.) = '-1') then 1 else ()))")
    ("F2" :claim "F2")
    ("GV" :claim "GV")
    ("GR1" :claim "GR1")
    ("G2" :select "sum(account/t/@v)")
    ("G3" :select "<xsl:copy-of select='count(account/t)'/>")
    ("G4" :select "sum(account/t/n/string-length())")
    ("G5" :select "count((account/t, 1))")
    ("G6" :select "sum(account/t/n/../@v)")
    ("G7" :select "account/t instance of element(t)+")
    ("G8" :select "/account/t[1] ! (if (n) then 0 else 1)")
    ("G9" :select "count(account/t ! (n, 1))")
    ("G10" :select "sum(//m/text() ! string-length(.))")
    ("G11" :select "sum(account/t/@v except ())")
    ("G12" :select "count((account/t)[position() mod 2 = 0])")
    ("G13" :select "<xsl:for-each select='copy-of(account/t)'><xsl:if test=\"n = 'row 0'\">x</xsl:if></xsl:for-each>")
    ("G14" :select "count(tail(account/t)/m)")
    ("G15" :select "sum(account/t/@v treat as attribute(v)*)")
    ("G16" :select "<xsl:variable name='g' as='element()*'><g/></xsl:variable><xsl:value-of select='count(account/t union $g)'/>")
    ("G17" :select "<xsl:variable name='c' select='true()'/><xsl:value-of select='count(if ($c) then account/t else ())'/>")
    ("G18" :select "<xsl:variable name='g' as='element()*'><g/><h/></xsl:variable><xsl:value-of select='count(insert-before($g, 2, account/t))'/>")
    ("G19" :select "<xsl:variable name='c' select='false()'/><xsl:value-of select='count(if ($c) then account/t else account/t/n)'/>")
    ("G20" :select "count(account/t union account/t/n)")
    ("C1" :select "<xsl:variable name='g' as='element()'><g/></xsl:variable><xsl:value-of select='count((account/t/n/parent::*, $g) ! name())'/>")
    ("S1" :select "count(snapshot(account/t/n)/ancestor::account)")
    ("G22" :select "sum(account/t/n ! ancestor::* ! @v ! number(.))")
    ("G23" :select "sum(account/t ! count(ancestor-or-self::*/namespace::*))")
    ("G25" :select "<xsl:function name='Q{urn:g25}depth' as='xs:integer' streamability='inspection'><xsl:param name='n' as='node()'/><xsl:sequence select='count($n/ancestor-or-self::*)'/></xsl:function>sum(account/t ! Q{urn:g25}depth(.))")
    ("G24" :select "(if (account/t[@v = '-1']) then 0 else 1) ! (. + 1)")
    ("G26" :select "count(account/t/n ! ancestor::*)")
    ("A1" :select "count([account/t/@v/data(), 0]?*[position() mod 2 = 0])")
    ("L1" :select "<xsl:function name='Q{urn:l1}add' as='xs:decimal'><xsl:param name='a' as='xs:decimal'/><xsl:param name='b' as='xs:decimal'/><xsl:sequence select='$a + $b'/></xsl:function>fold-left(account/t/@v/data(), 0, Q{urn:l1}add#2)")
    ("T2" :select "count(account/t ! tokenize(., ' ')[position() mod 2 = 0])")
    ("CS1" :select "<xsl:copy select='account'><xsl:value-of select='count(t)'/></xsl:copy>")
    ("CS2" :select "<xsl:for-each-group select='account/t' group-adjacent='(position() - 1) idiv 1000'><g><xsl:for-each select='current-group()'><xsl:if test=\"n = 'row 7'\"><xsl:value-of select='@v'/></xsl:if></xsl:for-each></g></xsl:for-each-group>")
    ("CS2g" :select "<xsl:for-each-group select='account/t/copy-of()' group-adjacent='(position() - 1) idiv 1000'><xsl:for-each select=\"current-group()[n = 'row 7']\"><xsl:value-of select='@v'/></xsl:for-each></xsl:for-each-group>")
    ("CS2s" :select "<xsl:element name='o'><xsl:sequence select=\"account/t[@v = '7.07']/m/data()\"/><xsl:on-empty>none</xsl:on-empty></xsl:element>")
    ("STC1" :select "<xsl:for-each-group select='account/t' group-adjacent=\"(position() - 1) idiv 1000, 'k'\" composite='yes'><xsl:value-of select='current-grouping-key()[1], count(current-group())' separator=':'/>;</xsl:for-each-group>")
    ("STC2" :select "count(tail(account/t)[position() mod 2 = 0])")
    ("STC3" :select "sum(for $x in account/t/@v/data() return $x * 2)")
    ("STC4" :select "<xsl:copy-of select=\"count([copy-of(account/t[@v = '7.07']), 0]?1)\"/>")
    ("STC5" :select "<xsl:for-each select=\"account/t\"><xsl:variable name=\"m\" select=\"map{'n': string(n), 'v': string(@v)}\"/><xsl:if test=\"$m?n = 'row 7'\"><xsl:value-of select=\"$m?v\"/></xsl:if></xsl:for-each>")
    ("STC6" :select "<xsl:copy-of select=\"account/t[@v = '7.07']\" validation=\"lax\"/>"))
  "Every drained construct of docs/backlog/full-streaming.xhtml whose proof
   is bounded memory, with the memory gate's evidence for it
   (tools/streaming-memory.lisp): a :SELECT of *GATE-SELECTS*, written
   literally, or a :CLAIM of *GATE-CLAIMS*. P1 (a raising predicate) and FV
   (the validated differential) are not memory proofs; FV is its own
   condition. afl-mp M3, 2026-10-24.")

(defparameter +census-arbitrated-failures+
  '(("system-property-012" :self-report
     "supports-streaming answers \"no\" until done (David, 2026-10-21): the answer this check decides")
    ("sf-reverse-001" :corpus-defect
     "XPath 3.1 §3.3.1.1 Path operator (/): `The resulting node sequence is returned in document order.' — reverse(…)/@id is in document order; the case's description cites bug 24125")
    ("si-fork-953" :corpus-defect
     "XSLT 3.0 §19.8.4.19 Streamability of xsl:for-each-group: group-by and xsl:sort are roaming only `if … the instruction is not a child of xsl:fork', and here it is one; XSLT 3.0 §19.8.4.20 gives the fork that posture, so XTSE3430 is not owed")
    ;; internal record of 2026-12-06 (decision of 2026-12-06), named here by internal record of 2026-12-07: it fails since
    ;; internal record of 2026-12-06, booked in the xslt30 ceilings and the xslt40 ledger
    ("si-result-document-024" :corpus-defect
     "XSLT 3.0 §25.4.1.1 Validation using the [xsl:]validation Attribute: `Any nodes whose validation outcome is a validity property of notKnown are annotated as xs:anyType in the case of an element' — xsl:result-document validation=\"lax\" with no declaration for out, where the case expects xs:untyped")
    ;; internal record plan-1001 (decision of 2026-12-09, David: `Follow the text, book 013'): it fails
    ;; since internal record plan-1001, booked in the xslt30 ceilings and the xslt40 ledger
    ("si-apply-templates-013" :corpus-defect
     "spec:xslt-30#validating-using-validation-attribute: `The value preserve indicates that nodes that are copied will retain their type annotations, but nodes whose content is newly constructed will be annotated as xs:anyType in the case of elements' — the built-in shallow-copy rule is xsl:copy validation=\"preserve\", so its element copy is xs:anyType where the case expects xs:untyped; spec:xslt-30#schema-aware-conformance reads preserve as strip only for a non-schema-aware processor, and the case declares no schema_aware=false dependency")
    ;; si-copy-023 and si-element-023 left (internal record of 2026-11-09 S2, 2026-11-09): their
    ;; :spec-held reading quoted the copy's own xs:anyType and missed the
    ;; enclosing <out>'s strip, which `the new node and each of the
    ;; contained nodes' (spec:xslt-30#validation “Validation”) — they pass
    ("merge-077" :spec-held
     "XTDE2220 before XTDE3490 under the implementation-defined lang=\"sv\" collation (David, 2026-10-06); XPath 3.1 §2.3.1 Kinds of Errors: `any non-empty subset of these errors may be reported'"))
  "The streaming census's failing cases, each with the verdict that keeps it
   from standing against XSLT 3.0 §27.5 Streaming Feature's clause that a
   processor answering \"no\" `must, however, implement the semantics of all
   constructs' (afl-mp M2, 2026-10-24; docs/backlog/full-streaming.xhtml).
   A failing case not named here stands against it.")

(defun %done-census (cases)
  "Condition 1 over the booked census CASES: every degrading case is one
   the specification makes correct (+CENSUS-SPEC-HELD-CASES+)."
  (let* ((held (loop for group in +census-spec-held-cases+ append (rest group)))
         (degrading (remove-if-not (lambda (r) (getf (cdr r) :degrades)) cases))
         (work (remove-if (lambda (r) (member (first r) held :test #'string=)) degrading)))
    (list :holds (null work) :degrading (length degrading)
          :spec-held (- (length degrading) (length work)) :work (length work))))

(defun %done-memory (selects claims suite)
  "Condition 2: every drain of +STREAMING-DRAIN-MEMORY-PROOFS+ has its proof
   among the memory gate's SELECTS or CLAIMS (claim plists), and the memory
   suite's gate result SUITE — (LABEL PASS FAIL …), or NIL when it did not
   run here — is not red."
  (let ((missing (loop for (drain kind text) in +streaming-drain-memory-proofs+
                       unless (if (eq kind :claim)
                                  (find text claims :key (lambda (c) (getf c :claim)) :test #'equal)
                                  (member text selects :test #'string=))
                         collect drain)))
    (list :holds (and (null missing) (not (and suite (plusp (or (third suite) 0)))))
          :drains (length +streaming-drain-memory-proofs+) :missing missing
          :suite (if suite (list (second suite) (third suite)) :not-run))))

(defun %done-feature (cases)
  "Condition 4 over the booked census CASES: no failing case stands against
   XSLT 3.0 §27.5 Streaming Feature's semantics clause — each is named in
   +CENSUS-ARBITRATED-FAILURES+, the self-report among them."
  (let* ((failing (loop for r in cases when (eq (getf (cdr r) :result) :fail) collect (first r)))
         (standing (remove-if (lambda (n) (assoc n +census-arbitrated-failures+ :test #'string=)) failing)))
    (list :holds (null standing) :failing (length failing) :standing standing)))

(defun %memory-gate-tables ()
  "(values SELECTS CLAIMS): tools/streaming-memory.lisp's *GATE-SELECTS*
   and *GATE-CLAIMS*, the file loaded for its tables (nothing measured)."
  (load (merge-pathnames "tools/streaming-memory.lisp"
                         (asdf:system-source-directory :cl-xml-vocabularies)))
  (values (symbol-value (find-symbol "*GATE-SELECTS*" "STREAMING-MEMORY"))
          (symbol-value (find-symbol "*GATE-CLAIMS*" "STREAMING-MEMORY"))))

(defun streaming-done-check (&key (booked (read-streaming-census)) results
                                  (selects nil tables-p) claims)
  "Full streaming's DONE (David, 2026-10-21; docs/backlog/full-streaming.xhtml,
   Distance to done), its four conditions computed in one place:
   :CENSUS, zero degrades except the spec-correct ones (the BOOKED census);
   :MEMORY, every drained construct with its memory proof (the memory
   gate's SELECTS and CLAIMS, by default its own tables, and the
   streaming-memory result among the gate's RESULTS); :FV, the
   validated-stream differential among RESULTS, run and 0 fail; :FEATURE,
   nothing in XSLT 3.0 §27.5 Streaming Feature the census contradicts.
   RESULTS are the gate's (LABEL PASS FAIL …) entries. Returns a plist,
   :DONE true only when all four hold — the integration that reads it true
   flips supports-streaming. afl-mp M3, 2026-10-24."
  (multiple-value-bind (selects claims)
      (if tables-p (values selects claims) (%memory-gate-tables))
    (let* ((cases (getf booked :cases))
           (fv (assoc "validated-stream-differential" results :test #'equal))
           (conditions
             (list :census (%done-census cases)
                   :memory (%done-memory selects claims
                                         (assoc "streaming-memory" results :test #'equal))
                   :fv (list :holds (and fv (eql 0 (third fv)) t)
                             :suite (if fv (list (second fv) (third fv)) :not-run))
                   :feature (%done-feature cases))))
      (list* :done (loop for (nil c) on conditions by #'cddr always (getf c :holds))
             :holding (loop for (nil c) on conditions by #'cddr count (getf c :holds))
             conditions))))

(defun run-streaming-done-report (&key results)
  "The gate's done REPORT (David, 2026-10-21: the integration where all four
   read true flips supports-streaming): STREAMING-DONE-CHECK printed with its
   counts. Never a red for what it says: (values 1 0) when it reads MET, a
   NAMED SKIP (values 0 0 1) while it reads NOT MET — the skip line says so
   and how many of the four hold — and (values 0 1) only when it could not
   be computed at all. Until 2026-11-09 NOT MET was (values 1 0), a pass the
   gate's total counted for a condition that did not hold (internal record of 2026-11-09,
   review G4)."
  (format t "~&--- streaming done (four conditions) ---~%")
  (handler-case
      (let ((d (streaming-done-check :results results)))
        (format t "  STREAMING-DONE: ~:[NOT MET~;MET — flip supports-streaming~], ~d of 4 hold~%"
                (getf d :done) (getf d :holding))
        (loop for key in '(:census :memory :fv :feature)
              do (format t "    ~(~a~): ~:[no~;yes~]  ~s~%" key (getf (getf d key) :holds)
                         (loop for (k v) on (getf d key) by #'cddr
                               unless (eq k :holds) append (list k v))))
        (cond ((getf d :done) (values 1 0))
              (t (format t "  streaming-done: skip 1 — NOT MET (~d of 4 hold); a report, counted as neither pass nor fail~%"
                         (getf d :holding))
                 (values 0 0 1))))
    (error (e)
      (format t "  STREAMING-DONE: could not be computed: ~a~%" e)
      (values 0 1))))
