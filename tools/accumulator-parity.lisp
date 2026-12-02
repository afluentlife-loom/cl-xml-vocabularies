;;;; tools/accumulator-parity.lisp — one accumulator tap, two drivers, the same values
;;;;
;;;; David's parity check (docs/backlog/streamed-validation.xhtml, Layer T,
;;;; "The parity check (David's self-reference)"): streamed XSLT accumulators
;;;; are a FOLD TAP, so the STREAM driver (STREAM-ADD-FOLD-TAP) and the TREE
;;;; driver (TREE-DRIVE-FOLD-TAP) of the same ACCUMULATOR-TAP must give the
;;;; same before- and after-value at every node. Every case of the XSLT 3.0
;;;; and XSLT 4.0 `accumulator' sets runs twice — streamed (*STREAM-EXECUTION*
;;;; T) and on a tree (NIL) — while every step of every accumulator is
;;;; recorded at MAKE-ACCUMULATOR-STEPPER, the one owner of the fold's steps;
;;;; stream taps are paired with tree taps by (accumulator, document, root)
;;;; and compared value by value. A value is fingerprinted by content (a map
;;;; by its entries, a node by kind and name, a poison by its code).
;;;;
;;;; Written as a measurement in afl-st ST2 (2026-10-19), where it found the
;;;; stream side wrong at accumulator-053/-054 (a free-ranging rule
;;;; reordered by the degrade; fixed in ACCUMULATOR-RULE-VALUE, XSLT 3.0
;;;; §18.2.9), and made a gate suite in afl-sw SW2 so the parity holds.
;;;;
;;;; The suite's cells, for the gate (CHECK):
;;;;   CONTROL  a value planted into one stream step must come back as exactly
;;;;            one mismatch, naming its case — the instrument can see a
;;;;            difference, or its zero below means nothing;
;;;;   per set  0 mismatches, no stream tap longer than its tree partner; at
;;;;            least +MIN-COMPARED+'s node values compared (a recorder that
;;;;            recorded nothing would otherwise agree with everything) and
;;;;            pairs on the STREAM driver (a streamed route that silently
;;;;            ran on a tree both times would agree with itself).
;;;;
;;;;   sbcl --dynamic-space-size 3072 --non-interactive \
;;;;        --eval '(asdf:load-system :cl-xml-vocabularies/impl)' \
;;;;        --eval '(ql:quickload "cl-xml-vocabularies/test" :silent t)' \
;;;;        --load tools/accumulator-parity.lisp \
;;;;        --eval '(accumulator-parity:check :verbose t)'
;;;;
;;;; CHECK returns (values PASS FAIL) over its cells. The stepper is
;;;; encapsulated only for the duration of CHECK (or RUN-SET), so no other
;;;; suite in the gate image pays for the recording.

(unless (find-package "CL-XML-VOCABULARIES/XSLT")
  (asdf:load-system "cl-xml-vocabularies/impl"))
(unless (find-package "CL-XML-VOCABULARIES/TEST")
  (asdf:load-system "cl-xml-vocabularies/test"))

(defpackage #:accumulator-parity
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom)
                    (#:xslt #:cl-xml-vocabularies/xslt)
                    (#:xm #:cl-xml-vocabularies/xdm-map)
                    (#:test #:cl-xml-vocabularies/test))
  (:export #:check #:run-set #:compare-taps #:+min-compared+))

(in-package #:accumulator-parity)

(defparameter +min-compared+
  '(("3.0" 9815 54) ("4.0" 9815 54))
  "Per catalogue: (VERSION COMPARED STREAM-DRIVEN) — at least COMPARED node
   values compared, and at least STREAM-DRIVEN pairs whose streamed run was
   on the STREAM driver. The floors below which 0 mismatches is a recorder
   that saw too little, or a streamed route that silently ran on a tree
   both times, not agreement. MEASURED (afl-sw SW2, 2026-10-19, tip of
   play/afl-sw): 9,815 values and 54 stream-driven pairs of 137 on each —
   9,815 is the figure afl-st ST2 measured. Raise them when the sets grow;
   a fall is a lost case or a lost recording, to be explained, not booked.")

(defvar *log* nil
  "While recording: stepper wrapper → (DRIVER KEY . reversed steps).")

(defvar *plant* nil
  "The CONTROL cell's plant: (CASE . N) puts a value no accumulator makes
   into the Nth recorded step of case CASE's STREAMED run (whichever driver
   that run's tap is on).")

(defvar *case* nil "The case being recorded.")

(defun %name (n)
  (and (member (nav:node-type n) '(:element :processing-instruction :attribute))
       (nav:local-name n)))

(defun %fingerprint (v)
  "V by content, so the two drivers' values compare with EQUAL."
  (if (listp v) (mapcar #'%fingerprint-1 v) (%fingerprint-1 v)))

(defun %fingerprint-1 (v)
  (cond ((nav:node-p v) (list :node (nav:node-type v) (%name v)))
        ((xm:xdm-map-p v)
         (sort (mapcar (lambda (k) (list (%fingerprint k) (%fingerprint (xm:map-lookup v k))))
                       (xm:map-key-list v))
               #'string< :key #'prin1-to-string))
        ((xslt::accumulator-poison-p v)
         (let ((m (princ-to-string (xslt::accumulator-poison-condition v))))
           (list :poison (or (cl-ppcre:scan-to-strings "[A-Z]{4}[0-9]{4}" m) m))))
        (t (handler-case (format nil "~a/~a" (type-of v) v)
             (error () (list :unprintable (type-of v)))))))

(defun %key (decl root)
  "A tap's pairing key: the accumulator, its document's base URI and root."
  (list (and decl (princ-to-string (xslt::xslt-accumulator-name decl)))
        (and root (ignore-errors (princ-to-string (nav:base-uri root))))
        (and root (nav:node-type root)) (and root (%name root))))

(defun %recording-stepper (f decl &rest args)
  "MAKE-ACCUMULATOR-STEPPER's encapsulation: the stepper F makes, wrapped so
   each step's (phase kind name value) is logged under its tap while *LOG*
   is bound."
  (let ((root (second args))
        (step (apply f decl args))
        (key nil))
    (labels ((wrapper (node phase)
               (let ((v (funcall step node phase)))
                 (when *log*
                   (unless key (setf key (%key decl root)))
                   (let* ((streamp (nav:stream-node-p node))
                          (entry (or (gethash #'wrapper *log*)
                                     (setf (gethash #'wrapper *log*)
                                           (list (if streamp :stream :tree) key)))))
                     (push (list (if (eq phase :start) :before :after) (nav:node-type node) (%name node)
                                 (if (and *plant* xslt::*stream-execution* (equal (car *plant*) *case*)
                                          (= (length (cddr entry)) (cdr *plant*)))
                                     ;; through the fingerprint, so a
                                     ;; fingerprint blind to values is
                                     ;; blind to the plant too
                                     (%fingerprint (list :planted v))
                                     (%fingerprint v)))
                           (cddr entry))))
                 v)))
      #'wrapper)))

(defmacro with-recording (() &body body)
  `(progn
     (sb-int:encapsulate 'xslt::make-accumulator-stepper 'accumulator-parity #'%recording-stepper)
     (unwind-protect (progn ,@body)
       (sb-int:unencapsulate 'xslt::make-accumulator-stepper 'accumulator-parity))))

(defun %run-case (ts-root tc ts-dir streamed)
  "The taps one run of TC made: ((DRIVER KEY STEPS) ...)."
  (let ((*log* (make-hash-table :test 'eq))
        (*case* (test::attr tc "name"))
        (xslt::*stream-execution* streamed))
    (handler-case (let ((*standard-output* (make-broadcast-stream)))
                    (test::run-single-test-case ts-root tc ts-dir))
      (error () nil))
    (loop for e being the hash-values of *log*
          collect (list (first e) (second e) (reverse (cddr e))))))

(defun compare-taps (name stream tree stats)
  "Case NAME's taps compared: STREAM the streamed run's, TREE the tree
   run's, each ((DRIVER KEY STEPS) ...). Each streamed-run tap is paired with
   a :TREE tap of the same KEY (positionally within a key) and compared over
   the stream's length — a stream not read to its end is a prefix, so a
   STREAM LONGER than its partner is the disagreement, not a shorter one; the
   first unequal step is a mismatch. A streamed-run tap with no partner is
   UNPAIRED: an accumulator the lazy tree route never read. STATS is a cell
   holding the plist, updated in place."
  (dolist (s stream)
    (incf (getf (car stats) :stream-taps))
    (let ((partner (find-if (lambda (x) (and (eq (first x) :tree) (equal (second x) (second s)))) tree)))
      (if (null partner)
          (incf (getf (car stats) :unpaired))
          (let ((sl (third s)) (tl (third partner)))
            (setf tree (remove partner tree :count 1))
            (incf (getf (car stats) :pairs))
            (when (eq (first s) :stream) (incf (getf (car stats) :stream-driven)))
            (when (> (length sl) (length tl))
              (incf (getf (car stats) :stream-longer))
              (push (list name (second s) :stream-longer (length sl) (length tl))
                    (getf (car stats) :disagreements)))
            (loop for a in sl for b in tl
                  do (incf (getf (car stats) :compared))
                     (unless (equal a b)
                       (incf (getf (car stats) :mismatches))
                       (push (list name (second s) :stream a :tree b) (getf (car stats) :disagreements))
                       (return)))))))
  (incf (getf (car stats) :cases))
  stats)

(defun %compare-case (ts-root tc ts-dir stats)
  "Run TC streamed and on a tree, and compare its taps (COMPARE-TAPS)."
  (compare-taps (test::attr tc "name")
                (%run-case ts-root tc ts-dir t)
                (%run-case ts-root tc ts-dir nil)
                stats))

(defun %set-root (set version)
  "(values TS-ROOT TS-DIR) of SET in the catalogue now bound."
  (declare (ignore version))
  (let* ((ts-path (cdr (assoc set (test::parse-catalog) :test #'equal)))
         (ts-dir (make-pathname :defaults ts-path :name nil :type nil)))
    (values (nav:document-element (test::parse-xml-file ts-path)) ts-dir)))

(defun %in-corpus (version thunk)
  (if (equal version "4.0")
      (test::call-with-xslt40-corpus thunk)
      (funcall thunk)))

(defun %run-set-recorded (set version &key only)
  "SET of the XSLT VERSION (\"3.0\" or \"4.0\") catalogue, every case (or
   the case named ONLY), compared: the stats plist."
  (%in-corpus
   version
   (lambda ()
     (multiple-value-bind (ts-root ts-dir) (%set-root set version)
       (let ((heddle:*regex-dialect* (test::test-set-regex-dialect ts-root))
             (test::*current-test-set-name* set)
             (stats (list (list :cases 0 :stream-taps 0 :pairs 0 :stream-driven 0 :compared 0 :mismatches 0
                                :stream-longer 0 :unpaired 0 :disagreements '()))))
         (test::xslt30-warm-one-time-state)
         (dolist (tc (test::find-children ts-root "test-case"))
           (when (or (null only) (equal only (test::attr tc "name")))
             (%compare-case ts-root tc ts-dir stats)))
         (setf (getf (car stats) :disagreements) (reverse (getf (car stats) :disagreements)))
         (car stats))))))

(defun %ensure-drivers ()
  "Load the XSLT 3.0 driver and the 4.0 corpus door when the image lacks
   them — at the run, not at load, so loading this file for its pure parts
   (COMPARE-TAPS, the fingerprint: the xqueryx pins) loads no driver."
  (let ((root (asdf:system-source-directory :cl-xml-vocabularies)))
    (unless (fboundp (find-symbol "RUN-SINGLE-TEST-CASE" "CL-XML-VOCABULARIES/TEST"))
      (load (merge-pathnames "test/xslt30-driver.lisp" root)))
    (unless (fboundp (find-symbol "CALL-WITH-XSLT40-CORPUS" "CL-XML-VOCABULARIES/TEST"))
      (load (merge-pathnames "test/gate-40.lisp" root)))))

(defun run-set (set &key (version "3.0") only)
  "The parity of SET (VERSION's catalogue): the stats plist — :CASES
   :STREAM-TAPS (the taps of the streamed run) :PAIRS :STREAM-DRIVEN (pairs
   whose streamed-run tap is on the stream driver — a case that is not
   streamable runs on a tree both times) :UNPAIRED (a stream tap the lazy tree route never
   read) :COMPARED :MISMATCHES :STREAM-LONGER :DISAGREEMENTS."
  (%ensure-drivers)
  (with-recording () (%run-set-recorded set version :only only)))

(defun %line (label stats)
  (format t "~&PARITY ~a cases=~d stream-taps=~d paired=~d (stream-driven ~d) unpaired=~d compared=~d mismatches=~d stream-longer=~d~%"
          label (getf stats :cases) (getf stats :stream-taps) (getf stats :pairs) (getf stats :stream-driven)
          (getf stats :unpaired) (getf stats :compared) (getf stats :mismatches)
          (getf stats :stream-longer))
  (dolist (d (getf stats :disagreements))
    (format t "~&  DISAGREE ~s~%" d)))

(defun check (&key verbose (sets '(("accumulator" . "3.0") ("accumulator" . "4.0"))))
  "The gate suite: the CONTROL cell, then each of SETS ((SET . VERSION) ...)
   at 0 mismatches over at least its +MIN-COMPARED+. (values PASS FAIL)."
  (%ensure-drivers)
  (let ((pass 0) (fail 0))
    (flet ((is (label ok)
             (if ok (incf pass) (incf fail))
             (when (or verbose (not ok))
               (format t "~&  ~:[FAIL~;ok  ~] ~a~%" ok label))))
      (with-recording ()
        ;; CONTROL FIRST: a planted stream value is one mismatch, named
        (let ((planted (handler-case
                           (let ((*plant* (cons "accumulator-001" 2)))
                             (%run-set-recorded "accumulator" "3.0" :only "accumulator-001"))
                         (error (e) (list :error (princ-to-string e))))))
          (when verbose (%line "CONTROL accumulator-001 (planted)" planted))
          (is "CONTROL a value planted into one stream step is exactly one mismatch, naming its case"
              (and (eql (getf planted :mismatches) 1)
                   (equal (first (first (getf planted :disagreements))) "accumulator-001"))))
        (loop for (set . version) in sets
              for label = (format nil "~a ~a" version set)
              for stats = (handler-case (%run-set-recorded set version)
                            (error (e) (list :error (princ-to-string e))))
              for (floor driven) = (or (rest (assoc version +min-compared+ :test #'equal)) (list 1 1))
              do (when (or verbose (getf stats :error)) (%line label stats))
                 (is (format nil "~a: the stream and tree drivers agree at every node (0 mismatches, none longer)" label)
                     (and (not (getf stats :error))
                          (eql (getf stats :mismatches) 0)
                          (eql (getf stats :stream-longer) 0)))
                 (is (format nil "~a: at least ~d node values compared (~a)" label floor (getf stats :compared))
                     (and (integerp (getf stats :compared)) (>= (getf stats :compared) floor)))
                 (is (format nil "~a: at least ~d pairs on the stream driver (~a)" label driven (getf stats :stream-driven))
                     (and (integerp (getf stats :stream-driven)) (>= (getf stats :stream-driven) driven))))))
    (values pass fail)))
