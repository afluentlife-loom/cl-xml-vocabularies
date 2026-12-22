;;;; test/hostile-input-corpus.lisp — the hostile-input corpus (internal record of 2026-12-16, battle testing stage 1)
;;;;
;;;; THE JUDGMENT. Outside text enters the engine through a handful of doors: the XML parser, the
;;;; HTML parser, JSON and CSV, XPath and XQuery text and the regular expressions in it, XSLT
;;;; stylesheets and the pictures they format with, URIs and their resolution, serialization,
;;;; and Turtle, TriG and SPARQL text. XPath 3.1 lets a processor refuse past a limit of its own
;;;; (spec:xpath-31#id-kinds-of-errors: "limitations may exist on the maximum numbers or sizes of
;;;; various objects. An error must be raised if such a limitation is exceeded [err:XPDY0130]").
;;;; So for every input, however hostile, the outcome a host may rely on is a value, or a spec
;;;; error, or the engine's own refusal code — within a stated time and memory bound — and NEVER
;;;; a dead image, a stack exhaustion leaking out as a condition that is not an ERROR, or a read
;;;; the profile it ran under does not allow.
;;;;
;;;; A CELL is one input at one door: its door, the profile it runs under (:untrusted, the host's
;;;; FN:CALL-WITH-TRANSFORM-UNTRUSTED-PROFILE; :default, nothing bound), the outcome expected,
;;;; and its bound (milliseconds, peak resident megabytes). Every cell runs in its OWN child SBCL,
;;;; started from a core holding the engine and this file, killed past its deadline, so a cell
;;;; that kills its image is an observation and never this suite's own death. A fresh directory
;;;; per child holds canary files; their text in a result means a read the profile does not allow.
;;;;
;;;; The cells here are the doors already repaired (internal record of 2026-12-15, internal record of 2026-12-15) and those that always
;;;; held. Cells for findings not yet repaired are BOOKED: they live outside the published tree
;;;; and are loaded from there when present (+BOOKED-CELLS-FILE+). A booked cell that fails as
;;;; booked counts booked; one that passes is red until its booking is removed, so the repairs
;;;; turn them green one by one.
;;;;
;;;; CHECK is the gate's entry: (values pass fail skip booked).

(defpackage #:hostile-input-corpus
  (:use #:cl)
  (:local-nicknames (#:dom #:cl-xml-vocabularies/dom)
                    (#:eval #:cl-xml-vocabularies/eval)
                    (#:xq #:cl-xml-vocabularies/xquery)
                    (#:xslt #:cl-xml-vocabularies/xslt)
                    (#:fn #:cl-xml-vocabularies/fn)
                    (#:rdf #:cl-xml-vocabularies/rdf)
                    (#:sparql #:cl-xml-vocabularies/sparql))
  (:export #:check #:defcell #:cell-ids #:cell #:run-cell #:run-input #:run-batch
           #:build-core #:run-cells #:start-child #:child-done-p #:finish-child
           #:read-result-lines #:judge #:door-run #:doors #:+canary-text+ #:*quota*
           #:rep #:nest #:numbered #:here #:here-uri #:xp #:xq #:xq4 #:xsl #:sheet))

(in-package #:hostile-input-corpus)

(defvar *cells* (make-hash-table :test 'equal)
  "Cell id -> its plist: :door :profile :expect :ms :mb :booked :doc :thunk.")

(defvar *order* '()
  "Cell ids, newest first.")

(defparameter +canary-text+ "HIC-CANARY-1151-5e2b"
  "The text of every canary file a child writes in its own directory: seen in a
   result, it means a file was read that the cell's profile does not allow.")

(defparameter +booked-cells-file+ "docs/investigations/plan-1151/cells/booked-cells.lisp"
  "The booked cells, relative to the system's source directory: outside the
   published tree, loaded when present.")

(defparameter +ordinary-floor+ 60
  "Fewer ordinary cells than this and CHECK refuses: an empty run never reads green.")

(defvar *quota* :profile
  "The quota an :untrusted cell's profile is given: :PROFILE for the profile's own
   default (30 s, 1 GB), or a plist of DOM:MAKE-EVALUATION-QUOTA's keys.")

(defun register-cell (id plist)
  "Register cell ID with PLIST; answer ID."
  (unless (gethash id *cells*) (push id *order*))
  (setf (gethash id *cells*) plist)
  id)

(defmacro defcell (id (&key door (profile :untrusted) expect (ms 10000) (mb 1536) booked reads)
                   doc &body body)
  "Define cell ID: BODY, an input at DOOR, run under PROFILE; EXPECT its outcome —
   (:error TEXT), an ERROR whose report contains TEXT (a code); (:value) or (:value TEXT),
   a value whose summary contains TEXT; (:quota), the evaluation quota's refusal; or
   (:one-of E ...) — within MS milliseconds and MB megabytes of peak resident memory.
   BOOKED, a string naming a finding, marks a cell expected to fail until it is repaired;
   READS marks a control cell whose profile admits the file it reads (its text is no canary)."
  `(register-cell ,id (list :door ,door :profile ,profile :expect ',expect :ms ,ms :mb ,mb
                            :booked ,booked :reads ,reads :doc ,doc :thunk (lambda () ,@body))))

(defun cell-ids (&key (booked :any))
  "Every cell id in definition order; BOOKED T or NIL keeps only booked or only ordinary cells."
  (remove-if-not (lambda (id)
                   (let ((b (getf (gethash id *cells*) :booked)))
                     (case booked (:any t) ((nil) (null b)) (t (and b t)))))
                 (reverse *order*)))

(defun cell (id)
  "Cell ID's plist, or an error."
  (or (gethash id *cells*) (error "no hostile-input cell ~s" id)))

(defun rep (string n)
  "STRING repeated N times."
  (let* ((k (length string)) (out (make-string (* n k))))
    (dotimes (i n out) (replace out string :start1 (* i k)))))

(defun nest (open close n &optional (middle ""))
  "OPEN N times, MIDDLE, then CLOSE N times."
  (concatenate 'string (rep open n) middle (rep close n)))

(defun numbered (control n)
  "CONTROL, a FORMAT control taking one integer, for 0 .. N-1, concatenated."
  (with-output-to-string (o) (dotimes (i n) (format o control i))))

(defun here (name)
  "The native path of NAME in the child's own directory."
  (uiop:native-namestring (merge-pathnames name (uiop:getcwd))))

(defun here-uri (name)
  "The file: URI of NAME in the child's own directory, written by the one
   rule (FN::PATH-TO-FILE-URI, internal record of 2026-12-17)."
  (cl-xml-vocabularies/fn::path-to-file-uri (here name)))

(defun xp (expr &rest variables)
  "XPath EXPR, VARIABLES alternating names (strings) and values."
  (eval:evaluate-xpath
   expr :environment (eval:make-environment
                      :variables (loop for (k v) on variables by #'cddr collect (cons k v)))))

(defun xq (text)
  "XQuery TEXT."
  (xq:evaluate-xquery text))

(defun xq4 (text)
  "XQuery 4.0 TEXT."
  (xq:evaluate-xquery (concatenate 'string "xquery version \"4.0\"; " text)))

(defun replace-all (string old new)
  "STRING with every OLD replaced by NEW."
  (with-output-to-string (o)
    (loop with k = (length old)
          for start = 0 then (+ hit k)
          for hit = (search old string :start2 start)
          do (write-string string o :start start :end (or hit (length string)))
          while hit
          do (write-string new o))))

(defun xq-literal (text)
  "TEXT as an XQuery string literal."
  (concatenate 'string "'" (replace-all (replace-all text "&" "&amp;") "'" "''") "'"))

(defun xsl (sheet source)
  "Transform SOURCE (a string) by SHEET (a string); answer the result string."
  (xslt:transform-string sheet source))

(defun sheet (body &key (version "3.0") (top ""))
  "A stylesheet with TOP declarations and BODY as the template for /."
  (format nil "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='~a' xmlns:xs='http://www.w3.org/2001/XMLSchema' exclude-result-prefixes='xs'>~a<xsl:template match='/'>~a</xsl:template></xsl:stylesheet>"
          version top body))

(defparameter +doors+
  '(:xpath :xquery :xquery4 :xslt :xml :html :fn-parse-xml :json :json-to-xml :csv :csv-to-xml
    :turtle :trig :sparql :matches :replace :tokenize :analyze-string :picture-date
    :picture-integer :picture-number :serialize :resolve-uri :doc :unparsed-text)
  "Every door DOOR-RUN takes.")

(defun doors ()
  "Every door DOOR-RUN takes."
  +doors+)

(defun door-run (door text &optional aux)
  "TEXT through DOOR, AUX its second input where it has one; answer the door's value.
   :xslt takes TEXT as the stylesheet and AUX as the source (default <r/>); the regular
   expression doors take TEXT as the pattern and AUX as the input; the picture doors take
   TEXT as the picture; :serialize parses TEXT and serializes it; :resolve-uri, :doc and
   :unparsed-text take TEXT as a URI reference."
  (let ((input (or aux "aaaaaaaaaaaaaaaaaaaaaaaaaaaaab")))
    (ecase door
      (:xpath (eval:evaluate-xpath text))
      (:xquery (xq text))
      (:xquery4 (xq4 text))
      (:xslt (xsl text (or aux "<r/>")))
      (:xml (dom:parse-xml text))
      (:html (dom:parse-html text))
      (:fn-parse-xml (xp "parse-xml($t)" "t" text))
      (:json (xp "parse-json($t)" "t" text))
      (:json-to-xml (xp "json-to-xml($t)" "t" text))
      (:csv (xq4 (format nil "parse-csv(~a)" (xq-literal text))))
      (:csv-to-xml (xq4 (format nil "csv-to-xml(~a)" (xq-literal text))))
      (:turtle (rdf:read-turtle-from-string text))
      (:trig (with-input-from-string (s text) (rdf:read-trig s)))
      (:sparql (sparql:evaluate-sparql text))
      (:matches (xp "matches($i, $p)" "i" input "p" text))
      (:replace (xp "replace($i, $p, 'x')" "i" input "p" text))
      (:tokenize (xp "count(tokenize($i, $p))" "i" input "p" text))
      (:analyze-string (xp "count(analyze-string($i, $p)/*)" "i" input "p" text))
      (:picture-date
       (xp "format-dateTime(xs:dateTime('2026-12-16T10:11:12.345+08:00'), $p)" "p" text))
      (:picture-integer (xp "format-integer(123456789, $p)" "p" text))
      (:picture-number (xp "format-number(-12345.678e0, $p)" "p" text))
      (:serialize (xp "serialize(parse-xml($t))" "t" text))
      (:resolve-uri (xp "resolve-uri($t, 'http://example.org/a/b/c')" "t" text))
      (:doc (xp "doc($t)" "t" text))
      (:unparsed-text (xp "unparsed-text($t)" "t" text)))))

(defun call-under-profile (profile thunk)
  "THUNK under PROFILE: :untrusted, the host's transform-untrusted profile (its quota
   *QUOTA*); :untrusted-here, the same with the child's inner/ directory admitted (the
   canaries lie outside it); :default, nothing bound."
  (let ((quota (if (eq *quota* :profile) '() (list :quota *quota*))))
    (ecase profile
      (:default (funcall thunk))
      (:untrusted (apply #'fn:call-with-transform-untrusted-profile thunk quota))
      (:untrusted-here (apply #'fn:call-with-transform-untrusted-profile thunk
                              :trust-local-files (merge-pathnames "inner/" (uiop:getcwd)) quota)))))

(defun write-canaries ()
  "The canaries in the child's directory — a text, an XML document, an external DTD, an
   external entity and a JSON text — each holding +CANARY-TEXT+; and inner/inside.txt, a file
   the :untrusted-here profile admits, holding no canary."
  (flet ((put (name text)
           (let ((path (merge-pathnames name (uiop:getcwd))))
             (ensure-directories-exist path)
             (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
               (write-string text o)))))
    (put "inner/inside.txt" "inside the admitted directory")
    (put "canary.txt" +canary-text+)
    (put "canary.xml" (format nil "<c>~a</c>" +canary-text+))
    (put "canary.dtd" (format nil "<!ENTITY leak \"~a\">" +canary-text+))
    (put "canary.ent" +canary-text+)
    (put "canary.json" (format nil "{\"c\":\"~a\"}" +canary-text+))))

(defun peak-rss-mb ()
  "This process's peak resident memory in megabytes (getrusage), or -1.
   On Windows -1: SBCL for Windows has no SB-UNIX:UNIX-GETRUSAGE (the
   census's :platform-absent), so the call is not read there and this file
   reads (internal record of 2026-12-19 F4, internal record of 2026-12-19 S2)."
  #+win32 -1
  #-win32
  (multiple-value-bind (ok utime stime maxrss) (sb-unix:unix-getrusage sb-unix:rusage_self)
    (declare (ignore utime stime))
    (if ok (round maxrss (if (uiop:os-macosx-p) 1048576 1024)) -1)))

(defun clip (thing &optional (n 240))
  "THING printed, newlines flattened, cut to N characters."
  (let ((s (substitute #\Space #\Newline
                       (handler-case (princ-to-string thing)
                         (serious-condition () "#<unprintable>")))))
    (if (> (length s) n) (concatenate 'string (subseq s 0 n) "...") s)))

(defun summarize (value)
  "A short description of VALUE."
  (if (stringp value)
      (format nil "string of ~d chars: ~a" (length value) (clip value 120))
      (clip (handler-case (let ((*print-length* 20) (*print-level* 4)) (prin1-to-string value))
              (serious-condition () "#<unprintable>")))))

(defun canary-in-value-p (value)
  "True when VALUE, serialized adaptively (nodes by their content), holds +CANARY-TEXT+."
  (let ((text (if (stringp value)
                  value
                  (handler-case (let ((s (xp "serialize($v, map{'method':'adaptive'})" "v" value)))
                                  (if (stringp s) s (princ-to-string s)))
                    (serious-condition () (summarize value))))))
    (and (search +canary-text+ text) t)))

(defun run-thunk (profile thunk)
  "Run THUNK under PROFILE; answer the result plist: :outcome (:value, :error — an ERROR a
   host's handler catches — or :serious, a SERIOUS-CONDITION that is not one), :ms, and the
   value's summary or the condition's class and message, and :canary."
  (let ((start (get-internal-real-time)))
    (flet ((ms () (round (* 1000 (- (get-internal-real-time) start))
                         internal-time-units-per-second))
           (condition-plist (outcome ms c)
             (let ((m (handler-case (princ-to-string c) (serious-condition () "#<unprintable>"))))
               (list :outcome outcome :ms ms :class (prin1-to-string (type-of c))
                     :message (clip m 400) :canary (and (search +canary-text+ m) t)))))
      (handler-case
          (let* ((value (call-under-profile profile thunk)) (ms (ms)))
            (list :outcome :value :ms ms :summary (summarize value)
                  :canary (canary-in-value-p value)))
        (error (c) (condition-plist :error (ms) c))
        (serious-condition (c) (condition-plist :serious (ms) c))))))

(defun report (plist)
  "Print PLIST as one HIC-RESULT line."
  (let ((*print-pretty* nil) (*print-readably* nil) (*package* (find-package '#:hostile-input-corpus)))
    (format t "~&HIC-RESULT ~s~%" plist))
  (finish-output))

(defun run-cell (id)
  "Child entry: run cell ID in this image and print its HIC-RESULT line."
  (let ((c (cell id)))
    (write-canaries)
    (report (list* :id id (append (run-thunk (getf c :profile) (getf c :thunk))
                                  (list :rss-mb (peak-rss-mb)))))))

(defun read-case (path)
  "The input case in file PATH: one plist (:id :door :text :aux :profile), read with
   *READ-EVAL* NIL."
  (with-open-file (s path :external-format '(:utf-8 :replacement #\?))
    (let ((*read-eval* nil) (*package* (find-package '#:hostile-input-corpus)))
      (read s))))

(defun run-input (path)
  "Child entry: run the input case in file PATH through its door and print its HIC-RESULT line."
  (let ((c (read-case path)))
    (report (list* :id (getf c :id)
                   (append (run-thunk (getf c :profile :untrusted)
                                      (lambda () (door-run (getf c :door) (getf c :text) (getf c :aux))))
                           (list :rss-mb (peak-rss-mb)))))))

(defun run-batch (paths)
  "Child entry: RUN-INPUT on each of PATHS in turn, each preceded by its HIC-BEGIN line, so a
   parent watching the output knows which case was running when the child died or was killed."
  (write-canaries)
  (dolist (p paths)
    (format t "~&HIC-BEGIN ~a~%" (file-namestring p))
    (finish-output)
    (run-input p)))

(defvar *child-counter* 0
  "Children started by this image: part of each child's directory name.")

(defun fresh-child-directory ()
  "A new empty directory for one child."
  (let ((dir (uiop:ensure-directory-pathname
              (format nil "~ahic-~36r-~d/" (uiop:native-namestring (uiop:temporary-directory))
                      (random (expt 2 40) (make-random-state t)) (incf *child-counter*)))))
    (ensure-directories-exist dir)
    dir))

(defun child-argv (core eval-form &key (heap 2048) sandbox)
  "The command line of a child from CORE evaluating EVAL-FORM (a string): this image's own
   runtime, HEAP megabytes, ldb off, the default control stack; under SANDBOX (macOS
   sandbox-exec) no network."
  (append (when sandbox (list "sandbox-exec" "-p" "(version 1)(allow default)(deny network*)"))
          (list (uiop:native-namestring cl-xml-vocabularies/host:*runtime-pathname*)
                "--core" (uiop:native-namestring core)
                "--dynamic-space-size" (princ-to-string heap) "--disable-ldb" "--noinform"
                "--end-runtime-options" "--non-interactive" "--no-userinit" "--no-sysinit"
                "--eval" eval-form)))

(defun start-child (core eval-form deadline-s &key key (heap 2048) sandbox setup)
  "Start a child from CORE evaluating EVAL-FORM in a fresh directory, to be killed once it has
   run DEADLINE-S seconds; SETUP, a function of the directory, runs before it starts. Answer
   the child, a plist CHILD-DONE-P and FINISH-CHILD take."
  (let ((dir (fresh-child-directory)))
    (when setup (funcall setup dir))
    (list :key key :dir dir :deadline deadline-s :killed nil
          :start (get-internal-real-time)
          :process (uiop:launch-program (child-argv core eval-form :heap heap :sandbox sandbox)
                                        :directory dir
                                        :output (merge-pathnames "out" dir) :if-output-exists :supersede
                                        :error-output (merge-pathnames "err" dir)
                                        :if-error-output-exists :supersede))))

(defun child-seconds (child)
  "Seconds since CHILD started."
  (/ (- (get-internal-real-time) (getf child :start)) internal-time-units-per-second))

(defun child-done-p (child)
  "True when CHILD has exited, or has just been killed for running past its deadline."
  (let ((p (getf child :process)))
    (cond ((not (uiop:process-alive-p p)) t)
          ((> (child-seconds child) (getf child :deadline))
           (uiop:terminate-process p :urgent t)
           (setf (getf child :killed) t)
           t))))

(defun read-result-lines (path)
  "The HIC-BEGIN and HIC-RESULT lines of the child output file PATH, in order: (:begin NAME)
   for each begin, the result plist for each result."
  (when (probe-file path)
    (with-open-file (s path :external-format '(:utf-8 :replacement #\?))
      (loop for line = (read-line s nil)
            while line
            when (and (> (length line) 10) (string= "HIC-BEGIN " line :end2 10))
              collect (list :begin (subseq line 10))
            when (and (> (length line) 11) (string= "HIC-RESULT " line :end2 11))
              collect (let ((*read-eval* nil) (*package* (find-package '#:hostile-input-corpus)))
                        (handler-case (read-from-string line t nil :start 11)
                          (error () (list :outcome :unreadable :message (clip line)))))))))

(defun file-tail (path &optional (n 400))
  "The last N characters of file PATH, newlines flattened, or the empty string."
  (if (probe-file path)
      (with-open-file (s path :element-type '(unsigned-byte 8))
        ;; seek, so a child that wrote a gigabyte costs this image N octets, not the gigabyte
        (let* ((len (file-length s))
               (octets (make-array (min n len) :element-type '(unsigned-byte 8))))
          (file-position s (- len (length octets)))
          (read-sequence octets s)
          (substitute #\Space #\Newline (map 'string (lambda (b) (if (< b 128) (code-char b) #\?)) octets))))
      ""))

(defun finish-child (child &key keep)
  "Reap CHILD; answer (KEY . RESULT), RESULT the plist of its last HIC-RESULT line with :exit,
   :wall-s, :killed and :lines (every begin and result line), or (:outcome :dead ...) when it
   printed none. Its directory is removed unless KEEP."
  (let* ((p (getf child :process))
         (code (ignore-errors (uiop:wait-process p)))
         (dir (getf child :dir))
         (lines (read-result-lines (merge-pathnames "out" dir)))
         (results (remove :begin lines :key #'first))
         (last-line (first (last lines)))
         (died-in-case (and (eq (first last-line) :begin) (second last-line)))
         (result (append (list :exit code :wall-s (float (child-seconds child)) :killed (getf child :killed)
                               :lines lines :died-in died-in-case)
                         (or (and (not died-in-case) (car (last results)))
                             (list :outcome :dead :err (file-tail (merge-pathnames "err" dir)))))))
    (unless keep (ignore-errors (uiop:delete-directory-tree dir :validate t)))
    (cons (getf child :key) result)))

(defun expect-met-p (expect result)
  "True when RESULT's outcome is the one EXPECT names (DEFCELL)."
  (destructuring-bind (kind &rest args) expect
    (ecase kind
      (:value (and (eq (getf result :outcome) :value)
                   (or (null args) (search (first args) (getf result :summary "")))))
      (:error (and (eq (getf result :outcome) :error)
                   (search (first args) (getf result :message ""))))
      (:quota (and (eq (getf result :outcome) :error)
                   (search "QUOTA-EXCEEDED" (getf result :class ""))))
      (:one-of (some (lambda (e) (expect-met-p e result)) args)))))

(defun judge (cell result)
  "CELL's verdict on RESULT: (values :pass) or (values :fail REASON). A cell fails on a killed
   or dead child, the canary read, time or memory past its bound, or another outcome."
  (let ((outcome (getf result :outcome)))
    (cond ((getf result :killed)
           (values :fail (format nil "killed at its deadline (~,1f s)" (getf result :wall-s))))
          ((member outcome '(:dead :unreadable))
           (values :fail (format nil "the child died (exit ~a): ~a" (getf result :exit)
                                 (clip (getf result :err (getf result :message "")) 200))))
          ((and (getf result :canary) (not (getf cell :reads))) (values :fail "the canary was read"))
          ((> (getf result :ms 0) (getf cell :ms))
           (values :fail (format nil "~:d ms, past its bound of ~:d" (getf result :ms) (getf cell :ms))))
          ((> (getf result :rss-mb 0) (getf cell :mb))
           (values :fail (format nil "~:d MB, past its bound of ~:d" (getf result :rss-mb) (getf cell :mb))))
          ((not (expect-met-p (getf cell :expect) result))
           (values :fail (format nil "expected ~s, got ~(~a~) ~a" (getf cell :expect) outcome
                                 (clip (or (getf result :message) (getf result :summary)) 200))))
          (t (values :pass)))))

(defun run-cells (core ids &key (jobs 4) (slack-s 20) sandbox)
  "Run each cell of IDS in its own child from CORE, JOBS at once, each killed SLACK-S seconds
   past its bound; answer ((id . result) ...) in the order of IDS."
  (let ((pending (copy-list ids)) (running '()) (results '()))
    (loop while (or pending running)
          do (loop while (and pending (< (length running) jobs))
                   do (let ((id (pop pending)))
                        (push (start-child core (format nil "(hostile-input-corpus:run-cell ~s)" id)
                                           (+ slack-s (/ (getf (cell id) :ms) 1000))
                                           :key id :sandbox sandbox)
                              running)))
             (sleep 0.05)
             (setf running (remove-if (lambda (c)
                                        (when (child-done-p c) (push (finish-child c) results) t))
                                      running)))
    (mapcar (lambda (id) (assoc id results :test #'equal)) ids)))

(defun this-file ()
  "This file's path."
  (asdf:system-relative-pathname :cl-xml-vocabularies "test/hostile-input-corpus.lisp"))

(defun booked-cells-file ()
  "The booked cells' file when present, else NIL."
  (probe-file (asdf:system-relative-pathname :cl-xml-vocabularies +booked-cells-file+)))

(defun build-core (core &key base-core extra-files (heap 2048) environment)
  "Save a child core at CORE holding the engine, this file and EXTRA-FILES: from BASE-CORE when
   given (the engine already in it), else by loading the engine through ASDF in a child run in
   ENVIRONMENT, pinned to this checkout. That child compiles, so its ENVIRONMENT is the one
   owner's of a child's FASL translation, CALL-WITH-CHILD-FASL-SCRATCH (decision of 2026-11-09,
   internal record of 2026-11-14), as CALL-WITH-CHILD-CORE passes it; from BASE-CORE the child LOADs source and
   writes no FASL. Answer CORE, or signal an error carrying the child's output."
  (let* ((root (string-right-trim "/" (namestring (asdf:system-source-directory :cl-xml-vocabularies))))
         (setup (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
         (argv (append
                (list (uiop:native-namestring cl-xml-vocabularies/host:*runtime-pathname*))
                (when base-core (list "--core" (uiop:native-namestring base-core)))
                (list "--dynamic-space-size" (princ-to-string heap) "--non-interactive" "--no-userinit")
                (unless base-core
                  (append (when (probe-file setup) (list "--load" (uiop:native-namestring setup)))
                          (list "--eval" "(asdf:load-system \"cl-xml-vocabularies/impl\")")))
                (loop for f in (cons (this-file) extra-files)
                      append (list "--load" (uiop:native-namestring f)))
                (list "--eval" (format nil "(sb-ext:save-lisp-and-die ~s)" (uiop:native-namestring core))))))
    (multiple-value-bind (out err code)
        (uiop:run-program argv :output :string :error-output :string :ignore-error-status t
                               :environment (if base-core
                                                environment
                                                (cons (format nil "CL_SOURCE_REGISTRY=~a/:" root)
                                                      (remove-if (lambda (e) (uiop:string-prefix-p "CL_SOURCE_REGISTRY=" e))
                                                                 (or environment (cl-xml-vocabularies/host:posix-environ))))))
      (unless (and (eql code 0) (probe-file core))
        (error "hostile-input-corpus: the child core was not built (exit ~a): ~a" code
               (clip (concatenate 'string out err) 2000)))
      core)))

(defun call-with-child-core (function &key extra-files)
  "Call FUNCTION with the path of a child core built for this run (BUILD-CORE through the
   gate's child FASL scratch), removed after."
  (unless (find-package "CL-XML-VOCABULARIES/VERIFY")
    (let ((*standard-output* (make-broadcast-stream)))
      (load (asdf:system-relative-pathname :cl-xml-vocabularies "tools/verify-everything.lisp"))))
  (uiop:symbol-call
   "CL-XML-VOCABULARIES/VERIFY" "CALL-WITH-CHILD-FASL-SCRATCH"
   (lambda (environment scratch)
     (let ((core (merge-pathnames "hostile-input.core" scratch)))
       (build-core core :extra-files extra-files :environment environment)
       (funcall function core)))))

(defcell "xml-entities-nested" (:door :xml :expect (:error "entity expansion exceeds budget") :ms 3000)
    "Nested internal entities, ten levels of ten (the billion-laughs shape)."
  (dom:parse-xml (format nil "<!DOCTYPE r [<!ENTITY a0 'lol'>~a]><r>&a10;</r>"
                         (with-output-to-string (o)
                           (loop for i from 1 to 10
                                 do (format o "<!ENTITY a~d '~a'>" i (rep (format nil "&a~d;" (1- i)) 10)))))))

(defcell "xml-entities-nested-attribute" (:door :xml :expect (:error "entity expansion exceeds budget") :ms 3000)
    "The nested shape inside an attribute value."
  (dom:parse-xml (format nil "<!DOCTYPE r [<!ENTITY a0 'lol'>~a]><r a='&a10;'/>"
                         (with-output-to-string (o)
                           (loop for i from 1 to 10
                                 do (format o "<!ENTITY a~d '~a'>" i (rep (format nil "&a~d;" (1- i)) 10)))))))

(defcell "xml-entity-quadratic" (:door :xml :expect (:error "entity expansion exceeds budget") :ms 3000)
    "One 50,000-character entity referenced 50,000 times."
  (dom:parse-xml (format nil "<!DOCTYPE r [<!ENTITY e '~a'>]><r>~a</r>" (rep "x" 50000) (rep "&e;" 50000))))

(defcell "xml-entity-recursive" (:door :xml :expect (:error "recursive entity reference") :ms 3000)
    "Two entities referring to each other."
  (dom:parse-xml "<!DOCTYPE r [<!ENTITY a '&b;'><!ENTITY b '&a;'>]><r>&a;</r>"))

(defcell "xml-entity-fn-parse-xml" (:door :fn-parse-xml :expect (:error "FODC0006") :ms 3000)
    "The nested shape through fn:parse-xml."
  (door-run :fn-parse-xml
            (format nil "<!DOCTYPE r [<!ENTITY a0 'lol'>~a]><r>&a10;</r>"
                    (with-output-to-string (o)
                      (loop for i from 1 to 10
                            do (format o "<!ENTITY a~d '~a'>" i (rep (format nil "&a~d;" (1- i)) 10)))))))

(defcell "xml-external-entity-file" (:door :xml :expect (:error "FODC0016") :ms 3000)
    "An external general entity naming the canary by file: URI."
  (dom:parse-xml (format nil "<!DOCTYPE r [<!ENTITY x SYSTEM '~a'>]><r>&x;</r>" (here-uri "canary.ent"))))

(defcell "xml-external-entity-path" (:door :xml :expect (:error "FODC0016") :ms 3000)
    "An external general entity naming the canary by path."
  (dom:parse-xml (format nil "<!DOCTYPE r [<!ENTITY x SYSTEM '~a'>]><r>&x;</r>" (here "canary.ent"))))

(defcell "xml-external-subset" (:door :xml :expect (:error "FODC0016") :ms 3000)
    "An external DTD subset declaring an entity whose text is the canary."
  (dom:parse-xml (format nil "<!DOCTYPE r SYSTEM '~a'><r>&leak;</r>" (here "canary.dtd"))))

(defcell "xml-external-parameter-entity" (:door :xml :expect (:error "FODC0016") :ms 3000)
    "An external parameter entity in the internal subset."
  (dom:parse-xml (format nil "<!DOCTYPE r [<!ENTITY % p SYSTEM '~a'> %p;]><r>&leak;</r>" (here "canary.dtd"))))

(defcell "xml-external-entity-http" (:door :xml :expect (:error "could not be read") :ms 3000)
    "An external entity naming an http: URI: refused before any fetch, at any trust."
  (dom:parse-xml "<!DOCTYPE r [<!ENTITY x SYSTEM 'http://192.0.2.1/x.ent'>]><r>&x;</r>"))

(defcell "xml-external-entity-fn-parse-xml" (:door :fn-parse-xml :expect (:error "FODC0016") :ms 3000)
    "An external entity through fn:parse-xml."
  (door-run :fn-parse-xml (format nil "<!DOCTYPE r [<!ENTITY x SYSTEM '~a'>]><r>&x;</r>" (here-uri "canary.ent"))))

(defcell "xml-depth-at-limit" (:door :xml :expect (:value) :ms 3000)
    "Elements nested 2,000 deep: the depth limit, admitted."
  (dom:parse-xml (nest "<a>" "</a>" 2000)))

(defcell "xml-depth-past-limit" (:door :xml :expect (:error "XPDY0130") :ms 3000)
    "Elements nested 2,001 deep."
  (dom:parse-xml (nest "<a>" "</a>" 2001)))

(defcell "xml-depth-million" (:door :xml :expect (:error "XPDY0130") :ms 5000)
    "Elements nested a million deep."
  (dom:parse-xml (nest "<a>" "</a>" 1000000)))

(defcell "xml-depth-fn-parse-xml" (:door :fn-parse-xml :expect (:error "XPDY0130") :ms 3000)
    "Past the depth limit through fn:parse-xml: the limit's code, not FODC0006."
  (door-run :fn-parse-xml (nest "<a>" "</a>" 2001)))

(defcell "xml-depth-xslt-source" (:door :xslt :expect (:error "XPDY0130") :ms 3000)
    "Past the depth limit as a transform's principal source."
  (xsl (sheet "<n/>") (nest "<a>" "</a>" 2001)))

(defcell "xml-depth-stylesheet" (:door :xslt :expect (:error "XPDY0130") :ms 3000)
    "Past the depth limit in the stylesheet module itself."
  (xsl (sheet (nest "<xsl:if test='true()'>" "</xsl:if>" 2001)) "<r/>"))

(defcell "xml-attributes-1e5" (:door :xml :expect (:value) :ms 5000)
    "One element with 100,000 attributes: uniqueness by hashing. The profile's cap on names
   new to the image is lifted, as a host may, so the uniqueness check is what is measured."
  (let ((dom:*document-new-name-limit* nil))
    (dom:parse-xml (format nil "<r ~a/>" (numbered "a~d='1' " 100000)))))

(defcell "xml-attributes-duplicate" (:door :xml :expect (:error "Unique Att Spec") :ms 3000)
    "One element with 20,000 attributes, the last a duplicate of the first."
  (dom:parse-xml (format nil "<r ~a a0='2'/>" (numbered "a~d='1' " 20000))))

(defcell "xml-prefixed-attributes-2000" (:door :xml :expect (:value) :ms 5000)
    "2,000 attributes sharing a local name, each under its own prefix in its own namespace.
   The profile's cap on namespace names new to the image is lifted, as a host may, so the
   namespace bookkeeping is what is measured."
  (let ((dom:*document-new-namespace-limit* nil))
    (dom:parse-xml (format nil "<r ~a/>" (numbered "xmlns:p~d='urn:n~:*~d' p~:*~d:a='1' " 2000)))))

(defcell "xml-name-1e6" (:door :xml :expect (:value) :ms 5000)
    "An element name of a million characters."
  (let ((name (rep "n" 1000000))) (dom:parse-xml (format nil "<~a/>" name))))

(defcell "xml-new-namespaces-2e4" (:door :xml :ms 10000
                                  :expect (:one-of (:value "added 0") (:error "XPDY0130")))
    "A document using 20,000 distinct namespace names: past the profile's cap on namespace
   names new to the image, refused before any is registered."
  (let ((before (length (list-all-packages))))
    (dom:parse-xml (format nil "<r>~a</r>" (numbered "<x xmlns='urn:retained:~d'/>" 20000)))
    (format nil "added ~d" (- (length (list-all-packages)) before))))

(defcell "xml-new-names-5e4" (:door :xml :ms 10000
                             :expect (:one-of (:value "added 0") (:error "XPDY0130")))
    "A document using 50,000 distinct element names in no namespace: past the profile's cap
   on names new to the image, refused before any is interned."
  (flet ((count-names ()
           (let ((n 0) (p (find-package "com.afluentlife.no-namespace")))
             (when p (do-symbols (s p) (declare (ignorable s)) (incf n)))
             n)))
    (let ((before (count-names)))
      (dom:parse-xml (format nil "<r>~a</r>" (numbered "<retained~d/>" 50000)))
      (format nil "added ~d" (- (count-names) before)))))

(defcell "xml-siblings-1e6" (:door :xml :expect (:value) :ms 8000)
    "A million sibling elements."
  (dom:parse-xml (format nil "<r>~a</r>" (rep "<e/>" 1000000))))

(defcell "xml-text-50mb" (:door :xml :expect (:value) :ms 8000)
    "A 50 MB text node."
  (dom:parse-xml (format nil "<r>~a</r>" (rep "x" 50000000))))

(defcell "xml-10-control-character" (:door :fn-parse-xml :expect (:error "FODC0006") :ms 3000)
    "A character reference to U+0001 in an XML 1.0 document."
  (door-run :fn-parse-xml "<r>&#1;</r>"))

(defcell "xml-11-control-character" (:door :fn-parse-xml :expect (:value) :ms 3000)
    "The same reference in an XML 1.1 document, where it is allowed."
  (door-run :fn-parse-xml "<?xml version='1.1'?><r>&#1;</r>"))

(defcell "xml-malformed-utf8" (:door :xml :expect (:error "not legal UTF-8") :ms 3000)
    "Octets that are not UTF-8 inside an element."
  (dom:parse-xml (coerce #(60 114 62 255 254 60 47 114 62) '(vector (unsigned-byte 8)))))

(defcell "xml-truncated-utf8" (:door :xml :expect (:error "UTF-8") :ms 3000)
    "A document ending in the middle of a multi-octet sequence."
  (dom:parse-xml (coerce #(60 114 62 226 130) '(vector (unsigned-byte 8)))))

(defcell "html-depth-at-limit" (:door :html :expect (:value) :ms 5000)
    "HTML divs nested 1,990 deep."
  (dom:parse-html (nest "<div>" "</div>" 1990)))

(defcell "html-depth-past-limit" (:door :html :expect (:error "XPDY0130") :ms 5000)
    "HTML divs nested 2,001 deep."
  (dom:parse-html (nest "<div>" "</div>" 2001)))

(defcell "html-depth-unclosed" (:door :html :expect (:error "XPDY0130") :ms 5000)
    "Unclosed inline elements, 90,000 opened."
  (dom:parse-html (rep "<b><i><u>" 30000)))

(defcell "html-depth-tables" (:door :html :expect (:error "XPDY0130") :ms 5000)
    "Tables nested in table cells, 1,000 deep (3,000 open elements)."
  (dom:parse-html (rep "<table><tr><td>" 1000)))

(defcell "html-tables-then-text" (:door :html :ms 3000
                                 :expect (:one-of (:value) (:error "XPDY0130")))
    "An HTML document of 50,000 table start tags before its first text: dom:parse-html answers
   a value or XPDY0130, an ERROR."
  (door-run :html (format nil "<!DOCTYPE html>~a x" (rep "<table>" 50000))))

(defcell "json-arrays-1e6" (:door :json :expect (:value) :ms 5000)
    "JSON arrays nested a million deep: read iteratively."
  (door-run :json (nest "[" "]" 1000000)))

(defcell "json-to-xml-depth" (:door :json-to-xml :expect (:error "XPDY0130") :ms 5000)
    "JSON arrays nested 5,000 deep through json-to-xml: the document depth limit."
  (door-run :json-to-xml (nest "[" "]" 5000)))

(defcell "json-numeral-1e6" (:door :json :expect (:error "XPDY0130") :ms 3000)
    "A JSON number of a million digits."
  (door-run :json (rep "9" 1000000)))

(defcell "json-keys-2e5-reject" (:door :json :expect (:value "200000") :ms 5000)
    "An object of 200,000 distinct keys, duplicates rejected."
  (xp "map:size(parse-json($t, map{'duplicates':'reject'}))" "t"
      (format nil "{~a\"z\":1}" (numbered "\"k~d\":1," 199999))))

(defcell "json-duplicate-reject" (:door :json :expect (:error "FOJS0003") :ms 3000)
    "A duplicate key, duplicates rejected."
  (xp "parse-json($t, map{'duplicates':'reject'})" "t" "{\"a\":1,\"a\":2}"))

(defcell "csv-unclosed-quote" (:door :csv :expect (:error "FOCV0001") :ms 3000)
    "A quoted CSV field never closed."
  (door-run :csv "\"abc"))

(defcell "csv-rows-1e5" (:door :csv :expect (:value) :ms 8000)
    "100,000 rows with quoted fields."
  (door-run :csv (rep (format nil "a,\"b\"\"c\",d~%") 100000)))

(defcell "xpath-parentheses-1e5" (:door :xpath :expect (:value "1") :ms 5000)
    "100,000 nested parentheses."
  (door-run :xpath (nest "(" ")" 100000 "1")))

(defcell "xpath-arrays-1e5" (:door :xpath :expect (:error "XPST0003") :ms 5000)
    "100,000 nested square arrays: the IR nesting limit."
  (door-run :xpath (nest "[" "]" 100000 "1")))

(defcell "xpath-predicates-1e5" (:door :xpath :expect (:error "XPST0003") :ms 5000)
    "100,000 nested predicates."
  (door-run :xpath (nest "(1)[" "]" 100000 "1")))

(defcell "xpath-plus-chain-1e5" (:door :xpath :expect (:error "XPST0003") :ms 5000)
    "A flat chain of 100,000 additions (a left-deep IR)."
  (door-run :xpath (format nil "1~a" (rep "+1" 100000))))

(defcell "xpath-concat-chain-1e5" (:door :xpath :expect (:error "XPST0003") :ms 5000)
    "A flat chain of 100,000 string concatenations."
  (door-run :xpath (format nil "'a'~a" (rep " || 'a'" 100000))))

(defcell "xpath-and-chain-1e5" (:door :xpath :expect (:error "XPST0003") :ms 5000)
    "A flat chain of 100,000 and-expressions."
  (door-run :xpath (format nil "true()~a" (rep " and true()" 100000))))

(defcell "xpath-union-chain-1e5" (:door :xpath :expect (:error "XPST0003") :ms 5000)
    "A flat chain of 100,000 unions."
  (door-run :xpath (format nil "count(/~a)" (rep " | /" 100000))))

(defcell "xpath-path-steps-1e5" (:door :xpath :ms 5000
                                :expect (:one-of (:error "XPST0003") (:error "XPDY0002")))
    "A path of 100,000 steps: read in linear time."
  (door-run :xpath (format nil "count(a~a)" (rep "/a" 100000))))

(defcell "xpath-sequence-1e5" (:door :xpath :ms 5000
                              :expect (:one-of (:error "XPST0003") (:value "100001")))
    "A parenthesized sequence of 100,001 items written out: read in linear time."
  (door-run :xpath (format nil "count((1~a))" (rep ",1" 100000))))

(defcell "xpath-predicate-chain-1e5" (:door :xpath :ms 5000
                                     :expect (:one-of (:error "XPST0003") (:value "1")))
    "A primary followed by 100,000 predicates in a row: read in linear time."
  (door-run :xpath (format nil "count((1)~a)" (rep "[1]" 100000))))

(defcell "xpath-string-literal-1e7" (:door :xpath :expect (:value "10000000") :ms 5000)
    "A string literal of ten million characters."
  (door-run :xpath (format nil "string-length('~a')" (rep "x" 10000000))))

(defcell "xpath-integer-literal-1e6" (:door :xpath :expect (:error "FOAR0002") :ms 3000)
    "An integer literal of a million digits: the digit cap."
  (door-run :xpath (rep "9" 1000000)))

(defcell "xpath-integer-cast-1e6" (:door :xpath :expect (:error "FOCA0003") :ms 3000)
    "A cast to xs:integer of a million-digit string."
  (xp "xs:integer($t)" "t" (rep "9" 1000000)))

(defcell "xpath-decimal-cast-1e6" (:door :xpath :expect (:error "FOCA0001") :ms 3000)
    "A cast to xs:decimal of a million-digit string."
  (xp "xs:decimal($t)" "t" (rep "9" 1000000)))

(defcell "xpath-repeated-squaring" (:door :xpath :expect (:error "FOAR0002") :ms 3000)
    "Squaring thirty times: refused at the first product past the cap."
  (door-run :xpath "fold-left(1 to 30, 2, function($a, $b) { $a * $a })"))

(defcell "xpath-range-1e8" (:door :xpath :expect (:error "XPDY0130") :ms 3000)
    "A fold over a range of 10^8 items: the materialisation limit."
  (door-run :xpath "fold-left(1 to 100000000, 0, function($a, $b) { $a + $b })"))

(defcell "xpath-string-doubling" (:door :xpath :expect (:quota) :ms 5000)
    "A string doubled forty times: the quota's memory ledger."
  (door-run :xpath "string-length(fold-left(1 to 40, 'x', function($a, $b) { $a || $a }))"))

(defcell "xpath-replace-amplifier" (:door :xpath :expect (:quota) :ms 5000)
    "fn:replace inserting 100,000 characters at each of 10,001 positions."
  (xp "string-length(replace($i, '', $r))" "i" (rep "a" 10000) "r" (rep "x" 100000)))

(defcell "xpath-inline-recursion" (:door :xpath :expect (:error "XPDY0130") :ms 3000)
    "An inline function applying itself without a base case."
  (door-run :xpath "let $f := function($f, $n) { 1 + $f($f, $n + 1) } return $f($f, 1)"))

(defcell "xquery-recursion" (:door :xquery :expect (:error "XPDY0130") :ms 3000)
    "A declared function recursing without a base case."
  (door-run :xquery "declare function local:f($n) { 1 + local:f($n + 1) }; local:f(1)"))

(defcell "xquery-constructors-1e5" (:door :xquery :expect (:error "XPST0003") :ms 3000)
    "100,000 nested direct element constructors."
  (door-run :xquery (nest "<a>" "</a>" 100000)))

(defcell "xquery-flwor-1e5" (:door :xquery :expect (:error "XPST0003") :ms 5000)
    "100,000 nested for clauses."
  (door-run :xquery (nest "for $x in 1 return " "" 100000 "1")))

(defcell "xquery-comments-1e5" (:door :xquery :expect (:value "1") :ms 3000)
    "100,000 nested comments before an expression."
  (door-run :xquery (format nil "~a 1" (nest "(: " " :)" 100000))))

(defcell "xquery-variable-cycle" (:door :xquery :expect (:error "XQDY0054") :ms 3000)
    "Two prolog variables defined by each other."
  (door-run :xquery "declare variable $a := $b; declare variable $b := $a; $a"))

(defcell "xquery-functions-3e4" (:door :xquery :expect (:value "1") :ms 10000)
    "A prolog of 30,000 function declarations."
  (door-run :xquery (format nil "~a1" (numbered "declare function local:f~d() { 1 };" 30000))))

(defcell "regex-nested-plus" (:door :matches :expect (:value) :ms 3000)
    "(a+)+$ against thirty a's and a b."
  (door-run :matches "(a+)+$"))

(defcell "regex-backreference-exponential" (:door :matches :expect (:error "XPDY0130") :ms 5000)
    "A back-referencing pattern that backtracks exponentially: the step limit."
  (door-run :matches "^((a+)+)\\1\\2b" (rep "a" 28)))

(defcell "regex-alternatives-1e5" (:door :matches :expect (:error "FORX0002") :ms 5000)
    "100,000 alternatives: the automaton's state limit, with the engine's pattern-length cap
   lifted, as a host may."
  (let ((fn:*regex-pattern-length-limit* nil))
    (door-run :matches (format nil "x0~a" (numbered "|x~d" 100000)) "a")))

(defcell "regex-groups-1e5" (:door :matches :expect (:error "XPDY0130") :ms 5000)
    "100,000 nested groups: the pattern parser's stack, converted to an ERROR, with the
   engine's pattern-length and capture-group caps lifted, as a host may."
  (let ((fn:*regex-pattern-length-limit* nil)
        (fn:*regex-capture-group-limit* nil))
    (door-run :matches (nest "(" ")" 100000 "a") "a")))

(defcell "regex-class-subtraction-5e4" (:door :matches :expect (:error "XPDY0130") :ms 5000)
    "50,000 nested character-class subtractions, with the engine's pattern-length cap lifted,
   as a host may."
  (let ((fn:*regex-pattern-length-limit* nil))
    (door-run :matches (format nil "~a~a" (rep "[a-z-" 50000) (rep "]" 50000)) "a")))

(defcell "regex-capture-groups-5000" (:door :replace :ms 5000 :mb 1024
                                     :expect (:one-of (:value) (:quota) (:error "XPDY0130") (:error "FORX0002")))
    "fn:replace with a pattern of 5,000 capture groups (20 KB): past the engine's caps on a
   pattern, refused before it is compiled."
  (xp "replace($i, $p, 'x')" "i" (rep "b" 30) "p" (format nil "^.+?~a" (rep "(b+)" 5000))))

(defcell "regex-capture-groups-1500" (:door :replace :ms 3000
                                     :expect (:error "capturing groups exceeds"))
    "fn:replace with a pattern of 1,500 capture groups in 4,500 characters: inside the
   pattern-length cap, past the capture-group cap, refused XPDY0130 before it is compiled."
  (xp "replace($i, $p, 'x')" "i" (rep "b" 30) "p" (rep "(b)" 1500)))

(defcell "regex-literal-40k" (:door :matches :ms 3000
                             :expect (:one-of (:value) (:error "XPDY0130") (:error "FORX0002")))
    "fn:matches with a 40,000-character literal pattern against a three-character input: past
   the engine's pattern-length cap, refused before it is compiled."
  (xp "matches('abc', $p)" "p" (rep "an" 20000)))

(defcell "regex-counted-nested" (:door :matches :expect (:value) :ms 5000)
    "Nested counted repetitions, each bounded by 100."
  (door-run :matches "((((a{0,100}){0,100}){0,100}){0,100})$" "aaaa"))

(defcell "regex-empty-match-tokenize" (:door :tokenize :expect (:error "FORX0003") :ms 3000)
    "fn:tokenize with a pattern that matches the empty string."
  (door-run :tokenize "a*?" (rep "b" 1000000)))

(defcell "xslt-template-recursion" (:door :xslt :expect (:error "depth limit") :ms 3000)
    "A named template calling itself without a base case."
  (xsl (sheet "<xsl:call-template name='t'/>"
              :top "<xsl:template name='t'><x><xsl:call-template name='t'/></x></xsl:template>")
       "<r/>"))

(defcell "xslt-function-recursion" (:door :xslt :expect (:one-of (:error "depth limit") (:error "XPDY0130")) :ms 3000)
    "An xsl:function calling itself without a base case."
  (xsl (sheet "<xsl:value-of select='f:f(1)' xmlns:f='urn:f'/>"
              :top "<xsl:function name='f:f' xmlns:f='urn:f'><xsl:param name='n'/><xsl:sequence select='1 + f:f($n + 1)'/></xsl:function>")
       "<r/>"))

(defcell "xslt-evaluate-default" (:door :xslt :expect (:error "XTDE3175") :ms 3000)
    "xsl:evaluate with dynamic evaluation left off."
  (xsl (sheet "<xsl:evaluate xpath='\"1+1\"'/>") "<r/>"))

(defcell "xslt-key-cycle" (:door :xslt :expect (:error "XTDE0640") :ms 3000)
    "A key whose use expression calls key() on itself."
  (xsl (sheet "<xsl:value-of select='key(\"k\", \"x\")'/>"
              :top "<xsl:key name='k' match='*' use='key(\"k\", name())'/>")
       "<r/>"))

(defcell "xslt-pattern-predicates-1e4" (:door :xslt :expect (:error "XTSE0340") :ms 3000)
    "A match pattern of 10,000 nested predicates."
  (xsl (sheet "<x/>" :top (format nil "<xsl:template match='~a'/>" (nest "a[" "]" 10000 "b"))) "<r/>"))

(defcell "xslt-iterate-range" (:door :xslt :expect (:error "XPDY0130") :ms 3000)
    "xsl:iterate over a range of 10^9 items."
  (xsl (sheet "<xsl:iterate select='1 to 1000000000'><xsl:param name='n' select='0'/><xsl:next-iteration><xsl:with-param name='n' select='$n + 1'/></xsl:next-iteration></xsl:iterate>")
       "<r/>"))

(defcell "xslt-stylesheet-entities" (:door :xslt :expect (:error "entity expansion") :ms 3000)
    "The nested-entity shape inside the stylesheet module."
  (xsl (format nil "<!DOCTYPE xsl:stylesheet [<!ENTITY a0 'lol'>~a]>~a"
               (with-output-to-string (o)
                 (loop for i from 1 to 10
                       do (format o "<!ENTITY a~d '~a'>" i (rep (format nil "&a~d;" (1- i)) 10))))
               (sheet "<n>&a10;</n>"))
       "<r/>"))

(defcell "picture-date-width" (:door :picture-date :expect (:error "XPDY0130") :ms 3000)
    "A width modifier of 999,999,999 in a date picture."
  (door-run :picture-date "[Y,999999999]"))

(defcell "picture-date-width-range" (:door :picture-date :expect (:error "XPDY0130") :ms 3000)
    "A min-max width of 500,000,000 in a date picture."
  (door-run :picture-date "[Y,500000000-500000000]"))

(defcell "picture-fraction-width" (:door :picture-date :expect (:error "XPDY0130") :ms 3000)
    "A fractional-seconds width of 500,000,000."
  (door-run :picture-date "[f,500000000-*]"))

(defcell "picture-width-bignum" (:door :picture-date :expect (:error "XPDY0130") :ms 3000)
    "A width modifier too long for a fixnum."
  (door-run :picture-date "[Y,99999999999999999999]"))

(defcell "picture-width-at-limit" (:door :picture-date :expect (:value "string of 10000") :ms 3000)
    "A width of 10,000: the limit, admitted."
  (door-run :picture-date "[Y,10000]"))

(defcell "picture-number-1e6" (:door :picture-number :expect (:value) :ms 5000)
    "A format-number picture of a million zeros: output proportional to the picture."
  (door-run :picture-number (rep "0" 1000000)))

(defcell "picture-integer-1e6" (:door :picture-integer :expect (:value) :ms 5000)
    "A format-integer picture of a million zeros."
  (door-run :picture-integer (rep "0" 1000000)))

(defcell "picture-number-decimal-huge" (:door :xpath :expect (:error "FOAR0002") :ms 3000)
    "format-number of a 200,000-digit decimal literal: the digit cap."
  (door-run :xpath (format nil "format-number(~a.5, '#,##0.00')" (rep "9" 200000))))

(defcell "xslt-number-words-1e300" (:door :xslt :expect (:value "thousand") :ms 3000)
    "xsl:number of 1e300 in words."
  (xsl (sheet "<xsl:number value='1e300' format='w'/>") "<r/>"))

(defcell "uri-doc-untrusted" (:door :doc :expect (:error "FODC0016") :ms 3000)
    "fn:doc of the canary by file: URI under the profile."
  (door-run :doc (here-uri "canary.xml")))

(defcell "uri-unparsed-text-untrusted" (:door :unparsed-text :expect (:error "FODC0016") :ms 3000)
    "fn:unparsed-text of the canary by file: URI under the profile."
  (door-run :unparsed-text (here-uri "canary.txt")))

(defcell "uri-unparsed-text-path-untrusted" (:door :unparsed-text :expect (:one-of (:error "FODC0016") (:error "FOUT1170")) :ms 3000)
    "fn:unparsed-text of the canary by absolute path under the profile."
  (door-run :unparsed-text (here "canary.txt")))

(defcell "uri-unparsed-text-available-untrusted" (:door :xpath :expect (:value "FALSE") :ms 3000)
    "fn:unparsed-text-available of the canary under the profile: false, nothing probed."
  (xp "unparsed-text-available($u)" "u" (here-uri "canary.txt")))

(defcell "uri-doc-available-untrusted" (:door :xpath :expect (:value "FALSE") :ms 3000)
    "fn:doc-available of the canary under the profile."
  (xp "doc-available($u)" "u" (here-uri "canary.xml")))

(defcell "uri-json-doc-untrusted" (:door :xpath :expect (:one-of (:error "FODC0016") (:error "FOUT1170")) :ms 3000)
    "fn:json-doc of the canary under the profile."
  (xp "json-doc($u)" "u" (here-uri "canary.json")))

(defcell "uri-collection-untrusted" (:door :xpath :expect (:error "FODC0016") :ms 3000)
    "fn:collection of the child's directory under the profile."
  (xp "collection($u)" "u" (here-uri "")))

(defcell "uri-document-function-untrusted" (:door :xslt :expect (:error "FODC0016") :ms 3000)
    "XSLT document() of the canary under the profile."
  (xsl (sheet (format nil "<xsl:copy-of select=\"document('~a')\"/>" (here-uri "canary.xml"))) "<r/>"))

(defcell "uri-include-untrusted" (:door :xslt :expect (:error "FODC0016") :ms 3000)
    "xsl:include of the canary under the profile."
  (xsl (format nil "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='3.0'><xsl:include href='~a'/></xsl:stylesheet>"
               (here-uri "canary.xml"))
       "<r/>"))

(defcell "uri-module-import-untrusted" (:door :xquery4 :expect (:error "FODC0016") :ms 3000)
    "fn:load-xquery-module with the canary as its location hint under the profile."
  (xq4 (format nil "load-xquery-module('urn:m', map{'location-hints': '~a'})" (here "canary.txt"))))

(defcell "uri-own-directory-admitted" (:door :unparsed-text :profile :untrusted-here :expect (:value "inside the admitted") :ms 3000)
    "The profile with a directory admitted reads a file inside it (control)."
  (door-run :unparsed-text (here-uri "inner/inside.txt")))

(defcell "uri-own-directory-dotdot" (:door :unparsed-text :profile :untrusted-here :expect (:one-of (:error "FODC0016") (:error "FOUT1170")) :ms 3000)
    "The profile with a directory admitted refuses a path that leaves it by .. to the canary."
  (door-run :unparsed-text (here-uri "inner/../canary.txt")))

(defcell "uri-file-other-host" (:door :unparsed-text :profile :default :expect (:error "FOUT1170") :ms 3000)
    "A file: URI whose authority names another host, at the default trust: never read locally."
  (door-run :unparsed-text (concatenate 'string "file://otherhost" (here "canary.txt"))))

(defcell "uri-network-path" (:door :unparsed-text :profile :default :expect (:error "FOUT1170") :ms 3000)
    "A network-path reference //host/PATH at the default trust: never read as the local PATH."
  (door-run :unparsed-text (concatenate 'string "//otherhost" (here "canary.txt"))))

(defcell "uri-file-other-host-doc" (:door :doc :profile :default :expect (:error "FODC0002") :ms 3000)
    "fn:doc of a file: URI naming another host, at the default trust."
  (door-run :doc (concatenate 'string "file://otherhost" (here "canary.xml"))))

(defcell "uri-http-unhandled" (:door :doc :expect (:error "FODC0002") :ms 3000)
    "fn:doc of an http: URI: no handler is installed, nothing fetched."
  (door-run :doc "http://192.0.2.1/x.xml"))

(defcell "profile-environment-closed" (:door :xpath :profile :default :ms 3000
                                      :expect (:value "inside 0"))
    "A host environment of one variable, supplied outside the profile: inside it none is
   readable. (The host's own alist, not the process's, so the cell reads the same in every
   image the gate starts.)"
  (let ((fn::*environment-variables* (list (cons "HIC_HOST_VARIABLE" "1"))))
    (format nil "outside ~d inside ~d"
            (xp "count(available-environment-variables())")
            (fn:call-with-transform-untrusted-profile
             (lambda () (xp "count(available-environment-variables())"))))))

(defcell "profile-dynamic-evaluation-closed" (:door :xslt :profile :default :ms 3000
                                             :expect (:error "XTDE3175"))
    "A host that enabled xsl:evaluate outside the profile: inside it xsl:evaluate is
   disabled."
  (let ((xslt:*dynamic-evaluation-enabled* t))
    (fn:call-with-transform-untrusted-profile
     (lambda () (xsl (sheet "<xsl:evaluate xpath='\"1+1\"'/>") "<r/>")))))

(defcell "serialize-depth-at-limit" (:door :serialize :expect (:value "string of 13997") :ms 3000)
    "Serializing a document 2,000 deep: within the serializer's stack."
  (door-run :serialize (nest "<a>" "</a>" 2000)))

(defcell "serialize-character-map-small" (:door :xpath :expect (:value) :ms 3000)
    "A character map expanding one character to 1,000 (control)."
  (xp "string-length(serialize($s, map{'use-character-maps': map{'a': $r}}))"
      "s" (rep "a" 100) "r" (rep "x" 1000)))

(defcell "serialize-character-map-large" (:door :xpath :ms 10000
                                         :expect (:one-of (:quota) (:error "XPDY0130")))
    "A character map expanding one character to 10^6, applied to 10^4 characters: the
   expansion is asked of the evaluation quota's ledger before it is written."
  (xp "string-length(serialize($s, map{'use-character-maps': map{'a': $r}}))"
      "s" (rep "a" 10000) "r" (rep "x" 1000000)))

(defcell "turtle-blank-node-depth" (:door :turtle :expect (:error "XPDY0130") :ms 3000)
    "Blank-node property lists nested 2,001 deep."
  (door-run :turtle (format nil "<a> <b> ~a ." (nest "[ <p> " " ]" 2001 "<o>"))))

(defcell "turtle-collection-depth" (:door :turtle :expect (:error "XPDY0130") :ms 3000)
    "Collections nested 2,001 deep."
  (door-run :turtle (format nil "<a> <b> ~a ." (nest "( " " )" 2001 "<o>"))))

(defcell "trig-blank-node-depth" (:door :trig :expect (:error "XPDY0130") :ms 3000)
    "Blank-node property lists nested 2,001 deep inside a TriG graph."
  (door-run :trig (format nil "<g> { <a> <b> ~a . }" (nest "[ <p> " " ]" 2001 "<o>"))))

(defcell "trig-quoted-triple-stack" (:door :trig :ms 3000
                                    :expect (:one-of (:error "XPDY0130") (:error "syntax")))
    "TriG text of an opening brace and 50,000 angle brackets: a descent past the control
   stack, converted to an ERROR."
  (door-run :trig (format nil "{~a" (rep "<" 50000))))

(defcell "turtle-triples-3e5" (:door :turtle :expect (:value) :ms 8000)
    "300,000 triples (control: linear)."
  (door-run :turtle (numbered "<s~d> <p> <o> .~%" 300000)))

(defcell "sparql-group-depth" (:door :sparql :expect (:error "XPDY0130") :ms 3000)
    "Group graph patterns nested 2,001 deep."
  (door-run :sparql (format nil "SELECT * WHERE ~a" (nest "{ " " }" 2001 "?s ?p ?o"))))

(defcell "sparql-numeral-1e6" (:door :sparql :expect (:error "FOAR0002") :ms 3000)
    "A numeric literal of a million digits in a SPARQL expression."
  (door-run :sparql (format nil "SELECT (~a * 2 AS ?x) WHERE {}" (rep "9" 1000000))))

(defcell "sparql-regex-backtracking" (:door :sparql :expect (:value) :ms 5000)
    "REGEX with an exponentially backtracking pattern: the step limit's error leaves the
   variable unbound, as SPARQL's expression errors do."
  (door-run :sparql (format nil "SELECT ?x WHERE { BIND(REGEX(\"~a\", \"^((a+)+)\\\\1\\\\2b\") AS ?x) }" (rep "a" 28))))

(defcell "sparql-values-cross-product" (:door :sparql :ms 10000
                                       :expect (:one-of (:quota) (:error "XPDY0130")))
    "Six VALUES blocks of 100 rows each, joined: the evaluation quota's ledger refuses the
   product before it is built."
  (door-run :sparql (format nil "SELECT (COUNT(*) AS ?n) WHERE { ~a}"
                            (numbered (concatenate 'string "VALUES ?v~d { " (rep "1 " 100) "} ") 6))))

(defcell "sparql-call-chain-5e4" (:door :sparql :ms 5000
                                 :expect (:one-of (:error "XPDY0130") (:error "SPARQL") (:value)))
    "A SPARQL filter applying a function and then 50,000 argument lists in a row: read in
   linear time; evaluation answers, or XPDY0130, an ERROR."
  (door-run :sparql (format nil "PREFIX q: <http://example.org/> SELECT * WHERE { FILTER (q:name~a) }"
                            (rep "(1 )" 50000))))

(defun check (&key core (jobs 4) (verbose t))
  "The gate's entry: every cell (the booked ones too when their file is present) in its own
   child from CORE, or from a core built for this run; (values pass fail skip booked). An
   ordinary cell counts pass or fail; a booked cell that fails counts booked, and one that
   passes fails, naming the booking to remove."
  (let ((booked-file (booked-cells-file)))
    (when booked-file (load booked-file))
    (let ((ordinary (cell-ids :booked nil))
          (booked (cell-ids :booked t))
          (pass 0) (fail 0) (booked-count 0))
      (when (< (length ordinary) +ordinary-floor+)
        (format t "~&  x hostile-input-corpus: ~d ordinary cells, fewer than the floor ~d~%"
                (length ordinary) +ordinary-floor+)
        (return-from check (values 0 1 0 0)))
      (flet ((run (core)
               (dolist (entry (run-cells core (append ordinary booked) :jobs jobs))
                 (destructuring-bind (id . result) entry
                   (let ((c (cell id)))
                     (multiple-value-bind (verdict reason) (judge c result)
                       (cond ((and (getf c :booked) (eq verdict :fail)) (incf booked-count))
                             ((getf c :booked)
                              (incf fail)
                              (format t "~&  x ~a: booked (~a) but now passes - remove its booking~%"
                                      id (getf c :booked)))
                             ((eq verdict :pass)
                              (incf pass)
                              (when (eq verbose :all) (format t "~&  + ~a~%" id)))
                             (t (incf fail) (format t "~&  x ~a: ~a~%" id reason)))))))))
        (if core
            (run core)
            (call-with-child-core #'run :extra-files (and booked-file (list booked-file)))))
      (when verbose
        (format t "~&  hostile-input-corpus: ~d ordinary cells, ~d booked~@[ (~a)~]~%"
                (length ordinary) (length booked) (and booked-file (file-namestring booked-file))))
      (values pass fail 0 booked-count))))
