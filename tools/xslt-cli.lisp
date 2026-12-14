;;;; tools/xslt-cli.lisp — the engine as a command line.
;;;;
;;;; WHY THIS EXISTS. Until now every external consumer of this engine
;;;; needed a live image: the gate suites, the survey scripts, any
;;;; harness at all. There was no entry point, no `save-lisp-and-die`,
;;;; nothing a shell could call. That gap is what both oXygen interop
;;;; routes bottom out in — the custom-engine route (option key
;;;; `xsltCustomEngines`) shells out to a command line, and the plugin
;;;; route's JAXP shim would want the same interface underneath.
;;;;
;;;; WHY SAXON'S FLAGS. `-xsl:` `-s:` `-o:` are not a style choice.
;;;; tools/saxon-ee-oracle.lisp ALREADY shells out with exactly these,
;;;; oXygen scenario authors know them, and a drop-in shape is worth
;;;; more than a prettier one — you can point an existing invocation at
;;;; this binary and compare.
;;;;
;;;; THE PARAMETER TYPING TRAP, and why --help spells it out. Saxon
;;;; splits `name=value` (a STRING) from `?name=expression` (an XPath).
;;;; This does the same, because the difference is load-bearing:
;;;;     :parameters '(("n" . "21"))     ->  xs:string "21"
;;;;     $n * 2                          ->  XPTY0004, "arithmetic on
;;;;                                         xs:string — only
;;;;                                         untypedAtomic is cast"
;;;; which is CORRECT per XSLT and is exactly the kind of thing that
;;;; costs an hour. Supplying untypedAtomic instead (so `n=21` would
;;;; coerce against the param's `as`) was considered and rejected: the
;;;; only route is EVAL::CAST-UNTYPED-FOR-PARAMETER, which is not
;;;; exported, and reaching into an internal is the wrong dependency
;;;; for the outermost layer of the system.

(defpackage #:xslt-cli
  (:use #:cl)
  (:export #:main #:toplevel #:+usage+))

(in-package #:xslt-cli)

(defun %tree-root ()
  "The tree this file is loaded from: the cl-xml-vocabularies system's
   directory (tools/build-cli.sh pins the registry to it)."
  (asdf:system-source-directory :cl-xml-vocabularies))

(defun followed-draft-files ()
  "(LABEL FILE) for each QT4 CG draft the engine follows: the CLI's label
   and the draft's file in specs/."
  '(("XSLT 4.0" "xslt-40.xml")
    ("XPath 4.0" "xpath-40.xml")
    ("F&O 4.0" "functions-and-operators-40.xml")))

(defun %draft-status (file &optional (root (%tree-root)))
  "The status line of the tracked QT4 draft FILE (ROOT's specs/FILE) — what
   its own `w3c-doctype' anchor heads, e.g. \"Editor's Draft 15 September
   2026\" — read from the document, never typed here; NIL when the file
   is not there. The source WRITE-FOLLOWED-DRAFTS writes the CLI's table
   from, and the gate holds the table to (X42 item 0, David 2026-10-17:
   advertise 4.0 in the startup blurb). Since internal record of 2026-12-01 the CLI itself does
   not read specs/: the published tree carries none (decision of 2026-11-30)."
  (let ((path (merge-pathnames (concatenate 'string "specs/" file) root)))
    (when (probe-file path)
      (let* ((text (uiop:read-file-string path :external-format :utf-8))
             (anchor "<a id=\"w3c-doctype\"/>")
             (at (search anchor text))
             (end (and at (search "</h2>" text :start2 at))))
        (when end
          (let ((s (string-trim " " (subseq text (+ at (length anchor)) end))))
            (if (and (> (length s) 4) (string= "W3C " s :end2 4)) (subseq s 4) s)))))))

(defun %read-data (name root)
  "The one form in ROOT's data/NAME, read with standard syntax and no
   read-time evaluation; NIL when the file is not there."
  (let ((path (merge-pathnames (concatenate 'string "data/" name) root)))
    (when (probe-file path)
      (with-open-file (in path :external-format :utf-8)
        (with-standard-io-syntax
          (let ((*read-eval* nil))
            (read in)))))))

(defun read-followed-drafts (&optional (root (%tree-root)))
  "The rows of ROOT's data/followed-drafts.sexp, each (:LABEL :FILE :SHA256
   :STATUS): the drafts' status lines in a file the published tree carries
   (internal record of 2026-12-01, decision of 2026-11-30). NIL when the file is not there."
  (%read-data "followed-drafts.sexp" root))

(defun followed-drafts (&optional (root (%tree-root)))
  "(LABEL . STATUS) for each of FOLLOWED-DRAFT-FILES, the status ROOT's
   data/followed-drafts.sexp gives the draft — the same with or without
   specs/, so the tip and a published snapshot print the same lines."
  (let ((rows (read-followed-drafts root)))
    (loop for (label file) in (followed-draft-files)
          collect (cons label
                        (or (getf (find file rows :key (lambda (r) (getf r :file)) :test #'equal) :status)
                            "(not in data/followed-drafts.sexp at build)")))))

(defun followed-drafts-problems (&optional (root (%tree-root)))
  "What makes ROOT's data/followed-drafts.sexp stale or wrong: a row per
   FOLLOWED-DRAFT-FILES entry, in order, with its label; each row's
   :SHA256 data/spec-cache.sexp's for its file (a draft that moved moves
   that digest); and, where ROOT has specs/, each row's :STATUS the
   draft's own (%DRAFT-STATUS). A list of strings; NIL when it is
   current."
  (let ((rows (read-followed-drafts root))
        (cache (%read-data "spec-cache.sexp" root))
        (problems '()))
    (unless (equal (mapcar (lambda (r) (list (getf r :label) (getf r :file))) rows) (followed-draft-files))
      (push (format nil "data/followed-drafts.sexp's rows ~s are not ~s"
                    (mapcar (lambda (r) (getf r :file)) rows) (followed-draft-files))
            problems))
    (dolist (r rows)
      (let ((cached (getf (find (getf r :file) cache :key (lambda (c) (getf c :file)) :test #'equal) :sha256))
            (status (%draft-status (getf r :file) root)))
        (unless (equal cached (getf r :sha256))
          (push (format nil "~a: data/followed-drafts.sexp has digest ~a, data/spec-cache.sexp ~a" (getf r :file) (getf r :sha256) cached)
                problems))
        (when (and status (not (equal status (getf r :status))))
          (push (format nil "~a: data/followed-drafts.sexp says ~s, the draft ~s" (getf r :file) (getf r :status) status)
                problems))))
    (nreverse problems)))

(defun write-followed-drafts (&optional (root (%tree-root)))
  "Write ROOT's data/followed-drafts.sexp from specs/: each draft's status
   (%DRAFT-STATUS) and data/spec-cache.sexp's digest of it. Signals, and
   writes nothing, when a draft or its cache row is missing. Run when a
   tracked draft moves (FOLLOWED-DRAFTS-PROBLEMS, xqueryx-tests' X42z
   cells, are red until then)."
  (let* ((cache (%read-data "spec-cache.sexp" root))
         (rows (loop for (label file) in (followed-draft-files)
                     collect (list label file
                                   (or (getf (find file cache :key (lambda (c) (getf c :file)) :test #'equal) :sha256)
                                       (error "write-followed-drafts: data/spec-cache.sexp has no row for ~a" file))
                                   (or (%draft-status file root)
                                       (error "write-followed-drafts: specs/~a missing or states no status" file))))))
    (with-open-file (out (merge-pathnames "data/followed-drafts.sexp" root)
                         :direction :output :if-exists :supersede :external-format :utf-8)
      (format out ";;;; data/followed-drafts.sexp — the QT4 CG drafts bin/cl-xslt names in --version~%~
                   ;;;; and --help (tools/xslt-cli.lisp, FOLLOWED-DRAFTS): a row per draft, its file~%~
                   ;;;; in specs/, that file's SHA-256 as data/spec-cache.sexp records it, and its~%~
                   ;;;; status line as the draft's own w3c-doctype heading states it. The published~%~
                   ;;;; tree carries no specs/ (decision of 2026-11-30) and carries this, so a snapshot's CLI~%~
                   ;;;; names the drafts as the tip's does (internal record of 2026-12-01). Written by~%~
                   ;;;; XSLT-CLI::WRITE-FOLLOWED-DRAFTS from specs/; re-run it when a draft moves~%~
                   ;;;; (xqueryx-tests' X42z cells hold it to data/spec-cache.sexp and specs/).~%(~%")
      (loop for (label file sha256 status) in rows
            do (format out " (:label ~s :file ~s~%  :sha256 ~s~%  :status ~s)~%" label file sha256 status))
      (format out ")~%"))
    rows))

(defparameter +followed-drafts+
  (followed-drafts)
  "(LABEL . STATUS) for each QT4 draft the engine follows, read from
   data/followed-drafts.sexp when this file is loaded (FOLLOWED-DRAFTS;
   until internal record of 2026-12-01 from specs/, which the published tree does not carry).
   --help and --version print them.")

(defparameter +usage+
  (format nil "cl-xslt — XSLT 3.0 and 4.0 transformation (cl-xml-vocabularies)

usage:  cl-xslt -xsl:FILE [-s:FILE] [-o:FILE] [options] [params]

  -xsl:FILE     stylesheet                                   (required)
  -s:FILE       source document; omit only with -it:
  -o:FILE       output file                          (default: stdout)
  -it:NAME      start at the named template instead of matching
  -im:NAME      apply templates in the named mode
  -            read the source document from stdin
  -xsltversion:V  the processor's XSLT level, 3.0 (default) or 4.0
  -xmlversion:V   the run's XML version, 1.0 or 1.1; by default 1.0. A source
                declaring version=\"1.1\" makes the run 1.1 even with
                -xmlversion:1.0, and a warning on stderr says so. It decides
                which characters codepoints-to-string accepts; the output is
                still written as the version xsl:output names

Paths may be given as filesystem paths or as file: URLs, so an oXygen
scenario can use either ${xml}/${xsl}/${out} or ${xmlu}/${xslu}/${outu}.

  name=value    stylesheet parameter, supplied as xs:string
  ?name=EXPR    stylesheet parameter, supplied as the value of the
                XPath expression EXPR

  --no-notices          no conformance notices: the lines on stderr that say
                        the run met something known to be answered wrongly
  --strict-conformance  such a notice is an error, and there is no result

  -readings:B   the readings to run under: default, strict-text or
                suite-compatible (each bundle sets every switch)
  -reading:SWITCH=VALUE  one switch set past the bundle; repeatable —
                lower-version-stylesheets=honour-stylesheet-version|processor-level
                  |processor-level-except-version-keyed,
                float-narrowing=nearest|truncate. A switch that decides an
                answer says so in a reading-applied notice, and an error it may
                have chosen names it; system-property(
                'Q{urn:cl-xml-vocabularies:readings}profile') answers them

  -q            suppress the banner on error (message only)
  --help        this text
  --version     engine version, and the 4.0 drafts it follows

XSLT 4.0, XPath 4.0 and F&O 4.0 are supported, following these QT4
Community Group drafts:
~{~&  ~a  ~a~}
-xsltversion:4.0 switches the processor to XSLT 4.0 (Saxon's spelling):
there a stylesheet declaring version=\"4.0\" gets them, and one declaring a
lower version keeps that version's rules but may call F&O 4.0's functions
— each one used is reported on stderr, since the stylesheet will then not
run on an XSLT 3.0 processor. At the default level, 3.0, this is an XSLT
3.0 processor, and a stylesheet declaring version=\"4.0\" is processed
forwards compatibly (XSLT 3.0 section 3.10, Forwards Compatible Processing).

Parameter typing, which bites: `n=21` supplies the STRING \"21\", so a
stylesheet doing `$n * 2` raises XPTY0004 — only untypedAtomic is cast
to a number. Use `?n=21` for a number, `?n=xs:date('2026-01-01')` for a
date, and so on. This matches Saxon.

exit codes:  0 ok   1 transform or input error   2 usage error"
          (loop for (label . status) in +followed-drafts+ append (list label status))))

(define-condition usage-error (error)
  ((text :initarg :text :reader usage-error-text))
  (:report (lambda (c s) (write-string (usage-error-text c) s))))

(defun starts-with (prefix string)
  (and (>= (length string) (length prefix))
       (string= prefix string :end2 (length prefix))))

(defun flag-value (arg name)
  "Saxon's `-name:value` shape. Returns the value, or NIL if ARG is not
   this flag. An empty value is a usage error rather than a silent NIL —
   `-o:` with nothing after it is a mistake, not a request for stdout."
  (let ((prefix (concatenate 'string "-" name ":")))
    (when (starts-with prefix arg)
      (let ((v (subseq arg (length prefix))))
        (when (zerop (length v))
          (error 'usage-error :text (format nil "~A needs a value" prefix)))
        v))))

(defun as-path (s)
  "Accept either a filesystem path or a file: URL.

   oXygen offers both macro forms for a custom engine's command line —
   `${xml}` `${xsl}` `${out}` are paths, `${xmlu}` `${xslu}` `${outu}`
   are URLs — and a scenario author picks one without thinking about
   which the engine wants. Accepting both removes a whole class of
   integration failure whose only symptom would be a file-not-found on
   a file that plainly exists. Percent-escapes are decoded because a
   URL from an editor routinely carries %20 for a space."
  (if (or (starts-with "file://" s) (starts-with "file:/" s))
      (let* ((rest (cond ((starts-with "file://localhost/" s) (subseq s 16))
                         ((starts-with "file://" s) (subseq s 7))
                         (t (subseq s 5))))
             (decoded (with-output-to-string (o)
                        (loop with i = 0
                              while (< i (length rest))
                              do (let ((c (char rest i)))
                                   (if (and (char= c #\%) (< (+ i 2) (length rest)))
                                       (progn (write-char (code-char
                                                           (parse-integer rest :start (1+ i) :end (+ i 3)
                                                                               :radix 16))
                                                          o)
                                              (incf i 3))
                                       (progn (write-char c o) (incf i))))))))
        (pathname (if (starts-with "/" decoded) decoded (concatenate 'string "/" decoded))))
      (pathname s)))

(defstruct (invocation (:conc-name inv-))
  stylesheet source output initial-template initial-mode
  (parameters '()) (quiet nil) (stdin-source nil)
  ;; a conformance notice: :SAID on stderr, :SILENT, or :STRICT, an error
  ;; (internal record of 2026-12-03)
  (notices :said)
  ;; -xsltversion:V, the processor's XSLT level (X42 item 0)
  (processor-version :3.0)
  ;; -xmlversion:V, the run's XML version, "1.0" or "1.1"; NIL lets the
  ;; source decide (internal record of 2026-12-08, decision of 2026-12-07)
  (xml-version nil)
  ;; -readings:B and each -reading:SWITCH=VALUE, the profile's designator
  ;; (:BUNDLE B SWITCH VALUE …); NIL asks for none (internal record of 2026-12-09, decision of 2026-12-06)
  (readings nil))

(defun reading-keyword (text)
  "A bundle, switch or value as the command line spells it (`suite-compatible'), as the
   keyword the profile takes."
  (intern (string-upcase text) :keyword))

(defun check-readings (readings)
  "READINGS, the profile's designator, refused before the run when it names a bundle, switch
   or value the registry does not know: a usage error naming the refusal's code
   (Q{urn:cl-xml-vocabularies:readings}UNKNOWN-READING)."
  (when readings
    (handler-case
        (funcall (find-symbol "RESOLVE-READINGS" "CL-XML-VOCABULARIES/DOM") readings)
      (error (e) (error 'usage-error :text (princ-to-string e))))))

(defun parse-args (args)
  "ARGS is the argument list without the program name."
  (let ((inv (make-invocation)))
    (dolist (a args)
      (let (v)
        (cond
          ((or (string= a "--help") (string= a "-h") (string= a "-?"))
           (return-from parse-args :help))
          ((or (string= a "--version") (string= a "-version"))
           (return-from parse-args :version))
          ((string= a "-q") (setf (inv-quiet inv) t))
          ((member a '("--no-notices" "--strict-conformance") :test #'string=)
           (unless (eq (inv-notices inv) :said)
             (error 'usage-error :text "give one of --no-notices and --strict-conformance"))
           (setf (inv-notices inv) (if (string= a "--no-notices") :silent :strict)))
          ((string= a "-") (setf (inv-stdin-source inv) t))
          ((setf v (flag-value a "xsl")) (setf (inv-stylesheet inv) v))
          ((setf v (flag-value a "s"))   (setf (inv-source inv) v))
          ((setf v (flag-value a "o"))   (setf (inv-output inv) v))
          ((setf v (flag-value a "it"))  (setf (inv-initial-template inv) v))
          ((setf v (flag-value a "im"))  (setf (inv-initial-mode inv) v))
          ;; Saxon 13's spelling: -xsltversion:4.0 switches the processor
          ;; to XSLT 4.0 (XEVAL::*XSLT-PROCESSOR-VERSION*, X42 item 0)
          ((setf v (flag-value a "xsltversion"))
           (setf (inv-processor-version inv)
                 (cond ((string= v "4.0") :4.0)
                       ((string= v "3.0") :3.0)
                       (t (error 'usage-error
                                 :text (format nil "-xsltversion: is 3.0 or 4.0, not ~A" v))))))
          ;; -xmlversion:1.1 makes the run XML 1.1 (Saxon's spelling of the
          ;; option): FOCH0001 and the XPath text's characters by XML 1.1's
          ;; Char (internal record of 2026-12-08, decision of 2026-12-07); 1.0 does not hold a 1.1 source
          ;; to 1.0: the source wins, with a `Warning:' on stderr (decision of 2026-12-08)
          ((setf v (flag-value a "xmlversion"))
           (unless (member v '("1.0" "1.1") :test #'string=)
             (error 'usage-error
                    :text (format nil "-xmlversion: is 1.0 or 1.1, not ~A" v)))
           (setf (inv-xml-version inv) v))
          ;; the readings (internal record of 2026-12-09, decision of 2026-12-06): one bundle, then any
          ;; number of switches, each SWITCH=VALUE
          ((setf v (flag-value a "readings"))
           (setf (getf (inv-readings inv) :bundle) (reading-keyword v)))
          ((setf v (flag-value a "reading"))
           (let ((eq (position #\= v)))
             (unless (and eq (< 0 eq (1- (length v))))
               (error 'usage-error :text (format nil "-reading: is SWITCH=VALUE, not ~A" v)))
             (setf (inv-readings inv)
                   (append (inv-readings inv)
                           (list (reading-keyword (subseq v 0 eq))
                                 (reading-keyword (subseq v (1+ eq))))))))
          ;; `?name=expr` before `name=value`: the leading ? is what
          ;; distinguishes them, and a name cannot begin with one.
          ((and (starts-with "?" a) (find #\= a))
           (let ((eq (position #\= a)))
             (push (cons (subseq a 1 eq) (cons :xpath (subseq a (1+ eq))))
                   (inv-parameters inv))))
          ((and (find #\= a) (not (starts-with "-" a)))
           (let ((eq (position #\= a)))
             (push (cons (subseq a 0 eq) (cons :string (subseq a (1+ eq))))
                   (inv-parameters inv))))
          ((starts-with "-" a)
           (error 'usage-error :text (format nil "unknown option ~A" a)))
          (t (error 'usage-error :text (format nil "unexpected argument ~A" a))))))
    (unless (inv-stylesheet inv)
      (error 'usage-error :text "no stylesheet (-xsl:FILE)"))
    (when (and (not (inv-source inv))
               (not (inv-stdin-source inv))
               (not (inv-initial-template inv)))
      (error 'usage-error
             :text "no source document: give -s:FILE, or `-` for stdin, or -it:NAME"))
    (setf (inv-parameters inv) (nreverse (inv-parameters inv)))
    (check-readings (inv-readings inv))
    inv))

(defun read-stdin ()
  (with-output-to-string (out)
    (loop for line = (read-line *standard-input* nil nil)
          while line do (write-line line out))))

(defun resolve-parameters (params)
  "Turn parsed (name . (kind . text)) pairs into the (name . value)
   alist xslt:transform's :parameters takes. XPath values are evaluated
   with no context item, which is why `?n=.` is an error rather than a
   surprise."
  (loop for (name kind . text) in params
        collect (cons name
                      (ecase kind
                        (:string text)
                        (:xpath
                         (handler-case
                             (funcall (find-symbol "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL")
                                      text)
                           (error (e)
                             (error 'usage-error
                                    :text (format nil "?~A: ~A" name e)))))))))

(defun parse-input (what path)
  (handler-case
      (funcall (find-symbol "SCAFFOLD-PARSE" "CL-XML-VOCABULARIES/DOM") path)
    (error (e)
      (error "~A: ~A" what e))))

(defun call-with-notices (inv thunk)
  "THUNK's value, a result, with its conformance notices (internal record of 2026-12-03) done with
   as INV says: each a line on stderr, dropped, or an error in the result's
   place. Standard output and the exit status are as without them, but under
   --strict-conformance. Under --no-notices they are still collected, and dropped: an error
   a reading chose names that reading (CALL-NAMING-READINGS) however notices are said."
  (let ((dom (find-package "CL-XML-VOCABULARIES/DOM")))
    (destructuring-bind (notices result &rest more)
        (multiple-value-list
         (funcall (find-symbol "CALL-COLLECTING-CONFORMANCE-NOTICES" dom) thunk
                  :location (inv-stylesheet inv)
                  :strict (eq (inv-notices inv) :strict)))
      (declare (ignore more))
      (unless (eq (inv-notices inv) :silent)
        (dolist (notice notices)
          (format *error-output* "cl-xslt: ~A~%" notice)))
      result)))

(defun call-naming-readings (thunk)
  "THUNK's values; but an error that leaves it after a reading decided an answer (a
   READING-APPLIED notice collected, NOTE-READING-APPLIED) is said again with those
   readings named, SWITCH=VALUE, in its description — the reading may have chosen it
   (internal record of 2026-12-09, decision of 2026-12-06). Called inside the collection, so the notices are still there."
  (handler-case (funcall thunk)
    (error (e)
      (let* ((dom (find-package "CL-XML-VOCABULARIES/DOM"))
             (open (symbol-value (find-symbol "*CONFORMANCE-COLLECTOR*" dom)))
             (readings
               (loop for (cause) in (and open (car open))
                     for name = (symbol-name cause)
                     when (starts-with "READING-APPLIED/" name)
                       ;; the cause names SWITCH=VALUE: the profile's binding is
                       ;; gone by here (the door made it inside THUNK)
                       collect (string-downcase (subseq name 16)))))
        ;; the API door names them already (internal record of 2026-12-09, decision of 2026-12-09): said once
        (if (and readings
                 (not (typep e (find-symbol "READING-NAMED-ERROR" dom))))
            (error "~A~%  (under the reading~p ~{~a~^, ~}, which decided part of this run)"
                   e (length readings) (reverse readings))
            (error e))))))

(defun run (inv)
  (let* ((dom (find-package "CL-XML-VOCABULARIES/DOM"))
         (xslt (find-package "CL-XML-VOCABULARIES/XSLT"))
         (parse (find-symbol "SCAFFOLD-PARSE" dom))
         (transform (find-symbol "TRANSFORM-TO-STRING" xslt))
         (stylesheet (parse-input "stylesheet" (as-path (inv-stylesheet inv))))
         (source (cond ((inv-stdin-source inv)
                        (handler-case (funcall parse (read-stdin))
                          (error (e) (error "stdin: ~A" e))))
                       ((inv-source inv)
                        (parse-input "source" (as-path (inv-source inv))))
                       (t nil)))
         ;; the one seam the switch is (X42 item 0)
         (level (find-symbol "*XSLT-PROCESSOR-VERSION*" "CL-XML-VOCABULARIES/EVAL"))
         (result (progv (list level) (list (inv-processor-version inv))
                   (call-with-notices
                    inv
                    (lambda ()
                      (call-naming-readings
                       (lambda ()
                         (apply transform stylesheet source
                                :parameters (resolve-parameters (inv-parameters inv))
                                (append
                                 (when (inv-readings inv)
                                   (list :readings (inv-readings inv)))
                                 (when (inv-xml-version inv)
                                   (list :xml-version (inv-xml-version inv)))
                                 (when (inv-initial-template inv)
                                   (list :initial-template (inv-initial-template inv)))
                                 (when (inv-initial-mode inv)
                                   (list :initial-mode (inv-initial-mode inv))))))))))))
    (if (inv-output inv)
        (with-open-file (o (as-path (inv-output inv)) :direction :output
                           :if-exists :supersede :if-does-not-exist :create
                           :external-format :utf-8)
          (write-string result o))
        (write-string result *standard-output*))
    0))

(defun engine-version ()
  (or (ignore-errors
        (asdf:component-version (asdf:find-system "cl-xml-vocabularies")))
      "unknown"))

(defun main (args)
  "Returns the process exit code. ARGS excludes the program name.
   Every path returns rather than exits, so this is testable in-image —
   TOPLEVEL is the only thing that calls SB-EXT:EXIT."
  (handler-case
      (let ((inv (parse-args args)))
        (case inv
          (:help    (write-line +usage+) 0)
          (:version (format t "cl-xslt (cl-xml-vocabularies ~A)~%XSLT 3.0 and 4.0; XSLT 4.0, XPath 4.0 and F&O 4.0 follow the QT4 CG drafts:~{~%  ~a  ~a~}~%-xsltversion:4.0 gives a version=\"4.0\" stylesheet them and lets a lower-version stylesheet call F&O 4.0's functions; at the default 3.0 a version=\"4.0\" stylesheet is forwards compatible~%"
                            (engine-version)
                            (loop for (label . status) in +followed-drafts+ append (list label status)))
                    0)
          (t (run inv))))
    (usage-error (e)
      (format *error-output* "cl-xslt: ~A~%~%~A~%" e +usage+)
      2)
    ;; `cl-xslt … | head` closes the pipe under us. Unix convention is
    ;; to die quietly, not to report; without this the tool prints
    ;; "Couldn\'t write to #<FD-STREAM …>" and exits 1 on a pipeline
    ;; that did exactly what the user asked. Caught SPECIFICALLY rather
    ;; than as STREAM-ERROR, because a redirect that fails on a full
    ;; disk is a real failure and must keep its exit 1.
    (sb-int:broken-pipe () 0)
    (error (e)
      (format *error-output* "cl-xslt: ~A~%" e)
      1)))

(defun toplevel ()
  "Entry point for the dumped core.

   DISABLE-DEBUGGER first: a dumped image that drops into the SBCL
   debugger on a malformed input file hangs whatever invoked it, and
   oXygen would simply wait forever.

   FINISH-OUTPUT before exit, and this is not defensive tidying — it is
   a measured bug. `sb-ext:exit :abort t` does not unwind, so it does
   not flush: the binary wrote a correct `-o:FILE` while
   `cl-xslt ... > out` produced ZERO BYTES, and `| cat` produced
   nothing. It looked fine at a terminal, where a newline flushed the
   line-buffered stream, and failed in exactly the shape a caller like
   oXygen uses. :abort t is still right — a CLI should not unwind a
   100 MB image or run arbitrary exit hooks to quit — so the flush is
   explicit instead. Wrapped in IGNORE-ERRORS because a closed or
   broken pipe (`| head`) must not turn a successful run into a crash."
  (sb-ext:disable-debugger)
  (setf sb-ext:*default-external-format* :utf-8)
  (let ((code (main (rest sb-ext:*posix-argv*))))
    (ignore-errors (finish-output *standard-output*))
    (ignore-errors (finish-output *error-output*))
    (sb-ext:exit :code code :abort t)))
