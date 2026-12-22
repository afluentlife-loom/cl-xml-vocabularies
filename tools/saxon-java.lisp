;;;; saxon-java.lisp — Saxon-HE for Java as an oracle arm, found per host,
;;;; and the command-line invocation saxon-ee-oracle shares.
;;;;
;;;; WHY A JAVA ARM. tools/saxon-differential.lisp arbitrates through
;;;; SaxonC-HE, a native library only one host has; Saxon-HE for Java is on
;;;; both (decision of 2026-11-20, internal record of 2026-11-20): MacPorts on the x86-64 Intel Mac
;;;; (/opt/local/share/java/saxon-he.jar beside xmlresolver-6.1.1.jar, which
;;;; the port omits and David installed), Homebrew on the Apple M5 Max machine (the formula's
;;;; libexec: saxon-he-13.0.jar, whose manifest's Class-Path names its lib/
;;;; jars). This file finds it and runs it — transform and query, file and
;;;; string — so a host without SaxonC can arbitrate against Saxon itself.
;;;;
;;;; DISCOVERY, in order: SAXON_HE_CLASSPATH (a classpath, used as given;
;;;; "off" for none), else the first of *LAYOUTS* whose directory holds
;;;; saxon-he.jar or saxon-he-VERSION.jar, with every xmlresolver*.jar beside
;;;; it. The java is SAXON_HE_JAVA when set, else the first of
;;;; $JAVA_HOME/bin/java and *JAVA-CANDIDATES* that answers `-version' — the
;;;; macOS /usr/bin/java stub on a host with no runtime does not (measured on
;;;; the Apple M5 Max machine, 2026-11-20: "Unable to locate a Java Runtime").
;;;;
;;;; OPTIONAL, saxon-ee-oracle's convention: nothing found, or a probe that
;;;; does not answer product-version "HE …", is JAVA-AVAILABLE-P NIL with
;;;; JAVA-UNAVAILABLE-REASON saying why — never an error. The probe runs
;;;; once per image; RESET forgets it.
;;;;
;;;; SHARED WITH saxon-ee-oracle: CALL-SAXON (one JVM run, the result read
;;;; back from `-o:'), TRANSFORM-OPTIONS and QUERY-OPTIONS (the arguments, in
;;;; the order the oracle has always passed them) and READ-OUTPUT. The
;;;; oracle passes its own java, classpath and `-t'; what it answers is
;;;; unchanged (internal record of 2026-11-20 S2, its argument vectors and values compared).

(defpackage #:saxon-java
  (:use #:cl)
  (:export #:discover #:probe #:java-available-p #:java-unavailable-reason
           #:product-version #:arm #:reset #:*layouts* #:*java-candidates*
           #:call-saxon #:transform-options #:query-options #:read-output
           #:transform-file #:transform #:query-file #:query #:transform-string
           #:saxon-java-error #:saxon-java-error-code #:saxon-java-error-message
           #:error-code #:self-test))

(in-package #:saxon-java)

(defun read-output (path)
  "Read Saxon's result file, tolerating non-UTF-8 output. A stylesheet
   may declare xsl:output encoding=\"iso-8859-1\" (validation-147's
   family — named in docs/saxon-ee-capture-list.md item 10) and Saxon
   honours it; reading that as UTF-8 dies on the first high octet.
   Latin-1 maps every octet, so the fallback is total; the capture
   records bytes faithfully either way."
  (handler-case (uiop:read-file-string path)
    (error ()
      (with-open-file (s path :external-format :latin-1)
        (let ((text (make-string (file-length s))))
          (subseq text 0 (read-sequence text s)))))))

(defun call-saxon (java classpath main-class options out)
  "One JVM run of MAIN-CLASS (net.sf.saxon.Transform or net.sf.saxon.Query)
   on CLASSPATH with OPTIONS, whose `-o:' names OUT.
   Returns (values RESULT-STRING NIL STDERR) on exit status 0, RESULT read
   back from OUT by READ-OUTPUT, or (values NIL STDERR STDERR) otherwise —
   Saxon's own stderr, where its error codes are. saxon-ee-oracle's
   invocation since 2026-08-21, shared (internal record of 2026-11-20): it passes its own
   java, classpath and `-t'."
  (multiple-value-bind (output error-output status)
      (uiop:run-program (list* (namestring java) "-cp" classpath main-class options)
                        :output '(:string :stripped t)
                        :error-output '(:string :stripped t)
                        :ignore-error-status t)
    (declare (ignore output))
    (if (zerop status)
        (values (read-output out) nil error-output)
        (values nil error-output error-output))))

(defun transform-options (&key stylesheet out source initial-template validation xsd params)
  "net.sf.saxon.Transform's arguments, in the order saxon-ee-oracle has
   always passed them: -xsl, -o, then -s, -it, -val, -xsd and the
   parameters, each only when given. PARAMS is an alist of (name . value)."
  (append
   (list (format nil "-xsl:~a" (namestring stylesheet))
         (format nil "-o:~a" (namestring out)))
   ;; NIL source is legal when INITIAL-TEMPLATE names the
   ;; entry point (-it needs no -s) — the probe convention.
   (when source (list (format nil "-s:~a" (namestring source))))
   ;; T means the bare `-it` — Saxon's spelling of the
   ;; XSLT 3.0 default initial template
   ;; xsl:initial-template (XSLT 3.0 §2.3.4), the XSLT30TS
   ;; convention for a case with no source and no
   ;; <initial-template>.
   (when initial-template
     (list (if (eq initial-template t)
               "-it"
               (format nil "-it:~a" initial-template))))
   (when validation (list (format nil "-val:~a" validation)))
   ;; XSD: schema documents preloaded into the schema
   ;; pool — Saxon's spelling of an XSLT30TS
   ;; environment's <schema role="stylesheet-import"
   ;; file=…/>, which a namespace-only xsl:import-schema
   ;; resolves against. Six import-schema cases error
   ;; XPST0008/XTSE1520 without this (measured
   ;; 2026-09-01, the only corpus-unexpected errors in
   ;; the Part A capture).
   ;; COLON-separated on this build, not the documented
   ;; semicolon: measured 2026-09-01, ";" and " " both
   ;; make Saxon read the list as ONE filename, and a
   ;; repeated -xsd is refused outright; ":" splits.
   (when xsd
     (list (format nil "-xsd:~{~a~^:~}"
                   (mapcar #'namestring xsd))))
   (loop for (name . value) in params
         collect (format nil "~a=~a" name value))))

(defun query-options (&key query out source validation params)
  "net.sf.saxon.Query's arguments, in saxon-ee-oracle's order: -q, -o, then
   -s, -val and the external variables, each only when given. PARAMS is an
   alist of (name . value)."
  (append
   (list (format nil "-q:~a" (namestring query))
         (format nil "-o:~a" (namestring out)))
   (when source (list (format nil "-s:~a" (namestring source))))
   (when validation (list (format nil "-val:~a" validation)))
   (loop for (name . value) in params
         collect (format nil "~a=~a" name value))))

(defparameter *layouts*
  '((:macports #P"/opt/local/share/java/")
    (:homebrew #P"/opt/homebrew/opt/saxon/libexec/")
    (:homebrew #P"/usr/local/opt/saxon/libexec/"))
  "Where a package manager puts Saxon-HE for Java, tried in order: (NAME
   DIRECTORY). MacPorts (the x86-64 Intel Mac, decision of 2026-11-20) installs saxon-he.jar,
   and the xmlresolver jar the port omits sits beside it; Homebrew (the Apple M5 Max machine,
   or /usr/local on an Intel) installs saxon-he-VERSION.jar, whose
   manifest's Class-Path names its lib/ jars. Rebound to a fixture
   directory to test a layout on a host that lacks it (internal record of 2026-11-20).")

(defparameter *java-candidates*
  '("/opt/homebrew/opt/openjdk/bin/java" "/usr/local/opt/openjdk/bin/java" "/usr/bin/java")
  "Java binaries tried in order after $JAVA_HOME/bin/java: Homebrew's
   OpenJDK (arm64, then Intel), then /usr/bin/java — MacPorts' OpenJDK 21 on
   the x86-64 Intel Mac (decision of 2026-11-20), a stub naming no runtime on the Apple M5 Max machine.")

(defun %env (name)
  "The environment variable NAME's value, or NIL when unset or empty."
  (let ((value (uiop:getenv name)))
    (and value (plusp (length value)) value)))

(defun %jar-named-p (path prefix &key version)
  "PATH is a .jar whose name is PREFIX, or PREFIX-… — with VERSION, PREFIX-
   followed by a digit (saxon-he-13.0, never saxon-he-xqj-13.0)."
  (let ((name (pathname-name path))
        (stem (length prefix)))
    (and name
         (equalp (pathname-type path) "jar")
         (or (string-equal name prefix)
             (and (> (length name) (1+ stem))
                  (string-equal prefix name :end2 stem)
                  (char= #\- (char name stem))
                  (or (not version) (digit-char-p (char name (1+ stem)))))))))

(defun %layout-jars (directory)
  "The classpath DIRECTORY holds: its saxon-he jar first, then every
   xmlresolver jar beside it (MacPorts' layout); NIL without a saxon-he jar.
   Symlinks are not resolved, so a jar is named as the layout names it."
  (let* ((jars (sort (mapcar #'namestring
                             (directory (merge-pathnames "*.jar" directory)
                                        :resolve-symlinks nil))
                     #'string<))
         (saxon (find-if (lambda (j) (%jar-named-p j "saxon-he" :version t)) jars)))
    (when saxon
      (cons saxon (remove-if-not (lambda (j) (%jar-named-p j "xmlresolver")) jars)))))

(defun %classpath (layouts &key (env (%env "SAXON_HE_CLASSPATH")))
  "(values JARS LAYOUT NIL) — from ENV, SAXON_HE_CLASSPATH's value (LAYOUT
   :ENV), else the first of LAYOUTS holding a saxon-he jar — or (values NIL
   NIL REASON)."
  (cond
    ((and env (string-equal env "off"))
     (values nil nil "SAXON_HE_CLASSPATH=off"))
    (env
     ;; the host's search-path separator (`;' on Windows, where `:' is a drive's)
     (let* ((jars (remove "" (uiop:split-string env :separator (string (uiop:inter-directory-separator)))
                          :test #'string=))
            (missing (remove-if #'probe-file jars)))
       (if (or missing (null jars))
           (values nil nil (format nil "SAXON_HE_CLASSPATH names ~:[nothing~;~:*~{~a~^, ~}, which does not exist~]"
                                   missing))
           (values jars :env nil))))
    (t
     (dolist (layout layouts
                     (values nil nil (format nil "no saxon-he jar in ~{~a~^, ~}"
                                             (mapcar (lambda (l) (namestring (second l))) layouts))))
       (let ((jars (%layout-jars (second layout))))
         (when jars (return (values jars (first layout) nil))))))))

(defun %java ()
  "(values JAVA NIL), the first java that answers `-version' — SAXON_HE_JAVA
   alone when it is set, else $JAVA_HOME/bin/java and *JAVA-CANDIDATES* — or
   (values NIL REASON)."
  (let* ((forced (%env "SAXON_HE_JAVA"))
         (home (%env "JAVA_HOME"))
         (candidates (if forced
                         (list forced)
                         (append (and home (list (namestring (merge-pathnames
                                                              "bin/java" (uiop:ensure-directory-pathname home)))))
                                 *java-candidates*)))
         (tried '()))
    (dolist (java candidates
                  (values nil (format nil "no java answers -version (~:[none of ~{~a~^, ~} exists~;~:*~{~a~^; ~}~])"
                                      (reverse tried) candidates)))
      (when (probe-file java)
        (let ((status (nth-value 2 (uiop:run-program (list java "-version")
                                                     :output nil :error-output nil
                                                     :ignore-error-status t))))
          (if (zerop status)
              (return (values java nil))
              (push (format nil "~a exits ~d" java status) tried)))))))

(defun discover (&key (layouts *layouts*))
  "Saxon-HE for Java on this host, found but not run: (values PLIST NIL),
   PLIST (:LAYOUT NAME :JAVA PATH :JARS LIST :CLASSPATH STRING), or (values
   NIL REASON). PROBE says whether what was found answers."
  (multiple-value-bind (jars layout why) (%classpath layouts)
    (if (null jars)
        (values nil why)
        (multiple-value-bind (java why) (%java)
          (if (null java)
              (values nil why)
              (values (list :layout layout :java java :jars jars
                            :classpath (format nil (format nil "~~{~~a~~^~a~~}" (uiop:inter-directory-separator)) jars))
                      nil))))))

(defparameter *probe-stylesheet*
  "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'><xsl:output method='text'/><xsl:template name='xsl:initial-template'><xsl:value-of select=\"system-property('xsl:product-version')\"/></xsl:template></xsl:stylesheet>"
  "Answers Saxon's product version, \"HE 13.0\" for Saxon-HE 13.0: the
   probe reads it rather than trusting that a jar exists — an empty or
   foreign jar under the right name is found by DISCOVER and refused here.")

(defun %one-line (text)
  "TEXT on one line, at most 300 characters: a reason, not a transcript."
  (let ((flat (substitute #\Space #\Newline (string-trim '(#\Space #\Newline) (or text "")))))
    (subseq flat 0 (min 300 (length flat)))))

(defun probe (arm)
  "Run *PROBE-STYLESHEET* on ARM (a DISCOVER plist): (values VERSION NIL)
   when it answers a product version beginning \"HE \", else (values NIL
   REASON)."
  (uiop:with-temporary-file (:pathname xsl :type "xsl")
    (with-open-file (s xsl :direction :output :if-exists :supersede)
      (write-string *probe-stylesheet* s))
    (uiop:with-temporary-file (:pathname out :type "txt")
      (multiple-value-bind (result diagnostic)
          (call-saxon (getf arm :java) (getf arm :classpath) "net.sf.saxon.Transform"
                      (transform-options :stylesheet xsl :out out :initial-template t)
                      out)
        (let ((version (and result (string-trim '(#\Space #\Newline) result))))
          (cond ((and version (> (length version) 3) (string= "HE " version :end2 3))
                 (values version nil))
                (version
                 (values nil (format nil "~a answers product-version ~s, not Saxon-HE"
                                     (getf arm :classpath) version)))
                (t
                 (values nil (format nil "~a does not run: ~a"
                                     (getf arm :classpath) (%one-line diagnostic))))))))))

(defvar *arm* :unknown
  "The arm in use: a DISCOVER plist that PROBE answered, NIL, or :UNKNOWN (not
   looked for yet). Cached — the probe is a JVM start.")

(defvar *version* nil
  "The product version the probe answered (\"HE 13.0\"), once available.")

(defvar *unavailable-reason* nil
  "Why JAVA-AVAILABLE-P is NIL, once known: DISCOVER's or PROBE's reason.")

(defun reset ()
  "Forget the arm, so the next JAVA-AVAILABLE-P discovers and probes again
   (after SAXON_HE_CLASSPATH or *LAYOUTS* changed)."
  (setf *arm* :unknown *version* nil *unavailable-reason* nil))

(defun java-available-p ()
  "T when Saxon-HE for Java was found on this host and answered the probe.
   Discovered and probed once, then cached (RESET forgets); any error on the
   way is an unavailable arm with its reason, never a signal."
  (when (eq *arm* :unknown)
    (setf *arm*
          (handler-case
              (multiple-value-bind (arm why) (discover)
                (if (null arm)
                    (progn (setf *unavailable-reason* why) nil)
                    (multiple-value-bind (version why) (probe arm)
                      (if version
                          (progn (setf *version* version) arm)
                          (progn (setf *unavailable-reason* why) nil)))))
            (error (e)
              (setf *unavailable-reason* (%one-line (princ-to-string e)))
              nil))))
  (and *arm* t))

(defun java-unavailable-reason ()
  "Why JAVA-AVAILABLE-P is NIL — \"no saxon-he jar in …\", \"SAXON_HE_CLASSPATH=off\",
   a java that does not run, a jar that does not answer — or NIL."
  *unavailable-reason*)

(defun product-version ()
  "The arm's product version (\"HE 13.0\"), or NIL when unavailable."
  (and (java-available-p) *version*))

(defun arm ()
  "The arm in use, DISCOVER's plist, or NIL when unavailable."
  (and (java-available-p) *arm*))

(defun %unavailable ()
  "An entry point's answer when the arm is unavailable: (values NIL REASON)."
  (values nil (format nil "Saxon-HE for Java unavailable: ~a" *unavailable-reason*)))

(defun transform-file (stylesheet-path source-path &key params initial-template)
  "Run STYLESHEET-PATH over SOURCE-PATH through Saxon-HE for Java.
   PARAMS is an alist of (name . value) stylesheet parameters;
   INITIAL-TEMPLATE a name for `-it:NAME', or T for the bare `-it'
   (xsl:initial-template), when SOURCE-PATH may be NIL.
   Returns (values RESULT-STRING NIL) or (values NIL DIAGNOSTIC-STRING) —
   Saxon's stderr, its error code in it — as saxon-ee-oracle's
   TRANSFORM-FILE does, without a banner (HE has no licence). Unavailable,
   (values NIL REASON): a caller checks JAVA-AVAILABLE-P first, so a
   missing arm reads as \"skip arbitration\"."
  (if (not (java-available-p))
      (%unavailable)
      (uiop:with-temporary-file (:pathname out :type "xml")
        (multiple-value-bind (result diagnostic)
            (call-saxon (getf *arm* :java) (getf *arm* :classpath) "net.sf.saxon.Transform"
                        (transform-options :stylesheet stylesheet-path :out out
                                           :source source-path :initial-template initial-template
                                           :params params)
                        out)
          (values result diagnostic)))))

(defun query-file (query-path &key source-path params)
  "Run the XQuery at QUERY-PATH through Saxon-HE for Java
   (net.sf.saxon.Query). SOURCE-PATH, when given, is `-s:' (the context
   item); PARAMS an alist of (name . value) external variable bindings.
   Returns as TRANSFORM-FILE does."
  (if (not (java-available-p))
      (%unavailable)
      (uiop:with-temporary-file (:pathname out :type "xml")
        (multiple-value-bind (result diagnostic)
            (call-saxon (getf *arm* :java) (getf *arm* :classpath) "net.sf.saxon.Query"
                        (query-options :query query-path :out out :source source-path
                                       :params params)
                        out)
          (values result diagnostic)))))

(defun transform (stylesheet-text source-text &key params initial-template)
  "String-in convenience wrapper over TRANSFORM-FILE; SOURCE-TEXT may be NIL
   when INITIAL-TEMPLATE names the entry point."
  (uiop:with-temporary-file (:pathname xsl :type "xsl")
    (with-open-file (s xsl :direction :output :if-exists :supersede)
      (write-string stylesheet-text s))
    (if source-text
        (uiop:with-temporary-file (:pathname src :type "xml")
          (with-open-file (s src :direction :output :if-exists :supersede)
            (write-string source-text s))
          (transform-file xsl src :params params :initial-template initial-template))
        (transform-file xsl nil :params params :initial-template initial-template))))

(defun query (query-text &key source-text params)
  "String-in convenience wrapper over QUERY-FILE, mirroring TRANSFORM."
  (uiop:with-temporary-file (:pathname xq :type "xq")
    (with-open-file (s xq :direction :output :if-exists :supersede)
      (write-string query-text s))
    (if source-text
        (uiop:with-temporary-file (:pathname src :type "xml")
          (with-open-file (s src :direction :output :if-exists :supersede)
            (write-string source-text s))
          (query-file xq :source-path src :params params))
        (query-file xq :params params))))

(defun error-code (diagnostic)
  "The first error code in DIAGNOSTIC, Saxon's stderr: four capital letters
   and four digits standing alone (\"  FOAR0001  Integer division by zero\",
   the line Saxon-HE 13.0 writes under \"Error on line …\"), or NIL."
  (when diagnostic
    (flet ((code-at-p (i)
             (and (<= (+ i 8) (length diagnostic))
                  (every #'upper-case-p (subseq diagnostic i (+ i 4)))
                  (every #'digit-char-p (subseq diagnostic (+ i 4) (+ i 8)))
                  (or (zerop i) (not (alphanumericp (char diagnostic (1- i)))))
                  (or (= (+ i 8) (length diagnostic))
                      (not (alphanumericp (char diagnostic (+ i 8))))))))
      (loop for i from 0 below (length diagnostic)
            when (code-at-p i)
              return (subseq diagnostic i (+ i 8))))))

(define-condition saxon-java-error (error)
  ((code :initarg :code :initform nil :reader saxon-java-error-code)
   (message :initarg :message :initform "" :reader saxon-java-error-message))
  (:report (lambda (c s)
             (format s "Saxon-HE (Java) error~@[ (~a)~]: ~a"
                     (saxon-java-error-code c) (saxon-java-error-message c))))
  (:documentation "A refusal from TRANSFORM-STRING: Saxon's error code and its
   stderr — the shape of the SaxonC binding's SAXON-XSLT:SAXON-ERROR."))

(defun transform-string (stylesheet-text source-text)
  "STYLESHEET-TEXT over SOURCE-TEXT, the serialized result as a string —
   SAXON-XSLT:TRANSFORM-STRING's contract, so saxon-differential can hand
   its callers either: a refusal SIGNALS SAXON-JAVA-ERROR with Saxon's error
   code, as the binding signals SAXON-ERROR; an unavailable arm signals too,
   its code NIL."
  (multiple-value-bind (result diagnostic) (transform stylesheet-text source-text)
    (or result
        (error 'saxon-java-error :code (error-code diagnostic)
                                 :message (or diagnostic "")))))

(defun self-test ()
  "The arm's host-independent cells, internal record of 2026-11-20's pins: no java and no Saxon
   needed, so they run on every host and with every backend. Layouts built
   as empty files in a scratch directory — MacPorts' (saxon-he.jar beside
   xmlresolver-6.1.1.jar, a saxon-he-xqj jar and a stranger ignored),
   Homebrew's (saxon-he-13.0.jar, not its -xqj sibling), an empty one and a
   fall-through; the override (\"off\", a missing jar, an existing one);
   ERROR-CODE on Saxon's stderr; and the argument order saxon-ee-oracle has
   always passed. Returns (values PASS FAIL FAILED-CELL-NAMES)."
  (let ((pass 0) (fail 0) (failed '())
        (root (merge-pathnames (format nil "saxon-java-self-test-~36r/" (random (expt 36 8)))
                               (uiop:temporary-directory))))
    (flet ((cell (name ok)
             (if ok (incf pass) (progn (incf fail) (push name failed))))
           (layout (name files)
             (let ((dir (merge-pathnames (format nil "~a/" name) root)))
               (ensure-directories-exist dir)
               (dolist (f files dir)
                 (with-open-file (s (merge-pathnames f dir) :direction :output :if-exists :supersede)
                   (declare (ignore s))))))
           (names (jars) (mapcar (lambda (j) (file-namestring j)) jars)))
      (unwind-protect
           (let ((macports (layout "macports" '("saxon-he.jar" "xmlresolver-6.1.1.jar"
                                                "saxon-he-xqj-13.0.jar" "other.jar")))
                 (homebrew (layout "homebrew" '("saxon-he-13.0.jar" "saxon-he-xqj-13.0.jar")))
                 (empty (layout "empty" '())))
             (cell "MacPorts: saxon-he.jar, then the xmlresolver jar beside it"
                   (equal (names (%layout-jars macports)) '("saxon-he.jar" "xmlresolver-6.1.1.jar")))
             (cell "Homebrew: saxon-he-13.0.jar alone, never the -xqj jar"
                   (equal (names (%layout-jars homebrew)) '("saxon-he-13.0.jar")))
             (cell "an empty directory: no saxon-he jar, the directory named"
                   (multiple-value-bind (jars layout why) (%classpath (list (list :macports empty)) :env nil)
                     (and (null jars) (null layout) (search (namestring empty) why))))
             (cell "an empty MacPorts directory, then Homebrew: :HOMEBREW"
                   (eq :homebrew (nth-value 1 (%classpath (list (list :macports empty) (list :homebrew homebrew))
                                                          :env nil))))
             (cell "the override \"off\": none, and says so"
                   (equal "SAXON_HE_CLASSPATH=off"
                          (nth-value 2 (%classpath (list (list :macports macports)) :env "off"))))
             (cell "the override naming a missing jar: none, the jar named"
                   (search "/nonexistent/saxon-he.jar"
                           (nth-value 2 (%classpath (list (list :macports macports))
                                                    :env "/nonexistent/saxon-he.jar"))))
             (cell "the override naming a jar: that classpath, :ENV, before any layout"
                   (let ((jar (namestring (merge-pathnames "saxon-he-13.0.jar" homebrew))))
                     (multiple-value-bind (jars layout) (%classpath (list (list :macports macports)) :env jar)
                       (and (equal jars (list jar)) (eq layout :env))))))
        (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
      (cell "ERROR-CODE: Saxon-HE 13.0's indented code line"
            (equal "FOAR0001" (error-code (format nil "Error on line 1 column 1 of q.xq:~%  FOAR0001  Integer division by zero"))))
      (cell "ERROR-CODE: an EQName's local part, never a file name's letters"
            (equal "XPTY0004" (error-code "tmpABCD1234.xsl: Q{http://www.w3.org/2005/xqt-errors}XPTY0004 wrong")))
      (cell "ERROR-CODE: none in a message without one"
            (null (error-code "Could not find or load main class net.sf.saxon.Transform")))
      (cell "TRANSFORM-OPTIONS: saxon-ee-oracle's order"
            (equal (transform-options :stylesheet "/s.xsl" :out "/o.xml" :source "/i.xml" :initial-template t
                                      :validation "lax" :xsd '("/a.xsd" "/b.xsd") :params '(("p" . "1")))
                   '("-xsl:/s.xsl" "-o:/o.xml" "-s:/i.xml" "-it" "-val:lax" "-xsd:/a.xsd:/b.xsd" "p=1")))
      (cell "QUERY-OPTIONS: saxon-ee-oracle's order"
            (equal (query-options :query "/q.xq" :out "/o.xml" :source "/i.xml" :params '(("v" . "2")))
                   '("-q:/q.xq" "-o:/o.xml" "-s:/i.xml" "v=2"))))
    (values pass fail (nreverse failed))))
