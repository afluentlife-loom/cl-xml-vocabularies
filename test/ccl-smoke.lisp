;;;; test/ccl-smoke.lisp — the gate label ccl-smoke (internal record of 2026-12-12; decision 2365's bar, decision
;;;; 2433): DOM + XPath load in a COLD Clozure CL and answer as the gate's own SBCL does.
;;;;
;;;;   load       a cold CCL child (test/ccl-smoke-child.lisp), its source registry the
;;;;              directories this image's /xpath was loaded from (so the same tree and the
;;;;              same pins), its FASLs a fresh cache in this process's temporary directory:
;;;;              /xpath loads (LOADED), cl-xml-vocabularies resolves to this image's tree
;;;;              (PIN), and no system loads from outside the registry (LEAKS 0);
;;;;   cells      every cell of test/ccl-smoke-cells.lisp evaluated in the child AND in this
;;;;              image, their canonical values compared one by one: the oracle is this run's
;;;;              SBCL, never a stored file (internal record of 2026-12-12 Q2);
;;;;   census     three constructs the SBCL dependence census cannot see, held here because
;;;;              they bite CCL (internal record of 2026-12-12 R4): a LOAD-TIME-VALUE that can be NIL (CCL 1.14's
;;;;              COMPILE-FILE takes a bare test of one for true:
;;;;              data/host-differences.sexp ccl-load-time-value-nil-test), each booked with
;;;;              its verdict; a store whose new value is another specialised store's SETF
;;;;              value (ARM CCL 1.14 hands it on in the wrong representation, internal record of 2026-12-12:
;;;;              ccl-arm64-store-value; written HOST:SETF-VALUE, it is not counted); and an
;;;;              SBCL-only character name in src/ or test/ (none).
;;;;
;;;; A RED SAYS WHERE AND WHAT FIRST (internal record of 2026-12-12): the CCL's path and port (the child's PORT
;;;; line — x86-64 and ARM64 CCL differ), then the failed checks grouped by their reason, a
;;;; cell's CCL condition TEXT (shown, never compared: the cells compare type and code), with
;;;; the cell ids of each group; the per-check FAIL lines after.
;;;;
;;;; THE ABSENCE RULE (internal record of 2026-12-12 Q2). The CCL is $CCL when set — a host that names one is a CCL
;;;; gate host, and a CCL it names that is not there FAILS — else the command-line CCL where
;;;; this project's hosts keep it (~/play/ccl/1.14/ccl/; the kernel's name by platform,
;;;; CCL-KERNEL-NAMES: lx86cl64 on Linux x86-64, darm64cl or dx86cl64 on macOS), which, found,
;;;; is run and required. A host with neither skips the load and the cells BY NAME, one skip
;;;; saying so; the census cells run on every host.
;;;;
;;;; RUN returns (values PASS FAIL SKIP).

;; HARNESS-OS (internal record of 2026-12-15): the harness's operating-system needs, in Lisp
(eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "../tools/load-without-reload.lisp" #.(cl:or cl:*compile-file-truename* cl:*load-truename*)))
  (cl:funcall (cl:find-symbol "LOAD-WITHOUT-RELOAD" "LOAD-WITHOUT-RELOAD") "cl-xml-vocabularies/harness-os"))

(defpackage #:ccl-smoke-tests
  (:use #:cl)
  (:export #:run))

(in-package #:ccl-smoke-tests)

(defparameter *child-seconds* 1200
  "The longest the CCL child may take, its cold build of /xpath (about 95 s on the x86-64 Intel Mac,
   internal record of 2026-12-12) and the cells: past it the child is killed and the label fails.")

(defun root ()
  "This image's tree, with its slash."
  (namestring (truename (asdf:system-source-directory "cl-xml-vocabularies"))))

(defun ccl-kernel-names (&optional (features *features*))
  "The names of the CCL kernel LOCATE-CCL looks for under ~/play/ccl/1.14/ccl/, in order, on
   the platform FEATURES describe: Clozure CL names its kernel by system and port. Linux
   x86-64: lx86cl64 (internal record of 2026-12-14). Linux on any other port: none (1.14 ships no 64-bit kernel
   for it), so only $CCL finds one. Elsewhere (macOS) as before: darm64cl then dx86cl64 on
   arm64, dx86cl64 otherwise."
  (cond ((member :linux features)
         (if (member :x86-64 features) '("lx86cl64") '()))
        ((member :arm64 features) '("darm64cl" "dx86cl64"))
        (t '("dx86cl64"))))

(defun locate-ccl ()
  "(values PATH NAMED): the CCL to run and whether $CCL named it; PATH NIL when none is
   found. A $CCL that is not a file is returned as named, so the caller fails it."
  (let ((named (uiop:getenv "CCL")))
    (if (and named (plusp (length named)))
        (values (and (probe-file named) named) t named)
        (let ((found (find-if #'probe-file
                              (mapcar (lambda (name)
                                        (merge-pathnames (concatenate 'string "play/ccl/1.14/ccl/" name)
                                                         (user-homedir-pathname)))
                                      (ccl-kernel-names)))))
          (values (and found (namestring found)) nil nil)))))

(defun dependency-name (spec)
  "The system a :DEPENDS-ON entry SPEC names, or NIL for a feature this image lacks. A
   (:REQUIRE NAME) entry names NAME: the umbrella's systems are written so (the trunk rule,
   internal record of 2026-12-02), and an SBCL module among them is dropped by the caller's sb- test."
  (cond ((or (stringp spec) (symbolp spec)) (string-downcase (string spec)))
        ((and (consp spec) (eq (first spec) :version)) (dependency-name (second spec)))
        ((and (consp spec) (eq (first spec) :require)) (dependency-name (second spec)))
        ((and (consp spec) (eq (first spec) :feature))
         (and (uiop:featurep (second spec)) (dependency-name (third spec))))
        (t nil)))

(defun registry-directories (&optional (system "cl-xml-vocabularies/xpath"))
  "The source directory of every system SYSTEM's load reads, as this image resolved them,
   with their slashes, distinct: the child's whole source registry. ASDF and UIOP are the
   child's own, and an SBCL contrib is no system there, so neither is given."
  (let ((seen (make-hash-table :test 'equal)) (dirs '()))
    (labels ((walk (name)
               (unless (or (gethash name seen)
                           (member name '("asdf" "uiop") :test #'string=)
                           (eql 0 (search "sb-" name)))
                 (setf (gethash name seen) t)
                 (let ((s (asdf:find-system name nil)))
                   (when s
                     (let ((d (asdf:system-source-directory s)))
                       (when d (pushnew (namestring (truename d)) dirs :test #'string=)))
                     (dolist (spec (append (asdf:system-defsystem-depends-on s)
                                           (asdf:system-depends-on s)))
                       (let ((dep (dependency-name spec)))
                         (when dep (walk dep)))))))))
      (walk system))
    (pushnew (root) dirs :test #'string=)
    (sort dirs #'string<)))

(defparameter *maybe-nil-heads*
  '("find-symbol" "find-package" "if" "when" "unless" "and" "or" "let" "let*"
    "ignore-errors" "gethash" "getf" "assoc" "find" "member" "uiop:getenv")
  "Operators a LOAD-TIME-VALUE's form begins with when its value can be NIL: the forms
   CCL 1.14's COMPILE-FILE misreads under a bare test.")

(defparameter *booked-maybe-nil-load-time-values*
  '(;; never NIL: a LET whose value is the hash table it fills (+CAST-LEXICAL-TESTS+'s)
    ("src/eval/eval.lisp" . 1)
    ;; heddle's names, which the pinned heddle has; tested (AND V (FBOUNDP V) ...) or
    ;; (AND V (BOUNDP V) ...), whose next test is false for NIL, so CCL's misreading of
    ;; the bare V changes no answer
    ("src/fn/regex.lisp" . 2)
    ("src/xsd/facet-compiler.lisp" . 1)
    ;; never NIL: XSL-ELT's (OR (XSL-ELEMENT-SYMBOL NAME) (ERROR ...))
    ("src/xslt/vocabulary.lisp" . 1)
    ;; SB-VM::CLOSE-THREAD-ALLOC-REGION, NIL on every other Lisp and tested (WHEN CLOSE
    ;; (FUNCALL CLOSE)): read by SBCL alone since internal record of 2026-12-12, another Lisp taking
    ;; host:bytes-consed
    ("test/harness.lisp" . 1))
  "(FILE . COUNT) of the LOAD-TIME-VALUE forms in src/, test/ and tools/ that begin with
   one of *MAYBE-NIL-HEADS*, each judged (data/host-differences.sexp
   ccl-load-time-value-nil-test). A file whose count moves fails the census until its new
   site is judged here.")

(defun lisp-files (&rest directories)
  "Every .lisp file under DIRECTORIES (relative to the tree), as (RELATIVE-NAME . PATHNAME)."
  (let ((root (root)) (out '()))
    (dolist (d directories (sort out #'string< :key #'car))
      (uiop:collect-sub*directories
       (merge-pathnames d root) t t
       (lambda (dir)
         (dolist (f (uiop:directory-files dir "*.lisp"))
           (push (cons (enough-namestring (truename f) root) f) out)))))))

(defun code-lines (pathname)
  "PATHNAME's lines, each with what follows a `;' outside a string cut and the text of its
   strings blanked, so a comment or a string that writes a form is no site. A string or a
   #| |# comment spanning lines is followed across them."
  (let ((in-string nil) (in-block nil) (out '()))
    (with-open-file (s pathname :external-format :utf-8)
      (loop for line = (read-line s nil)
            while line
            do (let ((o (make-string-output-stream)) (i 0) (n (length line)))
                 (loop while (< i n)
                       do (let ((c (char line i)))
                            (cond (in-block
                                   (when (and (char= c #\|) (< (1+ i) n) (char= (char line (1+ i)) #\#))
                                     (setf in-block nil) (incf i)))
                                  (in-string
                                   (cond ((char= c #\\) (incf i))
                                         ((char= c #\") (setf in-string nil) (write-char c o))))
                                  ((and (char= c #\#) (< (1+ i) n) (char= (char line (1+ i)) #\\))
                                   ;; a character literal: written, its next character with it
                                   (write-char c o) (write-char #\\ o) (incf i)
                                   (when (< (1+ i) n) (write-char (char line (1+ i)) o) (incf i)))
                                  ((and (char= c #\#) (< (1+ i) n) (char= (char line (1+ i)) #\|))
                                   (setf in-block t) (incf i))
                                  ((char= c #\;) (setf i n))
                                  ((char= c #\") (setf in-string t) (write-char c o))
                                  (t (write-char c o))))
                          (incf i))
                 (push (get-output-stream-string o) out))))
    (nreverse out)))

(defun token-after (text start)
  "The token of TEXT beginning at START (up to whitespace or a parenthesis), downcased."
  (let ((end (or (position-if (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return #\( #\)))) text :start start)
                 (length text))))
    (string-downcase (subseq text start end))))

(defun maybe-nil-load-time-values ()
  "(FILE . COUNT) of the LOAD-TIME-VALUE forms in src/, test/ and tools/ beginning with one
   of *MAYBE-NIL-HEADS*, files with none left out."
  (loop for (name . path) in (lisp-files "src/" "test/" "tools/")
        for text = (format nil "~{~a~^~%~}" (code-lines path))
        for count = (loop with key = "(load-time-value"
                          for at = (search key text :test #'char-equal)
                            then (search key text :start2 (1+ at) :test #'char-equal)
                          while at
                          count (let ((form (position-if-not (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return)))
                                                             text :start (+ at (length key)))))
                                  (and form (char= (char text form) #\()
                                       (member (token-after text (1+ form)) *maybe-nil-heads* :test #'string=))))
        when (plusp count) collect (cons name count)))

(defun code-forms (pathname)
  "PATHNAME's top-level forms as trees of downcased token strings, read from
   CODE-LINES (comments cut, strings blanked), so a file of any package reads
   here: a list is a list, an atom its token, a character literal one token;
   quote, backquote, comma, #' and #( are dropped, keeping what they prefix."
  (let* ((text (format nil "~{~a~^~%~}" (code-lines pathname)))
         (n (length text)) (i 0))
    (labels ((delimiter-p (c)
               (member c '(#\Space #\Tab #\Newline #\Return #\( #\) #\' #\` #\, #\" #\;)))
             (skip ()
               (loop while (and (< i n) (member (char text i) '(#\Space #\Tab #\Newline #\Return
                                                                #\' #\` #\, #\@ #\")))
                     do (incf i)))
             (token ()
               (let ((start i))
                 (when (and (< (1+ i) n) (char= (char text i) #\#) (char= (char text (1+ i)) #\\))
                   (incf i 3))
                 (loop while (and (< i n) (not (delimiter-p (char text i)))) do (incf i))
                 (string-downcase (subseq text (min start n) (min i n)))))
             (item ()
               (skip)
               (cond ((>= i n) :eof)
                     ((char= (char text i) #\)) (incf i) :close)
                     ((char= (char text i) #\()
                      (incf i)
                      (loop for x = (item) until (member x '(:close :eof)) collect x))
                     ((and (char= (char text i) #\#) (< (1+ i) n) (member (char text (1+ i)) '(#\( #\')))
                      (incf i) (item))
                     (t (let ((tok (token)))
                          (if (string= tok "") (progn (incf i) (item)) tok))))))
      (loop for x = (item) until (eq x :eof) unless (eq x :close) collect x))))

(defun head-name (form)
  "FORM's operator name without its package prefix, or NIL."
  (and (consp form) (stringp (first form))
       (let ((h (first form))) (subseq h (1+ (or (position #\: h :from-end t) -1))))))

(defparameter *specialised-store-places* '("aref" "row-major-aref" "char" "schar" "bit" "sbit")
  "The places whose store may be into a specialised vector, which ARM CCL's store-value
   defect needs (data/host-differences.sexp ccl-arm64-store-value); SVREF's is a node.")

(defun store-place-p (place)
  "Is PLACE one whose store may be into a specialised vector?"
  (member (head-name place) *specialised-store-places* :test #'string=))

(defun result-forms (form)
  "The forms whose value can be FORM's value, through the operators that pass a
   subform's value on (IF's arms, the last form of a body, every clause of a COND
   or CASE, every operand of OR and AND); FORM itself otherwise."
  (let ((h (and (consp form) (stringp (first form)) (first form))))
    (cond ((null h) (list form))
          ((string= h "if") (append (result-forms (third form)) (result-forms (fourth form))))
          ((member h '("progn" "locally" "when" "unless" "let" "let*" "flet" "labels" "macrolet"
                       "symbol-macrolet" "block" "the")
                   :test #'string=)
           (result-forms (car (last form))))
          ((member h '("cond" "case" "ecase" "ccase" "typecase" "etypecase" "ctypecase") :test #'string=)
           (loop for clause in (if (string= h "cond") (rest form) (cddr form))
                 when (consp clause) append (result-forms (car (last clause)))))
          ((member h '("or" "and") :test #'string=) (loop for x in (rest form) append (result-forms x)))
          (t (list form)))))

(defun store-setf-p (form)
  "Is FORM a CL SETF whose value is a specialised store's — its last place one?
   HOST:SETF-VALUE, the workaround, is not."
  (and (equal (head-name form) "setf")
       (evenp (length (rest form))) (rest form)
       (store-place-p (car (last form 2)))))

(defun storing-inline-functions (files)
  "The names, unqualified, of the functions declaimed inline anywhere in FILES
   ((NAME . PATHNAME) each) whose result can be a specialised store's SETF value:
   a call of one in a store's new value is the defect's shape too (internal record of 2026-12-12's
   site was one)."
  (let ((inline '()) (storing '()))
    (dolist (f files)
      (dolist (form (code-forms (cdr f)))
        (when (equal (head-name form) "declaim")
          (dolist (spec (rest form))
            (when (and (consp spec) (equal (head-name spec) "inline"))
              (dolist (s (rest spec))
                (when (stringp s) (pushnew (head-name (list s)) inline :test #'string=))))))))
    (dolist (f files storing)
      (dolist (form (code-forms (cdr f)))
        (when (and (equal (head-name form) "defun") (stringp (second form))
                   (member (head-name (list (second form))) inline :test #'string=)
                   (some #'store-setf-p (result-forms (car (last form)))))
          (pushnew (head-name (list (second form))) storing :test #'string=))))))

(defun store-value-sites (&optional (files (lisp-files "src/" "test/" "tools/")))
  "(FILE . COUNT) of the stores in FILES (src/, test/ and tools/) into a place that
   may be specialised whose new value can be another specialised store's SETF value
   — directly, through RESULT-FORMS, or by a call of a STORING-INLINE-FUNCTIONS
   function: the shape ARM CCL 1.14 compiles wrongly (data/host-differences.sexp
   ccl-arm64-store-value). Read from the text, so it over-counts (it cannot see
   whether a vector is specialised) and never misses a shape internal record of 2026-12-12 measured."
  (let ((storing (storing-inline-functions files)))
    (labels ((feeds-p (value)
               (some (lambda (r) (or (store-setf-p r) (member (head-name r) storing :test #'string=)))
                     (result-forms value)))
             (count-in (form)
               (if (consp form)
                   (+ (if (and (member (head-name form) '("setf" "setf-value") :test #'string=)
                               (evenp (length (rest form))))
                          (loop for (place value) on (rest form) by #'cddr
                                count (and (store-place-p place) (feeds-p value)))
                          0)
                      (loop for x in form sum (count-in x)))
                   0)))
      (loop for (name . path) in files
            for count = (loop for form in (code-forms path) sum (count-in form))
            when (plusp count) collect (cons name count)))))

(defparameter *booked-store-value-sites*
  '(("src/host/ccl-store-patch.lisp" . 1))
  "(FILE . COUNT) of STORE-VALUE-SITES, each judged. None in the engine since internal record of 2026-12-12 put the
   two the parse reached (src/dom/scaffold.lisp, the inline %NAME-PAIR-SYMBOL-ID and
   %INTERN-NAME-SLICE) through HOST:SETF-VALUE. src/host/ccl-store-patch.lisp's one (internal record of 2026-12-13)
   is the opt-in patch's behaviour PROBE: it compiles the defective shape on purpose, to ask
   whether the running compiler gets it wrong, so it must stay the bare shape. A file whose
   count moves fails the census until its new site is judged here — or written
   HOST:SETF-VALUE.")

(defun sbcl-character-names ()
  "(FILE NAME) of each character literal in src/ and test/ whose name has an underscore:
   SBCL's Unicode names (#\\ZERO_WIDTH_NO-BREAK_SPACE), which another Lisp's reader does
   not know (internal record of 2026-12-12's walk, front 4). #\\UFEFF is every Lisp's spelling."
  (loop for (name . path) in (lisp-files "src/" "test/")
        append (loop for line in (code-lines path)
                     append (loop for at = (search "#\\" line) then (search "#\\" line :start2 (+ at 2))
                                  while at
                                  for token = (token-after line (+ at 2))
                                  when (and (> (length token) 1) (find #\_ token))
                                    collect (list name token)))))

(defun run-child (ccl directory)
  "Run the cold CCL child (test/ccl-smoke-child.lisp) under CCL, its FASL cache and its log
   in DIRECTORY: (values LINES EXIT-CODE SECONDS), EXIT-CODE :TIMEOUT when it outlived
   *CHILD-SECONDS* and was killed."
  (let* ((root (root))
         (dirs (registry-directories))
         (log (merge-pathnames "child.log" directory))
         (registry (format nil "(:source-registry ~{(:directory ~s) ~}:ignore-inherited-configuration)" dirs))
         (translations (format nil "(:output-translations (t (~s :implementation :**/ :*.*.*)) :ignore-inherited-configuration)"
                               (namestring (merge-pathnames "fasl/" directory))))
         (started (get-internal-real-time))
         (process (uiop:launch-program
                   (list ccl "-n" "-b" "-l" (namestring (merge-pathnames "test/ccl-smoke-child.lisp" root)))
                   ;; the child's variables put in its environment here, not
                   ;; by env(1) (internal record of 2026-12-15)
                   :environment (harness-os:environment-with
                                 (list (format nil "CL_SOURCE_REGISTRY=~a" registry)
                                       (format nil "ASDF_OUTPUT_TRANSLATIONS=~a" translations)
                                       (format nil "CCL_SMOKE_ROOT=~a" root)
                                       (format nil "CCL_SMOKE_DIRECTORIES=~{~a~^~%~}" dirs)))
                   :input nil :output log :error-output :output :if-output-exists :supersede)))
    (loop while (and (uiop:process-alive-p process)
                     (< (- (get-internal-real-time) started) (* *child-seconds* internal-time-units-per-second)))
          do (sleep 0.5))
    (let ((code (if (uiop:process-alive-p process)
                    (progn (uiop:terminate-process process :urgent t) (uiop:wait-process process) :timeout)
                    (uiop:wait-process process))))
      (values (with-open-file (in log :external-format :utf-8)
                (loop for line = (read-line in nil) while line collect line))
              code
              (/ (- (get-internal-real-time) started) internal-time-units-per-second)))))

(defun line-value (lines prefix)
  "The text after PREFIX of the first of LINES beginning with it, or NIL."
  (let ((line (find-if (lambda (l) (eql 0 (search prefix l))) lines)))
    (and line (subseq line (length prefix)))))

(defun store-patch-check (lines)
  "The check of a CCL child's PATCH line (LINES its output), (LABEL OK DETAIL): that loading
   the engine left CCL's compiler as it was. The engine does not load the compiler patch
   (system cl-xml-vocabularies/ccl-store-patch, loaded only when a user asks for it: decision
   2485, internal record of 2026-12-14), so green only when the line says absent (no patch package, and the
   compiler function the patch would replace the one the image had before the load); red when
   it names the patch's status (something loaded it), says compiler-changed, or is missing.
   The child's EGC line, the ephemeral collector's state at its end, is shown with it.
   ccl-qt3's labels share it."
  (let ((patch (line-value lines "PATCH "))
        (egc (line-value lines "EGC ")))
    (list "ccl: loading the engine leaves CCL's compiler unchanged (compiler patch not loaded)"
          (equal patch "absent")
          (format nil "PATCH ~a (expected absent); ephemeral GC ~a"
                  (or patch "(no PATCH line)") (or egc "(no EGC line)")))))

(defun child-answers (lines)
  "The child's CELL lines as an alist ID -> ANSWER text (`\\n' for a newline, as
   PRINT-CELLS writes)."
  (loop for l in lines
        when (eql 0 (search "CELL " l))
          collect (let* ((rest (subseq l 5)) (space (position #\Space rest)))
                    (cons (parse-integer rest :end space) (subseq rest (1+ space))))))

(defun child-condition-texts (lines)
  "The child's CELL-CONDITION lines as an alist ID -> the condition's text (internal record of 2026-12-12)."
  (loop for l in lines
        when (eql 0 (search "CELL-CONDITION " l))
          collect (let* ((rest (subseq l 15)) (space (position #\Space rest)))
                    (cons (parse-integer rest :end space) (if space (subseq rest (1+ space)) "")))))

(defun one-line (text)
  "TEXT as PRINT-CELLS writes it on a line: each newline `\\n'."
  (with-output-to-string (o)
    (loop for ch across text
          do (if (char= ch #\Newline) (write-string "\\n" o) (write-char ch o)))))

(defun census-cells ()
  "The four census cells, (LABEL OK DETAIL) each: they need no CCL."
  (let ((found (maybe-nil-load-time-values))
        (stores (store-value-sites))
        (names (sbcl-character-names))
        ;; each (FEATURES EXPECTED) row the locator answers otherwise, with its answer
        (kernels (loop for (features expected) in '(((:linux :x86-64) ("lx86cl64"))
                                                    ((:linux :arm64) ())
                                                    ((:darwin :arm64) ("darm64cl" "dx86cl64"))
                                                    ((:darwin :x86-64) ("dx86cl64")))
                       for answer = (ccl-kernel-names features)
                       unless (equal answer expected)
                         collect (list features answer expected))))
    (list (list "census: every possibly-NIL LOAD-TIME-VALUE is judged (CCL 1.14's bare-test defect)"
                (equal found *booked-maybe-nil-load-time-values*)
                (format nil "found ~s, booked ~s" found *booked-maybe-nil-load-time-values*))
          (list "census: every store of a specialised store's value is judged (ARM CCL 1.14's store-value defect)"
                (equal stores *booked-store-value-sites*)
                (format nil "found ~s, booked ~s (write such a store HOST:SETF-VALUE)"
                        stores *booked-store-value-sites*))
          (list "census: no SBCL-only character name in src/ or test/"
                (null names)
                (format nil "~:[none~;~:*~{~{~a ~a~}~^; ~}~]" names))
          (list "census: the CCL locator looks for each platform's kernel name (lx86cl64 on Linux x86-64)"
                (null kernels)
                (format nil "~:[every row as booked~;~:*~{~{~s answers ~s, booked ~s~}~^; ~}~]; here ~s"
                        kernels (ccl-kernel-names))))))

(defvar *child-port* nil
  "The CCL child's PORT line, its implementation, version and architecture (darm64cl's
   `Clozure Common Lisp Version 1.14 (v1.14) darwinarm64; ARM64'), set by CCL-CELLS:
   the label names the port it ran on, since the ports differ (internal record of 2026-12-12).")

(defun ccl-cells (ccl)
  "The load and the cells, (LABEL OK DETAIL) each, CCL's child against this image."
  (let* ((root (root))
         (sbcl (progn (load (merge-pathnames "test/ccl-smoke-cells.lisp" root))
                      (funcall (find-symbol "RUN-CELLS" "CCL-SMOKE-CELLS"))))
         (directory (uiop:ensure-directory-pathname
                     (merge-pathnames (format nil "ccl-smoke-~36r" (random (expt 36 8) (make-random-state t)))
                                      (uiop:temporary-directory)))))
    (ensure-directories-exist directory)
    (unwind-protect
         (multiple-value-bind (lines code seconds) (run-child ccl directory)
           (let ((pin (line-value lines "PIN "))
                 (loaded (line-value lines "LOADED "))
                 (failed (line-value lines "LOAD-FAILED "))
                 (leaks (line-value lines "LEAKS "))
                 (answers (child-answers lines)))
             (setf *child-port* (line-value lines "PORT "))
             (append
              (list (list "ccl: the child exits 0"
                          (eql code 0)
                          (format nil "~a exited ~a after ~,1f s~@[; ~a~]" ccl code seconds
                                  (unless (eql code 0)
                                    (format nil "last lines: ~{~a~^ | ~}" (last lines 6)))))
                    (list "ccl: cl-xml-vocabularies resolves to this image's tree"
                          (equal pin root) (format nil "PIN ~a, this image ~a" pin root))
                    (list "ccl: /xpath loads cold" (and loaded (not failed))
                          (or failed (format nil "in ~a" loaded)))
                    (list "ccl: no system from outside the registry" (equal leaks "0")
                          (format nil "LEAKS ~a~{; ~a~}" leaks
                                  (remove-if-not (lambda (l) (eql 0 (search "LEAK " l))) lines))))
              ;; CCL's compiler left alone by the load (decision of 2026-12-14; internal record of 2026-12-14)
              (list (store-patch-check lines))
              (loop with texts = (child-condition-texts lines)
                    for (id expression answer sbcl-text) in sbcl
                    for theirs = (cdr (assoc id answers))
                    for ccl-text = (cdr (assoc id texts))
                    collect (list (format nil "cell ~d: ~a" id expression)
                                  (equal theirs (one-line answer))
                                  (format nil "SBCL ~a~@[ (~a)~]; CCL ~a~@[ (~a)~]"
                                          (one-line answer) sbcl-text
                                          (or theirs "(no answer)") ccl-text)
                                  ;; what groups a red's cells (RUN): CCL's condition text, or
                                  ;; its answer when it raised none
                                  (or (and ccl-text (format nil "CCL ~a: ~a" (or theirs "") ccl-text))
                                      (format nil "CCL answered ~a" (or theirs "nothing"))))))))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

(defun id-ranges (ids)
  "The ascending integers IDS as text, runs joined: (1 2 3 5) -> \"1-3, 5\"."
  (let ((runs '()))
    (dolist (id (sort (copy-list ids) #'<))
      (if (and runs (= id (1+ (cdr (first runs)))))
          (setf (cdr (first runs)) id)
          (push (cons id id) runs)))
    (format nil "~{~a~^, ~}"
            (mapcar (lambda (r) (if (= (car r) (cdr r)) (format nil "~d" (car r)) (format nil "~d-~d" (car r) (cdr r))))
                    (nreverse runs)))))

(defun red-summary (ccl failures)
  "Print, before any detail, what a red label failed on (internal record of 2026-12-12): the CCL and its
   port, then the failed checks grouped by their reason — a cell's CCL condition text,
   or what CCL answered — with each group's cell ids, the largest group first.
   FAILURES are the failed (LABEL OK DETAIL [REASON]) checks."
  (format t "~&  ccl-smoke RED on ~a (~a): ~d check~:p failed~%"
          (or ccl "no CCL") (or *child-port* "port unknown: the child printed no PORT line")
          (length failures))
  (let ((groups '()))
    (dolist (f failures)
      (let* ((label (first f))
             (id (and (eql 0 (search "cell " label))
                      (parse-integer label :start 5 :junk-allowed t)))
             (reason (or (fourth f) (format nil "~a: ~a" label (third f))))
             (group (assoc reason groups :test #'string=)))
        (if group
            (push (or id label) (cdr group))
            (push (list reason (or id label)) groups))))
    (dolist (g (sort groups #'> :key (lambda (g) (length (cdr g)))))
      (let ((ids (remove-if-not #'integerp (cdr g))))
        (format t "~&    ~d: ~a~@[~%       cells ~a~]~%"
                (length (cdr g)) (first g) (and ids (id-ranges ids)))))))

(defun run ()
  "The ccl-smoke label: the census cells on every host; the cold CCL load and the cells
   where a CCL is (the absence rule, above). (values PASS FAIL SKIP)."
  (multiple-value-bind (ccl named name) (locate-ccl)
    (let* ((skip 0)
           (cells (append (census-cells)
                          (cond (ccl (ccl-cells ccl))
                                (named
                                 (list (list "ccl: the CCL $CCL names is there" nil
                                             (format nil "$CCL is ~a, which is not a file: this host names a CCL, so the label is required here" name))))
                                (t
                                 (format t "~&  [ccl-smoke: the load and the cells NOT RUN — no Clozure CL on this host ($CCL unset, none at ~~/play/ccl/1.14/ccl/).~
                                            ~%   They examined NOTHING here; a CCL gate host runs them.]~%")
                                 (setf skip 1)
                                 '()))))
           (failures (remove-if #'second cells))
           (pass (- (length cells) (length failures)))
           (fail (length failures)))
      ;; a red says first WHERE it ran and WHAT failed, grouped (internal record of 2026-12-12); the
      ;; per-check detail follows
      (when failures
        (red-summary ccl failures))
      (dolist (c failures)
        (format t "~&  ccl-smoke FAIL ~a~%    ~a~%" (first c) (third c)))
      (when ccl
        (format t "~&  ccl-smoke: ~a (~a); ~d of ~d checks~%"
                ccl (or *child-port* "port unknown") pass (+ pass fail))
        ;; the compiler patch's state and the ephemeral collector's, shown green or red
        (dolist (c cells)
          (when (search "compiler patch" (first c))
            (format t "~&  ccl-smoke: ~a~%" (third c)))))
      (values pass fail skip))))
