;;;; file.lisp — EXPath File 4.0 (draft) and 1.0 (EXPath Module, 20 February
;;;; 2015, http://expath.org/spec/file/1.0) as an OPTIONAL system,
;;;; cl-xml-vocabularies/expath-file, BEHIND TRUST
;;;; (docs/backlog/expath-extensions.xhtml, intel-ex E3, 2026-10-23).
;;;;
;;;; LOADED IS NOT ENOUGH. Loading registers the module's namespace,
;;;; http://expath.org/ns/file, through EVAL:REGISTER-FUNCTION-LIBRARY, so
;;;; its functions are in the static context; but every one of them asks
;;;; DOM:*TRUST-EXPATH-FILE* FIRST (FILE-DOOR) and, unless it is true,
;;;; refuses before touching the filesystem — before a path is resolved, a
;;;; directory probed or the working directory read — with FODC0016, the
;;;; engine's existing trust refusal (the note says why that code and not
;;;; file:io-error or XPST0017). The setting is NIL by default.
;;;;
;;;;   NIL         untrusted: every file: call is FODC0016
;;;;   T           trusted
;;;;   a directory trusted WITHIN it — the sandbox root: a path that
;;;;               resolves (after `..' and symbolic links) outside it is
;;;;               FODC0016 too, refused before it is touched
;;;;
;;;; THE WORKING DIRECTORY. File 1.0, 2.2: "All file paths are specified as
;;;; strings, and are resolved against the current working directory. The
;;;; current working directory is implementation-defined". Here it is
;;;; *DEFAULT-PATHNAME-DEFAULTS* when that is absolute — the standard
;;;; special a host binds — else the process's (UIOP:GETCWD).
;;;;
;;;; WHAT IS BUILT. TWO VERSIONS behind one seam (*FILE-VERSION*, set by
;;;; REGISTER only; intel-e40 X2, 2026-10-24), both behind the same door:
;;;;   - "4.0", THE DEFAULT: EXPath File 4.0, the QT4 CG editor's draft of
;;;;     22 October 2026 (https://qt4cg.org/specifications/expath-file-40/),
;;;;     the draft the QT4 corpus tests — file:is-absolute, descendants,
;;;;     list-roots; optional and emptiable arguments (size's $recursive,
;;;;     the temp functions, resolve-path's $base, read-binary's $length);
;;;;     $options maps; read-text's byte order mark, newline normalization
;;;;     and fallback; PR2548's delete; file:cyclic and file:is-relative
;;;;     (+FILE-40-ERROR-CODES+);
;;;;   - "1.0", selectable with (REGISTER :VERSION "1.0"): the 35 functions
;;;;     of the 2015 module's sections 3-6 at every arity it declares,
;;;;     raising only its Appendix B's eight codes (+FILE-ERROR-CODES+).
;;;; Paths are POSIX paths or file: URIs; this engine runs on Unix hosts, so
;;;; the Windows forms of 2.2 are not read.
;;;;
;;;; Citations name the module and its section number in words, as
;;;; src/expath/binary.lisp does and for the same reason; since internal record of 2026-12-10
;;;; both versions are tracked (specs/expath-file-10.xml, -40.xml), and the
;;;; error-code lists are anchored by fragment citations, as there.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (cl-xml-vocabularies/eqname:scaffold-namespace-package "http://expath.org/ns/file"))

(defpackage #:cl-xml-vocabularies/expath-file
  (:use #:cl)
  ;; the coded raise (src/vocab/error-kind.lisp, internal record of 2026-12-01)
  (:import-from #:cl-xml-vocabularies/error-kind #:coded-error)
  (:local-nicknames (#:xt #:cl-xml-vocabularies/types)
                    (#:fno #:cl-xml-vocabularies/fn)
                    (#:eval #:cl-xml-vocabularies/eval)
                    (#:dom #:cl-xml-vocabularies/dom)
                    (#:xm #:cl-xml-vocabularies/xdm-map)
                    (#:host #:cl-xml-vocabularies/host))
  (:export #:+file-namespace+ #:+file-error-codes+ #:+file-signatures+
           #:+file-40-error-codes+ #:+file-40-signatures+ #:+file-versions+
           #:registered-version
           #:register #:file-error* #:file-door #:working-directory))

(in-package #:cl-xml-vocabularies/expath-file)

(defparameter +file-namespace+ "http://expath.org/ns/file"
  "EXPath File 1.0, 2.1: the namespace of the module's functions and errors.")

(defparameter +file-error-codes+
  '("not-found" "invalid-path" "exists" "no-dir" "is-dir" "unknown-encoding"
    "out-of-range" "io-error")
  "EXPath File 1.0, Appendix B, Summary of Error Conditions: the eight codes,
   verbatim. FILE-ERROR* raises nothing else.
   spec:expath-file-10#errors “Summary of Error Conditions”")

(defparameter +file-40-error-codes+
  '("cyclic" "exists" "invalid-path" "io-error" "is-dir" "is-relative" "no-dir"
    "not-found" "out-of-range" "unknown-encoding")
  "EXPath File 4.0 (editor's draft of 22 October 2026), Appendix B, Error
   summary: the ten codes, verbatim — 1.0's eight, file:cyclic (a copy or
   move into its own source directory, PR 2606) and file:is-relative
   (file:resolve-path's relative $base).
   spec:expath-file-40#error-summary “Error summary”")

(defparameter +file-versions+ '("4.0" "1.0")
  "The versions of the module REGISTER can put in the static context, the
   DEFAULT FIRST: \"4.0\", the editor's draft of 22 October 2026
   (https://qt4cg.org/specifications/expath-file-40/, the draft the QT4
   corpus tests — David, 2026-10-23), and \"1.0\", the module of 20
   February 2015, selectable with (REGISTER :VERSION \"1.0\"). As EXPath
   Binary's +BINARY-VERSIONS+ (intel-e40 X1).")

(defvar *file-version* (first +file-versions+)
  "THE VERSION SEAM: the version of the module now registered, one of
   +FILE-VERSIONS+. SET BY REGISTER ONLY, in the same act that enters that
   version's signatures; to change it call (REGISTER :VERSION V), never
   bind it. Read by every rule the 4.0 draft changed (FILE-40-P). Trust is
   not versioned: every version's functions pass FILE-DOOR first.")

(defun registered-version ()
  "The version of EXPath File REGISTER last put in the static context."
  *file-version*)

(defun file-40-p ()
  "True when the 4.0 draft's rules apply (the default)."
  (string= *file-version* "4.0"))

;;; ------------------------------------------------------------------
;;; Errors and the trust door

(defun file-error* (code fmt &rest args)
  "Raise the module error CODE (a local name of the registered version's
   Appendix B, +FILE-ERROR-CODES+ or +FILE-40-ERROR-CODES+) as File 1.0,
   2.4 requires (4.0, 1.1, in the same words) — \"as if the standard XPath
   function fn:error had been called\": fn:error's condition, the QName in
   the module's namespace. A code the registered version lacks is refused,
   so 1.0 never raises file:cyclic."
  (unless (member code (if (file-40-p) +file-40-error-codes+ +file-error-codes+) :test #'string=)
    (error "file-error*: ~s is not an EXPath File ~a error code" code *file-version*))
  (error 'fno:xpath-user-error
         :code (fno:make-xpath-qname +file-namespace+ code "file")
         :description (format nil "file:~a: ~?" code fmt args)))

(defun file-door (function)
  "THE TRUST DOOR, the first act of every file: function, before anything
   touches the filesystem: unless DOM:*TRUST-EXPATH-FILE* is true the call
   is refused with FODC0016 — F&O 4.0's code for a resource the query may
   not reach because trust was not given (the engine's trust-external
   refusal, raised in the form fn:doc's door raises it). Returns the
   sandbox root's canonical directory string when trust is a directory,
   else NIL. It judges the CELL (NIL refused, a directory that does not
   exist refused); whether a PATH lies within the root is RESOLVE's, by
   DOM:TRUST-ADMITS-PATH-P — the reading fn:put, the read cell and XLink
   share (decision of 2026-11-10, internal record of 2026-11-09)."
  (let ((trust dom:*trust-expath-file*))
    (unless trust
      (error "err:FODC0016 — file:~a: the EXPath File module is not trusted ~
              (cl-xml-vocabularies/dom:*trust-expath-file* is NIL)" function))
    (and (not (eq trust t))
         (let ((root (probe-file (uiop:ensure-directory-pathname trust))))
           (unless root
             (error "err:FODC0016 — file:~a: the sandbox root ~a does not exist" function trust))
           (native-module-path root)))))

;;; ------------------------------------------------------------------
;;; Paths: strings in, normalized absolute strings throughout

(defun string-of (value)
  (let ((v (xt:unwrap value)))
    (if (stringp v) v (princ-to-string v))))

(defun octets-of (value)
  "The octets of an xs:base64Binary (or xs:hexBinary) argument VALUE. Its
   own here, not EXPath Binary's: loading this system must not load and
   register that one."
  (xt:binary-octets (xt:unwrap value)))

(defun make-binary (octets)
  "An xs:base64Binary over OCTETS, the engine's own carrier."
  (xt:make-base64-binary (coerce octets '(simple-array (unsigned-byte 8) (*)))))

(defun module-path (native)
  "NATIVE, a path string the host spelt (a native namestring, a caller's
   argument), in the module's one spelling: `/' its only separator — on
   Windows each `\\' written `/', so `C:\\d\\a' is `C:/d/a' — and otherwise
   unchanged. Every path the module compares, splits or normalizes is in this
   spelling (internal record of 2026-12-16, E3: until then a Windows path kept its `\\' and was
   never taken for absolute)."
  (if (uiop:os-windows-p) (substitute #\/ #\\ native) native))

(defun native-module-path (pathname)
  "PATHNAME's native namestring in the module's spelling (MODULE-PATH)."
  (module-path (uiop:native-namestring pathname)))

(defun absolute-string-p (path)
  "Is PATH (MODULE-PATH's spelling) absolute? The engine's one judgement,
   DOM:NATIVE-ABSOLUTE-PATH-STRING-P: `/…' on every host, and on Windows a
   drive path, `C:/…' — EXPath File 4.0, 2.7: \"A path is absolute if it
   contains all the components necessary to identify a file location,
   without reference to a current drive or a current working directory\"."
  (dom:native-absolute-path-string-p path))

(defun drive-prefix (path)
  "The drive PATH (MODULE-PATH's spelling) begins with, `C:', or NIL: only
   on Windows (DOM:DRIVE-LETTER-PATH-P)."
  (and (dom:drive-letter-path-p path) (subseq path 0 2)))

(defun root-p (abs)
  "Is the normalized absolute path ABS a root: `/', or on Windows a drive's,
   `C:/'?"
  (or (string= abs "/")
      (and (= (length abs) 3) (drive-prefix abs) (char= (char abs 2) #\/))))

(defun working-directory ()
  "The current working directory File 1.0, 2.2 resolves relative paths
   against, as a directory namestring ending in /."
  (let ((d *default-pathname-defaults*))
    (native-module-path
     (uiop:ensure-directory-pathname
      (if (and (pathnamep d) (uiop:absolute-pathname-p d)) d (uiop:getcwd))))))

(defun percent-decode (s)
  "S with every %XX octet decoded, the octets read as UTF-8."
  (if (not (find #\% s))
      s
      (let ((octets (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
        (loop with i = 0
              while (< i (length s))
              do (let ((c (char s i)))
                   (if (and (char= c #\%) (< (+ i 2) (length s))
                            (digit-char-p (char s (1+ i)) 16) (digit-char-p (char s (+ i 2)) 16))
                       (progn (vector-push-extend (parse-integer s :start (1+ i) :end (+ i 3) :radix 16) octets)
                              (incf i 3))
                       (progn (loop for o across (babel:string-to-octets (string c) :encoding :utf-8)
                                    do (vector-push-extend o octets))
                              (incf i)))))
        (babel:octets-to-string (coerce octets '(simple-array (unsigned-byte 8) (*))) :encoding :utf-8))))

(defun native-path-string (path)
  "PATH as written by a caller — a POSIX path or a file: URI (File 1.0,
   2.2: \"absolute file URIs\") — as a native path string. A file: URI whose
   authority names another host (neither empty nor `localhost',
   FN::LOCAL-FILE-URI-P) is no path on this machine: file:invalid-path,
   spec:expath-file-40#error-summary (implements) “The specified path
   is invalid.” Until then file://host/p named the local /p. The result is
   in the module's spelling (MODULE-PATH: on Windows `\\' written `/'), a
   file: URI's path read by the engine's one rule
   (DOM:FILE-URI-LOCAL-PATH-STRING: on Windows file:///C:/d is C:/d;
   internal record of 2026-12-16, E3)."
  (when (and (>= (length path) 5) (string-equal "file:" path :end2 5)
             (not (cl-xml-vocabularies/fn::local-file-uri-p path)))
    (file-error* "invalid-path" "~a names a file on another host; a file URI is read only when its authority is empty or localhost" path))
  (module-path
   (if (and (>= (length path) 5) (string-equal "file:" path :end2 5))
       (let* ((rest (subseq path 5))
              (rest (cond ((and (>= (length rest) 2) (string= "//" rest :end2 2))
                           ;; file://host/path: an empty host or localhost
                           (let ((slash (position #\/ rest :start 2)))
                             (if slash (subseq rest slash) "/")))
                          (t rest))))
         (dom:file-uri-local-path-string (percent-decode rest)))
       path)))

(defun normalize (absolute)
  "The absolute path string ABSOLUTE with empty and `.' components dropped
   and each `..' taken back one component: \"/\" for the root, no trailing
   separator otherwise. A Windows drive (DRIVE-PREFIX) stays in front and is
   never taken back by `..' (`C:/a/../..' is `C:/'), as RFC 8089 allows a
   resolver: spec:rfc-8089#appendix-E.2.1 (implements) “resolution of \"..\"
   dot segments (per Section 5.2.4 of [RFC3986]) can be modified to not ever
   overwrite the drive letter.”"
  (let* ((drive (drive-prefix absolute))
         (out '()))
    (dolist (c (uiop:split-string (if drive (subseq absolute 2) absolute) :separator "/"))
      (cond ((or (string= c "") (string= c ".")))
            ((string= c "..") (pop out))
            (t (push c out))))
    (concatenate 'string (or drive "")
                 (if out (format nil "~{/~a~}" (reverse out)) "/"))))

(defun absolute-path (value)
  "The caller's path VALUE resolved against the working directory and
   normalized (NORMALIZE). An empty path is file:invalid-path."
  (let ((native (native-path-string (string-of value))))
    (when (string= native "")
      (file-error* "invalid-path" "the empty string is not a path"))
    (normalize (if (absolute-string-p native)
                   native
                   (concatenate 'string (working-directory) native)))))

(defun file-pathname (abs)
  (uiop:parse-native-namestring abs))

(defun dir-pathname (abs)
  (uiop:ensure-directory-pathname (uiop:parse-native-namestring abs)))

(defun kind (abs)
  "What ABS names on the filesystem: :DIRECTORY, :FILE, or NIL."
  (let ((probe (ignore-errors (probe-file (file-pathname abs)))))
    (cond ((null probe) nil)
          ((uiop:directory-pathname-p probe) :directory)
          (t :file))))

(defun dir-string (abs)
  "ABS as a directory path string — File 1.0, 2.2: \"If a function returns
   a string that refers to a directory, it will always be suffixed with the
   system-specific directory separator.\""
  (if (root-p abs) abs (concatenate 'string abs "/")))

(defun parent-of (abs)
  "The parent of the normalized absolute path ABS, or NIL for the root."
  (unless (root-p abs)
    (let ((slash (position #\/ abs :from-end t))
          ;; the root's length: `/', or on Windows `C:/'
          (root (if (drive-prefix abs) 3 1)))
      (if (< slash root) (subseq abs 0 root) (subseq abs 0 slash)))))

(defun name-of (abs)
  (if (root-p abs) "" (subseq abs (1+ (position #\/ abs :from-end t)))))

(defun canonical (abs)
  "ABS with symbolic links resolved along its longest existing prefix, so a
   sandbox check sees where a path really leads."
  (let ((rest '()) (p abs))
    (loop
      (let ((probe (and p (ignore-errors (probe-file (file-pathname p))))))
        (when probe
          (return (normalize (format nil "~a~{/~a~}" (string-right-trim "/" (native-module-path probe))
                                     rest))))
        (when (or (null p) (root-p p)) (return abs))
        (push (name-of p) rest)
        (setf p (parent-of p))))))

(defun resolve (function value root)
  "The path argument VALUE of FUNCTION, resolved (ABSOLUTE-PATH), and — when
   trust is a sandbox ROOT (FILE-DOOR's answer) — refused with FODC0016
   unless it lies within it, by the engine's ONE reading of a NIL / T /
   directory cell, DOM:TRUST-ADMITS-PATH-P on DOM:*TRUST-EXPATH-FILE*
   (`..' and links resolved along the longest existing prefix — what this
   module's CANONICAL did; decision of 2026-11-10, internal record of 2026-11-09)."
  (let ((abs (absolute-path value)))
    (when (and root (not (dom:trust-admits-path-p dom:*trust-expath-file* abs)))
      (error "err:FODC0016 — file:~a: ~a is outside the sandbox root ~a" function abs root))
    abs))

(defmacro with-paths ((function &rest bindings) &body body)
  "BODY with each (VAR VALUE) of BINDINGS a resolved path, after the trust
   door (FILE-DOOR) — the shape every file: function takes."
  (let ((root (gensym "ROOT")))
    `(let* ((,root (file-door ,function))
            ,@(loop for (var value) in bindings
                    collect `(,var (and ,value (resolve ,function ,value ,root)))))
       (declare (ignorable ,root))
       ,@body)))

(defun lexical-path (function value)
  "The path argument VALUE of FUNCTION resolved as a STRING, for the
   functions that compute a path without touching the filesystem (File 1.0,
   5: \"None of the functions in this section performs any check regarding
   the existence of the received or returned paths\" — file:parent,
   file:path-to-uri, file:base-dir): behind the trust door, but not the
   sandbox, which bounds what is touched — file:parent(\"/\") is the empty
   sequence however the host is sandboxed."
  (file-door function)
  (absolute-path value))

(defun xbool (x) (if x :true :false))

;;; ------------------------------------------------------------------
;;; Octets and text

(defun read-octets (abs &optional (start 0) end)
  (with-open-file (in (file-pathname abs) :element-type '(unsigned-byte 8))
    (let* ((end (or end (file-length in)))
           (v (make-array (- end start) :element-type '(unsigned-byte 8))))
      (file-position in start)
      (read-sequence v in)
      v)))

(defun require-writable (abs)
  "File 1.0, 4.1-4.18's door for a target: file:is-dir when ABS is a
   directory, file:no-dir when its parent directory does not exist."
  (case (kind abs)
    (:directory (file-error* "is-dir" "~a is a directory" abs)))
  (unless (eq (kind (or (parent-of abs) "/")) :directory)
    (file-error* "no-dir" "the parent directory of ~a does not exist" abs)))

(defun write-octets (abs octets &key append)
  (require-writable abs)
  (handler-case
      (with-open-file (out (file-pathname abs) :element-type '(unsigned-byte 8)
                                               :direction :output
                                               :if-exists (if append :append :supersede)
                                               :if-does-not-exist :create)
        (write-sequence octets out)
        nil)
    (file-error (e) (file-error* "io-error" "~a" e))))

(defun text-encoding (name)
  "The babel encoding File 1.0's $encoding names (UTF-8 when absent), by
   the engine's one table (FN:BABEL-ENCODING-FOR-NAME), or
   file:unknown-encoding."
  (if (null name)
      :utf-8
      (or (fno:babel-encoding-for-name (string-of name))
          (file-error* "unknown-encoding" "~s is not an encoding this processor supports"
                       (string-of name)))))

(defun encode-text (string encoding)
  "STRING's octets in ENCODING. UTF-16 is written most-significant-first
   behind a byte order mark, each write its own: File 1.0 does not fix
   either, an entity encoded in UTF-16 begins with one (XML 1.0 4.3.3), and
   the module's tests accept it (QT4 EXPath-file-appendText3-002,
   writeText3-002, alongside little-endian forms; 2026-10-23). EXPath
   Binary's encode-string writes no mark, as its own tests require: a
   string's octets are not a file."
  (handler-case (let ((enc (text-encoding encoding)))
                  (if (eq enc :utf-16)
                      (concatenate '(vector (unsigned-byte 8)) #(#xFE #xFF)
                                   (babel:string-to-octets string :encoding :utf-16be :errorp t))
                      (babel:string-to-octets string :encoding enc :errorp t)))
    (babel-encodings:character-encoding-error ()
      (file-error* "io-error" "the text cannot be encoded in ~a" (string-of encoding)))))

(defun read-text-of (abs encoding)
  "The text of the file ABS: file:not-found, file:is-dir,
   file:unknown-encoding; octets that do not decode are file:io-error (the
   module's \"any other error\")."
  (let ((enc (text-encoding encoding)))
    (case (kind abs)
      ((nil) (file-error* "not-found" "~a does not exist" abs))
      (:directory (file-error* "is-dir" "~a is a directory" abs)))
    (let ((octets (read-octets abs)))
      (handler-case (babel:octets-to-string octets :encoding enc :errorp t)
        (error () (file-error* "io-error" "~a is not well-formed ~a" abs (or encoding "UTF-8")))))))

(defun read-text-options (options)
  "(VALUES ENCODING NORMALIZE-NEWLINES FALLBACK) from file:read-text's
   $options as (xs:string | map(*))? := () — EXPath File 4.0, 4.6:
   \"Supplying a value $S that is not a map is equivalent to supplying the
   map { \\\"encoding\\\": $S }\"; the keys encoding (xs:string?, default
   ()), normalize-newlines (xs:boolean, default true) and fallback
   (xs:boolean, default false). An option of another type is XPTY0004 (the
   option parameter conventions). $options itself being neither a string
   nor a map is the call door's XPTY0004 (the declared choice type, checked
   since 2026-10-08, afl-lead E1), so what is not a map here is a string or
   an xs:untypedAtomic the coercion rules cast to one."
  (let ((o (xt:unwrap options)))
    (if (not (xm:xdm-map-p o))
        (values (and o (string-of o)) t nil)
        (flet ((opt (key default test)
                 (multiple-value-bind (v present) (xm:map-lookup o key)
                   (let ((v (xt:unwrap (if (and (consp v) (null (cdr v))) (car v) v))))
                     (cond ((not present) default)
                           ((funcall test v) v)
                           (t (coded-error "err:XPTY0004 — file:read-text: option ~s is ~s" key v)))))))
          (values (let ((e (opt "encoding" nil (lambda (v) (or (null v) (stringp v)))))) e)
                  (eq :true (opt "normalize-newlines" :true (lambda (v) (member v '(:true :false)))))
                  (eq :true (opt "fallback" :false (lambda (v) (member v '(:true :false))))))))))

(defun read-text-40 (abs options)
  "The text of the file ABS by EXPath File 4.0, 4.6: \"The effective
   encoding and the effective start position are determined by invoking
   bin:infer-encoding with the octets of the file and the value of the
   encoding option\" (FN:INFER-OCTETS-ENCODING, the one owner), so a byte
   order mark selects UTF-16 and is not in the result; file:not-found,
   file:is-dir, file:unknown-encoding; file:io-error \"if the fallback
   option is false and the file contains octets that cannot be decoded
   with the effective encoding, or a character that is not a permitted
   character\" — with fallback each becomes U+FFFD; CR and CRLF read as LF
   unless normalize-newlines is false."
  (multiple-value-bind (encoding normalize fallback) (read-text-options options)
    (when encoding (text-encoding encoding))
    (case (kind abs)
      ((nil) (file-error* "not-found" "~a does not exist" abs))
      (:directory (file-error* "is-dir" "~a is a directory" abs)))
    (let ((octets (read-octets abs)))
      (multiple-value-bind (name start) (fno:infer-octets-encoding octets encoding)
        (let* ((enc (text-encoding name))
               (s (if fallback
                      (substitute-if (code-char #xFFFD) (lambda (ch) (not (fno:xml-char-code-p (char-code ch))))
                                     (babel:octets-to-string octets :start start :encoding enc :errorp nil))
                      (handler-case (babel:octets-to-string octets :start start :encoding enc :errorp t)
                        (error () (file-error* "io-error" "~a is not well-formed ~a" abs name))))))
          (unless fallback
            (let ((bad (position-if-not (lambda (ch) (fno:xml-char-code-p (char-code ch))) s)))
              (when bad
                (file-error* "io-error" "~a holds U+~4,'0X, which is not a permitted character"
                             abs (char-code (char s bad))))))
          (if normalize (normalize-newlines s) s))))))

(defun normalize-newlines (s)
  "S with \"the character U+000D (CARRIAGE RETURN) and the character pair
   (U+000D, U+000A) … converted to the single character U+000A\" (EXPath
   File 4.0, 4.6's normalize-newlines)."
  (if (not (find #\Return s))
      s
      (with-output-to-string (o)
        (let ((n (length s)) (i 0))
          (loop while (< i n)
                do (let ((c (char s i)))
                     (cond ((char/= c #\Return) (write-char c o))
                           (t (write-char #\Newline o)
                              (when (and (< (1+ i) n) (char= (char s (1+ i)) #\Newline)) (incf i))))
                     (incf i)))))))

(defun text-lines (text)
  "TEXT split at newline boundaries as fn:unparsed-text-lines splits
   (File 1.0, 4.14): CRLF, CR and LF each end a line, and a final line
   terminator does not start an empty last line."
  (let ((lines '()) (start 0) (i 0) (n (length text)))
    (loop while (< i n)
          do (let ((c (char text i)))
               (cond ((char= c #\Newline) (push (subseq text start i) lines) (setf start (1+ i)))
                     ((char= c #\Return)
                      (push (subseq text start i) lines)
                      (when (and (< (1+ i) n) (char= (char text (1+ i)) #\Newline)) (incf i))
                      (setf start (1+ i)))))
             (incf i))
    (when (< start n) (push (subseq text start) lines))
    (nreverse lines)))

(defun serialize-items (items params)
  "ITEMS serialized as fn:serialize serializes them, under PARAMS (File
   1.0, 4.1 / 4.15: \"The semantics of $params is the same as for the
   fn:serialize function\")."
  (xt:unwrap (funcall (find-symbol "serialize" (cl-xml-vocabularies/eqname:fn-home)) items params)))

;;; ------------------------------------------------------------------
;;; 3 File Properties

(defun file-exists (path)
  "file:exists($path as xs:string) as xs:boolean — File 1.0, 3.1."
  (with-paths ("exists" (abs path)) (xbool (kind abs))))

(defun file-is-dir (path)
  "file:is-dir($path as xs:string) as xs:boolean — File 1.0, 3.2."
  (with-paths ("is-dir" (abs path)) (xbool (eq (kind abs) :directory))))

(defun file-is-file (path)
  "file:is-file($path as xs:string) as xs:boolean — File 1.0, 3.3."
  (with-paths ("is-file" (abs path)) (xbool (eq (kind abs) :file))))

(defun file-last-modified (path)
  "file:last-modified($path as xs:string) as xs:dateTime — File 1.0, 3.4,
   in UTC: file:not-found."
  (with-paths ("last-modified" (abs path))
    (unless (kind abs) (file-error* "not-found" "~a does not exist" abs))
    (multiple-value-bind (sec min hr day mon yr)
        (decode-universal-time (file-write-date (file-pathname abs)) 0)
      (cl-xml-vocabularies/datetime::%make-datetime :year yr :month mon :day day
                                                    :hours hr :minutes min :seconds sec
                                                    :timezone 0))))

(defun tree-size (abs)
  "The byte sizes of the files under the directory ABS, summed (EXPath File
   4.0, 2.3: \"The sizes of the directories themselves are not
   included\")."
  (let ((dir (dir-pathname abs)))
    (+ (loop for f in (uiop:directory-files dir)
             sum (with-open-file (in f :element-type '(unsigned-byte 8)) (file-length in)))
       (loop for d in (uiop:subdirectories dir)
             sum (tree-size (string-right-trim "/" (native-module-path d)))))))

(defun file-size (path &optional recursive)
  "file:size($file as xs:string) as xs:integer — File 1.0, 3.5: 0 for a
   directory; file:not-found. 4.0, 2.3 (PR 2077) adds $recursive as
   xs:boolean? (:default-on-empty:) := false(): true, a directory's size is
   \"the sum of the byte sizes of all files that are contained in this
   directory and its subdirectories\" (TREE-SIZE)."
  (with-paths ("size" (abs path))
    (case (kind abs)
      ((nil) (file-error* "not-found" "~a does not exist" abs))
      (:directory (if (eq (xt:unwrap recursive) :true) (tree-size abs) 0))
      (t (with-open-file (in (file-pathname abs) :element-type '(unsigned-byte 8))
           (file-length in))))))

(defun file-is-absolute (path)
  "file:is-absolute($path as xs:string) as xs:boolean — EXPath File 4.0,
   2.7 (new in 4.0): \"A path is absolute if it contains all the components
   necessary to identify a file location, without reference to a current
   drive or a current working directory\" — one that begins with / (or an
   absolute file: URI), and on Windows a drive path (ABSOLUTE-STRING-P,
   internal record of 2026-12-16). Deterministic, so behind the trust door but not the
   sandbox, as FILE-NAME."
  (file-door "is-absolute")
  (xbool (absolute-string-p (native-path-string (string-of path)))))

;;; ------------------------------------------------------------------
;;; 4 Input/Output

(defun file-append (file items &optional params)
  "file:append($file as xs:string, $items as item()*[, $params as
   element(output:serialization-parameters)]) as empty-sequence() — File
   1.0, 4.1."
  (with-paths ("append" (abs file))
    (write-octets abs (encode-text (serialize-items items params) nil) :append t)))

(defun file-append-binary (file value)
  "file:append-binary($file as xs:string, $value as xs:base64Binary) as
   empty-sequence() — File 1.0, 4.2."
  (with-paths ("append-binary" (abs file))
    (write-octets abs (octets-of value) :append t)))

(defun file-append-text (file value &optional encoding)
  "file:append-text($file as xs:string, $value as xs:string[, $encoding as
   xs:string]) as empty-sequence() — File 1.0, 4.3."
  (with-paths ("append-text" (abs file))
    (write-octets abs (encode-text (string-of value) encoding) :append t)))

(defun lines-text (lines)
  "LINES each followed by the system newline (File 1.0, 4.4 / 4.18)."
  (format nil "~{~a~%~}" (mapcar #'string-of (if (listp lines) lines (list lines)))))

(defun file-append-text-lines (file lines &optional encoding)
  "file:append-text-lines($file as xs:string, $values as xs:string*[,
   $encoding as xs:string]) as empty-sequence() — File 1.0, 4.4."
  (with-paths ("append-text-lines" (abs file))
    (write-octets abs (encode-text (lines-text lines) encoding) :append t)))

(defun copy-path-tree (source target)
  "Copy the file or directory SOURCE to TARGET (absolute strings), a
   directory merged into an existing one level by level, files overwritten."
  (if (eq (kind source) :directory)
      (progn
        (ensure-directories-exist (dir-pathname target))
        (dolist (child (directory-entries source))
          (copy-path-tree (concatenate 'string (string-right-trim "/" source) "/" child)
                     (concatenate 'string (string-right-trim "/" target) "/" child))))
      (write-octets target (read-octets source))))

(defun target-parent (dest)
  "The parent directory of a copy or move's destination DEST. 1.0:
   file:no-dir when it does not exist. 4.0, 3.1 / 3.6: \"if $target does
   not exist, it will be created\", and neither function lists file:no-dir
   among its errors (\"Other cases will result in one of the errors listed
   below\"), so the missing parent directories are created — the QT4
   corpus's EXPath-file-copy-006 copies into a directory it has just
   deleted (2026-10-24)."
  (let ((parent (or (parent-of dest) "/")))
    (unless (eq (kind parent) :directory)
      (if (file-40-p)
          (handler-case (ensure-directories-exist (dir-pathname parent))
            (error (e) (file-error* "io-error" "~a: ~a" parent e)))
          (file-error* "no-dir" "the parent directory of ~a does not exist" dest)))))

(defun refuse-cyclic (function src dst source-kind)
  "EXPath File 4.0, 3.1 / 3.6 (PR 2606): \"If $source points to a directory
   and $target is located inside $source (that is, $target is a descendant
   path of $source), the error [file:cyclic] is raised\" — SRC and DST the
   normalized absolute paths of FUNCTION's arguments. 1.0 has no such code,
   and COPY-PATH-TREE, re-listing each directory as it copies, would copy
   into its own output without end (read 2026-10-24, intel-e40 X2: so
   since E3),
   so under 1.0 it is the module's \"any other error\", file:io-error."
  (when (and (eq source-kind :directory)
             (eql 0 (search (dir-string src) (dir-string dst)))
             (string/= src dst))
    (file-error* (if (file-40-p) "cyclic" "io-error")
                 "file:~a: ~a is inside the source directory ~a" function dst src)))

(defun file-copy (source target)
  "file:copy($source as xs:string, $target as xs:string) as
   empty-sequence() — File 1.0, 4.5: a file into a new or existing file or
   into a directory; a directory into a new directory or into an existing
   one, merged. file:not-found, file:exists (a directory onto a file),
   file:no-dir, file:is-dir (a file onto a directory holding a directory of
   its name)."
  (with-paths ("copy" (src source) (dst target))
    (let ((sk (kind src)) (tk (kind dst)))
      (unless sk (file-error* "not-found" "~a does not exist" src))
      (refuse-cyclic "copy" src dst sk)
      ;; 4.0, 3.1: "If $source and $target point to the same file or
      ;; directory, the function has no effect" — and a directory copied
      ;; onto itself would otherwise be copied INTO itself, endlessly
      ;; (2026-10-24), so under 1.0 too
      (when (string= src dst) (return-from file-copy nil))
      (cond
        ((eq sk :file)
         (let ((dest (if (eq tk :directory) (concatenate 'string (string-right-trim "/" dst) "/" (name-of src)) dst)))
           (when (eq (kind dest) :directory)
             (file-error* "is-dir" "~a is a directory" dest))
           (when (file-40-p) (target-parent dest))
           (copy-path-tree src dest)))
        ((eq tk :file) (file-error* "exists" "~a is a file" dst))
        ((eq tk :directory)
         (copy-path-tree src (concatenate 'string (string-right-trim "/" dst) "/" (name-of src))))
        (t (target-parent dst)
           (copy-path-tree src dst)))
      nil)))

(defun file-create-dir (dir)
  "file:create-dir($dir as xs:string) as empty-sequence() — File 1.0, 4.6:
   every missing ancestor created; file:exists when the path or an ancestor
   is a file."
  (with-paths ("create-dir" (abs dir))
    (loop for p = abs then (parent-of p)
          while p
          when (eq (kind p) :file) do (file-error* "exists" "~a is a file" p))
    (handler-case (progn (ensure-directories-exist (dir-pathname abs)) nil)
      (file-error (e) (file-error* "io-error" "~a" e)))))

(defvar *temp-name-random-states*
  (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "Thread -> the random state TEMP-NAME draws from on that thread. RANDOM
   mutates its state with no lock, and threads drawing from one state draw
   repeated values and scramble it (internal record of 2026-11-24, decision of 2026-11-24: one
   LOAD-TIME-VALUE state did). Weak on the thread, so a finished thread's
   state goes with it; each key is written only by its own thread.")

(defun temp-name-random-state ()
  "This thread's random state for TEMP-NAME, made (MAKE-RANDOM-STATE T) on
   its first call (*TEMP-NAME-RANDOM-STATES*)."
  (let ((thread (host:current-thread)))
    (or (gethash thread *temp-name-random-states*)
        (setf (gethash thread *temp-name-random-states*) (make-random-state t)))))

(defun temp-name (prefix suffix)
  "A fresh name between PREFIX and SUFFIX. EXPath File 4.0, 3.3 / 3.4 makes
   both optional and emptiable (\"it is implementation-dependent whether
   the corresponding part of the name is empty\"): an absent one is empty
   here."
  (format nil "~a~36r~36r~a" (if prefix (string-of prefix) "") (get-universal-time)
          (random (expt 36 6) (temp-name-random-state))
          (if suffix (string-of suffix) "")))

(defun temp-base (function dir root)
  "The directory a temporary file or directory is created in: DIR resolved,
   or the system's (File 1.0, 4.7 / 4.8); file:no-dir when DIR is not one."
  (let ((base (if dir
                  (resolve function dir root)
                  (resolve function (string-right-trim "/" (native-module-path (uiop:temporary-directory))) root))))
    (unless (eq (kind base) :directory)
      (file-error* "no-dir" "~a is not a directory" base))
    base))

(defun create-exclusively (abs directory)
  "Create ABS — a directory when DIRECTORY, else an empty file — only if
   nothing has the name: T when this call made it, NIL when the name was
   taken, file:io-error otherwise. One system call decides both (OPEN
   :IF-EXISTS NIL, an O_EXCL create; mkdir, EEXIST), so a name another
   caller or process takes between a test and a create is never overwritten
   or handed out twice, as KIND then WRITE-OCTETS or ENSURE-DIRECTORIES-EXIST
   did (internal record of 2026-11-25, decision of 2026-11-24)."
  (if directory
      (multiple-value-bind (made errno) (host:unix-mkdir abs #o777)
        (cond (made t)
              ((eql errno host:eexist) nil)
              (t (file-error* "io-error" "~a: ~a" abs (host:strerror errno)))))
      (handler-case
          (with-open-file (out (file-pathname abs) :element-type '(unsigned-byte 8)
                                                   :direction :output
                                                   :if-exists nil
                                                   :if-does-not-exist :create)
            (and out t))
        (file-error (e) (file-error* "io-error" "~a" e)))))

(defun file-create-temp-dir (&optional prefix suffix dir)
  "file:create-temp-dir($prefix as xs:string, $suffix as xs:string[, $dir
   as xs:string]) as xs:string — File 1.0, 4.7; 4.0, 3.3: \"All parameters
   are optional now\", each xs:string? := ()."
  (let* ((root (file-door "create-temp-dir"))
         (base (temp-base "create-temp-dir" dir root)))
    (loop for abs = (concatenate 'string (string-right-trim "/" base) "/" (temp-name prefix suffix))
          ;; made exclusively, or drawn again (internal record of 2026-11-25)
          when (create-exclusively abs t)
            return (dir-string abs))))

(defun file-create-temp-file (&optional prefix suffix dir)
  "file:create-temp-file($prefix as xs:string, $suffix as xs:string[, $dir
   as xs:string]) as xs:string — File 1.0, 4.8; 4.0, 3.4: \"All parameters
   are optional now\", each xs:string? := ()."
  (let* ((root (file-door "create-temp-file"))
         (base (temp-base "create-temp-file" dir root)))
    (loop for abs = (concatenate 'string (string-right-trim "/" base) "/" (temp-name prefix suffix))
          ;; made exclusively, or drawn again (internal record of 2026-11-25)
          when (create-exclusively abs nil)
            return abs)))

(defun directory-entries (abs)
  "The names in directory ABS, a directory's with a trailing /."
  (let ((dir (dir-pathname abs)))
    (append (mapcar (lambda (p) (file-namestring p)) (uiop:directory-files dir))
            (mapcar (lambda (p) (concatenate 'string (car (last (pathname-directory p))) "/"))
                    (uiop:subdirectories dir)))))

(defun file-delete (path &optional recursive)
  "file:delete($path as xs:string[, $recursive as xs:boolean]) as
   empty-sequence() — File 1.0, 4.9: file:not-found; file:is-dir for a
   directory that is not empty unless $recursive. 4.0, 3.5 (PR 2548):
   \"Deletes a file or a directory from the file system if it exists: …
   Otherwise, nothing happens\" — a missing path is no error, and
   $recursive is xs:boolean? (:default-on-empty:)."
  (with-paths ("delete" (abs path))
    (case (kind abs)
      ((nil) (unless (file-40-p) (file-error* "not-found" "~a does not exist" abs)))
      (:directory
       (cond ((eq (xt:unwrap recursive) :true)
              (uiop:delete-directory-tree (dir-pathname abs) :validate t))
             ((directory-entries abs) (file-error* "is-dir" "~a is a directory that is not empty" abs))
             (t (uiop:delete-empty-directory (dir-pathname abs)))))
      (t (delete-file (file-pathname abs))))
    nil))

(defun glob-match-p (pattern name &optional (i 0) (j 0))
  "Does NAME match the glob PATTERN — * any run of characters, ? one
   (File 1.0, 4.10's required syntax)?"
  (cond ((= i (length pattern)) (= j (length name)))
        ((char= (char pattern i) #\*)
         (loop for k from j to (length name) thereis (glob-match-p pattern name (1+ i) k)))
        ((= j (length name)) nil)
        ((or (char= (char pattern i) #\?) (char= (char pattern i) (char name j)))
         (glob-match-p pattern name (1+ i) (1+ j)))))

(defun list-under (abs prefix recursive pattern)
  (loop for entry in (directory-entries abs)
        for dirp = (char= (char entry (1- (length entry))) #\/)
        for name = (string-right-trim "/" entry)
        when (or (null pattern) (glob-match-p pattern name))
          collect (concatenate 'string prefix entry)
        when (and recursive dirp)
          append (list-under (concatenate 'string (string-right-trim "/" abs) "/" name)
                             (concatenate 'string prefix entry) t pattern)))

(defun file-list (dir &optional recursive pattern)
  "file:list($dir as xs:string[, $recursive as xs:boolean[, $pattern as
   xs:string]]) as xs:string* — File 1.0, 4.10: paths relative to $dir, a
   directory's ending in /; file:no-dir."
  (with-paths ("list" (abs dir))
    (unless (eq (kind abs) :directory)
      (file-error* "no-dir" "~a is not a directory" abs))
    (list-under abs "" (eq (xt:unwrap recursive) :true) (and pattern (string-of pattern)))))

(defun file-move (source target)
  "file:move($source as xs:string, $target as xs:string) as
   empty-sequence() — File 1.0, 4.11, as a copy and a delete: a file into a
   new or existing file or into a directory; a directory to a new path or
   into a directory, file:is-dir when one of its name is already there."
  (with-paths ("move" (src source) (dst target))
    (let ((sk (kind src)) (tk (kind dst)))
      (unless sk (file-error* "not-found" "~a does not exist" src))
      (refuse-cyclic "move" src dst sk)
      ;; 4.0, 3.6: the same path is no effect (and, as in FILE-COPY, a
      ;; directory moved onto itself was moved into itself, then deleted)
      (when (string= src dst) (return-from file-move nil))
      (let ((dest (if (eq tk :directory)
                      (concatenate 'string (string-right-trim "/" dst) "/" (name-of src))
                      dst)))
        (cond ((and (eq sk :directory) (eq tk :file))
               (file-error* "exists" "~a is a file" dst))
              ((eq (kind dest) :directory)
               (file-error* "is-dir" "~a is a directory" dest))
              (t (target-parent dest)))
        (unless (string= src dest)
          (copy-path-tree src dest)
          (if (eq sk :directory)
              (uiop:delete-directory-tree (dir-pathname src) :validate t)
              (delete-file (file-pathname src))))
        nil))))

(defun file-read-binary (file &optional offset length)
  "file:read-binary($file as xs:string[, $offset as xs:integer[, $length
   as xs:integer]]) as xs:base64Binary — File 1.0, 4.12: file:not-found,
   file:is-dir, file:out-of-range. 4.0, 4.5 (PR 2077): $offset is
   xs:integer? (:default-on-empty:) := 0 and $length xs:integer? := (), so
   \"$length can now be supplied without supplying $offset\"; an empty one
   arrives as NIL, as an omitted one does (1.0's signatures admit neither
   empty)."
  (with-paths ("read-binary" (abs file))
    (case (kind abs)
      ((nil) (file-error* "not-found" "~a does not exist" abs))
      (:directory (file-error* "is-dir" "~a is a directory" abs)))
    (let* ((size (with-open-file (in (file-pathname abs) :element-type '(unsigned-byte 8)) (file-length in)))
           (start (if offset (xt:unwrap offset) 0))
           (len (if length (xt:unwrap length) (- size start))))
      (when (or (minusp start) (minusp len) (> (+ start len) size))
        (file-error* "out-of-range" "offset ~d and length ~d exceed the ~d octets of ~a" start len size abs))
      (make-binary (read-octets abs start (+ start len))))))

(defun file-read-text (file &optional options)
  "file:read-text($file as xs:string[, $encoding as xs:string]) as
   xs:string — File 1.0, 4.13. Under 4.0 (4.6, PR 2077 / 2510, issue 2928)
   the second argument is $options as (xs:string | map(*))? := ()
   (READ-TEXT-40)."
  (with-paths ("read-text" (abs file))
    (if (file-40-p) (read-text-40 abs options) (read-text-of abs options))))

(defun file-read-text-lines (file &optional options)
  "file:read-text-lines($file as xs:string[, $encoding as xs:string]) as
   xs:string* — File 1.0, 4.14. Under 4.0 (4.7) the result is that of
   `let $text := file:read-text($file, map:put($options,
   'normalize-newlines', true())) let $lines := tokenize($text, '\\n')
   return $lines[not(position() = last() and . = '')]' — READ-TEXT-40 with
   the newlines normalized, split by TEXT-LINES (which, on normalized text,
   is that tokenize and that filter)."
  (with-paths ("read-text-lines" (abs file))
    (text-lines (if (file-40-p)
                    (multiple-value-bind (encoding normalize fallback) (read-text-options options)
                      (declare (ignore normalize))
                      (read-text-40 abs (xm:map-from-pairs
                                         (list (cons "encoding" encoding)
                                               (cons "normalize-newlines" :true)
                                               (cons "fallback" (if fallback :true :false))))))
                    (read-text-of abs options)))))

(defun file-write (file items &optional params)
  "file:write($file as xs:string, $items as item()*[, $params as
   element(output:serialization-parameters)]) as empty-sequence() — File
   1.0, 4.15."
  (with-paths ("write" (abs file))
    (write-octets abs (encode-text (serialize-items items params) nil))))

(defun file-write-binary (file value &optional offset)
  "file:write-binary($file as xs:string, $value as xs:base64Binary[,
   $offset as xs:integer]) as empty-sequence() — File 1.0, 4.16: written at
   $offset into the existing file; file:out-of-range when $offset is
   negative or beyond its size. 4.0, 4.9's $offset is xs:integer?
   (:default-on-empty:): an empty one writes the file whole, as an omitted
   one does."
  (with-paths ("write-binary" (abs file))
    (if (not offset)
        (write-octets abs (octets-of value))
        (let ((offset (xt:unwrap offset))
              (size (if (eq (kind abs) :file)
                        (with-open-file (in (file-pathname abs) :element-type '(unsigned-byte 8)) (file-length in))
                        0)))
          (require-writable abs)
          (when (or (minusp offset) (> offset size))
            (file-error* "out-of-range" "offset ~d is outside the ~d octets of ~a" offset size abs))
          (with-open-file (out (file-pathname abs) :element-type '(unsigned-byte 8) :direction :io
                                                   :if-exists :overwrite :if-does-not-exist :create)
            (file-position out offset)
            (write-sequence (octets-of value) out))
          nil))))

(defun file-write-text (file value &optional encoding)
  "file:write-text($file as xs:string, $value as xs:string[, $encoding as
   xs:string]) as empty-sequence() — File 1.0, 4.17."
  (with-paths ("write-text" (abs file))
    (write-octets abs (encode-text (string-of value) encoding))))

(defun file-write-text-lines (file lines &optional encoding)
  "file:write-text-lines($file as xs:string, $values as xs:string*[,
   $encoding as xs:string]) as empty-sequence() — File 1.0, 4.18."
  (with-paths ("write-text-lines" (abs file))
    (write-octets abs (encode-text (lines-text lines) encoding))))

;;; ------------------------------------------------------------------
;;; 5 Paths

(defun file-name (path)
  "file:name($path as xs:string) as xs:string — File 1.0, 5.1: the last
   component; the empty string for the root."
  (file-door "name")
  (let ((p (string-right-trim "/" (native-path-string (string-of path)))))
    (if (string= p "") "" (subseq p (1+ (or (position #\/ p :from-end t) -1))))))

(defun file-parent (path)
  "file:parent($path as xs:string) as xs:string? — File 1.0, 5.2: the
   absolute parent directory; the empty sequence for the root. Lexical
   (LEXICAL-PATH)."
  (let ((p (parent-of (lexical-path "parent" path))))
    (and p (dir-string p))))

(defun file-children (path)
  "file:children($path as xs:string) as xs:string* — File 1.0, 5.3:
   file:no-dir; 1.0's paths are absolute. 4.0, 5.2: file:not-found for a
   missing path, and each path is the SUPPLIED path and the entry's name
   (SUPPLIED-PREFIX)."
  (with-paths ("children" (abs path))
    (case (kind abs)
      ((nil) (file-error* (if (file-40-p) "not-found" "no-dir") "~a does not exist" abs))
      (:file (file-error* "no-dir" "~a is not a directory" abs)))
    (let ((prefix (if (file-40-p) (supplied-prefix path) (dir-string abs))))
      (mapcar (lambda (entry) (concatenate 'string prefix entry))
              (directory-entries abs)))))

(defun supplied-prefix (path)
  "The caller's PATH as written, with a directory separator appended
   unless it ends with one — EXPath File 4.0, 1.2: \"a directory separator
   is inserted only if the supplied path does not already end with one\";
   5.2 / 5.3: \"Each returned string is composed of the supplied path and
   the relative path from that directory to the entry\"."
  (let ((p (string-of path)))
    (if (and (plusp (length p)) (char= (char p (1- (length p))) #\/)) p (concatenate 'string p "/"))))

(defun descendants-options (options)
  "(VALUES RECURSE FILTER DEPTH) from file:descendants' $options as
   map(*)? := {} — EXPath File 4.0, 5.3: recurse and filter
   fn($path as xs:string) as xs:boolean? (default fn:true#0, here NIL),
   depth xs:integer? (default (), no limit; negative is 0). Another type
   is XPTY0004 (the option parameter conventions)."
  (let ((o (xt:unwrap options)))
    (if (not (xm:xdm-map-p o))
        (values nil nil nil)
        (flet ((opt (key test)
                 (multiple-value-bind (v present) (xm:map-lookup o key)
                   (let ((v (if (and (consp v) (null (cdr v))) (car v) v)))
                     (cond ((or (not present) (null v)) nil)
                           ((funcall test (xt:unwrap v)) (xt:unwrap v))
                           (t (coded-error "err:XPTY0004 — file:descendants: option ~s is ~s" key v)))))))
          (values (opt "recurse" #'fno::xpath-function-item-p)
                  (opt "filter" #'fno::xpath-function-item-p)
                  (let ((d (opt "depth" #'integerp))) (and d (max d 0))))))))

(defun path-predicate (fi path)
  "The predicate FI (an XDM function item, or NIL for the default
   fn:true#0) on PATH: true only for true — EXPath File 4.0, 5.3: \"If the
   recurse or filter predicate returns an empty sequence, it is treated as
   false\"."
  (or (null fi)
      (let ((r (fno:invoke-function-item fi (list path))))
        (eq :true (xt:unwrap (if (and (consp r) (null (cdr r))) (car r) r))))))

(defun descend (abs prefix level recurse filter depth)
  "The paths under the directory ABS, each PREFIX and its relative path,
   a directory's ending in / (EXPath File 4.0, 5.3): an entry is in the
   result when FILTER holds for it; a subdirectory is traversed when DEPTH
   allows (LEVEL counts from 0 at the supplied directory) and RECURSE holds
   — the filter does not influence the traversal. A subdirectory reached
   through a symbolic link is listed but not descended into (1.3: whether
   the traversal descends into one is implementation-defined), so a
   sandboxed traversal cannot leave its root."
  (loop for entry in (directory-entries abs)
        for p = (concatenate 'string prefix entry)
        for dirp = (char= (char entry (1- (length entry))) #\/)
        for child = (concatenate 'string (string-right-trim "/" abs) "/" (string-right-trim "/" entry))
        when (path-predicate filter p) collect p
        when (and dirp (or (null depth) (< level depth))
                  (string= (canonical child)
                           (concatenate 'string (string-right-trim "/" (canonical abs)) "/" (string-right-trim "/" entry)))
                  (path-predicate recurse p))
          append (descend child p (1+ level) recurse filter depth)))

(defun file-descendants (path &optional options)
  "file:descendants($path as xs:string, $options as map(*)? := {}) as
   xs:string* — EXPath File 4.0, 5.3 (new in 4.0, PR 2077; options PR
   2649): every file and directory under $path, by DESCEND;
   file:not-found, file:no-dir."
  (with-paths ("descendants" (abs path))
    (case (kind abs)
      ((nil) (file-error* "not-found" "~a does not exist" abs))
      (:file (file-error* "no-dir" "~a is not a directory" abs)))
    (multiple-value-bind (recurse filter depth) (descendants-options options)
      (descend abs (supplied-prefix path) 0 recurse filter depth))))

(defun file-list-roots ()
  "file:list-roots() as xs:string* — EXPath File 4.0, 5.5 (new in 4.0):
   \"On a UNIX-based system, it is usually a single slash, denoting the
   root directory\", which is what a trusted query on this host gets.
   SANDBOXED (trust a directory), the one root the query can reach is the
   sandbox root, so that is the root it is told of: \"/\" would name a
   directory every other function then refuses with FODC0016 (the QT4
   corpus's EXPath-file-listRoots-001 asks is-dir of each root; decided
   2026-10-24, intel-e40 X2 — for David to confirm)."
  (let ((root (file-door "list-roots")))
    (list (or root "/"))))

(defun file-path-to-native (path)
  "file:path-to-native($path as xs:string) as xs:string — File 1.0, 5.4:
   canonical (links and `..' resolved), a directory's ending in /;
   file:not-found."
  (with-paths ("path-to-native" (abs path))
    (let ((probe (ignore-errors (probe-file (file-pathname abs)))))
      (unless probe (file-error* "not-found" "~a does not exist" abs))
      ;; the NATIVE spelling — on Windows C:\d\a — the one place the module
      ;; hands one out: that is this function's purpose
      (uiop:native-namestring probe))))

(defun file-path-to-uri (path)
  "file:path-to-uri($path as xs:string) as xs:anyURI — File 1.0, 5.5: a
   file:// URI, percent-encoded as RFC 3986 requires; a path written with a
   trailing separator keeps it. Lexical (LEXICAL-PATH): the module calls
   it deterministic, no existence check made."
  (let* ((abs (lexical-path "path-to-uri" path))
         ;; the URI's path by the engine's one rule
         ;; (DOM:FILE-URI-PATH-STRING: on Windows C:/d is /C:/d, so
         ;; file:///C:/d — internal record of 2026-12-16)
         (s (if (and (not (root-p abs))
                     (let ((written (string-of path)))
                       (and (plusp (length written)) (char= (char written (1- (length written))) #\/))))
                (dom:file-uri-path-string (dir-string abs))
                (dom:file-uri-path-string abs))))
    (xt:make-typed-value
     :type :anyuri
     :value (with-output-to-string (o)
              (write-string "file://" o)
              (loop for octet across (babel:string-to-octets s :encoding :utf-8)
                    for c = (code-char octet)
                    do (if (and (< octet 128) (or (alphanumericp c) (find c "/-._~!$&'()*+,;=:@")))
                           (write-char c o)
                           (format o "%~2,'0X" octet)))))))

(defun file-resolve-path (path &optional base)
  "file:resolve-path($path as xs:string) as xs:string — File 1.0, 5.6.
   4.0, 5.6 (PR 2077) adds $base as xs:string? := (), the rules in order:
   an absolute $path is not changed; with no $base it is resolved against
   the working directory; else \"against the supplied base path or, if the
   base path does not point to a directory, to its parent directory\" —
   read lexically, as the draft's examples read it (\"As C:/Temp has no
   trailing separator, it is treated as a file path\") — and a relative
   $base is file:is-relative. A directory's result ends in /."
  (let ((value (if (null base)
                   path
                   (let ((p (native-path-string (string-of path)))
                         (b (native-path-string (string-of base))))
                     (file-door "resolve-path")
                     (cond ((absolute-string-p p) p)
                           ((not (absolute-string-p b))
                            (file-error* "is-relative" "the base ~a is a relative path" b))
                           (t (concatenate 'string
                                           (if (char= (char b (1- (length b))) #\/)
                                               b
                                               (dir-string (or (parent-of (normalize b)) "/")))
                                           p)))))))
    (with-paths ("resolve-path" (abs value))
      (if (eq (kind abs) :directory) (dir-string abs) abs))))

;;; ------------------------------------------------------------------
;;; 6 System Properties

(defun file-dir-separator ()
  "file:dir-separator() as xs:string — File 1.0, 6.1."
  (file-door "dir-separator") "/")

(defun file-line-separator ()
  "file:line-separator() as xs:string — File 1.0, 6.2."
  (file-door "line-separator") (string #\Newline))

(defun file-path-separator ()
  "file:path-separator() as xs:string — File 1.0, 6.3."
  (file-door "path-separator") ":")

(defun file-temp-dir ()
  "file:temp-dir() as xs:string — File 1.0, 6.4."
  (file-door "temp-dir")
  (uiop:native-namestring (uiop:ensure-directory-pathname (uiop:temporary-directory))))

(defun file-base-dir ()
  "file:base-dir() as xs:string? — File 1.0, 6.5: the parent directory of
   the static base URI when that is a file: URI; else the empty sequence.
   Lexical (LEXICAL-PATH)."
  (file-door "base-dir")
  (let ((base (let ((b (funcall (find-symbol "static-base-uri" (cl-xml-vocabularies/eqname:fn-home)))))
                (and b (string-of b)))))
    (when (and base (>= (length base) 5) (string-equal "file:" base :end2 5))
      (let ((p (parent-of (lexical-path "base-dir" base))))
        (and p (dir-string p))))))

(defun file-current-dir ()
  "file:current-dir() as xs:string — File 1.0, 6.6:
   file:resolve-path('.')."
  (file-resolve-path "."))

;;; ------------------------------------------------------------------
;;; The library: signatures, conventions, registration

(defparameter +file-signatures+
  '(("exists" ("xs:string") "xs:boolean")
    ("is-dir" ("xs:string") "xs:boolean")
    ("is-file" ("xs:string") "xs:boolean")
    ("last-modified" ("xs:string") "xs:dateTime")
    ("size" ("xs:string") "xs:integer")
    ("append" ("xs:string" "item()*") "empty-sequence()")
    ("append" ("xs:string" "item()*" "element()") "empty-sequence()")
    ("append-binary" ("xs:string" "xs:base64Binary") "empty-sequence()")
    ("append-text" ("xs:string" "xs:string") "empty-sequence()")
    ("append-text" ("xs:string" "xs:string" "xs:string") "empty-sequence()")
    ("append-text-lines" ("xs:string" "xs:string*") "empty-sequence()")
    ("append-text-lines" ("xs:string" "xs:string*" "xs:string") "empty-sequence()")
    ("copy" ("xs:string" "xs:string") "empty-sequence()")
    ("create-dir" ("xs:string") "empty-sequence()")
    ("create-temp-dir" ("xs:string" "xs:string") "xs:string")
    ("create-temp-dir" ("xs:string" "xs:string" "xs:string") "xs:string")
    ("create-temp-file" ("xs:string" "xs:string") "xs:string")
    ("create-temp-file" ("xs:string" "xs:string" "xs:string") "xs:string")
    ("delete" ("xs:string") "empty-sequence()")
    ("delete" ("xs:string" "xs:boolean") "empty-sequence()")
    ("list" ("xs:string") "xs:string*")
    ("list" ("xs:string" "xs:boolean") "xs:string*")
    ("list" ("xs:string" "xs:boolean" "xs:string") "xs:string*")
    ("move" ("xs:string" "xs:string") "empty-sequence()")
    ("read-binary" ("xs:string") "xs:base64Binary")
    ("read-binary" ("xs:string" "xs:integer") "xs:base64Binary")
    ("read-binary" ("xs:string" "xs:integer" "xs:integer") "xs:base64Binary")
    ("read-text" ("xs:string") "xs:string")
    ("read-text" ("xs:string" "xs:string") "xs:string")
    ("read-text-lines" ("xs:string") "xs:string*")
    ("read-text-lines" ("xs:string" "xs:string") "xs:string*")
    ("write" ("xs:string" "item()*") "empty-sequence()")
    ("write" ("xs:string" "item()*" "element()") "empty-sequence()")
    ("write-binary" ("xs:string" "xs:base64Binary") "empty-sequence()")
    ("write-binary" ("xs:string" "xs:base64Binary" "xs:integer") "empty-sequence()")
    ("write-text" ("xs:string" "xs:string") "empty-sequence()")
    ("write-text" ("xs:string" "xs:string" "xs:string") "empty-sequence()")
    ("write-text-lines" ("xs:string" "xs:string*") "empty-sequence()")
    ("write-text-lines" ("xs:string" "xs:string*" "xs:string") "empty-sequence()")
    ("name" ("xs:string") "xs:string")
    ("parent" ("xs:string") "xs:string?")
    ("children" ("xs:string") "xs:string*")
    ("path-to-native" ("xs:string") "xs:string")
    ("path-to-uri" ("xs:string") "xs:anyURI")
    ("resolve-path" ("xs:string") "xs:string")
    ("dir-separator" () "xs:string")
    ("line-separator" () "xs:string")
    ("path-separator" () "xs:string")
    ("temp-dir" () "xs:string")
    ("base-dir" () "xs:string?")
    ("current-dir" () "xs:string"))
  "Every signature of EXPath File 1.0, sections 3-6, one row per arity:
   (LOCAL (PARAMETER-TYPE …) RETURN-TYPE), verbatim from the module except
   $params, declared there as element(output:serialization-parameters) and
   checked here as element(): the output: namespace is not in a library's
   static context, so the name is left to the serializer, which validates
   the element (as fn:serialize's own door does).")

(defparameter +file-40-signatures+
  '(("exists" ("xs:string") "xs:boolean")
    ("is-dir" ("xs:string") "xs:boolean")
    ("is-file" ("xs:string") "xs:boolean")
    ("is-absolute" ("xs:string") "xs:boolean")
    ("last-modified" ("xs:string") "xs:dateTime")
    ("size" ("xs:string") "xs:integer")
    ("size" ("xs:string" "xs:boolean?") "xs:integer")
    ("append" ("xs:string" "item()*") "empty-sequence()")
    ("append" ("xs:string" "item()*" "(element(Q{http://www.w3.org/2010/xslt-xquery-serialization}serialization-parameters) | map(*))?") "empty-sequence()")
    ("append-binary" ("xs:string" "xs:base64Binary") "empty-sequence()")
    ("append-text" ("xs:string" "xs:string") "empty-sequence()")
    ("append-text" ("xs:string" "xs:string" "xs:string?") "empty-sequence()")
    ("append-text-lines" ("xs:string" "xs:string*") "empty-sequence()")
    ("append-text-lines" ("xs:string" "xs:string*" "xs:string?") "empty-sequence()")
    ("copy" ("xs:string" "xs:string") "empty-sequence()")
    ("create-dir" ("xs:string") "empty-sequence()")
    ("create-temp-dir" () "xs:string")
    ("create-temp-dir" ("xs:string?") "xs:string")
    ("create-temp-dir" ("xs:string?" "xs:string?") "xs:string")
    ("create-temp-dir" ("xs:string?" "xs:string?" "xs:string?") "xs:string")
    ("create-temp-file" () "xs:string")
    ("create-temp-file" ("xs:string?") "xs:string")
    ("create-temp-file" ("xs:string?" "xs:string?") "xs:string")
    ("create-temp-file" ("xs:string?" "xs:string?" "xs:string?") "xs:string")
    ("delete" ("xs:string") "empty-sequence()")
    ("delete" ("xs:string" "xs:boolean?") "empty-sequence()")
    ("move" ("xs:string" "xs:string") "empty-sequence()")
    ("read-binary" ("xs:string") "xs:base64Binary")
    ("read-binary" ("xs:string" "xs:integer?") "xs:base64Binary")
    ("read-binary" ("xs:string" "xs:integer?" "xs:integer?") "xs:base64Binary")
    ("read-text" ("xs:string") "xs:string")
    ("read-text" ("xs:string" "(xs:string | map(*))?") "xs:string")
    ("read-text-lines" ("xs:string") "xs:string*")
    ("read-text-lines" ("xs:string" "(xs:string | map(*))?") "xs:string*")
    ("write" ("xs:string" "item()*") "empty-sequence()")
    ("write" ("xs:string" "item()*" "(element(Q{http://www.w3.org/2010/xslt-xquery-serialization}serialization-parameters) | map(*))?") "empty-sequence()")
    ("write-binary" ("xs:string" "xs:base64Binary") "empty-sequence()")
    ("write-binary" ("xs:string" "xs:base64Binary" "xs:integer?") "empty-sequence()")
    ("write-text" ("xs:string" "xs:string") "empty-sequence()")
    ("write-text" ("xs:string" "xs:string" "xs:string?") "empty-sequence()")
    ("write-text-lines" ("xs:string" "xs:string*") "empty-sequence()")
    ("write-text-lines" ("xs:string" "xs:string*" "xs:string?") "empty-sequence()")
    ("name" ("xs:string") "xs:string")
    ("parent" ("xs:string") "xs:string?")
    ("children" ("xs:string") "xs:string*")
    ("descendants" ("xs:string") "xs:string*")
    ("descendants" ("xs:string" "map(*)?") "xs:string*")
    ("list" ("xs:string") "xs:string*")
    ("list" ("xs:string" "xs:boolean?") "xs:string*")
    ("list" ("xs:string" "xs:boolean?" "xs:string?") "xs:string*")
    ("list-roots" () "xs:string*")
    ("resolve-path" ("xs:string") "xs:string")
    ("resolve-path" ("xs:string" "xs:string?") "xs:string")
    ("path-to-native" ("xs:string") "xs:string")
    ("path-to-uri" ("xs:string") "xs:anyURI")
    ("dir-separator" () "xs:string")
    ("line-separator" () "xs:string")
    ("path-separator" () "xs:string")
    ("temp-dir" () "xs:string")
    ("base-dir" () "xs:string?")
    ("current-dir" () "xs:string"))
  "Every signature of EXPath File 4.0 (editor's draft of 22 October 2026),
   one row per admitted arity of its optional parameters, the types the
   draft's. Its two CHOICE types (spec:xpath-40#id-choice-item-types “Choice Item Types”) are
   checked at the call door: file:write and file:append's $options
   (element(output:serialization-parameters) | map(*))?, its element name
   written as the URIQualifiedName the output prefix stands for, since a
   declared type is read in no static context; file:read-text and
   read-text-lines' (xs:string | map(*))?. Until 2026-10-08 the door
   checked no choice type (afl-lead E1, EVAL::FN-SEQ-TYPE-IR), so both
   were written item()? and the module refused the rest itself.")

(defparameter +file-conventions+
  '(("append" :atomic :item* :node) ("write" :atomic :item* :node)
    ("append-text-lines" :atomic :anyatomic* :atomic)
    ("write-text-lines" :atomic :anyatomic* :atomic)
    ("read-binary" :atomic :integer :integer)
    ("write-binary" :atomic :atomic :integer))
  "Per-position argument conventions where :ATOMIC is not the right one:
   $items as item()* passes whole, $params as the element it is, xs:string*
   whole, xs:integer as :INTEGER.")

(defparameter +file-40-conventions+
  (append '(("read-text" :atomic :node) ("read-text-lines" :atomic :node)
            ("descendants" :atomic :node) ("read-binary" :atomic :atomic :atomic)
            ("write-binary" :atomic :atomic :atomic))
          +file-conventions+)
  "4.0's conventions, ahead of 1.0's (the first row for a name wins): the
   $options of read-text, read-text-lines and descendants pass as the map
   they may be; read-binary's and write-binary's optional integers may be
   empty, which :INTEGER would not pass on as NIL.")

(defun register (&key (version (first +file-versions+)))
  "Put EXPath File VERSION in the static context — \"4.0\", the draft,
   unless \"1.0\" is asked for (+FILE-VERSIONS+) — each function of that
   version's table installed in the namespace package from its
   implementation FILE-<local>, a function the version lacks made unbound
   there (1.0 has no file:descendants), *FILE-VERSION* set in the same act,
   then EVAL:REGISTER-FUNCTION-LIBRARY. In the static context is not
   trusted: FILE-DOOR still refuses every call until DOM:*TRUST-EXPATH-FILE*
   is set, whatever the version."
  (unless (member version +file-versions+ :test #'equal)
    (error "register: EXPath File ~s is not one of ~{~a~^, ~}" version +file-versions+))
  ;; The home is the namespace's REGISTERED package, never the package a
  ;; URI's spelling names (internal record of 2026-11-06: the registration is the only way a
  ;; URI finds a package; internal record of 2026-11-06 S3)
  (let ((home (or (cl-xml-xmlns:find-namespace-package +file-namespace+)
                  (error "register: no namespace home is registered for ~a" +file-namespace+)))
        (rows (if (string= version "4.0") +file-40-signatures+ +file-signatures+)))
    (setf *file-version* version)
    (dolist (local (remove-duplicates (mapcar #'first +file-40-signatures+) :test #'string=))
      (let ((sym (intern local home)))
        (if (find local rows :key #'first :test #'string=)
            (setf (symbol-function sym)
                  (symbol-function (find-symbol (format nil "FILE-~:@(~a~)" local)
                                                '#:cl-xml-vocabularies/expath-file)))
            (fmakunbound sym))))
    (eval:register-function-library +file-namespace+ (package-name home)
                                    :signatures rows
                                    :conventions (if (string= version "4.0")
                                                     +file-40-conventions+
                                                     +file-conventions+)
                                    :system "cl-xml-vocabularies/expath-file")))

(register)
