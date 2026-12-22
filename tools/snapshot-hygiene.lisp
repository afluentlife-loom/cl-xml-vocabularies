;;;; tools/snapshot-hygiene.lisp — the published tree's hygiene scan (internal record of 2026-11-30,
;;;; decision of 2026-11-29): the kinds tools/home-url-scan.sh does not search, any
;;;; finding a refusal. In Lisp since internal record of 2026-12-16, which ratified it against the
;;;; Perl script it replaces (tools/snapshot-hygiene.pl, deleted then): the
;;;; same arguments, output and exit codes.
;;;;
;;;; From a shell (tools/public-snapshot.sh runs it so):
;;;;   sbcl --noinform --non-interactive --load tools/snapshot-hygiene.lisp \
;;;;        --eval '(snapshot-hygiene:main)' --end-toplevel-options DIR PRIVATE [ALLOW]
;;;; From Lisp, in-process: (snapshot-hygiene:run (list DIR PRIVATE)), which
;;;; returns the exit code and the output, a string.
;;;;
;;;;   DIR      a plain tree (every regular file that is not a symbolic link; a
;;;;            file with a NUL in its first 8,000 bytes is skipped, as git
;;;;            grep -I does; a top-level .git/ is not scanned)
;;;;   PRIVATE  the untracked half of the patterns, KIND<TAB>REGEX lines (the
;;;;            machine names, the client names, the account's addresses),
;;;;            kept OUTSIDE every tree, so that no tracked file names them;
;;;;            its path is an argument, never a default
;;;;   ALLOW    default: tools/snapshot-hygiene-allow.txt beside this file
;;;;
;;;; THE KINDS. Generic, written here: home-path (a home directory under
;;;; /Users or /home), lan-host (a host name under one of the LAN suffixes
;;;; below), credential (a private key block, the token shapes of AWS,
;;;; GitHub, Slack, Anthropic, OpenAI, Google, an assigned
;;;; password/secret/key literal). Private: every KIND the list names (host,
;;;; client, person), ALL of them searched, whatever their names (internal record of 2026-11-30
;;;; S1).
;;;;
;;;; THE PATTERNS ARE PERL'S, matched over octets (tools/perl-regex.lisp's
;;;; :BYTES rule: \w, \b, \s and /i ASCII's, as perl applied them to a file
;;;; read raw). A private pattern is compiled with /i; one that does not
;;;; compile, or that heddle cannot run, is a usage refusal (exit 2), its
;;;; line named and its text never shown.
;;;;
;;;; THE ALLOWLIST clears a GENERIC hit only: TAB-separated KIND PATH-GLOB
;;;; MATCH-REGEX REASON lines, KIND a generic kind, PATH-GLOB a shell glob
;;;; (* and ?) on the tree-relative path, MATCH-REGEX a regex the whole match
;;;; must match (case-insensitive). An entry naming a private kind (or a kind
;;;; not here) is refused, exit 2: a private finding is never allowed, it is
;;;; removed. An entry that matched nothing is reported (UNUSED), not failed.
;;;;
;;;; OUTPUT. A generic violation is printed FILE:LINE: KIND MATCH; a private
;;;; one is COUNTED only — its kind, files and hits and the files' top
;;;; directories — never its path, line or text (decision of 2026-11-29). Then
;;;;   snapshot-hygiene: N file(s), K kind(s) (KINDS), H hit(s), A allowed, V violation(s)
;;;; Exit: 0 clean · 1 violations · 2 usage (no tree, no private list, a bad
;;;; list line or allowlist entry).

(require :asdf)

(require :sb-posix)

(unless (find-package "PERL-REGEX")
  (load (merge-pathnames "perl-regex.lisp"
                         (uiop:pathname-directory-pathname (or *load-truename* *compile-file-truename*)))))

(defpackage #:snapshot-hygiene
  (:use #:cl)
  (:export #:run #:main))

(in-package #:snapshot-hygiene)

(defvar *here* (uiop:pathname-directory-pathname (or *load-truename* *compile-file-truename*))
  "This file's directory: tools/, where the default allowlist is.")

(defparameter *generic*
  '(("home-path"
     "(?:/Users|/home)/(?!(?:Shared|runner|user|username|name|you|me|someone|USER|NAME|\\$|\\*|\\.\\.\\.)\\b)[A-Za-z][A-Za-z0-9._-]*")
    ("lan-host"
     "\\b[A-Za-z0-9][A-Za-z0-9-]*\\.(?:local|localdomain|lan|modem)\\b")
    ("credential"
     "-----BEGIN [A-Z ]*PRIVATE KEY-----"
     "\\bAKIA[0-9A-Z]{16}\\b"
     "\\bgh[pousr]_[A-Za-z0-9]{36}\\b"
     "\\bgithub_pat_[A-Za-z0-9_]{22,}"
     "\\bxox[abprs]-[A-Za-z0-9-]{10,}"
     "\\bsk-ant-[A-Za-z0-9_-]{20,}"
     "\\bsk-[A-Za-z0-9]{32,}\\b"
     "\\bAIza[0-9A-Za-z_-]{35}\\b"
     "(?i:\\b(?:password|passwd|secret|api[_-]?key|access[_-]?token|auth[_-]?token)\\b\\s*[:=]\\s*[\"'][^\"'\\s]{12,}[\"'])"))
  "The generic kinds, each with its Perl patterns (the .pl's, unchanged).")

(defun file-type (path &key (follow t))
  "PATH's type, :FILE, :DIRECTORY, :LINK (only when not FOLLOWed) or :OTHER;
   NIL when it cannot be stat'ed. FOLLOW is perl's -f and -d; without it,
   File::Find's lstat."
  (handler-case
      (let ((mode (logand (sb-posix:stat-mode (if follow (sb-posix:stat path) (sb-posix:lstat path)))
                          #o170000)))
        (case mode
          (#o100000 :file)
          (#o040000 :directory)
          (#o120000 :link)
          (t :other)))
    (sb-posix:syscall-error () nil)))

(defun readable-p (path)
  "perl's -r: PATH is readable by this process."
  (handler-case (progn (sb-posix:access path sb-posix:r-ok) t)
    (sb-posix:syscall-error () nil)))

(defun directory-entries (dir)
  "The names in the directory DIR (a native path string), . and .. left
   out; NIL when it cannot be read."
  (handler-case
      (let ((d (sb-posix:opendir dir)))
        (unwind-protect
             (loop for ent = (sb-posix:readdir d)
                   until (sb-alien:null-alien ent)
                   for name = (sb-posix:dirent-name ent)
                   unless (member name '("." "..") :test #'string=)
                     collect name)
          (sb-posix:closedir d)))
    (sb-posix:syscall-error () nil)))

(defun tree-files (dir)
  "The tree-relative paths of DIR's regular files that are not symbolic
   links, sorted (perl's sort: by code point, which is UTF-8's byte order);
   a symbolic link to a directory is not entered (File::Find's default) and
   the top-level .git/ is not read (the .pl skipped its files)."
  (let ((out '()))
    (labels ((walk (abs rel)
               (dolist (name (directory-entries abs))
                 (let ((a (concatenate 'string abs "/" name))
                       (r (if rel (concatenate 'string rel "/" name) name)))
                   (case (file-type a :follow nil)
                     (:directory (unless (and (null rel) (string= name ".git")) (walk a r)))
                     (:file (push r out)))))))
      (walk dir nil))
    (sort out #'string<)))

(defun read-octets (path)
  "PATH's bytes, or NIL when it cannot be read. PATH is a native name: a
   backslash, * or ? in it is itself, not pathname syntax."
  (handler-case
      (with-open-file (in (sb-ext:parse-native-namestring path) :element-type '(unsigned-byte 8))
        (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8))))
          (subseq v 0 (read-sequence v in))))
    (error () nil)))

(defun octet-lines (octets)
  "OCTETS as perl reads its lines, chomped: :BYTES strings, split at each
   newline; no empty line after a final newline."
  (let ((lines '()) (start 0) (n (length octets)))
    (loop for i from 0 below n
          when (= (aref octets i) 10)
            do (push (perl-regex:octets-string octets :start start :end i) lines)
               (setf start (1+ i)))
    (when (< start n)
      (push (perl-regex:octets-string octets :start start :end n) lines))
    (nreverse lines)))

(defun split-tabs (line &optional limit)
  "perl's split /\\t/, LINE[, LIMIT]: the fields between tabs; without a
   LIMIT the empty fields at the end are dropped, with one the last field is
   the rest of the line and empty fields are kept (perl gives a list
   assignment of N variables a LIMIT of N+1)."
  (let ((fields '()) (start 0))
    (loop for i = (position #\Tab line :start start)
          while (and i (or (null limit) (< (1+ (length fields)) limit)))
          do (push (subseq line start i) fields)
             (setf start (1+ i)))
    (push (subseq line start) fields)
    (setf fields (nreverse fields))
    (if limit
        fields
        (let ((end (length fields)))
          (loop while (and (plusp end) (zerop (length (nth (1- end) fields)))) do (decf end))
          (subseq fields 0 end)))))

(defun glob-match-p (glob string)
  "Whether STRING is GLOB whole: * any run of characters, ? any one, other
   than a newline (the .pl's quotemeta'd glob, \\* made .* and \\? made .);
   every other character itself."
  (let ((gn (length glob)) (sn (length string)))
    (labels ((m (g s)
               (cond ((= g gn) (= s sn))
                     ((char= (char glob g) #\*)
                      (loop for k from s to sn
                            thereis (m (1+ g) k)
                            while (and (< k sn) (char/= (char string k) #\Newline))))
                     ((= s sn) nil)
                     ((char= (char glob g) #\?)
                      (and (char/= (char string s) #\Newline) (m (1+ g) (1+ s))))
                     (t (and (char= (char glob g) (char string s)) (m (1+ g) (1+ s)))))))
      (m 0 0))))

(defun skipped-line-p (line)
  "The .pl's `next if /^\\s*(#|$)/': LINE is blank or a comment."
  (let ((i (position-if-not (lambda (c) (member (char-code c) '(32 9 10 11 12 13))) line)))
    (or (null i) (char= (char line i) #\#))))

(defvar *out* nil
  "The run's output as octets, written as the .pl printed it.")

(defun say (control &rest args)
  "Write CONTROL formatted with ARGS to *OUT*: text as UTF-8, a :BYTES
   string's carriers as the octets they carry (PERL-REGEX:STRING-OCTETS
   writes a character above 255 as UTF-8 and one below 256 as its octet, so
   text arguments are given as :BYTES strings or ASCII)."
  (let ((s (apply #'format nil control args)))
    (loop for b across (perl-regex:string-octets s) do (vector-push-extend b *out*))))

(defun bytes-of (text)
  "TEXT (a path, a decoded string) as the :BYTES string of its UTF-8 octets:
   how the .pl held a path, so that SAY writes it unchanged and ? in a glob
   takes one octet."
  (perl-regex:octets-string (sb-ext:string-to-octets text :external-format :utf-8)))

(defun refuse (code control &rest args)
  "Say CONTROL with ARGS and end the run with exit CODE."
  (apply #'say control args)
  (throw 'exit code))

(defun private-kinds (path)
  "The private list at PATH: an alist of (\"private:KIND\" REGEX ...), its
   patterns compiled with /i in the list's order. A line that is not
   KIND<TAB>REGEX, or a pattern that does not compile, refuses (exit 2),
   naming the line and never its text."
  (let ((octets (read-octets path))
        (kinds '()))
    (unless octets (refuse 2 "snapshot-hygiene: cannot read the private list~%"))
    (loop for line in (octet-lines octets)
          for n from 1
          unless (skipped-line-p line)
            do (destructuring-bind (kind &optional re) (split-tabs line 2)
                 (unless (and re (plusp (length kind)) (char<= #\a (char kind 0) #\z)
                              (every (lambda (c) (or (char<= #\a c #\z) (char= c #\-))) kind))
                   (refuse 2 "snapshot-hygiene: a private list line is not KIND<TAB>REGEX (line ~d)~%" n))
                 (let ((regex (handler-case (perl-regex:compile-perl re :rule :bytes :case-insensitive t)
                                (error () (refuse 2 "snapshot-hygiene: a private pattern does not compile (line ~d)~%" n))))
                       (key (concatenate 'string "private:" kind)))
                   (let ((entry (assoc key kinds :test #'string=)))
                     (if entry
                         (setf (cdr entry) (append (cdr entry) (list regex)))
                         (push (list key regex) kinds))))))
    (sort kinds #'string< :key #'first)))

(defvar *generic-kinds* nil
  "*GENERIC* compiled, sorted by kind: (KIND REGEX ...).")

(defun generic-kinds ()
  "*GENERIC-KINDS*, compiled the first time it is asked for."
  (or *generic-kinds*
      (setf *generic-kinds*
            (sort (loop for (kind . patterns) in *generic*
                        collect (cons kind (mapcar (lambda (p) (perl-regex:compile-perl p :rule :bytes))
                                                   patterns)))
                  #'string< :key #'first))))

(defun allow-entries (path)
  "The allowlist at PATH, when it is a file: a list of plists (:KIND :GLOB
   :MATCH :LINE :USED), in its order. A line whose KIND is no generic kind,
   or with fewer than four fields, refuses (exit 2)."
  (when (eq (file-type path) :file)
    (let ((octets (read-octets path)))
      (unless octets
        (format *error-output* "snapshot-hygiene: cannot read the allowlist ~a~%" path)
        (throw 'exit 2))
      (loop for line in (octet-lines octets)
            for n from 1
            unless (skipped-line-p line)
              ;; perl's my ($k, $glob, $re, $why) = split /\t/: a list of four
              ;; takes an implicit limit of five, so an empty REASON is kept
              collect (let ((fields (split-tabs line 5)))
                        (unless (and (>= (length fields) 4)
                                     (assoc (first fields) *generic* :test #'string=))
                          (refuse 2 "snapshot-hygiene: ~a line ~d: KIND must be one of ~{~a~^, ~} (a private finding is never allowed) and the line KIND<TAB>PATH-GLOB<TAB>MATCH-REGEX<TAB>REASON~%"
                                  (bytes-of path) n (sort (mapcar #'first *generic*) #'string<)))
                        (list :kind (first fields) :glob (second fields)
                              :match (handler-case
                                         (perl-regex:compile-perl (concatenate 'string "^(?:" (third fields) ")$")
                                                                  :rule :bytes :case-insensitive t)
                                       (error ()
                                         (format *error-output* "snapshot-hygiene: ~a line ~d: the match does not compile~%" path n)
                                         (throw 'exit 255)))
                              :line n :used 0))))))

(defun scan (dir kinds allow)
  "Scan the tree DIR for KINDS ((KIND REGEX ...), generic then private),
   ALLOW clearing generic hits: say each generic violation, each private
   kind's counts, the unused allowlist entries and the summary; the exit
   code, 1 when anything is a violation."
  (let ((hits 0) (allowed 0) (viol 0) (scanned 0)
        (private-hits (make-hash-table :test #'equal))   ; kind -> hits
        (private-files (make-hash-table :test #'equal))  ; kind -> (rel ...)
        (private-tops (make-hash-table :test #'equal)))  ; kind -> ((top rel ...) ...)
    (dolist (rel (tree-files dir))
      (let ((octets (read-octets (concatenate 'string dir "/" rel))))
        (when (and octets (not (find 0 octets :end (min 8000 (length octets)))))
          (incf scanned)
          (let ((s (perl-regex:octets-string octets))
                (rel-bytes (bytes-of rel)))
            (loop for (kind . regexes) in kinds
                  for private = (eql 0 (search "private:" kind))
                  do (dolist (re regexes)
                       (dolist (m (perl-regex:matches re s))
                         (incf hits)
                         (let ((text (subseq s (perl-regex:match-start m) (perl-regex:match-end m))))
                           (if private
                               (let* ((slash (position #\/ rel-bytes))
                                      (top (if slash (concatenate 'string (subseq rel-bytes 0 slash) "/") "./")))
                                 (incf viol)
                                 (incf (gethash kind private-hits 0))
                                 (pushnew rel-bytes (gethash kind private-files) :test #'string=)
                                 (let ((cell (assoc top (gethash kind private-tops) :test #'string=)))
                                   (if cell
                                       (pushnew rel-bytes (cdr cell) :test #'string=)
                                       (push (list top rel-bytes) (gethash kind private-tops)))))
                               (let ((entry (find-if (lambda (a)
                                                       (and (string= (getf a :kind) kind)
                                                            (glob-match-p (getf a :glob) rel-bytes)
                                                            (perl-regex:first-match (getf a :match) text)))
                                                     allow)))
                                 (if entry
                                     (progn (incf (getf entry :used)) (incf allowed))
                                     (progn
                                       (incf viol)
                                       (say "~a:~d: ~a ~a~%" rel-bytes
                                            (1+ (count #\Newline s :end (perl-regex:match-start m)))
                                            kind text)))))))))))))
    (dolist (kind (sort (loop for k being the hash-keys of private-hits collect k) #'string<))
      (say "~a: ~d hit(s) in ~d file(s) ~a where: ~{~a~^, ~} (counts only)~%"
           kind (gethash kind private-hits) (length (gethash kind private-files)) (string (code-char #x2014))
           (mapcar (lambda (cell) (format nil "~a ~d" (first cell) (length (rest cell))))
                   (sort (copy-list (gethash kind private-tops)) #'string< :key #'first))))
    (dolist (a allow)
      (when (zerop (getf a :used))
        (say "UNUSED allowlist entry, line ~d: ~a~%" (getf a :line) (getf a :kind))))
    (say "snapshot-hygiene: ~d file(s), ~d kind(s) (~{~a~^ ~}), ~d hit(s), ~d allowed, ~d violation(s)~%"
         scanned (length kinds) (mapcar #'first kinds) hits allowed viol)
    (if (plusp viol) 1 0)))

(defun run (args)
  "The scan, as the command line runs it, ARGS its arguments (DIR PRIVATE
   [ALLOW], strings): (values EXIT-CODE OUTPUT OCTETS), OUTPUT the octets
   decoded as UTF-8."
  (let ((*out* (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (let ((code
            (catch 'exit
              (destructuring-bind (&optional dir private allow &rest more) args
                (declare (ignore more))
                (unless (and dir (eq (file-type dir) :directory)
                             private (eq (file-type private) :file) (readable-p private))
                  (refuse 2 "usage: snapshot-hygiene.lisp DIR PRIVATE [ALLOW] (a tree, and the private pattern list's path)~%"))
                (let* ((allow (or allow (namestring (merge-pathnames "snapshot-hygiene-allow.txt" *here*))))
                       (dir (string-right-trim "/" dir))
                       (kinds (append (generic-kinds) (private-kinds private)))
                       (entries (allow-entries allow)))
                  (scan dir kinds entries))))))
      (let ((octets (coerce *out* '(simple-array (unsigned-byte 8) (*)))))
        (values code
                (sb-ext:octets-to-string octets :external-format '(:utf-8 :replacement #\?))
                octets)))))

(defun main ()
  "The command line: RUN over the arguments after --end-toplevel-options,
   its octets to standard output, its code the exit code. An error the run
   did not expect exits 255 (perl's die), never 1, which is a finding."
  (multiple-value-bind (code output octets)
      (handler-case (run (uiop:command-line-arguments))
        (error (e)
          (format *error-output* "snapshot-hygiene: ~a~%" e)
          (finish-output *error-output*)
          (uiop:quit 255)))
    (declare (ignore output))
    (finish-output *standard-output*)
    (let ((out (sb-sys:make-fd-stream 1 :output t :element-type '(unsigned-byte 8) :buffering :full)))
      (write-sequence octets out)
      (finish-output out))
    (uiop:quit code)))
