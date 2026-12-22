;;;; tools/harness-os.lisp — what the gate's harness asks of its operating
;;;; system, answered in Lisp: the one shared module that replaced the Unix
;;;; programs the suites and their tools used to start for it (rm, cp, ln,
;;;; chmod, test, mktemp, env, shasum, patch, ls, sh -c, command -v).
;;;; Behaviour-identical to the programs on a POSIX host, and the same forms
;;;; READ and run on SBCL for Windows, where those programs are absent. Git
;;;; and SBCL children stay programs (tools/external-programs.lisp declares
;;;; every program call that remains, and the gate's guard refuses a new one).
;;;;
;;;;   rm -rf DIR            DELETE-TREE           never follows a link
;;;;   rm -f FILE|LINK       DELETE-PATH           the link itself, never its target
;;;;   cp -p / cp -R -p      COPY-FILE, COPY-TREE  write dates and modes kept
;;;;   ln -s / ln -sn        MAKE-SYMBOLIC-LINK    signals where links cannot be made
;;;;   test -L               SYMBOLIC-LINK-P
;;;;   chmod +x              SET-EXECUTABLE
;;;;   chmod -R u+w / a-w    SET-TREE-WRITABLE
;;;;   test -w               WRITABLE-P
;;;;   mktemp -d             MAKE-TEMPORARY-DIRECTORY
;;;;   env VAR=VALUE …       ENVIRONMENT-WITH (a run-program :ENVIRONMENT)
;;;;   command -v NAME       FIND-PROGRAM
;;;;   shasum -a 256         FILE-SHA256, OCTETS-SHA256
;;;;   patch -o OUT BASE D   APPLY-UNIFIED-DIFF
;;;;   ls -A DIR             DIRECTORY-ENTRY-NAMES
;;;;   a child's exit        WAIT-FOR-PROCESS      a portable wait: polls the
;;;;                                               status, so it needs no SIGCHLD
;;;;
;;;; Loaded by its system, cl-xml-vocabularies/harness-os (it needs nothing but
;;;; UIOP and SBCL's sb-posix contrib), or by LOAD from a tool loaded the same way.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix))

(defpackage #:harness-os
  (:use #:cl)
  ;; cp -R's name, not CL's list copier
  (:shadow #:copy-tree)
  (:export #:posix-host-p #:symbolic-links-supported-p
           #:delete-tree #:delete-path #:copy-file #:copy-tree
           #:make-symbolic-link #:symbolic-link-p #:symbolic-links-unsupported
           #:set-executable #:set-tree-writable #:writable-p
           #:make-temporary-directory #:environment-with #:find-program
           #:file-sha256 #:octets-sha256 #:apply-unified-diff
           #:directory-entry-names #:wait-for-process))

(in-package #:harness-os)

;;; ── the host

(defun posix-host-p ()
  "True on a POSIX host (Linux, macOS): the host the about-the-script suites
   (data/harness-platform.sexp :POSIX-ONLY) need."
  (not (member :win32 *features*)))

(defun %posix (name)
  "SB-POSIX's function NAME, or NIL where this build has none (SYMLINK,
   READLINK and UTIMES on SBCL for Windows). Found at run time, so this file
   reads on every build."
  (let ((s (find-symbol name "SB-POSIX")))
    (and s (fboundp s) (fdefinition s))))

(defun symbolic-links-supported-p ()
  "True where MAKE-SYMBOLIC-LINK can make a link: asked of the host once, by
   making one in a temporary directory — a build may have sb-posix:symlink and
   still be refused (Windows without the privilege, or a stand-in that
   refuses), so having the function is not the answer. The answer is kept in
   the symbol's plist."
  (let ((known (get 'symbolic-links-supported-p 'answer :unknown)))
    (if (not (eq known :unknown))
        known
        (setf (get 'symbolic-links-supported-p 'answer)
              (let ((symlink (%posix "SYMLINK")))
                (and symlink
                     (let* ((dir (make-temporary-directory :prefix "harness-os-link"))
                            (link (merge-pathnames "probe" dir)))
                       (unwind-protect
                            (handler-case (progn (funcall symlink (%native dir) (%native link)) t)
                              (error () nil))
                         (ignore-errors (delete-path link))
                         (ignore-errors (delete-tree dir))))))))))

(defun %native (path)
  "PATH's native namestring with no trailing separator — stat(2) on Windows
   refuses a directory named with one (\"…\\x\\\": `The system cannot find
   the file specified', measured on SBCL 2.6.9 for Windows) — but a root
   (\"/\", \"C:\\\") kept whole."
  (let* ((native (uiop:native-namestring (if (pathnamep path) path (pathname path))))
         (trimmed (string-right-trim "/\\" native)))
    (if (or (zerop (length trimmed))
            (and (= (length trimmed) 2) (char= (char trimmed 1) #\:)))
        native
        trimmed)))

(defun %kind (path)
  "PATH's kind as the file system says, never following a final link:
   :FILE, :DIRECTORY, :SYMLINK, :SPECIAL, or NIL when nothing is there."
  (sb-impl::native-file-kind (string-right-trim "/\\" (%native path))))

(defun symbolic-link-p (path)
  "True when PATH is itself a symbolic link (test -L)."
  (eq (%kind path) :symlink))

;;; ── modes

(defun %mode (path)
  (sb-posix:stat-mode (sb-posix:stat (%native path))))

(defun set-executable (path)
  "chmod +x PATH: its mode with the three execute bits added. Nothing to do on
   Windows, which has no execute bit."
  (when (posix-host-p)
    (sb-posix:chmod (%native path) (logior (%mode path) #o111)))
  path)

(defun %map-tree (function path)
  "FUNCTION on PATH and, when PATH is a directory (not a link to one),
   everything under it, depth first, a directory before its entries. A link
   is given to FUNCTION, never entered."
  (funcall function path)
  (when (eq (%kind path) :directory)
    (sb-impl::map-directory (lambda (entry) (%map-tree function entry))
                            (uiop:ensure-directory-pathname path)
                            :files t :directories t :classify-symlinks nil)))

(defun set-tree-writable (path writable)
  "chmod -R u+w PATH (WRITABLE true: the owner's write bit added to PATH and
   everything under it) or chmod -R a-w (WRITABLE false: every write bit
   removed). Links are not followed. On Windows the read-only attribute,
   which is what sb-posix:chmod sets there."
  (%map-tree (lambda (p)
               (unless (eq (%kind p) :symlink)
                 (let ((mode (%mode p)))
                   (sb-posix:chmod (%native p)
                                   (if writable (logior mode #o200) (logandc2 mode #o222))))))
             path)
  path)

(defun writable-p (path)
  "test -w PATH: true when this process may write PATH."
  (handler-case (progn (sb-posix:access (%native path) sb-posix:w-ok) t)
    (error () nil)))

;;; ── deleting

(defun delete-path (path)
  "rm -f PATH: the file, or the link itself (never what it points at); nothing
   when nothing is there. On Windows a read-only file is made writable first."
  (let ((native (string-right-trim "/\\" (%native path))))
    (when (sb-impl::native-file-kind native)
      (handler-case (sb-posix:unlink native)
        (error (e)
          (if (posix-host-p)
              (error e)
              (progn (sb-posix:chmod native #o666) (sb-posix:unlink native)))))))
  nil)

(defun delete-tree (path)
  "rm -rf PATH: PATH and everything under it, never following a link (a link
   inside is removed as a link; what it points at is untouched); a file or a
   link at PATH is removed alone; nothing when nothing is there. On Windows,
   read-only entries (git writes its objects read-only) are made writable
   first, as rm -rf needs no permission on the entries to unlink them."
  (case (%kind path)
    ((nil) nil)
    (:directory
     (unless (posix-host-p) (set-tree-writable path t))
     (sb-ext:delete-directory (uiop:ensure-directory-pathname path) :recursive t))
    (t (delete-path path)))
  nil)

;;; ── copying

(defun %set-write-date (to universal-time)
  "TO's modification (and access) time set to UNIVERSAL-TIME where the host
   can (sb-posix:utimes; SBCL for Windows has none, and the copy keeps the
   time it was written)."
  (let ((utimes (%posix "UTIMES")))
    (when (and utimes universal-time)
      (let ((unix (- universal-time (encode-universal-time 0 0 0 1 1 1970 0))))
        (funcall utimes (%native to) unix unix)))))

(defun copy-file (from to &key (preserve t))
  "cp -p FROM TO (PRESERVE true) or cp FROM TO: TO's bytes FROM's; with
   PRESERVE its mode and write date too. Answers TO."
  (uiop:copy-file from to)
  (when preserve
    (ignore-errors (sb-posix:chmod (%native to) (%mode from)))
    (%set-write-date to (file-write-date from)))
  to)

(defun copy-tree (from to)
  "cp -R -p FROM TO where TO does not exist: TO made a copy of the directory
   FROM, every file's mode and write date kept, a link copied as a link (where
   the host has links; else what it points at)."
  (let ((from (uiop:ensure-directory-pathname from))
        (to (uiop:ensure-directory-pathname to)))
    (ensure-directories-exist to)
    (sb-impl::map-directory
     (lambda (entry)
       (let ((name (if (uiop:directory-pathname-p entry)
                       (car (last (pathname-directory entry)))
                       (file-namestring entry))))
         (case (%kind entry)
           (:directory (copy-tree entry (merge-pathnames (make-pathname :directory (list :relative name)) to)))
           (:symlink
            (let ((readlink (%posix "READLINK")) (target (merge-pathnames name to)))
              (if (and readlink (symbolic-links-supported-p))
                  (funcall (%posix "SYMLINK") (funcall readlink (string-right-trim "/" (%native entry)))
                           (%native target))
                  (when (probe-file entry) (copy-file entry target)))))
           (t (copy-file entry (merge-pathnames name to))))))
     from :files t :directories t :classify-symlinks nil)
    (ignore-errors (sb-posix:chmod (%native to) (%mode from)))
    (%set-write-date to (file-write-date from))
    to))

;;; ── links

(define-condition symbolic-links-unsupported (error)
  ((target :initarg :target :reader target) (link :initarg :link :reader link))
  (:report (lambda (c s)
             (format s "harness-os: this host makes no symbolic links (~a -> ~a): ~a"
                     (link c) (target c) (lisp-implementation-type)))))

(defun make-symbolic-link (target link)
  "ln -s TARGET LINK (as ln -sn: a LINK already there is an error, never
   followed into). TARGET is written as given. Signals
   SYMBOLIC-LINKS-UNSUPPORTED where the host can make none (SBCL for Windows)."
  (let ((symlink (%posix "SYMLINK"))
        (target (string-right-trim "/\\" (if (pathnamep target) (%native target) target)))
        (link (string-right-trim "/\\" (%native link))))
    (unless (and symlink (symbolic-links-supported-p))
      (error 'symbolic-links-unsupported :target target :link link))
    (funcall symlink target link)
    link))

;;; ── temporary directories, the environment, programs

(defun make-temporary-directory (&key (prefix "tmp"))
  "mktemp -d: a new directory, made by this call and by no other, under the
   temporary directory (TMPDIR, as mktemp's). Answers its pathname."
  (loop for n from 0
        for dir = (uiop:ensure-directory-pathname
                   (merge-pathnames (format nil "~a.~36r~36r" prefix
                                            (random (expt 36 6) (make-random-state t)) n)
                                    (uiop:temporary-directory)))
        unless (%kind dir)
          do (handler-case (progn (sb-posix:mkdir (string-right-trim "/\\" (%native dir)) #o700)
                                  (return dir))
               (error () (when (> n 100) (error "harness-os: no temporary directory could be made"))))))

(defun environment-with (additions &optional (base (sb-ext:posix-environ)))
  "env NAME=VALUE … as a run-program :ENVIRONMENT: BASE (this process's
   environment) with each of ADDITIONS (\"NAME=VALUE\" strings) put in,
   replacing a variable of the same name."
  (let ((names (mapcar (lambda (a) (subseq a 0 (1+ (or (position #\= a) (1- (length a)))))) additions)))
    (append additions
            (remove-if (lambda (v) (some (lambda (n) (eql 0 (search n v))) names)) base))))

(defun find-program (name)
  "command -v NAME: the first file named NAME (on Windows, NAME.exe, .cmd or
   .bat too) in a directory of PATH, as a pathname, or NIL."
  (let ((separator (if (posix-host-p) #\: #\;))
        (names (if (posix-host-p)
                   (list name)
                   (cons name (mapcar (lambda (x) (concatenate 'string name x)) '(".exe" ".cmd" ".bat"))))))
    (dolist (dir (uiop:split-string (or (uiop:getenv "PATH") "") :separator (list separator)))
      (when (plusp (length dir))
        (dolist (n names)
          (let ((p (merge-pathnames n (uiop:ensure-directory-pathname (uiop:parse-native-namestring dir)))))
            (when (member (%kind p) '(:file :symlink))
              (return-from find-program (probe-file p)))))))))

(defun directory-entry-names (dir)
  "ls -A DIR: the names of DIR's entries (links and dot-files included, . and
   .. not), sorted by their characters (as ls does in the C locale)."
  (let ((names '()))
    (sb-impl::map-directory
     (lambda (entry)
       (push (if (uiop:directory-pathname-p entry)
                 (car (last (pathname-directory entry)))
                 (file-namestring entry))
             names))
     (uiop:ensure-directory-pathname dir) :files t :directories t :classify-symlinks nil)
    (sort names #'string<)))

(defun wait-for-process (process &key (interval 0.01) timeout)
  "The portable wait: poll PROCESS's status (an SB-EXT process) until it is
   no longer running, then answer its exit code. Polling asks the system each
   time (waitpid on POSIX), so it needs no SIGCHLD handler — a suite that left
   SIGCHLD at SIG_DFL (SaxonC does) cannot stall it, and Windows, which has no
   SIGCHLD, waits the same way. With TIMEOUT (seconds), answers NIL when the
   process is still running then."
  (let ((deadline (and timeout (+ (get-internal-real-time) (* timeout internal-time-units-per-second)))))
    (loop while (member (sb-ext:process-status process) '(:running :stopped))
          do (when (and deadline (> (get-internal-real-time) deadline))
               (return-from wait-for-process nil))
             (sleep interval))
    (sb-ext:process-exit-code process)))

;;; ── SHA-256 (FIPS 180-4), owned: shasum -a 256 without the program

(declaim (inline %rotr))
(defun %rotr (x n)
  (declare (type (unsigned-byte 32) x) (type (integer 0 31) n))
  (logior (ldb (byte 32 0) (ash x (- n))) (ldb (byte 32 0) (ash x (- 32 n)))))

(defparameter +k+
  (coerce '(#x428a2f98 #x71374491 #xb5c0fbcf #xe9b5dba5 #x3956c25b #x59f111f1 #x923f82a4 #xab1c5ed5
            #xd807aa98 #x12835b01 #x243185be #x550c7dc3 #x72be5d74 #x80deb1fe #x9bdc06a7 #xc19bf174
            #xe49b69c1 #xefbe4786 #x0fc19dc6 #x240ca1cc #x2de92c6f #x4a7484aa #x5cb0a9dc #x76f988da
            #x983e5152 #xa831c66d #xb00327c8 #xbf597fc7 #xc6e00bf3 #xd5a79147 #x06ca6351 #x14292967
            #x27b70a85 #x2e1b2138 #x4d2c6dfc #x53380d13 #x650a7354 #x766a0abb #x81c2c92e #x92722c85
            #xa2bfe8a1 #xa81a664b #xc24b8b70 #xc76c51a3 #xd192e819 #xd6990624 #xf40e3585 #x106aa070
            #x19a4c116 #x1e376c08 #x2748774c #x34b0bcb5 #x391c0cb3 #x4ed8aa4a #x5b9cca4f #x682e6ff3
            #x748f82ee #x78a5636f #x84c87814 #x8cc70208 #x90befffa #xa4506ceb #xbef9a3f7 #xc67178f2)
          '(simple-array (unsigned-byte 32) (64))))

(defun %compress (h block w)
  "One 64-byte BLOCK (an octet vector at offset 0) into the state H."
  (declare (type (simple-array (unsigned-byte 32) (8)) h)
           (type (simple-array (unsigned-byte 8) (64)) block)
           (type (simple-array (unsigned-byte 32) (64)) w)
           (optimize speed (safety 0)))
  (let ((k +k+))
    (declare (type (simple-array (unsigned-byte 32) (64)) k))
    (dotimes (i 16)
      (setf (aref w i) (logior (ash (aref block (* 4 i)) 24) (ash (aref block (+ 1 (* 4 i))) 16)
                               (ash (aref block (+ 2 (* 4 i))) 8) (aref block (+ 3 (* 4 i))))))
    (loop for i from 16 below 64
          do (let* ((w15 (aref w (- i 15))) (w2 (aref w (- i 2)))
                    (s0 (logxor (%rotr w15 7) (%rotr w15 18) (ash w15 -3)))
                    (s1 (logxor (%rotr w2 17) (%rotr w2 19) (ash w2 -10))))
               (setf (aref w i) (ldb (byte 32 0) (+ (aref w (- i 16)) s0 (aref w (- i 7)) s1)))))
    (let ((a (aref h 0)) (b (aref h 1)) (c (aref h 2)) (d (aref h 3))
          (e (aref h 4)) (f (aref h 5)) (g (aref h 6)) (hh (aref h 7)))
      (declare (type (unsigned-byte 32) a b c d e f g hh))
      (dotimes (i 64)
        (let* ((s1 (logxor (%rotr e 6) (%rotr e 11) (%rotr e 25)))
               (ch (logxor (logand e f) (logand (logxor e #xffffffff) g)))
               (t1 (ldb (byte 32 0) (+ hh s1 ch (aref k i) (aref w i))))
               (s0 (logxor (%rotr a 2) (%rotr a 13) (%rotr a 22)))
               (maj (logxor (logand a b) (logand a c) (logand b c)))
               (t2 (ldb (byte 32 0) (+ s0 maj))))
          (declare (type (unsigned-byte 32) s1 ch t1 s0 maj t2))
          (setf hh g g f f e e (ldb (byte 32 0) (+ d t1)) d c c b b a a (ldb (byte 32 0) (+ t1 t2)))))
      (setf (aref h 0) (ldb (byte 32 0) (+ (aref h 0) a)) (aref h 1) (ldb (byte 32 0) (+ (aref h 1) b))
            (aref h 2) (ldb (byte 32 0) (+ (aref h 2) c)) (aref h 3) (ldb (byte 32 0) (+ (aref h 3) d))
            (aref h 4) (ldb (byte 32 0) (+ (aref h 4) e)) (aref h 5) (ldb (byte 32 0) (+ (aref h 5) f))
            (aref h 6) (ldb (byte 32 0) (+ (aref h 6) g)) (aref h 7) (ldb (byte 32 0) (+ (aref h 7) hh)))))
  h)

(defun %sha256-stream (stream)
  "SHA-256 of the octets STREAM gives (an octet stream, or a function that
   fills a buffer it is given and answers how many octets it put there, 0 at
   the end), lower-case hex."
  (let ((h (make-array 8 :element-type '(unsigned-byte 32)
                         :initial-contents '(#x6a09e667 #xbb67ae85 #x3c6ef372 #xa54ff53a
                                             #x510e527f #x9b05688c #x1f83d9ab #x5be0cd19)))
        (w (make-array 64 :element-type '(unsigned-byte 32)))
        (block (make-array 64 :element-type '(unsigned-byte 8)))
        (buffer (make-array 65536 :element-type '(unsigned-byte 8)))
        (fill 0) (total 0))
    (declare (type fixnum fill total))
    (loop for n = (if (functionp stream) (funcall stream buffer) (read-sequence buffer stream))
          while (plusp n)
          do (incf total n)
             (loop with i = 0
                   while (< i n)
                   do (let ((take (min (- 64 fill) (- n i))))
                        (replace block buffer :start1 fill :start2 i :end2 (+ i take))
                        (incf fill take) (incf i take)
                        (when (= fill 64) (%compress h block w) (setf fill 0)))))
    ;; the padding: 1 bit, zeros, the bit length in 64 bits
    (setf (aref block fill) #x80)
    (fill block 0 :start (1+ fill))
    (when (> (1+ fill) 56) (%compress h block w) (fill block 0))
    (let ((bits (* 8 total)))
      (dotimes (i 8) (setf (aref block (- 63 i)) (ldb (byte 8 (* 8 i)) bits))))
    (%compress h block w)
    (format nil "~(~{~8,'0x~}~)" (coerce h 'list))))

(defun file-sha256 (path)
  "shasum -a 256 PATH's digest: PATH's SHA-256, 64 lower-case hex digits."
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (%sha256-stream in)))

(defun octets-sha256 (octets)
  "The SHA-256 of OCTETS (a vector of (unsigned-byte 8)), lower-case hex."
  (let ((v (coerce octets '(simple-array (unsigned-byte 8) (*)))) (at 0))
    (%sha256-stream (lambda (buffer)
                      (let ((n (min (length buffer) (- (length v) at))))
                        (replace buffer v :start2 at :end2 (+ at n))
                        (incf at n)
                        n)))))

;;; ── a unified diff applied (patch -s -o OUT BASE DIFF), strictly

(defun %octet-lines (octets)
  "OCTETS split at each LF: (values LINES FINAL-NEWLINE-P), each line an octet
   vector without its LF."
  (let ((lines '()) (start 0) (n (length octets)))
    (loop for i from 0 below n
          when (= (aref octets i) 10)
            do (push (subseq octets start i) lines) (setf start (1+ i)))
    (let ((final (= start n)))
      (unless final (push (subseq octets start) lines))
      (values (nreverse lines) final))))

(defun %parse-hunk-header (line)
  "@@ -A[,B] +C[,D] @@ … as (A B C D), or NIL."
  (let ((s (map 'string #'code-char line)))
    (when (eql 0 (search "@@ -" s))
      (flet ((range (at)
               (multiple-value-bind (start end) (parse-integer s :start at :junk-allowed t)
                 (if (and (< end (length s)) (char= (char s end) #\,))
                     (multiple-value-bind (count end2) (parse-integer s :start (1+ end) :junk-allowed t)
                       (values start count end2))
                     (values start 1 end)))))
        (multiple-value-bind (a b end) (range 4)
          (let ((plus (search "+" s :start2 end)))
            (when (and a b plus)
              (multiple-value-bind (c d) (range (1+ plus))
                (and c d (list a b c d))))))))))

(defun apply-unified-diff (base-octets diff-octets)
  "DIFF-OCTETS (a unified diff of one file, as diff -u writes it) applied to
   BASE-OCTETS, as octets; NIL when a hunk does not apply exactly where its
   header says (patch(1) would search nearby lines and allow fuzz; a diff
   made from this base never needs either). `\\ No newline at end of file'
   is honoured on both sides."
  (multiple-value-bind (base base-final) (%octet-lines base-octets)
    (let ((diff (%octet-lines diff-octets))
          (out '()) (at 0) (final base-final)
          (base (coerce base 'vector)))
      (labels ((head (line) (if (plusp (length line)) (code-char (aref line 0)) #\Nul))
               (body (line) (subseq line 1))
               (fail () (return-from apply-unified-diff nil)))
        ;; skip to the first hunk (the --- and +++ lines)
        (loop while (and diff (not (%parse-hunk-header (first diff)))) do (pop diff))
        ;; an empty diff is the base itself; text with no hunk at all is
        ;; refused (patch: `Only garbage was found')
        (when (zerop (length diff-octets))
          (return-from apply-unified-diff (copy-seq base-octets)))
        (unless diff (fail))
        (loop while diff
              do (destructuring-bind (a b c d) (or (%parse-hunk-header (pop diff)) (fail))
                   (declare (ignore c d))
                   ;; an empty side's start is the line before it
                   (let ((start (if (zerop b) a (1- a))))
                     (when (< start at) (fail))
                     (loop while (< at start) do (if (< at (length base)) (push (aref base at) out) (fail)) (incf at)))
                   (loop while (and diff (not (%parse-hunk-header (first diff))))
                         do (let ((line (pop diff)))
                              (case (head line)
                                (#\Space (unless (and (< at (length base)) (equalp (aref base at) (body line))) (fail))
                                         (push (aref base at) out) (incf at))
                                (#\- (unless (and (< at (length base)) (equalp (aref base at) (body line))) (fail))
                                     (incf at))
                                (#\+ (push (body line) out))
                                (#\\
                                 ;; the line before it had no newline: which side's
                                 ;; it was is the previous diff line's kind
                                 nil)
                                (t (fail)))))))
        ;; the rest of the base
        (loop while (< at (length base)) do (push (aref base at) out) (incf at))
        ;; final newline: a `\' marker after the diff's last + or context
        ;; line takes it away; after a - line, the base's missing newline is
        ;; the one being added
        (let ((markers (%final-newline-markers diff-octets)))
          (cond ((eq markers :new-has-none) (setf final nil))
                ((eq markers :old-had-none) (setf final t))))
        (let* ((lines (nreverse out))
               (size (+ (reduce #'+ lines :key #'length) (max 0 (1- (length lines))) (if (and lines final) 1 0)))
               (v (make-array size :element-type '(unsigned-byte 8)))
               (i 0))
          (loop for (line . more) on lines
                do (replace v line :start1 i) (incf i (length line))
                   (when (or more final) (setf (aref v i) 10) (incf i)))
          v)))))

(defun %final-newline-markers (diff-octets)
  "How the diff's `\\ No newline at end of file' markers leave the end: :NEW-HAS-NONE
   (the new side's last line has none), :OLD-HAD-NONE (only the old side's
   lacked one: the diff adds it), or NIL (no marker: as the base)."
  (let ((lines (%octet-lines diff-octets)) (old nil) (new nil) (previous nil))
    (dolist (line lines)
      (when (and (plusp (length line)) (= (aref line 0) (char-code #\\)) previous)
        (case (code-char (aref previous 0))
          (#\- (setf old t))
          (#\+ (setf new t))
          (#\Space (setf old t new t))))
      (setf previous (and (plusp (length line)) line)))
    (cond (new :new-has-none)
          (old :old-had-none))))
