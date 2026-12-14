;;;; tools/pg-env.lisp — WHICH PostgreSQL a host's oracles talk to
;;;; (afl-tog T4b, 2026-10-22).
;;;;
;;;; Postgres is not always at Postgres.app's path: on the the x86-64 Linux machine gate host it
;;;; is the system PostgreSQL 18 (/usr/lib/postgresql/18/bin, port 5432,
;;;; systemd). Each host MAY carry ~/.config/cl-xml-vocabularies/pg.env, a
;;;; sh file of assignments:
;;;;
;;;;   PG_BIN=…        the server's bin directory (psql, pg_ctl, pg_isready)
;;;;   PG_DATA=…       its data directory (tools/remote-gate.sh's start step)
;;;;   PGHOST, PGPORT  libpq's, passed to psql as given
;;;;   PGUSER, PGDATABASE  likewise, when present
;;;;   LD_LIBRARY_PATH where psql finds its libpq
;;;;
;;;; THE FILE WINS, AND ONLY IT: when pg.env names a PG_BIN, an oracle asks
;;;; that psql and no other — a wrong PG_BIN is a SKIP whose reason names
;;;; the file and the path, never a silent fall back to another server that
;;;; would answer for the wrong host. With no file, the oracle's own fixed
;;;; candidates (Postgres.app, Homebrew, `psql') are tried as before.
;;;;
;;;; ~/.config literally, not $XDG_CONFIG_HOME: a gate run sets
;;;; XDG_CONFIG_HOME to its private registry directory, and the host's
;;;; database is the host's. $AFL_PG_ENV names another file (the
;;;; falsification points it at a wrong PG_BIN).

(defpackage #:pg-env
  (:use #:cl)
  (:export #:*env-file* #:env-file #:settings #:setting #:psql-candidates #:command #:source-note))

(in-package #:pg-env)

(defvar *env-file* nil
  "A pg.env to read instead of the host's — the pins point it at a file
   naming a wrong PG_BIN, and the oracle must then skip, naming it.")

(defun env-file ()
  "The pg.env this process reads: *ENV-FILE*, else $AFL_PG_ENV, else
   ~/.config/cl-xml-vocabularies/pg.env."
  (let ((override (uiop:getenv "AFL_PG_ENV")))
    (cond (*env-file* (pathname *env-file*))
          ((and override (plusp (length override))) (pathname override))
          (t (merge-pathnames ".config/cl-xml-vocabularies/pg.env" (user-homedir-pathname))))))

(defparameter +keys+ '("PG_BIN" "PG_DATA" "PGHOST" "PGPORT" "PGUSER" "PGDATABASE" "LD_LIBRARY_PATH")
  "The assignments read; any other line is ignored.")

(defun %unquote (value)
  (let ((v (string-trim '(#\Space #\Tab) value)))
    (if (and (>= (length v) 2)
             (member (char v 0) '(#\" #\'))
             (char= (char v 0) (char v (1- (length v)))))
        (subseq v 1 (1- (length v)))
        v)))

(defun settings (&optional (file (env-file)))
  "FILE's assignments as an alist (KEY . VALUE) over +KEYS+, or NIL when
   there is no file. `export K=V', quotes and comments are read as sh
   writes them; no expansion is attempted."
  (when (probe-file file)
    (with-open-file (in file :external-format :utf-8)
      (loop for raw = (read-line in nil) while raw
            for line = (string-trim '(#\Space #\Tab #\Return) raw)
            for line* = (if (eql 0 (search "export " line)) (subseq line 7) line)
            for eq = (position #\= line*)
            when (and eq (plusp (length line*)) (char/= (char line* 0) #\#)
                      (member (subseq line* 0 eq) +keys+ :test #'string=))
              collect (cons (subseq line* 0 eq) (%unquote (subseq line* (1+ eq))))))))

(defun setting (key &optional (settings (settings)))
  (let ((v (cdr (assoc key settings :test #'string=))))
    (and v (plusp (length v)) v)))

(defun psql-candidates (fallback &optional (settings (settings)))
  "The psql paths to try: PG_BIN/psql ALONE when pg.env names a PG_BIN,
   else FALLBACK."
  (let ((bin (setting "PG_BIN" settings)))
    (if bin
        (list (concatenate 'string (string-right-trim "/" bin) "/psql"))
        fallback)))

(defun command (args &optional (settings (settings)))
  "ARGS (a program and its arguments) as the command to run: under `env'
   with pg.env's libpq variables and LD_LIBRARY_PATH when it sets any, so
   psql meets the server and the library the file names."
  (let ((assignments (loop for key in '("PGHOST" "PGPORT" "PGUSER" "PGDATABASE" "LD_LIBRARY_PATH")
                           for v = (setting key settings)
                           when v collect (format nil "~a=~a" key v))))
    (if assignments
        (append (list "env") assignments args)
        args)))

(defun source-note (&optional (settings (settings)))
  "Where the psql candidates came from, for a skip's reason: the file and
   its PG_BIN, or NIL when no pg.env names one."
  (let ((bin (setting "PG_BIN" settings)))
    (and bin (format nil "pg.env (~a) PG_BIN=~a" (namestring (env-file)) bin))))
