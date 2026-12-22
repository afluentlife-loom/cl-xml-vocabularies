;;;; tools/tz-pack.lisp — the time-zone PACK (internal record of 2026-12-16; David, 2026-12-16: "a
;;;; pinned compiled tz pack"): the pinned IANA tzdata release (data/corpora.sexp
;;;; :TZDATA, already digest-checked in the corpus cache — nothing fetched)
;;;; compiled by zic into a directory of TZif files, tzdata-RELEASE/, with
;;;; +VERSION (the release, which the engine reports) and PACK (a manifest: the
;;;; release, the source commit and digest, the compiler, its options, the file
;;;; count and the tree's own SHA-256). data/tz-pack.sexp pins that digest.
;;;; The engine reads the installed pack as its :PACK source
;;;; (src/eval/tz.lisp, *TIMEZONE-PACK-DIRECTORY*) — on Windows, which has no
;;;; zoneinfo, the source that answers.
;;;;
;;;; Provisioning, outside the gate (data/harness-platform.sexp): zic is a
;;;; program, run where it exists (any POSIX host with tzcode); the pack it
;;;; writes is plain files, copied to the host that reads it.
;;;;
;;;;   (load "tools/tz-pack.lisp")
;;;;   (tz-pack:build "OUT/")        ; OUT/tzdata-RELEASE/ written; its manifest
;;;;   (tz-pack:verify "OUT/tzdata-RELEASE/")  ; the tree against data/tz-pack.sexp

(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  ;; the corpus cache and the harness's helpers, through LOAD-WITHOUT-RELOAD
  ;; (a system loaded, none reloaded; internal record of 2026-11-28, decision of 2026-11-28)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp" #.(cl:or cl:*compile-file-truename* cl:*load-truename*)))
  (cl:funcall (cl:find-symbol "LOAD-WITHOUT-RELOAD" "LOAD-WITHOUT-RELOAD") "cl-xml-vocabularies/corpora")
  (cl:funcall (cl:find-symbol "LOAD-WITHOUT-RELOAD" "LOAD-WITHOUT-RELOAD") "cl-xml-vocabularies/harness-os"))

(defpackage #:tz-pack
  (:use #:cl)
  (:export #:build #:verify #:tree-digest #:+zone-sources+))

(in-package #:tz-pack)

(defparameter +zone-sources+
  '("africa" "antarctica" "asia" "australasia" "etcetera" "europe"
    "factory" "northamerica" "southamerica" "backward")
  "The tz source files compiled, in the order tzcode's Makefile names its
   PRIMARY_YDATA, YDATA and NDATA: every zone and link a system zoneinfo
   holds (`backward' its old names), none of backzone's pre-1970 variants.")

(defun %tzdata-entry ()
  "data/corpora.sexp's :TZDATA entry."
  (find :tzdata (corpus-cache:manifest) :key (lambda (e) (getf e :name))))

(defun tree-digest (directory)
  "DIRECTORY's own digest: the SHA-256 of one line per regular file below it,
   `RELATIVE-PATH SHA-256', the paths `/'-separated and sorted — so the same
   files give the same digest on any host — and the count of files."
  (let* ((root (truename (uiop:ensure-directory-pathname directory)))
         (lines '()))
    (uiop:collect-sub*directories
     root t t
     (lambda (dir)
       (dolist (f (uiop:directory-files dir))
         (push (format nil "~a ~a"
                       (substitute #\/ #\\ (enough-namestring (truename f) root))
                       (harness-os:file-sha256 f))
               lines))))
    (setf lines (sort lines #'string<))
    (values (harness-os:octets-sha256
             (sb-ext:string-to-octets (format nil "~{~a~%~}" lines) :external-format :utf-8))
            (length lines))))

(defun %zic (zic source out)
  "Run ZIC (`fat' TZif: every transition written out, as a system zoneinfo
   holds them, so no reader needs the footer's rule to answer a date the
   tables cover) over SOURCE's +ZONE-SOURCES+, into OUT. Its version line."
  (uiop:run-program (list* zic "-b" "fat" "-d" (uiop:native-namestring out)
                           (mapcar (lambda (f) (uiop:native-namestring (merge-pathnames f source)))
                                   +zone-sources+))
                    :output t :error-output t)
  (string-trim '(#\Newline #\Return)
               (uiop:run-program (list zic "--version") :output :string)))

(defun build (into &key (zic (or (harness-os:find-program "zic") "/usr/sbin/zic")))
  "Compile the pinned tzdata release into INTO/tzdata-RELEASE/ (replacing
   one there), write its +VERSION and PACK, and answer PACK's plist. The
   source is the corpus cache's, filled and digest-checked by tools/corpus.sh;
   refused when it is not filled — nothing is fetched here."
  (let* ((entry (%tzdata-entry))
         (release (getf entry :release))
         (source (or (corpus-cache:cached-root :tzdata)
                     (error "tz-pack: the pinned tzdata ~a is not in the corpus cache (tools/corpus.sh fill tzdata)"
                            release)))
         (out (merge-pathnames (format nil "tzdata-~a/" release) (uiop:ensure-directory-pathname into))))
    (when (uiop:directory-exists-p out) (harness-os:delete-tree out))
    (ensure-directories-exist out)
    (let ((compiler (%zic zic source out)))
      (with-open-file (o (merge-pathnames "+VERSION" out) :direction :output)
        (write-line release o))
      (multiple-value-bind (digest files) (tree-digest out)
        (let ((pack (list :release release :source-commit (getf entry :commit)
                          :source-digest (getf entry :digest) :sources +zone-sources+
                          :compiler compiler :options '("-b" "fat")
                          :files files :digest digest)))
          ;; PACK is written after the digest, so the digest is of the
          ;; compiled files and +VERSION, never of the manifest naming it
          (with-open-file (o (merge-pathnames "PACK" out) :direction :output)
            (let ((*print-case* :downcase)) (write pack :stream o) (terpri o)))
          pack)))))

(defun verify (pack-directory)
  "PACK-DIRECTORY (an installed tzdata-RELEASE/) against data/tz-pack.sexp's
   pin: its release, file count and tree digest (TREE-DIGEST, PACK itself
   left out). (values T NIL) when all agree, else (values NIL MISMATCHES)."
  (let* ((pin (with-open-file (in (merge-pathnames "data/tz-pack.sexp"
                                                   (asdf:system-source-directory :cl-xml-vocabularies)))
                (let ((*read-eval* nil)) (read in))))
         (dir (uiop:ensure-directory-pathname pack-directory))
         (pack-file (merge-pathnames "PACK" dir))
         (scratch (uiop:ensure-directory-pathname
                   (merge-pathnames (format nil "tz-pack-verify-~d/" (random 1000000000 (make-random-state t)))
                                    (uiop:temporary-directory)))))
    ;; the digest is of the tree without PACK: copy it aside, PACK left out
    (unwind-protect
         (progn
           (harness-os:copy-tree dir scratch)
           (harness-os:delete-path (merge-pathnames "PACK" scratch))
           (multiple-value-bind (digest files) (tree-digest scratch)
             (let ((problems
                     (remove nil
                             (list (and (not (probe-file pack-file)) "no PACK manifest")
                                   (and (string/= (getf pin :release)
                                                  (string-trim '(#\Newline #\Return)
                                                               (uiop:read-file-string (merge-pathnames "+VERSION" dir))))
                                        "+VERSION is not the pinned release")
                                   (and (/= files (getf pin :files))
                                        (format nil "~d files, pinned ~d" files (getf pin :files)))
                                   (and (string/= digest (getf pin :digest))
                                        (format nil "digest ~a, pinned ~a" digest (getf pin :digest)))))))
               (values (null problems) problems))))
      (harness-os:delete-tree scratch))))
