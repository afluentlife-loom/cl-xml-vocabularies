;;;; tools/literate/scratch-pad.lisp — an AI session's SHORT-TERM MEMORY: a
;;;; literate function document held as a DOM in the image.  PILOT
;;;; (play/lit-experiments, 2026-10-03).
;;;;
;;;; A pad is not a source file and not history.  It lives in *PADS*, keyed by
;;;; session id, and every operation is DOM -> DOM (a transform with
;;;; :build-tree t): RUN evaluates its cells and records the results, NOTE adds
;;;; a finding, PROJECTED says where a finding went.  Nothing touches disk
;;;; until SAVE, which writes scratch/<session>.xhtml — gitignored, there only
;;;; so a pad survives an image restart.  OPEN-PAD reads it back.
;;;;
;;;; What a pad holds reaches anything durable only by PROJECTION: REENTRY is
;;;; the projection for the AI coming back to it; a finding is projected to a
;;;; narrative or a test by whoever writes it there, and PROJECTED records
;;;; that.  DISCARD refuses while a finding is UNPROJECTED.  A pad is never a
;;;; tangle input: tangle.xsl and LIT-EXPERIMENTS:ASSEMBLE refuse it (LIT0001).

(defpackage #:scratch-pad
  (:use #:cl)
  (:export #:open-pad #:pad #:variant #:run #:note #:projected #:unprojected
           #:reentry #:save #:discard #:pads))

(in-package #:scratch-pad)

(defvar *here*
  (make-pathname :name nil :type nil :defaults #.(or *compile-file-truename* *load-truename*)))

(defvar *pads* (make-hash-table :test 'equal)
  "Session id -> the pad's DOM. The image holds the pad; the file is a backup.")

(defun %scratch-dir ()
  "<checkout>/scratch/ — two levels above tools/literate/."
  (merge-pathnames "scratch/" (uiop:pathname-parent-directory-pathname
                               (uiop:pathname-parent-directory-pathname *here*))))

(defun %path (session)
  (merge-pathnames (format nil "~a.xhtml" session) (%scratch-dir)))

(defun pads () (loop for k being the hash-keys of *pads* collect k))

(defun open-pad (session &key seed)
  "The pad for SESSION: the live one if the image holds it, else the one SAVE
   left in scratch/, else a new one from SEED (a function document's path),
   stamped data-scratch=SESSION so no tangle will take it."
  (or (gethash session *pads*)
      (setf (gethash session *pads*)
            (let ((saved (%path session)))
              (cond ((probe-file saved) (lit-experiments::%node saved))
                    (seed (lit-experiments::%transform "pad-ops.xsl" (lit-experiments::%node seed)
                                                       "op" "stamp" "session" session))
                    (t (error "No pad for ~a in the image or in ~a, and no :SEED." session saved)))))))

(defun pad (session)
  (or (gethash session *pads*) (error "No open pad for ~a." session)))

(defun %update (session fn)
  (setf (gethash session *pads*) (funcall fn (pad session))))

(defun variant (session id code)
  "Set variant ID's code to CODE, adding the variant if the pad has none by
   that id. Its recorded results go STALE until the next RUN."
  (%update session (lambda (d) (lit-experiments::%transform "pad-ops.xsl" d "op" "set-variant" "id" id "text" code)))
  id)

(defun run (session)
  "Every cell against every variant, recorded into the pad. Returns REENTRY."
  (%update session (lambda (d) (lit-experiments:record d (lit-experiments:run d))))
  (reentry session))

(defun note (session id text)
  "Add finding ID to the pad — UNPROJECTED until PROJECTED says where it went."
  (%update session (lambda (d) (lit-experiments::%transform "pad-ops.xsl" d "op" "add-finding" "id" id "text" text)))
  id)

(defun projected (session id to)
  "Record that finding ID now lives in TO (a narrative entry, a test, a commit)."
  (%update session (lambda (d) (lit-experiments::%transform "pad-ops.xsl" d "op" "mark-projected" "id" id "to" to)))
  id)

(defun unprojected (session)
  (lit-experiments::%xpath (pad session) "//h:section[@class='finding'][not(@data-projected-to)]/@id/string()"))

(defun reentry (session)
  "The pad projected for an AI re-entering it: live variants, failures, stale
   results, findings and whether each has gone anywhere durable."
  (let ((d (pad session)))
    (cl-xml-vocabularies/xslt:transform-to-string
     (lit-experiments::%doc (lit-experiments::%slurp (merge-pathnames "experiments/reentry.xsl" *here*)))
     d
     :parameters (list (cons "digests" (format nil "~{~a~^ ~}"
                                               (loop for (v . code) in (lit-experiments:variants d)
                                                     collect (format nil "~a=~a" v (lit-experiments::digest code)))))))))

(defun save (session)
  "Write the pad to scratch/SESSION.xhtml (gitignored) and return the path."
  (let ((p (%path session)))
    (ensure-directories-exist p)
    (lit-experiments::%spit p (cl-xml-vocabularies/xslt:transform-to-string
                               (lit-experiments::%doc (lit-experiments::%slurp (merge-pathnames "experiments/pad-ops.xsl" *here*)))
                               (pad session)))))

(defun discard (session &key force)
  "Drop the pad from the image and delete its saved file. Refuses while a
   finding is unprojected, naming them, unless FORCE."
  (let ((open (unprojected session)))
    (when (and open (not force))
      (error "Pad ~a holds unprojected findings ~{~a~^, ~}: project them or pass :FORCE T." session open))
    (remhash session *pads*)
    (let ((p (probe-file (%path session)))) (when p (delete-file p)))
    session))
