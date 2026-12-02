;;;; abstraction-ledger.lisp — read/track the abstraction status ledger.
;;;;
;;;; Tracks an abstraction's status AS IT GAINS EXPERIENCE. The ledger
;;;; (docs/abstraction-ledger.sexp) records the JUDGMENTS — introduced /
;;;; promoted / established / demoted, with the site count and status at
;;;; each — that a live grep can't recover. `report` composes that
;;;; authored history with the DERIVED present (a live site scan) into a
;;;; trend, so an early/provisional promotion stays accountable: you can
;;;; see whether it actually gained the sites that justify it.

(defpackage #:abstraction-ledger
  (:nicknames #:aledger)
  (:use #:cl)
  (:export #:*ledger-file* #:load-ledger #:history #:live-sites #:record #:report))

(in-package #:abstraction-ledger)

(defvar *ledger-file* nil "Override; else docs/abstraction-ledger.sexp in the project.")

(defun %root () (asdf:system-source-directory :cl-xml-vocabularies))
(defun ledger-file ()
  (or *ledger-file* (merge-pathnames "docs/abstraction-ledger.sexp" (%root))))

(defun load-ledger ()
  "All events, in file (chronological) order."
  (with-open-file (s (ledger-file) :if-does-not-exist nil)
    (when s
      (let ((*read-eval* nil))
        (loop for e = (read s nil :eof) until (eq e :eof) collect e)))))

(defun history (name)
  "Events for NAME, chronological."
  (remove name (load-ledger) :key (lambda (e) (getf e :name))
          :test (complement #'string=)))

(defun record (&key name (kind 'macro) date event sites status note)
  "Append a status event to the ledger. DATE like \"2026-07-09\"
   (the image can't read the clock; pass it in)."
  (let ((entry (list :name name :kind kind :date date :event event
                     :sites sites :status status :note note)))
    (with-open-file (s (ledger-file) :direction :output
                                     :if-exists :append :if-does-not-exist :create)
      (format s "~%~S~%" entry))
    entry))

(defun %source-files ()
  (append (directory (merge-pathnames "src/**/*.lisp" (%root)))
          (directory (merge-pathnames "tools/**/*.lisp" (%root)))))

(defun live-sites (name)
  "Best-effort live call-site count of NAME across src/ and tools/,
   excluding its own defining forms. Textual scan — macros aren't cg
   nodes, so this is the logged grep-fallback."
  (let ((call1 (format nil "(~A" name))    ; unqualified call:   (name …
        (call2 (format nil ":~A" name))    ; package-qualified:  (ic:name …
        (def1 (format nil "(defmacro ~A" name))
        (def2 (format nil "(defun ~A" name))
        (expo (format nil "#:~A" name))    ; defpackage :export line
        (n 0))
    (dolist (f (%source-files) n)
      (with-open-file (s f :if-does-not-exist nil)
        (when s
          (loop for line = (read-line s nil :eof) until (eq line :eof)
                for trimmed = (string-left-trim '(#\Space #\Tab) line)
                do (when (and (plusp (length trimmed))
                              (char/= (char trimmed 0) #\;)   ; skip comment lines
                              (or (search call1 line) (search call2 line))
                              (not (search def1 line))
                              (not (search def2 line))
                              (not (search expo line)))
                     (incf n))))))))

(defun report (name &optional (stream *standard-output*))
  "Print NAME's status trajectory: authored history + live site count +
   the trend between them. Flags a provisional abstraction that hasn't
   grown."
  (let ((hist (history name))
        (live (ignore-errors (live-sites name))))
    (format stream "~&== abstraction: ~A ==~%" name)
    (if hist
        (dolist (e hist)
          (format stream "  ~A  ~(~A~) → ~(~A~) · ~A site(s)~%"
                  (getf e :date) (getf e :event) (getf e :status) (getf e :sites)))
        (format stream "  (no ledger entries)~%"))
    (when live
      (let* ((last (car (last hist)))
             (recorded (and last (getf last :sites)))
             (trend (cond ((null recorded) "?")
                          ((> live recorded) "GAINING")
                          ((< live recorded) "SHRINKING")
                          (t "stable"))))
        (format stream "  live: ~D site(s) vs ~A recorded → ~A~%" live recorded trend)
        ;; status is a bare symbol read in the caller's package — compare by
        ;; name, not eq, so it works regardless of *package*.
        (when (and last (string-equal (getf last :status) "provisional") (<= (or live 0) 1))
          (format stream "  [!] still PROVISIONAL at ~D site — gain a 2nd or inline back.~%"
                  live))))
    (values hist live)))
