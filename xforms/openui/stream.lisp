;;;; xforms/openui/stream.lisp — the streaming harness: a program fed line
;;;; by line, a form shown after every completed statement, and the two
;;;; properties checked.
;;;;
;;;;   END EQUALS WHOLE   the form after the stream ends is the form compiled
;;;;                      from the whole text at once (OpenUI's own promise,
;;;;                      section 4; the recalculation model's claim A);
;;;;   NOTHING RETRACTED  no control shown in one frame is gone from the next,
;;;;                      and none of its relevant, required, readonly or
;;;;                      validity states changes (the model's claim B,
;;;;                      formal/lean/xforms/XForms/Stream.lean).
;;;;
;;;; THE HOLD (Stream.lean's rule 2, closed through calculates): a statement
;;;; is shown only once everything its PROPERTIES read has arrived — the
;;;; condition of a component ternary, a Modal's open, a Callout's visible,
;;;; the $variable a field binds — followed back through the plain
;;;; statements that compute them. What a calculate or a shown text reads may
;;;; come later (its value may change; Stream.lean allows it). A component a
;;;; statement names that has not arrived is left out, as section 4 rule 5
;;;; says, and appears when it arrives. The owned model arrives whole, before
;;;; the program, so every cone inside it has arrived.

(in-package #:cl-xml-vocabularies-xforms-openui)

(defclass stream-run ()
  ((frames :initform '() :accessor stream-run-frames
           :documentation "One frame per feed that completed a statement:
(:LINE N :SHOWN NAMES :IDS IDS :STATES STATES), in order.")
   (held :initform '() :accessor stream-run-held
         :documentation "(STATEMENT LINE) each time a completed statement was held.")
   (retractions :initform '() :accessor stream-run-retractions
                :documentation "(LINE WHAT), each a shown thing a later frame took back.")
   (final-text :initform nil :accessor stream-run-final-text)
   (whole-text :initform nil :accessor stream-run-whole-text)
   (final-states :initform nil :accessor stream-run-final-states)
   (whole-states :initform nil :accessor stream-run-whole-states)
   (statements-equal :initform nil :accessor stream-run-statements-equal))
  (:documentation "A program streamed through the harness."))

(defun stream-run-end-equals-whole-p (run)
  (and (stream-run-statements-equal run)
       (equal (stream-run-final-text run) (stream-run-whole-text run))
       (equal (stream-run-final-states run) (stream-run-whole-states run))))

(defun property-reads (e table &optional (visit '()))
  "What E's properties read: $names and plain value statements, followed
   back through the plain statements that compute them; not into component
   statements, which are held on their own."
  (let ((out '()))
    (labels ((value-reads (x seen)
               ;; everything a value expression reads, through plain statements
               (cond ((atom x) nil)
                     ((eq (first x) :state) (push (second x) out))
                     ((eq (first x) :ref)
                      (push (second x) out)
                      (let ((s (gethash (second x) table)))
                        (when (and s (eq (statement-kind s) :value)
                                   (not (member (second x) seen :test #'string=))
                                   (not (and (consp (statement-expr s)) (eq (first (statement-expr s)) :call))))
                          (value-reads (statement-expr s) (cons (second x) seen)))))
                     (t (mapc (lambda (y) (value-reads y seen)) (rest x)))))
             (walk (x)
               (when (consp x)
                 (case (first x)
                   (:ternary (value-reads (second x) visit) (walk (third x)) (walk (fourth x)))
                   (:call
                    (let* ((entry (library-entry (second x)))
                           (p (and entry (props-quiet entry (cddr x)))))
                      (when entry
                        (case (second entry)
                          (:modal (value-reads (getf p 'open) visit))
                          (:callout (value-reads (getf p 'visible) visit))
                          ((:input :textarea :select1 :radio :select)
                           (let ((v (getf p 'value)))
                             (when (and (consp v) (eq (first v) :state)) (push (second v) out))))))
                      (mapc #'walk (cddr x))))
                   (:array (mapc #'walk (rest x)))
                   (t nil)))))
      (walk e))
    (remove-duplicates out :test #'string=)))

(defun props-quiet (entry args)
  (loop for n in (third entry) for a in args append (list n a)))

(defun arrived-p (name table model)
  (or (gethash name table)
      (and (char= (char name 0) #\$) (owned-bind model (subseq name 1)))))

(defun frame-of (statements model)
  "The form STATEMENTS make over MODEL, as shown: the body's ids and each
   control's states."
  (let* ((tr (translate-program statements :model model :mode :streaming))
         (doc (translation-document tr)))
    (if (null doc)
        (list :ids '() :states '() :text (translation-text tr))
        (let ((fm (compile-over-model model doc (translation-host-document tr))))
          (list :ids (xp "/*:html/*:body//*[@id]/string(@id)" doc)
                :states (loop for s in (xf:control-states fm)
                              collect (list (getf s :key) (getf s :relevant) (getf s :required)
                                            (getf s :readonly) (xf:validity-name (getf s :validity))))
                :text (translation-text tr))))))

(defun compare-frames (before after line run)
  (dolist (id (getf before :ids))
    (unless (member id (getf after :ids) :test #'equal)
      (push (list line (format nil "control ~a removed" id)) (stream-run-retractions run))))
  (dolist (s (getf before :states))
    (let ((now (assoc (first s) (getf after :states) :test #'equal)))
      (cond ((null now)
             (push (list line (format nil "state of ~a gone" (first s))) (stream-run-retractions run)))
            ((not (equal s now))
             (push (list line (format nil "~a was ~s, now ~s" (first s) (rest s) (rest now)))
                   (stream-run-retractions run)))))))

(defun stream-program (text &key (model (empty-owned-model)) (chunks :lines) (hold t))
  "TEXT fed through a STATEMENT-READER in CHUNKS (:LINES or a list of
   strings) over MODEL: a frame after each feed that completed a statement,
   the held statements, the retractions, and the end compared with the whole.
   HOLD NIL shows every completed statement at once (the counterfactual the
   suite runs to show what the hold prevents)."
  (let ((run (make-instance 'stream-run))
        (reader (make-statement-reader))
        (arrived '()) (previous nil) (line 0))
    (flet ((show ()
             (let* ((table (make-hash-table :test 'equal)))
               (dolist (s arrived) (setf (gethash (statement-name s) table) s))
               (let* ((held (loop for s in arrived
                                  when (and hold (eq (statement-kind s) :value)
                                            (notevery (lambda (r) (arrived-p r table model))
                                                      (property-reads (statement-expr s) table)))
                                    collect s))
                      (shown (set-difference arrived held))
                      (frame (frame-of (remove-if-not (lambda (s) (member s shown)) arrived) model)))
                 (dolist (h held)
                   (unless (find (statement-name h) (stream-run-held run) :key #'first :test #'string=)
                     (push (list (statement-name h) line) (stream-run-held run))))
                 (when previous (compare-frames previous frame line run))
                 (setf previous frame)
                 (push (list* :line line :shown (mapcar #'statement-name shown) frame)
                       (stream-run-frames run))))))
      (dolist (chunk (if (eq chunks :lines)
                         (loop for l in (split-lines text) collect (format nil "~a~%" l))
                         chunks))
        (incf line)
        (multiple-value-bind (new reset) (reader-feed reader chunk)
          (when reset (setf arrived (remove nil (reader-completed reader))))
          (when (or new reset)
            (unless reset (setf arrived (append arrived new)))
            (show))))
      (let ((new (reader-finish reader)))
        (incf line)
        (setf arrived (append arrived new))
        (when new (show))))
    (setf (stream-run-frames run) (nreverse (stream-run-frames run))
          (stream-run-held run) (nreverse (stream-run-held run))
          (stream-run-retractions run) (nreverse (stream-run-retractions run)))
    ;; the end, finished as a final compile, against the whole text compiled at once
    (let* ((whole (read-program text))
           (streamed (remove nil (reader-completed reader)))
           (final (translate-program streamed :model model))
           (all (translate-program whole :model model)))
      (setf (stream-run-statements-equal run)
            (equal (mapcar #'statement-text streamed) (mapcar #'statement-text whole))
            (stream-run-final-text run) (translation-text final)
            (stream-run-whole-text run) (translation-text all))
      (flet ((states (tr)
               (let ((doc (translation-document tr)))
                 (and doc (handler-case
                              (mapcar (lambda (s) (list (getf s :key) (getf s :relevant) (getf s :required)
                                                        (getf s :readonly) (xf:validity-name (getf s :validity))
                                                        (getf s :value)))
                                      (xf:control-states (compile-over-model model doc (translation-host-document tr))))
                            (layer-refused (c) (list :refused (layer-refused-code c))))))))
        (setf (stream-run-final-states run) (states final)
              (stream-run-whole-states run) (states all))))
    run))
