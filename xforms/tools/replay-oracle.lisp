;;;; xforms/tools/replay-oracle.lisp — a replayed trace judged against the
;;;; FormModel (internal record of 2026-10-26 C4, 2026-10-26; the porting spec's Replay section:
;;;; "running the same trace through another XForms processor (an oracle)
;;;; and comparing the instances and selected cases after each step checks
;;;; the implementation without trusting it").
;;;;
;;;;   (load "xforms/tools/replay-oracle.lisp")
;;;;   (replay-oracle:judge "xforms/data/address.xhtml" "OUT/c4-observations.xml")
;;;;
;;;; OBSERVATIONS is what xforms/tools/android-replay.py saw: each trace
;;;; step, and after each action the screen's xf- nodes (test tags exported as
;;;; resource ids, compose.xsl's xf-KEY-PART). This replays the same steps on
;;;; an in-process FormModel of the form — a value as the user's input, an
;;;; event as DOMActivate on the control (FORM-CONTROLLER-ACTION, the model's
;;;; one door for a target's actions) — and after each action compares:
;;;;   CASE      the case the screen shows (the one whose controls are on
;;;;             it) with the switch's selected case;
;;;;   SHOWN     the controls on the screen with the selected case's relevant
;;;;             ones (a back trigger is the arrow, not a control);
;;;;   VALUES    each field's and output's text with its bound node's string
;;;;             value, read by the engine's XPath over the model;
;;;; and judges every expectation of the trace against both the model and
;;;; the screen. The screen is read by the engine's XPath too.

(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  ;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a
  ;; system loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
  (cl:load (cl:merge-pathnames "../../tools/load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(load-without-reload:load-without-reload "cl-xml-vocabularies-xforms")

(defpackage #:replay-oracle
  (:use #:cl)
  (:local-nicknames (#:xf #:cl-xml-vocabularies-xforms)
                    (#:dom #:cl-xml-vocabularies/dom)
                    (#:ev #:cl-xml-vocabularies/eval))
  (:export #:judge))

(in-package #:replay-oracle)

(defun parse (path)
  (dom:parse-xml (coerce (uiop:read-file-string path :external-format :utf-8) '(simple-array character (*)))))

(defun xp (expr node)
  "EXPR, an XPath, evaluated by the engine with NODE as its context item; a
   list of the items."
  (let ((r (ev:evaluate-xpath expr :environment (ev:make-environment :context-item node))))
    (if (listp r) r (list r))))

(defun xs (expr node)
  "EXPR's value at NODE as one string."
  (format nil "~{~a~}" (mapcar (lambda (i) (if (stringp i) i (dom:string-value i))) (xp expr node))))

(defun control-xpath (control)
  "CONTROL's bound node as an XPath over the model: its IR path
   (INSTANCE#/Q{}root/Q{}child…) as instance('INSTANCE')/child…, or NIL."
  (let ((p (xs "string((path/@p)[1])" control)))
    (when (plusp (length p))
      (let* ((hash (position #\# p))
             (steps (rest (remove "" (uiop:split-string (subseq p (+ hash 2)) :separator "/") :test #'string=))))
        (format nil "instance('~a')~{/~a~}" (subseq p 0 hash)
                (mapcar (lambda (s) (subseq s (1+ (position #\} s)))) steps))))))

(defun selected-case (fm)
  "The top-level switch's selected case's key, as the model's structure
   entries give it."
  (let ((line (find-if (lambda (l) (search " case " l)) (xf:form-structure-lines fm))))
    (and line (subseq line (+ 6 (search " case " line))))))

(defun screen-keys (screen &optional ir)
  "The controls SCREEN shows: the KEY of each xf-KEY-PART node but the top
   bar's back arrow, which carries the case's back trigger's key (appearance
   sr:back in IR) and is navigation, not a control."
  (let ((backs (and ir (xp "//control[presentation[@property = 'appearance'][@value = 'Q{urn:selvedge:rendering}back']]/@key/string()" ir))))
    (sort (set-difference
           (remove-duplicates
            (mapcar (lambda (id) (cl-ppcre:regex-replace "^xf-(.+?)-(field|value|button|segments|label|hint|alert|segment-[0-9]+)$" id "\\1"))
                    (xp "node/@id/string()" screen))
            :test #'string=)
           backs :test #'string=)
          #'string<)))

(defun screen-text (screen key)
  (xs (format nil "string((node[@id = ('xf-~a-field', 'xf-~a-value')]/@text)[1])" key key) screen))

(defun case-controls (ir case)
  (xp (format nil "//switch/case[@key = '~a']/control[not(presentation[@property = 'appearance'][@value = 'Q{urn:selvedge:rendering}back'])]" case) ir))

(defun screen-case (ir screen)
  "The case whose controls SCREEN shows, or a list of the candidates."
  (let* ((keys (screen-keys screen ir))
         (cases (remove-if-not (lambda (c) (some (lambda (k) (member k keys :test #'string=))
                                                 (mapcar (lambda (e) (xs "string(@key)" e)) (case-controls ir c))))
                               (xp "//switch/case/@key/string()" ir))))
    (if (= (length cases) 1) (first cases) cases)))

(defun shown-by-model (fm ir case)
  "The keys of CASE's controls the model makes relevant: a bound control by
   its state, an unbound trigger always."
  (let ((states (xf:control-states fm)))
    (sort (loop for e in (case-controls ir case)
                for key = (xs "string(@key)" e)
                for s = (find key states :key (lambda (s) (getf s :key)) :test #'equal)
                when (if s (getf s :relevant) (null (control-xpath e)))
                  collect key)
          #'string<)))

(defun judge (form-path observations &key (stream *standard-output*))
  "Replay OBSERVATIONS' trace on a FormModel of FORM-PATH and compare after
   each step; (values EXPECTATIONS-HELD EXPECTATIONS FINDINGS)."
  (let* ((form (parse form-path))
         (fm (xf:make-form-model form))
         (ir (xf:compile-form form))
         (doc (parse observations))
         (screen nil) (held 0) (expected 0) (findings '())
         (*print-pretty* nil))
    (flet ((finding (fmt &rest args)
             (let ((f (apply #'format nil fmt args))) (push f findings) (format stream "~&    FINDING ~a~%" f)))
           (value-of (key)
             (let ((control (first (xp (format nil "//control[@key = '~a']" key) ir))))
               (and control (control-xpath control)
                    (xf:form-model-string fm (control-xpath control))))))
      (dolist (step (xp "/replay/step" doc))
        (let ((kind (xs "string(@kind)" step)) (n (xs "string(@n)" step)) (control (xs "string(@control)" step)))
          (cond ((string= kind "value") (xf::form-controller-action fm :set-value control (xs "string(@value)" step)))
                ((string= kind "event") (xf::form-controller-action fm :activate control)))
          (if (string= kind "expect")
              (progn
                (dolist (e (xp "case" step))
                  (incf expected)
                  (let* ((want (xs "string(@case)" e)) (model (selected-case fm)) (shown (screen-case ir screen))
                         (ok (and (equal model want) (equal shown want))))
                    (when ok (incf held))
                    (format stream "~&  step ~a EXPECT case ~a: model ~a, screen ~a — ~:[DIFFERS~;holds~]~%" n want model shown ok)
                    (unless ok (finding "step ~a: case expected ~a, model ~a, screen ~a" n want model shown))))
                (dolist (e (xp "value" step))
                  (incf expected)
                  (let* ((key (xs "string(@control)" e)) (want (xs "string(@text)" e))
                         (model (value-of key)) (shown (screen-text screen key))
                         (ok (and (equal model want) (equal shown want))))
                    (when ok (incf held))
                    (format stream "~&  step ~a EXPECT ~a = ~s: model ~s, screen ~s — ~:[DIFFERS~;holds~]~%" n key want model shown ok)
                    (unless ok (finding "step ~a: ~a expected ~s, model ~s, screen ~s" n key want model shown)))))
              (let* ((s (first (xp "screen" step)))
                     (model-case (selected-case fm)) (shown-case (screen-case ir s))
                     (model-shown (shown-by-model fm ir model-case)) (keys (screen-keys s ir))
                     (differing (loop for k in keys
                                      for m = (value-of k)
                                      for v = (screen-text s k)
                                      when (and m (xp (format nil "node[@id = ('xf-~a-field', 'xf-~a-value')]" k k) s)
                                                (string/= m v))
                                        collect (list k m v))))
                (setf screen s)
                (format stream "~&  step ~a ~a ~a~@[ ~s~] (~a): case model ~a / screen ~a; ~d controls shown~:[, NOT the model's ~s~;~*~]; ~d values compared~:[, differing ~s~;~*~]~%"
                        n kind control (and (string= kind "value") (xs "string(@value)" step)) (xs "string(@how)" step)
                        model-case shown-case (length keys) (equal keys model-shown) model-shown
                        (count-if (lambda (k) (value-of k)) keys) (null differing) differing)
                (unless (equal model-case shown-case)
                  (finding "step ~a: the screen shows case ~a, the model selects ~a" n shown-case model-case))
                (unless (equal keys model-shown)
                  (finding "step ~a: the screen shows ~s, the model's relevant controls are ~s" n keys model-shown))
                (dolist (d differing)
                  (finding "step ~a: ~a shows ~s, the model holds ~s" n (first d) (third d) (second d)))))))
      (format stream "~&  REPLAY: ~d of ~d expectations hold; ~d finding~:p~%" held expected (length findings))
      (values held expected (reverse findings)))))
