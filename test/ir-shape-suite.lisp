;;;; test/ir-shape-suite.lisp — is the declared shape of every IR head
;;;; TRUE of the IR the conformance corpus actually produces?
;;;;
;;;; src/eval/ir-shape.lisp and src/xslt/ir-shapes.lisp declare (HEAD
;;;; MIN MAX STRICT) for every head of both manifests; tools/ir-
;;;; manifest-conformance.lisp holds those tables total. Neither can
;;;; say the rows are RIGHT. The corpus can: every expression the QT3
;;;; driver parses and every stylesheet the XSLT30 driver compiles is
;;;; walked by VALIDATE-IR-TREE in the same pass as the evaluation, and
;;;; the drivers record what it found (*QT3-IR-SHAPE*,
;;;; *XSLT30-IR-SHAPE*). These two suites READ those recordings — no
;;;; second corpus pass, the consing-ceiling shape — and report, per
;;;; corpus:
;;;;
;;;;   PASS  heads the corpus produced that conformed everywhere
;;;;   FAIL  heads with at least one violation (printed, grouped by
;;;;         head and kind, with a count and one example each)
;;;;   SKIP  manifest heads the corpus never produced — a coverage
;;;;         statement, printed by name, never a pass
;;;;
;;;; A violation is a claim about the ROW, not the engine: the row was
;;;; written from the constructors and the corpus is the oracle
;;;; (2026-09-17). Correct the row; if the row is right and the IR is
;;;; wrong, that is a finding worth its own commit — a dotted tail in
;;;; the IR is what broke the streamability walker on 2026-09-16.

(in-package #:cl-xml-vocabularies/test)

(defun %ir-shape-report (recording manifest-heads label)
  "RECORDING is the driver's plist; MANIFEST-HEADS the heads the corpus
   could have produced. Returns (values PASS FAIL SKIP)."
  (let* ((violations (getf recording :violations))
         (heads (remove-duplicates (getf recording :heads)))
         (validated (getf recording :validated))
         (bad-heads (remove-duplicates (mapcar #'first violations)))
         (clean (set-difference heads bad-heads))
         (never (set-difference manifest-heads heads)))
    (format t "~&  ~a ir-shape: ~d trees validated, ~d heads seen, ~d with violations~%"
            label validated (length heads) (length bad-heads))
    ;; The call-head migration's ratchet (2026-09-17): calls still in
    ;; the pre-:call spelling. Advisory until it reaches zero; then it
    ;; becomes a failure and the evaluator's legacy arm goes.
    (format t "~&  ~a ir-shape: legacy-spelled calls ~d~%"
            label (or (getf recording :legacy-calls) 0))
    (when (zerop validated)
      (format t "~&  ~a ir-shape: NOTHING VALIDATED — the driver did not record; this suite has checked nothing~%" label))
    ;; Violations grouped by (head kind), one example each.
    (let ((groups '()))
      (dolist (v violations)
        (destructuring-bind (head kind detail) v
          (let ((cell (assoc (cons head kind) groups :test #'equal)))
            (if cell
                (incf (second cell))
                (push (list (cons head kind) 1 detail) groups)))))
      (dolist (g (sort groups #'> :key #'second))
        (format t "~&  ~a ir-shape: ~(~s~) ~(~a~) x~d — e.g. ~a~%"
                label (car (first g)) (cdr (first g)) (second g) (third g))))
    (when never
      (format t "~&  ~a ir-shape: heads the corpus never produced (~d): ~{~(~s~)~^ ~}~%"
              label (length never) never))
    (values (if (zerop validated) 0 (length clean))
            (if (zerop validated) 1 (length bad-heads))
            (length never))))

(defun run-qt3-ir-shape-conformance ()
  "The QT3 half: the XPath heads, from *QT3-IR-SHAPE*."
  (%ir-shape-report (if (boundp '*qt3-ir-shape*) *qt3-ir-shape* (list :validated 0))
                    (mapcar #'first (symbol-value (find-symbol "+XPATH-IR-HEADS+" "CL-XML-VOCABULARIES/EVAL")))
                    "qt3"))

(defun run-xslt30-ir-shape-conformance ()
  "The XSLT30 half: both vocabularies, from *XSLT30-IR-SHAPE*."
  (%ir-shape-report (if (boundp '*xslt30-ir-shape*) *xslt30-ir-shape* (list :validated 0))
                    (append (mapcar #'first (symbol-value (find-symbol "+XSLT-IR-HEADS+" "CL-XML-VOCABULARIES/XSLT")))
                            (mapcar #'first (symbol-value (find-symbol "+XPATH-IR-HEADS+" "CL-XML-VOCABULARIES/EVAL"))))
                    "xslt30"))
