;;;; tools/ir-manifest-conformance.lisp — each declared IR head
;;;; vocabulary must equal the vocabulary its evaluator dispatches on:
;;;; +XPATH-IR-HEADS+ against EVAL-XPATH-IR, and (since 2026-09-17)
;;;; +XSLT-IR-HEADS+ against %EXECUTE-INSTRUCTION.
;;;;
;;;; WHY THIS EXISTS
;;;;
;;;; src/eval/ir-manifest.lisp opens by explaining that the head set
;;;; used to live only as the keys of one CASE, that this is enough
;;;; for an interpreter and not enough for anything else, and that a
;;;; second implementation had already drifted from it unnoticed.
;;;; It then declared the vocabulary — and nothing compared the
;;;; declaration to the CASE it was extracted from.
;;;;
;;;; So it drifted, in the file whose subject is drift. Measured
;;;; 2026-09-01: 67 heads declared, 68 dispatched. `:namespace` (the
;;;; namespace axis) rides the same grouped arm as the other eleven
;;;; axes and had never been listed. Nothing failed, because nothing
;;;; asked.
;;;;
;;;; THE XSLT HALF, 2026-09-17. The XSLT instruction vocabulary had the
;;;; same disease one file over: %EXECUTE-INSTRUCTION dispatched 43
;;;; heads and src/xslt/streamability.lisp carried its OWN hand-written
;;;; list of 45 (the two conditional-content arms extra), held total
;;;; against the §19.8.4 rules at load time but never against the
;;;; executor. They agreed by luck. The list now lives once, in
;;;; src/xslt/ir.lisp as +XSLT-IR-HEADS+ with a KIND per head,
;;;; streamability derives from it, and this file holds it equal to the
;;;; dispatch — the same check, the second vocabulary. The occasion was
;;;; the compiler path (client-delivery-compiler s.7): an emitter walks
;;;; the XSLT IR totally too.
;;;;
;;;; WHY IT MATTERS BEYOND TIDINESS. The manifests' consumers walk the
;;;; IR TOTALLY — the Swift emitter today, the streamability analysis,
;;;; a static-type inference pass if the XPath Static Typing Feature is
;;;; ever built (docs/static-typing-scope.md, risk 3: "the judgment
;;;; must be born closed … every IR head is a door"). A total walk
;;;; generated from a manifest that is one head short is not total; it
;;;; has a silent hole on exactly the input nobody tested. An
;;;; undeclared head is therefore not a documentation gap, it is an
;;;; unenumerated door.
;;;;
;;;; WHAT IT CHECKS. Set equality, both directions, against the
;;;; TOP-LEVEL dispatch only — the `case`/`ecase` forms inside the
;;;; evaluator whose key expression is `(car IR)` / `(car INSTR)`.
;;;; Nested CASEs over node kinds, axis names and the like are
;;;; deliberately NOT collected: an early version of this check walked
;;;; every CASE in the function and reported `:namespace` as undeclared
;;;; for the wrong reason (it is also a node kind), which would have
;;;; been a true finding reached by a false route. For XSLT the
;;;; manifest carries a KIND per head, and the check reads it: every
;;;; kind but :conditional-content-arm MUST be dispatched, and that one
;;;; MUST NOT be (it lives inside :conditional-content) — so a head
;;;; that migrates between the two without its kind following goes red.
;;;;
;;;; Reads the SOURCE rather than the loaded image on purpose: the
;;;; question is what the file says, so a stale FASL cannot make this
;;;; agree with itself.

(defpackage #:ir-manifest-conformance
  (:use #:cl)
  (:export #:check #:check-xslt #:check-escape #:check-shapes))

(in-package #:ir-manifest-conformance)

(defun read-defun (relative-path package-name defun-name)
  "READ the DEFUN named DEFUN-NAME out of RELATIVE-PATH (project-root
   relative), in PACKAGE-NAME. Returns NIL if it cannot be found, which
   the checks report as a failure rather than a pass — a check that
   cannot locate its subject has not verified anything."
  (let ((path (merge-pathnames relative-path
                               (asdf:system-source-directory :cl-xml-vocabularies)))
        (*package* (find-package package-name))
        (*read-eval* nil))
    (with-open-file (s path :if-does-not-exist nil)
      (when s
        (loop for form = (handler-case (read s nil :eof) (error () :skip))
              until (eq form :eof)
              when (and (consp form) (eq (first form) 'defun)
                        (symbolp (second form))
                        (string= (symbol-name (second form)) defun-name))
                return form)))))

(defun dispatched-heads (form key-variable-name)
  "The keyword arms of every (case|ecase (car KEY) …) inside FORM,
   where KEY is the symbol named KEY-VARIABLE-NAME (\"IR\" for the XPath
   evaluator, \"INSTR\" for the XSLT executor). Walks dotted structure
   safely — the XSLT IR carries dotted pairs."
  (let ((keys '()))
    (labels ((ir-key-p (k)
               (and (consp k) (member (car k) '(car first))
                    (consp (cdr k))
                    (symbolp (second k))
                    (string= (symbol-name (second k)) key-variable-name)))
             (walk (x)
               (loop while (consp x)
                     do (let ((y (car x)))
                          (when (consp y)
                            (when (and (member (car y) '(case ecase))
                                       (consp (cdr y))
                                       (ir-key-p (second y)))
                              (dolist (arm (cddr y))
                                (when (consp arm)
                                  (let ((k (car arm)))
                                    (cond ((member k '(t otherwise)))
                                          ((consp k) (dolist (kk k) (when (keywordp kk) (push kk keys))))
                                          ((keywordp k) (push k keys)))))))
                            (walk y)))
                        (setf x (cdr x)))))
      (walk (list form)))
    (remove-duplicates keys)))

(defun manifest-heads (package-name variable-name &key (kind-filter (constantly t)))
  "The heads of the manifest bound to VARIABLE-NAME in PACKAGE-NAME
   whose entry satisfies KIND-FILTER (called with the whole entry).
   NIL when unbound or empty."
  (let* ((pkg (find-package package-name))
         (sym (and pkg (find-symbol variable-name pkg))))
    (when (and sym (boundp sym))
      (loop for entry in (symbol-value sym)
            when (funcall kind-filter entry)
              collect (first entry)))))

(defun compare (label manifest-name file-name defun-name declared dispatched forbidden)
  "The verdict for one vocabulary. DECLARED must equal DISPATCHED;
   FORBIDDEN (heads the manifest says must NOT be top-level arms) must
   be absent from DISPATCHED. Returns (values PASS REPORT)."
  (let ((missing (sort (set-difference declared dispatched) #'string< :key #'symbol-name))
        (extra (sort (set-difference dispatched declared) #'string< :key #'symbol-name))
        (leaked (sort (intersection forbidden dispatched) #'string< :key #'symbol-name)))
    (cond
      ((null declared)
       (values nil (format nil "~A: ~A unbound or empty" label manifest-name)))
      ((null dispatched)
       (values nil (format nil "~A: no (case (car …) …) found in ~A" label defun-name)))
      ((and (null missing) (null extra) (null leaked))
       (values t (format nil "~A: ~D heads, declared = dispatched~@[; ~D held inside their host, not dispatched~]"
                         label (length declared)
                         (and forbidden (length forbidden)))))
      (t
       (values nil
               (format nil "~A: manifest and ~A disagree.~@
                            ~D declared, ~D dispatched.~@
                            DECLARED but NOT dispatched: ~:[none~;~:*~{~A~^ ~}~]~@
                            DISPATCHED but NOT declared: ~:[none~;~:*~{~A~^ ~}~]~@
                            DISPATCHED but declared as held inside a host: ~:[none~;~:*~{~A~^ ~}~]~@
                            A head the evaluator dispatches and the manifest omits is an~@
                            unenumerated door for every total IR walk (Swift emitter, the~@
                            streamability analysis, any inference pass). Declare it in ~A."
                       label defun-name
                       (length declared) (length dispatched)
                       missing extra leaked file-name))))))

(defun check ()
  "The XPath vocabulary: +XPATH-IR-HEADS+ = the arms of EVAL-XPATH-IR.
   Returns (values PASS REPORT). Keeps its name and its suite line
   (`ir-manifest-conformance`) from 2026-09-01, because per-suite names
   are the gate's diffing surface."
  (let ((form (read-defun "src/eval/eval.lisp" "CL-XML-VOCABULARIES/EVAL" "EVAL-XPATH-IR")))
    (if (null form)
        (values nil "ir-manifest-conformance: could not READ DEFUN EVAL-XPATH-IR from src/eval/eval.lisp")
        (compare "ir-manifest-conformance" "+XPATH-IR-HEADS+" "src/eval/ir-manifest.lisp"
                 "EVAL-XPATH-IR"
                 (manifest-heads "CL-XML-VOCABULARIES/EVAL" "+XPATH-IR-HEADS+")
                 (dispatched-heads form "IR")
                 '()))))

(defun check-xslt ()
  "The XSLT vocabulary: +XSLT-IR-HEADS+ (every kind but
   :conditional-content-arm) = the arms of %EXECUTE-INSTRUCTION, and
   the :conditional-content-arm heads absent from them. Returns
   (values PASS REPORT)."
  (let ((form (read-defun "src/xslt/instructions.lisp" "CL-XML-VOCABULARIES/XSLT" "%EXECUTE-INSTRUCTION")))
    (if (null form)
        (values nil "xslt-ir-manifest-conformance: could not READ DEFUN %EXECUTE-INSTRUCTION from src/xslt/instructions.lisp")
        (flet ((arm-p (entry) (eq (second entry) :conditional-content-arm)))
          (compare "xslt-ir-manifest-conformance" "+XSLT-IR-HEADS+" "src/xslt/ir.lisp"
                   "%EXECUTE-INSTRUCTION"
                   (manifest-heads "CL-XML-VOCABULARIES/XSLT" "+XSLT-IR-HEADS+"
                                   :kind-filter (complement #'arm-p))
                   (dispatched-heads form "INSTR")
                   (manifest-heads "CL-XML-VOCABULARIES/XSLT" "+XSLT-IR-HEADS+"
                                   :kind-filter #'arm-p))))))

(defun read-source-forms ()
  "Every top-level form under src/**/*.lisp, each read in the package
   its file's `in-package` names, cold from disk. Forms the reader
   cannot read are skipped. Used by the lazy-chain half of
   CHECK-ESCAPE; the same reader as tools/specials-census.lisp."
  (let ((root (asdf:system-source-directory :cl-xml-vocabularies))
        (out '()))
    (dolist (path (sort (directory (merge-pathnames "src/**/*.lisp" root)) #'string< :key #'namestring))
      (let ((*package* (find-package "CL-USER"))
            (*read-eval* nil))
        (with-open-file (s path :external-format :utf-8)
          (loop for form = (handler-case (read s nil :eof) (error () :skip))
                until (eq form :eof)
                do (when (and (consp form) (eq (car form) 'in-package))
                     (let ((p (find-package (string (second form)))))
                       (when p (setf *package* p))))
                   (unless (eq form :skip) (push form out))))))
    (nreverse out)))

(defun mentions-p (form symbol)
  "Does FORM mention SYMBOL (EQ) anywhere, dotted structure included?"
  (labels ((walk (x)
             (loop while (consp x)
                   do (let ((y (car x)))
                        (when (or (eq y symbol) (and (consp y) (walk y)))
                          (return-from mentions-p t)))
                      (setf x (cdr x)))
             (eq x symbol)))
    (walk (list form))))

(defun check-escape ()
  "The ESCAPE column (2026-09-17). Three claims, all required:
   (1) +XPATH-IR-ESCAPE+ and +XSLT-IR-ESCAPE+ are TOTAL over their
   manifests — same head set, both directions, no duplicate rows — and
   every class is one of +IR-ESCAPE-CLASSES+; (2) the lazy sequence's
   producer chain is CLOSED: reading src/ cold, the only top-level
   forms that mention each producer in +LAZY-SEQUENCE-CHAIN+ are the
   ones it declares (plus the producer's own definition and package
   exports) — a new producer of a lazy value must declare itself;
   (3) a `for` expression under a positional take evaluates to a
   materialized list, never to the lazy carrier — the one lazy door
   does not leak. Returns (values PASS REPORT)."
  (let ((problems '()))
    (flet ((sym (name pkg) (let ((p (find-package pkg))) (and p (find-symbol name p))))
           (val (name pkg) (let* ((p (find-package pkg)) (s (and p (find-symbol name p))))
                             (and s (boundp s) (symbol-value s)))))
      ;; (1) totality of the two escape tables
      (let ((classes (mapcar #'first (val "+IR-ESCAPE-CLASSES+" "CL-XML-VOCABULARIES/EVAL"))))
        (unless classes (push "+IR-ESCAPE-CLASSES+ unbound or empty" problems))
        (loop for (label manifest table pkg)
                in '(("XPath" "+XPATH-IR-HEADS+" "+XPATH-IR-ESCAPE+" "CL-XML-VOCABULARIES/EVAL")
                     ("XSLT"  "+XSLT-IR-HEADS+"  "+XSLT-IR-ESCAPE+"  "CL-XML-VOCABULARIES/XSLT"))
              do (let* ((heads (mapcar #'first (val manifest pkg)))
                        (rows (val table pkg))
                        (table-heads (mapcar #'car rows))
                        (missing (set-difference heads table-heads))
                        (extra (set-difference table-heads heads))
                        (dups (loop for (h . rest) on table-heads when (member h rest) collect h))
                        (bad (loop for (h . c) in rows unless (member c classes) collect (list h c))))
                   (cond ((null rows) (push (format nil "~a: ~a unbound or empty" label table) problems))
                         (t (when missing (push (format nil "~a: heads with NO escape class: ~{~s~^ ~}" label missing) problems))
                            (when extra (push (format nil "~a: escape rows for heads NOT in ~a: ~{~s~^ ~}" label manifest extra) problems))
                            (when dups (push (format nil "~a: duplicate escape rows: ~{~s~^ ~}" label dups) problems))
                            (when bad (push (format nil "~a: rows with an unknown class: ~{~s~^ ~}" label bad) problems)))))))
      ;; (2) the lazy producer chain, from the SOURCE
      (let ((chain (val "+LAZY-SEQUENCE-CHAIN+" "CL-XML-VOCABULARIES/EVAL")))
        (if (null chain)
            (push "+LAZY-SEQUENCE-CHAIN+ unbound or empty" problems)
            (let ((forms (read-source-forms)))
              (loop for (producer pkg . allowed) in chain
                    do (let ((symbol (sym producer pkg)))
                         (if (null symbol)
                             (push (format nil "lazy chain: ~a::~a does not exist" pkg producer) problems)
                             (let* ((mentioners
                                      (remove-duplicates
                                       (loop for form in forms
                                             when (and (consp form) (mentions-p form symbol)
                                                       (not (eq (car form) 'defpackage))
                                                       (not (and (consp (cdr form)) (symbolp (second form))
                                                                 (string= (symbol-name (second form)) producer))))
                                               collect (if (and (consp (cdr form)) (symbolp (second form)))
                                                           (symbol-name (second form))
                                                           (symbol-name (car form))))
                                       :test #'string=))
                                    (undeclared (set-difference mentioners allowed :test #'string=))
                                    (stale (set-difference allowed mentioners :test #'string=)))
                               (when undeclared
                                 (push (format nil "lazy chain: ~a is mentioned by UNDECLARED forms ~{~a~^ ~} — a new producer or consumer of the lazy carrier; declare it in +LAZY-SEQUENCE-CHAIN+ or route it through EVAL-FOR-TAKE" producer undeclared) problems))
                               (when stale
                                 (push (format nil "lazy chain: ~a declares mentioners that no longer mention it: ~{~a~^ ~}" producer stale) problems)))))))))
      ;; (3) the lazy door does not leak a lazy value
      (let ((evaluate (sym "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL"))
            (lazy-p (sym "XPATH-LAZY-SEQ-P" "CL-XML-VOCABULARIES/SEQUENCES"))
            (materialize (sym "MATERIALIZE" "CL-XML-VOCABULARIES/SEQUENCES")))
        (if (not (and evaluate lazy-p materialize (fboundp evaluate) (fboundp lazy-p) (fboundp materialize)))
            (push "lazy door: EVALUATE-XPATH / XPATH-LAZY-SEQ-P / MATERIALIZE unavailable — cell not run" problems)
            (dolist (expr '("(for $i in 1 to 100000 return $i * 2)[3]"
                            "head(for $i in 1 to 100000 return $i)"
                            "subsequence(for $i in 1 to 100000 return $i, 5, 2)"))
              (handler-case
                  (let ((result (funcall evaluate expr)))
                    (when (funcall lazy-p result)
                      (push (format nil "lazy door: ~a evaluated to the lazy carrier itself" expr) problems))
                    (let ((items (funcall materialize result)))
                      (when (some (lambda (i) (funcall lazy-p i)) items)
                        (push (format nil "lazy door: ~a contains a lazy item" expr) problems))
                      (when (zerop (length items))
                        (push (format nil "lazy door: ~a evaluated to the empty sequence" expr) problems))))
                (error (c)
                  (push (format nil "lazy door: ~a signalled ~a" expr (type-of c)) problems)))))))
    (if problems
        (values nil (format nil "escape-doors: ~{~a~^~%  ~}" (reverse problems)))
        (values t (format nil "escape-doors: both escape tables total (~d + ~d heads), lazy chain closed, lazy door returns lists"
                          (length (symbol-value (find-symbol "+XPATH-IR-ESCAPE+" "CL-XML-VOCABULARIES/EVAL")))
                          (length (symbol-value (find-symbol "+XSLT-IR-ESCAPE+" "CL-XML-VOCABULARIES/XSLT"))))))))

(defun check-shapes ()
  "The SHAPE column (2026-09-17, step 0 of the Rust arc): +XPATH-IR-SHAPES+
   and +XSLT-IR-SHAPES+ are total over their manifests — same head
   set, both directions, no duplicate rows, every row well-formed
   (MIN an integer, MAX an integer ≥ MIN or :REST, STRICT positions
   within MAX) — and no XSLT operand form reuses a head name of either
   manifest (the walk would take it for an instruction). Returns
   (values PASS REPORT). Whether the shapes are TRUE is the corpus's
   verdict (the drivers record it; the gate's ir-shape-conformance
   suites read it); this check is only that the column is complete."
  (let ((problems '()))
    (flet ((val (name pkg) (let* ((p (find-package pkg)) (s (and p (find-symbol name p))))
                             (and s (boundp s) (symbol-value s)))))
      (loop for (label manifest table pkg)
              in '(("XPath" "+XPATH-IR-HEADS+" "+XPATH-IR-SHAPES+" "CL-XML-VOCABULARIES/EVAL")
                   ("XSLT"  "+XSLT-IR-HEADS+"  "+XSLT-IR-SHAPES+"  "CL-XML-VOCABULARIES/XSLT"))
            do (let* ((heads (mapcar #'first (val manifest pkg)))
                      (rows (val table pkg))
                      (table-heads (mapcar #'first rows))
                      (missing (set-difference heads table-heads))
                      (extra (set-difference table-heads heads))
                      (dups (loop for (h . rest) on table-heads when (member h rest) collect h)))
                 (cond ((null rows) (push (format nil "~a: ~a unbound or empty" label table) problems))
                       (t (when missing (push (format nil "~a: heads with NO shape row: ~{~s~^ ~}" label missing) problems))
                          (when extra (push (format nil "~a: shape rows for heads NOT in ~a: ~{~s~^ ~}" label manifest extra) problems))
                          (when dups (push (format nil "~a: duplicate shape rows: ~{~s~^ ~}" label dups) problems))
                          (dolist (row rows)
                            (destructuring-bind (head &optional min max strict) row
                              (unless (and (integerp min) (>= min 0)
                                           (or (eq max :rest) (and (integerp max) (>= max min)))
                                           (listp strict)
                                           (every (lambda (s)
                                                    (let ((pos (if (consp s) (first s) s)))
                                                      (or (eq pos :rest-ir)
                                                          ;; (:rest-ir-from N): every operand from N on
                                                          (and (eq pos :rest-ir-from) (consp s)
                                                               (integerp (second s)) (>= (second s) 1))
                                                          (and (integerp pos) (>= pos 1)
                                                               (or (eq max :rest) (<= pos max))))))
                                                  strict))
                                (push (format nil "~a: malformed row ~s" label row) problems))))))))
      ;; Operand forms must not collide with either manifest.
      (let* ((forms (mapcar #'first (val "+XSLT-OPERAND-FORMS+" "CL-XML-VOCABULARIES/XSLT")))
             (xslt-heads (mapcar #'first (val "+XSLT-IR-HEADS+" "CL-XML-VOCABULARIES/XSLT")))
             (xpath-heads (mapcar #'first (val "+XPATH-IR-HEADS+" "CL-XML-VOCABULARIES/EVAL")))
             (clash (intersection forms (append xslt-heads xpath-heads))))
        (when (null forms) (push "+XSLT-OPERAND-FORMS+ unbound or empty" problems))
        (when clash (push (format nil "operand forms that reuse a manifest head: ~{~s~^ ~}" clash) problems))))
    (if problems
        (values nil (format nil "ir-shapes: ~{~a~^~%  ~}" (reverse problems)))
        (values t (format nil "ir-shapes: both shape tables total (~d + ~d rows), ~d operand forms, none colliding"
                          (length (symbol-value (find-symbol "+XPATH-IR-SHAPES+" "CL-XML-VOCABULARIES/EVAL")))
                          (length (symbol-value (find-symbol "+XSLT-IR-SHAPES+" "CL-XML-VOCABULARIES/XSLT")))
                          (length (symbol-value (find-symbol "+XSLT-OPERAND-FORMS+" "CL-XML-VOCABULARIES/XSLT"))))))))
