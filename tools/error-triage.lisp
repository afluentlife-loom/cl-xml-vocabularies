;;;; error-triage.lisp — which pile is this failure in?
;;;;
;;;; WHAT IT CLASSIFIES. Every conformance failure that mentions an
;;;; expected error, sorted by what stood in the way — computed from
;;;; the failure text alone, with no judgement and no reading of
;;;; stylesheets:
;;;;
;;;;   :no-error-raised   the transform succeeded where a code was due
;;;;   :uncoded           we DID detect it; the message carries no code
;;;;   :same-family       another code from the same spec answered
;;;;   :cross-family      a code from a DIFFERENT spec answered
;;;;
;;;; The piles are ordered by what they cost. `:uncoded` is the
;;;; cheapest work in the project — the condition is already detected
;;;; and the fix is a name (one such fix, in the XPath parser, was
;;;; worth 15 cases). `:same-family` is usually a general rule standing
;;;; in front of a specific one, which is precedence or disjointness.
;;;; `:cross-family` is usually a layer boundary — the F&O code where
;;;; the XSLT one is wanted. `:no-error-raised` is real work.
;;;;
;;;; WHAT IT DOES NOT CLASSIFY, said plainly because the distinction
;;;; cost a day to learn: the CAUSE. Phase-ordering errors (a
;;;; circularity whose first symptom is an unbound variable) have no
;;;; textual signal at all, and the sharpest distinction this engine
;;;; has needed — recursion versus circularity — is invisible here.
;;;; This tool sorts; it does not diagnose.
;;;;
;;;; THE DEFAULT POPULATION IS THE POINT.
;;;;
;;;; The first run of this analysis used "the twelve largest sets" and
;;;; reported 52% of failures as error-shaped. Held out on 29 other
;;;; sets it was 31%, and the wrong-code share fell from 16% to 4.6% —
;;;; because the twelve included `error`, which is 579 cases of
;;;; nothing but error codes. The number was measured correctly and
;;;; generalised past the population it measured.
;;;;
;;;; So the default here is a SPREAD, not the biggest sets, and the
;;;; report names any set contributing more than a quarter of the
;;;; failures. A tool that can be read as speaking for the engine
;;;; should say when it is only speaking for one set.

(unless (find-package "CL-XML-VOCABULARIES/TEST")
  (asdf:load-system "cl-xml-vocabularies/test"))

(defpackage #:cl-xml-vocabularies/error-triage
  (:nicknames #:etriage)
  (:use #:cl)
  (:export #:run #:classify #:classify-divergence #:*default-sets*))

(in-package #:cl-xml-vocabularies/error-triage)

(defparameter *default-sets*
  '("error" "number" "match" "mode" "as" "namespace" "function" "key"
    "sequence" "variable" "param" "select" "output" "attribute"
    "apply-templates" "call-template" "copy" "for-each-group"
    "analyze-string" "construct-node" "document" "import" "include"
    "expand-text" "use-when" "static" "tunnel" "position" "accessor")
  "A SPREAD across the suite, not the biggest sets.

   `error` is kept — excluding the set that tests error codes would be
   its own distortion — but it is one of 29 rather than one of 12, and
   RUN reports its share so a reader can discount it.")

(defun sym (name) (find-symbol name "CL-XML-VOCABULARIES/TEST"))

(defun code-in (s)
  "The first spec-code-shaped token in S (four caps, four digits)."
  (when (stringp s)
    (let ((n (length s)))
      (loop for i from 0 below (max 0 (- n 7))
            for tok = (subseq s i (+ i 8))
            when (and (every #'upper-case-p (subseq tok 0 4))
                      (every #'digit-char-p (subseq tok 4 8)))
              return tok))))

(defun classify (description)
  "(values PILE WANTED GOT) for one failure DESCRIPTION.

   PILE is :no-error-raised, :uncoded, :same-family, :cross-family, or
   NIL when the failure is not error-shaped at all."
  (let* ((d (or description ""))
         (p (search "expected error " d))
         (g (search ", got:" d)))
    (cond
      ((null p) (values nil nil nil))
      ((null g) (values :no-error-raised
                        (string-trim " " (subseq d (+ p 15))) nil))
      (t
       (let* ((want (string-trim " " (subseq d (+ p 15) g)))
              (got (code-in (subseq d (+ g 6)))))
         (cond
           ((null got) (values :uncoded want (subseq d (+ g 6))))
           ((and (>= (length want) 4)
                 (string= (subseq want 0 4) (subseq got 0 4)))
            (values :same-family want got))
           (t (values :cross-family want got))))))))

(defun set-failures (set-name)
  "(description …) for every failing case in SET-NAME.

   A PER-CASE handler only. The whole-set HANDLER-CASE this used to
   carry turned any breakage into an empty list, and an empty list is
   indistinguishable here from a clean set — which is exactly what
   happened: the 2026-08-14 slice-navigator migration changed
   PARSE-XML-FILE's return type, this function kept calling
   CXML-STP:DOCUMENT-ELEMENT on it, and RUN reported \"29 sets, 0
   failures\" — a broken instrument reading as a perfect engine. A
   tool that bounds its own coverage has to SAY so (the same
   no-silent-caps rule the survey's skip counts follow), so setup
   failure now propagates and a single case that dies is counted and
   named rather than dropped."
  (let ((parse-catalog (sym "PARSE-CATALOG"))
        (parse-xml-file (sym "PARSE-XML-FILE"))
        (find-children (sym "FIND-CHILDREN"))
        (run-case (sym "RUN-SINGLE-TEST-CASE"))
        (out '()))
    (let* ((entry (or (assoc set-name (funcall parse-catalog) :test #'equal)
                      (error "error-triage: no such test set ~S" set-name)))
           (ts-path (cdr entry))
           (ts-dir (make-pathname :defaults ts-path :name nil :type nil))
           ;; The navigator accessor, not CXML-STP: — the driver's own,
           ;; so this follows the backend wherever it goes next. Named
           ;; in full: this package carries no PLN set (see CLAUDE.md
           ;; on prefix resolution being a property of the READING
           ;; package, not the symbol's home).
           (ts-root (cl-xml-vocabularies/dom:document-element
                      (funcall parse-xml-file ts-path))))
      (dolist (tc (funcall find-children ts-root "test-case") (nreverse out))
        (handler-case
            (multiple-value-bind (r desc)
                (funcall run-case ts-root tc ts-dir :verbose nil)
              (when (eq r :fail) (push (or desc "") out)))
          (error (c)
            ;; A case that DIES is still a failure, and its condition
            ;; text is usually the most triageable thing in the set.
            (push (format nil "case died: ~A" c) out)))))))

(defun classify-divergence (description)
  "(values SHAPE PATH) for a failure whose result tree diverged from
   the exemplar — the OTHER half of the population, and the larger
   one. CLASSIFY above only sees failures that mention an expected
   error code; everything else fell through it into a silent
   remainder that RUN counted in its total and then never mentioned
   (2026-08-21: 637 of 1043).

   The shapes are TREES-EQUAL-P's own divergence vocabulary, read off
   its ten `no` forms rather than invented here, so this classifies
   what the driver actually emits:

     :text            a text node differs (offset included upstream)
     :element-name    expected element X, got Y
     :child-count     expected N children, got M
     :namespace       same name, different namespace URI
     :attr-missing    an expected attribute is absent
     :attr-value      an attribute's value differs
     :attr-count      wrong number of attributes
     :comment / :pi   comment or processing-instruction content
     :node-kind       a node of the wrong KIND entirely

   …and, for failures with no tree path at all, what they actually
   are rather than what they were first assumed to be:

     :xpath-predicate an <assert> XPath predicate evaluated FALSE —
                      the LARGEST group, and NOT a text problem: the
                      diagnosis it wants is the predicate's operand
                      VALUES (\"/out was …\"), not a string diff
     :text-compare    assert-string-value / assert-serialization —
                      genuine text comparison, wants a first-differing
                      index (CL:MISMATCH), which is what TREES-EQUAL-P
                      already does for text NODES
     :regex-assert    serialization-matches, a regex assertion by
                      definition and already the regex engine's job
     :no-path-other   everything else pathless

   PATH is the XPath TREES-EQUAL-P already tracked to the divergence
   — the thing that makes a row actionable, since it names the exact
   subtree to look at. Returns NIL SHAPE when the description is not
   a divergence at all (an error-shaped failure, or a crash)."
  (let ((d (or description "")))
    (unless (search "expected error" d)
      (let* ((at (search "at /" d))
             (colon (and at (position #\: d :start at)))
             (path (and at colon (subseq d (+ at 3) colon))))
        (macrolet ((has (s) `(search ,s d)))
          (let ((shape
                  (cond
                    ((has "text differs at character") :text)
                    ((has "expected element ")         :element-name)
                    ((has " child")                    :child-count)
                    ((has "expected namespace ")       :namespace)
                    ((has ", absent")                  :attr-missing)
                    ((has " attribute")                :attr-count)
                    ;; An @-step in the PATH means the value differed;
                    ;; checked after the count/absent forms, which name
                    ;; "attribute" in the message instead.
                    ((and path (search "/@" path))     :attr-value)
                    ((has "expected comment ")         :comment)
                    ((has "expected PI ")              :pi)
                    ((has "expected <")                :node-kind)
                    ((has "got <")                     :node-kind)
                    ;; --- no tree path at all ---
                    ;; Called :serialisation in the first cut, which
                    ;; was a GUESS and wrong: measured, the pathless
                    ;; population is 52% XPath predicates, 14% text
                    ;; comparison, 35% other. The label mattered
                    ;; because it invited "throw the regex engine at
                    ;; the text diff" at a bucket that is mostly not
                    ;; text. Split by what each one IS:
                    ((has "=> :FALSE")                 :xpath-predicate)
                    ((has "assert-string-value")       :text-compare)
                    ((has "assert-serialization")      :text-compare)
                    ((has "serialization-matches")     :regex-assert)
                    ((null at)                         :no-path-other)
                    (t                                 :other))))
            (values shape path)))))))

(defun spec-line (code &key (width 96))
  "Print the REC's own definition of CODE under a triage row, when
   tools/spec-prose.lisp happens to be loaded. Silent otherwise —
   looked up through FIND-SYMBOL rather than a direct call so this
   file keeps loading with or without it."
  (let ((f (and (find-package "CL-XML-VOCABULARIES/SPEC-PROSE")
                (find-symbol "ERROR-PROSE" "CL-XML-VOCABULARIES/SPEC-PROSE"))))
    ;; CODE-IN, not CODE: the :no-error-raised arm's WANTED is the
    ;; rest of the sentence ("XTTE0570, transform succeeded"), not a
    ;; bare token — the first cut passed it through whole and silently
    ;; matched nothing.
    (when (and f (fboundp f) (code-in code))
      (let ((prose (ignore-errors (funcall f (code-in code)))))
        (when prose
          (format t "        ~A~:[~;…~]~%"
                  (subseq prose 0 (min width (length prose)))
                  (> (length prose) width)))))))

(defun run (&key (sets *default-sets*) (verbose t) (top 12))
  "Classify every failure across SETS — BOTH families.

   Error-shaped failures go to CLASSIFY's four piles; result-tree
   divergences go to CLASSIFY-DIVERGENCE's shapes; whatever matches
   neither is counted and REPORTED as unclassified rather than
   quietly dropped. That last clause is the 2026-08-21 correction:
   this function printed four piles summing to 406 under a headline
   of 1043 failures, and said nothing about the missing 637 — the
   same silence that let a wholly broken SET-FAILURES read as a
   clean engine.

   Returns a plist of counts; prints the piles, the biggest pairs in
   each, and — because this is how the analysis went wrong the first
   time — the share contributed by the largest single set."
  (let ((piles (make-hash-table :test 'eq))
        (shapes (make-hash-table :test 'eq))
        (shape-paths (make-hash-table :test 'eq))
        (unclassified 0)
        (pairs (make-hash-table :test 'equal))
        (per-set (make-hash-table :test 'equal))
        (total 0))
    (dolist (s sets)
      (dolist (d (set-failures s))
        (incf total)
        (incf (gethash s per-set 0))
        (multiple-value-bind (pile want got) (classify d)
          (cond
            (pile
             (incf (gethash pile piles 0))
             (incf (gethash (list pile want
                                  (if (eq pile :uncoded)
                                      (subseq got 0 (min 42 (length got)))
                                      got))
                            pairs 0)))
            (t
             (multiple-value-bind (shape path) (classify-divergence d)
               (cond
                 (shape
                  (incf (gethash shape shapes 0))
                  ;; Keep ONE example path per shape: the shape says
                  ;; what kind of work it is, the path says where to
                  ;; start looking.
                  (unless (gethash shape shape-paths)
                    (setf (gethash shape shape-paths) (or path "—"))))
                 (t (incf unclassified)))))))))
    (when verbose
      (format t "~&~%========================================~%")
      (format t "  Error triage — ~D sets, ~D failures~%" (length sets) total)
      (format t "========================================~%")
      (dolist (pile '(:uncoded :same-family :cross-family :no-error-raised))
        (format t "~&  ~18a ~5D~@[  ~a~]~%" pile (gethash pile piles 0)
                (case pile
                  (:uncoded         "attach a code — cheapest work there is")
                  (:same-family     "precedence, or disjointness")
                  (:cross-family    "usually a layer boundary")
                  (:no-error-raised "real work"))))
      ;; ---- the OTHER family: result trees that diverged ----
      (let ((div (let (a) (maphash (lambda (k v) (push (cons k v) a)) shapes) a)))
        (when div
          (format t "~&~%  ---- result-tree divergences ~
                     (~D; TREES-EQUAL-P already names the exact node) ----~%"
                  (reduce #'+ div :key #'cdr))
          (dolist (e (sort div #'> :key #'cdr))
            ;; PATH already carries its leading slash (it is sliced
            ;; from "at /…"), so no separator is added here.
            (format t "  ~18a ~5D   ~:[e.g. ~a~;~*no tree path~]~%"
                    (car e) (cdr e)
                    (member (car e) '(:xpath-predicate :text-compare
                                      :regex-assert :no-path-other))
                    (gethash (car e) shape-paths "—")))))
      (when (plusp unclassified)
        (format t "~&~%  ~18a ~5D   neither error-shaped nor a tree divergence~%"
                :unclassified unclassified))
      (let* ((by-set (sort (let (a) (maphash (lambda (k v) (push (cons k v) a))
                                             per-set) a)
                           #'> :key #'cdr))
             (biggest (car by-set)))
        (when (and biggest (> (cdr biggest) (* 0.25 total)))
          (format t "~&~%  NOTE: `~a` alone is ~D of ~D failures (~D%). Any~%"
                  (car biggest) (cdr biggest) total
                  (round (* 100 (/ (cdr biggest) total))))
          (format t "  proportion below is mostly a statement about it.~%")))
      (format t "~&~%  ---- biggest rows ----~%")
      (dolist (e (subseq (sort (let (a) (maphash (lambda (k v) (push (cons k v) a))
                                                 pairs) a)
                               #'> :key #'cdr)
                         0 (min top (hash-table-count pairs))))
        (destructuring-bind (pile want got) (car e)
          (format t "  ~4D  ~16a want ~18a ~a~%"
                  (cdr e) pile want (or got ""))
          ;; …and, when tools/spec-prose.lisp is loaded, the REC's own
          ;; sentence for the WANTED code underneath it. A bare
          ;; `want XTDE0930` tells you a pile; the sentence tells you
          ;; what to implement — and that lookup is exactly what the
          ;; 2026-08-21 xsl:namespace run did BY HAND five times in a
          ;; row (0930 → 0920 → 0925 → 0905 + 0910), each time finding
          ;; the next rule sitting unchecked beside the last. Wiring
          ;; it here is that loop made cheap. Optional by design: this
          ;; tool still loads and runs without spec-prose, which keeps
          ;; spec-prose's own no-dependencies promise from becoming a
          ;; dependency of the triage.
          (spec-line want)))
      (unless (find-package "CL-XML-VOCABULARIES/SPEC-PROSE")
        (format t "~&~%  (load \"tools/spec-prose.lisp\" for the REC's own ~
                    sentence under each wanted code)~%")))
    (list :total total
          :uncoded (gethash :uncoded piles 0)
          :same-family (gethash :same-family piles 0)
          :cross-family (gethash :cross-family piles 0)
          :no-error-raised (gethash :no-error-raised piles 0)
          ;; The returned plist ACCOUNTS for every failure now — the
          ;; four piles plus these two sum to :total. A caller can
          ;; assert that, which is the machine-checkable form of "say
          ;; what you did not cover".
          :divergences (let ((n 0)) (maphash (lambda (k v) (declare (ignore k))
                                               (incf n v))
                                             shapes)
                         n)
          :divergence-shapes (let (a) (maphash (lambda (k v) (push (cons k v) a))
                                               shapes)
                               (sort a #'> :key #'cdr))
          :unclassified unclassified)))
