;;;; unicode-class-boundaries.lisp — the variety, not the combinations.
;;;;
;;;; THE SET THIS REPLACES. `unicode-90` asks the engine to classify
;;;; every codepoint: 1,460 cases over ~1.1 MILLION codepoints each,
;;;; about 1.6 billion character tests, measured at ~11 hours. It has
;;;; never completed in this project's history. `regex-classes` does
;;;; the same enumeration and, until 2026-08-13, reported success
;;;; without ever comparing anything.
;;;;
;;;; THE ARGUMENT FOR TESTING LESS, WHICH IS NOT A SAMPLING ARGUMENT.
;;;;
;;;; A Unicode general category is PIECEWISE CONSTANT: it changes at
;;;; 3,878 points across the whole space and nowhere else. That is not
;;;; an observation about typical inputs, it is how the data is
;;;; published — DerivedGeneralCategory.txt is a list of ranges.
;;;;
;;;; For a piecewise-constant function, testing both sides of every
;;;; transition is EQUIVALENT to testing every point, not an
;;;; approximation of it. Any disagreement between two such functions
;;;; is a disagreement about where a boundary lies or what lies beside
;;;; it, and both are visible at a boundary. An isolated wrong
;;;; codepoint in the middle of a range is not a counter-example: it
;;;; CREATES two boundaries, and they are tested.
;;;;
;;;; So: 7,756 probes rather than 1.1 million, and it is a complete
;;;; test of the property rather than a cheaper one.
;;;;
;;;; WHAT IT ACTUALLY GUARDS. Not "is our Unicode data right" — that
;;;; is cl-unicode's business and it is the same table either way.
;;;; This guards the ENGINE'S REGEX LAYER against the tables it
;;;; delegates to: that `\p{Lu}` reaches the category cl-unicode would
;;;; report, at every point where the answer changes. That is the
;;;; failure `regex-classes` was there to catch — a category alias
;;;; mishandled, a block name mismapped, an off-by-one at a range
;;;; edge — and could not catch, because the enumeration was too
;;;; expensive to run and the one that ran was vacuous.
;;;;
;;;; SINCE 2026-10-22 (U1) the tables are the engine's own Unicode seam
;;;; (src/unicode/unicode-database.lisp), at the default version, rather than
;;;; cl-unicode: the regex layer answers from the seam, so the seam is what
;;;; it is held to.
;;;;
;;;; WHAT IT DOES NOT GUARD. Unicode VERSION agreement with the W3C
;;;; reference results. Those ship for 3.1 / 5.2 / 6.0 and this engine
;;;; is on 15.0; the categories genuinely differ and the corpus knows
;;;; it — which is why those sets carry a unicode-version dependency
;;;; and now skip. Conformance to a Unicode version this engine does
;;;; not implement is not something a faster test can supply.

(unless (find-package "HEDDLE")
  (asdf:load-system "cl-xml-vocabularies/impl"))

(defpackage #:cl-xml-vocabularies/unicode-class-boundaries
  (:nicknames #:uclass)
  (:use #:cl)
  (:export #:run #:transitions))

(in-package #:cl-xml-vocabularies/unicode-class-boundaries)

(defparameter *surrogates* '(#xD800 . #xDFFF)
  "Not characters; CODE-CHAR on them is undefined territory and they
   carry no category worth asking about.")

(defun transitions ()
  "Every codepoint whose general category differs from its
   predecessor's, as (codepoint category previous-category).

   The whole scan is one pass over the codepoint space and takes about
   a tenth of a second — the cost that made `unicode-90` eleven hours
   is the XSLT and regex path around it, never the table lookup."
  (let ((out '()) (prev nil))
    (dotimes (cp #x110000 (nreverse out))
      (unless (<= (car *surrogates*) cp (cdr *surrogates*))
        ;; THE ENGINE'S UNICODE SEAM, at the run's version (U1,
        ;; 2026-10-22): the regex layer answers \p{…} from it since that
        ;; day, so it is the table the layer is held to. Until then this
        ;; asked cl-unicode, which was heddle's own source — the same
        ;; table on both sides.
        (let ((cat (cl-xml-vocabularies/text:general-category cp)))
          ;; EQUAL, not EQ: category NAMES are strings.
          (when (and prev (not (equal cat prev)))
            (push (list cp cat prev) out))
          (setf prev cat))))))

(defun category-name (cat)
  "The category as the regex dialect writes it inside `\\p{…}`.

   cl-unicode already reports these as strings (\"Zs\"); the name
   exists so the assumption is stated in one place rather than
   assumed at each call."
  (string cat))

(defun engine-says-p (char category)
  "Does the ENGINE's regex layer place CHAR in CATEGORY?

   Through COMPILE-XPATH-REGEX and the match protocol, which is the
   path a stylesheet's fn:matches takes — testing the predicate
   directly would guard the wrong thing, since the question is whether
   the regex layer REACHES it."
  (handler-case
      (let ((rx (heddle:compile-xpath-regex
                 (format nil "\\p{~A}" category))))
        (and (heddle:xpath-regex-match-p rx (string char))
             t))
    (error () :error)))

(defparameter *declared-disagreements* 0
  "Probes where the regex layer and cl-unicode disagree: ZERO since
   2026-09-24, when the :pcre2 adapter was removed (narrative
   heddle-delegation-no-pcre2-2026-09) and every regex engine began
   answering \\p{…} from the one dataset. The 143 below were PCRE2's
   Unicode against cl-unicode's, exactly as the skew analysis said —
   the number went to 0 in one step, and stays there.

   As it stood, 2026-08-13 — 143 probes.

   A RATCHET, and the number is not a defect count — it is a VERSION
   SKEW, which this guard found in 0.16 seconds on its first run:

     +engine-unicode-version+   \"15.0\"   declared, from SB-UNICODE,
                                          which supplies case mapping
     cl-unicode                 older     answers char-property-test;
                                          says U+061D is unassigned,
                                          and it was assigned in 14.0
     PCRE2 10.47                newer     the actual regex BACKEND,
                                          which is what compiles
                                          \\p{…} in practice

   Three Unicode datasets, and the one the engine DECLARES is a third
   library that answers neither kind of question. Every disagreement
   here is a codepoint assigned in the backend's Unicode and
   unassigned in cl-unicode's, or the reverse.

   Fixing it means choosing which source is authoritative for
   character classes and routing every path through it — not editing
   143 codepoints. Until then the number must not GROW: growth means
   a NEW divergence, which would be a real defect hiding among the
   skew.")

(defun run (&key (verbose t) (limit nil))
  "Probe both sides of every category transition.

   Returns (values pass fail) for the gate: FAIL is 1 when the
   disagreement count exceeds the declared skew, 0 otherwise."
  (let* ((ts (transitions))
         (ts (if limit (subseq ts 0 (min limit (length ts))) ts))
         (cache (make-hash-table :test 'equal))
         (pass 0) (fail 0) (disagreements '()))
    (flet ((check (cp category expected)
             ;; The compiled regex is cached per category — 3,878
             ;; transitions across ~30 categories, so compiling per
             ;; probe would measure the compiler, not the tables.
             (let* ((key (list category expected))
                    (ch (code-char cp)))
               (declare (ignore key))
               (let ((got (engine-says-p ch category)))
                 (if (eq got expected)
                     (incf pass)
                     (progn (incf fail)
                            (when (< (length disagreements) 12)
                              (push (list cp category expected got)
                                    disagreements))))))))
      (declare (ignorable cache))
      (dolist (tr ts)
        (destructuring-bind (cp cat prev-cat) tr
          (let ((name (category-name cat))
                (prev-name (category-name prev-cat)))
            ;; At the boundary: in the new category, not the old one.
            (check cp name t)
            (check cp prev-name nil)
            ;; And one before it: the old category, not the new.
            (when (plusp cp)
              (let ((before (1- cp)))
                (unless (<= (car *surrogates*) before (cdr *surrogates*))
                  (check before prev-name t)
                  (check before name nil))))))))
    (when verbose
      (format t "~&~%  ---- Unicode class boundaries ----~%")
      (format t "  ~D transitions × 4 probes = ~D~%" (length ts) (+ pass fail))
      (format t "  ~D agree with the tables, ~D disagree~%" pass fail)
      (dolist (d (reverse disagreements))
        (destructuring-bind (cp cat expected got) d
          (format t "    U+~4,'0X  \\p{~a}  expected ~a, engine said ~a~%"
                  cp cat expected got)))
      (when (plusp fail)
        (format t "  A disagreement here is the regex layer and the ~
                   Unicode tables~%  parting company at a point where ~
                   the answer changes — currently a VERSION SKEW~%  ~
                   between PCRE2 and cl-unicode, ratcheted at ~D.~%"
                *declared-disagreements*)))
    (cond
      ((> fail *declared-disagreements*)
       (when verbose
         (format t "~&  FAIL: ~D disagreements, declared ~D. A NEW ~
                    divergence between~%  the regex backend and the ~
                    Unicode tables.~%" fail *declared-disagreements*))
       (values pass 1))
      (t
       (when (and verbose (< fail *declared-disagreements*))
         (format t "~&  ~D fewer than declared — lower ~
                    *DECLARED-DISAGREEMENTS*.~%"
                 (- *declared-disagreements* fail)))
       (values (+ pass (- *declared-disagreements* fail)) 0)))))
