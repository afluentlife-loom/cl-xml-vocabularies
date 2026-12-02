;;;; substitute.lisp — Placeholder substitution across WordprocessingML runs.
;;;;
;;;; Write-side counterpart to placeholders.lisp. The extractor finds
;;;; [bracketed] placeholders; this file rewrites them. The MVP engine
;;;; accepts a mapping from pattern-string to replacement-string and
;;;; rewrites every occurrence in place, handling the 48 % of
;;;; placeholders that span multiple <w:t> runs due to Word's
;;;; formatting boundaries.
;;;;
;;;; The core primitive is DOCX:SPLICE-TEXT-RANGE (src/docx/splice.lisp).
;;;; Given a paragraph and character offsets into its concatenated
;;;; <w:t> text (DOCX:PARAGRAPH-TEXT), it rewrites the text in the
;;;; contained runs so the resulting concatenation has the target
;;;; range replaced. Run-properties (<w:rPr>) are preserved; the first
;;;; overlapping run is the "anchor" and carries the replacement.
;;;;
;;;; Per-paragraph iteration order: REVERSE by text-start. Applying
;;;; the rightmost range first means the leftmost range's offsets
;;;; stay valid — the walker recomputes offsets from current run-text
;;;; lengths, but only chars strictly right of the current range have
;;;; been mutated, so prefix = text[0:local-start] still refers to
;;;; untouched chars.

(in-package #:cl-xml-vocabularies/archive)

;;; -------------------------------------------------------------------
;;; Internal: normalise caller's SUBSTITUTIONS argument to a function
;;; -------------------------------------------------------------------

(defun %substitutions-lookup-fn (substitutions)
  "Return a function pattern-string → replacement-string-or-nil.
   SUBSTITUTIONS may be:
     - a hash-table keyed by pattern-string
     - an alist of (pattern-string . replacement-string)
     - an already-a-function (called as-is)
   Returning nil from the resulting function (or from the function
   the caller supplied) means 'leave this placeholder unchanged'."
  (etypecase substitutions
    (hash-table (lambda (k) (gethash k substitutions)))
    (function substitutions)
    (list (lambda (k) (cdr (assoc k substitutions :test #'string=))))))

;;; -------------------------------------------------------------------
;;; Public: substitute-placeholders
;;; -------------------------------------------------------------------

(defgeneric substitute-placeholders
    (package substitutions &key part &allow-other-keys)
  (:documentation "Rewrite every [bracketed] placeholder in PACKAGE
    whose pattern-string has a mapping in SUBSTITUTIONS.

    SUBSTITUTIONS may be a hash-table, an alist, or a function
    pattern-string → replacement-string-or-nil. A nil from the lookup
    means 'leave this placeholder unchanged' — partial fill is a
    first-class use case.

    PART selects which parts to scan; same selector grammar as
    extract-placeholders (:main, :content, a string, or a list).
    Defaults to :content to match the extractor's most common intent.

    Applies substitutions paragraph-local and rightmost-first, so
    multiple placeholders in one paragraph are handled without
    offset invalidation. Touched parts are flagged via
    mark-part-modified so save-package reserialises them.

    Returns two values:
      1. APPLIED-COUNTS — a hash-table pattern-string → count-rewritten
      2. UNFILLED — a list of distinct pattern-strings found in the
         document for which SUBSTITUTIONS returned no replacement.
         The 'still unfilled' report operators use to check whether a
         manual is ready to submit.

    A single pass. Callers who want iterated substitution (e.g. when
    a replacement itself contains a bracketed pattern that should be
    substituted next round) call substitute-placeholders again."))

(defmethod substitute-placeholders ((pkg archive-xml-package)
                                    substitutions
                                    &key (part :content))
  (let* ((lookup (%substitutions-lookup-fn substitutions))
         (occs (extract-placeholders pkg :part part))
         (applied (make-hash-table :test 'equal))
         (unmatched (make-hash-table :test 'equal))
         (parts-touched (make-hash-table :test 'equal))
         (by-para (make-hash-table :test 'eq)))
    ;; Group occurrences by paragraph so multi-placeholder paragraphs
    ;; are handled in one reverse-ordered pass.
    (dolist (o occs)
      (push o (gethash (placeholder-occurrence-paragraph-node o) by-para)))
    (maphash
      (lambda (para occs-in-para)
        (declare (ignore para))
        (let ((to-apply '()))
          (dolist (o occs-in-para)
            (let* ((pat (placeholder-occurrence-pattern-string o))
                   (repl (funcall lookup pat)))
              (if repl
                  (push (cons o repl) to-apply)
                  (setf (gethash pat unmatched) t))))
          ;; Largest text-start first so earlier offsets stay valid.
          (setf to-apply
                (sort to-apply #'>
                      :key (lambda (pair)
                             (placeholder-occurrence-text-start (car pair)))))
          (dolist (pair to-apply)
            (destructuring-bind (occ . repl) pair
              (docx:splice-text-range
                (placeholder-occurrence-paragraph-node occ)
                (placeholder-occurrence-text-start occ)
                (placeholder-occurrence-text-end occ)
                repl)
              (incf (gethash (placeholder-occurrence-pattern-string occ)
                             applied 0))
              (setf (gethash (placeholder-occurrence-part-name occ)
                             parts-touched)
                    t)))))
      by-para)
    ;; Flag every touched part modified so save-package reserialises.
    (loop for pname being the hash-keys of parts-touched
          do (mark-part-modified pkg pname))
    (values applied
            (loop for k being the hash-keys of unmatched collect k))))
