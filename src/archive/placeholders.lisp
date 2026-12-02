;;;; placeholders.lisp — Placeholder extraction from OPC text content.
;;;;
;;;; Template manuals published for adoption use literal text-level
;;;; placeholders like "[Sample Operator Name]" to mark fields the
;;;; adopting organisation must replace. An adopter currently does this
;;;; by hand — slow, error-prone, and prone to drift across amendment
;;;; cycles. A substitution engine automates it.
;;;;
;;;; This file is the *extraction* half — read-only. Walk a part's
;;;; WordprocessingML, find every [bracketed] placeholder in the
;;;; running text, and return a structured list of occurrences with
;;;; enough context that the downstream substitution engine can locate
;;;; and rewrite them.
;;;;
;;;; The substitution engine will be its own file (src/archive/
;;;; substitute.lisp, next session). The extractor has to produce
;;;; output the substituter can consume without surprises, so this
;;;; file's struct shape is mindful of that forward compatibility.
;;;;
;;;; KEY CHALLENGE: Word splits text across <w:r> (run) elements on
;;;; formatting-change boundaries. A placeholder like
;;;;
;;;;   [Sample Operator Name]
;;;;
;;;; often appears across four separate <w:t> nodes because the
;;;; brackets and the name are in slightly different formatting.
;;;; In the template measured, 101 paragraphs have '[' without matching
;;;; ']' in a single <w:t>. Naïve single-node scanning misses these.
;;;;
;;;; STRATEGY: Scan placeholders at paragraph level, not run level.
;;;; For each <w:p>, concatenate all <w:t> descendants into a single
;;;; string, find bracket-delimited patterns in that string, and
;;;; record each match with character offsets into the paragraph
;;;; text. The substitution engine later uses those offsets to figure
;;;; out which runs contain parts of the placeholder and how to
;;;; splice the replacement across them.

(in-package #:cl-xml-vocabularies/archive)

;;; -------------------------------------------------------------------
;;; The occurrence record
;;; -------------------------------------------------------------------

(defstruct placeholder-occurrence
  "One placeholder found in an OPC part's text content. Contains
   enough information for a human-readable report (pattern-string,
   part-name) and for programmatic substitution (paragraph-node,
   text-start, text-end).

   - PATTERN-STRING is the full bracketed literal as it appears in
     the source text, including the brackets themselves. Two
     occurrences with the same pattern-string are considered the
     same placeholder — the default substitution behaviour replaces
     all occurrences with one value.
   - PART-NAME is the archive path (leading-slash canonical form) of
     the part the placeholder was found in. Header, footer, and
     footnote parts also contain placeholders.
   - PARAGRAPH-NODE is the <w:p> element containing the placeholder.
     The substitution engine consults this to locate the runs
     holding fragments of the pattern.
   - TEXT-START / TEXT-END are character offsets into the
     concatenated text of the paragraph. TEXT-START is the position
     of the opening '['; TEXT-END is one past the closing ']'.
     Together these name the exact substring that the substitution
     engine should replace."
  (pattern-string  ""  :type string :read-only t)
  (part-name       ""  :type string :read-only t)
  (paragraph-node  nil :read-only t)
  (text-start      0   :type integer :read-only t)
  (text-end        0   :type integer :read-only t))

;;; -------------------------------------------------------------------
;;; Paragraph text concatenation
;;; -------------------------------------------------------------------
;;;
;;; Graduated to cl-xml-vocabularies/docx — see design_docx_module.md.
;;; This file consumes it as DOCX:PARAGRAPH-TEXT; the WordprocessingML
;;; namespace URI is DOCX:+WML-NAMESPACE+.

;;; -------------------------------------------------------------------
;;; Placeholder scanner
;;; -------------------------------------------------------------------

(defparameter +placeholder-regex+
  "\\[([^\\[\\]]{1,200})\\]"
  "Regex matching a bracketed placeholder. The character class
   [^\\[\\]] excludes both brackets, disallowing nested brackets
   inside a single placeholder. Upper length bound 200 covers all
   the measured template's placeholders comfortably (longest observed was 42
   characters) while preventing runaway matches on pathological
   input.

   The regex matches across newlines because the character class
   is any-char-except-brackets, which includes \\n. This matters
   for placeholders that happen to span a Word hard line break.")

(defun %scan-placeholders-in-text (text)
  "Find every [bracketed] placeholder in TEXT. Returns a list of
   (pattern-string start end) tuples, where pattern-string includes
   the brackets, start is the position of the opening '[', and end
   is one past the closing ']' (so `(subseq text start end)` recovers
   the pattern-string)."
  (let ((matches '()))
    (cl-ppcre:do-matches (start end +placeholder-regex+ text)
      (push (list (subseq text start end) start end) matches))
    (nreverse matches)))

;;; -------------------------------------------------------------------
;;; Public API
;;; -------------------------------------------------------------------

(defgeneric extract-placeholders (package &key part &allow-other-keys)
  (:documentation "Extract all [bracketed] placeholder occurrences
    from a part (or several parts) of PACKAGE. Returns a list of
    placeholder-occurrence records in document order.

    PART selects which part(s) to scan:
      :main (default)  — the package's canonical main content part
      :content         — all parts whose content-type names them as
                          WordprocessingML content (main part, headers,
                          footers, footnotes, endnotes). The most
                          common caller intent.
      a string         — the specific part name (leading-slash form
                          accepted either way).
      a list           — each entry treated as for a string.

    The :content variant does not yet consult [Content_Types].xml —
    it uses a hardcoded list of known WordprocessingML part-name
    patterns for the MVP. When content-types lookup lands (a separate
    stage of the archive layer), this function will route through it."))

(defmethod extract-placeholders ((pkg archive-xml-package)
                                 &key (part :main))
  (let ((part-names (%resolve-part-selector pkg part)))
    (loop for name in part-names
          append (%extract-placeholders-from-part pkg name))))

(defun %resolve-part-selector (pkg selector)
  "Turn a PART selector into a concrete list of part-name strings."
  (etypecase selector
    ((eql :main) (list (main-part-name pkg)))
    ((eql :content) (%content-part-names pkg))
    (string (list (normalise-part-name selector)))
    (cons (mapcar (lambda (s) (normalise-part-name s)) selector))))

(defun %content-part-names (pkg)
  "Return the list of part-names whose content is WordprocessingML
   body text and therefore potentially holds placeholders. For the
   MVP this is a hardcoded pattern match; when content-types lookup
   is implemented this routes through that instead.

   Matches: /word/document.xml, /word/header<N>.xml,
   /word/footer<N>.xml, /word/footnotes.xml, /word/endnotes.xml."
  (remove-if-not
    (lambda (name)
      (or (string= name "/word/document.xml")
          (and (alexandria:starts-with-subseq "/word/header" name)
               (alexandria:ends-with-subseq ".xml" name))
          (and (alexandria:starts-with-subseq "/word/footer" name)
               (alexandria:ends-with-subseq ".xml" name))
          (string= name "/word/footnotes.xml")
          (string= name "/word/endnotes.xml")))
    (part-names pkg)))

(defun %extract-placeholders-from-part (pkg part-name)
  "Scan one part and return its placeholder-occurrence list."
  (let* ((doc (handler-case (part pkg part-name)
                (part-not-found () nil)))
         (canonical (normalise-part-name part-name)))
    (when doc
      (let ((result '()))
        (fxml.dom:do-node-list
            (p (fxml.dom:get-elements-by-tag-name-ns
                 doc docx:+wml-namespace+ "p"))
          (let ((text (docx:paragraph-text p)))
            (when (find #\[ text :test #'char=)
              (dolist (match (%scan-placeholders-in-text text))
                (destructuring-bind (pattern start end) match
                  (push (make-placeholder-occurrence
                          :pattern-string pattern
                          :part-name canonical
                          :paragraph-node p
                          :text-start start
                          :text-end end)
                        result))))))
        (nreverse result)))))

;;; -------------------------------------------------------------------
;;; Aggregation helpers
;;; -------------------------------------------------------------------

(defun distinct-placeholder-patterns (occurrences)
  "Aggregate OCCURRENCES by pattern-string. Returns a hash-table
   mapping pattern-string → count of occurrences. Used for form-
   schema seeding (each distinct pattern becomes a form field) and
   for diff reporting (across a template's amendment cycles, which
   patterns were added, removed, renamed)."
  (let ((counts (make-hash-table :test 'equal)))
    (dolist (occ occurrences)
      (incf (gethash (placeholder-occurrence-pattern-string occ)
                     counts
                     0)))
    counts))

(defun placeholder-summary (occurrences)
  "Return a sorted list of (pattern-string . count) conses,
   frequency-descending (most common pattern first). Useful for
   human-readable reporting."
  (let ((counts (distinct-placeholder-patterns occurrences)))
    (sort (alexandria:hash-table-alist counts)
          #'> :key #'cdr)))

;;; -------------------------------------------------------------------
;;; Diagnostic: paragraphs where a placeholder spans multiple runs
;;; -------------------------------------------------------------------

(defun placeholder-split-across-runs-p (occurrence)
  "Return T if OCCURRENCE's placeholder spans more than one <w:t>
   node in its paragraph. The substitution engine's run-normalisation
   pre-pass handles split
   placeholders; this predicate lets callers surface how many
   placeholders are in the split case, for operational visibility."
  (let* ((p (placeholder-occurrence-paragraph-node occurrence))
         (start (placeholder-occurrence-text-start occurrence))
         (end (placeholder-occurrence-text-end occurrence))
         (offset 0)
         (run-count 0))
    (fxml.dom:do-node-list
        (t-node (fxml.dom:get-elements-by-tag-name-ns
                  p docx:+wml-namespace+ "t"))
      (let* ((text-child (and (fxml.dom:has-child-nodes t-node)
                              (fxml.dom:first-child t-node)))
             (text (if (and text-child
                            (eq (fxml.dom:node-type text-child) :text))
                       (fxml.dom:data text-child)
                       "")))
        (let* ((run-start offset)
               (run-end (+ offset (length text))))
          (when (and (< run-start end) (> run-end start))
            (incf run-count))
          (setf offset run-end))))
    (> run-count 1)))
