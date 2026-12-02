;;;; splice.lisp — Splicing a text range across run boundaries.
;;;;
;;;; SPLICE-TEXT-RANGE is the semantic operation anything that edits
;;;; WordprocessingML text needs: given a paragraph and character
;;;; offsets into its concatenated <w:t> text (see PARAGRAPH-TEXT),
;;;; replace the range with a given string. Runs are mutated in place;
;;;; their run-properties (<w:rPr> on the enclosing <w:r>) are left
;;;; alone, so formatting survives the splice without explicit
;;;; preservation logic.
;;;;
;;;; Algorithm. Walk <w:t> descendants in document order, tracking
;;;; cumulative character offset. For each run overlapping the target
;;;; range:
;;;;
;;;;   anchor run  : prefix + replacement + suffix
;;;;   subsequent  : prefix + suffix         (prefix is empty once the
;;;;                                          anchor has been placed;
;;;;                                          suffix is empty unless
;;;;                                          this run crosses range-end)
;;;;
;;;; Anchor + suffix-only-elsewhere handles both the single-run case
;;;; (prefix + replacement + suffix, all on one run) and the spanning
;;;; case (prefix + replacement on the first; middle runs cleared;
;;;; suffix only on the last) uniformly. A run left with no text is
;;;; then removed (its <w:t>, and the <w:r> when only <w:rPr> remains):
;;;; found 2026-11-14 when OfficeCLI's run-level view of a substituted
;;;; manual showed the empty formatted runs a spanning splice left.
;;;;
;;;; xml:space="preserve" is set unconditionally on modified <w:t>
;;;; elements — Word expects it on any <w:t> whose content has leading
;;;; or trailing whitespace, and a safe over-set rules out a class of
;;;; whitespace-stripping bugs. The attribute is already present on
;;;; most of a typical template's runs anyway.
;;;;
;;;; Graduated from src/archive/substitute.lisp's %splice-text-range
;;;; (drop the % prefix, now public). No algorithmic change.
;;;;
;;;; Callers: the placeholder substituter today; highlighting,
;;;; redaction, and cross-reference insertion as they land.

(in-package #:cl-xml-vocabularies/docx)

(defun splice-text-range (paragraph-node range-start range-end replacement)
  "Mutate PARAGRAPH-NODE so that its concatenated <w:t> text has the
   character range [RANGE-START, RANGE-END) replaced with REPLACEMENT.
   Returns PARAGRAPH-NODE.

   Multiple splices on the same paragraph should be applied rightmost-
   first (largest RANGE-START first) so earlier ranges' offsets stay
   valid — this walker recomputes offsets from current run-text
   lengths, so later mutations shift text in the suffix of earlier
   ranges, which is exactly what we want (the suffix already carries
   the later mutation's result).

   A run the splice leaves with no text is removed: its <w:t>, and the
   <w:r> too when nothing but <w:rPr> is left in it (a run that also
   holds a tab, break, field character or drawing keeps them). Empty
   runs are valid WordprocessingML but residue — they carry formatting
   for no text, and every later run-level reader sees them."
  (let ((offset 0)
        (anchor-done nil)
        (emptied '()))
    (dom:do-node-list
        (t-node (dom:get-elements-by-tag-name-ns
                  paragraph-node +wml-namespace+ "t"))
      (let* ((text-child (and (dom:has-child-nodes t-node)
                              (dom:first-child t-node)))
             (text (if (and text-child
                            (eq (dom:node-type text-child) :text))
                       (dom:data text-child)
                       ""))
             (run-start offset)
             (run-end (+ offset (length text))))
        (setf offset run-end)
        (when (and (< run-start range-end) (> run-end range-start))
          ;; This run overlaps the target range.
          (let* ((local-start (max 0 (- range-start run-start)))
                 (local-end   (min (length text) (- range-end run-start)))
                 (prefix (subseq text 0 local-start))
                 (suffix (subseq text local-end))
                 (new-text (if anchor-done
                               (concatenate 'string prefix suffix)
                               (progn
                                 (setf anchor-done t)
                                 (concatenate 'string
                                              prefix replacement suffix)))))
            (if text-child
                (setf (dom:data text-child) new-text)
                (let* ((doc (dom:owner-document t-node))
                       (new-child (dom:create-text-node doc new-text)))
                  (dom:append-child t-node new-child)))
            (if (zerop (length new-text))
                (push t-node emptied)
                (dom:set-attribute-ns
                  t-node
                  "http://www.w3.org/XML/1998/namespace"
                  "xml:space"
                  "preserve"))))))
    ;; Removed after the walk, not during it: the walk is over a node list.
    (dolist (t-node emptied)
      (let ((run (dom:parent-node t-node)))
        (dom:remove-child run t-node)
        (when (and (equal (dom:namespace-uri run) +wml-namespace+)
                   (equal (dom:local-name run) "r")
                   (dom:parent-node run)
                   (notany (lambda (child)
                             (and (eq (dom:node-type child) :element)
                                  (not (and (equal (dom:namespace-uri child)
                                                   +wml-namespace+)
                                            (equal (dom:local-name child)
                                                   "rPr")))))
                           (coerce (dom:child-nodes run) 'list)))
          (dom:remove-child (dom:parent-node run) run)))))
  paragraph-node)
