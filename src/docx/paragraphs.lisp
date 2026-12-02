;;;; paragraphs.lisp — Paragraph-level text access for WordprocessingML.
;;;;
;;;; The one operation here for now is PARAGRAPH-TEXT — walk a <w:p>'s
;;;; descendants in document order and concatenate the string-data of
;;;; every <w:t> encountered. This is the "canonical form" the
;;;; placeholder extractor scans against, and the offset space the
;;;; splice primitive operates in.
;;;;
;;;; Graduated from src/archive/placeholders.lisp's
;;;; %paragraph-concatenated-text (drop the % prefix, now public).

(in-package #:cl-xml-vocabularies/docx)

(defparameter +wml-namespace+
  "http://schemas.openxmlformats.org/wordprocessingml/2006/main"
  "The WordprocessingML namespace URI. All w:p, w:r, w:t, w:rPr,
   etc. elements carry this namespace.")

(defun paragraph-text (paragraph-node)
  "Walk PARAGRAPH-NODE's descendants in document order, concatenating
   the string-data of every <w:t> element encountered. Returns the
   combined string — the text a reader would see for this paragraph,
   with run-boundary and formatting information stripped.

   Does not include text from nested tables, footnote references,
   hyperlinks-to-elsewhere, or other structured content within the
   paragraph. For template manuals those edge cases aren't
   relevant to placeholder detection; if they become relevant later
   this function is the natural extension point."
  (let ((parts '()))
    (dom:do-node-list
        (t-node (dom:get-elements-by-tag-name-ns
                  paragraph-node +wml-namespace+ "t"))
      (let ((text-child (and (dom:has-child-nodes t-node)
                             (dom:first-child t-node))))
        (when (and text-child
                   (eq (dom:node-type text-child) :text))
          (push (dom:data text-child) parts))))
    (apply #'concatenate 'string (nreverse parts))))

(defun paragraph-text-with-tabs (paragraph-node)
  "Like PARAGRAPH-TEXT but preserves tabs as #\\Tab characters,
   walking the paragraph DOM in document order so tab placement
   relative to text content is faithful.

   Used by callers (e.g., extraction from numbered legislative
   documents) where label-tab-content paragraph layout encodes
   structural information that text-only flattening would lose.
   Such documents' heading paragraphs use the
   pattern '<heading-label><TAB><heading-title>'; clause-numbered
   body paragraphs use '(a)<TAB><clause-text>'. Both decode
   trivially once the tab is preserved.

   Other XML structures inside the paragraph (footnote references,
   field codes, drawings, etc.) are passed-through silently — same
   policy as PARAGRAPH-TEXT."
  (with-output-to-string (out)
    (labels
        ((walk (node)
           (when (eq (dom:node-type node) :element)
             (cond
               ((and (equal (dom:namespace-uri node) +wml-namespace+)
                     (equal (dom:local-name node) "tab"))
                (write-char #\Tab out))
               ((and (equal (dom:namespace-uri node) +wml-namespace+)
                     (equal (dom:local-name node) "t"))
                (let ((tc (and (dom:has-child-nodes node)
                               (dom:first-child node))))
                  (when (and tc (eq (dom:node-type tc) :text))
                    (write-string (dom:data tc) out))))
               (t (dom:do-node-list (c (dom:child-nodes node))
                    (walk c)))))))
      (dom:do-node-list (c (dom:child-nodes paragraph-node))
        (walk c)))))
