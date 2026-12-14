;;;; sort-prose-guard.lisp — the §13 citations are the specification's.
;;;;
;;;; WHAT IT GUARDS. src/xslt/sort-notes.lisp states the XSLT 3.0 §13
;;;; sorting rules this engine implements, each with a verbatim quote.
;;;; This asserts every quote is a substring of the prose
;;;; tools/xslt-sort.xsl copied out of specs/xslt-rec30.xml into
;;;; src/xslt/sort-13.xml — so a citation is falsifiable in BOTH
;;;; directions. Edit a quote and this fails. Re-extract a changed
;;;; specification and this fails. A hand-typed sentence can only be
;;;; believed; see memory feedback_spec_prose_extraction.
;;;;
;;;; WHITESPACE IS COLLAPSED HERE, AT CHECK TIME, AND THAT IS THE WHOLE
;;;; DESIGN. The obvious alternative — normalize-space() in the
;;;; extraction — silently discards every cross-reference in the prose
;;;; while leaving text that still READS perfectly. That cost the
;;;; XQuery arc 114 edges before anyone noticed. So the artefact keeps
;;;; <ref> markup, its string-value is still exactly the REC's prose,
;;;; and the collapsing happens on both sides of the comparison here.
;;;; It is also load-bearing for a second reason: the REC writes
;;;; "It is a <a ...> dynamic error</a> if", whose string-value has a
;;;; DOUBLE space no quote would ever be typed with.
;;;;
;;;; IT ALSO CHECKS THE GRAPH. tools/xslt-sort.xsl emits outbound and
;;;; synthesised inbound edges over §13's anchors. Every outbound edge
;;;; whose target is itself in scope must appear as the matching
;;;; inbound edge from the other end, or the extraction is lying about
;;;; the graph it publishes.

(unless (find-package "CL-XML-VOCABULARIES/XSLT")
  (asdf:load-system "cl-xml-vocabularies/impl"))

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

;; The oracle side parses with cxml-stp and reads it through the STP
;; navigator backend: declared here since 2026-10-02, when /impl stopped
;; bringing cxml-stp (narrative/stp-out-of-core-2026-10).
(eval-when (:compile-toplevel :load-toplevel :execute)
  (load-without-reload:load-without-reload "cl-xml-vocabularies/dom-stp"))

(defpackage #:sort-prose-guard
  (:use #:cl)
  (:export #:check))

(in-package #:sort-prose-guard)

(defun artefact-path ()
  (merge-pathnames "src/xslt/sort-13.xml"
                   (asdf:system-source-directory :cl-xml-vocabularies)))

(defun collapse (s)
  "Collapse XML whitespace runs to one space and trim. Applied to BOTH
   sides — never to the artefact as it is written."
  (let ((out (make-string-output-stream)) (pending nil) (started nil))
    (loop for ch across s
          do (if (member ch '(#\Space #\Tab #\Return #\Newline))
                 (when started (setf pending t))
                 (progn (when pending (write-char #\Space out) (setf pending nil))
                        (write-char ch out)
                        (setf started t))))
    (get-output-stream-string out)))

(defun text-of (node)
  "String-value of NODE — every text descendant, in order. <ref> and
   <code> contribute their content, which is what makes a block's
   string-value the REC's own prose."
  (with-output-to-string (out)
    (labels ((walk (n)
               (typecase n
                 (cxml-stp:text (write-string (cxml-stp:data n) out))
                 (cxml-stp:element (cxml-stp:map-children nil #'walk n))
                 (t nil))))
      (walk node))))

(defun load-artefact ()
  "Returns (values prose-by-anchor graph), prose-by-anchor mapping a
   section id to its collapsed prose."
  (let* ((doc (cxml:parse (artefact-path) (cxml-stp:make-builder)))
         (prose (make-hash-table :test #'equal))
         (graph '()))
    (cxml-stp:do-recursively (n doc)
      (when (typep n 'cxml-stp:element)
        (cond
          ((string= (cxml-stp:local-name n) "section")
           (setf (gethash (cxml-stp:attribute-value n "id") prose)
                 (collapse (text-of n))))
          ((string= (cxml-stp:local-name n) "anchor")
           (let ((id (cxml-stp:attribute-value n "id"))
                 (declared (parse-integer (cxml-stp:attribute-value n "in-cited")))
                 (outs '()) (ins '()))
             (cxml-stp:map-children
              nil
              (lambda (c)
                (when (typep c 'cxml-stp:element)
                  (cond ((string= (cxml-stp:local-name c) "out")
                         (when (string= (cxml-stp:attribute-value c "in-scope") "yes")
                           (push (cons (cxml-stp:attribute-value c "to")
                                       (parse-integer (cxml-stp:attribute-value c "count")))
                                 outs)))
                        ((string= (cxml-stp:local-name c) "in")
                         (push (cons (cxml-stp:attribute-value c "from")
                                     (parse-integer (cxml-stp:attribute-value c "count")))
                               ins)))))
              n)
             (push (list id outs ins declared) graph))))))
    (values prose graph)))

(defun check-quotes (prose)
  "Every inlined quote must be the specification's, at the anchor the
   note claims. Returns a list of failures."
  (let ((bad '()))
    (dolist (n (symbol-value (find-symbol "*SORT-NOTES*" "CL-XML-VOCABULARIES/XSLT")))
      (let* ((anchor (getf n :anchor))
             (text (gethash anchor prose)))
        (cond ((null text)
               (push (list (getf n :name) anchor :anchor-not-in-artefact) bad))
              ((not (search (collapse (getf n :quote)) text))
               (push (list (getf n :name) anchor :quote-not-found) bad)))))
    bad))

(defun check-findings-anchored (prose)
  "A finding with nowhere to sit is a remark."
  (let ((bad '()))
    (dolist (f (symbol-value (find-symbol "*SORT-FINDINGS*" "CL-XML-VOCABULARIES/XSLT")))
      (unless (gethash (getf f :anchor) prose)
        (push (list (getf f :name) (getf f :anchor) :anchor-not-in-artefact) bad)))
    bad))

(defun check-implementations-exist ()
  "A rule naming a function that no longer exists is a citation pointing
   at nothing. Caught here rather than by a reader noticing."
  (let ((bad '()))
    (dolist (n (symbol-value (find-symbol "*SORT-NOTES*" "CL-XML-VOCABULARIES/XSLT")))
      (dolist (fn (getf n :implemented-by))
        (unless (fboundp (find-symbol (symbol-name fn) "CL-XML-VOCABULARIES/XSLT"))
          (push (list (getf n :name) fn :not-fbound) bad))))
    bad))

(defun check-graph-closure (graph)
  "TWO properties, and the second is the one with teeth. Returns
   (values failures edges-checked).

   (1) CLOSURE over the in-scope subgraph: every outbound edge to an
       in-scope anchor must appear as the matching inbound edge, WITH
       THE SAME COUNT, from the other end. The REC's links are one-way,
       so the reverse edge is SYNTHESISED — exactly the kind of claim
       that can be quietly wrong.

   (2) RECONCILIATION of each anchor's own declared totals: the
       extraction records in-toc / in-self / in-cited per anchor, and
       in-cited must equal the sum of the <in> counts it then emits.

   WHY (2) EXISTS. (1) alone is nearly vacuous HERE, and that is a fact
   about this document rather than about the check: §13's sections
   barely cite each other, so after the self-link and TOC exclusions
   there is exactly ONE in-scope cross-edge (collating-sequences ->
   uca-collations). A guard resting on one edge stayed GREEN through a
   deliberately deleted inbound edge when it was falsified — the
   deleted edge came from §21, out of scope, and closure could not see
   it. (2) covers all eight anchors and every inbound edge regardless
   of where it comes from, which is where this artefact's graph content
   actually is: 13 inbound rows, 12 of them from OUTSIDE §13. Those are
   the reading list, so they are the thing worth guarding.

   EDGES-CHECKED IS RETURNED AND PRINTED so an inert guard is visible
   as a number rather than as a green line."
  (let ((inbound (make-hash-table :test #'equal)) (bad '()) (checked 0))
    (dolist (row graph)
      (destructuring-bind (id outs ins declared) row
        (declare (ignore outs declared))
        (setf (gethash id inbound) ins)))
    ;; (1) closure
    (dolist (row graph)
      (destructuring-bind (id outs ins declared) row
        (declare (ignore ins declared))
        (dolist (edge outs)
          (incf checked)
          (let ((match (assoc id (gethash (car edge) inbound) :test #'string=)))
            (cond ((null match)
                   (push (list :outbound id :to (car edge) :has-no-matching-inbound) bad))
                  ((/= (cdr match) (cdr edge))
                   (push (list :outbound id :to (car edge)
                               :count (cdr edge) :inbound-count (cdr match))
                         bad)))))))
    ;; (2) reconciliation
    (dolist (row graph)
      (destructuring-bind (id outs ins declared) row
        (declare (ignore outs))
        (incf checked)
        (let ((sum (reduce #'+ ins :key #'cdr :initial-value 0)))
          (unless (= sum declared)
            (push (list :anchor id :declares-in-cited declared :emits sum) bad)))))
    (values bad checked)))

(defun check ()
  "Returns (values pass-count fail-count)."
  (multiple-value-bind (prose graph) (load-artefact)
    (let* ((notes (symbol-value (find-symbol "*SORT-NOTES*" "CL-XML-VOCABULARIES/XSLT")))
           (findings (symbol-value (find-symbol "*SORT-FINDINGS*" "CL-XML-VOCABULARIES/XSLT")))
           (q (check-quotes prose))
           (f (check-findings-anchored prose))
           (i (check-implementations-exist))
           (bad (append q f i)))
      (multiple-value-bind (g checked) (check-graph-closure graph)
        (setf bad (append bad g))
        (format t "~&  sort prose: ~D sections, ~D quoted rules, ~D findings, ~
                   ~D graph anchors, ~D graph assertions~%"
                (hash-table-count prose) (length notes) (length findings)
                (length graph) checked))
      (dolist (b bad) (format t "~&  FAIL: ~S~%" b))
      (when (null bad)
        (format t "~&  every quote is a substring of the extracted REC prose; ~
                   graph closure holds~%"))
      (if bad (values 0 (length bad)) (values 4 0)))))
