;;;; tools/spec-anchor-classify.lisp — which of a specification's
;;;; anchors can be addressed directly, and which cannot.
;;;;
;;;; THE QUESTION, David's (2026-08-29): a spec's section anchors work
;;;; for human navigation, but the id does not sit on a node that
;;;; CONTAINS the section — so an extractor has to walk from the anchor
;;;; to its content by a shape-specific route, differently for every
;;;; kind of anchor. specs/to-semantic-xhtml.xsl already fixes that for
;;;; sections. The question is whether the same move generalises, and
;;;; his own answer was the honest one: for the category he needed, the
;;;; nearest div/section ancestor was consistent; in general there
;;;; "might not be a general rule". This tool settles that by measuring
;;;; instead of guessing, per spec and across specs.
;;;;
;;;; WHY IT MATTERS, in his words: the benefit is for an AI that should
;;;; not be distracted by complicated searches while it is working on
;;;; something else. An anchor you can reach with //*[@id=$a] costs one
;;;; thought; an anchor reached through
;;;; ancestor::div[@class='constraint'][1] costs a small investigation
;;;; every time, and the investigation is not the work.
;;;;
;;;; THE TEST THAT DECIDES IT is not "does this anchor have a block
;;;; ancestor" — everything does. It is whether that block is UNIQUE to
;;;; the anchor. If two ids share their nearest block, the id cannot be
;;;; moved onto it without colliding, and check-ids in
;;;; tools/spec-corpus.lisp fails duplicates. So each structural
;;;; category gets one of three verdicts:
;;;;
;;;;   :ALREADY-ADDRESSABLE  the id is already on an element that
;;;;                   contains its own content — what
;;;;                   to-semantic-xhtml.xsl did for sections. Nothing
;;;;                   to do, and counting these as a problem would
;;;;                   report the transform's own work as one.
;;;;   :RAISABLE       every anchor in the category has a block of its
;;;;                   own. Move the id up; //*[@id=$a] then works.
;;;;   :NEEDS-WRAPPER  anchors share a block, but a narrower unit plainly
;;;;                   exists and has no element — a <dt>+<dd> pair, say.
;;;;                   Bespoke, per category, and a judgement to make
;;;;                   deliberately.
;;;;   :NO-CONTAINER   the unit the anchor names is a sentence inside
;;;;                   running prose. There is nothing to raise, and
;;;;                   inventing a wrapper would be a structural claim
;;;;                   the source does not make.
;;;;
;;;; RUN IT
;;;;   sbcl --dynamic-space-size 3072 --non-interactive \
;;;;        --eval '(asdf:load-system "cl-xml-vocabularies/xslt")' \
;;;;        --load tools/spec-anchor-classify.lisp \
;;;;        --eval '(spec-anchor-classify:report)'

(defpackage #:spec-anchor-classify
  (:use #:cl)
  (:export #:report #:classify #:*specs* #:*blocks*))

(in-package #:spec-anchor-classify)

(defparameter *specs*
  '("xquery-rec31" "xpath-rec31" "xslt-rec30" "xslt-rec20"
    "functions-and-operators-rec31" "functions-and-operators-rec30"
    "functions-and-operators-rec20" "serialization-rec31"
    ;; The tenth, added 2026-08-30, and the first from the xmlspec
    ;; branch rather than the XSL-family generator. It is the document
    ;; that tests whether these categories TRAVEL: a rule right for two
    ;; specs already collides on two others (`a in td` is raisable in
    ;; xquery-rec31 and xpath-rec31, one id per tbody, and not in
    ;; xslt-rec30, up to 5), so a tenth document with a different
    ;; provenance is the cheapest available falsifier.
    "sparql-query-rec11")
  "Nine tracked W3C sources. Enumerated, per tools/spec-corpus.lisp:
   a walked directory makes acquiring a document silently change the
   numbers. It was ten until 2026-10-09, when the XSLT 3.0 Last Call
   Working Draft (xslt-lcwd30) left specs/: the Recommendation covers it.")

(defparameter *blocks*
  "self::*:section or self::*:div or self::*:tbody or self::*:dl or
   self::*:table or self::*:li"
  "What counts as a block for `nearest block ancestor'. Deliberately
   generous — the point is to find the tightest thing that could carry
   an id, so a narrow list would flatter the result.")

(defun sym (name package)
  (let ((p (find-package package))) (and p (find-symbol name p))))

(defun repo (rel)
  (merge-pathnames rel (asdf:system-source-directory :cl-xml-vocabularies)))

(defun split (char string)
  (let ((acc '()) (start 0))
    (loop for i = (position char string :start start)
          do (push (subseq string start (or i (length string))) acc)
             (if i (setf start (1+ i)) (return)))
    (nreverse acc)))

(defun semantic (spec)
  "The spec, raised through specs/to-semantic-xhtml.xsl. Classifying the
   RAW source would measure the wrong document: the transform is already
   part of the pipeline, and the question is what is left after it."
  (let ((parse (sym "SCAFFOLD-PARSE" "CL-XML-VOCABULARIES/DOM"))
        (transform (sym "TRANSFORM-TO-STRING" "CL-XML-VOCABULARIES/XSLT")))
    (funcall parse (funcall transform
                            (funcall parse (repo "specs/to-semantic-xhtml.xsl"))
                            (funcall parse (repo (format nil "specs/~A.xml" spec)))))))

(defun rows (doc)
  "One record per id: carrier, parent, nearest block, and how many ids
   share that block."
  (let* ((env (funcall (sym "ENV-WITH-CONTEXT-ITEM" "CL-XML-VOCABULARIES/EVAL")
                       (funcall (sym "MAKE-ENVIRONMENT" "CL-XML-VOCABULARIES/EVAL"))
                       doc))
         (b *blocks*)
         ;; Real tab and newline, never &#9;/&#10;: character references
         ;; are XML syntax and an XPath string literal does not carry
         ;; them. tools/spec-corpus.lisp records the same trap, and this
         ;; file walked into it anyway on the first attempt.
         (raw (funcall (sym "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL")
                       (format nil "string-join(
                          for $e in //*[@id] return
                            string-join((if ($e/node()) then 'contains' else 'empty',
                                         concat(local-name($e),'.',($e/@class,'-')[1]),
                                         concat(local-name($e/..),'.',($e/../@class,'-')[1]),
                                         concat(local-name($e/ancestor::*[~A][1]),'.',
                                                ($e/ancestor::*[~A][1]/@class,'-')[1]),
                                         string(count($e/ancestor::*[~A][1]//*[@id]))),'~C'),'~C')"
                               b b b #\Tab #\Newline)
                       :environment env)))
    (loop for line in (split #\Newline raw)
          unless (zerop (length line))
            collect (split #\Tab line))))

(defun classify (spec)
  "Categories for one spec, each with its verdict."
  (let ((cats (make-hash-table :test #'equal)))
    (dolist (r (rows spec))
      (destructuring-bind (self carrier parent block n) r
        (declare (ignorable self))
        (push (list block (parse-integer n) (string= self "contains"))
              (gethash (format nil "~A in ~A" carrier parent) cats))))
    (sort
     (loop for name being the hash-keys of cats using (hash-value members)
           for worst = (reduce #'max members :key #'second)
           for block = (first (first members))
           for already = (every #'third members)
           collect (list :category name :n (length members) :block block
                         :max-sharing worst
                         :verdict
                         (cond
                           ;; FIRST, and it is not a detail: an id whose
                           ;; own element has content is ALREADY
                           ;; addressable by //*[@id=$a]. These are the
                           ;; 235 sections to-semantic-xhtml.xsl raised,
                           ;; and counting them as anything else would
                           ;; report the transform's own work as a
                           ;; problem. The first version of this
                           ;; classifier did exactly that.
                           (already :already-addressable)
                           ((= worst 1) :raisable)
                               ;; A dt or dd shares its dl with every
                               ;; sibling entry, but the entry itself is
                               ;; a real unit with no element of its own.
                               ((search "dt." name) :needs-wrapper)
                               ((search "dd." name) :needs-wrapper)
                               (t :no-container))))
     #'> :key (lambda (c) (getf c :n)))))

(defun report (&key (specs *specs*))
  (let ((totals (make-hash-table :test #'eq))
        (seen (make-hash-table :test #'equal)))
    (dolist (spec specs)
      (handler-case
          (let ((cats (classify (semantic spec))))
            (format t "~&~%~A~%" spec)
            (format t "  ~44A ~5A ~24A ~A~%" "category" "n" "nearest block" "verdict")
            (dolist (c cats)
              (when (> (getf c :n) 1)
                (format t "  ~44A ~5D ~24A ~(~A~)~@[ (shared by ~D)~]~%"
                        (getf c :category) (getf c :n) (getf c :block)
                        (getf c :verdict)
                        (and (> (getf c :max-sharing) 1) (getf c :max-sharing))))
              (incf (gethash (getf c :verdict) totals 0) (getf c :n))
              (push spec (gethash (list (getf c :category) (getf c :verdict)) seen))))
        (error (e) (format t "~&~A — SKIPPED (~A)~%" spec e))))
    (format t "~&~%across ~D specs, ids by verdict:~%" (length specs))
    (loop for v in '(:already-addressable :raisable :needs-wrapper :no-container)
          do (format t "  ~(~14A~) ~D~%" v (gethash v totals 0)))
    ;; A RULE THAT TRAVELS is not one that appears in every document —
    ;; a spec with no grammar has no scrap rows, and that is not a
    ;; counterexample. It is one whose verdict is the SAME in every
    ;; document where it does appear. Reported that way, with the
    ;; inconsistent ones named, because an inconsistent category is
    ;; exactly where a general rule would silently do the wrong thing.
    (let ((by-cat (make-hash-table :test #'equal)))
      (loop for k being the hash-keys of seen using (hash-value ss)
            do (push (cons (second k) (remove-duplicates ss :test #'string=))
                     (gethash (first k) by-cat)))
      (format t "~%rules that TRAVEL — one verdict wherever the category occurs:~%")
      (let ((mixed '()))
        (dolist (entry (sort (loop for cat being the hash-keys of by-cat using (hash-value vs)
                                   collect (list cat vs))
                             #'> :key (lambda (e) (length (second e)))))
          (destructuring-bind (cat vs) entry
            (if (= 1 (length vs))
                (when (member (car (first vs)) '(:raisable :needs-wrapper))
                  (format t "  ~(~20A~) ~40A in ~D of ~D specs~%"
                          (car (first vs)) cat (length (cdr (first vs))) (length specs)))
                (push (list cat (mapcar #'car vs)) mixed))))
        (format t "~%categories whose verdict DIFFERS between specs: ~D~@[~%~{  ~S~%~}~]"
                (length mixed) mixed)))
    totals))
