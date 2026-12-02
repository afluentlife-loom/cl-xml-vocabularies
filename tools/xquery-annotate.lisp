;;;; tools/xquery-annotate.lisp — the specification, annotated with what
;;;; building against it established.
;;;;
;;;; WHY THIS EXISTS. The spec→code direction produces a parser. The
;;;; code→spec direction produces facts about the specification, and
;;;; those are ordinarily lost: they end up in a commit message, or in
;;;; the head of whoever hit them. This tool merges the three things
;;;; that belong together and are normally three files apart —
;;;;
;;;;   what the SPECIFICATION says   (prose copied out of the REC)
;;;;   what this build DECIDED       (notes.lisp, each quoting its anchor)
;;;;   what building it ESTABLISHED  (findings.lisp, each anchored)
;;;;
;;;; — into one document, keyed by the REC's own anchors, so a decision
;;;; can be read against the sentence it rests on and a finding can be
;;;; read against the sentence it answers.
;;;;
;;;; It emits XML and renders it with tools/xquery-annotated.xsl through
;;;; bin/cl-xslt: the engine documents the specification it was built
;;;; from, using the transform language that specification defines.
;;;;
;;;; RUN IT
;;;;   sbcl --dynamic-space-size 3072 --non-interactive \
;;;;        --eval '(asdf:load-system "cl-xml-vocabularies/xquery")' \
;;;;        --load tools/xquery-annotate.lisp \
;;;;        --eval '(xquery-annotate:emit)'
;;;;   bin/cl-xslt -xsl:tools/xquery-annotated.xsl \
;;;;               -s:docs/xquery-grammar-annotated.xml \
;;;;               -o:docs/xquery-grammar-annotated.xhtml

(defpackage #:xquery-annotate
  (:use #:cl)
  (:export #:emit #:render))

(in-package #:xquery-annotate)

(defun xq (name)
  (or (find-symbol name "CL-XML-VOCABULARIES/XQUERY")
      (error "~A is not in the xquery package — is the reader loaded?" name)))
(defun val (name) (symbol-value (xq name)))

(defun repo (rel)
  (merge-pathnames rel (asdf:system-source-directory :cl-xml-vocabularies)))

(defun xml-escape (s)
  (with-output-to-string (o)
    (loop for c across (or s "")
          do (case c (#\& (write-string "&amp;" o)) (#\< (write-string "&lt;" o))
               (#\> (write-string "&gt;" o)) (#\" (write-string "&quot;" o))
               (t (write-char c o))))))

(defun anchor-order ()
  "The anchors, in the order the artefact carries them — notes first,
   then appendix A's sections in specification order. Taken from the
   artefact rather than listed here, so an anchor cannot be annotated
   without also being extracted."
  (let ((seen '()))
    (maphash (lambda (k v) (declare (ignore v)) (push k seen)) (val "*GRAMMAR-PROSE*"))
    ;; *GRAMMAR-PROSE* is a hash, so recover the artefact's order from
    ;; the registration list instead of trusting iteration order.
    (let ((ordered (val "*PROSE-ORDER*")))
      (append (remove-if-not (lambda (a) (member a seen :test #'string=)) ordered)
              (sort (set-difference seen ordered :test #'string=) #'string<)))))

(defun emit (&key (output "docs/xquery-grammar-annotated.xml"))
  (let* ((prose (val "*GRAMMAR-PROSE*"))
         (notes (val "*NOTE-IMPLEMENTATIONS*"))
         (findings (val "*FINDINGS*"))
         (catalogue (val "*GRAMMAR-NOTES*"))
         (path (repo output)))
    (ensure-directories-exist path)
    (with-open-file (s path :direction :output :if-exists :supersede
                            :external-format :utf-8)
      (format s "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%")
      (format s "<annotated-spec spec=\"XQuery 3.1\" source=\"xquery-rec31.xhtml\"~%")
      (format s "                anchors=\"~D\" decisions=\"~D\" findings=\"~D\"~%"
              (hash-table-count prose) (length notes) (length findings))
      (format s "                cross-references=\"~D\">~%"
              (let ((n 0))
                (maphash (lambda (k v) (declare (ignore k)) (incf n (getf v :inbound)))
                         (val "*ANCHOR-GRAPH*"))
                n))
      (dolist (anchor (anchor-order))
        (let* ((block (gethash anchor prose))
               (note (find anchor notes :key (lambda (n) (getf n :anchor)) :test #'string=))
               (cat (find anchor catalogue :key (lambda (c) (getf c :anchor)) :test #'string=))
               (fs (remove anchor findings :key (lambda (f) (getf f :anchor))
                                           :test (lambda (a b) (not (equal a b))))))
          (format s "  <anchor id=\"~A\" label=\"~A\"~@[ governs=\"~D\"~]>~%"
                  (xml-escape anchor) (xml-escape (car block))
                  (and cat (getf cat :governs)))
          (format s "    <spec>~A</spec>~%" (xml-escape (cdr block)))
          ;; The REC's own inbound cross-references. Read backwards from
          ;; a grammar note this is a reading list, and it is the part
          ;; of the document that a plain-text extraction throws away —
          ;; see findings.lisp, follow-the-anchor-graph-backwards.
          (let ((out (funcall (symbol-function (xq "REFERENCES-FROM")) anchor)))
            (when out
              (format s "    <references total=\"~D\">~%" (reduce #'+ out :key #'second))
              (dolist (r out)
                (format s "      <to target=\"~A\" count=\"~D\" annotated=\"~:[no~;yes~]\"/>~%"
                        (xml-escape (first r)) (second r) (third r)))
              (format s "    </references>~%")))
          (let ((refs (funcall (symbol-function (xq "READING-LIST-FOR")) anchor)))
            (when refs
              (format s "    <referenced-by total=\"~D\">~%"
                      (reduce #'+ refs :key #'cdr))
              (dolist (r refs)
                (format s "      <from section=\"~A\" count=\"~D\"/>~%"
                        (xml-escape (car r)) (cdr r)))
              (format s "    </referenced-by>~%")))
          (when note
            (format s "    <decision quote=\"~A\">~A</decision>~%"
                    (xml-escape (getf note :quote)) (xml-escape (getf note :decision)))
            (when (getf note :governs)
              (format s "    <governs>~{<production>~A</production>~}</governs>~%"
                      (mapcar #'xml-escape (getf note :governs)))))
          (dolist (f (reverse fs))
            (format s "    <finding name=\"~A\" kind=\"~(~A~)\" status=\"~(~A~)\">~%"
                    (xml-escape (getf f :name)) (getf f :kind) (getf f :status))
            (when (getf f :spec-says)
              (format s "      <says>~A</says>~%" (xml-escape (getf f :spec-says))))
            (format s "      <statement>~A</statement>~%" (xml-escape (getf f :finding)))
            (when (getf f :evidence)
              (format s "      <evidence>~A</evidence>~%" (xml-escape (getf f :evidence))))
            (when (getf f :consequence)
              (format s "      <consequence>~A</consequence>~%"
                      (xml-escape (getf f :consequence))))
            (format s "    </finding>~%"))
          (format s "  </anchor>~%")))
      ;; The reltable: every edge between two annotated anchors, both
      ;; ends present. The REC publishes no such table; it is derived
      ;; from the links it does publish, which is what `simulate
      ;; bidirectionality' comes to for a document that is a tree with
      ;; one-way pointers.
      (let ((rels (funcall (symbol-function (xq "RELTABLE")))))
        (format s "  <reltable edges=\"~D\" closed=\"~:[no~;yes~]\">~%"
                (length rels)
                (null (funcall (symbol-function (xq "CHECK-GRAPH-CLOSURE")))))
        (dolist (r rels)
          (format s "    <rel from=\"~A\" to=\"~A\" count=\"~D\"/>~%"
                  (xml-escape (first r)) (xml-escape (second r)) (third r)))
        (format s "  </reltable>~%"))
      (format s "</annotated-spec>~%"))
    (format t "~&wrote ~A~%" path)
    path))

(defun render (&key (input "docs/xquery-grammar-annotated.xml")
                    (output "docs/xquery-grammar-annotated.xhtml"))
  "Through bin/cl-xslt — the engine renders the annotation of the
   specification it was generated from."
  (let ((cmd (format nil "~A -xsl:~A -s:~A -o:~A"
                     (namestring (repo "bin/cl-xslt"))
                     (namestring (repo "tools/xquery-annotated.xsl"))
                     (namestring (repo input)) (namestring (repo output)))))
    (format t "~&~A~%" cmd)
    (uiop:run-program cmd :output t :error-output t)
    (repo output)))
