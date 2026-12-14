;;;; test/xmlconf-ceilings.lisp — the W3C XML Conformance Test Suite held by
;;;; the gate: the failing cases per edition, booked by NAME, judged both
;;;; ways (internal record of 2026-11-09, review H10, David's decision of 2026-11-09, 2026-11-09).
;;;;
;;;; WHY. The README's compliance rows — XML 1.0 + Namespaces 1,977 pass of
;;;; 1,992, XML 1.1 262 of 266 — were measured (tools/xmlconf.lisp, the x86-64 Linux machine X11
;;;; X0, 2026-10-15) and held by nothing: `xmlconf' did not occur in a gate
;;;; log. This suite runs tools/xmlconf.lisp's RUN (every applicable case
;;;; through the reader's three routes, about a second) and judges each
;;;; edition's failing cases against *XMLCONF-FAILING*: a failure no row
;;;; books is a REGRESSION, a booked case that passes is STALE (remove its
;;;; row), each red — the two-sided rule of the XSLT 3.0 ceiling cases and
;;;; gate-40. A not-wf case the reader ACCEPTS is named on its own line
;;;; whatever its booking: no parser should accept one (the catalogue's
;;;; words, tools/xmlconf.lisp's header).
;;;;
;;;; COUNTS. PASS the cases that pass, FAIL the red findings, SKIP the cases
;;;; the catalogue's applicability rules leave unrun (NAMESPACE="no", an
;;;; edition list without 5): not run, so neither pass nor fail. Without the
;;;; :xmlts corpus in the cache the suite is one SKIP, said so.

(in-package #:cl-xml-vocabularies/test)

(defparameter *xmlconf-failing*
  '((:xml-1.0
     ;; output-mismatch, one cause: the case is read, and its Second Canonical
     ;; Form has the white space between the children of an element the DTD
     ;; declares element-only, which the data model has not (below). ibm28v02,
     ;; ibm29v01 and ibm29v02 want a processing instruction of the DTD's as
     ;; well, which is no node either
     "valid-sa-044" "valid-sa-059" "valid-sa-092" "ext02" "not-sa01" "sa01"
     "ibm-invalid-P32-ibm32i04.xml" "ibm-invalid-P41-ibm41i02.xml"
     "ibm-valid-P01-ibm01v01.xml" "ibm-valid-P28-ibm28v02.xml"
     "ibm-valid-P29-ibm29v01.xml" "ibm-valid-P29-ibm29v02.xml"
     "ibm-valid-P43-ibm43v01.xml" "ibm-valid-P54-ibm54v02.xml"
     ;; false-reject, the reader's defect: a non-validating reader must accept
     ;; this invalid case, refused `scaffold: undefined entity "ent2"'. XML 1.0
     ;; §4.1 makes an undeclared entity a well-formedness error only `in a
     ;; document with only an internal DTD subset which contains no parameter
     ;; entity references', and this subset has one
     "rmt-e3e-13")
    (:xml-1.1
     ;; output-mismatch, the same cause
     "rmt-047" "rmt-049" "rmt-050" "rmt-051"))
  "Per edition column (tools/xmlconf.lisp VERSION-COLUMN), the cases booked
   to FAIL: 15 of XML 1.0's 1,992 run, 4 of XML 1.1's 266, the README's
   figures (re-measured 2026-11-09). A case fails when its verdict is
   neither :PASS nor :NOT-RUN. ARBITRATED by internal record of 2026-12-04: 18 are the data
   model's answer and no defect — XDM 3.1 §6.7.3 (Construction from an
   Infoset) makes character items whose [element content whitespace] is true
   no text node, the reader's %WHITESPACE-IGNORABLE-P — where the suite asks
   for every character of the document (XML 1.0 §2.10, White Space Handling);
   one, rmt-e3e-13, is the reader's.")

(defun judge-xmlconf (results &key (booked *xmlconf-failing*) (stream *standard-output*))
  "Judge RESULTS (tools/xmlconf.lisp RUN's plists) against BOOKED. Prints
   one line per edition column, every red finding and every not-wf
   false-accept; returns (values PASS FAIL SKIP)."
  (let ((pass 0) (fail 0) (skip 0))
    (dolist (column (remove-duplicates (append (mapcar #'first booked)
                                               (mapcar (lambda (r) (getf r :column)) results))))
      (let* ((mine (remove column results :key (lambda (r) (getf r :column)) :test-not #'eq))
             (failing (loop for r in mine
                            unless (member (getf r :verdict) '(:pass :not-run))
                              collect (getf r :id)))
             (wanted (rest (assoc column booked)))
             (unbooked (set-difference failing wanted :test #'string=))
             (stale (set-difference wanted failing :test #'string=))
             (not-run (count :not-run mine :key (lambda (r) (getf r :verdict))))
             (passing (count :pass mine :key (lambda (r) (getf r :verdict)))))
        (incf pass passing) (incf skip not-run)
        (incf fail (+ (length unbooked) (length stale)))
        (format stream "~&  xmlconf ~(~a~): run ~d, pass ~d, failing ~d (booked ~d), not run ~d~%"
                column (- (length mine) not-run) passing (length failing) (length wanted) not-run)
        (dolist (r mine)
          (when (eq (getf r :verdict) :false-accept)
            (format stream "~&    xmlconf ~(~a~): not-wf case ~a ACCEPTED~%" column (getf r :id))))
        (dolist (c (sort (copy-list unbooked) #'string<))
          (format stream "~&    xmlconf ~(~a~): ~a fails (~(~a~)), booked by no row of *XMLCONF-FAILING* — REGRESSION~%"
                  column c (getf (find c mine :key (lambda (r) (getf r :id)) :test #'string=) :verdict)))
        (dolist (c (sort (copy-list stale) #'string<))
          (format stream "~&    xmlconf ~(~a~): booked case ~a passes (or did not run) — STALE: remove its row~%"
                  column c))))
    (values pass fail skip)))

(defun run-xmlconf-ceilings (&key (stream *standard-output*))
  "The gate suite xmlconf-ceilings: tools/xmlconf.lisp's RUN over the cached
   :xmlts corpus, quietly, judged by JUDGE-XMLCONF. One SKIP, said, when the
   corpus is not in the cache."
  (let ((root (asdf:system-source-directory :cl-xml-vocabularies)))
    ;; the catalogue is read with cxml-stp, not the reader under test
    (unless (find-package "CXML-STP") (asdf:load-system "cxml-stp"))
    (unless (find-package "CORPUS-CACHE")
      (load (merge-pathnames "tools/corpus-cache.lisp" root)))
    (unless (find-package "XMLCONF")
      (load (merge-pathnames "tools/xmlconf.lisp" root)))
    (let ((catalog (handler-case (and (funcall (find-symbol "CATALOG" "XMLCONF")) t)
                     (error (e) (format stream "~&  xmlconf: skip 1 — the :xmlts corpus is not readable here (~a)~%"
                                        (let ((s (princ-to-string e))) (subseq s 0 (min 160 (length s)))))
                       nil))))
      (if catalog
          (judge-xmlconf (funcall (find-symbol "RUN" "XMLCONF") :stream (make-broadcast-stream))
                         :stream stream)
          (values 0 0 1)))))
