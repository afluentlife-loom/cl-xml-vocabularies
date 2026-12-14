;;;; scanner-source-driver.lisp — the streaming source and the typed
;;;; delivery, checked against the paths they are meant to replace.
;;;;
;;;; TWO ORACLES, and neither is a restatement of the code under test:
;;;;
;;;;   1. The TREE event source. It walks a materialised document and
;;;;      hands out strings; the scanner source scans bytes off disk
;;;;      and hands out borrowed runs. Same query, same document, so
;;;;      any difference in the answers is a defect in the new source.
;;;;      This is the c14n scan-vs-tree discipline applied to a
;;;;      different pair.
;;;;
;;;;   2. XN:PARSE-XNUM, for :typed. The fast byte path may only ever
;;;;      return what the slow string path returns — the invariant
;;;;      stated in typed-delivery.lisp — so every accepted answer is
;;;;      compared against the value the ordinary parser produces from
;;;;      the same characters.
;;;;
;;;; Oracle 2 exists because oracle 1 is not enough: both event sources
;;;; feed the SAME conversion code, so they agree with each other about
;;;; a conversion bug. That is the shared-blind-spot limit that the
;;;; lone-dot bug demonstrated on 2026-08-20 — a differential finds
;;;; disagreements, never a misconception both sides hold. Provenance,
;;;; not repetition, is what makes an oracle worth having.
;;;;
;;;; FILES THE SCANNER REFUSES (DTD internal-subset entities) are
;;;; counted and reported, never silently skipped: a suite that
;;;; quietly drops what it cannot do reports a pass rate for a corpus
;;;; it did not run.

(in-package #:cl-xml-vocabularies/test)

(defparameter *scanner-source-queries*
  '("//item" "//text" "//name" "//price" "//quantity" "//@id" "//@category"
    "//listitem" "//emph" "//keyword" "//parlist" "//description"
    "//incategory/@category" "//mail/date" "//person/name")
  "Queries chosen to land on the corpora actually present: element
   selections with text, with prose, with numbers, and attributes.")

(defparameter *scanner-source-demands*
  '(nil "xs:integer" "xs:double" "xs:boolean"))

(defun %xs-sym (name)
  (let ((s (find-symbol name "CL-XML-VOCABULARIES/XPATH-STREAM")))
    (unless (and s (fboundp s))
      (error "xpath-stream symbol ~a is missing" name))
    s))

(defun %xs-run (source query-text &key (deliver :string-value) as)
  (let* ((compile-fn (%xs-sym "COMPILE-STREAM-QUERY"))
         (run-fn (%xs-sym "RUN-STREAM-QUERY"))
         (streamable-p (%xs-sym "QUERY-STREAMABLE-P"))
         (note (find-symbol "STREAMABILITY-NOTE" "CL-XML-VOCABULARIES/XPATH-STREAM"))
         (q (handler-bind ((condition (lambda (c)
                                        (when (and note (typep c note))
                                          (muffle-warning c)))))
              (funcall compile-fn query-text))))
    (when (funcall streamable-p q)
      (funcall run-fn q source :deliver deliver :as as))))

(defun %scanner-takes-p (file)
  "(values ACCEPTED-P REASON) — does the scanner accept FILE at all?
   Probed through the production source with a no-op consumer, so the
   probe cannot disagree with the thing it is gating. REASON is the
   error's own message, truncated, or NIL when accepted.

   Reporting the REASON rather than a single count matters: this
   driver used to lump every refusal under one `DTD ents' label,
   which meant a scanner bug with no relation to DTDs at all (a
   missing default method for XML-PROCESSING-INSTRUCTION, fixed
   2026-08-20 — any document containing a comment AND a PI failed to
   stream) was silently counted as expected DTD scope rather than
   reported as the regression it was. A refusal tally that cannot
   distinguish its own bugs from known scope is not a safety net."
  (handler-case
      (progn (funcall (%xs-sym "MAP-EVENTS")
                      (funcall (%xs-sym "MAKE-SCANNER-EVENT-SOURCE") file)
                      (lambda (ev) (declare (ignore ev))))
             (values t nil))
    (error (e) (values nil (subseq (princ-to-string e) 0 (min 58 (length (princ-to-string e))))))))

(defun run-scanner-source-conformance (&key (limit 120) verbose)
  "(values pass fail) — scanner source against tree source, and the
   typed fast path against the ordinary parser. The XT-Speedo corpus is
   the harness's own: it grants the parse trust (DOM:*TRUST-EXTERNAL* NIL
   by default since decision of 2026-11-21, internal record of 2026-11-21)."
  (let* ((cl-xml-vocabularies/dom:*trust-external* t)
         (files (directory (corpus-cache:corpus-root :xt-speedo "data/**/*.xml")))
         (all-files files)
         (files (if (and limit (> (length files) limit)) (subseq files 0 limit) files))
         (pass 0) (fail 0) (compared 0) (unparseable 0) (refused 0)
         (refusal-reasons (make-hash-table :test 'equal))
         (typed-checked 0) (samples '()))
    (if (null files)
        ;; No corpus on this checkout — say so rather than reporting a
        ;; vacuous green.
        (progn (format t "~&=== scanner source: NO CORPUS (test/XT-Speedo absent) ===~%")
               (values 0 0))
        (progn
          (dolist (f files)
            (let ((tree (handler-case (nav:parse-xml f) (error () nil))))
              (multiple-value-bind (takes-p reason) (%scanner-takes-p f)
               (cond
                ((null tree) (incf unparseable))
                ((not takes-p)
                 (incf refused)
                 (incf (gethash reason refusal-reasons 0)))
                (t
                 (incf compared)
                 (dolist (q *scanner-source-queries*)
                   ;; Oracle 1: the two sources must agree exactly.
                   (let ((a (handler-case (%xs-run (funcall (%xs-sym "MAKE-TREE-EVENT-SOURCE") tree) q)
                              (error (e) (list :err (princ-to-string e)))))
                         (b (handler-case (%xs-run (funcall (%xs-sym "MAKE-SCANNER-EVENT-SOURCE") f) q)
                              (error (e) (list :err (princ-to-string e))))))
                     (if (equal a b)
                         (incf pass)
                         (progn (incf fail)
                                (when (< (length samples) 8)
                                  (push (format nil "~a ~a: tree ~s vs scan ~s"
                                                (file-namestring f) q a b)
                                        samples)))))
                   (dolist (as *scanner-source-demands*)
                     (let ((a (handler-case (%xs-run (funcall (%xs-sym "MAKE-TREE-EVENT-SOURCE") tree)
                                                     q :deliver :typed :as as)
                                (error (e) (list :err (princ-to-string e)))))
                           (b (handler-case (%xs-run (funcall (%xs-sym "MAKE-SCANNER-EVENT-SOURCE") f)
                                                     q :deliver :typed :as as)
                                (error (e) (list :err (princ-to-string e))))))
                       (incf typed-checked)
                       (if (equal a b)
                           (incf pass)
                           (progn (incf fail)
                                  (when (< (length samples) 8)
                                    (push (format nil "~a ~a as=~a: tree ~s vs scan ~s"
                                                  (file-namestring f) q as a b)
                                          samples))))))))))))
          ;; Oracle 2: the fast byte path against PARSE-XNUM directly,
          ;; on every lexical form the corpora contain — over the WHOLE
          ;; corpus, not the query differential's slice. DIRECTORY
          ;; returns the docbook prose sets first, so running this on
          ;; the first 120 files checked 106 numeric runs and read as a
          ;; green suite; the numeric documents (xmark, xsltmark) are
          ;; further down the list. Scanning all of them costs under a
          ;; second and is the difference between a real check and a
          ;; vacuous one.
          (multiple-value-bind (p2 f2 n2) (run-typed-invariant-check all-files)
            (incf pass p2) (incf fail f2)
            (format t "~&~%=== scanner source vs tree source ===~%")
            (format t "  files compared            ~6D~%" compared)
            (format t "  unparseable (both)        ~6D~%" unparseable)
            (format t "  scanner REFUSED             ~6D   <- cannot stream these at all~%" refused)
            (let (rs) (maphash (lambda (k v) (push (cons k v) rs)) refusal-reasons)
              (dolist (r (sort rs #'> :key #'cdr))
                (format t "    ~4D  ~a~%" (cdr r) (car r))))
            (format t "  typed comparisons         ~6D~%" typed-checked)
            (format t "  fast-vs-parser checks     ~6D~%" n2)
            (format t "  pass ~D, fail ~D~%" pass fail)
            (dolist (s (reverse samples)) (format t "    x  ~a~%" s))
            (when verbose (format t "  (queries: ~{~a~^ ~})~%" *scanner-source-queries*))
            (format t "=====================================~%"))
          (values pass fail)))))

(defun run-typed-invariant-check (files)
  "(values pass fail n) — for every text run in FILES, if BYTES->ATOMIC
   accepts it then its value must EQUAL what PARSE-XNUM makes of the
   same characters. This is the governing invariant, checked directly
   rather than through a query."
  (let ((pass 0) (fail 0) (n 0)
        (b->a (%xs-sym "BYTES->ATOMIC")))
    (dolist (f files)
      (handler-case
          (nav:scaffold-emit-events
           f (make-instance 'typed-invariant-handler
                            :check (lambda (buf a b)
                                     (multiple-value-bind (v ok) (funcall b->a buf a b nil)
                                       (when ok
                                         (incf n)
                                         (let* ((s (sb-ext:octets-to-string
                                                    (coerce (subseq buf a b)
                                                            '(simple-array (unsigned-byte 8) (*)))
                                                    :external-format :utf-8))
                                                (slow (xn:parse-xnum s)))
                                           ;; EQL, not =, so an integer
                                           ;; answered where the parser
                                           ;; gives a double is a FAIL.
                                           (if (eql v slow) (incf pass) (incf fail))))))))
        (error () nil)))
    (values pass fail n)))

(defun run-stream-namespace-conformance (&key verbose)
  "(values pass fail) — the strict/lenient namespace dispatch stream-
   fold-symbols-2026-08 ported into RUN-STREAM-QUERY (mirroring
   APPLY-STEP's own eval.lisp:5820-5854 three-arm rule), checked
   against TWO independent oracles: the tree event source's own
   answer (same query, same document — an old-fashioned differential)
   AND the full tree EVALUATOR's EVALUATE-XPATH (an oracle the fold
   does not share code with at all, unlike the tree event source,
   which walks the same DOM:CHILD-NODES/DOM:LOCAL-NAME the evaluator
   does — the shared-blind-spot caveat this file's header states for
   oracle 1 does not apply to oracle 2).

   Uses test/xslt30-test/report/all-test-xsl.xml, not the XT-Speedo
   corpus the rest of this driver runs against: it is the corpus
   where the divergence this arc exists to fix is LIVE, not
   hypothetical — the local name `template` occurs in NINE distinct
   namespaces there (9,078 in the real XSL/Transform namespace plus
   16 scattered across invented test namespaces), so a bare query and
   a strict one are REQUIRED to disagree, and by exactly the amount
   this pin asserts. A corpus without that property could not tell a
   correct strict/lenient split from a fold that ignores namespaces
   entirely — both would just report the bare count twice."
  (let* ((path (corpus-cache:corpus-root :xslt30-test "report/all-test-xsl.xml"))
         (pass 0) (fail 0) (samples '()))
    (flet ((check (label expected actual)
             (if (equal expected actual)
                 (incf pass)
                 (progn (incf fail)
                        (push (format nil "~a: expected ~s, got ~s" label expected actual)
                              samples)))))
      (if (not (probe-file path))
          (progn (format t "~&=== stream namespace conformance: NO CORPUS (~a absent) ===~%" path)
                 (values 0 0))
          (let* ((doc (handler-case (nav:parse-file-with-base-uri path) (error () nil))))
            (if (null doc)
                (progn (incf fail) (values 0 1))
                (let ((tree-src (funcall (%xs-sym "MAKE-TREE-EVENT-SOURCE") doc))
                      (scan-src (funcall (%xs-sym "MAKE-SCANNER-EVENT-SOURCE") path))
                      (env (xeval:make-environment :context-item doc)))
                  ;; Bare query: the name `template' in NO namespace — the
                  ;; same name as //Q{}template, and all three routes must
                  ;; agree on it. Until 2026-09-28 (symbol-identity-node-
                  ;; tests) a bare name matched in ANY namespace and this
                  ;; pinned 9094 — the 9078 real xsl:template plus the 16
                  ;; impostors; the corpus has no no-namespace `template',
                  ;; so the answer is now the Q{} form's.
                  (let ((tree-eval (length (xeval:evaluate-xpath "//template" :environment env))))
                    (check "bare //template: the no-namespace name, = //Q{}template"
                           (length (xeval:evaluate-xpath "//Q{}template" :environment env))
                           tree-eval)
                    (check "bare //template: fold/tree-source vs tree-evaluator"
                           tree-eval (length (%xs-run tree-src "//template")))
                    (check "bare //template: fold/scanner-source vs tree-evaluator"
                           tree-eval (length (%xs-run scan-src "//template"))))
                  ;; Strict query: NEW coverage. 9078 is the same
                  ;; measurement's other half — the real xsl:template
                  ;; count, with the 16 cross-namespace impostors
                  ;; excluded.
                  (let* ((q "//Q{http://www.w3.org/1999/XSL/Transform}template")
                         (tree-eval (length (xeval:evaluate-xpath q :environment env))))
                    (check "strict Q{}: tree-evaluator count" 9078 tree-eval)
                    (check "strict Q{}: fold/tree-source vs tree-evaluator"
                           tree-eval (length (%xs-run tree-src q)))
                    (check "strict Q{}: fold/scanner-source vs tree-evaluator"
                           tree-eval (length (%xs-run scan-src q))))
                  ;; An unresolvable prefix is a static error (XPST0081)
                  ;; on the tree side; the fold must decline to
                  ;; classify the query as streamable at all, rather
                  ;; than silently treating the prefix as unbound-
                  ;; means-any-namespace (the FAILURE MODE this arc's
                  ;; own scope was written to avoid: an unbound prefix
                  ;; matching too much, not too little).
                  (check "unresolved prefix: fold rejects (not streamable)"
                         :not-streamable
                         (funcall (%xs-sym "QUERY-VERDICT")
                                  (handler-case
                                      (funcall (%xs-sym "COMPILE-STREAM-QUERY") "//bogus:template")
                                    (error () :not-streamable))))
                  ;; A resolved prefix, supplied via :NAMESPACES, must
                  ;; answer identically to the Q{} form above — the
                  ;; two are the same static fact spelled two ways.
                  (check "resolved prefix via :namespaces == Q{} form"
                         (%xs-run tree-src "//Q{http://www.w3.org/1999/XSL/Transform}template")
                         (funcall (%xs-sym "RUN-STREAM-QUERY")
                                  (funcall (%xs-sym "COMPILE-STREAM-QUERY") "//xsl:template"
                                          :namespaces '(("xsl" . "http://www.w3.org/1999/XSL/Transform")))
                                  tree-src))
                  ;; Backend matrix: the matcher's three arms against
                  ;; the three tree-source families. The corpus checks
                  ;; above exercise the EQ arm only through the SLICE
                  ;; backend (parse-file) — a PIECE document (what a
                  ;; transform emits: PN-NAME-SYMBOL, dictionary
                  ;; symbol, the eq arm's other citizen) and a
                  ;; CXML-STP tree (no symbol accessor at all, so the
                  ;; local+URI-memo fallback arm) each take a
                  ;; different route through STEP-MATCHES-P, and
                  ;; before 2026-08-22's review neither had ever been
                  ;; run. NOTE: cxml-stp, not fxml.stp — FXML.STP
                  ;; nodes are not navigator citizens (no NODE-TYPE
                  ;; method; discovered by probing with the wrong
                  ;; parser during that review).
                  (let ((ns-xml "<r xmlns:w='urn:w'><p>PLAIN</p><w:p>NAMESPACED</w:p></r>"))
                    (flet ((matrix (label doc)
                             (let ((src (funcall (%xs-sym "MAKE-TREE-EVENT-SOURCE") doc)))
                               (check (format nil "~a: strict Q{urn:w}p" label)
                                      '("NAMESPACED") (%xs-run src "/r/Q{urn:w}p"))
                               (check (format nil "~a: strict Q{}p" label)
                                      '("PLAIN") (%xs-run src "/r/Q{}p"))
                               ;; bare p is Q{}p — a NAME, not a namespace
                               ;; wildcard (it matched both until 2026-09-28)
                               (check (format nil "~a: bare p is the no-namespace p" label)
                                      '("PLAIN") (%xs-run src "/r/p")))))
                      (matrix "piece tree source"
                              (xslt:transform
                               (nav:parse-xml "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'><xsl:mode on-no-match='shallow-copy'/></xsl:stylesheet>")
                               (nav:parse-xml ns-xml)))
                      (matrix "cxml-stp tree source"
                              (cxml:parse ns-xml (cxml-stp:make-builder)))))
                  (format t "~&~%=== stream fold: strict/lenient namespace dispatch ===~%")
                  (format t "  pass ~D, fail ~D~%" pass fail)
                  (dolist (s (reverse samples)) (format t "    x  ~a~%" s))
                  (when verbose (format t "  corpus: ~a~%" (file-namestring path)))
                  (format t "=====================================~%")
                  (values pass fail))))))))

(defclass typed-invariant-handler ()
  ((check :initarg :check :reader tih-check)))

(defmethod nav:xml-start-element ((h typed-invariant-handler) p l u ns at &optional s)
  (declare (ignore p l u ns at s)))
(defmethod nav:xml-end-element ((h typed-invariant-handler) p l u &optional s)
  (declare (ignore p l u s)))
(defmethod nav:xml-text-run ((h typed-invariant-handler) run)
  (multiple-value-bind (buf a b) (nav:run-bytes run)
    (funcall (tih-check h) buf a b)))
