;;;; saxon-real-workload.lisp — the engine against SaxonC-HE on REAL
;;;; documents and REAL stylesheets. On demand, not gated.
;;;;
;;;; WHY SEPARATE FROM tools/saxon-differential.lisp. That one is in the
;;;; gate and runs the hand corpus: 59 small cases, seconds. It would
;;;; NOT have caught the defect that prompted it. FINISH-WRAPPED-DOCUMENT
;;;; dropped every top-level PI and comment, and the hand corpus has
;;;; none — the fault only showed on a 3.3 MB WordprocessingML document
;;;; whose second line is `<?mso-application progid="Word.Document"?>`.
;;;; Small cases test the constructs you thought of; real documents
;;;; carry the ones you did not.
;;;;
;;;; NOT IN THE GATE because of runtime: nine cases over four 3–4 MB
;;;; WordprocessingML volumes is around a minute, where the whole gate
;;;; is thirty seconds. Same treatment the full 2,446-file scaffold
;;;; differential gets — gated at a stride, complete on demand.
;;;;
;;;; The corpus is OPTIONAL and lives OUTSIDE the tree: set
;;;; CL_XML_VOCABULARIES_WORKLOAD to a directory holding the documents,
;;;; the stylesheets and a `cases.sexp' of (label source stylesheet)
;;;; rows. Unset, or without a cases.sexp, the check reports SKIPPED
;;;; rather than failing. So is Saxon, which needs a native library.
;;;;
;;;; WHAT THESE CASES REACH THAT THE HAND CORPUS DOES NOT: whole
;;;; documents (top-level PIs and comments, DOCTYPE-free but
;;;; multi-namespace WordprocessingML); stylesheets written to do a job
;;;; rather than to test a construct; and an xsl:include CHAIN six deep
;;;; that both processors must resolve the same way.
;;;;
;;;; BOTH SERIALISERS ARE CHECKED, and that is the point of running
;;;; here rather than on small cases. The `tree' leg copies the piece
;;;; result out to cxml-stp (NAV:PIECE-MATERIALIZE-STP, dom-stp) and
;;;; serialises through cxml — until internal record of 2026-12-06 retired it, the `:tree'
;;;; result sink built that tree itself; `:pieces` builds a piece table and
;;;; serialises through PIECE-TO-XML-OCTETS with no cxml, stp or fxml
;;;; anywhere in it. The second is the one the dependency-free core
;;;; wants to ship, so it needs a reference implementation to answer
;;;; to, not just its own twin. On the largest identity case it is twice as
;;;; fast end to end — 1.0 s against 2.2 s — which is only worth
;;;; knowing because this suite establishes it gives the same answer.
;;;;
;;;; It is a DIFFERENTIAL first and a benchmark second. The timings are
;;;; free once the transforms have run and the ratio says whether a
;;;; performance change moved anything real — but a disagreement is the
;;;; finding, and a fast wrong answer is not progress.
;;;;
;;;; Canonical comparison, for the reason saxon-differential states:
;;;; two conformant processors may place equivalent namespace
;;;; declarations differently and C14N normalises that.
;;;;
;;;; TO RUN (about a minute):
;;;;
;;;;   sbcl --dynamic-space-size 12288 --non-interactive \
;;;;     --eval '(asdf:load-system :cl-xml-vocabularies/impl)' \
;;;;     --load tools/saxon-real-workload.lisp \
;;;;     --eval '(saxon-real-workload:check)'
;;;;
;;;; The heap size is not decoration: three 3–4 MB result trees and
;;;; their canonical forms coexist per case.

(unless (find-package "CL-XML-VOCABULARIES/XSLT")
  (asdf:load-system "cl-xml-vocabularies/impl"))

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

;;; The navigator backend for cxml-stp trees. /impl carries neither: not
;;; dom-stp since 2026-08-19, when /xslt dropped it in favour of the piece
;;; result tree, and not the cxml-stp library since 2026-10-02 (until then
;;; `cxml-stp:make-builder` read and parsed fine in an /impl image with no
;;; STP backend). Loading dom-stp brings both. The gap is invisible until the
;;; first nav: generic reaches an stp: node, which is why this is a
;;; separate, unconditional load rather than a clause inside the
;;; find-package guard above: a warm image holding /impl and not
;;; dom-stp is exactly the broken case.
(load-without-reload:load-without-reload "cl-xml-vocabularies/dom-stp")

(defpackage #:saxon-real-workload
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom)
                    (#:xslt #:cl-xml-vocabularies/xslt))
  (:export #:check #:*corpus* #:*cases* #:corpus-present-p))

(in-package #:saxon-real-workload)

(defparameter *corpus*
  (let ((dir (uiop:getenv "CL_XML_VOCABULARIES_WORKLOAD")))
    (and dir (plusp (length dir))
         (uiop:ensure-directory-pathname dir)))
  "The workload directory, from the environment variable
   CL_XML_VOCABULARIES_WORKLOAD; NIL when it is unset, and there is no
   default. The documents are not this project's to publish, so since
   2026-10-17 they live outside the tree: the directory holds the
   source documents, the stylesheets they are run through, and a
   `cases.sexp' naming the pairs (see *CASES*).")

(defparameter *identity*
  "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'>
     <xsl:template match='@*|node()'><xsl:copy><xsl:apply-templates select='@*|node()'/></xsl:copy></xsl:template>
   </xsl:stylesheet>"
  "The shape that found the PI defect, and the most demanding one: it
   copies every node, so nothing the source carries can be quietly
   left out.")

(defparameter *cases* nil
  "(label source stylesheet) rows, read from `cases.sexp' in *CORPUS* by
   READ-CASES; STYLESHEET is a file name in *CORPUS* or :IDENTITY.
   Include at least one stylesheet with an xsl:include chain: nothing
   else in any suite makes two processors agree on how a composed
   stylesheet resolves. The case table moved out of the tree with the
   documents it names (2026-10-17).")

(defun read-cases (manifest)
  "The case rows in MANIFEST: one list of (label source stylesheet),
   read with *READ-EVAL* off."
  (with-open-file (in manifest :external-format :utf-8)
    (with-standard-io-syntax
      (let ((*read-eval* nil)
            (*package* (find-package "SAXON-REAL-WORKLOAD")))
        (read in)))))

(defun corpus-present-p ()
  "True when *CORPUS* names a directory holding `cases.sexp'; loads
   *CASES* from it as a side effect."
  (let ((manifest (and *corpus*
                       (probe-file (merge-pathnames "cases.sexp" *corpus*)))))
    (when manifest
      (setf *cases* (read-cases manifest))
      t)))

(defun saxon-ready-p ()
  (handler-case
      (progn (load-without-reload:load-without-reload :saxon-xslt)
             (funcall (find-symbol "LOAD-SAXON-LIBRARIES" "SAXON-XSLT"))
             ;; SaxonC's processor leaves SIGCHLD at SIG_DFL: SBCL's handler
             ;; back at once (decision of 2026-11-15, internal record of 2026-11-16; as SAXON-DIFFERENTIAL's)
             (unwind-protect (funcall (find-symbol "MAKE-PROCESSOR" "SAXON-XSLT"))
               #-win32 (sb-sys:enable-interrupt sb-unix:sigchld #'sb-unix::sigchld-handler))
             t)
    (error () nil)))

(defun canonical (result)
  "RESULT in Canonical XML, or NIL if it is not parseable as XML.
   Takes a string (the cxml sink and Saxon both return one) or octets
   (PIECE-TO-XML-OCTETS returns those, and re-encoding them to a
   string only to decode again would be measuring the round trip)."
  (handler-case
      (nav:piece-to-c14n-octets
       (nav:pd-from-scaffold
        (nav:scaffold-parse
         (if (stringp result)
             (sb-ext:string-to-octets result :external-format :utf-8)
             result))))
    (error () nil)))

(defmacro timed (place &body body)
  `(let ((t0 (get-internal-real-time)))
     (setf ,place (progn ,@body))
     (round (* 1000 (- (get-internal-real-time) t0))
            internal-time-units-per-second)))

(defun identity-sheet-path ()
  "Written beside the corpus so a relative xsl:include would resolve
   against the same base the real stylesheets use."
  (let ((p (merge-pathnames "saxon-identity-generated.xsl" *corpus*)))
    (with-open-file (o p :direction :output :if-exists :supersede)
      (write-string *identity* o))
    p))

(defun compile-sheet (sheet-path)
  "Compile with :BASE-URI EXPLICITLY. CXML:PARSE-FILE leaves an empty
   STP base-uri, so a compile that omits this resolves xsl:include
   against the working directory — exactly the misdiagnosis
   compiler.lisp:1183 warns about, and what this suite reproduced on
   its first run against the six-deep include chain."
  (xslt::compile-stylesheet
   (cxml:parse sheet-path (cxml-stp:make-builder))
   :base-uri (make-pathname :defaults sheet-path :name nil :type nil)))

(defun stp-document-of (root)
  "The piece result ROOT as an STP document: NAV:PIECE-MATERIALIZE-STP's
   copy, whose top-level nodes sit under an `_xsl-result' wrapper, with
   them moved up to the document in order — the top-level PIs and comments
   a whole document carries kept, whitespace text (which a document cannot
   hold) dropped. The tree sink's wrapper promotion did this until
   internal record of 2026-12-06 retired it with xslt-stp."
  (let* ((doc (nav:piece-materialize-stp root))
         (wrapper (stp:document-element doc))
         (kids (stp:list-children wrapper))
         (element (find-if (lambda (k) (typep k 'stp:element)) kids)))
    (when element
      (dolist (k kids) (stp:detach k))
      (stp:replace-child doc wrapper element)
      (loop with at = (position element kids)
            for k in kids
            for i from 0
            unless (or (eq k element) (typep k 'stp:text))
              do (if (< i at)
                     (stp:insert-child-before doc k element)
                     (stp:append-child doc k))))
    doc))

(defun run-case (sheet-path source-path)
  "Run one (stylesheet, source) three ways and canonicalise each.
   Returns a plist: :TREE-MS :PIECE-MS :SAXON-MS :TREE-OK :PIECE-OK
   :ERRORS, where the -OK flags mean `agrees canonically with Saxon`.

   A fresh SCAFFOLD-PARSE per sink. Sharing one would be sound — a
   transform never rearranges its source — but it would also hide a
   sink that mutated what it read, and the timings would then be
   measuring one parse against none."
  (let (tree pieces saxon errs)
    (let* ((compiled (handler-case (compile-sheet sheet-path)
                       (error (e) (push (list :compile (princ-to-string e)) errs)
                         nil)))
           (tree-ms
             (timed tree
               (when compiled
                 (handler-case
                     ;; the piece result copied out to STP (dom-stp's exit,
                     ;; STP-DOCUMENT-OF) and written by cxml, the reference
                     ;; serialiser: the tree sink this leg once stood for is
                     ;; retired (internal record of 2026-12-06), and an unconverted piece result
                     ;; is not an STP node for STP:SERIALIZE
                     (stp:serialize
                      (stp-document-of
                       (xslt:transform-prepared compiled (nav:scaffold-parse source-path)
                                                :result-sink :pieces :finish :raw))
                      (cxml:make-string-sink))
                   (error (e) (push (list :tree (princ-to-string e)) errs) nil)))))
           (piece-ms
             (timed pieces
               (when compiled
                 (handler-case
                     ;; :FINISH :RAW because :DOCUMENT converts the
                     ;; piece table back into cxml-stp — measured at
                     ;; 34.7 s on VOL04 against 0.7 s to build it,
                     ;; which is the whole reason the conversion is a
                     ;; boundary and not a stage.
                     (nav:piece-to-xml-octets
                      (xslt:transform-prepared compiled (nav:scaffold-parse source-path)
                                               :result-sink :pieces :finish :raw))
                   (error (e) (push (list :pieces (princ-to-string e)) errs) nil)))))
           (saxon-ms
             (timed saxon
               (handler-case
                   (funcall (find-symbol "TRANSFORM-FILE" "SAXON-XSLT")
                            (namestring sheet-path) (namestring source-path))
                 (error (e) (push (list :saxon (princ-to-string e)) errs) nil)))))
      (let ((cs (and saxon (canonical saxon))))
        (list :tree-ms tree-ms :piece-ms piece-ms :saxon-ms saxon-ms
              :tree-ok (let ((c (and tree cs (canonical tree))))
                         (and c (equalp c cs)))
              :piece-ok (let ((c (and pieces cs (canonical pieces))))
                          (and c (equalp c cs)))
              :errors (nreverse errs))))))

(defun check (&key (verbose t))
  "Returns (values PASS FAIL). A case passes when both processors
   produced output and the canonical forms agree. A one-sided refusal
   is a FAILURE here, unlike the hand corpus — these are documents and
   stylesheets that do a real job, so either processor declining one
   is a finding."
  (cond
    ((not (corpus-present-p))
     (when verbose
       (format t "~&~%  ---- saxon real workload: SKIPPED (~:[CL_XML_VOCABULARIES_WORKLOAD is not set~;no cases.sexp in ~:*~A~]) ----~%"
               *corpus*))
     (values 0 0))
    ((not (saxon-ready-p))
     (when verbose
       (format t "~&~%  ---- saxon real workload: SAXON UNAVAILABLE ----~%"))
     (values 0 0))
    (t
     (let ((pass 0) (fail 0) (skipped 0)
           (identity-sheet (identity-sheet-path))
           (notes '()))
       (when verbose
         (format t "~&~%  ---- engine vs SaxonC-HE, REAL documents, canonical ----~%")
         (format t "  ~16A ~8@A ~8@A ~8@A   ~A~%"
                 "case" "tree" "pieces" "saxon" "agrees with saxon"))
       (dolist (row *cases*)
         (destructuring-bind (label source sheet) row
           (let ((src (probe-file (merge-pathnames source *corpus*)))
                 (xsl (if (eq sheet :identity)
                          identity-sheet
                          (probe-file (merge-pathnames sheet *corpus*)))))
             (if (not (and src xsl))
                 (incf skipped)
                 (let* ((r (run-case xsl src))
                        (ok (and (getf r :tree-ok) (getf r :piece-ok))))
                   (if ok (incf pass) (incf fail))
                   (when (getf r :errors) (push (cons label (getf r :errors)) notes))
                   (when verbose
                     (format t "  ~16A ~6Dms ~6Dms ~6Dms   tree ~A, pieces ~A~%"
                             label (getf r :tree-ms) (getf r :piece-ms) (getf r :saxon-ms)
                             (if (getf r :tree-ok) "yes" "NO")
                             (if (getf r :piece-ok) "yes" "NO"))))))))
       (when verbose
         (format t "  agreed ~D, disagreed ~D, skipped ~D~%" pass fail skipped)
         (dolist (n (reverse notes))
           (format t "    ~A~%" (car n))
           (dolist (e (cdr n))
             (format t "      ~A: ~A~%" (first e)
                     (let ((s (second e)))
                       (subseq s 0 (min 200 (length s))))))))
       (values pass fail)))))
