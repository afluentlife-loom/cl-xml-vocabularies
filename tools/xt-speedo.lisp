;;;; xt-speedo.lisp — Saxonica's XT-Speedo benchmark catalogue, run
;;;; through this engine and through SaxonC-HE in one process.
;;;;
;;;; XT-Speedo (test/XT-Speedo, Saxonica, added 2026-08-18) is a
;;;; catalogue of 130 XSLT transformations — docbook, xsltmark, xmark,
;;;; maps, regexes, MusicXML, XQuery-in-XSLT — each a stylesheet, a
;;;; source and ONE XPath assertion over the output. Its own drivers are
;;;; Java / .NET / C++; this file is the Common Lisp driver, in the shape
;;;; tools/saxon-real-workload.lisp established: on demand, not gated,
;;;; both processors in one image, and a differential FIRST — the
;;;; assertion is evaluated by OUR XPath over BOTH outputs, so a case
;;;; where the two engines disagree about the assertion is a finding
;;;; before it is a timing.
;;;;
;;;; WHAT IS TIMED. File-to-file on both sides: for us, scaffold parse
;;;; + compile + transform onto pieces + serialise; for Saxon,
;;;; TRANSFORM-FILE (which compiles too). Best of RUNS for both, so a
;;;; JIT-warm Saxon and a GC-cold us are treated alike. Our stage split
;;;; (parse / compile / transform / serialise) is recorded per case for
;;;; the profile that follows a bad ratio.
;;;;
;;;; VERDICTS, per XT-Speedo's own vocabulary: `success` (assertion
;;;; true), `wrong answer` (transform ran, assertion false), `failure`
;;;; (an error). Per engine. A case where OUR assertion evaluator
;;;; cannot parse the assertion is `assert-error` and counts against
;;;; nobody's transform.
;;;;
;;;; TO RUN (minutes, depending on --skip):
;;;;
;;;;   sbcl --dynamic-space-size 12288 --non-interactive \
;;;;     --eval '(asdf:load-system :cl-xml-vocabularies/impl)' \
;;;;     --load tools/xt-speedo.lisp \
;;;;     --eval '(xt-speedo:run)'
;;;;
;;;;   (xt-speedo:run :only "xsltmark")      ; name regex
;;;;   (xt-speedo:run :runs 1 :timeout 30)   ; quicker
;;;;   (xt-speedo:run :without-saxon t)      ; ours alone

(unless (find-package "CL-XML-VOCABULARIES/XSLT")
  (asdf:load-system "cl-xml-vocabularies/impl"))

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record plan-0606, decision 1023)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

;;; The navigator backend for cxml-stp trees. /impl pulls in cxml-stp
;;; itself — so `cxml-stp:make-builder` reads and parses fine — but it
;;; has NOT carried dom-stp since 2026-08-19, when /xslt dropped it in
;;; favour of the piece result tree. The gap is invisible until the
;;; first nav: generic reaches an stp: node, which is why this is a
;;; separate, unconditional load rather than a clause inside the
;;; find-package guard above: a warm image holding /impl and not
;;; dom-stp is exactly the broken case.
(load-without-reload:load-without-reload "cl-xml-vocabularies/dom-stp")

;;; WHICH TREE AM I BENCHMARKING?
;;;
;;; This file is loaded by PATH, but the SYSTEM it measures is resolved
;;; by ASDF, and those are two different questions the moment anyone
;;; works in a git worktree: `~/quicklisp/local-projects/` is on the
;;; default source registry and a worktree under it is not, so ASDF
;;; answers with the main checkout while the driver, the catalogue and
;;; the data all come from the worktree.
;;;
;;; Measured 2026-08-19, the hard way: a full run reported that the
;;; day's optimisation had changed nothing — because the system under
;;; test was four commits behind and did not contain it. The numbers
;;; were real, reproducible, and about the wrong tree. Nothing in the
;;; output said so.
;;;
;;; A benchmark that silently measures something other than what you
;;; are editing is worse than no benchmark. So: say which tree, every
;;; run, and refuse outright when it is not the one this file came from.
(let* ((this (directory-namestring
              (or *load-truename* *compile-file-truename* #P"./")))
       (system (namestring (asdf:system-source-directory :cl-xml-vocabularies)))
       ;; tools/ sits directly under the system root
       (expected (namestring (merge-pathnames "../" this))))
  (format t "~&  xt-speedo: driver from ~a~%             system from ~a~%" expected system)
  (unless (string= (namestring (truename expected)) (namestring (truename system)))
    (error "~&xt-speedo: REFUSING TO RUN — the driver and the system under test are ~
            different trees.~%  driver:  ~a~%  system:  ~a~%~
            ASDF resolved the system elsewhere (a worktree is not on the default ~
            source registry). Pin it, e.g.:~%~%  ~
            (asdf:initialize-source-registry~%    '(:source-registry (:directory \"~a\") ~
            :inherit-configuration))~%~%  before loading the system."
           expected system expected)))

(defpackage #:xt-speedo
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom)
                    (#:xslt #:cl-xml-vocabularies/xslt)
                    (#:xeval #:cl-xml-vocabularies/eval))
  (:export #:run #:cases #:*data*))

(in-package #:xt-speedo)

;; CORPUS-CACHE:CORPUS-ROOT below must be readable: this file is LOADed,
;; not a component of a system that could declare the dependency.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (load-without-reload:load-without-reload "cl-xml-vocabularies/corpora"))

(defparameter *data*
  (corpus-cache:corpus-root :xt-speedo "data/"))

(defun catalog-path () (merge-pathnames "catalog.xml" *data*))

(defun xp (expr node)
  (xeval:evaluate-xpath expr :environment (xeval:make-environment :context-item node)))

(defstruct (case* (:conc-name case-))
  name version stylesheet source schema assert)

(defun cases (&key only)
  "The catalogue as CASE* structs, optionally filtered by a name regex."
  (let* ((doc (nav:parse-xml (catalog-path)))
         (all (loop for tc in (xp "//*:test-case" doc)
                    collect (make-case*
                             :name (xp "string(@name)" tc)
                             :version (xp "string(@xslt-version)" tc)
                             :stylesheet (xp "string(*:test/*:stylesheet/@file)" tc)
                             :source (xp "string(*:test/*:source/@file)" tc)
                             :schema (let ((s (xp "string(*:test/*:schema/@file)" tc)))
                                       (and (plusp (length s)) s))
                             :assert (string-trim '(#\Space #\Newline #\Tab #\Return)
                                                  (xp "string(*:result/*:assert)" tc))))))
    (if only
        (remove-if-not (lambda (c) (cl-ppcre:scan only (case-name c))) all)
        all)))

(defmacro timed ((var) &body body)
  "Bind VAR to the milliseconds BODY took; return BODY's value."
  (let ((t0 (gensym)) (v (gensym)))
    `(let* ((,t0 (get-internal-real-time))
            (,v (progn ,@body)))
       ;; Tenths of a millisecond: half the xsltmark cases run in
       ;; under a millisecond on both engines, and a whole-ms clock
       ;; reported them as 0 vs 1 — a ratio of nothing.
       (setf ,var (/ (round (* 10000 (- (get-internal-real-time) ,t0))
                            internal-time-units-per-second)
                     10.0))
       ,v)))

(defun saxon-ready-p ()
  (handler-case
      (progn (load-without-reload:load-without-reload :saxon-xslt)
             (funcall (find-symbol "LOAD-SAXON-LIBRARIES" "SAXON-XSLT"))
             ;; SaxonC's processor leaves SIGCHLD at SIG_DFL: SBCL's handler
             ;; back at once (decision 492, internal record plan-0312; as SAXON-DIFFERENTIAL's)
             (unwind-protect (funcall (find-symbol "MAKE-PROCESSOR" "SAXON-XSLT"))
               (sb-sys:enable-interrupt sb-unix:sigchld #'sb-unix::sigchld-handler))
             t)
    (error () nil)))

(defun assert-holds-p (assertion output)
  "OUTPUT (string or octets) reparsed with the scaffold; ASSERTION's
   effective boolean value over it. Returns :true / :false /
   (:assert-error msg) / (:unparseable msg)."
  (let ((doc (handler-case
                 (nav:scaffold-parse (if (stringp output)
                                         (sb-ext:string-to-octets output :external-format :utf-8)
                                         output))
               (error (e) (return-from assert-holds-p
                            (list :unparseable (princ-to-string e)))))))
    (handler-case
        (if (cl-xml-vocabularies/fn:effective-boolean-value (xp assertion doc)) :true :false)
      (error (e) (list :assert-error (princ-to-string e))))))

(defun validated-source (doc c)
  "DOC, the parsed source of case C — validated STRICT against the
   case's <schema> when it names one, so its nodes carry their type
   annotations. That is what XT-Speedo's own schema-aware drivers do
   (SaxonEEDriver: SCHEMA_VALIDATION_MODE \"strict\" when the case has a
   schema), and what parttime-sa.xsl tests for: a source that is not
   schema-element(score-partwise) ends in xsl:message terminate=\"yes\"
   \"Input has not been validated!\" (musicxml-tests-101/-102, XTMM9000
   until 2026-10-11, when this driver read the schema and did nothing).
   In a vocabulary scope of its own, as the XSLT 3.0 driver's
   VALIDATE-SOURCE-DOCUMENT walks an environment's schemas, and through
   the same ports; a violation is the case's failure, not hidden."
  (let ((schema (case-schema c)))
    (if (null schema)
        doc
        (let* ((cl-xml-vocabularies/xsd:*vocabulary-scope*
                 (cl-xml-vocabularies/xsd:make-vocabulary-scope))
               (vocabulary (cl-xml-vocabularies/xsd:walk-xsd-pathname
                            (merge-pathnames schema *data*)))
               (violations (cl-xml-vocabularies/xsd:validate-instance
                            doc (list vocabulary)
                            :mode :strict
                            :annotate (xslt::schema-validation-annotate-hook)
                            :mark-insignificant-whitespace
                            (xslt::schema-validation-insignificant-whitespace-hook))))
          (when violations
            (error "source validation against ~A failed:~{~%  ~A~}" schema violations))
          doc))))

(defun run-ours (c runs)
  "(values verdict best-ms stages output error) — file-to-file, best
   of RUNS. STAGES is a plist of the best run's parse/compile/
   transform/serialise ms."
  (let ((sheet (merge-pathnames (case-stylesheet c) *data*))
        (src (and (plusp (length (case-source c)))
                  (merge-pathnames (case-source c) *data*)))
        (best nil) (best-stages nil) (output nil))
    (handler-case
        (progn
          (dotimes (i runs)
            (let (p-ms c-ms t-ms s-ms out)
              ;; The stylesheet through OUR reader. Until 2026-08-19 this
              ;; was cxml:parse into STP — so every XT-Speedo timing of
              ;; "ours" included an STP parse of the stylesheet, and the
              ;; STP navigator had to be loaded for the benchmark to run
              ;; at all. Neither is true of the engine any more.
              (let* ((sheet-doc (nav:parse-file-with-base-uri sheet))
                     (base (make-pathname :defaults sheet :name nil :type nil))
                     ;; Seventeen cases (regex, map) have NO source and
                     ;; start at the named template `main`, as XT-Speedo's
                     ;; own drivers run them (-it:main). Those go through
                     ;; TRANSFORM with :initial-template — its compile is
                     ;; inside the transform timing, and the stage split
                     ;; says so with :compile 0.
                     (source (if src
                                 (timed (p-ms) (validated-source (nav:scaffold-parse src) c))
                                 (progn (setf p-ms 0.0) nil)))
                     (compiled (if src
                                   (timed (c-ms) (xslt::compile-stylesheet sheet-doc :base-uri base))
                                   (progn (setf c-ms 0.0) nil)))
                     (raw (timed (t-ms)
                            (if src
                                (xslt:transform-prepared compiled source
                                                         :result-sink :pieces :finish :raw)
                                (multiple-value-bind (r cmp)
                                    (xslt:transform sheet-doc sheet-doc
                                                    :initial-template "main"
                                                    :base-uri base
                                                    :result-sink :pieces :finish :raw)
                                  (setf compiled cmp)
                                  r)))))
                (setf out (timed (s-ms)
                            (xslt:serialize-result raw (xslt::xslt-stylesheet-output-spec compiled)
                                                   compiled)))
                (let ((total (+ p-ms c-ms t-ms s-ms)))
                  (when (or (null best) (< total best))
                    (setf best total
                          best-stages (list :parse p-ms :compile c-ms :transform t-ms :serialise s-ms)
                          output out))))))
          (let ((verdict (assert-holds-p (case-assert c) output)))
            (values (case verdict (:true :success) (:false :wrong-answer) (t verdict))
                    best best-stages output nil)))
      (error (e) (values :failure best best-stages output (princ-to-string e))))))

(defun run-saxon (c runs)
  "(values verdict best-ms output error) via SaxonC-HE's TRANSFORM-FILE."
  (let ((sheet (namestring (merge-pathnames (case-stylesheet c) *data*)))
        (src (and (plusp (length (case-source c)))
                  (namestring (merge-pathnames (case-source c) *data*))))
        (best nil) (output nil))
    ;; The SaxonC shim exposes TRANSFORM-FILE (stylesheet, source) and
    ;; nothing that starts at a named template, so a source-less case
    ;; is honestly UNSUPPORTED-BY-SHIM on the Saxon side rather than a
    ;; failure of Saxon's.
    (unless src (return-from run-saxon (values :unsupported-by-shim nil nil nil)))
    (handler-case
        (progn
          (dotimes (i runs)
            (let (ms)
              (let ((out (timed (ms) (funcall (find-symbol "TRANSFORM-FILE" "SAXON-XSLT") sheet src))))
                (when (or (null best) (< ms best))
                  (setf best ms output out)))))
          (let ((verdict (assert-holds-p (case-assert c) output)))
            (values (case verdict (:true :success) (:false :wrong-answer) (t verdict))
                    best output nil)))
      (error (e) (values :failure best output (princ-to-string e))))))

(defun run (&key only (runs 3) (timeout 120) without-saxon (verbose t))
  "Run the catalogue. Prints one line per case and a summary; returns
   the list of result plists so a caller can keep them."
  (let* ((cs (cases :only only))
         (saxon (and (not without-saxon) (saxon-ready-p)))
         (results '())
         (n 0))
    (when verbose
      (format t "~&~%  ---- XT-Speedo: ~D case~:P, best of ~D, ~:[ours only~;ours vs SaxonC-HE~] ----~%"
              (length cs) runs saxon)
      (format t "  ~34A ~8@A ~8@A ~6@A  ~A~%" "case" "ours ms" "saxon ms" "ratio" "verdicts (ours / saxon)"))
    (dolist (c cs)
      (incf n)
      (multiple-value-bind (ov oms stages oout oerr)
          ;; a case that timed out runs AGAIN, once, after a full GC, and
          ;; that run is its verdict and its time: the budget measures the
          ;; case, not the host's load (internal record plan-0729 item 5)
          (handler-case (sb-ext:with-timeout timeout (run-ours c runs))
            (sb-ext:timeout ()
              (sb-ext:gc :full t)
              (handler-case (multiple-value-bind (v ms st out err)
                                (sb-ext:with-timeout timeout (run-ours c 1))
                              (values v ms st out (format nil "~@[~a; ~]re-run alone after a timeout" err)))
                (sb-ext:timeout () (values :timeout nil nil nil "timeout, and again re-run alone")))))
        (declare (ignore oout))
        (multiple-value-bind (sv sms sout serr)
            (if saxon
                (handler-case (sb-ext:with-timeout timeout (run-saxon c runs))
                  (sb-ext:timeout () (values :timeout nil nil "timeout")))
                (values :skipped nil nil nil))
          (declare (ignore sout))
          (let ((row (list :name (case-name c) :ours ov :ours-ms oms :stages stages
                           :saxon sv :saxon-ms sms :ours-error oerr :saxon-error serr)))
            (push row results)
            (when verbose
              (format t "  ~34A ~8@A ~8@A ~6@A  ~A / ~A~@[  [~A]~]~%"
                      (case-name c)
                      (if oms (format nil "~,1F" oms) "-") (if sms (format nil "~,1F" sms) "-")
                      (if (and oms sms) (format nil "~,2Fx" (/ (max oms 0.1) (max sms 0.1))) "-")
                      (verdict-string ov) (verdict-string sv)
                      (and oerr (subseq oerr 0 (min 90 (length oerr))))))))))
    (setf results (nreverse results))
    (when verbose (summary results saxon))
    results))

(defun verdict-string (v)
  (cond ((keywordp v) (string-downcase (symbol-name v)))
        ((consp v) (format nil "~(~A~)" (car v)))
        (t (princ-to-string v))))

(defun summary (results saxon)
  (flet ((count-of (key verdict)
           (count-if (lambda (r) (eq (getf r key) verdict)) results)))
    (format t "~&  ---- summary ----~%")
    (format t "  ours : ~D success, ~D wrong-answer, ~D failure, ~D timeout, ~D other~%"
            (count-of :ours :success) (count-of :ours :wrong-answer)
            (count-of :ours :failure) (count-of :ours :timeout)
            (count-if (lambda (r) (not (member (getf r :ours) '(:success :wrong-answer :failure :timeout)))) results))
    (when saxon
      (format t "  saxon: ~D success, ~D wrong-answer, ~D failure, ~D timeout, ~D unsupported-by-shim~%"
              (count-of :saxon :success) (count-of :saxon :wrong-answer)
              (count-of :saxon :failure) (count-of :saxon :timeout)
              (count-of :saxon :unsupported-by-shim))
      ;; The ratio summary over cases BOTH succeeded on: geometric mean,
      ;; and the count on each side of parity, so one 20x case cannot
      ;; hide behind twenty at 1.1x or the reverse.
      (let* ((both (remove-if-not (lambda (r) (and (eq (getf r :ours) :success)
                                                   (eq (getf r :saxon) :success)
                                                   (getf r :ours-ms) (getf r :saxon-ms)))
                                  results))
             ;; A 0.1 ms floor on both sides: a case neither engine can
             ;; time is not evidence either way, and log(0) is not a mean.
             (ratios (mapcar (lambda (r) (/ (max (getf r :ours-ms) 0.1)
                                            (max (getf r :saxon-ms) 0.1)))
                             both)))
        (when ratios
          (format t "  ~D cases both succeed: geometric-mean ratio ~,2Fx; ours faster on ~D, within 2x on ~D, over 5x on ~D~%"
                  (length ratios)
                  (exp (/ (reduce #'+ (mapcar #'log ratios)) (length ratios)))
                  (count-if (lambda (x) (< x 1)) ratios)
                  (count-if (lambda (x) (<= x 2)) ratios)
                  (count-if (lambda (x) (> x 5)) ratios)))))))
