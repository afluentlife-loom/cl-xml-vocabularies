;;;; tools/literate/experiments.lisp — a FUNCTION DOCUMENT as a notebook
;;;; with honest state.  PILOT (play/lit-experiments, 2026-10-03).
;;;;
;;;; A function document (experiments/contains.xhtml) holds one definition's
;;;; VARIANTS as sibling sections and its CELLS: forms written with the value
;;;; they expect.  RUN loads every variant into a package of its OWN — never
;;;; the public symbol, so a differential run rebinds nothing anyone else
;;;; calls — evaluates every cell against every variant, and RECORDs each
;;;; result with the digest of the variant text it ran against.  STALE then
;;;; answers, without running anything, which recorded results no longer
;;;; describe their variant.
;;;;
;;;; An ASSEMBLY (experiments/assembly.xhtml) chooses one variant per function
;;;; by XInclude xpointer; ASSEMBLE resolves it and runs the unchanged
;;;; literate/tangle.xsl over the result.

;; DIGEST reads sb-md5. It worked in the MCP image only because something
;; else had loaded it; a cold load stopped at READ (measured 2026-10-04).

(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  ;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a
  ;; system loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
  (cl:load (cl:merge-pathnames "../load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-md5)
  ;; the engine it drives, too: it is a tool no system names, and the MCP
  ;; image only ever had these loaded already (a cold load then stopped at
  ;; READ on the XSLT package)
  (load-without-reload:load-without-reload "cl-xml-vocabularies/xslt")
  (load-without-reload:load-without-reload "cl-xml-vocabularies/xinclude"))

(defpackage #:lit-experiments
  (:use #:cl)
  (:export #:variants #:cells #:run #:record #:stale #:assemble #:call))

(in-package #:lit-experiments)

(defvar *here*
  (make-pathname :name nil :type nil :defaults #.(or *compile-file-truename* *load-truename*)))

(defun %slurp (p) (uiop:read-file-string p))
(defun %spit (p s) (with-open-file (o p :direction :output :if-exists :supersede) (write-string s o)) p)
(defun %chars (s) (coerce s '(simple-array character (*))))

(defun %doc (text) (cl-xml-vocabularies/dom:parse-xml (%chars text)))

(defun %node (source)
  "SOURCE as a document node: a path (string or pathname) is read and parsed;
   anything else is taken to be a node already — a scratch pad's live DOM."
  (if (or (stringp source) (pathnamep source)) (%doc (%slurp source)) source))

(defun %xpath (node expr)
  "EXPR over NODE as a list of strings; `h:' is the XHTML namespace."
  (let ((v (cl-xml-vocabularies/eval:evaluate-xpath
            (uiop:frob-substrings expr '("h:") "Q{http://www.w3.org/1999/xhtml}")
            :environment (cl-xml-vocabularies/eval:make-environment :context-item node))))
    (mapcar #'princ-to-string (if (listp v) v (list v)))))

(defun digest (text)
  (format nil "~(~{~2,'0x~}~)" (coerce (sb-md5:md5sum-string text :external-format :utf-8) 'list)))

(defun variants (doc-path)
  "((ID . CODE-TEXT) ...) in document order."
  (let ((d (%node doc-path)))
    (mapcar (lambda (id) (cons id (first (%xpath d (format nil "string(//h:section[@id='~a']/h:pre/h:code)" id)))))
            (%xpath d "//h:section[@class='variant']/@id/string()"))))

(defun cells (doc-path)
  "((ID EXPECT FORM-TEXT) ...) in document order."
  (let ((d (%node doc-path)))
    (mapcar (lambda (id)
              (list id
                    (first (%xpath d (format nil "string(//h:section[@id='~a']/@data-expect)" id)))
                    (first (%xpath d (format nil "string(//h:section[@id='~a']/h:pre/h:code)" id)))))
            (%xpath d "//h:section[@class='cell']/@id/string()"))))

(defun %function-name (doc-path)
  "contains, from body/@data-function's identity."
  (let ((id (first (%xpath (%node doc-path) "string(//h:body/@data-function)"))))
    (subseq id (1+ (position #\: id :from-end t)) (position #\) id :from-end t))))

(defun %package-name (scope fn variant)
  "LIT-EXP/SCOPE/FN/VARIANT. SCOPE is the pad's session (its data-scratch
   stamp) or `doc' for an unstamped document, so two sessions' pads of one
   function never share — or delete — each other's packages."
  (string-upcase (format nil "lit-exp/~a/~a/~a" scope fn variant)))

(defun %package (scope fn variant)
  "A fresh package per (scope, function, variant). Re-running deletes and
   remakes it, so a variant never sees its previous self."
  (let ((name (%package-name scope fn variant)))
    (when (find-package name) (delete-package name))
    (make-package name :use '(#:cl))))

(defun %eval-in (pkg text)
  (let ((*package* pkg))
    (eval (read-from-string text))))

(defun call (scope fn variant &rest args)
  "Call VARIANT of FN, as loaded for SCOPE (a session id, or \"doc\"), from
   the REPL: the AI's handle on one experiment."
  (apply (find-symbol (string-upcase fn) (%package-name scope fn variant)) args))

(defun run (doc-path)
  "Every cell against every variant: ((CELL VARIANT DIGEST VALUE VERDICT) ...).
   A cell that signals records the condition's class as its value, and fails."
  (let* ((fn (%function-name doc-path))
         (cells (cells doc-path))
         (scope (or (first (%xpath (%node doc-path) "//h:body/@data-scratch/string()")) "doc")))
    (loop for (vid . code) in (variants doc-path)
          for pkg = (%package scope fn vid)
          for d = (digest code)
          do (%eval-in pkg code)
          nconc (loop for (cid expect form) in cells
                      for value = (handler-case (let ((*package* pkg)) (prin1-to-string (%eval-in pkg form)))
                                    (error (c) (format nil "#<~a>" (type-of c))))
                      collect (list cid vid d value (if (string= value expect) "pass" "fail"))))))

(defun %xml-attr (s) (uiop:frob-substrings (uiop:frob-substrings (uiop:frob-substrings s '("&") "&amp;") '("<") "&lt;") '("\"") "&quot;"))

(defun %transform (name node &rest params)
  "experiments/NAME over NODE, PARAMS a plist of name and string value: the
   result TREE (a document node), so a pad stays a DOM between operations."
  (cl-xml-vocabularies/xslt:transform
   (%doc (%slurp (merge-pathnames (concatenate 'string "experiments/" name) *here*)))
   node
   :parameters (loop for (k v) on params by #'cddr collect (cons k v))
   :build-tree t))

(defun record (doc rows)
  "DOC (a path or a node) with ROWS written into its cells through
   experiments/record.xsl — a NEW node; nothing is written to disk. A scratch
   pad replaces its DOM with this; the file it may be saved to is SAVE's
   business, not RECORD's."
  (let* ((at (multiple-value-bind (s mi h d mo y) (decode-universal-time (get-universal-time) 0)
               (format nil "~d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0dZ" y mo d h mi s)))
         (xml (format nil "<results at=\"~a\">~{~a~}</results>" at
                      (loop for (c v dg val verdict) in rows
                            collect (format nil "<row cell=\"~a\" variant=\"~a\" digest=\"~a\" value=\"~a\" verdict=\"~a\"/>"
                                            c v dg (%xml-attr val) verdict)))))
    (%transform "record.xsl" (%node doc) "results" xml)))

(defun stale (doc-path)
  "((CELL VARIANT) ...) whose recorded digest is not the digest of the
   variant's CURRENT text — answered from the document alone, no run."
  (let ((d (%node doc-path)))
    (loop for (vid . code) in (variants doc-path)
          for now = (digest code)
          nconc (loop for cell in (%xpath d (format nil "//h:tr[@data-variant='~a'][@data-digest != '~a']/ancestor::h:section[@class='cell']/@id/string()" vid now))
                      collect (list cell vid)))))

(defun assemble (assembly-path)
  "The tangled text of ASSEMBLY-PATH: XInclude resolved (each xpointer picks a
   variant), then literate/tangle.xsl over the result. Refuses, BEFORE
   resolving, an include whose target is a scratch pad — under a scratch/
   directory or stamped data-scratch — since a pad saved anywhere else would
   arrive with an xml:base tangle.xsl cannot tell from source."
  (let ((asm (pathname assembly-path)))
    ;; An assembly DECLARES its target on its root (html/@data-tangle): that
    ;; declaration is how it is discovered as a literate source, so one that
    ;; makes none is refused rather than tangled anonymously. tangle.xsl
    ;; checks the blocks against it (LIT0003).
    (unless (%xpath (%node asm) "/h:html/@data-tangle/string()")
      (error "LIT0002: ~a declares no tangle target (html/@data-tangle)" (file-namestring asm)))
    (dolist (href (%xpath (%node asm) "//Q{http://www.w3.org/2001/XInclude}include/@href/string()"))
      (let ((target (merge-pathnames href asm)))
        (when (or (member "scratch" (rest (pathname-directory target)) :test #'string=)
                  (and (probe-file target)
                       (%xpath (%node target) "//h:body/@data-scratch/string()")))
          (error "LIT0001: a scratch pad is not a tangle input: ~a includes ~a" (file-namestring asm) target))))
    (let* ((doc (cl-xml-vocabularies/xinclude:resolve-file asm))
           (ss (%doc (%slurp (merge-pathnames "tangle.xsl" *here*))))
           (out (cl-xml-vocabularies/xslt:transform-to-string ss doc)))
      (apply #'concatenate 'string
             (loop for rec in (uiop:split-string out :separator (string (code-char #xE001)))
                   for us = (position (code-char #xE000) rec)
                   when us collect (subseq rec (1+ us)))))))
