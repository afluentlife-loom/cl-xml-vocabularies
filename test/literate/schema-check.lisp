;;;; test/literate/schema-check.lisp — the literate XHTML format checked by
;;;; its two schemas, with this engine's own validators: the grammar
;;;; (tools/literate/literate.rnc, RELAX NG compact) and the rules
;;;; (tools/literate/literate.sch, Schematron).
;;;;
;;;; Three kinds of check:
;;;;   - every MANAGED file in the tree (a .xhtml beside its .lisp) is valid
;;;;     against both;
;;;;   - test/literate/base.xhtml, a small file with each kind of block, is
;;;;     valid against both — the positive control;
;;;;   - each fixture in test/literate/invalid/ fails EXACTLY as *EXPECTED*
;;;;     says: a grammar- fixture is refused by the grammar, any other is
;;;;     valid against the grammar and fails precisely the Schematron
;;;;     assertions listed — so each assertion is shown able to fail, alone.

(defpackage #:literate-schema
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom)
                    (#:rng #:cl-xml-vocabularies/relaxng)
                    (#:sch #:cl-xml-vocabularies/schematron)
                    (#:ev #:cl-xml-vocabularies/eval))
  (:export #:check #:*expected*))

(in-package #:literate-schema)

(defparameter *here* (make-pathname :name nil :type nil :defaults #.(or *compile-file-truename* *load-truename*)))
(defparameter *root* (merge-pathnames "../../" *here*))

(defparameter *expected*
  '(("grammar-stray-element" . :grammar)
    ("grammar-missing-nl"    . :grammar)
    ("grammar-bad-prefix"    . :grammar)
    ;; documentation is untangled BY DEFINITION: a <p> claiming data-tangle is refused
    ("grammar-tangled-doc"   . :grammar)
    ("one-file"              "one-file")
    ("title-names-file"      "title-names-file")
    ("data-for-file"         "data-for-file")
    ;; TYPED IDS (2026-10-03; tools/typed-id/): the section id is retired,
    ;; a definition's address is its code's xml:id
    ("grammar-missing-xml-id" . :grammar)
    ("xml-id-typed"          "xml-id-is-typed-identity")
    ("id-mirror"             "id-is-xml-id")
    ;; a duplicated identity duplicates the typed id derived from it
    ("unique-identity"       "unique-identity" "xml-id-unique")
    ("package"               "package")
    ("anonymous-order"       "anonymous-order")
    ("form-start"            "form-start")
    ("heading"               "heading")
    ("no-trailing-space"     "no-trailing-space")
    ("no-edge-newline"       "no-edge-newline")
    ("separated"             "separated")
    ;; pinned blocks (repin.xsl): an include of anything but text is no pin
    ("grammar-bad-pin"       . :grammar)
    ("pin-address"           "pin-address")
    ;; a pin to no commit has no text, so the form it should begin with is absent too
    ("pin-resolves"          "form-start" "pin-resolves")
    ("pin-whole"             "pin-whole"))
  "Fixture name -> :GRAMMAR, or the Schematron assertion ids it must fail.")

(defun root-element (path)
  (find :element (nav:child-nodes (nav:parse-file-with-base-uri path)) :key #'nav:node-type))

(defun failed-ids (svrl)
  "The sorted, distinct ids of the failed assertions in SVRL."
  (let ((v (ev:evaluate-xpath
            "sort(distinct-values(//Q{http://purl.oclc.org/dsdl/svrl}failed-assert/@id ! string(.)))"
            :environment (ev:make-environment :context-item svrl))))
    (if (listp v) v (list v))))

(defun managed-files ()
  "Every .xhtml in the tree with a .lisp of the same name beside it."
  (remove-if-not (lambda (x) (probe-file (make-pathname :type "lisp" :defaults x)))
                 (append (directory (merge-pathnames "tools/**/*.xhtml" *root*))
                         (directory (merge-pathnames "src/**/*.xhtml" *root*))
                         (directory (merge-pathnames "test/**/*.xhtml" *root*)))))

(defparameter *pin-commit* "f4d450e1"
  "The commit tools/script-pin-check.xhtml's blocks are pinned to — on main,
   and holding every one of its definitions. Moved from 7ac0f539 when PINS-P
   learned the closed registry (2026-10-24): all eleven re-pinned to the one
   commit, so the pin cycle below still reproduces the file byte for byte.
   Moved from 6adf26d0 when PINS-P learned the derived registry (internal record of 2026-11-22,
   2026-11-22): all twelve, DERIVED-REGISTRY-P the twelfth.")

(defun %unpin (xhtml)
  "XHTML with every code block written INLINE — its own tangled text, by an
   absorb.xsl replace per block: what an edit does to one block, done to all."
  (let ((edits (with-output-to-string (o)
                 (write-string "<edits>" o)
                 (loop for (id . text) in (literate:tangle-records xhtml)
                       when (find #\# id)
                         do (let* ((body (string-right-trim '(#\Newline) text))
                                   (nl (- (length text) (length body))))
                              (format o "<replace for=\"~a\" nl=\"~d\">~a</replace>"
                                      (literate::%xml id) nl (literate::%cdata body))))
                 (write-string "</edits>" o))))
    (literate::%xsl "absorb.xsl" xhtml "edits" edits)))

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "../../tools/load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(defun xinclude-block-texts (xhtml-path)
  "The text of each code block with a data-for in XHTML-PATH, in document
   order, after the ENGINE's XInclude resolves it — rev: hrefs through the
   URI-scheme handlers, fragid under parse=\"text/x-lisp\" through rev-uri's
   fragment interpreter. Independent of tangle.xsl, which resolves a pin
   with unparsed-text. The resolved document is the engine's own (a piece
   document since internal record of 2026-11-25), walked by the navigator in document order;
   it was read through fxml.dom until internal record of 2026-11-25."
  (load-without-reload:load-without-reload "cl-xml-vocabularies/xinclude")
  (let ((doc (uiop:symbol-call :cl-xml-vocabularies/xinclude :resolve-file xhtml-path))
        (texts '()))
    (labels ((code-block-p (node)
               (and (equal (nav:namespace-uri node) "http://www.w3.org/1999/xhtml")
                    (equal (nav:local-name node) "code")
                    (find-if (lambda (a)
                               (and (equal (nav:local-name a) "data-for")
                                    (member (nav:namespace-uri a) '(nil "") :test #'equal)))
                             (nav:attributes node))))
             (walk (node)
               (when (and (eq (nav:node-type node) :element) (code-block-p node))
                 (push (with-output-to-string (o)
                         (dolist (c (nav:child-nodes node))
                           (when (eq (nav:node-type c) :text)
                             (write-string (nav:string-value c) o))))
                       texts))
               (mapc #'walk (nav:child-nodes node))))
      (walk doc))
    (nreverse texts)))

(defun repin-results ()
  "((OK . LABEL) …): the pin cycle on the one managed file — unpin it, pin it
   again, pin to a commit that does not exist, pin after an edit."
  (let* ((managed (merge-pathnames "tools/script-pin-check.xhtml" *root*))
         (pinned (uiop:read-file-string managed :external-format :utf-8))
         (sha (uiop:symbol-call :rev-uri :canonical-commit "cl-xml-vocabularies" *pin-commit*))
         (count-of (lambda (x e) (literate::%count-xpath x e)))
         (inline (%unpin pinned))
         (repinned (literate:canonicalize (literate::%xsl "repin.xsl" inline "commit" sha)))
         (nowhere (literate:canonicalize
                   (literate::%xsl "repin.xsl" inline "commit" (make-string 40 :initial-element #\0))))
         (edited (literate:canonicalize
                  (literate::%xsl "absorb.xsl" inline "edits"
                                  "<edits><replace for=\"tools/script-pin-check.lisp#package(script-pins)\" nl=\"2\"><![CDATA[(defpackage #:script-pins (:use #:cl))]]></replace></edits>")))
         (edited-pinned (literate:canonicalize (literate::%xsl "repin.xsl" edited "commit" sha))))
    (list
     (cons (= 12 (funcall count-of pinned "count(//h:code[xi:include])"))
           "tools/script-pin-check.xhtml: its 12 blocks are pinned")
     (cons (equal (xinclude-block-texts managed)
                  (loop for (id . text) in (literate:tangle-records pinned)
                        when (find #\# id) collect (string-right-trim '(#\Newline) text)))
           "the engine's XInclude (rev: href, text/x-lisp fragid) and tangle.xsl give every pin the same text")
     (cons (and (zerop (funcall count-of inline "count(//h:code[xi:include])"))
                (string= (literate:tangle inline) (literate:tangle pinned)))
           "unpinned (every block inline): no pins, the same tangle")
     (cons (string= repinned pinned)
           "re-pinned to its commit: byte-identical to the pinned file")
     (cons (string= nowhere (literate:canonicalize inline))
           "pinned to a commit that does not exist: nothing pinned, nothing else changed")
     (cons (and (= 11 (funcall count-of edited-pinned "count(//h:code[xi:include])"))
                (= 1 (funcall count-of edited-pinned
                              "count(//h:code[@data-for = 'tools/script-pin-check.lisp#package(script-pins)'][not(xi:include)])")))
           "after an edit: the edited block stays inline (the commit lacks it), the other 11 pin"))))

(defun check (&key verbose)
  "(values PASS FAIL)."
  ;; The schemas as LITERATE judges by them — one compilation, not a second
  ;; copy here: the grammar includes typed-id.rnc (a resolver is needed),
  ;; and the rules are literate.sch AND typed-id.sch.
  (destructuring-bind (grammar &rest rule-sets) (literate::%schemas)
    (let ((pass 0) (fail 0))
      (labels ((note (ok fmt &rest args)
                 (if ok (incf pass) (incf fail))
                 (when (or verbose (not ok)) (format t "~&  ~:[FAIL~;ok  ~] ~?~%" ok fmt args)))
               (grammar-ok (p) (rng:validate grammar (root-element p)))
               (rule-failures (p)
                 (sort (remove-duplicates
                        (loop for rules in rule-sets append (failed-ids (sch:validate rules p)))
                        :test #'string=)
                       #'string<))
               (valid (p label)
                 (let ((g (grammar-ok p)) (r (rule-failures p)))
                   (note (and g (null r)) "~a: ~:[REFUSED BY THE GRAMMAR~;grammar~]~@[; FAILS ~{~a~^ ~}~]" label g r))))
        (let ((managed (managed-files)))
          (note managed "~d managed file(s) found" (length managed))
          (dolist (m managed) (valid m (enough-namestring m *root*))))
        (valid (merge-pathnames "base.xhtml" *here*) "base.xhtml (positive control)")
        (dolist (r (handler-case (repin-results)
                     (error (e) (list (cons nil (format nil "the pin cycle raised: ~a" e))))))
          (note (car r) "~a" (cdr r)))
        (loop for (name . want) in *expected*
              for p = (merge-pathnames (format nil "invalid/~a.xhtml" name) *here*)
              do (if (eq want :grammar)
                     (note (not (grammar-ok p)) "~a: refused by the grammar" name)
                     (let ((g (grammar-ok p)) (got (rule-failures p)))
                       (note (and g (equal got (sort (copy-list want) #'string<)))
                             "~a: ~:[REFUSED BY THE GRAMMAR, ~;~]fails ~{~a~^ ~}~@[ (expected ~{~a~^ ~})~]"
                             name g got (unless (equal got (sort (copy-list want) #'string<)) want)))))
        ;; every fixture on disk is in the table, and every table entry on disk
        (let* ((on-disk (mapcar #'pathname-name (directory (merge-pathnames "invalid/*.xhtml" *here*))))
               (listed (mapcar #'car *expected*))
               (stray (set-difference on-disk listed :test #'string=))
               (missing (set-difference listed on-disk :test #'string=)))
          (note (and (null stray) (null missing)) "fixtures match *EXPECTED*~@[; UNLISTED ~{~a~^ ~}~]~@[; MISSING ~{~a~^ ~}~]" stray missing)))
      (format t "~&  literate schema: ~d pass, ~d fail~%" pass fail)
      (values pass fail))))
