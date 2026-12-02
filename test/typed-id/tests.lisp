;;;; test/typed-id/tests.lisp — typed ids (rev-uri:encode-pointer /
;;;; decode-pointer; tools/typed-id/typed-id.{rnc,sch}), against oracles that
;;;; are not the encoder:
;;;;
;;;;   CELLS    known encodings, the digest form, refusals;
;;;;   TREE     every pointer in src/ tools/ test/: the LISP encoder and the
;;;;            XPATH encoder (the expression the Schematron uses) agree —
;;;;            two implementations of one rule — and decoding gives the
;;;;            pointer back; distinct pointers get distinct ids;
;;;;   GRAMMAR  typed-id.rnc accepts every encoded id but the ordinals;
;;;;   RULES    typed-id.sch: a matching block passes; a wrong xml:id, an id
;;;;            that does not mirror it, a duplicate each fail their rule;
;;;;            a version (data-digest) is checked as pointer@digest.

(defpackage #:typed-id-tests
  (:use #:cl)
  (:local-nicknames (#:rng #:cl-xml-vocabularies/relaxng)
                    (#:sch #:cl-xml-vocabularies/schematron)
                    (#:dom #:cl-xml-vocabularies/dom)
                    (#:ev #:cl-xml-vocabularies/eval))
  (:export #:run))

(in-package #:typed-id-tests)

(defvar *pass* 0)
(defvar *fail* 0)

(defun check (label ok &optional detail)
  (if ok (incf *pass*) (incf *fail*))
  (format t "~&  ~:[x~;+~]  ~a~@[ — ~a~]~%" ok label (unless ok detail)))

(defun root () (asdf:system-source-directory :cl-xml-vocabularies))

(defun parse (text) (dom:parse-xml (coerce text '(simple-array character (*)))))

(defun xml-escape (s)
  (with-output-to-string (o)
    (loop for c across s
          do (case c (#\& (write-string "&amp;" o)) (#\< (write-string "&lt;" o))
                   (#\" (write-string "&quot;" o)) (t (write-char c o))))))

(defparameter +xpath-encode+
  "string-join(for $c in string-to-codepoints(string(.)) return if (matches(codepoints-to-string($c), '^[A-Za-z0-9.\\-]$')) then codepoints-to-string($c) else concat('_', $c, '_'), '')"
  "The XPath encoder — the expression typed-id.sch computes, over a context
   string.")

(defun failed-ids (svrl)
  (let ((v (ev:evaluate-xpath "//Q{http://purl.oclc.org/dsdl/svrl}failed-assert/@id ! string(.)"
                              :environment (ev:make-environment :context-item svrl))))
    (if (listp v) v (list v))))

(defun tree-pointers ()
  "((FILE . POINTER) …) over src/ tools/ test/."
  (let ((root (root)) (out '()))
    (dolist (line (remove "" (uiop:split-string (rev-uri::git root "ls-files" "src" "tools" "test") :separator (string #\Newline))
                          :test #'string=))
      (when (and (> (length line) 5) (string= ".lisp" line :start2 (- (length line) 5)))
        (dolist (p (ignore-errors (rev-uri:form-pointers (uiop:read-file-string (merge-pathnames line root)))))
          (push (cons line p) out))))
    (nreverse out)))

(defun run ()
  "(values PASS FAIL)."
  (setf *pass* 0 *fail* 0)
  (format t "~&--- typed ids ---~%")
  ;; CELLS
  (check "variable(script-pins::*exempt*) → variable_40_script-pins_58__58__42_exempt_42__41_"
         (equal (rev-uri:encode-pointer "variable(script-pins::*exempt*)")
                "variable_40_script-pins_58__58__42_exempt_42__41_"))
  (check "a version: pointer@digest, the @ as _64_, decoded back to both"
         (let ((id (rev-uri:encode-pointer "function(p::f)" :digest "a1b2")))
           (and (equal id "function_40_p_58__58_f_41__64_a1b2")
                (multiple-value-bind (p d) (rev-uri:decode-pointer id) (and (equal p "function(p::f)") (equal d "a1b2"))))))
  (check "decode refuses a stray _ and a text that is no typed pointer"
         (and (handler-case (progn (rev-uri:decode-pointer "function_40_p_x") nil) (rev-uri:rev-error () t))
              (handler-case (progn (rev-uri:decode-pointer "hello") nil) (rev-uri:rev-error () t))))
  ;; TREE
  (let* ((pairs (tree-pointers))
         (pointers (remove-duplicates (mapcar #'cdr pairs) :test #'string=))
         (doc (parse (format nil "<ps>~{<p>~a</p>~}</ps>" (mapcar #'xml-escape pointers))))
         (xpath (let ((v (ev:evaluate-xpath (format nil "//p ! ~a" +xpath-encode+)
                                            :environment (ev:make-environment :context-item doc))))
                  (if (listp v) v (list v))))
         (lisp (mapcar #'rev-uri:encode-pointer pointers))
         (disagree (loop for p in pointers for a in lisp for b in xpath unless (equal a b) collect p))
         (unround (loop for p in pointers for id in lisp unless (equal (ignore-errors (rev-uri:decode-pointer id)) p) collect p)))
    (check "the Lisp and the XPath encoder agree on every pointer in the tree"
           (and (null disagree) (= (length lisp) (length xpath)) (> (length pointers) 10000))
           (format nil "~d of ~d differ, first ~s" (length disagree) (length pointers) (first disagree)))
    (check "every pointer decodes back from its id"
           (null unround) (format nil "~d, first ~s" (length unround) (first unround)))
    (check "distinct pointers, distinct ids (injective)"
           (= (length (remove-duplicates lisp :test #'string=)) (length pointers)))
    ;; GRAMMAR
    (let* ((grammar (rng::compile-compact (uiop:read-file-string (merge-pathnames "tools/typed-id/typed-id.rnc" (root)))))
           (named (remove-if (lambda (p) (and (> (length p) 6) (string= "form(" p :end2 5)
                                              (every #'digit-char-p (subseq p 5 (1- (length p))))))
                             pointers))
           (valid (lambda (ids) (rng:validate grammar (dom:document-element
                                                       (parse (format nil "<typed-ids>~{<id xml:id=\"~a\"/>~}</typed-ids>" ids)))))))
      (check "typed-id.rnc accepts every named definition's id in the tree"
             (funcall valid (mapcar #'rev-uri:encode-pointer named)) (format nil "~d ids" (length named)))
      (check "… and a version's id"
             (funcall valid (list (rev-uri:encode-pointer "function(p::f)" :digest "0f3a"))))
      (check "… but not an ordinal (form(3)), today's section-id style, or an unknown scheme"
             (and (not (funcall valid (list (rev-uri:encode-pointer "form(3)"))))
                  (not (funcall valid (list "variable.script-pins...exempt..")))
                  (not (funcall valid (list "bogus_40_x_41_")))))))
  ;; RULES
  (let* ((rules (sch:compile-schematron (merge-pathnames "tools/typed-id/typed-id.sch" (root))))
         (good (rev-uri:encode-pointer "function(p::f)"))
         (doc (lambda (body) (parse (format nil "<doc>~a</doc>" body))))
         (fails (lambda (body) (sort (remove-duplicates (failed-ids (sch:validate rules (funcall doc body))) :test #'string=) #'string<))))
    (check "a block whose xml:id is its data-for's encoding, id mirroring it: no rule fails"
           (null (funcall fails (format nil "<code data-for=\"f.lisp#function(p::f)\" xml:id=\"~a\" id=\"~a\"/>" good good))))
    (check "a wrong xml:id fails xml-id-is-typed-identity"
           (equal (funcall fails "<code data-for=\"f.lisp#function(p::f)\" xml:id=\"function_40_p_58__58_g_41_\"/>")
                  '("xml-id-is-typed-identity")))
    (check "an id that does not mirror xml:id fails id-is-xml-id"
           (equal (funcall fails (format nil "<code data-for=\"f.lisp#function(p::f)\" xml:id=\"~a\" id=\"elsewhere\"/>" good))
                  '("id-is-xml-id")))
    (check "a duplicate xml:id fails xml-id-unique"
           (equal (funcall fails (format nil "<code data-for=\"f.lisp#function(p::f)\" xml:id=\"~a\"/><code data-for=\"f.lisp#function(p::f)\" xml:id=\"~a\"/>" good good))
                  '("xml-id-unique")))
    (check "a VERSION (data-digest) is checked as pointer@digest — and the bare id is then wrong"
           (and (null (funcall fails (format nil "<code data-for=\"f.lisp#function(p::f)\" data-digest=\"0f3a\" xml:id=\"~a\"/>"
                                             (rev-uri:encode-pointer "function(p::f)" :digest "0f3a"))))
                (equal (funcall fails (format nil "<code data-for=\"f.lisp#function(p::f)\" data-digest=\"0f3a\" xml:id=\"~a\"/>" good))
                       '("xml-id-is-typed-identity")))))
  (format t "~&  typed-id: ~d pass, ~d fail~%" *pass* *fail*)
  (values *pass* *fail*))
