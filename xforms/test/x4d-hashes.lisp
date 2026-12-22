;;;; xforms/test/x4d-hashes.lisp — X4d (2026-10-16): Q4 continued, the
;;;; compiled form's hashes (xforms/xsl/hash.xsl). The design note's section
;;;; 4.4: "form carries the profile, the compiler hash and the source hash",
;;;; so a target can tell a stale compile. Pins: the algorithm on vectors
;;;; computed by an independent implementation; two runs equal; one changed
;;;; attribute a different source hash; what the canonical form ignores and
;;;; what it does not; the compiler hash moved by a changed module and not by
;;;; a comment; the Lisp door's cache never changing the IR.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +x4d-hash-vectors+
  '(("" "xfc-poly31x2:0000000000-0000000000")
    ("a" "xfc-poly31x2:0000000097-0000000097")
    ("foobar" "xfc-poly31x2:0205997171-1549514976")
    ("<Q{}r>" "xfc-poly31x2:0598244227-0782884680"))
  "X4d: (STRING HASH) — xfc:hash's value, computed by an independent
   implementation (Python, 2026-10-16: h' = (h × 1000003 + c) mod 2147483647
   and h' = (h × 65599 + c) mod 2147483629 over the code points, from 0).")

(defun x4d-hash (string)
  "xfc:hash(STRING), run by a stylesheet that includes hash.xsl, or (:ERROR …)."
  (handler-case
      (let ((hash-xsl (namestring (merge-pathnames "hash.xsl" (xf:compiler-stylesheet-path)))))
        (cl-xml-vocabularies/xslt:transform-to-string
         (nav:parse-xml
          (coerce (format nil "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform' xmlns:xfc='urn:cl-xml-vocabularies:xforms-compiler'><xsl:include href='~a'/><xsl:output method='text'/><xsl:param name='s'/><xsl:template name='main'><xsl:value-of select='xfc:hash($s)'/></xsl:template></xsl:stylesheet>"
                          hash-xsl)
                  '(simple-array character (*))))
         nil :initial-template "main" :base-uri hash-xsl
         :parameters (list (cons "s" string))))
    (error (e) (list :error (princ-to-string e)))))

(defun x4d-hashes (form-text)
  "FORM-TEXT (a whole form document) compiled: (SOURCE-HASH COMPILER-HASH IR-TEXT), or (:ERROR …)."
  (handler-case
      (let* ((text (xf:compile-form-to-string (nav:parse-xml (coerce form-text '(simple-array character (*))))))
             (ir (nav:parse-xml (coerce text '(simple-array character (*))))))
        (list (first (xc-xpath-strings "string(/compiled-form/@source-hash)" ir))
              (first (xc-xpath-strings "string(/compiled-form/@compiler-hash)" ir))
              text))
    (error (e) (list :error (princ-to-string e)))))

(defun x4d-form (head &key (body "") (wrapper-attrs ""))
  "A whole form document's text: HEAD and BODY in an XHTML page whose root
   carries WRAPPER-ATTRS and the X4 prefixes."
  (format nil "<h:html xmlns:h='http://www.w3.org/1999/xhtml' xmlns:xf='http://www.w3.org/2002/xforms' xmlns:ev='http://www.w3.org/2001/xml-events' xmlns:my='~a'~a><h:head>~a</h:head><h:body>~a</h:body></h:html>"
          +xc-my+ wrapper-attrs head body))

(defparameter +x4d-base+
  "<xf:model><xf:instance><my:r><my:x>1</my:x><my:y/></my:r></xf:instance><xf:bind nodeset='my:y' calculate='../my:x + 1' relevant='true()'/></xf:model>"
  "X4d's form: a model whose calculate reads another node.")

(defparameter +x4d-source-cells+
  `(;; one changed attribute (the brief's own pin)
    ("one changed attribute" :differ
     "<xf:model><xf:instance><my:r><my:x>1</my:x><my:y/></my:r></xf:instance><xf:bind nodeset='my:y' calculate='../my:x + 2' relevant='true()'/></xf:model>")
    ("one changed text node in the instance" :differ
     "<xf:model><xf:instance><my:r><my:x>2</my:x><my:y/></my:r></xf:instance><xf:bind nodeset='my:y' calculate='../my:x + 1' relevant='true()'/></xf:model>")
    ("an added attribute" :differ
     "<xf:model id='m'><xf:instance><my:r><my:x>1</my:x><my:y/></my:r></xf:instance><xf:bind nodeset='my:y' calculate='../my:x + 1' relevant='true()'/></xf:model>")
    ;; the canonical form: the tree, not its bytes
    ("attributes reordered, quoted otherwise" :same
     "<xf:model><xf:instance><my:r><my:x>1</my:x><my:y/></my:r></xf:instance><xf:bind relevant=\"true()\" calculate=\"../my:x + 1\" nodeset=\"my:y\"/></xf:model>")
    ("an empty element written as start and end tags" :same
     "<xf:model><xf:instance><my:r><my:x>1</my:x><my:y></my:y></my:r></xf:instance><xf:bind nodeset='my:y' calculate='../my:x + 1' relevant='true()'></xf:bind></xf:model>")
    ("a comment and a processing instruction added" :same
     "<xf:model><!-- a note --><xf:instance><my:r><my:x>1</my:x><?pi data?><my:y/></my:r></xf:instance><xf:bind nodeset='my:y' calculate='../my:x + 1' relevant='true()'/></xf:model>"))
  "X4d: (LABEL :SAME|:DIFFER HEAD) — a variant of +X4D-BASE+ and whether its
   source hash must equal the base's (hash.xsl's xfc:canonical: the tree, not
   its bytes; comments and processing instructions left out).")

(defun x4d-with-compiler-copy (edit thunk)
  "Call THUNK with the compiler read from a temporary copy of xforms/xsl/
   whose files EDIT (a function of NAME and TEXT returning TEXT) has changed."
  (let* ((src (make-pathname :name nil :type nil :defaults (xf:compiler-stylesheet-path)))
         (dir (uiop:ensure-directory-pathname
               (format nil "~ax4d-compiler-~36r/" (namestring (uiop:temporary-directory))
                       (random (expt 36 8) (make-random-state t)))))
         (orig (fdefinition 'xf:compiler-stylesheet-path)))
    (ensure-directories-exist dir)
    (dolist (f (directory (merge-pathnames "*.xsl" src)))
      (with-open-file (o (merge-pathnames (file-namestring f) dir) :direction :output :if-exists :supersede)
        (write-string (funcall edit (file-namestring f) (uiop:read-file-string f)) o)))
    (setf (fdefinition 'xf:compiler-stylesheet-path) (lambda () (merge-pathnames "xfc-compile.xsl" dir)))
    (unwind-protect (funcall thunk)
      (setf (fdefinition 'xf:compiler-stylesheet-path) orig)
      (uiop:delete-directory-tree dir :validate t))))

(defun test-xquery-reader-x4d-hashes ()
  "X4d (2026-10-16): the compiled form's source and compiler hashes — the
   algorithm, determinism, sensitivity and canonical invariance, the
   compiler hash's dependence on the modules, and the cache."
  (format t "~%--- X4d: the compiled form's hashes ---~%")
  (loop for (s expected) in +x4d-hash-vectors+
        do (check (format nil "x4d xfc:hash(~s) is the independent implementation's" s)
                  expected (x4d-hash s) :test #'equal))
  (let* ((base (x4d-form +x4d-base+))
         (one (x4d-hashes base))
         (two (x4d-hashes base)))
    (check "x4d the base form compiles" nil (eq (first one) :error))
    (check "x4d two runs: the same source hash, compiler hash and IR" t
           (and (not (eq (first one) :error)) (equal one two)))
    (check "x4d the IR, hashes and all, is valid against compiled-form.rnc" t
           (handler-case (xl4-ir-valid-p (third one)) (error (e) (list :error (princ-to-string e)))))
    (loop for (label kind head) in +x4d-source-cells+
          for variant = (x4d-hashes (x4d-form head))
          do (check (format nil "x4d ~a: the source hash ~a" label (if (eq kind :same) "is the same" "differs"))
                    t (and (not (eq (first variant) :error))
                           (eq (string= (first variant) (first one)) (eq kind :same))))
             (check (format nil "x4d ~a: the compiler hash is the same" label)
                    t (and (not (eq (first variant) :error)) (string= (second variant) (second one)))))
    ;; namespace declarations count: a prefix in an expression means its URI
    (let ((variant (x4d-hashes (x4d-form +x4d-base+ :wrapper-attrs " xmlns:other='urn:intel-xc-other'"))))
      (check "x4d an added namespace declaration: the source hash differs" t
             (and (not (eq (first variant) :error)) (string/= (first variant) (first one)) t)))
    ;; text is escaped in the canonical form: an instance whose text spells
    ;; an element is not that element
    (let ((spelled (x4d-hashes (x4d-form "<xf:model><xf:instance><my:r><my:x>&lt;Q{urn:intel-xc-my}y&gt;&lt;/&gt;</my:x></my:r></xf:instance></xf:model>")))
          (element (x4d-hashes (x4d-form "<xf:model><xf:instance><my:r><my:x><my:y/></my:x></my:r></xf:instance></xf:model>"))))
      (check "x4d text spelling an element: a source hash of its own" t
             (and (not (eq (first spelled) :error)) (not (eq (first element) :error))
                  (string/= (first spelled) (first element)) t)))
    ;; the cache: emptied, the compiler hash is computed afresh, and equal
    (let ((saved (loop for k being the hash-keys of xf::*compiler-hashes* using (hash-value v)
                       collect (cons k v))))
      (clrhash xf::*compiler-hashes*)
      (unwind-protect
           (check "x4d the cache emptied: the same IR, computed afresh" t
                  (equal (x4d-hashes base) one))
        (loop for (k . v) in saved do (setf (gethash k xf::*compiler-hashes*) v))))
    ;; the compiler hash: moved by a module's change, not by a comment
    (check "x4d a changed module: a different compiler hash, the same source hash" t
           (x4d-with-compiler-copy
            (lambda (name text)
              (if (string= name "actions.xsl")
                  ;; insert's default position, after → before (XForms 1.1 §10.3)
                  (cl-ppcre:regex-replace "'after'\\)\\[1\\]" text "'before')[1]")
                  text))
            (lambda () (let ((h (x4d-hashes base)))
                         (and (not (eq (first h) :error))
                              (string/= (second h) (second one)) (string= (first h) (first one)))))))
    (check "x4d a comment added to a module: the same compiler hash" t
           (x4d-with-compiler-copy
            (lambda (name text)
              (if (string= name "graph.xsl")
                  (cl-ppcre:regex-replace "<xsl:function " text "<!-- X4d's pin --><xsl:function ")
                  text))
            (lambda () (let ((h (x4d-hashes base)))
                         (and (not (eq (first h) :error)) (string= (second h) (second one)))))))))
