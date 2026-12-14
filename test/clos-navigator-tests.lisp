;;;; test/clos-navigator-tests.lisp — the contrib clos-navigator
;;;; (cl-xml-vocabularies-contrib.asd: lwcells, named-closure,
;;;; damn-fast-priority-queue) as a gate suite of its own, label
;;;; clos-navigator (internal record of 2026-11-11, David's decision of 2026-11-11, 2026-11-11).
;;;;
;;;; WHY ITS OWN LABEL. Its pins (internal record of 2026-11-11's attribute place, internal record of 2026-11-11's
;;;; string-named children) ran inside xqueryx-tests, which loaded the
;;;; contrib system for them — the only reason any gate image held lwcells.
;;;; They MOVED here, checks unchanged in label, expected and actual, and
;;;; xqueryx-tests' count fell by the five they are.
;;;;
;;;; HOW IT RUNS. RUN-ALL runs it in a CHILD SBCL (RUN-SUITE-IN-CHILD)
;;;; whose only system is cl-xml-vocabularies-contrib/clos-navigator (its
;;;; name since internal record of 2026-12-03; the package is still cl-xml-vocabularies/clos-navigator): under RUN-ALL
;;;; every system loads whatever the shard, so a child is how the suite
;;;; loads only what it needs, and the gate image no longer loads lwcells.
;;;; RUN gives (values PASS FAIL). By hand, with the system loaded:
;;;;   (load "test/clos-navigator-tests.lisp") (clos-navigator-tests:run)

(defpackage #:clos-navigator-tests
  (:use #:cl)
  (:export #:run))

(in-package #:clos-navigator-tests)

(defvar *pass* 0)

(defvar *fail* 0)

(defun check (name expected actual &key (test #'equalp))
  "The test harness's CHECK (test/harness.lisp), its shape and its lines,
   without the harness: compare EXPECTED and ACTUAL by TEST, count, print
   `+ NAME', or `x NAME' with both values."
  (cond ((funcall test expected actual)
         (incf *pass*)
         (format t "  ~A  ~A~%" #\+ name))
        (t
         (incf *fail*)
         (format t "  ~A  ~A~%     expected: ~S~%     got:      ~S~%"
                 #\x name expected actual))))

(defun test-clos-navigator-text-attribute-place ()
  "The clos-navigator's TEXT over foreign s-xml content decides the
   attribute place by CL-XML-XMLNS:ATTRIBUTE-LIST-P, as the dom's s-xml
   readers do (internal record of 2026-11-11, decision of 2026-11-11; internal record of 2026-11-11/s2-cells.tsv section A):
   a form with no attribute list whose first child is an element keeps
   that child's text. Until internal record of 2026-11-11 COLLECT-TEXT-INTO tested LISTP and
   read (a (b \"x\") \"y\") as \"y\". Moved here from xqueryx-tests, which
   loaded the contrib system for it (internal record of 2026-11-11)."
  (format t "~&--- internal record of 2026-11-11: the clos-navigator reads a first child element ---~%")
  (let* ((pkg (or (find-package "P181-CLOS-NAV") (make-package "P181-CLOS-NAV" :use nil)))
         (a (intern "a" pkg)) (b (intern "b" pkg)) (c (intern "c" pkg)) (k (intern "k" pkg))
         ;; the content slot is the XSD package's CONTENT since internal record of 2026-11-19,
         ;; no longer `content' in the class name's package
         (cls (intern "node" pkg)) (content 'cl-xml-vocabularies/xsd:content))
    (unless (find-class cls nil)
      (eval `(defclass ,cls () ((,content :initarg :content)))))
    (flet ((text (form)
             (uiop:symbol-call "CL-XML-VOCABULARIES/CLOS-NAVIGATOR" "TEXT"
                               (uiop:symbol-call "CL-XML-VOCABULARIES/CLOS-NAVIGATOR" "MAKE-CURSOR"
                                                 (make-instance cls :content (list "lead " form))))))
      (check "internal record of 2026-11-11 no attributes, first child an element; and nested"
             '("lead xy" "lead xyz")
             (list (text (list a (list b "x") "y"))
                   (text (list a (list b (list c "x") "y") "z")))
             :test #'equal)
      (check "internal record of 2026-11-11 controls: an attribute alist, the NIL place, a first child string"
             '("lead xy" "lead xy" "lead wx")
             (list (text (list a (list (cons k "v")) (list b "x") "y"))
                   (text (list a nil (list b "x") "y"))
                   (text (list a "w" (list b "x"))))
             :test #'equal))))

(defun test-clos-navigator-text-string-named-children ()
  "The clos-navigator's TEXT over foreign s-xml content reads a child whose
   name is a string (an unqualified or unregistered name, as EMIT-SEXP
   writes it) as the dom's s-xml reader NAV:SXML-ELEMENT-FORM-P does
   (internal record of 2026-11-11, decision of 2026-11-11; internal record of 2026-11-11/s2-cells.tsv section III). Until
   internal record of 2026-11-11 COLLECT-TEXT-INTO recursed only into a symbol or cons name:
   (a (\"b\" \"x\") \"y\") read \"y\", and a dotted (k . \"v\") child
   signalled a type error. Moved here from xqueryx-tests (internal record of 2026-11-11)."
  (format t "~&--- internal record of 2026-11-11: the clos-navigator reads string-named children ---~%")
  (let* ((pkg (or (find-package "P190-CLOS-NAV") (make-package "P190-CLOS-NAV" :use nil)))
         (a (intern "a" pkg)) (b (intern "b" pkg)) (k (intern "k" pkg))
         ;; the XSD package's CONTENT since internal record of 2026-11-19
         (cls (intern "node" pkg)) (content 'cl-xml-vocabularies/xsd:content))
    (unless (find-class cls nil)
      (eval `(defclass ,cls () ((,content :initarg :content)))))
    (flet ((text (form)
             (handler-case
                 (uiop:symbol-call "CL-XML-VOCABULARIES/CLOS-NAVIGATOR" "TEXT"
                                   (uiop:symbol-call "CL-XML-VOCABULARIES/CLOS-NAVIGATOR" "MAKE-CURSOR"
                                                     (make-instance cls :content (list "lead " form))))
               (error () :error))))
      (check "internal record of 2026-11-11 a string-named child, a string-named form, one with attributes"
             '("lead xy" "lead x" "lead xy")
             (list (text (list a (list "b" "x") "y"))
                   (text (list "a" "x"))
                   (text (list a nil (list "b" (list (cons k "v")) "x") "y")))
             :test #'equal)
      (check "internal record of 2026-11-11 a dotted pair standing as a child is no element"
             '("lead y" "lead y")
             (list (text (list a nil (cons k "v") "y"))
                   (text (list a nil (cons "k" "v") "y")))
             :test #'equal)
      (check "internal record of 2026-11-11 controls: a symbol-named child, a (URI . LOCAL)-named one"
             '("lead xy" "lead xy")
             (list (text (list a (list b "x") "y"))
                   (text (list a nil (list (cons "urn:u" "b") "x") "y")))
             :test #'equal))))

(defun run ()
  "(values PASS FAIL): the clos-navigator's pins, in the order
   RUN-XQUERYX-TESTS called them before internal record of 2026-11-11."
  (setf *pass* 0 *fail* 0)
  (test-clos-navigator-text-attribute-place)
  (test-clos-navigator-text-string-named-children)
  (format t "~&  clos-navigator: ~d pass, ~d fail~%" *pass* *fail*)
  (values *pass* *fail*))
