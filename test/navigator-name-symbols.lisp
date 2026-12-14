;;;; test/navigator-name-symbols.lisp — David's invariant as a gate check,
;;;; label navigator-name-symbols (internal record of 2026-11-18 H1, decision of 2026-11-18, 2026-11-18).
;;;;
;;;; THE INVARIANT (decision of 2026-11-19, internal record of 2026-11-19, restating internal record of 2026-11-18's). NAV:NAME
;;;; is always a SYMBOL homed in the package REGISTERED for its namespace
;;;; (EQNAME:NAMESPACE-HOME-P, src/vocab/eqname.lisp; the URI read back by
;;;; EQNAME:NAME-URI, never from the package's name), and kept, not interned
;;;; per call. NAV:LOCAL-NAME and NAV:NAMESPACE-URI are strings, as XDM
;;;; gives them, DERIVED from NAME: (SYMBOL-NAME NAME) and
;;;; (EQNAME:NAME-URI NAME). NAV:QUALIFIED-NAME carries the prefix, which no
;;;; expanded name has (XPath 3.1 §3.3.2.2), and is EXEMPT: asked only that
;;;; its part after the prefix be NAME's. A node with no name (the default
;;;; binding's namespace node) answers NIL for NAME, and its string
;;;; accessors derive from that.
;;;;
;;;; THE BACKENDS are not listed by hand: every class a NAV:NODE-TYPE method
;;;; specialises on (the protocol's methods, the MOP — what tgraph:'s
;;;; METHODS-OF reads) must belong to exactly one row of *BACKENDS*, so a new
;;;; backend reddens the suite until it has a row and a document.
;;;;
;;;; THE CHECK. Each row builds one small document (elements prefixed,
;;;; unprefixed and in a default namespace; attributes prefixed, unprefixed
;;;; and xml:; processing instructions; the namespace axis), and every named
;;;; node is asked each name accessor: NAME, LOCAL-NAME, NAMESPACE-URI,
;;;; QUALIFIED-NAME, and NAME-STORED — whether NAME reached INTERN to answer
;;;; (a name kept as a string and made a symbol per call). One cell is
;;;; (BACKEND ACCESSOR NODE-KIND); its verdict the classes its nodes gave.
;;;;
;;;; THE BOOKINGS (*BOOKED*) are two-sided: a cell that violates and is
;;;; booked with exactly that verdict is BOOKED; a violation not booked, or
;;;; booked with another verdict, FAILS; a booking whose cell now conforms,
;;;; or is no longer observed, FAILS too. A violation that disappears or
;;;; appears moves the gate. RUN gives (values PASS FAIL 0 BOOKED).
;;;;
;;;; HOW IT RUNS. In a CHILD SBCL holding the backends' systems
;;;; (RUN-SUITE-IN-CHILD, tools/verify-everything.lisp). By hand, with them
;;;; loaded: (load "test/navigator-name-symbols.lisp")
;;;; (navigator-name-symbols:run)

(defpackage #:navigator-name-symbols
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom)
                    (#:eqname #:cl-xml-vocabularies/eqname))
  (:export #:run #:observe #:*backends* #:*booked*))

(in-package #:navigator-name-symbols)

(defparameter *fixture*
  "<?xml version='1.0'?><?top data?><r xmlns='urn:internal record of 2026-11-18:d' xmlns:p='urn:internal record of 2026-11-18:p' a='1' p:b='2' xml:lang='en'><p:c d='3'/><e/><?inner x?><!--c-->t</r>"
  "The one document every XML row parses: an element in a default namespace
   (r, e), a prefixed one (p:c), an unprefixed attribute (a, d), a prefixed
   one (p:b), xml:lang, two processing instructions (one outside the
   element), a comment and text. Its URIs are registered by no vocabulary,
   so they are the URIs a document discovers at run time.")

(defun octets (string)
  (sb-ext:string-to-octets string :external-format :utf-8))

(defun call (package name &rest args)
  "PACKAGE::NAME applied to ARGS, found at run time: a row whose system the
   image lacks fails as itself, not the file's READ."
  (let ((symbol (and (find-package package) (find-symbol name package))))
    (unless (and symbol (fboundp symbol))
      (error "~a::~a is not loaded" package name))
    (apply symbol args)))

(defparameter *html-fixture*
  "<!DOCTYPE html><html><body><p class='x'>t</p><svg xmlns='http://www.w3.org/2000/svg' xmlns:xlink='http://www.w3.org/1999/xlink' xlink:href='u'><g/></svg><!--c--></body></html>"
  "The HTML5 row's document: HTML has no processing instructions and no
   prefixes but foreign content's (svg, xlink:href).")

(defun admitted (document)
  "DOCUMENT, a foreign tree, as the evaluator holds it: NAV:ADMIT-NODE's
   piece copy (internal record of 2026-11-19)."
  (call "CL-XML-VOCABULARIES/DOM" "ADMIT-NODE" document))

(defparameter *backends*
  `(("scaffold" :classes ("CL-XML-VOCABULARIES/DOM::SLICE-NODE")
                :build ,(lambda () (call "CL-XML-VOCABULARIES/DOM" "PARSE-XML" *fixture*)))
    ("piece" :classes ("CL-XML-VOCABULARIES/DOM::PIECE-NODE")
             :build ,(lambda () (call "CL-XML-VOCABULARIES/DOM" "PD-FROM-SCAFFOLD"
                                      (call "CL-XML-VOCABULARIES/DOM" "PARSE-XML" *fixture*))))
    ("stream" :classes ("CL-XML-VOCABULARIES/DOM::STREAM-NODE" "CL-XML-VOCABULARIES/DOM::STREAM-ATTRIBUTE")
              :build ,(lambda () (call "CL-XML-VOCABULARIES/DOM" "OPEN-STREAM-DOCUMENT" *fixture*))
              :close ,(lambda (doc) (call "CL-XML-VOCABULARIES/DOM" "CLOSE-STREAM-DOCUMENT" doc))
              :walk :tap)
    ("sxml" :classes ("CL-XML-VOCABULARIES/DOM::SXML-NODE")
            :build ,(lambda ()
                      (call "CL-XML-VOCABULARIES/DOM" "WRAP-SXML-TREE"
                            (call "CL-XML-XMLNS" "EMIT-SEXP"
                                  (call "FXML" "PARSE" (octets *fixture*)
                                        (call "FXML.RUNE-DOM" "MAKE-DOM-BUILDER"))))))
    ;; (a hand-built s-xml row — a keyword car, a car homed in a package no
    ;; namespace is registered for — stood here until internal record of 2026-11-19: such a
    ;; tree is refused at WRAP-SXML-TREE, its pin test-sxml-refused-names
    ;; in test/xsd/s-xml-emit-tests.lisp)
    ;; THE FOREIGN ROWS, read as the evaluator holds them (internal record of 2026-11-19,
    ;; decision of 2026-11-19): since internal record of 2026-11-19 every door by which a foreign tree
    ;; reaches the evaluator — the resolver, the scheme handler's document
    ;; and collection, the API's context item and variables, XSLT's source
    ;; and stylesheet, XQuery's, the archive package, an extension's answer —
    ;; admits it (NAV:ADMIT-NODE), so no evaluator path meets a foreign node
    ;; unconverted, and each row asks its names of the admitted copy. The
    ;; backend's own navigator methods stay (the row's CLASSES), loadable,
    ;; reached by no evaluator path.
    ("stp" :classes ("CXML-STP::NODE" "CXML-STP::DOCUMENT" "CXML-STP::ELEMENT" "CXML-STP::ATTRIBUTE"
                     "CXML-STP::TEXT" "CXML-STP::COMMENT" "CXML-STP::PROCESSING-INSTRUCTION")
           :build ,(lambda () (admitted (call "CXML" "PARSE" (octets *fixture*) (call "CXML-STP" "MAKE-BUILDER")))))
    ("fxml" :classes ("FXML.DOM::NODE" "FXML.DOM::DOCUMENT" "FXML.DOM::ELEMENT" "FXML.DOM::ATTR"
                      "FXML.DOM::TEXT" "FXML.DOM::COMMENT" "FXML.DOM::PROCESSING-INSTRUCTION")
            :build ,(lambda () (admitted (call "FXML" "PARSE" (octets *fixture*) (call "FXML.RUNE-DOM" "MAKE-DOM-BUILDER")))))
    ("cxml" :classes ("DOM::NODE" "DOM::DOCUMENT" "DOM::ELEMENT" "DOM::ATTR"
                      "DOM::TEXT" "DOM::COMMENT" "DOM::PROCESSING-INSTRUCTION")
            :build ,(lambda () (admitted (call "CXML" "PARSE" (octets *fixture*) (call "CXML-DOM" "MAKE-DOM-BUILDER")))))
    ("html5" :classes ("HTML5-PARSER::NODE" "HTML5-PARSER::DOCUMENT" "HTML5-PARSER::ELEMENT"
                       "HTML5-PARSER::TEXT-NODE" "HTML5-PARSER::COMMENT-NODE"
                       "CL-XML-VOCABULARIES/DOM::HTML5-ATTRIBUTE")
             :build ,(lambda () (admitted (call "CL-XML-VOCABULARIES/DOM" "PARSE-HTML" *html-fixture*))))
    ("jnode" :classes ("CL-XML-VOCABULARIES/DOM::JNODE")
             :build ,(lambda () (call "CL-XML-VOCABULARIES/DOM" "MAKE-JTREE" (vector 1 (vector 2)))))
    ("code-dom" :classes ("CL-XML-VOCABULARIES/CODE-DOM::CODE-NODE" "CL-XML-VOCABULARIES/CODE-DOM::CODE-TRIVIA"
                          "CL-XML-VOCABULARIES/CODE-DOM::CODE-COMMENT" "CL-XML-VOCABULARIES/CODE-DOM::CODE-TEXT"
                          "CL-XML-VOCABULARIES/CODE-DOM::CODE-ATTRIBUTE" "CL-XML-VOCABULARIES/CODE-DOM::CODE-ATOM"
                          "CL-XML-VOCABULARIES/CODE-DOM::CODE-FORM" "CL-XML-VOCABULARIES/CODE-DOM::CODE-FILE"
                          "CL-XML-VOCABULARIES/CODE-DOM::CODE-DIRECTORY" "CL-XML-VOCABULARIES/CODE-DOM::CODE-DOCUMENT")
                :build ,(lambda () (call "CL-XML-VOCABULARIES/CODE-DOM" "TEXT-TO-DOM"
                                         (format nil "(defun f (x) ; c~%  (list x :k \"s\"))~%"))))
    ;; the package node is a document node delegating to its main part's
    ;; document, which is another row's (fxml); its own names are asked
    ;; of it alone
    ("archive" :classes ("CL-XML-VOCABULARIES/ARCHIVE::ARCHIVE-XML-PACKAGE")
               :build ,(lambda () (make-instance (find-symbol "ARCHIVE-XML-PACKAGE" "CL-XML-VOCABULARIES/ARCHIVE")))
               :walk :self)
    ;; synthesised by navigator.lisp over every backend: asked on every
    ;; row's namespace axis (node kind :namespace), and here
    ("namespace-node" :classes ("CL-XML-VOCABULARIES/DOM::NAMESPACE-NODE")
                      :build ,(lambda ()
                                (first (call "CL-XML-VOCABULARIES/DOM" "AXIS-NAMESPACE"
                                             (call "CL-XML-VOCABULARIES/DOM" "DOCUMENT-ELEMENT"
                                                   (call "CL-XML-VOCABULARIES/DOM" "PARSE-XML" *fixture*)))))
                      :walk :self)
    ;; a schema default (XSD 1.1 Part 1 §3.4.4.2), made by hand: the
    ;; materializer's node, on a scaffold element
    ("default-attribute-node" :classes ("CL-XML-VOCABULARIES/DOM::DEFAULT-ATTRIBUTE-NODE")
                              :build ,(lambda ()
                                        (call "CL-XML-VOCABULARIES/DOM" "MAKE-DEFAULT-ATTRIBUTE-NODE"
                                              "urn:plan-0370:p" "dflt" "v" nil nil
                                              (call "CL-XML-VOCABULARIES/DOM" "DOCUMENT-ELEMENT"
                                                    (call "CL-XML-VOCABULARIES/DOM" "PARSE-XML" *fixture*))
                                              "p"))
                              :walk :self))
  "(LABEL :classes CLASSES :build THUNK [:close FN] [:walk :self]) — one row
   a backend. CLASSES, `PACKAGE::NAME', are the classes the protocol's name
   and kind methods specialise on that the row answers for; their union must
   be exactly the protocol's (CHECK-BACKEND-CLASSES). THUNK builds the row's
   document (:walk :self, the one node it returns).")

(defun protocol-classes ()
  "Every class, as `PACKAGE::NAME', a method of NAV:NODE-TYPE, NAV:NAME,
   NAV:LOCAL-NAME, NAV:NAMESPACE-URI or NAV:QUALIFIED-NAME specialises its
   node on — T excepted, the protocol's own default."
  (sort (remove-duplicates
         (loop for gf in '(nav:node-type nav:name nav:local-name nav:namespace-uri nav:qualified-name)
               append (loop for m in (sb-mop:generic-function-methods (fdefinition gf))
                            for s = (first (sb-mop:method-specializers m))
                            when (and (typep s 'class) (not (eq s (find-class t))))
                              collect (let ((n (class-name s)))
                                        (format nil "~a::~a" (package-name (symbol-package n)) (symbol-name n)))))
         :test #'string=)
        #'string<))

(defvar *interns* 0
  "INTERN calls counted while COUNTING-INTERNS has INTERN encapsulated.")

(defun call-counting-interns (thunk)
  "THUNK called with CL:INTERN encapsulated to count its calls into
   *INTERNS*, unencapsulated on every exit. How NAME-STORED tells a name
   kept as a symbol from one kept as a string and interned per call: the
   default NAME method (src/dom/navigator.lisp) and SCAFFOLD-NAMESPACE-
   PACKAGE's callers reach INTERN by a full call."
  (sb-ext:without-package-locks
    (sb-int:encapsulate 'intern 'plan-0370-count
                        (lambda (f &rest args) (incf *interns*) (apply f args))))
  (unwind-protect (funcall thunk)
    (sb-ext:without-package-locks
      (sb-int:unencapsulate 'intern 'plan-0370-count))))

(defun verdict (value)
  "The class of one accessor's answer: :OK, a symbol whose home is a
   namespace home (EQNAME:NAMESPACE-HOME-P); :UNNAMED, NIL (the default
   binding's namespace node); else the violation — :STRING,
   :FOREIGN-SYMBOL (a symbol homed elsewhere, a keyword's included) or
   :OTHER."
  (cond ((null value) :unnamed)
        ((symbolp value) (if (eqname:namespace-home-p (symbol-package value)) :ok :foreign-symbol))
        ((stringp value) :string)
        (t :other)))

(defun name-stored (node)
  "NAME-STORED's class for NODE: NAME asked twice, the INTERN calls of the
   SECOND counted — :STORED when none (the backend keeps the symbol, or
   memoised it on the first call), :INTERNED-PER-CALL otherwise (the name is
   kept as a string and made a symbol on every call). Measured, never read
   off which method is applicable: the stream and s-xml methods fall back
   to the default for some names only."
  (nav:name node)
  (let ((before *interns*))
    (nav:name node)
    (if (= before *interns*) :stored :interned-per-call)))

(defun name-class (node)
  "NAME's class for NODE: VERDICT of NAV:NAME."
  (verdict (nav:name node)))

(defun local-name-class (node)
  "LOCAL-NAME's class for NODE, as derived from NAME (decision of 2026-11-19):
   :DERIVED when NAV:LOCAL-NAME is the string (SYMBOL-NAME NAME);
   :UNNAMED when NODE has no name and LOCAL-NAME is NIL or empty;
   :NOT-DERIVED otherwise, a violation."
  (let ((name (nav:name node))
        (local (nav:local-name node)))
    (cond ((null name) (if (or (null local) (equal local "")) :unnamed :not-derived))
          ((and (stringp local) (string= local (symbol-name name))) :derived)
          (t :not-derived))))

(defun namespace-uri-class (node)
  "NAMESPACE-URI's class for NODE, as derived from NAME (decision of 2026-11-19):
   :DERIVED when NAV:NAMESPACE-URI is the string (EQNAME:NAME-URI NAME) —
   \"\" for a name in no namespace, and for the unnamed node; :NOT-DERIVED
   otherwise, a violation."
  (let ((uri (nav:namespace-uri node)))
    (if (and (stringp uri) (string= uri (eqname:name-uri (nav:name node))))
        :derived
        :not-derived)))

(defun qualified-name-class (node)
  "QUALIFIED-NAME's class for NODE (decision of 2026-11-19): EXEMPT from derivation,
   since it carries the prefix no expanded name has, and asked only that
   it be a string whose part after the prefix is (SYMBOL-NAME NAME) — \"\"
   for the unnamed node: :EXEMPT then, :NOT-DERIVED otherwise."
  (let ((name (nav:name node))
        (qname (nav:qualified-name node)))
    (if (and (stringp qname)
             (string= (subseq qname (1+ (or (position #\: qname) -1)))
                      (if name (symbol-name name) "")))
        :exempt
        :not-derived)))

(defparameter *accessors*
  `(("NAME" . name-class)
    ("LOCAL-NAME" . local-name-class)
    ("NAMESPACE-URI" . namespace-uri-class)
    ("QUALIFIED-NAME" . qualified-name-class)
    ("NAME-STORED" . name-stored))
  "(LABEL . FUNCTION): the protocol's four name accessors, and NAME-STORED,
   each a function of a node answering its class: NAME by VERDICT, the
   string accessors as derived from NAME (decision of 2026-11-19).")

(defun named-nodes (root walk)
  "The nodes of ROOT's document the name accessors are asked of: every node
   of the descendant-or-self axis with each element's attribute and
   namespace axes (WALK :SELF, ROOT alone), those whose kind carries a
   name — element, attribute, processing instruction, namespace. WALK
   :TAP, a streamed document: a streamed node's children are read once,
   through a door, so the nodes are collected by a tap as the cursor passes
   them (an element's attributes and namespace nodes at its start) and the
   document is drained by STREAM-SKIP."
  (let ((all (case walk
               (:self (list root))
               (:tap (let ((seen '()))
                       (call "CL-XML-VOCABULARIES/DOM" "STREAM-ADD-TAP" root
                             (lambda (phase n)
                               (when (eq phase :start)
                                 (push n seen)
                                 (when (eq (nav:node-type n) :element)
                                   (dolist (a (append (nav::axis-attribute n) (nav::axis-namespace n)))
                                     (push a seen))))))
                       (call "CL-XML-VOCABULARIES/DOM" "STREAM-SKIP" root)
                       (nreverse seen)))
               (t (loop for n in (nav::axis-descendant-or-self root)
                        collect n
                        when (eq (nav:node-type n) :element)
                          append (append (nav::axis-attribute n) (nav::axis-namespace n)))))))
    (remove-if-not (lambda (n)
                     (member (ignore-errors (nav:node-type n))
                             '(:element :attribute :processing-instruction :namespace)))
                   all)))

(defun observe ()
  "Every cell over *BACKENDS*: an alist of ((BACKEND ACCESSOR KIND) .
   CLASSES), CLASSES the sorted distinct VERDICTs (NAME-STORED's classes for
   that accessor) of the cell's nodes, :ERROR for a call that signalled. A
   row whose document cannot be built is the one cell (BACKEND \"BUILD\"
   NIL) with (:ERROR)."
  (let ((cells (make-hash-table :test #'equal)))
    (call-counting-interns
     (lambda ()
       (dolist (row *backends*)
         (destructuring-bind (label &key build close walk &allow-other-keys) row
           (let ((root (handler-case (funcall build)
                         (error (e)
                           (format t "~&  ! ~a: no document — ~a~%" label
                                   (substitute #\Space #\Newline (princ-to-string e)))
                           nil))))
             (if (null root)
                 (pushnew :error (gethash (list label "BUILD" nil) cells))
                 (unwind-protect
                      (dolist (n (named-nodes root walk))
                        (let ((kind (nav:node-type n)))
                          (loop for (accessor . fn) in *accessors*
                                for class = (handler-case (funcall fn n)
                                              (error () :error))
                                do (pushnew class (gethash (list label accessor kind) cells)))))
                   (when close (ignore-errors (funcall close root))))))))))
    (sort (loop for k being the hash-keys of cells using (hash-value v)
                collect (cons k (sort (copy-list v) #'string<)))
          #'string< :key (lambda (c) (format nil "~{~a~^ ~}" (car c))))))

(defun conforming-p (classes)
  "A cell conforms when each of its nodes answered a namespace-homed symbol
   for NAME (or was the unnamed default binding), NAME was stored, not
   interned per call, and the string accessors were what NAME gives:
   LOCAL-NAME and NAMESPACE-URI derived, QUALIFIED-NAME exempt (decision
   635)."
  (subsetp classes '(:ok :unnamed :stored :derived :exempt)))

(defparameter *booked*
  '(;; struck by decision of 2026-11-19 (internal record of 2026-11-19 S2), the engine's own nodes
    ;; storing the symbol where they are made: the namespace axis on every
    ;; row and the namespace-node row (11), the stream's attributes and
    ;; PIs (2), the default attribute (1), the code DOM's elements and
    ;; attributes (2) — 16 of internal record of 2026-11-18's 29 NAME-STORED bookings
    ;;
    ;; struck by internal record of 2026-11-19 (decision of 2026-11-19): no evaluator path meets a
    ;; foreign node unconverted, so the cxml-stp, FXML, cxml and HTML5 rows
    ;; read the admitted copy, which stores NAME — their eleven NAME-STORED
    ;; bookings; struck by internal record of 2026-11-19 R-PI: cxml-stp's processing-instruction
    ;; QUALIFIED-NAME is its target
    ;;
    ;; s-xml: the attributes EMIT-SEXP writes as strings (the hand-built
    ;; row's two are struck with the row, internal record of 2026-11-19: refused at the door)
    (("sxml" "NAME-STORED" :attribute) :interned-per-call :stored))
  "The violations as measured: ((BACKEND ACCESSOR KIND) . CLASSES), one
   booking a cell. internal record of 2026-11-18 S1 booked 144; decision of 2026-11-19 (internal record of 2026-11-19 S1)
   checks LOCAL-NAME and NAMESPACE-URI as derived from NAME and
   QUALIFIED-NAME as exempt, which made 113 of their 114 bookings
   conforming cells and left one, cxml-stp's processing-instruction
   QUALIFIED-NAME, not what NAME gives; decision of 2026-11-19 (internal record of 2026-11-19 S2) struck
   the 16 NAME-STORED bookings of the nodes the engine makes; internal record of 2026-11-19
   refused the hand-built s-xml tree at WRAP-SXML-TREE and struck its row
   with its last two; internal record of 2026-11-19 struck the foreign DOMs' eleven NAME-STORED
   bookings (their rows read the admitted copy) and internal record of 2026-11-19 R-PI the
   processing-instruction QUALIFIED-NAME. 1: NAME-STORED interned per call
   on the s-xml attributes EMIT-SEXP writes as strings. Two-sided (RUN): a
   cell gone conforming or unobserved, or answering other classes, fails
   as surely as a new violation.")

;;; THE MATCHERS (internal record of 2026-11-19, decision of 2026-11-19): every name test decides by NAME.
;;; A LIAR — NAV:LOCAL-NAME and NAV:NAMESPACE-URI encapsulated to answer a
;;; wrong string for every element and attribute while NAV:NAME tells the
;;; truth — and each matcher asked to match a node of the s-xml row (neither
;;; a slice nor a piece, so no fast arm of its own) by its TRUE name. A
;;; matcher that decides by NAME still matches; one that decides by the
;;; strings does not. Each cell must match truthfully and under the lie.

(defvar *lying* nil
  "True inside a matcher cell's second asking: LOCAL-NAME and NAMESPACE-URI
   lie for elements and attributes.")

(defun call-with-liar (thunk)
  "THUNK called with NAV:LOCAL-NAME and NAV:NAMESPACE-URI encapsulated to lie
   while *LYING*, unencapsulated on every exit."
  (flet ((liar (wrong)
           (lambda (f node)
             (if (and *lying* (member (nav:node-type node) '(:element :attribute)))
                 wrong
                 (funcall f node)))))
    (sb-ext:without-package-locks
      (sb-int:encapsulate 'nav:local-name 'plan-0385-liar (liar "zz-liar"))
      (sb-int:encapsulate 'nav:namespace-uri 'plan-0385-liar (liar "urn:plan-0385:liar")))
    (unwind-protect (funcall thunk)
      (sb-ext:without-package-locks
        (sb-int:unencapsulate 'nav:local-name 'plan-0385-liar)
        (sb-int:unencapsulate 'nav:namespace-uri 'plan-0385-liar)))))

(defun xpath-count (expression node)
  "How many items EXPRESSION answers with NODE the context item."
  (let ((r (call "CL-XML-VOCABULARIES/EVAL" "EVALUATE-XPATH" expression
                 :environment (call "CL-XML-VOCABULARIES/EVAL" "MAKE-ENVIRONMENT" :context-item node))))
    (if (listp r) (length r) 1)))

(defparameter *matcher-cells*
  `(("APPLY-STEP" .
     ,(lambda (r c d) (declare (ignore r d))
        (plusp (xpath-count "self::Q{urn:plan-0370:p}c" c))))
    ("APPLY-STEP attribute::" .
     ,(lambda (r c d) (declare (ignore r d))
        (plusp (xpath-count "attribute::d" c))))
    ("COMPILE-NODE-TEST" .
     ,(lambda (r c d) (declare (ignore r d))
        (funcall (call "CL-XML-VOCABULARIES/XSLT" "COMPILE-NODE-TEST"
                       (list :qname-uri "urn:plan-0370:p" "c") :child)
                 c)))
    ("%DESCENDANT-QNAME-WALK" .
     ,(lambda (r c d) (declare (ignore c d))
        (call "CL-XML-VOCABULARIES/EVAL" "APPLY-DESCENDANT-QNAME-STEP"
              (list r) (list :qname-uri "urn:plan-0370:p" "c")
              (call "CL-XML-VOCABULARIES/EVAL" "MAKE-ENVIRONMENT"))))
    ("RUN-STREAM-QUERY tree source" .
     ,(lambda (r c d) (declare (ignore c d))
        (plusp (length (call "CL-XML-VOCABULARIES/XPATH-STREAM" "RUN-STREAM-QUERY"
                             (call "CL-XML-VOCABULARIES/XPATH-STREAM" "COMPILE-STREAM-QUERY"
                                   "/Q{urn:plan-0370:d}r/Q{urn:plan-0370:p}c")
                             (call "CL-XML-VOCABULARIES/XPATH-STREAM" "MAKE-TREE-EVENT-SOURCE" r))))))
    ("NODE-TEST-MATCHES-P :qname-uri" .
     ,(lambda (r c d) (declare (ignore r d))
        (nav:node-test-matches-p c (list :qname-uri "urn:plan-0370:p" "c") :child)))
    ("NODE-TEST-MATCHES-P bare attribute" .
     ,(lambda (r c d) (declare (ignore r c))
        (nav:node-test-matches-p d "d" :attribute)))
    ("kind test (navigator) element()" .
     ,(lambda (r c d) (declare (ignore r d))
        (nav:node-test-matches-p c (list :kind-test :element (list :qname-uri "urn:plan-0370:p" "c")) :child)))
    ("kind test (navigator) attribute()" .
     ,(lambda (r c d) (declare (ignore r c))
        (nav:node-test-matches-p d (list :kind-test :attribute (list "d")) :attribute)))
    ("kind test (eval) element()" .
     ,(lambda (r c d) (declare (ignore r d))
        (plusp (xpath-count "if (. instance of element(Q{urn:internal record of 2026-11-18:p}c)) then 1 else ()" c))))
    ("kind test (eval) attribute()" .
     ,(lambda (r c d) (declare (ignore r c))
        (plusp (xpath-count "if (. instance of attribute(d)) then 1 else ()" d))))
    ("RULE-MATCHES-ELEMENT-P" .
     ,(lambda (r c d) (declare (ignore r d))
        (call "CL-XML-VOCABULARIES/XSLT" "RULE-MATCHES-ELEMENT-P" (list :qname "urn:plan-0370:p" "c") c)))
    ("IC-STEP-MATCHES-P" .
     ,(lambda (r c d) (declare (ignore r d))
        (call "CL-XML-VOCABULARIES/XSD" "IC-STEP-MATCHES-P" (list :child "urn:plan-0370:p" "c") c))))
  "(LABEL . FN): FN of the s-xml row's root element R, its p:c child C and
   C's attribute d, true when the matcher matched by the TRUE name.")

(defun defaulted-attribute-matched-p ()
  "SLICE-MATCHING-ATTRIBUTES' defaulted arm, on the scaffold: a materializer
   bound to answer one DEFAULT-ATTRIBUTE-NODE Q{urn:internal record of 2026-11-18:p}dflt for an
   element that writes none; true when the walker found it by its name."
  (let* ((root (call "CL-XML-VOCABULARIES/DOM" "DOCUMENT-ELEMENT"
                     (call "CL-XML-VOCABULARIES/DOM" "PARSE-XML" *fixture*)))
         (c (first (call "CL-XML-VOCABULARIES/DOM" "ELEMENT-CHILDREN" root))))
    (progv (list (find-symbol "*DEFAULT-ATTRIBUTE-MATERIALIZER*" "CL-XML-VOCABULARIES/DOM"))
        (list (lambda (element real)
                (declare (ignore real))
                (list (call "CL-XML-VOCABULARIES/DOM" "MAKE-DEFAULT-ATTRIBUTE-NODE"
                            "urn:plan-0370:p" "dflt" "v" nil nil element "p"))))
      (call "CL-XML-VOCABULARIES/DOM" "SLICE-MATCHING-ATTRIBUTES" c
            (call "CL-XML-VOCABULARIES/DOM" "SLICE-NAME-TEST-SYMBOL" "urn:plan-0370:p" "dflt")))))

(defun scanner-event-symbols ()
  "The stream fold's scanner source over the fixture as a file: the classes
   of its start events' XEVENT-SYM — (:SYMBOL) when every one carries its
   name's symbol, the one thing the fold's name test compares."
  (let ((path (merge-pathnames (format nil "plan-0385-~d.xml" (random 1000000))
                               (uiop:temporary-directory)))
        (seen '()))
    (with-open-file (s path :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string *fixture* s))
    (unwind-protect
         (call "CL-XML-VOCABULARIES/XPATH-STREAM" "MAP-EVENTS"
               (call "CL-XML-VOCABULARIES/XPATH-STREAM" "MAKE-SCANNER-EVENT-SOURCE" path)
               (lambda (ev)
                 (when (eq (call "CL-XML-VOCABULARIES/XPATH-STREAM" "XEVENT-KIND" ev) :start-element)
                   (let ((sym (call "CL-XML-VOCABULARIES/XPATH-STREAM" "XEVENT-SYM" ev)))
                     (pushnew (if (and sym (symbolp sym)) :symbol :none) seen)))))
      (delete-file path))
    seen))

(defun matcher-verdicts ()
  "((LABEL . VERDICT)) for every matcher cell: :BY-NAME when it matched
   truthfully and under the lie, :BY-STRING when only truthfully,
   :CONTROL-FAILED when not even then, (:ERROR message) on a condition; and
   the scanner source's (:SYMBOL) or what it answered instead."
  (flet ((verdict (fn)
           (handler-case
               (call-with-liar
                (lambda ()
                  (cond ((not (funcall fn)) :control-failed)
                        ((let ((*lying* t)) (funcall fn)) :by-name)
                        (t :by-string))))
             (error (e) (list :error (princ-to-string e))))))
    (let* ((doc (funcall (getf (rest (assoc "sxml" *backends* :test #'string=)) :build)))
           (r (call "CL-XML-VOCABULARIES/DOM" "DOCUMENT-ELEMENT" doc))
           (c (find-if (lambda (e) (string= (symbol-name (nav:name e)) "c"))
                       (call "CL-XML-VOCABULARIES/DOM" "ELEMENT-CHILDREN" r)))
           (d (first (call "CL-XML-VOCABULARIES/DOM" "ATTRIBUTES" c))))
      (append (loop for (label . fn) in *matcher-cells*
                    collect (cons (format nil "sxml ~a" label)
                                  (verdict (lambda () (funcall fn r c d)))))
              (list (cons "scaffold SLICE-MATCHING-ATTRIBUTES defaulted"
                          (verdict #'defaulted-attribute-matched-p))
                    (cons "scanner source XEVENT-SYM"
                          (handler-case (scanner-event-symbols)
                            (error (e) (list :error (princ-to-string e))))))))))

(defun run ()
  "(values PASS FAIL 0 BOOKED). First the backends: the protocol's classes
   (PROTOCOL-CLASSES) against *BACKENDS*' — one check, failing on a class
   no row answers for or a row's class the protocol lacks. Then every cell
   OBSERVE finds against *BOOKED*: conforming and unbooked passes; violating
   and booked with exactly its classes is BOOKED; anything else fails, a
   booking OBSERVE no longer finds included. Last the matchers
   (MATCHER-VERDICTS, internal record of 2026-11-19): each must decide by NAME, none booked."
  (let ((pass 0) (fail 0) (booked 0))
    (format t "~&--- internal record of 2026-11-18 H1: navigator names are namespace-homed symbols ---~%")
    (let* ((protocol (protocol-classes))
           (rows (sort (remove-duplicates (loop for row in *backends* append (getf (rest row) :classes))
                                          :test #'string=)
                       #'string<))
           (missing (set-difference protocol rows :test #'string=))
           (extra (set-difference rows protocol :test #'string=)))
      (cond ((or missing extra)
             (incf fail)
             (format t "  x  backends: ~d protocol classes; no row for ~s; no protocol method for ~s~%"
                     (length protocol) missing extra))
            (t
             (incf pass)
             (format t "  +  backends: the ~d protocol classes, ~d rows~%"
                     (length protocol) (length *backends*)))))
    (let ((cells (observe)))
      (dolist (cell cells)
        (destructuring-bind (key . classes) cell
          (let ((booking (assoc key *booked* :test #'equal)))
            (cond ((and (conforming-p classes) (null booking))
                   (incf pass)
                   (format t "  +  ~{~a~^ ~} ~s~%" key classes))
                  ((and booking (equal (rest booking) classes))
                   (incf booked)
                   (format t "  b  ~{~a~^ ~} ~s~%" key classes))
                  (t
                   (incf fail)
                   (format t "  x  ~{~a~^ ~} ~s~@[, booked ~s~]~%" key classes (rest booking)))))))
      (dolist (booking *booked*)
        (unless (assoc (first booking) cells :test #'equal)
          (incf fail)
          (format t "  x  ~{~a~^ ~} booked ~s and no longer observed~%" (first booking) (rest booking)))))
    ;; the matchers decide by NAME (internal record of 2026-11-19): none booked
    (dolist (cell (matcher-verdicts))
      (destructuring-bind (label . verdict) cell
        (cond ((member verdict '(:by-name (:symbol)) :test #'equal)
               (incf pass)
               (format t "  +  matcher ~a ~s~%" label verdict))
              (t
               (incf fail)
               (format t "  x  matcher ~a ~s~%" label verdict)))))
    (format t "~&  navigator-name-symbols: pass ~d, fail ~d, booked ~d~%" pass fail booked)
    (values pass fail 0 booked)))
