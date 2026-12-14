;;;; test/foreign-doors.lisp — label foreign-doors (internal record of 2026-11-19, decision of 2026-11-19,
;;;; 2026-11-19; internal record of 2026-11-19, decision of 2026-11-19): a foreign tree is converted where
;;;; it enters the evaluator, and the caller gets its own nodes back.
;;;;
;;;; A FOREIGN tree is cxml-stp's, FXML's, cxml's DOM or cl-html5-parser's
;;;; (NAV:FOREIGN-NODE-P). One cell is a DOOR × BACKEND: a document of that
;;;; backend handed in at that door and the evaluator asked for its nodes
;;;; through the probe fn:foreign-doors-probe, an EXTENSION function (its row
;;;; in EVAL::*FN-ARG-CONVENTIONS* takes them as nodes). Each cell is judged
;;;; on THREE sides (internal record of 2026-11-19): the nodes the evaluator HOLDS (its converted
;;;; arguments for the probe, internal record of 2026-11-23) — does the engine own each (not
;;;; FOREIGN-NODE-P), is none the caller's, is its NAME stored (a second
;;;; NAV:NAME reaches no CL:INTERN), does NAV:FOREIGN-ORIGIN map it back to
;;;; one of the caller's; the nodes the probe RECEIVES — the caller's own
;;;; (NAV:ORIGIN-VALUE at its :NODE position); the nodes the API call
;;;; ANSWERS — none a copy's (the caller's own, or nodes the engine made).
;;;;
;;;; ADMITTED, all three, at every door: the runtime's document resolver
;;;; (D1), a URI scheme handler's HANDLE-DOC (D2) and HANDLE-COLLECTION (D3),
;;;; the API's context item (D4) and variables (D4v), XSLT's source (D5),
;;;; XQuery's context item (D6), the stylesheet (D7, read back through
;;;; document('')), the archive package (D8). D1-D3 passed the caller's own
;;;; nodes through until internal record of 2026-11-19 (decision of 2026-11-19, internal record of 2026-11-19 R1's option a),
;;;; because the caller is promised them back (cl-archive-xpath's
;;;; EVAL-XPATH, cl-archive-xpath-wml's functions): the promise is now kept
;;;; on the way back, and their twelve bookings are struck.
;;;;
;;;; HOW IT RUNS. In a CHILD SBCL holding the four backends' systems, ooxml
;;;; and xpointer (RUN-SUITE-IN-CHILD, tools/verify-everything.lisp). By hand,
;;;; with them loaded: (load "test/foreign-doors.lisp") (foreign-doors:run)

(defpackage #:foreign-doors
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom))
  (:export #:run #:observe #:*booked*))

(in-package #:foreign-doors)

(defparameter *fixture*
  "<?xml version='1.0'?><?top data?><r xmlns='urn:internal record of 2026-11-19:d' xmlns:p='urn:internal record of 2026-11-19:p' a='1' p:b='2' xml:lang='en'><p:c d='3'/><e/><?inner x?><!--c-->t</r>"
  "The XML rows' document: elements in a default namespace and prefixed,
   unprefixed / prefixed / xml: attributes, two processing instructions, a
   comment and text, in URIs no vocabulary registers.")

(defparameter *html* "<!DOCTYPE html><html><body><p class='x'>t</p><!--c--></body></html>"
  "The HTML5 row's document.")

(defparameter *sheet*
  "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform' xmlns:fn='http://www.w3.org/2005/xpath-functions'><xsl:template match='/'><out><xsl:value-of select='fn:foreign-doors-probe(//node() | //@*)'/></out></xsl:template></xsl:stylesheet>"
  "D5's stylesheet: the source's every node handed to the probe.")

(defparameter *self-sheet*
  "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform' xmlns:fn='http://www.w3.org/2005/xpath-functions'><xsl:template match='/'><out><xsl:value-of select='fn:foreign-doors-probe(document(&quot;&quot;)//node() | document(&quot;&quot;)//@*)'/></out></xsl:template></xsl:stylesheet>"
  "D7's stylesheet, parsed by each backend: its OWN nodes, read back
   through document(''), handed to the probe.")

(defun build (backend text)
  "TEXT parsed by BACKEND's library (:STP :FXML :CXML), or *HTML* by
   cl-html5-parser (:HTML5)."
  (let ((octets (sb-ext:string-to-octets text :external-format :utf-8)))
    (ecase backend
      (:stp (cxml:parse octets (cxml-stp:make-builder)))
      (:fxml (fxml:parse octets (fxml.rune-dom:make-dom-builder)))
      (:cxml (cxml:parse octets (cxml-dom:make-dom-builder)))
      (:html5 (nav:parse-html *html*)))))

(defvar *probed* '()
  "The nodes fn:foreign-doors-probe RECEIVED in the cell being run.")

(defvar *held* '()
  "The nodes the evaluator HELD for fn:foreign-doors-probe in the cell being
   run: its converted arguments, before an extension's :NODE positions are
   mapped back (CALL-RECORDING-HELD).")

(defun |com.afluentlife.fn|::|foreign-doors-probe| (nodes)
  "fn:foreign-doors-probe($nodes) as xs:integer — keeps NODES, the nodes it
   receives (the caller's own, internal record of 2026-11-19), in *PROBED*, and answers how
   many. Registered :NODE in
   EVAL::*FN-ARG-CONVENTIONS* (the form after this one): an extension
   function not in that table is handed its arguments atomized (internal record of 2026-11-19
   S1)."
  (let ((list (if (listp nodes) nodes (list nodes))))
    (setf *probed* (append *probed* list))
    (length list)))

(defun |com.afluentlife.fn|::|foreign-doors-children| (node)
  "fn:foreign-doors-children($node) — the element children of the node it
   receives, read by the navigator: an extension function answering nodes
   of the caller's tree, as cl-archive-xpath-wml's fn:wml-style-of does
   (internal record of 2026-11-19's D10, admitted at BUILTIN-RESULT-DOOR). Registered :NODE
   beside the probe."
  (let ((n (if (listp node) (first node) node)))
    (and n (remove-if-not (lambda (c) (eq (nav:node-type c) :element))
                          (nav:child-nodes (if (eq (nav:node-type n) :document)
                                               (nav:document-element n)
                                               n))))))

(defparameter *probe-conventions*
  '(("foreign-doors-probe" :node) ("foreign-doors-children" :node))
  "The probes' rows of *FN-ARG-CONVENTIONS*, :NODE beside each. Bound onto
   the table's head for RUN only (CALL-WITH-PROBES), never pushed at load:
   a row left in the global table makes every later suite's built-in calls
   pay EXTENSION-FUNCTION-P's lookup, which put four perf-ratchet cases over
   their ceilings at the i185 integration.")

(defun call-with-probes (thunk)
  "THUNK called with the probes registered as a dependent registers its
   functions: their rows on the head of *FN-ARG-CONVENTIONS*, sharing the
   engine's table as its tail."
  (let ((cl-xml-vocabularies/eval::*fn-arg-conventions*
          (append *probe-conventions* cl-xml-vocabularies/eval::*fn-arg-conventions*)))
    (funcall thunk)))

(defvar *interns* 0
  "CL:INTERN calls counted while CALL-COUNTING-INTERNS has INTERN encapsulated.")

(defun call-counting-interns (thunk)
  "THUNK called with CL:INTERN encapsulated to count its calls into
   *INTERNS* (the names suite's way of telling a stored NAME from one
   interned per call), unencapsulated on every exit."
  (sb-ext:without-package-locks
    (sb-int:encapsulate 'intern 'foreign-doors-count
                        (lambda (f &rest args) (incf *interns*) (apply f args))))
  (unwind-protect (funcall thunk)
    (sb-ext:without-package-locks
      (sb-int:unencapsulate 'intern 'foreign-doors-count))))

(defun call-recording-held (thunk)
  "THUNK called with EVAL::EXTENSION-NODE-ARGUMENTS encapsulated to keep, in
   *HELD*, the nodes the evaluator holds for fn:foreign-doors-probe (the
   first of its converted arguments, before an extension's :NODE positions
   are mapped back), unencapsulated on every exit. Recorded there, not at
   CONVERT-FN-ARGS: a static call's site of a builtin the census has no row
   for calls %CONVERT-FN-ARGS (BUILTIN-CONVERTER, internal record of 2026-11-23), and both
   converters call EXTENSION-NODE-ARGUMENTS by name (internal record of 2026-11-23)."
  (sb-ext:without-package-locks
    (sb-int:encapsulate 'cl-xml-vocabularies/eval::extension-node-arguments 'foreign-doors-held
                        (lambda (f fn-sym convs args)
                          (when (string= (symbol-name fn-sym) "foreign-doors-probe")
                            (let ((v (first args)))
                              (setf *held* (append *held* (if (listp v) v (list v))))))
                          (funcall f fn-sym convs args))))
  (unwind-protect (funcall thunk)
    (sb-ext:without-package-locks
      (sb-int:unencapsulate 'cl-xml-vocabularies/eval::extension-node-arguments 'foreign-doors-held))))

(defun caller-nodes (root)
  "Every node of ROOT's tree the caller holds — descendants-or-self and
   their attributes — as an EQ set."
  (let ((set (make-hash-table :test 'eq)))
    (labels ((walk (n)
               (setf (gethash n set) t)
               (when (eq (nav:node-type n) :element)
                 (dolist (a (nav:attributes n)) (setf (gethash a set) t)))
               (mapc #'walk (nav:child-nodes n))))
      (walk root))
    set))

(defun verdict (root answered)
  "The class of a cell over ROOT's tree, ANSWERED the API call's value:
   :ADMITTED when every node the evaluator held (*HELD*) is engine-owned,
   none is the caller's, every named one's NAME is stored and every one maps
   back (NAV:FOREIGN-ORIGIN) to one of the caller's, AND every node the
   probe received (*PROBED*) is one of the caller's own, AND no node
   ANSWERED is a copy's (each the caller's or one the engine made);
   :PASSED-THROUGH when the evaluator held the caller's own nodes, their
   NAMEs interned per call; :EMPTY when it held nothing; else (:MIXED N
   OWNED EQ STORED NAMED MAPPED RECEIVED-OF-CALLER RECEIVED ANSWERED-COPIES)."
  (let ((caller (caller-nodes root))
        (n 0) (owned 0) (eq 0) (stored 0) (named 0) (mapped 0))
    (call-counting-interns
     (lambda ()
       (dolist (x (remove-if-not #'nav:node-p *held*))
         (incf n)
         (unless (nav:foreign-node-p x) (incf owned))
         (when (gethash x caller) (incf eq))
         (when (gethash (nav:foreign-origin x) caller) (incf mapped))
         (when (member (nav:node-type x) '(:element :attribute :processing-instruction))
           (incf named)
           (nav:name x)
           (let ((before *interns*))
             (nav:name x)
             (when (= before *interns*) (incf stored)))))))
    (let* ((received (remove-if-not #'nav:node-p *probed*))
           (of-caller (count-if (lambda (x) (gethash x caller)) received))
           (copies (count-if (lambda (x) (and (nav:node-p x) (not (nav:foreign-node-p x))
                                              (nav:foreign-origin x)))
                             (if (listp answered) answered (list answered)))))
      (cond ((zerop n) :empty)
            ((and (= owned n) (zerop eq) (= stored named) (= mapped n)
                  (= of-caller (length received)) (zerop copies))
             :admitted)
            ((and (plusp eq) (< stored named) (zerop mapped)) :passed-through)
            (t (list :mixed n owned eq stored named mapped of-caller (length received) copies))))))

(defclass foreign-doors-handler (cl-xml-vocabularies/fn::uri-scheme-handler)
  ((document :accessor handler-document :initform nil))
  (:documentation "D2's and D3's scheme handler, foreign-doors:, answering
   whatever document the cell gives it."))

(defmethod cl-xml-vocabularies/fn::handle-doc ((h foreign-doors-handler) uri)
  (declare (ignore uri))
  (handler-document h))

(defmethod cl-xml-vocabularies/fn::handle-collection ((h foreign-doors-handler) uri)
  (declare (ignore uri))
  (list (handler-document h)))

(defparameter *handler*
  (cl-xml-vocabularies/fn::register-uri-scheme-handler
   "foreign-doors" (make-instance 'foreign-doors-handler))
  "The registered foreign-doors: scheme handler.")

(defun xpath (expression &key context variables)
  "EXPRESSION through EVALUATE-XPATH, the API's door: CONTEXT the context
   item, VARIABLES an alist of (NAME . VALUE)."
  (let ((env (cl-xml-vocabularies/eval:make-environment)))
    (when context
      (setf env (cl-xml-vocabularies/eval:env-with-context-item env context)))
    (loop for (name . value) in variables
          do (setf env (cl-xml-vocabularies/eval::env-bind-variable env name value)))
    (cl-xml-vocabularies/eval:evaluate-xpath expression :environment env)))

(defun probed (document)
  "(fn:foreign-doors-probe(N), N), N every node of the tree DOCUMENT (an
   expression; \"\" the context item's) names: the probe sees what the
   evaluator holds, and the call answers the same nodes to its caller."
  (let ((n (if (string= document "")
               "//node() | //@*"
               (format nil "~a//node() | ~:*~a//@*" document))))
    (format nil "(fn:foreign-doors-probe(~a), ~:*~a)" n)))

(defparameter *doors*
  `(("D1-resolver" (:stp :fxml :cxml :html5)
     ,(lambda (root)
        (cl-xml-vocabularies/fn:with-xpath-context
            (:document-resolver (lambda (u) (and (equal u "foreign-doors-d1.xml") root)))
          (xpath (probed "doc('foreign-doors-d1.xml')")))))
    ("D2-scheme" (:stp :fxml :cxml :html5)
     ,(lambda (root)
        (setf (handler-document *handler*) root)
        (xpath (probed "doc('foreign-doors:d')"))))
    ("D3-collection" (:stp :fxml :cxml :html5)
     ,(lambda (root)
        (setf (handler-document *handler*) root)
        (xpath (probed "collection('foreign-doors:c')"))))
    ("D4-context" (:stp :fxml :cxml :html5)
     ,(lambda (root) (xpath (probed "") :context root)))
    ("D4v-variable" (:stp :fxml :cxml :html5)
     ,(lambda (root) (xpath (probed "$v") :variables (list (cons "v" root)))))
    ("D5-xslt-source" (:stp :fxml :cxml :html5)
     ,(lambda (root) (cl-xml-vocabularies/xslt::transform (nav:parse-xml *sheet*) root)))
    ("D6-xquery-context" (:stp :fxml :cxml :html5)
     ,(lambda (root)
        (cl-xml-vocabularies/xquery::evaluate-xquery
         (probed "")
         :environment (cl-xml-vocabularies/eval:env-with-context-item
                       (cl-xml-vocabularies/eval:make-environment) root))))
    ("D7-stylesheet" (:stp :fxml :cxml)
     ,(lambda (root) (cl-xml-vocabularies/xslt::transform root (nav:parse-xml "<x/>")))
     :text ,*self-sheet*)
    ("D8-archive" (:fxml)
     ,(lambda (root)
        (let ((package (make-instance (find-symbol "DOCX-DOCUMENT" "CL-XML-VOCABULARIES/ARCHIVE"))))
          (setf (gethash (funcall (find-symbol "NORMALISE-PART-NAME" "CL-XML-VOCABULARIES/ARCHIVE")
                                  (funcall (find-symbol "MAIN-PART-NAME" "CL-XML-VOCABULARIES/ARCHIVE")
                                           package))
                         (funcall (find-symbol "PARTS-CACHE" "CL-XML-VOCABULARIES/ARCHIVE") package))
                root)
          (xpath (probed "") :context package)))))
  "(DOOR BACKENDS FUNCTION [:text TEXT]): FUNCTION hands the document ROOT
   (TEXT, default *FIXTURE*, parsed by each of BACKENDS) in at DOOR and
   answers the API call's value. D8's archive package delegates to ROOT as
   its main part.")

(defun observe ()
  "Every cell over *DOORS*: an alist of ((DOOR BACKEND) . VERDICT), VERDICT
   (:ERROR TEXT) for a cell that signalled."
  (call-recording-held
   (lambda ()
     (loop for (door backends function . options) in *doors*
           append (loop for backend in backends
                        collect (cons (list door backend)
                                      (let ((*probed* '()) (*held* '()))
                                        (handler-case
                                            (let* ((root (build backend (getf options :text *fixture*)))
                                                   (answered (funcall function root)))
                                              (verdict root answered))
                                          (error (e)
                                            (list :error (substitute #\Space #\Newline
                                                                     (princ-to-string e))))))))))))

(defparameter *booked*
  ;; a cxml-DOM stylesheet: the cxml navigator answers none of its
  ;; namespace declarations, so `fn' is unbound at compile — at the base
  ;; (internal record of 2026-11-19 S1, before any door) as in the copy, which carries what
  ;; the backend answers
  '((("D7-stylesheet" :cxml)
     (:error "XPST0081 — fn:foreign-doors-probe: the prefix fn is not bound to a namespace")))
  "The cells that do NOT admit, as measured: ((DOOR BACKEND) VERDICT).
   Two-sided (RUN): a booked cell that admits, or answers anything else,
   fails, as an unbooked cell that does not admit does. The resolver's and
   the scheme handler's twelve cells (D1-D3 × four backends,
   PASSED-THROUGH: the caller was promised its own nodes back) were booked
   from internal record of 2026-11-19 S2 until internal record of 2026-11-19 S2 admitted there and kept the promise
   on the way back (decision of 2026-11-19). One cell fails as it did at the base,
   the cxml-DOM stylesheet.")

(defun checks ()
  "The door's own properties, each (LABEL . PASSED-P): FOREIGN-NODE-P's
   classes; one copy a document however often it is admitted; the way back
   (FOREIGN-ORIGIN) and its absence for the engine's own nodes; XPointer's
   API still locating the CALLER's node; ADMIT-VALUE and ADMIT-BINDINGS
   copying nothing when nothing is foreign; and internal record of 2026-11-19's: ORIGIN-VALUE,
   the extension test, one copy for a document doc() answers under two
   URIs, an extension's answer admitted (D10)."
  (let* ((fxml (build :fxml *fixture*))
         (scaffold (nav:parse-xml *fixture*))
         (copy (nav:admit-node fxml))
         (list (list 1 "s" scaffold))
         (bindings (list (cons 'x scaffold))))
    (flet ((try (thunk) (handler-case (funcall thunk) (error () nil))))
      (list
       (cons "FOREIGN-NODE-P: every foreign backend's document"
             (try (lambda () (every (lambda (b) (nav:foreign-node-p (build b *fixture*)))
                                    '(:stp :fxml :cxml :html5)))))
       (cons "FOREIGN-NODE-P: no engine node, string or number"
             (notany #'nav:foreign-node-p (list scaffold copy "s" 42 nil)))
       (cons "ADMIT-NODE: one copy a document, however often admitted"
             (and (eq copy (nav:admit-node fxml))
                  (not (nav:foreign-node-p copy))
                  (eq (nav:node-type copy) :document)))
       (cons "ADMIT-NODE: an inner node lands on its copy's node"
             (try (lambda ()
                    (let* ((element (nav:document-element fxml))
                           (admitted (nav:admit-node element)))
                      (and (eq admitted (nav:document-element copy))
                           (eq element (nav:foreign-origin admitted)))))))
       (cons "FOREIGN-ORIGIN: the copy's document is the caller's"
             (eq fxml (nav:foreign-origin copy)))
       (cons "FOREIGN-ORIGIN: none for the engine's own node"
             (null (nav:foreign-origin (nav:document-element scaffold))))
       (cons "XPointer over an FXML document locates the CALLER's node"
             (try (lambda ()
                    (let ((found (funcall (find-symbol "RESOLVE-POINTER-STRING"
                                                       "CL-XML-VOCABULARIES/XPOINTER")
                                          "xmlns(p=urn:plan-0382:p)xpointer(//p:c)" fxml)))
                      (eq (if (listp found) (first found) found)
                          (first (nav:child-nodes (nav:document-element fxml))))))))
       (cons "ADMIT-VALUE and ADMIT-BINDINGS: nothing foreign, nothing copied"
             (and (eq list (nav:admit-value list))
                  (eq bindings (nav:admit-bindings bindings))))
       ;; A PI's name is its target (XDM 3.1 §6.6.3); cxml-stp's adapter
       ;; answered QUALIFIED-NAME "" for it, so name() was "" where the
       ;; language reads the caller's cxml-stp nodes (internal record of 2026-11-19 R-PI)
       (cons "name() of a cxml-stp PI through the resolver door is its target"
             (try (lambda ()
                    (let ((stp (build :stp *fixture*)))
                      (equal "top,inner"
                             (cl-xml-vocabularies/fn:with-xpath-context
                                 (:document-resolver (lambda (u) (and (equal u "foreign-doors-pi.xml") stp)))
                               (xpath "string-join(doc('foreign-doors-pi.xml')//processing-instruction()/name(), ',')")))))))
       (cons "ORIGIN-VALUE: a copy's node back as the caller's, others as themselves"
             (try (lambda ()
                    (let ((element (nav:document-element scaffold)))
                      (and (equal (list fxml element 1)
                                  (nav:origin-value (list copy element 1)))
                           (eq list (nav:origin-value list))
                           (eq fxml (nav:origin-value copy)))))))
       (cons "EXTENSION-FUNCTION-P: the probe's row, not fn:name's"
             (and (cl-xml-vocabularies/eval::extension-function-p
                   '|com.afluentlife.fn|::|foreign-doors-probe|)
                  (not (cl-xml-vocabularies/eval::extension-function-p
                        '|com.afluentlife.fn|::|name|))))
       ;; a static call's site chooses its converter once (internal record of 2026-11-23); the
       ;; choice is the census row's, which no registration changes, so the
       ;; probe's is the same registered or not (internal record of 2026-11-23)
       (cons "BUILTIN-CONVERTER: the probe's choice the same registered or not"
             (let ((probe '|com.afluentlife.fn|::|foreign-doors-probe|))
               (eq (cl-xml-vocabularies/eval::builtin-converter probe)
                   (let ((cl-xml-vocabularies/eval::*fn-arg-conventions*
                           cl-xml-vocabularies/eval::*engine-fn-arg-conventions*))
                     (cl-xml-vocabularies/eval::builtin-converter probe)))))
       (cons "D1: one document under two URIs is one copy, and the caller's back"
             (try (lambda ()
                    (let ((other (build :fxml *fixture*)))
                      (cl-xml-vocabularies/fn:with-xpath-context
                          (:document-resolver (lambda (u) (and (member u '("a.xml" "b.xml") :test #'equal)
                                                               other)))
                        (and (eq :true (xpath "doc('a.xml') is doc('b.xml')"))
                             (let ((v (xpath "doc('a.xml')")))
                               (eq other (if (listp v) (first v) v)))
                             (eq (nav:admit-node other) (nav:admit-node other))))))))
       (cons "D10: an extension's answer of the caller's tree is admitted"
             (try (lambda ()
                    (let ((other (build :stp *fixture*)) (*probed* '()) (*held* '()))
                      (call-recording-held
                       (lambda ()
                         (cl-xml-vocabularies/fn:with-xpath-context
                             (:document-resolver (lambda (u) (and (equal u "a.xml") other)))
                           (xpath "fn:foreign-doors-probe(fn:foreign-doors-children(doc('a.xml')))"))))
                      (let ((children (remove-if-not (lambda (c) (eq (nav:node-type c) :element))
                                                     (nav:child-nodes (nav:document-element other)))))
                        (and children
                             (equal *probed* children)
                             (= (length *held*) (length children))
                             (notany #'nav:foreign-node-p *held*)
                             (equal children (mapcar #'nav:foreign-origin *held*))))))))))))

(defun %run ()
  "RUN's body, the probes registered (CALL-WITH-PROBES).
   (values PASS FAIL 0 BOOKED). CHECKS, each one cell; then every OBSERVE
   cell against *BOOKED*: :ADMITTED and unbooked passes; booked with exactly
   its verdict is BOOKED; anything else fails, a booking no cell answers
   included."
  (let ((pass 0) (fail 0) (booked 0))
    (format t "~&--- internal record of 2026-11-19, internal record of 2026-11-19: foreign trees admitted at the door, the caller's nodes back ---~%")
    (loop for (label . ok) in (checks)
          do (if ok (incf pass) (incf fail))
             (format t "  ~:[x~;+~]  ~a~%" ok label))
    (let ((cells (observe)))
      (loop for (key . verdict) in cells
            for booking = (assoc key *booked* :test #'equal)
            do (cond ((and (eq verdict :admitted) (null booking))
                      (incf pass)
                      (format t "  +  ~{~a ~(~a~)~} ~s~%" key verdict))
                     ((and booking (equal (second booking) verdict))
                      (incf booked)
                      (format t "  b  ~{~a ~(~a~)~} ~s~%" key verdict))
                     (t
                      (incf fail)
                      (format t "  x  ~{~a ~(~a~)~} ~s~@[, booked ~s~]~%"
                              key verdict (second booking)))))
      (dolist (booking *booked*)
        (unless (assoc (first booking) cells :test #'equal)
          (incf fail)
          (format t "  x  ~{~a ~(~a~)~} booked ~s and no longer observed~%"
                  (first booking) (second booking)))))
    (format t "~&  foreign-doors: pass ~d, fail ~d, booked ~d~%" pass fail booked)
    (values pass fail 0 booked)))

(defun run ()
  "(values PASS FAIL 0 BOOKED): %RUN with the probes registered for this
   run only (CALL-WITH-PROBES)."
  (call-with-probes #'%run))
