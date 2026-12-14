;;;; xsd-frames-differential.lisp — VALIDATE-INSTANCE's frames against the walk they replaced
;;;;
;;;; Streamed validation step X (docs/backlog/streamed-validation.xhtml,
;;;; Layer V; review of PR #42, SX3, 2026-10-19). Every call the suites
;;;; below make to XSD:VALIDATE-INSTANCE — the per-element frames over
;;;; compiled content automata — is judged a second time by
;;;; XSD::VALIDATE-INSTANCE-REFERENCE, the recursive walk kept verbatim as
;;;; the oracle, on the same node with the same arguments:
;;;;
;;;;   :XSD     every XSD test (run-xsd-tests)
;;;;   :XSLT    the XSLT 3.0 sets validation, import-schema, attribute
;;;;            (attribute-150x) and error (error-1555*)
;;;;   :QT3     the QT3 sets prod/ValidateExpr.xml, prod/SchemaImport.xml
;;;;            (the substitution-group cases) and fn/idref.xml
;;;;   :INLINE  the cells below, written here
;;;;
;;;; THE REFERENCE RUNS FIRST, on the tree as the caller handed it: its
;;;; ANNOTATE and MARK-INSIGNIFICANT-WHITESPACE only record and the value-
;;;; constraint hook is off for it, so it changes nothing the frames then
;;;; read. (The other order is wrong: a host's annotation changes what
;;;; NAV:ATTRIBUTES answers — the default-attribute materializer — and a
;;;; reference run second saw attributes the frames never had; SX4.) The
;;;; frames then run with the caller's own callbacks, and their result is
;;;; what the caller gets.
;;;;
;;;; Each call is compared: the same VERDICT (:valid, :invalid, :undeclared
;;;; — no top-level declaration —, :xsi-unresolved, :invalid-document, or
;;;; :refused when it signalled), the same CODE the XSLT strict seam would
;;;; raise for it (XTTE1512 / XTTE1510 / XTTE1555), the same FIRST
;;;; violation and the same violation LIST, in order; then the document
;;;; violations and the annotations, in order, and the insignificant-
;;;; whitespace marks as a set (a mark is a flag on a node: a streamed
;;;; parent cannot mark before its children without holding their marks).
;;;;
;;;; THE :STREAM READING (XT2, 2026-10-20). (RUN :READING :STREAM) judges
;;;; the XSD STREAM DRIVER (XSD-VALIDATE-STREAM: the same frames on fold
;;;; taps and obligations, src/xsd/xsd-stream.lisp) instead of the frames on
;;;; the tree. Each node is serialized (%SERIALIZE, with namespace fixup; an
;;;; element becomes its own document's element, judged as an element) and
;;;; streamed; the same comparisons are made, with annotations and marks
;;;; named by %NODE-KEY (kind, expanded name, a text node's string), since a
;;;; stream's nodes are not the tree's. The caller still gets the frames'
;;;; result. A call whose stream tap left a :SCOPE obligation unjudged — an
;;;; identity constraint, which step K (the x86-64 Linux machine) judges over events — is printed
;;;; as XFD-SEAM and counted apart: its streamed verdict is partial by
;;;; design.
;;;;
;;;; THE CONTROL. Before the suites, the :INLINE cells are judged once
;;;; with the content automaton broken (CM-FINISH refuses every content
;;;; model), in the reading being run: RUN refuses to report a verdict
;;;; unless that control disagrees — a differential that cannot see a
;;;; broken matcher is not evidence.
;;;;
;;;;   sbcl --dynamic-space-size 3072 --non-interactive \
;;;;        --eval '(asdf:load-system "cl-xml-vocabularies/xquery")' \
;;;;        --eval '(ql:quickload "cl-xml-vocabularies/test")' \
;;;;        --eval '(asdf:load-system "cl-xml-vocabularies/xsd-test")' \
;;;;        --load tools/corpus-cache.lisp \
;;;;        --load tools/xsd-frames-differential.lisp \
;;;;        --eval '(xsd-frames-differential:run :reading :stream)'
;;;;
;;;; (:READING :FRAMES, the default, is step X's differential.) RUN prints
;;;; an `XFD' line per suite and class, every disagreement, and the
;;;; control's count; it returns the number of disagreements (NIL when the
;;;; control failed to disagree).

(defpackage #:xsd-frames-differential
  (:use #:cl)
  (:export #:run #:judge #:+inline-cells+))

(in-package #:xsd-frames-differential)

(defvar *suite* nil "The suite whose calls are being judged.")
(defvar *case* nil "The case making the call: its name, or the call's ordinal.")
(defvar *rows* nil "One row per judged call: (SUITE CASE CLASS REFERENCE FRAMES).")
(defvar *calls* 0)

(defvar *reading* :frames
  "What is judged against the reference: :FRAMES, VALIDATE-INSTANCE's frames
   on the caller's tree; :STREAM, the XSD stream driver over the same node
   serialized (XT1/XT2, 2026-10-20).")

(defparameter +inline-schema+
  "<xs:schema xmlns:xs='http://www.w3.org/2001/XMLSchema' targetNamespace='urn:intel-sx-xfd'
              xmlns:t='urn:intel-sx-xfd' elementFormDefault='qualified'>
    <xs:element name='s'><xs:complexType><xs:sequence>
      <xs:element name='a'/><xs:element name='b' minOccurs='0' maxOccurs='2'/>
      <xs:choice><xs:element name='c'/><xs:element name='d' type='xs:integer'/></xs:choice>
    </xs:sequence><xs:attribute name='k' type='xs:integer'/></xs:complexType></xs:element>
    <xs:element name='al'><xs:complexType><xs:all>
      <xs:element name='x'/><xs:element name='y' minOccurs='0'/>
    </xs:all></xs:complexType></xs:element>
    <xs:element name='h' type='xs:string'/>
    <xs:element name='m' substitutionGroup='t:h' type='xs:string'/>
    <xs:element name='sg'><xs:complexType><xs:sequence>
      <xs:element ref='t:h' maxOccurs='unbounded'/>
      <xs:any namespace='##other' processContents='lax' minOccurs='0'/>
    </xs:sequence></xs:complexType></xs:element>
    <xs:element name='dv' type='xs:string' default='dflt'/>
    <xs:element name='wrap'><xs:complexType><xs:choice maxOccurs='unbounded'>
      <xs:element ref='t:s'/><xs:element ref='t:al'/><xs:element ref='t:sg'/><xs:element ref='t:dv'/>
    </xs:choice></xs:complexType></xs:element>
  </xs:schema>"
  "The :INLINE suite's schema (urn:intel-sx-xfd).")

(defparameter +inline-cells+
  '("<s><a/><c/></s>"
    "<s k='1'><a/><b/><b/><d>4</d></s>"
    "<s k='x'><a/><b/><b/><b/><c/></s>"
    "<s><zz/>x</s>"
    "<s>x<zz/>y</s>"
    "<s>t<a/>u<d>no</d>v</s>"
    "<s><a>text</a><c/></s>"
    "<al><y/><x/></al>"
    "<al>z<x/><x/></al>"
    "<sg><h>1</h><m>2</m><q:z xmlns:q='urn:intel-sx-xfd-other'/></sg>"
    "<sg><h>1</h><zz/></sg>"
    "<dv/>"
    "<dv>v</dv>")
  "The :INLINE cells: each judged at top level and nested in <wrap>, in the
   schema's namespace. They include the order SX3 is about: text in
   element-only content around a child that is not permitted.")

(defun %parse (text)
  (cl-xml-vocabularies/dom:parse-xml (coerce text '(simple-array character (*)))))

(defun %qualify (cell)
  "CELL with the inline schema's namespace declared on its root."
  (let ((end (position-if (lambda (c) (member c '(#\> #\Space #\/))) cell)))
    (concatenate 'string (subseq cell 0 end) " xmlns='urn:intel-sx-xfd'" (subseq cell end))))

(defun %inline-vocabulary ()
  (let ((vocab (cl-xml-vocabularies/xsd:walk-xsd-tree
                (cl-xml-vocabularies/dom:document-element (%parse +inline-schema+)))))
    (cl-xml-vocabularies/xsd::finalise-vocabulary vocab)
    vocab))

;;; ------------------------------------------------------------------
;;; The :STREAM reading: the node as octets, through the stream driver
;;; ------------------------------------------------------------------

(defun %escape (text out attribute-p)
  "TEXT written to OUT as XML character data (or, ATTRIBUTE-P, an attribute
   value in double quotes): the characters that would not read back as
   themselves, as references."
  (loop for c across text
        do (case c
             (#\& (write-string "&amp;" out))
             (#\< (write-string "&lt;" out))
             (#\> (write-string "&gt;" out))
             (#\" (write-string (if attribute-p "&quot;" "\"") out))
             (#\Return (write-string "&#13;" out))
             (#\Tab (if attribute-p (write-string "&#9;" out) (write-char c out)))
             (#\Newline (if attribute-p (write-string "&#10;" out) (write-char c out)))
             (t (write-char c out)))))

(defun %prefix-of (qualified-name)
  (let ((colon (position #\: qualified-name)))
    (if colon (subseq qualified-name 0 colon) "")))

(defun %namespace-declaration-p (attribute)
  (or (equal (cl-xml-vocabularies/dom:namespace-uri attribute) "http://www.w3.org/2000/xmlns/")
      (equal (cl-xml-vocabularies/dom:local-name attribute) "xmlns")))

(defun %wanted-bindings (element)
  "ELEMENT's in-scope bindings, with its own name's and its attributes'
   prefixes bound to their namespaces (a constructed tree may carry a name
   no namespace node declares): namespace fixup, as a serializer does."
  (let ((bindings (remove "xml" (copy-list (cl-xml-vocabularies/dom:in-scope-namespace-bindings element))
                          :key #'car :test #'equal)))
    (flet ((bind (prefix uri)
             (unless (equal (cdr (assoc prefix bindings :test #'equal)) uri)
               (setf bindings (acons prefix uri (remove prefix bindings :key #'car :test #'equal))))))
      (bind (%prefix-of (cl-xml-vocabularies/dom:qualified-name element))
            (or (cl-xml-vocabularies/dom:namespace-uri element) ""))
      (dolist (a (cl-xml-vocabularies/dom:attributes element))
        (let ((uri (or (cl-xml-vocabularies/dom:namespace-uri a) "")))
          (unless (or (%namespace-declaration-p a) (equal uri "")
                      (equal uri "http://www.w3.org/XML/1998/namespace"))
            (bind (%prefix-of (cl-xml-vocabularies/dom:qualified-name a)) uri)))))
    bindings))

(defun %write-node (node out outer)
  "NODE as XML to OUT; OUTER the bindings its parent element declared."
  (case (cl-xml-vocabularies/dom:node-type node)
    (:document (dolist (c (cl-xml-vocabularies/dom:child-nodes node))
                 (unless (eq (cl-xml-vocabularies/dom:node-type c) :text)
                   (%write-node c out '()))))
    (:element
     (let ((name (cl-xml-vocabularies/dom:qualified-name node))
           (bindings (%wanted-bindings node)))
       (format out "<~a" name)
       (dolist (b bindings)
         (unless (or (equal (cdr (assoc (car b) outer :test #'equal)) (cdr b))
                     ;; no default namespace, and none to undeclare
                     (and (equal (car b) "") (equal (cdr b) "") (not (assoc "" outer :test #'equal))))
           (format out (if (equal (car b) "") " xmlns=\"" " xmlns:~a=\"") (car b))
           (%escape (cdr b) out t)
           (write-char #\" out)))
       (dolist (a (cl-xml-vocabularies/dom:attributes node))
         (unless (%namespace-declaration-p a)
           (format out " ~a=\"" (cl-xml-vocabularies/dom:qualified-name a))
           (%escape (cl-xml-vocabularies/dom:string-value a) out t)
           (write-char #\" out)))
       (write-char #\> out)
       (dolist (c (cl-xml-vocabularies/dom:child-nodes node))
         (%write-node c out bindings))
       (format out "</~a>" name)))
    (:text (%escape (cl-xml-vocabularies/dom:string-value node) out nil))
    (:comment (format out "<!--~a-->" (cl-xml-vocabularies/dom:string-value node)))
    (:processing-instruction
     (format out "<?~a ~a?>" (cl-xml-vocabularies/dom:local-name node)
             (cl-xml-vocabularies/dom:string-value node)))
    (t (error "the :STREAM reading cannot serialize a ~(~a~) node" (cl-xml-vocabularies/dom:node-type node)))))

(defun %serialize (node)
  "NODE — a document or an element — as the text a stream reads: an
   element becomes its own document's element."
  (with-output-to-string (out) (%write-node node out '())))

(defun %node-key (node)
  "A node named so that a tree's and a stream's compare: its kind and
   expanded name, and a text node's string. A name a node kind lacks is
   \"\" (a tree's text node answers \"\", a stream's NIL)."
  (list (cl-xml-vocabularies/dom:node-type node)
        (or (cl-xml-vocabularies/dom:namespace-uri node) "")
        (or (cl-xml-vocabularies/dom:local-name node) "")
        (and (eq (cl-xml-vocabularies/dom:node-type node) :text)
             (cl-xml-vocabularies/dom:string-value node))))

(defun %stream-reading (node vocabularies keys annotations marks)
  "VALIDATE-INSTANCE's four values for NODE by the XSD stream driver
   (XSD-VALIDATE-STREAM) over NODE serialized, pushing its annotations, as
   (KIND URI LOCAL TEXT TYPE-URI TYPE-LOCAL), and its marks, as %NODE-KEYs,
   onto the cars of ANNOTATIONS and MARKS — or (:REFUSED WHY). A tap that
   left a :SCOPE obligation unjudged (an identity constraint, step K's)
   answers (:SCOPE-SEAM PATHS RESULT): its verdict is partial by design,
   and RESULT is to be judged against a reference that leaves them
   unjudged too."
  (handler-case
      (multiple-value-bind (violations found xsi document tap)
          (apply #'cl-xml-vocabularies/xsd::xsd-validate-stream (%serialize node) vocabularies
                 :element-root (eq (cl-xml-vocabularies/dom:node-type node) :element)
                 :annotate (lambda (n u l) (push (append (%node-key n) (list u l)) (car annotations)))
                 :mark-insignificant-whitespace (lambda (n) (push (%node-key n) (car marks)))
                 keys)
        (let ((unjudged (cl-xml-vocabularies/xsd::xsd-tap-unjudged-scopes tap)))
          (if unjudged
              (list :scope-seam (mapcar #'cl-xml-vocabularies/dom:ob-path unjudged)
                    (list violations found xsi document))
              (list violations found xsi document))))
    (error (e) (list :refused (princ-to-string e)))))

;;; ------------------------------------------------------------------
;;; Judging one call
;;; ------------------------------------------------------------------

(defun %verdict (result)
  (case (first result)
    (:refused :refused)
    (:scope-seam :scope-seam)
    (t (destructuring-bind (violations found xsi document) result
         (cond ((not found) :undeclared)
               (xsi :xsi-unresolved)
               (violations :invalid)
               (document :invalid-document)
               (t :valid))))))

(defun %code (result)
  "The code the XSLT strict seam raises for RESULT, or NIL when valid."
  (case (%verdict result)
    (:undeclared "XTTE1512")
    ((:xsi-unresolved :invalid) "XTTE1510")
    (:invalid-document "XTTE1555")
    (:refused :refused)))

(defun %without (keys drop)
  (loop for (k v) on keys by #'cddr unless (member k drop) append (list k v)))

(defun %class (ref new)
  "The first way NEW (the frames', or the stream's) differs from the
   reference's REF, or :AGREE. Each is (RESULT ANNOTATIONS MARKS), RESULT
   the four values or (:REFUSED WHY)."
  (destructuring-bind (rr ra rm) ref
    (destructuring-bind (nr na nm) new
      (cond ((not (eq (%verdict rr) (%verdict nr))) (list :verdict (%verdict rr) (%verdict nr)))
            ((eq (%verdict rr) :refused) (if (equal rr nr) :agree :refusal-differs))
            ((not (equal (%code rr) (%code nr))) :code)
            ((not (equal (first (first rr)) (first (first nr)))) :first-violation)
            ((not (equal (first rr) (first nr))) :violation-list)
            ((not (equal (fourth rr) (fourth nr))) :document-violations)
            ((not (equal ra na)) :annotations)
            ((not (and (subsetp rm nm :test #'equal) (subsetp nm rm :test #'equal))) :marks)
            (t :agree)))))

(defun %reading (thunk)
  (handler-case (multiple-value-list (funcall thunk))
    (error (e) (list :refused (princ-to-string e)))))

(defun %stream-class (node vocabularies rest ref ra rm)
  "*READING* :STREAM's judgement of NODE against the reference's REF, RA,
   RM: (values CLASS STREAM-RESULT). A :SCOPE-SEAM reading is held to the
   reference with its identity constraints off: :SCOPE-SEAM when the rest
   agrees, else (:BEYOND-SEAM CLASS) — a disagreement the seam must not
   hide."
  (let* ((a (list nil)) (m (list nil))
         (stream (%stream-reading node vocabularies rest a m))
         (new (list (if (eq (first stream) :scope-seam) (third stream) stream)
                    (reverse (car a)) (car m))))
    (flet ((keyed (result annotations marks)
             (list result
                   (mapcar (lambda (e) (append (%node-key (first e)) (rest e))) annotations)
                   (mapcar #'%node-key marks))))
      (if (eq (first stream) :scope-seam)
          (multiple-value-bind (ref2 ra2 rm2) (%reference node vocabularies rest :without-identity-constraints t)
            (let ((class (%class (keyed ref2 ra2 rm2) new)))
              (values (if (eq class :agree) :scope-seam (list :beyond-seam class)) stream)))
          (values (%class (keyed ref ra rm) new) stream)))))

(defun judge (real node vocabularies keys)
  "Judge one call (REAL being the frames' VALIDATE-INSTANCE), recording a row;
   returns what REAL returned for the caller. Under *READING* :STREAM the
   judged side is the stream driver over NODE serialized (%STREAM-CLASS),
   and REAL then runs for the caller alone."
  (let ((annotate (getf keys :annotate))
        (mark (getf keys :mark-insignificant-whitespace))
        ;; the caller's alone: the reference walk hands no value (internal record of 2026-12-04)
        (normalize (getf keys :normalize))
        (rest (%without keys '(:annotate :mark-insignificant-whitespace :normalize)))
        (na '()) (nm '()) (condition nil))
    (multiple-value-bind (ref ra rm) (%reference node vocabularies rest)
      (multiple-value-bind (stream-class stream)
          (and (eq *reading* :stream) (%stream-class node vocabularies rest ref ra rm))
        (let* ((new (handler-case
                        (multiple-value-list
                         (apply real node vocabularies
                                :annotate (lambda (n u l)
                                            (push (list n u l) na)
                                            (when annotate (funcall annotate n u l)))
                                :mark-insignificant-whitespace (lambda (n)
                                                                 (push n nm)
                                                                 (when mark (funcall mark n)))
                                :normalize normalize
                                rest))
                      (error (e) (setf condition e) (list :refused (princ-to-string e)))))
               (class (or stream-class (%class (list ref ra rm) (list new (reverse na) nm)))))
          (incf *calls*)
          (push (list *suite* (or *case* *calls*) class ref (or stream new)) *rows*)
          (when condition (error condition))
          (values-list new))))))

(defmacro %with-wrapped ((symbol make) &body body)
  "BODY with SYMBOL's function replaced by (funcall MAKE REAL), restored after."
  (let ((real (gensym)))
    `(let ((,real (fdefinition ',symbol)))
       (unwind-protect
            (progn (setf (fdefinition ',symbol) (funcall ,make ,real)) ,@body)
         (setf (fdefinition ',symbol) ,real)))))

(defun %reference (node vocabularies rest &key without-identity-constraints)
  "The reference walk on NODE, recording only: (values RESULT ANNOTATIONS
   MARKS), the annotations (NODE URI LOCAL) and marks in the order made.
   WITHOUT-IDENTITY-CONSTRAINTS: CHECK-IDENTITY-CONSTRAINTS judges nothing
   — the reference a :SCOPE-SEAM stream reading is held to."
  (let ((annotations '()) (marks '()))
    (flet ((walk ()
             (%reading
              (lambda ()
                (let ((cl-xml-vocabularies/xsd::*element-value-constraint-hook* nil)
                      (cl-xml-vocabularies/xsd::*annotating-vocabularies*
                        cl-xml-vocabularies/xsd::*annotating-vocabularies*))
                  (apply #'cl-xml-vocabularies/xsd::validate-instance-reference node vocabularies
                         :annotate (lambda (n u l) (push (list n u l) annotations))
                         :mark-insignificant-whitespace (lambda (n) (push n marks))
                         rest))))))
      (let ((result (if without-identity-constraints
                        (%with-wrapped (cl-xml-vocabularies/xsd::check-identity-constraints
                                        (lambda (real) (declare (ignore real))
                                          (lambda (&rest args) (declare (ignore args)) nil)))
                          (walk))
                        (walk))))
        (values result (reverse annotations) marks)))))

(defun %judging (thunk)
  "THUNK with every XSD:VALIDATE-INSTANCE call judged — the FRAMES' calls: the schema-compiled pass,
   VALIDATE-INSTANCE's default first answer since internal record of 2026-12-01, is bound off here, so the frames are what
   is held to the reference walk (the pass is held to the frames by tools/schema-compiled-differential.lisp)."
  (let ((cl-xml-vocabularies/xsd::*schema-compiled-validation* nil))
    (%with-wrapped (cl-xml-vocabularies/xsd:validate-instance
                    (lambda (real)
                      (lambda (node vocabularies &rest keys) (judge real node vocabularies keys))))
      (funcall thunk))))

;;; ------------------------------------------------------------------
;;; The suites
;;; ------------------------------------------------------------------

(defun %run-inline ()
  (let ((vocab (%inline-vocabulary)) (*suite* :inline))
    (dolist (cell +inline-cells+)
      (dolist (nested '(nil t))
        (let ((*case* (format nil "~:[~;wrap/~]~a" nested cell)))
          (ignore-errors
           (cl-xml-vocabularies/xsd:validate-instance
            (%parse (%qualify (if nested (format nil "<wrap>~a</wrap>" cell) cell)))
            (list vocab))))))))

(defun %test-symbol (name)
  (find-symbol name "CL-XML-VOCABULARIES/TEST"))

(defun %run-xsd ()
  (let ((*suite* :xsd) (*case* nil) (*standard-output* (make-broadcast-stream)))
    (funcall (find-symbol "RUN-XSD-TESTS" "CL-XML-VOCABULARIES/XSD-TEST"))))

(defun %run-xslt (sets)
  (let ((*suite* :xslt)
        (single (%test-symbol "RUN-SINGLE-TEST-CASE"))
        (attr (%test-symbol "ATTR")))
    (let ((real (fdefinition single)))
      (unwind-protect
           (progn
             (setf (fdefinition single)
                   (lambda (ts-root tc ts-dir &rest keys)
                     (let ((*case* (format nil "~a/~a" (symbol-value (%test-symbol "*CURRENT-TEST-SET-NAME*"))
                                           (funcall attr tc "name"))))
                       (apply real ts-root tc ts-dir keys))))
             (dolist (set sets)
               (let ((*standard-output* (make-broadcast-stream)))
                 (ignore-errors (funcall (%test-symbol "RUN-XSLT30-TEST-SET") set)))))
        (setf (fdefinition single) real)))))

(defun %run-qt3 (files)
  (let ((*suite* :qt3))
    (progv (list (%test-symbol "*QT3-RUN-XQUERY-BAND*")) (list t)
      (dolist (file files)
        (let ((*standard-output* (make-broadcast-stream)))
          (ignore-errors
           ;; the case is the driver's own *QT3-CURRENT-CASE-NAME*, read per call
           (funcall (%test-symbol "RUN-QT3-TEST-SET") file)))))))

;;; ------------------------------------------------------------------
;;; The control and the report
;;; ------------------------------------------------------------------

(defun %control ()
  "The :INLINE cells with the frames' CM-FINISH refusing every content
   model: the number of calls the differential found disagreeing."
  (let ((*rows* '()) (*calls* 0))
    (%with-wrapped (cl-xml-vocabularies/xsd::cm-finish
                    (lambda (real)
                      (declare (ignore real))
                      (lambda (state) (declare (ignore state)) (values nil (list "broken content")))))
      (%judging #'%run-inline))
    (count :agree *rows* :key #'third :test-not #'eq)))

(defun %first-of (result)
  (if (eq (first result) :refused) result (first (first result))))

(defun run (&key (stream *standard-output*)
                 (reading :frames)
                 (xslt-sets '("validation" "import-schema" "attribute" "error"))
                 (qt3-files '("prod/ValidateExpr.xml" "prod/SchemaImport.xml" "fn/idref.xml")))
  "The control, then every suite judged, READING (:FRAMES or :STREAM, see
   *READING*) against the reference; returns the number of disagreements,
   each printed, or NIL when the control did not disagree. Under :STREAM a
   call whose streamed verdict is partial by design (:SCOPE-SEAM) is
   printed and counted apart, neither agreement nor disagreement."
  (setf *reading* reading)
  (let ((control (%control)))
    (format stream "~&XFD-CONTROL ~(~a~) broken CM-FINISH: ~d of ~d inline calls disagree~%"
            reading control (* 2 (length +inline-cells+)))
    (unless (plusp control)
      (format stream "~&XFD-REFUSED the control did not disagree: no verdict~%")
      (return-from run nil)))
  (let ((*rows* '()) (*calls* 0))
    (%judging (lambda ()
                (%run-inline)
                (%run-xsd)
                (%run-xslt xslt-sets)
                ;; QT3 rows take their case from the driver's binding, live
                (let ((*case* nil))
                  (%with-wrapped (cl-xml-vocabularies/xsd:validate-instance
                                  (lambda (real)
                                    (lambda (node vocabularies &rest keys)
                                      (let ((*case* (symbol-value (%test-symbol "*QT3-CURRENT-CASE-NAME*"))))
                                        (apply real node vocabularies keys)))))
                    (%run-qt3 qt3-files)))))
    (let ((counts (make-hash-table :test 'equal)) (cases (make-hash-table :test 'equal))
          (disagreements 0) (seams 0))
      (dolist (row (reverse *rows*))
        (destructuring-bind (suite case class ref new) row
          (incf (gethash (list suite (if (consp class) (first class) class)) counts 0))
          (setf (gethash (list suite case) cases)
                (and (gethash (list suite case) cases t) (member class '(:agree :scope-seam))))
          (case class
            (:agree)
            (:scope-seam
             (incf seams)
             (format stream "~&XFD-SEAM ~(~a~) ~a unjudged :SCOPE ~s; reference ~s~%"
                     suite case (second new) (%first-of ref)))
            (t
             (incf disagreements)
             (format stream "~&XFD-DISAGREE ~(~a~) ~a ~s~%  reference ~s~%  ~(~9a~) ~s~%"
                     suite case class (%first-of ref) reading (%first-of new))))))
      (format stream "~&XFD-SEAMS ~d call~:p judged partially by design (identity constraints: step K)~%" seams)
      (let ((rows '()))
        (maphash (lambda (k v) (push (cons k v) rows)) counts)
        (dolist (row (sort rows #'string< :key (lambda (r) (format nil "~s" (car r)))))
          (format stream "~&XFD ~{~(~a~)~^ ~} ~d calls~%" (car row) (cdr row))))
      (let ((per-suite (make-hash-table)))
        (maphash (lambda (k agree)
                   (let ((cell (or (gethash (first k) per-suite) (setf (gethash (first k) per-suite) (list 0 0)))))
                     (incf (first cell)) (unless agree (incf (second cell)))))
                 cases)
        (maphash (lambda (suite cell)
                   (format stream "~&XFD-CASES ~(~a~) ~d case~:p, ~d disagreeing~%" suite (first cell) (second cell)))
                 per-suite))
      (format stream "~&XFD-TOTAL ~d calls, ~d disagreements~%" *calls* disagreements)
      disagreements)))
