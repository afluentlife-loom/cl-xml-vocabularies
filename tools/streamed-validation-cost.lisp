;;;; streamed-validation-cost.lisp — what a validating stream costs and holds
;;;;
;;;; Streamed validation step W2c (docs/backlog/streamed-validation.xhtml, "The
;;;; zero-cost proof for the whole stack", intel-w2, 2026-10-20). Instructions
;;;; retired per EVENT (a node the cursor passes), PERF-RATCHET::%INSTRUCTIONS's
;;;; median of five, process-wide, over N rows of depth five:
;;;;
;;;;   :PLAIN       STREAM-SKIP with no tap — validation off
;;;;   :DTD         DTD-VALIDATE-STREAM over the same rows with an internal subset
;;;;   :PLAIN-DTD   STREAM-SKIP over that DTD-bearing document, no tap
;;;;   :XSD         XSD-VALIDATE-STREAM, the default tap (step X with step K)
;;;;   :XSD-BARE    XSD-VALIDATE-STREAM :CLASS XSD-VALIDATING-TAP (step X alone)
;;;;
;;;; and what is HELD, in counts (deterministic, so a pin can hold them): the
;;;; most frames and open obligations at any start tag, the step K validator's
;;;; frames inside the tap, its key-types table, and its KEY RECORDS (targets in
;;;; open scopes plus node-table entries in open frames) — HELD-NO-KEYS over the
;;;; rows, HELD-SCOPED-KEY over G groups each keying its K items.
;;;;
;;;; The XSD readings and the held counts need XSD-IC-VALIDATING-TAP (W2a); on
;;;; an image without it (a base) they read NIL, and :PLAIN is the comparison.
;;;;
;;;;   (asdf:load-system "cl-xml-vocabularies/xquery")
;;;;   (load "tools/perf-ratchet.lisp")
;;;;   (load "tools/streamed-validation-cost.lisp")
;;;;   (streamed-validation-cost:run)          ; prints SVC lines, returns a plist

(defpackage #:streamed-validation-cost
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom) (#:xsd #:cl-xml-vocabularies/xsd))
  (:export #:run #:per-event #:held-no-keys #:held-scoped-key #:rows-text #:groups-text
           #:rows-vocabulary #:groups-vocabulary))

(in-package #:streamed-validation-cost)

(defparameter +rows-schema+
  "<xs:schema xmlns:xs='http://www.w3.org/2001/XMLSchema' targetNamespace='urn:intel-w2-w2c'
     xmlns='urn:intel-w2-w2c' elementFormDefault='qualified'>
  <xs:element name='rows'><xs:complexType><xs:sequence>
    <xs:element name='row' maxOccurs='unbounded'><xs:complexType><xs:sequence>
      <xs:element name='a' type='xs:string'/><xs:element name='b' type='xs:integer'/>
      <xs:element name='c' minOccurs='0'><xs:complexType><xs:sequence><xs:element name='d' type='xs:string'/></xs:sequence></xs:complexType></xs:element>
    </xs:sequence><xs:attribute name='n' type='xs:integer'/></xs:complexType></xs:element>
  </xs:sequence></xs:complexType></xs:element></xs:schema>"
  "The rows: XT3's shape, no IDREF and no key.")

(defparameter +groups-schema+
  "<xs:schema xmlns:xs='http://www.w3.org/2001/XMLSchema' targetNamespace='urn:intel-w2-w2c'
     xmlns='urn:intel-w2-w2c' xmlns:t='urn:intel-w2-w2c' elementFormDefault='qualified'>
  <xs:element name='groups'><xs:complexType><xs:sequence>
    <xs:element name='group' maxOccurs='unbounded'><xs:complexType><xs:sequence>
      <xs:element name='i' type='xs:integer' maxOccurs='unbounded'/></xs:sequence>
      <xs:attribute name='n' type='xs:integer'/></xs:complexType>
      <xs:key name='gk'><xs:selector xpath='t:i'/><xs:field xpath='.'/></xs:key></xs:element>
  </xs:sequence></xs:complexType></xs:element></xs:schema>"
  "Groups, each declaring an xs:key over its own items: a scoped key.")

(defparameter +groups-outer-schema+
  "<xs:schema xmlns:xs='http://www.w3.org/2001/XMLSchema' targetNamespace='urn:intel-w2-w2c'
     xmlns='urn:intel-w2-w2c' xmlns:t='urn:intel-w2-w2c' elementFormDefault='qualified'>
  <xs:element name='groups'><xs:complexType><xs:sequence>
    <xs:element name='group' maxOccurs='unbounded'><xs:complexType><xs:sequence>
      <xs:element name='i' type='xs:integer' maxOccurs='unbounded'/></xs:sequence>
      <xs:attribute name='n' type='xs:integer'/></xs:complexType>
      <xs:key name='gk'><xs:selector xpath='t:i'/><xs:field xpath='.'/></xs:key></xs:element>
  </xs:sequence></xs:complexType>
    <xs:unique name='gu'><xs:selector xpath='t:group'/><xs:field xpath='@n'/></xs:unique></xs:element></xs:schema>"
  "The groups again, the root declaring an xs:unique over them: the root is
   the region, so a group's node table WOULD reach it were it not dropped
   (no keyref refers to gk) — keys in scope are the root's G targets and one
   group's K.")

(defparameter +rows-dtd+
  "<!DOCTYPE rows [<!ELEMENT rows (row*)> <!ELEMENT row (a,b,c?)> <!ATTLIST row n CDATA #IMPLIED>
<!ELEMENT a (#PCDATA)> <!ELEMENT b (#PCDATA)> <!ELEMENT c (d)> <!ELEMENT d (#PCDATA)>]>")

(defun rows-text (n &key dtd)
  "N rows; with DTD the internal subset and no namespace, else urn:intel-w2-w2c."
  (with-output-to-string (o)
    (if dtd
        (format o "~a<rows>" +rows-dtd+)
        (write-string "<rows xmlns='urn:intel-w2-w2c'>" o))
    (dotimes (i n) (format o "<row n='~d'><a>r~d</a><b>~d</b><c><d>x</d></c></row>" i i i))
    (write-string "</rows>" o)))

(defun groups-text (g k)
  "G groups of K items, each group's values 1..K, group N carrying n='N'."
  (with-output-to-string (o)
    (write-string "<groups xmlns='urn:intel-w2-w2c'>" o)
    (dotimes (i g) (format o "<group n='~d'>" i) (dotimes (j k) (format o "<i>~d</i>" (1+ j))) (write-string "</group>" o))
    (write-string "</groups>" o)))

(defun %vocabulary (text)
  (let ((v (xsd:walk-xsd-tree (nav:document-element (nav:parse-xml text)))))
    (xsd::finalise-vocabulary v)
    v))

(defun rows-vocabulary () (%vocabulary +rows-schema+))

(defun groups-vocabulary (&optional outer) (%vocabulary (if outer +groups-outer-schema+ +groups-schema+)))

(defun %octets (text) (sb-ext:string-to-octets text :external-format :utf-8))

(defclass %counting-tap (nav:fold-tap) ((n :initform 0 :accessor %count)))
(defmethod nav:tap-open ((tap %counting-tap) node parent-state)
  (declare (ignore node parent-state))
  (incf (%count tap))
  nil)
(defmethod nav:tap-close ((tap %counting-tap) node state)
  (declare (ignore node state))
  nil)

(defun %events (octets)
  "How many nodes the cursor passes over OCTETS: the per-event divisor."
  (let ((doc (nav:open-stream-document octets)) (tap (make-instance '%counting-tap)))
    (unwind-protect (progn (nav:stream-add-fold-tap doc tap) (nav:stream-skip doc) (%count tap))
      (nav:close-stream-document doc))))

(defun %skip (octets)
  (let ((doc (nav:open-stream-document octets)))
    (unwind-protect (nav:stream-skip doc) (nav:close-stream-document doc))))

(defun %ic-tap-p () (find-class 'xsd::xsd-ic-validating-tap nil))

(defun per-event (&key (rows 20000))
  "The instruction readings, each per event, as a plist (NIL for a reading
   this image cannot take)."
  (let* ((plain (%octets (rows-text rows)))
         (dtd (%octets (rows-text rows :dtd t)))
         (events (%events plain))
         (vocab (rows-vocabulary)))
    ;; looked up when called: the test runner loads this tool for its held
    ;; counts and never reads perf-ratchet.lisp (PG3)
    (flet ((per (thunk)
             (let ((x (funcall (find-symbol "%INSTRUCTIONS" "PERF-RATCHET") thunk)))
               (and x (round x events)))))
      (list :rows rows :events events
            :plain (per (lambda () (%skip plain)))
            :plain-dtd (per (lambda () (%skip dtd)))
            :dtd (per (lambda () (nav:dtd-validate-stream dtd)))
            :xsd (and (%ic-tap-p) (per (lambda () (xsd::xsd-validate-stream plain (list vocab)))))
            :xsd-bare (per (lambda () (xsd::xsd-validate-stream plain (list vocab) :class 'xsd::xsd-validating-tap)))))))

;;; ------------------------------------------------------------------
;;; Held, in counts
;;; ------------------------------------------------------------------

(defun %key-records (ic)
  "The step K validator IC's key records now: the targets of every scope in
   an open frame, and the node-table entries those frames hold."
  (loop for ff in (nav::fold-tap-stack ic)
        for frame = (nav::ff-state ff)
        when (xsd::ic-frame-p frame)
          sum (+ (loop for scope in (xsd::icf-scopes frame) sum (length (xsd::ics-targets scope)))
                 (loop for (nil . keys) in (xsd::icf-tables frame) sum (length keys)))))

(defvar *held* nil
  "The maxima the held probe records: a plist, bound per reading.")

(defun %note-held (tap)
  (let ((ic (xsd::%xict-ic tap)))
    (flet ((most (key value) (setf (getf *held* key) (max (or (getf *held* key) 0) value))))
      (most :frames (nav:fold-tap-frame-count tap))
      (most :obligations (length (nav:validator-open-obligations tap)))
      ;; the step K validator exists inside a region only (W2c)
      (most :ic-frames (if ic (nav:fold-tap-frame-count ic) 0))
      (most :ic-obligations (if ic (length (nav:validator-open-obligations ic)) 0))
      (most :key-types (hash-table-count (xsd::vctx-stream-ic-types (xsd::xvt-ctx tap))))
      (most :key-records (if ic (%key-records ic) 0)))))

(defun %held (text vocab)
  "The maxima over TEXT, streamed through the held probe (a subclass of the
   default tap whose start tags call %NOTE-HELD), and the verdict. A text the
   stream holds back (internal record of 2026-12-05) is opened and closed in the step K validator
   within one TAP-STRIPPED, no start tag of the tap's, and its key is recorded
   after the last start tag of its region: each element's close there
   (XSD::%XICT-LEAVE) is noted too, before it, while this reading lasts — the
   depth a start tag sees, and the keys its field gave."
  (let ((*held* '()))
    (sb-int:encapsulate 'xsd::%xict-leave 'held-probe
                        (lambda (leave tap node)
                          (when (and (typep tap 'held-probe) (eq (nav:node-type node) :element))
                            (%note-held tap))
                          (funcall leave tap node)))
    (unwind-protect
         (let ((verdict (first (multiple-value-list
                                (xsd::xsd-validate-stream text (list vocab) :class (%held-probe-class))))))
           (append *held* (list :violations (length verdict))))
      (sb-int:unencapsulate 'xsd::%xict-leave 'held-probe))))

(defun %held-probe-class ()
  "The held probe, defined on first use: the default tap's class exists only
   once W2a is loaded."
  (or (find-class 'held-probe nil)
      (progn
        (eval '(defclass held-probe (cl-xml-vocabularies/xsd::xsd-ic-validating-tap) ()))
        (eval '(defmethod cl-xml-vocabularies/dom:tap-open :after ((tap held-probe) node parent-state)
                (declare (ignore node parent-state))
                (%note-held tap)))
        (find-class 'held-probe))))

(defun held-no-keys (&key (sizes '(2000 20000 200000)))
  "(ROWS . MAXIMA) per size: no IDREF, no key — O(depth)."
  (and (%ic-tap-p)
       (let ((vocab (rows-vocabulary)))
         (loop for n in sizes collect (cons n (%held (%octets (rows-text n)) vocab))))))

(defun held-scoped-key (&key (k 20) (gs '(10 100 1000)) outer)
  "((G . K) . MAXIMA) per G: a key scoped on each group of K — O(K); with
   OUTER, the root's xs:unique over the groups too — O(G + K)."
  (and (%ic-tap-p)
       (let ((vocab (groups-vocabulary outer)))
         (loop for g in gs collect (cons (cons g k) (%held (%octets (groups-text g k)) vocab))))))

(defun run (&key (stream *standard-output*) (rows 20000))
  "Every reading, printed as SVC lines; returns them as a plist."
  (let ((cost (per-event :rows rows))
        (no-keys (held-no-keys))
        (scoped (held-scoped-key)))
    (format stream "~&SVC per-event ~s~%" cost)
    (let ((plain (getf cost :plain)) (plain-dtd (getf cost :plain-dtd)))
      (format stream "~&SVC dtd cost per event ~@[~d~] (dtd ~@[~d~] less its plain stream ~@[~d~])~%"
              (and (getf cost :dtd) plain-dtd (- (getf cost :dtd) plain-dtd)) (getf cost :dtd) plain-dtd)
      (format stream "~&SVC xsd cost per event ~@[~d~] (X+K), ~@[~d~] (X alone), over the plain stream ~@[~d~]~%"
              (and (getf cost :xsd) plain (- (getf cost :xsd) plain))
              (and (getf cost :xsd-bare) plain (- (getf cost :xsd-bare) plain)) plain))
    (dolist (row no-keys) (format stream "~&SVC held no-keys rows=~d ~s~%" (car row) (cdr row)))
    (dolist (row scoped) (format stream "~&SVC held scoped-key groups=~d k=~d ~s~%" (caar row) (cdar row) (cdr row)))
    (list :cost cost :no-keys no-keys :scoped-key scoped)))
