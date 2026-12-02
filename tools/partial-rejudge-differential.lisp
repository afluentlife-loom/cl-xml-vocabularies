;;;; partial-rejudge-differential.lisp — REJUDGE after an edit against PARTIAL-VALIDATE afresh
;;;;
;;;; Form partial validation P4 (docs/backlog/form-partial-validation.xhtml;
;;;; afl-fp, 2026-10-21). An instance is generated, made editable
;;;; (DOM:PD-FROM-SCAFFOLD) and judged; then, EDITS times, one random edit
;;;; is made through the piece document's mutation calls — a value changed
;;;; (an attribute's, PD-SET-ATTRIBUTE; an element's text, PD-SET-CONTENT),
;;;; an element inserted (PD-INSERT-BEFORE / PD-APPEND-CHILD) or one
;;;; removed (PD-DELETE-NODE) — the judgement told (XSD:REJUDGE), and the
;;;; result compared with XSD:PARTIAL-VALIDATE run afresh on the tree as it
;;;; now is: the same units, and for each the same verdict, findings (code,
;;;; message, disposition, whether it has a subject: as a multiset, since a
;;;; rejudge appends what it makes again), completion set, value, typed
;;;; value and recoveries. Seeded (SB-EXT:SEED-RANDOM-STATE), so a failing
;;;; edit is reproducible by its seed and ordinal.
;;;;
;;;;   :XSD  instances of +SCHEMA+'s WRAP: content-model shapes, a key and a
;;;;         keyref, IDs and IDREFs
;;;;   :DTD  instances of +DTD-SUBSET+'s WRAP: the same shapes, ID and IDREF
;;;;
;;;; THE CONTROL: the same edits with REJUDGE replaced by one that judges
;;;; nothing (returns the judgement untouched) must disagree, or the
;;;; comparison cannot see a stale judgement.
;;;;
;;;; MEASURE (P4's locality number): one edit's REJUDGED count and time on
;;;; instances of two sizes, against a full PARTIAL-VALIDATE's.
;;;;
;;;;   sbcl --dynamic-space-size 3072 --non-interactive \
;;;;        --eval '(asdf:load-system "cl-xml-vocabularies/xquery")' \
;;;;        --load tools/partial-rejudge-differential.lisp \
;;;;        --eval '(partial-rejudge-differential:run)' \
;;;;        --eval '(partial-rejudge-differential:measure)'

(defpackage #:partial-rejudge-differential
  (:use #:cl)
  (:local-nicknames (#:xsd #:cl-xml-vocabularies/xsd) (#:dom #:cl-xml-vocabularies/dom))
  (:export #:run #:measure #:signature #:differences))

(in-package #:partial-rejudge-differential)

(defparameter +schema+
  "<xs:schema xmlns:xs='http://www.w3.org/2001/XMLSchema' targetNamespace='urn:afl-fp-r'
              xmlns:t='urn:afl-fp-r' elementFormDefault='qualified'>
    <xs:element name='seq'><xs:complexType><xs:sequence>
      <xs:element name='a' type='xs:string'/><xs:element name='b' type='xs:integer'/>
      <xs:element name='c' type='xs:string' minOccurs='0' maxOccurs='2'/>
    </xs:sequence><xs:attribute name='k' type='xs:integer' use='required'/></xs:complexType></xs:element>
    <xs:element name='ch'><xs:complexType><xs:choice>
      <xs:element name='x' type='xs:string'/>
      <xs:sequence><xs:element name='y' type='xs:string'/><xs:element name='z' type='xs:string'/></xs:sequence>
    </xs:choice></xs:complexType></xs:element>
    <xs:element name='occ'><xs:complexType><xs:sequence>
      <xs:element name='i' type='xs:string' minOccurs='2' maxOccurs='3'/>
    </xs:sequence></xs:complexType></xs:element>
    <xs:element name='ks'><xs:complexType><xs:sequence>
      <xs:element name='item' maxOccurs='unbounded'><xs:complexType>
        <xs:attribute name='id' type='xs:string'/></xs:complexType></xs:element>
      <xs:element name='ref' minOccurs='0' maxOccurs='unbounded'><xs:complexType>
        <xs:attribute name='to' type='xs:string'/></xs:complexType></xs:element>
    </xs:sequence></xs:complexType>
      <xs:key name='itemKey'><xs:selector xpath='t:item'/><xs:field xpath='@id'/></xs:key>
      <xs:keyref name='itemRef' refer='t:itemKey'><xs:selector xpath='t:ref'/><xs:field xpath='@to'/></xs:keyref>
    </xs:element>
    <xs:element name='ids'><xs:complexType><xs:sequence>
      <xs:element name='e' maxOccurs='unbounded'><xs:complexType>
        <xs:attribute name='i' type='xs:ID'/><xs:attribute name='r' type='xs:IDREF'/></xs:complexType></xs:element>
    </xs:sequence></xs:complexType></xs:element>
    <xs:element name='sec'><xs:complexType><xs:choice maxOccurs='unbounded'>
      <xs:element ref='t:sec'/><xs:element ref='t:seq'/><xs:element ref='t:ch'/><xs:element ref='t:occ'/>
      <xs:element ref='t:ks'/><xs:element ref='t:ids'/>
    </xs:choice></xs:complexType></xs:element>
    <xs:element name='wrap'><xs:complexType><xs:choice maxOccurs='unbounded'>
      <xs:element ref='t:sec'/><xs:element ref='t:seq'/><xs:element ref='t:ch'/><xs:element ref='t:occ'/>
      <xs:element ref='t:ks'/><xs:element ref='t:ids'/>
    </xs:choice></xs:complexType>
      <xs:key name='wrapKey'><xs:selector xpath='.//t:item'/><xs:field xpath='@id'/></xs:key>
    </xs:element>
  </xs:schema>"
  "The :XSD schema (urn:afl-fp-r): WRAP and SEC nest the shapes; WRAP's key
   makes every ITEM's id unique across the document, a scope containing
   every edit.")

(defparameter +dtd-subset+
  "<!ELEMENT wrap (sec|seq|ch|occ|ids)*> <!ELEMENT sec (sec|seq|ch|occ|ids)*>
   <!ELEMENT seq (a, b, c*)> <!ELEMENT ch (x | (y, z))> <!ELEMENT occ (i, i, i?)>
   <!ELEMENT ids (e+)> <!ELEMENT e EMPTY>
   <!ELEMENT a (#PCDATA)> <!ELEMENT b (#PCDATA)> <!ELEMENT c (#PCDATA)> <!ELEMENT x (#PCDATA)>
   <!ELEMENT y (#PCDATA)> <!ELEMENT z (#PCDATA)> <!ELEMENT i EMPTY>
   <!ATTLIST seq k NMTOKEN #REQUIRED>
   <!ATTLIST e i ID #IMPLIED r IDREF #IMPLIED>"
  "The :DTD subset: the same shapes, and ID / IDREF.")

(defparameter +fragments+
  '("<seq k='1'><a>x</a><b>1</b></seq>" "<seq k='1'><a>x</a></seq>" "<seq><b>q</b><c/></seq>"
    "<seq k='2'><a/><b>2</b><c/><c/><c/></seq>" "<ch><x>1</x></ch>" "<ch><y/></ch>" "<ch><z/><x/></ch>"
    "<occ><i/></occ>" "<occ><i/><i/><i/><i/></occ>"
    "<ks><item id='p'/><item id='q'/><ref to='p'/></ks>" "<ks><item id='p'/><ref to='z'/></ks>"
    "<ids><e i='m'/><e r='m'/></ids>" "<ids><e i='n' r='m'/></ids>" "<ids><e i='m'/></ids>"
    "<sec><seq k='3'><a>y</a><b>3</b></seq><ch><x/></ch></sec>" "<sec><sec><occ><i/><i/></occ></sec></sec>")
  "The pieces an instance and an insertion are made of. (A DTD instance
   leaves out KS, which its subset does not declare.)")

(defparameter +values+ '("1" "q" "" " " "p" "m" "n" "z" "2" "x y"))

(defun %parse (text) (dom:parse-xml (coerce text '(simple-array character (*)))))

(defun %vocabulary ()
  (let ((v (xsd:walk-xsd-tree (dom:document-element (%parse +schema+)))))
    (xsd::finalise-vocabulary v)
    v))

(defun %pick (list) (nth (random (length list)) list))

(defun %fragments (kind)
  (if (eq kind :dtd) (remove-if (lambda (f) (search "<ks" f)) +fragments+) +fragments+))

(defun %instance-text (kind n)
  (format nil "<wrap~:[~; xmlns='urn:afl-fp-r'~]>~{~a~}</wrap>" (eq kind :xsd)
          (loop repeat n collect (%pick (%fragments kind)))))

(defun %document (kind text)
  "(values EDITABLE-DOCUMENT SCHEMA) for KIND's instance TEXT."
  (if (eq kind :xsd)
      (values (dom:pd-from-scaffold (%parse text)) nil)
      (multiple-value-bind (doc model)
          (dom::parse-with-dtd-model
           (sb-ext:string-to-octets (format nil "<!DOCTYPE wrap [~a]>~a" +dtd-subset+ text) :external-format :utf-8))
        (values (dom:pd-from-scaffold doc) model))))

(defun %elements (node)
  (loop for k in (dom:child-nodes node)
        when (eq (dom:node-type k) :element) append (cons k (%elements k))))

;;; ── Comparing two judgements ─────────────────────────────────────────

(defun signature (j node)
  "NODE's unit in J as a comparable list, or :NONE."
  (let ((u (xsd:unit-state j node)))
    (if (null u)
        :none
        (list (xsd:unit-verdict j node)
              (sort (mapcar (lambda (f) (list (xsd:finding-code f) (xsd:finding-message f)
                                              (xsd:finding-disposition f) (and (xsd:finding-subject f) t)))
                            (xsd:unit-findings u))
                    #'string< :key #'prin1-to-string)
              (xsd:unit-completion u) (xsd:unit-value u) (xsd:unit-typed-value u)
              (mapcar (lambda (r) (list (xsd:recovery-reading r) (dom:local-name (xsd:recovery-child r))
                                        (xsd:recovery-assumed r)))
                      (xsd:unit-recoveries u))))))

(defun differences (j fresh)
  "Where J and FRESH differ: a list of (NODE-NAME J-SIGNATURE FRESH-SIGNATURE),
   over every element and attribute either has a unit for, and the
   judgement verdicts."
  (let ((nodes (remove-duplicates (append (loop for n being the hash-keys of (xsd::judgement-units j) collect n)
                                          (loop for n being the hash-keys of (xsd::judgement-units fresh) collect n))))
        (out '()))
    (dolist (n nodes)
      (let ((a (signature j n)) (b (signature fresh n)))
        (unless (equalp a b) (push (list (ignore-errors (dom:qualified-name n)) a b) out))))
    (unless (eq (xsd:judgement-verdict j) (xsd:judgement-verdict fresh))
      (push (list :judgement (xsd:judgement-verdict j) (xsd:judgement-verdict fresh)) out))
    out))

;;; ── One random edit ──────────────────────────────────────────────────

(defun %random-edit (kind doc)
  "One random edit of DOC, made: its EDIT form for REJUDGE, or NIL when
   the tree offered none of the kind drawn."
  (let* ((root (dom:document-element doc)) (elements (%elements root)))
    (case (random 4)
      (0 ;; an attribute's value
       (let ((owners (remove-if-not #'dom:attributes elements)))
         (when owners
           (let* ((e (%pick owners)) (a (%pick (dom:attributes e))))
             (list :value (dom:pd-set-attribute e nil (dom:local-name a) (or (dom:namespace-uri a) "")
                                                (%pick +values+)))))))
      (1 ;; an element's text
       (let ((leaves (remove-if-not (lambda (e) (find :text (dom:child-nodes e) :key #'dom:node-type)) elements)))
         (when leaves
           (let* ((e (%pick leaves)) (text (find :text (dom:child-nodes e) :key #'dom:node-type)))
             (dom:pd-set-content text (%pick (remove "" +values+ :test #'string=)))
             (list :value e)))))
      (2 ;; an element inserted
       (let* ((parent (%pick (cons root (remove-if-not (lambda (e) (member (dom:local-name e) '("sec" "seq" "ch" "occ" "ids" "ks") :test #'equal))
                                                      elements))))
              (fragment (dom:document-element
                         (%parse (if (eq kind :xsd)
                                     (let ((f (%pick (%fragments kind))))
                                       (let ((end (position-if (lambda (c) (member c '(#\> #\Space #\/))) f)))
                                         (concatenate 'string (subseq f 0 end) " xmlns='urn:afl-fp-r'" (subseq f end))))
                                     (%pick (%fragments kind))))))
              (kids (remove :element (dom:child-nodes parent) :key #'dom:node-type :test-not #'eq))
              (inserted (if (and kids (zerop (random 2)))
                            (dom:pd-insert-before (%pick kids) (list fragment))
                            (dom:pd-append-child parent (list fragment)))))
         (list :inserted (find :element inserted :key #'dom:node-type))))
      (3 ;; an element removed
       (when elements
         (let* ((e (%pick elements)) (parent (dom:parent-node e)))
           (dom:pd-delete-node e)
           (list :removed parent e)))))))

;;; ── The run ──────────────────────────────────────────────────────────

(defun %one-instance (kind seed edits stream rejudge)
  "One instance of KIND, EDITS random edits from SEED, each rejudged by
   REJUDGE and compared: (values EDITS-MADE DISAGREEMENTS)."
  (let ((*random-state* (sb-ext:seed-random-state seed)) (made 0) (bad 0))
    (multiple-value-bind (doc model) (%document kind (%instance-text kind (+ 3 (random 6))))
      (let* ((schema (or model (list (%vocabulary))))
             (j (xsd:partial-validate doc schema)))
        (loop for ordinal from 1 to edits
              do (let ((edit (handler-case (%random-edit kind doc)
                               (error (e) (format stream "~&PRD-EDIT-REFUSED ~(~a~) seed ~d #~d ~a~%" kind seed ordinal e) nil))))
                   (when edit
                     (incf made)
                     (let ((diff (handler-case
                                     (progn (funcall rejudge j edit)
                                            (differences j (xsd:partial-validate doc schema)))
                                   (error (e) (list (list :error (princ-to-string e)))))))
                       (when diff
                         (incf bad)
                         (when stream
                           (format stream "~&PRD-DISAGREE ~(~a~) seed ~d #~d ~s~%~{  ~s~%~}" kind seed ordinal
                                   (list (first edit)) (subseq diff 0 (min 3 (length diff)))))
                         ;; judged afresh, so the next edit starts true
                         (setf j (xsd:partial-validate doc schema)))))))
        (values made bad)))))

(defun run (&key (stream *standard-output*) (kinds '(:xsd :dtd)) (instances 40) (edits 12) (seed 20261021))
  "INSTANCES instances per kind, EDITS edits each, seeds SEED, SEED+1, …:
   the control first, then the differential. Returns (values DISAGREEMENTS
   CONTROL)."
  (let ((control 0) (total 0) (made 0))
    (dolist (kind kinds)
      (loop for k below (min 5 instances)
            do (incf control (nth-value 1 (%one-instance kind (+ seed k) edits nil
                                                         (lambda (j edit) (declare (ignore edit)) j))))))
    (format stream "~&PRD-CONTROL rejudge judging nothing: ~d disagreeing edits (must be above 0)~%" control)
    (dolist (kind kinds)
      (let ((kind-made 0) (kind-bad 0))
        (loop for k below instances
              do (multiple-value-bind (m b) (%one-instance kind (+ seed k) edits stream #'xsd:rejudge)
                   (incf kind-made m) (incf kind-bad b)))
        (format stream "~&PRD ~(~a~) ~d instances, ~d edits, ~d disagreeing~%" kind instances kind-made kind-bad)
        (incf made kind-made) (incf total kind-bad)))
    (format stream "~&PRD-TOTAL ~d edits, ~d disagreeing~%" made total)
    (values total control)))

;;; ── The locality measure ─────────────────────────────────────────────

(defun %deep-text (kind branching depth &optional (root "wrap"))
  "A balanced instance: SEC nested DEPTH deep, BRANCHING children each,
   under ROOT (WRAP, whose :XSD key is a scope holding the whole document,
   or SEC, which has none); the leaves SEQs, an IDS each fifth leaf, and
   for :XSD a KS each third."
  (let ((leaf 0))
    (labels ((sec (d)
               (if (zerop d)
                   (let ((n (incf leaf)))
                     (cond ((and (eq kind :xsd) (zerop (mod n 3)))
                            (format nil "<ks><item id='k~d'/><ref to='k~d'/></ks>" n n))
                           ((zerop (mod n 5)) (format nil "<ids><e i='i~d' r='i~d'/></ids>" n (max 5 (- n 5))))
                           (t (format nil "<seq k='~d'><a>v~d</a><b>~d</b></seq>" n n n))))
                   (format nil "<sec>~{~a~}</sec>" (loop repeat branching collect (sec (1- d)))))))
      (format nil "<~a~:[~; xmlns='urn:afl-fp-r'~]>~{~a~}</~a>" root (eq kind :xsd)
              (loop repeat branching collect (sec (1- depth))) root))))

(defun %seconds (thunk &optional (repeat 1))
  (let ((start (get-internal-real-time)))
    (dotimes (i repeat) (funcall thunk))
    (/ (- (get-internal-real-time) start) (* repeat 1.0 internal-time-units-per-second))))

(defun measure (&key (stream *standard-output*) (variants '((:xsd "sec") (:xsd "wrap") (:dtd "wrap")))
                     (branching 6) (depths '(3 4)) (repeat 200))
  "P4's number: for each variant (KIND ROOT) and instance depth
   (BRANCHING^DEPTH leaves), the full PARTIAL-VALIDATE's units and time;
   then, at the last leaf, a value edit's and an insertion's REJUDGED count
   and the mean time of the REJUDGE call alone over REPEAT edits (each
   insertion then undone by a removal, rejudged too), and whether the judgement then equals a fresh one."
  (dolist (variant variants)
    (destructuring-bind (kind root) variant
      (dolist (depth depths)
        (multiple-value-bind (doc model) (%document kind (%deep-text kind branching depth root))
          (let* ((schema (or model (list (%vocabulary))))
                 (j (xsd:partial-validate doc schema))
                 (units (hash-table-count (xsd::judgement-units j)))
                 (full (%seconds (lambda () (xsd:partial-validate doc schema)) 5))
                 (leaf (car (last (remove-if-not (lambda (e) (equal (dom:local-name e) "b")) (%elements doc)))))
                 (text (find :text (dom:child-nodes leaf) :key #'dom:node-type))
                 (parent (dom:parent-node (dom:parent-node leaf)))
                 (value-count 0) (insert-count 0) (flip nil))
            (let ((value-time (/ (loop repeat repeat
                                       do (dom:pd-set-content text (if (setf flip (not flip)) "7" "q"))
                                       sum (%seconds (lambda ()
                                                       (setf value-count
                                                             (length (nth-value 1 (xsd:rejudge j (list :value leaf))))))))
                                 repeat))
                  (insert-time
                    (/ (loop repeat (floor repeat 2)
                             sum (let* ((f (dom:document-element
                                            (%parse (if (eq kind :xsd)
                                                        "<seq xmlns='urn:afl-fp-r' k='9'><a>w</a><b>9</b></seq>"
                                                        "<seq k='9'><a>w</a><b>9</b></seq>"))))
                                        (new (find :element (dom:pd-append-child parent (list f)) :key #'dom:node-type)))
                                   (prog1 (%seconds (lambda ()
                                                      (setf insert-count
                                                            (length (nth-value 1 (xsd:rejudge j (list :inserted new)))))))
                                     (dom:pd-delete-node new)
                                     (xsd:rejudge j (list :removed parent new)))))
                       (floor repeat 2))))
              (format stream "~&PRD-MEASURE ~(~a~) <~a> depth ~d: ~d units, full ~,5fs | value edit: ~d rejudged, ~,6fs | insert: ~d rejudged, ~,6fs | equal to fresh: ~a~%"
                      kind root depth units full value-count value-time insert-count insert-time
                      (null (differences j (xsd:partial-validate doc schema)))))))))))
