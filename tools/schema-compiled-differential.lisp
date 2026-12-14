;;;; schema-compiled-differential.lisp — the schema-compiled pass held to the frames over every corpus pair
;;;;
;;;; internal record of 2026-11-30's differential (its instruments/diff.lisp), made a gate check by internal record of 2026-12-01 (decision of 2026-11-30)
;;;; when the pass became the default validation of a scaffold document. Every schema-bearing pair on
;;;; this host, from the corpus cache (data/corpora.sexp; nothing downloaded):
;;;;   :QT3TESTS :QT4TESTS :XSLT30-TEST  every <environment> holding a <source> validated strict or lax,
;;;;                                     its <schema file=...> beside it (duplicates kept once);
;;;;   :XSDTESTS                         every instanceTest of every testSet suite.xml names, with its
;;;;                                     group's schema documents;
;;;;   :LARGE                            iTunesMusicLibrary.xml (QT3) and big-transactions.xml and
;;;;                                     big-transaction-content.xml (XSLT 3.0) with their schemas.
;;;; Each pair's instance is parsed afresh and validated through the engine's door
;;;; (XSLT::VALIDATE-DOCUMENT-APPLYING-DEFAULTS) twice: by the FRAMES alone (*SCHEMA-COMPILED-VALIDATION*
;;;; NIL) and by the DEFAULT (the pass first, the frames on a fallback). They AGREE when the violations
;;;; are the same, string for string, and — for a scaffold result — the annotation column record by
;;;; record (type names and insignificant-white-space marks) and the typed value NAV:ANNOTATION-TYPED-VALUE
;;;; gives every annotated record (the same TYPE-OF, the same value slot by slot).
;;;;
;;;; CHECK's cells: the CONTROL — every automaton state made accepting, over inline documents that end a
;;;; model early, must disagree (a differential that cannot see a broken pass proves nothing); ZERO
;;;; disagreements over every pair; and FLOORS, per corpus, on the pairs judged and the pairs the pass
;;;; answered (internal record of 2026-11-30 S2's counts), so a pass that silently fell back for everything is red too.

(defpackage #:schema-compiled-differential
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom) (#:xsd #:cl-xml-vocabularies/xsd))
  (:export #:check #:run-diff #:corpus-pairs))

(in-package #:schema-compiled-differential)

(defun %attr (e local)
  (loop for a in (nav:attributes e) when (equal (nav:local-name a) local) return (nav:string-value a)))

(defun %elements (e &optional local)
  (loop for c in (nav:child-nodes e)
        when (and (eq (nav:node-type c) :element) (or (null local) (equal (nav:local-name c) local)))
          collect c))

(defun %environment-pairs (corpus path root)
  "Every environment under the catalog document at PATH (CORPUS's root ROOT) that validates a source:
   one pair (CORPUS LABEL SCHEMAS INSTANCE MODE) per such source."
  (let ((out '()))
    (labels ((walk (e)
               (when (equal (nav:local-name e) "environment")
                 (let ((schemas (loop for s in (%elements e "schema")
                                      for f = (%attr s "file")
                                      when f collect (merge-pathnames f path))))
                   (dolist (src (%elements e "source"))
                     (let ((v (%attr src "validation")) (f (%attr src "file")))
                       (when (and f (member v '("strict" "lax") :test #'equal))
                         (push (list corpus
                                     (format nil "~a#~a" (enough-namestring path root)
                                             (or (%attr e "name") (%attr e "ref") "-"))
                                     schemas (merge-pathnames f path)
                                     (if (equal v "lax") :lax :strict))
                               out))))))
               (mapc #'walk (%elements e))))
      (walk (nav:document-element (nav:parse-xml path))))
    (nreverse out)))

(defun %catalog-pairs (corpus)
  "CORPUS's pairs (:QT3TESTS, :QT4TESTS, :XSLT30-TEST): its catalog.xml and every test set it names,
   duplicates (the same schemas, instance and mode) kept once, the first label."
  (let* ((root (corpus-cache:corpus-root corpus))
         (catalog (merge-pathnames "catalog.xml" root))
         (files (cons catalog
                      (loop for ts in (%elements (nav:document-element (nav:parse-xml catalog)) "test-set")
                            for f = (%attr ts "file") when f collect (merge-pathnames f root))))
         (seen (make-hash-table :test 'equal)) (out '()))
    (dolist (f files (nreverse out))
      (dolist (p (handler-case (%environment-pairs corpus f root) (error () nil)))
        (let ((key (list (mapcar #'namestring (third p)) (namestring (fourth p)) (fifth p))))
          (unless (gethash key seen)
            (setf (gethash key seen) t)
            (push p out)))))))

(defun %xsdtests-pairs ()
  "Every instanceTest of every testSet the xsdtests suite.xml names (testSetRef), with its group's
   schema documents, :STRICT."
  (let* ((root (corpus-cache:corpus-root :xsdtests))
         (suite (merge-pathnames "suite.xml" root)) (out '()))
    (dolist (ref (%elements (nav:document-element (nav:parse-xml suite)) "testSetRef") (nreverse out))
      (let ((set (merge-pathnames (%attr ref "href") suite)))
        (handler-case
            (dolist (g (%elements (nav:document-element (nav:parse-xml set)) "testGroup"))
              (let ((schemas (loop for st in (%elements g "schemaTest")
                                   append (loop for sd in (%elements st "schemaDocument")
                                                collect (merge-pathnames (%attr sd "href") set)))))
                (when schemas
                  (dolist (it (%elements g "instanceTest"))
                    (let ((inst (first (%elements it "instanceDocument"))))
                      (when inst
                        (push (list :xsdtests
                                    (format nil "~a#~a/~a" (enough-namestring set root)
                                            (%attr g "name") (%attr it "name"))
                                    schemas (merge-pathnames (%attr inst "href") set) :strict)
                              out)))))))
          (error () nil))))))

(defun %large-pairs ()
  "The two large instances with their schemas, and the known-bad third (invalid at its root)."
  (let ((qt3 (corpus-cache:corpus-root :qt3tests)) (x30 (corpus-cache:corpus-root :xslt30-test)))
    (list (list :large "itunes" (list (merge-pathnames "app/Demos/iTunes.xsd" qt3))
                (merge-pathnames "app/Demos/iTunesMusicLibrary.xml" qt3) :strict)
          (list :large "big-transactions" (list (merge-pathnames "tests/strm/docs/transactions.xsd" x30))
                (merge-pathnames "tests/strm/docs/big-transactions.xml" x30) :strict)
          (list :large "big-transaction-content" (list (merge-pathnames "tests/strm/docs/transactions.xsd" x30))
                (merge-pathnames "tests/strm/docs/big-transaction-content.xml" x30) :strict))))

(defun corpus-pairs (corpus)
  "CORPUS's pairs: :LARGE, :XSDTESTS, or a catalog corpus."
  (case corpus
    (:large (%large-pairs))
    (:xsdtests (%xsdtests-pairs))
    (t (%catalog-pairs corpus))))

(let ((key nil) (held nil))
  (defun %pair-vocabularies (pair)
    "PAIR's schemas walked into a vocabulary scope of their own, as (VOCABULARIES SCOPE), once while
     consecutive pairs share their schemas (an xsdtests group's instance tests do); NIL when one cannot
     be read."
    (let ((k (mapcar #'namestring (third pair))))
      (unless (equal k key)
        (setf key k
              held (let ((xsd:*vocabulary-scope* (xsd:make-vocabulary-scope)))
                     (handler-case
                         (handler-bind ((warning #'muffle-warning))
                           (list (mapcar (lambda (p)
                                           (xsd:walk-xsd-element (nav:document-element (nav:parse-xml p))
                                                                 :base-path p))
                                         (third pair))
                                 xsd:*vocabulary-scope*))
                       (error () nil)))))
      held)))

(defun %octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((b (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence b in)
      b)))

(defun %column (doc)
  "DOC's (a scaffold or piece node's document's) annotation column: per record, the (URI . LOCAL) its
   type id names, the raw id when it is a mark, or NIL when unannotated."
  (multiple-value-bind (ids names n)
      (if (nav:piece-node-p doc)
          (let ((pd (nav::pn-document doc)))
            (values (nav::pd-type-ids pd) (nav::pd-type-names pd) (nav::pd-record-count pd)))
          (let ((sd (nav:sn-document doc)))
            (values (nav::sd-type-ids sd) (nav::sd-type-names sd) (length (nav::sd-kinds sd)))))
    (let ((out (make-array n :initial-element nil)))
      (when ids
        (dotimes (i (min n (length ids)))
          (let ((id (aref ids i)))
            (setf (svref out i)
                  (cond ((zerop id) nil)
                        ((< 0 id (length names)) (aref names id))
                        (t id))))))
      out)))

(defun %typed-column (doc column)
  "Per record annotated with a type name in COLUMN, NAV:ANNOTATION-TYPED-VALUE's answer as (:VALUE V),
   or (:ERROR) when it refuses."
  (let ((out (make-array (length column) :initial-element nil)))
    (dotimes (i (length column) out)
      (when (consp (svref column i))
        (setf (svref out i)
              (handler-case
                  (list :value (nav:annotation-typed-value
                                (if (nav:piece-node-p doc)
                                    (nav::piece-node-at (nav::pn-document doc) i)
                                    (nav::scaffold-node (nav:sn-document doc) i))))
                (error () (list :error))))))))

(defun %value-same-p (x y)
  "X and Y the same value: of one class and slot by slot the same (a duration, which EQUALP compares by
   identity), a list or vector element by element, otherwise EQUALP."
  (cond ((eq x y) t)
        ((and (typep x '(or structure-object standard-object)) (eq (class-of x) (class-of y)))
         (every (lambda (s)
                  (let ((n (sb-mop:slot-definition-name s)))
                    (%value-same-p (slot-value x n) (slot-value y n))))
                (sb-mop:class-slots (class-of x))))
        ((and (consp x) (consp y))
         (and (%value-same-p (car x) (car y)) (%value-same-p (cdr x) (cdr y))))
        ((and (vectorp x) (vectorp y) (not (stringp x)))
         (and (= (length x) (length y)) (every #'%value-same-p x y)))
        (t (equalp x y))))

(defun %typed-same-p (a b)
  "Two %TYPED-COLUMN entries the same: both absent, both refusals, or values of one TYPE-OF that are the
   same value."
  (or (and (null a) (null b))
      (and (consp a) (consp b) (eq (first a) (first b))
           (or (eq (first a) :error)
               (and (equal (type-of (second a)) (type-of (second b)))
                    (%value-same-p (second a) (second b)))))))

(defun %source (octets path piece)
  "OCTETS parsed afresh: the scaffold document, or — PIECE — that document copied into a fresh piece
   document (PB-APPEND-COPY: the structural blit xsl:copy-of makes), its document node."
  (let ((doc (nav:parse-xml octets :location path)))
    (if piece
        (let ((builder (nav::make-piece-builder)))
          (nav::pb-append-copy builder doc)
          (nav::piece-builder-root builder))
        doc)))

(defun %door (octets path vocabularies mode switch &optional piece)
  "OCTETS parsed afresh (a piece document when PIECE, %SOURCE) and validated through the engine's door with *SCHEMA-COMPILED-VALIDATION* bound
   to SWITCH: (values RESULT MESSAGES ROOT-FOUND-P OUTCOME), MESSAGES every violation printed, in
   order, OUTCOME the pass's — :VALID when it answered, else the cause it fell back for (NIL when it was
   not asked), read from a census of this call's own. A parse or validation that signals answers no
   result and the one message \"SIGNALLED\" and the condition's text, so two doors that refuse alike
   agree (xsdtests: a malformed instance, an XSD 1.1 conditional type's test that raises)."
  (let* ((census (make-hash-table))
         (xsd::*schema-compiled-fallbacks* census)
         (xsd::*schema-compiled-validation* switch))
    (handler-case
        (multiple-value-bind (result violations root-found-p document-violations)
            (cl-xml-vocabularies/xslt::validate-document-applying-defaults
             (%source octets path piece) vocabularies :mode mode)
          (values result
                  (mapcar #'princ-to-string (append violations document-violations))
                  (and root-found-p t)
                  (if (gethash :valid census)
                      :valid
                      (loop for k being the hash-keys of census return k))))
      (error (e)
        (values nil (list (format nil "SIGNALLED ~a" (substitute #\Space #\Newline (princ-to-string e))))
                nil nil)))))

(defun %result-problems (frames default)
  "What differs between two validated results, the FRAMES' and the DEFAULT's: their kinds (a scaffold
   node, a piece node, or the copy a value constraint makes), and for two results of one document kind
   the annotation column and the typed value of every annotated record. A list of strings, NIL when
   they agree."
  (flet ((kind (r) (cond ((null r) nil) ((nav:slice-node-p r) :slice) ((nav:piece-node-p r) :piece) (t :other))))
    (let ((k1 (kind frames)) (k2 (kind default)))
      (cond ((not (eq k1 k2)) (list (format nil "results of two kinds: ~(~a~) / ~(~a~)" k1 k2)))
            ((member k1 '(nil :other)) nil)
            (t
             (let ((c1 (%column frames)) (c2 (%column default)))
               (if (not (equalp c1 c2))
                   (list (format nil "annotation column differs at record ~d" (mismatch c1 c2 :test #'equalp)))
                   (let ((t1 (%typed-column frames c1)) (t2 (%typed-column default c2)))
                     (loop for i below (length t1)
                           unless (%typed-same-p (svref t1 i) (svref t2 i))
                             return (list (format nil "typed value differs at record ~d: ~s / ~s"
                                                  i (svref t1 i) (svref t2 i))))))))))))

(defun %leg-problems (octets path vocabularies mode piece)
  "One leg: the pair's instance (a scaffold, or — PIECE — its piece-document copy) validated by the frames
   alone and by the default. (values PROBLEMS OUTCOME), OUTCOME the pass's (%DOOR)."
  (multiple-value-bind (r1 m1 f1) (%door octets path vocabularies mode nil piece)
    (multiple-value-bind (r2 m2 f2 outcome) (%door octets path vocabularies mode t piece)
      (values (mapcar (lambda (p) (if piece (concatenate 'string "piece: " p) p))
                      (append (unless (equal m1 m2)
                                (list (format nil "violations differ: frames ~s, default ~s" (first m1) (first m2))))
                              (unless (eq f1 f2) (list "root-declaration-found differs"))
                              (and (equal m1 m2) (%result-problems r1 r2))))
              outcome))))

(defun judge-pair (pair)
  "PAIR validated by the frames alone and by the default, its instance as parsed and copied into a piece
   document (the constructed result's backend, internal record of 2026-12-01 step 4): (values KIND PROBLEMS ANSWERED-P
   PIECE-ANSWERED-P), KIND :UNREAD (its schemas or instance unreadable) or :JUDGED, PROBLEMS the
   disagreements of both legs (NIL when they agree). The piece leg is judged where the pass answered
   the parsed document or refused it as invalid (:VIOLATION — where a broken piece pass shows, by
   accepting it): for any other fallback both sides of the piece leg would be the frames (every cause
   but :EDITED-PIECE is the document's, not its backend's) — and the frames over a large piece document
   are slow (internal record of 2026-12-01: a 9.4 MB xsdtests instance, falling back for its identity constraints, 1 s as
   parsed, about 300 s as a piece copy, in NAV::%WALK-DOCUMENT-ORDER's table)."
  (let ((vt (%pair-vocabularies pair))
        (octets (ignore-errors (%octets (fourth pair))))
        (path (fourth pair)) (mode (fifth pair)))
    (unless (and vt octets) (return-from judge-pair (values :unread nil nil nil)))
    (let ((xsd:*vocabulary-scope* (second vt)) (vocabularies (first vt)))
      (multiple-value-bind (p1 o1) (%leg-problems octets path vocabularies mode nil)
        (multiple-value-bind (p2 o2)
            (and (member o1 '(:valid :violation)) (%leg-problems octets path vocabularies mode t))
          (values :judged (append p1 p2) (eq o1 :valid) (eq o2 :valid)))))))

(defun run-diff (corpus &key (pairs (corpus-pairs corpus)) (stream *standard-output*) (timeout 60))
  "Every pair of PAIRS judged (JUDGE-PAIR), each under TIMEOUT seconds: a DISAGREE line per pair with a
   problem, then one SCD-TOTAL line. (values JUDGED ANSWERED DISAGREE PIECE-ANSWERED), ANSWERED and
   PIECE-ANSWERED the pairs the pass answered as parsed and as a piece-document copy."
  (let ((judged 0) (answered 0) (piece-answered 0) (disagree 0))
    (dolist (pair pairs)
      (multiple-value-bind (kind problems answered-p piece-answered-p)
          (handler-case (sb-ext:with-timeout timeout (judge-pair pair))
            (sb-ext:timeout () (values :timeout (list "timed out") nil nil))
            (error (e) (values :error (list (substitute #\Space #\Newline (princ-to-string e))) nil nil)))
        (when (member kind '(:judged :timeout :error)) (incf judged))
        (when answered-p (incf answered))
        (when piece-answered-p (incf piece-answered))
        (when problems
          (incf disagree)
          (format stream "~&DISAGREE	~(~a~)	~a	~{~a~^ | ~}~%" (first pair) (second pair) problems))))
    (format stream "~&SCD-TOTAL	~(~a~)	pairs ~d	judged ~d	answered ~d	piece-answered ~d	disagree ~d~%"
            corpus (length pairs) judged answered piece-answered disagree)
    (values judged answered disagree piece-answered)))

(defparameter +control-schema+
  "<xs:schema xmlns:xs='http://www.w3.org/2001/XMLSchema'>
<xs:element name='order'><xs:complexType><xs:sequence>
  <xs:element name='id' type='xs:integer'/>
  <xs:element name='item' maxOccurs='unbounded'><xs:complexType><xs:sequence>
    <xs:element name='sku' type='xs:token'/><xs:element name='qty' type='xs:integer'/>
  </xs:sequence></xs:complexType></xs:element>
</xs:sequence></xs:complexType></xs:element></xs:schema>"
  "The control's schema: a sequence a document can end too early.")

(defparameter +control-documents+
  '("<order><id>1</id></order>"
    "<order><id>1</id><item><sku>a</sku></item></order>"
    "<order><id>1</id><item><sku>a</sku><qty>2</qty></item></order>")
  "The control's documents: two ending a model early (invalid), one valid.")

(defun control ()
  "The disagreements the judge finds over +CONTROL-DOCUMENTS+, parsed and copied into piece documents,
   with the pass BROKEN — every automaton
   state made accepting (XSD::%SC-COMPILE-AUTOMATON encapsulated for the call) — and with it whole: (values
   BROKEN WHOLE). A differential that sees the break answers BROKEN > 0 and WHOLE 0."
  (let ((schema (nav:parse-xml +control-schema+)))
    (flet ((disagreements ()
             ;; a fresh vocabulary scope each time: the pass's programs are cached per list and per
             ;; content under a scope, and the broken run's automata must not serve the whole one
             (let* ((xsd:*vocabulary-scope* (xsd:make-vocabulary-scope))
                    (vocabularies (list (xsd:walk-xsd-element (nav:document-element schema)))))
               ;; each document parsed and as a piece-document copy
               (loop for xml in +control-documents+
                     for octets = (sb-ext:string-to-octets xml :external-format :utf-8)
                     sum (loop for piece in '(nil t)
                               count (multiple-value-bind (r1 m1) (%door octets nil vocabularies :strict nil piece)
                                       (multiple-value-bind (r2 m2) (%door octets nil vocabularies :strict t piece)
                                         (or (not (equal m1 m2)) (%result-problems r1 r2)))))))))
      (let ((broken (progn
                      (sb-int:encapsulate 'xsd::%sc-compile-automaton 'control
                                          (lambda (f program st particle)
                                            (funcall f program st particle)
                                            (fill (xsd::sc-type-accepting st) 1)))
                      (unwind-protect (disagreements)
                        (sb-int:unencapsulate 'xsd::%sc-compile-automaton 'control)))))
        (values broken (disagreements))))))

(defparameter +floors+
  '((:large 3 2 2) (:qt3tests 30 17 17) (:qt4tests 37 21 21) (:xslt30-test 94 45 45)
    (:xsdtests 26284 12439 12439))
  "(CORPUS JUDGED ANSWERED PIECE-ANSWERED): at least JUDGED pairs judged, ANSWERED answered by the pass as
   parsed and PIECE-ANSWERED as a piece-document copy, per corpus — the counts internal record of 2026-12-01 measured when it
   made this a gate check, internal record of 2026-11-30 S2's answered counts (xsdtests judged: its 26,302 pairs less 13
   whose schemas and 5 whose instances do not read). A corpus that shrank, or a pass that stopped
   answering, is red. xsdtests answered was 12,445 until internal record of 2026-12-04: six pairs whose type takes an
   attribute by reference to a declaration with a fixed value, which nothing judged until then, go to the
   frames as a use's own fixed value does (:ATTRIBUTE-VALUE-CONSTRAINT); two of them are the suite's own
   invalid cases (addB109.i, addB196d.i), which the pass had answered valid.")

(defun check (&key (stream *standard-output*) (corpora (mapcar #'first +floors+)))
  "The gate's schema-compiled-differential: the control (it must see a broken pass), then RUN-DIFF over
   every pair of CORPORA, each corpus one cell for its disagreements and one for its floors. One line
   per cell, ok or FAIL. (values PASS FAIL), counting cells."
  (let ((pass 0) (fail 0))
    (flet ((cell (ok text)
             (if ok (incf pass) (incf fail))
             (format stream "~&  ~:[FAIL~;ok  ~] ~a~%" ok text)))
      (multiple-value-bind (broken whole) (control)
        (cell (and (plusp broken) (zerop whole))
              (format nil "control: a pass with every automaton state accepting disagrees on ~d of ~d judgments (each document parsed and as a piece document), the whole pass on ~d"
                      broken (* 2 (length +control-documents+)) whole)))
      (dolist (corpus corpora)
        (destructuring-bind (judged-floor answered-floor piece-floor) (rest (assoc corpus +floors+))
          (multiple-value-bind (judged answered disagree piece-answered) (run-diff corpus :stream stream)
            (cell (zerop disagree)
                  (format nil "~(~a~): 0 disagreements in verdict, annotation column, white-space marks and typed value, parsed and as a piece document (~d)"
                          corpus disagree))
            (cell (and (>= judged judged-floor) (>= answered answered-floor) (>= piece-answered piece-floor))
                  (format nil "~(~a~): ~d pairs judged (at least ~d), ~d answered by the pass (at least ~d), ~d as piece documents (at least ~d)"
                          corpus judged judged-floor answered answered-floor piece-answered piece-floor))))))
    (values pass fail)))
