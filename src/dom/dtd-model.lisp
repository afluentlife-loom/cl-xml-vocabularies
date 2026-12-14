;;;; dtd-model.lisp — what a DTD declares, kept whole for a validator
;;;;
;;;; SCAFFOLD-SCAN keeps exactly what a non-validating processor needs
;;;; (DTD-DECLARATIONS): replacement texts, defaults, ID types, one
;;;; keyword per element type. A VALIDATING processor needs the rest —
;;;; XML 1.0 (Fifth Edition) states it as validity constraints, and the
;;;; design note docs/backlog/dtd-validation.xhtml §6 lists what V0 keeps:
;;;; content models as structure, full attribute types with their
;;;; enumerations and NOTATION names, #FIXED told apart, notations, and
;;;; where each declaration came from (§2.9's "external markup
;;;; declaration ... in the external subset or in a parameter entity").
;;;;
;;;; KEPT ONLY WHEN ASKED. *DTD-MODEL* is NIL for every parse but one
;;;; that asks (PARSE-WITH-DTD-MODEL): the scanner's DTD readers record
;;;; into it under a test of that one special, so a parse that does not
;;;; validate builds nothing here and conses nothing for it.
;;;;
;;;; NO SECOND READER. The structure is recorded BY the readers that
;;;; check the grammar — %CM-* for a content model, %ATTLIST-SKIP-TYPE-1
;;;; for an attribute type, %DTD-NOTATION-DECL, %DTD-ENTITY-DECL — as
;;;; they read it. The ORIGIN is the DTD rewrite's to know (dtd.lisp):
;;;; it alone sees the internal subset, the external subset and the
;;;; parameter entities apart, before it makes them one internal subset.
;;;; So the rewrite notes one origin per declaration it writes, in order,
;;;; and the scanner takes them in the same order (%DTD-MODEL-ORIGIN);
;;;; a count that does not come out even is an error, never a guess.

(in-package #:cl-xml-vocabularies/dom)

(defvar *dtd-model* nil
  "The DTD-MODEL the parse in progress records its declarations into, or
   NIL — the default, under which the DTD readers record nothing. Bound by
   PARSE-WITH-DTD-MODEL, and only there.")

(defvar *dtd-mark-hook* nil
  "NIL, or a function of a MARK that %DTD-MODEL-MARK calls as well as
   recording it by record: the open element is the innermost one the
   scanner has announced, so a streamed validator (dtd-stream.lisp), which
   keeps no records, puts the mark in that element's frame. Bound in the
   thread that scans, with *DTD-MODEL*.")

(defvar *dtd-validation-sink* nil
  "NIL, or a function of a list of DTD-VIOLATIONs: while it is bound, the
   next SCAFFOLD-PARSE that has no handler of its own is a validating one
   (PARSE-VALIDATING-DTD), judging the document against its DTD during the
   parse that builds it, and hands this function the findings — NIL when
   the document is valid. So a caller that asks for DTD validation reads
   the document once (fn:doc, fn:document, fn:parse-xml: streamed
   validation step D4). The parse binds it to NIL for what it calls, so it
   is used once.")

(defstruct (dtd-model (:conc-name dm-))
  "Every declaration of one document's DTD, as written and in document
   order (after FINISH-DTD-MODEL; newest first while the parse records).

   root                the DOCTYPE's Name (XML 1.0 §2.8 [28]), or NIL
   external-id         (SYSTEM PUBLIC) of the external subset, as written
   unread              NIL, or why part of the DTD was not read — an
                       external subset or parameter entity the rewrite
                       could not read (DTD-NOT-REWRITTEN): a model of half
                       a DTD, which no validator may take for the whole
   elements            DTD-ELEMENT-DECL, one per <!ELEMENT>
   attdefs             DTD-ATTDEF, one per AttDef of each <!ATTLIST>
   notations           DTD-NOTATION-DECL
   entities            DTD-ENTITY-DECL, general entities
   parameter-entities  DTD-ENTITY-DECL, parameter entities (the rewrite's)
   origins             the rewrite's origins, one per declaration it
                       wrote, in order — taken by %DTD-MODEL-ORIGIN
   rewritten           T when the rewrite ran and supplied ORIGINS
   content-marks       element record -> what its content held that the
                       finished tree no longer shows (%DTD-MODEL-MARK):
                       :CDATA, :REFERENCE (a character or predefined
                       entity reference), :ENTITY-REFERENCE (a declared
                       general entity) — XML 1.0 §3's Element Valid
                       turns on them
   nesting             (CONSTRAINT MESSAGE) per parameter-entity nesting
                       violation the rewrite saw (%DTD-MODEL-NESTING):
                       XML 1.0's Proper Declaration/PE Nesting, Proper
                       Group/PE Nesting and Proper Conditional Section/PE
                       Nesting are about where replacement text begins and
                       ends, which only the rewrite reads
   conditionals        the rewrite's open INCLUDE sections, the frame each
                       `<![' was read in, innermost first
   undeclared          the general entities referenced and declared
                       nowhere, where that is a validity error rather than
                       a well-formedness one (%UNEXPANDED-ENTITY-REPLACEMENT)"
  root
  external-id
  unread
  (elements '())
  (attdefs '())
  (notations '())
  (entities '())
  (parameter-entities '())
  (origins '())
  rewritten
  content-marks
  (nesting '())
  (conditionals '())
  (undeclared '()))

;;; ORIGIN, in every record: :INTERNAL (the internal subset's own text),
;;; :EXTERNAL-SUBSET, or (:PARAMETER-ENTITY NAME) — a declaration read in
;;; a parameter entity's replacement text, internal or external: XML 1.0
;;; §2.9 counts both as external markup declarations.

(defstruct (dtd-element-decl (:conc-name ded-))
  "<!ELEMENT NAME CONTENT> (XML 1.0 §3.2). CONTENT is :EMPTY, :ANY,
   (:MIXED NAME ...) — `(#PCDATA)' is (:MIXED) — or a children particle
   (§3.2.1): (:NAME NAME OCCURS), (:SEQ OCCURS PARTICLE ...) or (:CHOICE
   OCCURS PARTICLE ...), OCCURS NIL, :OPT (`?'), :STAR (`*') or :PLUS
   (`+')."
  name content origin)

(defstruct (dtd-attdef (:conc-name dad-))
  "One AttDef of <!ATTLIST ELEMENT ...> (XML 1.0 §3.3). TYPE is :CDATA,
   :ID, :IDREF, :IDREFS, :ENTITY, :ENTITIES, :NMTOKEN, :NMTOKENS,
   (:NOTATION NAME ...) or (:ENUMERATION NMTOKEN ...) (§3.3.1). DEFAULT is
   :REQUIRED, :IMPLIED, :FIXED or :VALUE (§3.3.2), VALUE the literal's
   text as written for the last two, before normalisation."
  element name type default value origin)

(defstruct (dtd-notation-decl (:conc-name dnd-))
  "<!NOTATION NAME (ExternalID | PublicID)> (XML 1.0 §4.7), the literals
   as written."
  name public system origin)

(defstruct (dtd-entity-decl (:conc-name dee-))
  "<!ENTITY [%] NAME ...> (XML 1.0 §4.2). VALUE is an internal entity's
   replacement text (§4.5: character references resolved, general-entity
   references bypassed); an external one has SYSTEM (resolved, as the
   rewrite and the scanner hold it), PUBLIC and, unparsed, NOTATION.
   WRITTEN is NIL for an external markup declaration a standalone='yes'
   document's rewrite reads and does not write (*DF-STANDALONE*)."
  name parameter-p value system public notation origin (written t))

;;; ── Recording: called only under a non-NIL *DTD-MODEL* ──────────────

(defun %dtd-model-origin ()
  "The origin of the declaration the scanner is reading now: the
   rewrite's next one, or :INTERNAL when there was no rewrite (an
   internal subset with no `%' and no external identifier is read as
   written). An empty queue after a rewrite is the scanner and the
   rewrite disagreeing about what was written — an error."
  (let ((m *dtd-model*))
    (cond ((not (dm-rewritten m)) :internal)
          ((dm-origins m) (pop (dm-origins m)))
          (t (error "DTD model: the scanner read a declaration the DTD rewrite did not write")))))

(defun %dtd-model-note (kind record)
  "Push RECORD onto *DTD-MODEL*'s list of KIND."
  (let ((m *dtd-model*))
    (ecase kind
      (:element (push record (dm-elements m)))
      (:attdef (push record (dm-attdefs m)))
      (:notation (push record (dm-notations m)))
      (:entity (push record (dm-entities m)))
      (:parameter-entity (push record (dm-parameter-entities m))))))

(defun %dtd-model-nesting (constraint fmt &rest args)
  "Note a parameter-entity nesting violation the DTD rewrite has seen —
   CONSTRAINT the REC's anchor — on *DTD-MODEL*. Callers test the special
   first, so a parse that does not validate formats nothing."
  (push (list constraint (apply #'format nil fmt args)) (dm-nesting *dtd-model*)))

(defun %dtd-model-mark (stack mark)
  "Note MARK on the element open at the top of the scanner's STACK (its
   record index heads each entry): its content held a CDATA section
   (:CDATA), a character or predefined entity reference (:REFERENCE), or
   a declared general entity's reference (:ENTITY-REFERENCE). The tree
   keeps the characters and drops how they were written — and
   white space in element content is not kept at all — while XML 1.0 §3's
   Element Valid turns on exactly that: EMPTY content holds \"not even
   entity references\", and in element content \"a CDATA section
   containing only white space or a reference to an entity whose
   replacement text is character references expanding to white space do
   not match the nonterminal S\"."
  (when stack
    (let ((m *dtd-model*))
      ;; the open element's record, its frame's first element (internal record of 2026-12-01 R2)
      (pushnew mark (gethash (svref (first stack) 0)
                             (or (dm-content-marks m)
                                 (setf (dm-content-marks m) (make-hash-table)))))
      ;; a streamed validator's frames take the mark too (dtd-stream.lisp)
      (when *dtd-mark-hook* (funcall *dtd-mark-hook* mark)))))

(declaim (inline %note-content-mark))

(defun %note-content-mark (stack mark)
  "SCAFFOLD-SCAN's call: %DTD-MODEL-MARK under a *DTD-MODEL*, nothing
   otherwise. Inline, so a parse that does not validate pays one test of
   the special per CDATA section or reference — never per character — and
   the scanner's own body carries no new decision."
  (when *dtd-model* (%dtd-model-mark stack mark)))


(defun %dtd-model-unread (reason)
  "The DTD rewrite was refused (DTD-NOT-REWRITTEN, for REASON): the
   scanner reads the bytes as they were, the internal subset alone. What
   the rewrite had recorded is dropped — its origins describe text the
   scanner will not read — and the model says it is of part of a DTD."
  (let ((m *dtd-model*))
    (setf (dm-origins m) '()
          (dm-parameter-entities m) '()
          (dm-entities m) '()
          (dm-nesting m) '()
          (dm-conditionals m) '()
          (dm-rewritten m) nil
          (dm-unread m) reason)))

(defun %dtd-model-doctype-name (bytes i n)
  "The Name after `<!DOCTYPE' (I just past it, in BYTES to N): XML 1.0
   §2.8 [28] `'<!DOCTYPE' S Name', whose grammar the scanner has asked
   already (%DECL-GRAMMAR-DOCTYPE-HEAD)."
  (let* ((s (or (position-if-not (lambda (b) (member b '(32 9 10 13))) bytes :start i :end n) n))
         (e (or (position-if (lambda (b) (member b '(32 9 10 13 91 62))) bytes :start s :end n) n)))
    (cl-xml-vocabularies/text:decode-octets bytes :start s :end e :errorp t)))

(defun %cm-occurs (particle byte)
  "PARTICLE (fresh, from a %CM-* reader) with the occurrence indicator
   BYTE — `?', `*' or `+' (XML 1.0 §3.2.1 [47]/[48]) — set."
  (let ((occurs (ecase byte (63 :opt) (42 :star) (43 :plus))))
    (if (eq (first particle) :name)
        (setf (third particle) occurs)
        (setf (second particle) occurs))
    particle))

(defun %dtd-model-type-keyword (word)
  "The keyword of a StringType or TokenizedType WORD (XML 1.0 §3.3.1
   [55]-[56]), which the grammar's reader has checked is one."
  (cdr (assoc word '(("CDATA" . :cdata) ("ID" . :id) ("IDREF" . :idref) ("IDREFS" . :idrefs)
                     ("ENTITY" . :entity) ("ENTITIES" . :entities)
                     ("NMTOKEN" . :nmtoken) ("NMTOKENS" . :nmtokens))
              :test #'string=)))

(defun %dtd-model-attdef (bytes element-start element-end name-start name-end type
                          default-start quote-pos end origin)
  "Record one AttDef %DTD-ATTLIST-DECL has read: the element type and
   attribute names at their spans of BYTES, TYPE its full type, the
   DefaultDecl (XML 1.0 §3.3.2 [60]) from DEFAULT-START — QUOTE-POS its
   literal's opening quote, or NIL for #REQUIRED / #IMPLIED, END past it."
  (flet ((text (s e) (cl-xml-vocabularies/text:decode-octets bytes :start s :end e :errorp t)))
    (%dtd-model-note
     :attdef
     (make-dtd-attdef :element (text element-start element-end) :name (text name-start name-end)
                      :type type
                      :default (cond ((null quote-pos)
                                      (if (= (aref bytes (1+ default-start)) 82) :required :implied)) ; #R
                                     ((= (aref bytes default-start) 35) :fixed) ; #FIXED
                                     (t :value))
                      :value (and quote-pos (text (1+ quote-pos) (1- end)))
                      :origin origin))))

(defun finish-dtd-model (m)
  "M, its lists in document order — or an error when the rewrite wrote a
   declaration the scanner did not read."
  (when (dm-origins m)
    (error "DTD model: the DTD rewrite wrote ~d declaration~:p the scanner did not read"
           (length (dm-origins m))))
  (setf (dm-elements m) (reverse (dm-elements m))
        (dm-attdefs m) (reverse (dm-attdefs m))
        (dm-notations m) (reverse (dm-notations m))
        (dm-entities m) (reverse (dm-entities m))
        (dm-parameter-entities m) (reverse (dm-parameter-entities m))
        (dm-nesting m) (reverse (dm-nesting m)))
  m)

(defun parse-with-dtd-model (input &rest keys)
  "SCAFFOLD-PARSE INPUT (with KEYS), and return (values DOCUMENT MODEL):
   MODEL the DTD-MODEL of its DTD, or one with no declarations when it
   has none. The parse is the same parse — the model is what its DTD
   readers saw.

   A HOST's door, as DOM:PARSE-XML's is (CALL-WITH-REFUSAL-AS-ERROR): a
   fetch the trust refuses, or an unbased system identifier, reaches a
   caller no engine door stands in front of as `err:FODC0016' or
   `err:FODC0002 — dom::parse-with-dtd-model: REPORT', an ERROR; inside an
   engine door (fn:parse-xml's dtd-validation, through DTD-INVALIDITY) it
   goes on to that door as itself. Until internal record of 2026-11-24 (decision of 2026-11-22) either
   refusal escaped it as the SERIOUS-CONDITION, past a host's handler for
   ERROR."
  (call-with-refusal-as-error
   "dom::parse-with-dtd-model"
   (lambda ()
     (let ((*dtd-model* (make-dtd-model)))
       (let ((doc (apply #'scaffold-parse input keys)))
         (values doc (finish-dtd-model *dtd-model*)))))))

;;; ── Printing: the declarations again, for the round trip ────────────

(defun %dtd-model-occurs (occurs)
  (ecase occurs ((nil) "") (:opt "?") (:star "*") (:plus "+")))

(defun dtd-content-text (content)
  "CONTENT (DED-CONTENT) as a contentspec (XML 1.0 §3.2 [46])."
  (cond ((eq content :empty) "EMPTY")
        ((eq content :any) "ANY")
        ((eq (first content) :mixed)
         (if (rest content)
             (format nil "(#PCDATA~{|~a~})*" (rest content))
             "(#PCDATA)"))
        (t (labels ((particle (p)
                      (if (eq (first p) :name)
                          (format nil "~a~a" (second p) (%dtd-model-occurs (third p)))
                          (format nil "(~{~a~^~a~})~a"
                                  (loop for (q . more) on (cddr p)
                                        collect (particle q)
                                        when more collect (if (eq (first p) :seq) "," "|"))
                                  (%dtd-model-occurs (second p))))))
             (particle content)))))

(defun %dtd-model-literal (s)
  (if (find #\" s) (format nil "'~a'" s) (format nil "\"~a\"" s)))

(defun dtd-attdef-text (a)
  "A as one <!ATTLIST> declaration (XML 1.0 §3.3 [52])."
  (let ((type (dad-type a)))
    (format nil "<!ATTLIST ~a ~a ~a ~a>"
            (dad-element a) (dad-name a)
            (cond ((keywordp type) (symbol-name type))
                  ((eq (first type) :notation) (format nil "NOTATION (~{~a~^|~})" (rest type)))
                  (t (format nil "(~{~a~^|~})" (rest type))))
            (ecase (dad-default a)
              (:required "#REQUIRED")
              (:implied "#IMPLIED")
              (:fixed (format nil "#FIXED ~a" (%dtd-model-literal (dad-value a))))
              (:value (%dtd-model-literal (dad-value a)))))))

(defun %dtd-model-external-id (public system)
  (cond ((and public system) (format nil "PUBLIC ~a ~a" (%dtd-model-literal public) (%dtd-model-literal system)))
        (public (format nil "PUBLIC ~a" (%dtd-model-literal public)))
        (t (format nil "SYSTEM ~a" (%dtd-model-literal system)))))

(defun dtd-model-declarations (m)
  "M's declarations as text, one string each, kind by kind and each kind
   in document order: general entities first — an attribute default may
   refer to one, and XML 1.0 §4.1's WFC: Entity Declared has the
   declaration precede such a reference — then notations, elements and
   attribute definitions. What a DOCTYPE holding them reads back to (the
   round trip's pin: the model of the printed declarations prints the
   same). An entity a standalone document's rewrite read and did not write
   (DEE-WRITTEN NIL) is not printed: no subset holds it."
  (append
   (loop for d in (dm-entities m)
         when (dee-written d)
           collect (format nil "<!ENTITY ~a ~a>" (dee-name d)
                           (if (dee-value d)
                               (%dtd-quote-value (dee-value d))
                               (format nil "~a~@[ NDATA ~a~]"
                                       (%dtd-model-external-id (dee-public d) (dee-system d))
                                       (dee-notation d)))))
   (loop for d in (dm-notations m)
         collect (format nil "<!NOTATION ~a ~a>" (dnd-name d)
                         (%dtd-model-external-id (dnd-public d) (dnd-system d))))
   (loop for e in (dm-elements m)
         collect (format nil "<!ELEMENT ~a ~a>" (ded-name e) (dtd-content-text (ded-content e))))
   (mapcar #'dtd-attdef-text (dm-attdefs m))))
