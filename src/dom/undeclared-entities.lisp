;;;; undeclared-entities.lisp — THE OWNER of what the XML reader does with a
;;;; reference to a general entity it has no declaration for, when the
;;;; document names an external DTD subset the reader did not read.
;;;;
;;;; THE RULE (David, 2026-10-15; the x86-64 Linux machine E queue): a document whose DOCTYPE
;;;; names one of HTML Standard §14.2's public identifiers has HTML's named character
;;;; references as its external subset's entity declarations — `&nbsp;' in
;;;; an XHTML 1.0 Strict document is U+00A0 — WITH A WARNING; anything else
;;;; keeps the refusal (FODC0006 at fn:parse-xml).
;;;;
;;;; WHY THIS IS XML, NOT A LENIENCY AGAINST IT. XML 1.0 §4.1's WFC: Entity
;;;; Declared binds only "In a document without any DTD, a document with only
;;;; an internal DTD subset which contains no parameter entity references, or
;;;; a document with \" standalone='yes' \""; for a document with an external
;;;; subset it is the VC, and "non-validating processors are not obligated to
;;;; read and process entity declarations occurring in parameter entities or
;;;; in the external subset". XDM 3.1 §3.2 forbids the other branch — "The
;;;; Infoset must not contain any unexpanded entity reference information
;;;; items" — so a reader that does not read the subset can only refuse, or
;;;; read it. HTML Standard §14.2 says what reading it means for these identifiers:
;;;; they "all correspond to the URL given by this link. (This URL is a DTD
;;;; containing the entity declarations for the names listed in the named
;;;; character references section.)" The table in
;;;; html5-character-references.lisp IS that DTD's declarations (its
;;;; generator decodes the DTD and refuses unless it matches).
;;;;
;;;; So the reader acts as though that external subset were read, and only
;;;; for names the document did not declare itself — the internal subset is
;;;; read first and "If the same entity is declared more than once, the
;;;; first declaration encountered is binding" (§4.2) — and
;;;; never under standalone="yes", where §4.1's WFC requires the declaration
;;;; NOT to occur in the external subset.
;;;;
;;;; THE SEAM (David's rule: a chosen reading behind one named door).
;;;; *UNDECLARED-ENTITIES* is the one setting; PUBLIC-DTD-ENTITY-REPLACEMENT
;;;; is the one door the scanner asks, at its one undeclared-reference site;
;;;; CALL-NOTING-UNDECLARED-ENTITIES, around the scan, is the one place the
;;;; warning is raised.

(in-package #:cl-xml-vocabularies/dom)

(defvar *undeclared-entities* nil
  "What the XML reader does with a reference to an undeclared general
   entity in a document whose external DTD subset it did not read. NIL (the
   default since 2026-10-16) follows the engine-wide *STRICT-READINGS*: NIL
   there is :LENIENT, T is :STRICT (readings.lisp — one switch for every
   reading beyond the REC). Bound to either keyword, it overrides that
   switch for this reading alone:

     :LENIENT  when the DOCTYPE's public identifier is one of HTML Standard §14.2's
               (+WHATWG-ENTITY-PUBLIC-IDS+) and the document is not
               standalone=\"yes\", the reference is replaced as HTML's DTD
               declares it, and an UNDECLARED-ENTITIES-RESOLVED warning
               names what was replaced; otherwise refused.
     :STRICT   always refused (the posture before 2026-10-15).

   A document with no DOCTYPE, or a DOCTYPE with no public identifier,
   is refused under either value.")

(define-condition undeclared-entities-resolved (reading-beyond-the-rec)
  ((public-id :initarg :public-id :reader undeclared-entities-public-id)
   (names :initarg :names :reader undeclared-entities-names)
   (source :initarg :source :initform nil :reader undeclared-entities-source))
  (:report
   (lambda (c stream)
     (let* ((names (undeclared-entities-names c)) (n (length names)))
       (format stream "~@[~A: ~]~D undeclared entit~:@P (~{&~A;~^ ~}~:[~; …~]) resolved from ~
                       HTML's named character references: the DOCTYPE names ~S, whose ~
                       external DTD subset was not read (HTML Standard §14.2; XML 1.0 §4.1 VC: ~
                       Entity Declared)"
               (undeclared-entities-source c) n (subseq names 0 (min n 5)) (> n 5)
               (undeclared-entities-public-id c)))))
  (:documentation
   "Signalled (by WARN) once per document the XML reader read, after the
    scan, when *UNDECLARED-ENTITIES* replaced at least one reference.
    NAMES: the distinct entity names, in order of first reference.
    XML 1.0 §4.4.3 asks a non-validating processor that does not include
    an entity to \"inform the application\"; this is the same courtesy for
    references whose declarations were supplied rather than read."))

(defparameter +public-dtd-entity-replacements+
  (let ((h (make-hash-table :test #'equal)))
    (loop for (name . codes) in +html5-character-references+
          do (setf (gethash name h)
                   (cl-xml-vocabularies/text:encode-string
                    (with-output-to-string (s)
                      (dolist (code codes)
                        ;; REPLACEMENT TEXT, as the DTD's declaration leaves
                        ;; it: a `<' or `&' character is a character
                        ;; reference there (`&#x26;#x3C;' for nvlt), so it is
                        ;; data at reference, never markup.
                        (case code
                          (60 (write-string "&#60;" s))
                          (38 (write-string "&#38;" s))
                          (t (write-char (code-char code) s))))))))
    h)
  "+HTML5-CHARACTER-REFERENCES+ as the replacement text HTML's XML DTD
   gives each name, UTF-8 octets — what the scanner's own entity table
   holds for a declared internal entity.")

(defvar *undeclared-entities-resolved* nil
  "Bound by CALL-NOTING-UNDECLARED-ENTITIES to a cons (PUBLIC-ID . NAMES)
   for one document's scan; NIL outside one.")

(defun %normalized-public-id (public-id)
  "PUBLIC-ID as XML 1.0 §4.2.2 matches it: \"all strings of white space in
   the public identifier MUST be normalized to single space characters
   (#x20), and leading and trailing white space MUST be removed.\""
  (let ((words '()) (start nil))
    (loop for i from 0 to (length public-id)
          for c = (and (< i (length public-id)) (char public-id i))
          do (if (and c (not (member c '(#\Space #\Tab #\Newline #\Return))))
                 (unless start (setf start i))
                 (when start (push (subseq public-id start i) words) (setf start nil))))
    (format nil "~{~A~^ ~}" (nreverse words))))

(defun html-entity-public-id-p (public-id)
  "Is PUBLIC-ID (a string, or NIL) one of HTML Standard §14.2's public
   identifiers (+WHATWG-ENTITY-PUBLIC-IDS+), matched as XML 1.0 §4.2.2
   matches one (%NORMALIZED-PUBLIC-ID)? Such a DOCTYPE's external subset is
   HTML's DTD, whose declarations the table holds: its system literal is
   never what supplies them. The one match the table's door
   (PUBLIC-DTD-ENTITY-REPLACEMENT) and the DTD rewrite's unbased question
   (%DTD-FLATTEN-DOCTYPE: a relative literal with no base is the unread
   subset here, not a refusal; internal record of 2026-11-24, decision of 2026-11-22) both ask."
  (and public-id
       (member (%normalized-public-id public-id) +whatwg-entity-public-ids+ :test #'string=)
       t))

(defun public-dtd-entity-replacement (name public-id standalone)
  "The replacement text (octets) for a reference to the general entity
   NAME that the document does not declare, when its DOCTYPE's PUBLIC-ID
   (a string, or NIL) selects HTML's DTD and STANDALONE (the XML
   declaration said standalone=\"yes\") does not forbid it — or NIL, and
   the scanner refuses as before. See this file's header.

   Each name supplied is noted for the document's warning."
  (let ((replacement
          (and (eq (or *undeclared-entities* (if *strict-readings* :strict :lenient)) :lenient)
               (not standalone)
               (html-entity-public-id-p public-id)
               (gethash name +public-dtd-entity-replacements+))))
    (when (and replacement *undeclared-entities-resolved*)
      (setf (car *undeclared-entities-resolved*) public-id)
      (pushnew name (cdr *undeclared-entities-resolved*) :test #'string=))
    replacement))

(defun call-noting-undeclared-entities (thunk &optional source)
  "THUNK's values — one document's scan — and then, when the scan supplied
   any undeclared reference (PUBLIC-DTD-ENTITY-REPLACEMENT), one
   UNDECLARED-ENTITIES-RESOLVED warning naming them. A scan that fails
   warns of nothing: its refusal is the report."
  (let ((*undeclared-entities-resolved* (cons nil nil)))
    (multiple-value-prog1 (funcall thunk)
      (destructuring-bind (public-id . names) *undeclared-entities-resolved*
        (when names
          (warn 'undeclared-entities-resolved
                :public-id public-id :names (reverse names)
                :source (and source (namestring source))))))))
