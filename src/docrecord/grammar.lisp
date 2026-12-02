;;;; grammar.lisp — the sigils a docstring uses, each with one meaning.
;;;;
;;;; THE GRAMMAR WAS MEASURED, NOT DESIGNED. Over src/ on 2026-09-03:
;;;;
;;;;   backticked lowercase names   979 uses, 80.7% resolve to a
;;;;                                definition; the residue is XML
;;;;                                QNames and literal code
;;;;   UPPERCASE hyphenated tokens  24,969 uses: 60.7% name a definition,
;;;;                                19.8% a parameter of the enclosing
;;;;                                lambda list, 19.5% neither
;;;;
;;;; So ONE typography — uppercase — was carrying five meanings (argument,
;;;; definition, slot, package, emphasis) and resolved 58%, while the
;;;; markdown convention already in the text was clean. The grammar
;;;; follows the data:
;;;;
;;;;   `name`            a DEFINITION reference — a symbol the reading
;;;;                     package can see, or one defined anywhere in
;;;;                     src/. `pkg:name` and `pkg::name` qualify it.
;;;;   `xs:integer`      a VOCABULARY reference — a qualified name whose
;;;;                     prefix is NOT a package the reading package
;;;;                     knows (this tree's `fn:` and `dom:` are both,
;;;;                     deliberately; the package reading wins).
;;;;   `(values a b)`    CODE — anything else in backticks.
;;;;   PARAM             a PARAMETER iff it is in the enclosing lambda
;;;;                     list (the HyperSpec's own convention); an
;;;;                     uppercase token naming a definition is recorded
;;;;                     as LEGACY typography, to be migrated, never
;;;;                     failed.
;;;;   §N.N              a spec CITATION, read by the spec-cohesion
;;;;                     scanner's own rules (declared document, one
;;;;                     line back, spent declarations, .md tokens).
;;;;   docs/x.md         a PROJECT DOCUMENT, present or not.
;;;;   [[name]]          a MEMORY or NARRATIVE link.
;;;;   Measured 2026-…   a MEASUREMENT claim; any date is a DATE; a date
;;;;                     after until/before/since is HISTORY.
;;;;   1a2b3c4           a commit SHA (seven hex, not all digits).
;;;;
;;;; PARSE-DOCSTRING is pure over (text, lambda-list): it classifies and
;;;; never resolves. Resolution needs packages and the source
;;;; definition set, and lives in index.lisp, so the grammar can be
;;;; tested on a string.

(in-package #:cl-xml-vocabularies/docrecord)

(defparameter +symbol-shape+
  (cl-ppcre:create-scanner "^[a-zA-Z*+%][a-zA-Z0-9*+%!?-]*$")
  "A bare CL symbol name as written in prose. No colon, no slash, no
   space.")

(defparameter +qualified-shape+
  (cl-ppcre:create-scanner
   "^([a-zA-Z][a-zA-Z0-9./-]*)(::?)([a-zA-Z*+%|][a-zA-Z0-9*+%!?<>=.|-]*)$")
  "`pkg:name`, `pkg::name`, or an XML QName `xs:integer` — the same
   surface. Which it is depends on whether PKG is a package the reading
   package knows, which is the index's question, not the grammar's.")

(defun lisp-name-p (inner)
  "Does INNER look like a name a Lisp DEFINER would give? A hyphen, or
   earmuffs, or a constant's plus signs. `edge-spec-key`, the check's ledger variable,
   `+section-mark+`, `1+` — yes. `for`, `div`, `local`, `xml`, `escape`
   — no: a single word in backticks is an XPath keyword, an attribute
   name, a JSON key, a literal, and the tree cannot tell those from a
   one-word function by shape. Measured 2026-09-03: without this rule
   the unresolved set was 364 pairs and mostly `&`, `?>`, `as=`, `for`;
   with it the residue is names that were MEANT as names."
  (and (some #'alpha-char-p inner)
       ;; CL names are case-insensitive, so a CamelCase token is not one:
       ;; `K-NumericEqual-27` is a test id, `RefMut` a Rust type.
       (not (and (some #'upper-case-p inner) (some #'lower-case-p inner)))
       (or (find #\- inner)
           (and (member (char inner 0) '(#\* #\+ #\%)) (> (length inner) 2)))))

(defun backtick-spans (text)
  "Every `…` span in TEXT that fits on one line and is at most 100
   characters. Returns ((start end inner) ...), start/end bounding the
   span INCLUDING the backticks."
  (let ((spans nil))
    (cl-ppcre:do-scans (s e rs re "`([^`\\n]{1,100})`" text)
      (push (list s e (subseq text (aref rs 0) (aref re 0))) spans))
    (nreverse spans)))

(defun classify-backtick (inner lambda-list)
  "What a backticked INNER names, given the enclosing LAMBDA-LIST. Returns (values CLASS PREFIX NAME):
   :parameter, :definition, :qualified (the index decides package vs
   vocabulary), :keyword or :code."
  (cond
    ((zerop (length inner)) (values :code nil nil))
    ((char= (char inner 0) #\:) (values :keyword nil inner))
    ((cl-ppcre:scan +symbol-shape+ inner)
     (cond ((member inner lambda-list :test #'string-equal) (values :parameter nil inner))
           ((lisp-name-p inner) (values :definition nil inner))
           (t (values :code nil inner))))
    (t
     (multiple-value-bind (m regs) (cl-ppcre:scan-to-strings +qualified-shape+ inner)
       (if m
           (values :qualified (aref regs 0) (aref regs 2))
           (values :code nil inner))))))

;;; -------------------------------------------------------------------
;;; Uppercase tokens
;;; -------------------------------------------------------------------

(defun blank-backticks (text)
  "TEXT with every backtick span replaced by spaces of the same length, so
   the uppercase scan cannot see inside code."
  (let ((out (copy-seq text)))
    (dolist (span (backtick-spans text) out)
      (fill out #\Space :start (first span) :end (second span)))))

(defun uppercase-tokens (text)
  "Distinct UPPER-CASE tokens of at least three characters containing a
   letter, outside backticks, in TEXT. `KIND`, `EDGE-SPEC-KEY`, a spec key such as XSLT-30."
  (let ((seen (make-hash-table :test 'equal)) (out nil))
    (cl-ppcre:do-matches-as-strings (tok "\\b[A-Z][A-Z0-9]*(?:-[A-Z0-9]+)*\\b" (blank-backticks text))
      (when (and (>= (length tok) 3)
                 (not (gethash tok seen)))
        (setf (gethash tok seen) t)
        (push tok out)))
    (nreverse out)))

;;; -------------------------------------------------------------------
;;; Links, dates, SHAs
;;; -------------------------------------------------------------------

(defun scan-all (regex text &key (group 0))
  "Every match of REGEX in TEXT as a string — the whole match, or capture GROUP when given."  (let ((out nil))
    (cl-ppcre:do-scans (s e rs re regex text)
      (push (if (zerop group) (subseq text s e) (subseq text (aref rs (1- group)) (aref re (1- group)))) out))
    (nreverse out)))

(defun dates-with-context (text)
  "((date kind) ...) over TEXT, where KIND is :measured when `measured` precedes the
   date within 14 characters, :history after until, before or since,
   else :date."
  (let ((out nil))
    (cl-ppcre:do-scans (s e rs re "\\b(20[0-9]{2}-[01][0-9]-[0-3][0-9])\\b" text)
      (declare (ignore rs re))
      (let* ((before (string-downcase (subseq text (max 0 (- s 14)) s)))
             (date (subseq text s e)))
        (push (list date (cond ((search "measured" before) :measured)
                               ((or (search "until" before) (search "before" before) (search "since" before)) :history)
                               (t :date)))
              out)))
    (nreverse out)))

(defun shas (text)
  "Distinct seven-hex-character tokens in TEXT that are not all digits — the shape of an abbreviated commit SHA."  (remove-if (lambda (s) (every #'digit-char-p s))
             (remove-duplicates (scan-all "\\b([0-9a-f]{7})\\b" text) :test #'string=)))

;;; -------------------------------------------------------------------
;;; Citations and documents — the spec-cohesion scanner's rules
;;; -------------------------------------------------------------------
;;;
;;; NOT A SECOND SCANNER. spec-cohesion owns the rules for what a § belongs
;;; to (declared document, one line back, spent declarations, .md tokens)
;;; and this package calls those functions on the docstring's lines. The
;;; record carries what the scanner said; the directory fallback is the
;;; index's, because it needs the file.

(defun citation-lines (text)
  "((section kind value) ...) per §-citation in TEXT, read line by line
   with the previous line available, exactly as the extractor walks a
   file. KIND is :spec with a key, :document with a path, or NIL."
  (let ((out nil) (prev nil))
    (dolist (line (cl-ppcre:split "\\n" text) (nreverse out))
      (dolist (m (cl-xml-vocabularies/spec-cohesion::find-section-refs line))
        (multiple-value-bind (kind value)
            (cl-xml-vocabularies/spec-cohesion::declared-reference-across-lines prev line (first m))
          (push (list (third m) kind value) out)))
      (setf prev line))))

(defun document-tokens (text)
  "Distinct `<path>.md` tokens in TEXT, line by line, by the spec-cohesion scanner's rule."  (let ((out nil))
    (dolist (line (cl-ppcre:split "\\n" text))
      (dolist (d (cl-xml-vocabularies/spec-cohesion::find-document-refs line))
        (pushnew (third d) out :test #'string=)))
    (nreverse out)))

(defun spec-links (text)
  "((:href :key :revision :fragment :role :title) ...) per XLink-shaped citation
   in TEXT — the `spec:` locator form with an optional role and curly-
   quoted title (spelled out in FIND-FRAGMENT-REFS; not repeated here,
   where an example would scan as a citation of its own) — line by line,
   by the spec-cohesion scanner's rule, so the
   record and the citation corpus read the same token the same way.
   HREF is the locator as written (key#fragment, or key@rev#fragment for
   a held revision — REVISION is NIL for the current one); resolution is the
   index's job (see FRAGMENT-STATUS)."
  (let ((out nil))
    (dolist (line (cl-ppcre:split "\\n" text) (nreverse out))
      (dolist (m (cl-xml-vocabularies/spec-cohesion::find-fragment-refs line))
        (push (list :href (format nil "~(~A~)~@[@~A~]#~A"
                                  (getf m :key) (getf m :revision) (getf m :fragment))
                    :key (getf m :key) :revision (getf m :revision) :fragment (getf m :fragment)
                    :role (getf m :role) :title (getf m :title))
              out)))))

;;; -------------------------------------------------------------------
;;; The record
;;; -------------------------------------------------------------------

(defun parse-docstring (text &key lambda-list)
  "Classify every sigil in TEXT. Returns a plist with the slots
   :definitions ((:token :prefix :name :resolved) ...)
   :vocabulary — filled by the index from the :qualified definitions
   :code (strings) :parameters (names in LAMBDA-LIST, backticked or upper)
   :uppercase (tokens outside the lambda list; the index sorts these into
   :uppercase-definitions — legacy typography — and drops the rest)
   :citations ((section kind value) ...) :documents (paths)
   :spec-links ((:href :key :fragment :role :title) ...) — the XLink-shaped citations
   :links (names) :dates :measured :history (date strings) :shas.

   PURE over TEXT and LAMBDA-LIST: nothing here consults a package or a
   file, so the grammar can be exercised on a string in a test."
  (let ((definitions nil) (vocabulary nil) (code nil) (parameters nil))
    (dolist (span (backtick-spans text))
      (multiple-value-bind (class prefix name) (classify-backtick (third span) lambda-list)
        (case class
          (:parameter (pushnew name parameters :test #'string-equal))
          (:definition (push (list :token (third span) :prefix prefix :name name :resolved nil) definitions))
          (:qualified
           (push (list :token (third span) :prefix prefix :name name :resolved nil :qualified t) definitions))
          (:keyword nil)
          (:code (push (third span) code)))))
    ;; PARAMETERS ARE CHECKED BY NAME, NOT BY TOKEN SHAPE. The uppercase
    ;; scan wants three characters, which is right for definitions and
    ;; wrong for parameters: `record R` and `computed by FN` name their
    ;; parameters perfectly well. Measured 2026-09-03 on the docrecord
    ;; map: 19 accessors documented as "the … slot of record R" were
    ;; reported as never naming R. So each lambda-list name is looked
    ;; for as a whole uppercase word, at any length, outside backticks.
    (let ((upper nil) (blanked (blank-backticks text)))
      (dolist (name lambda-list)
        (when (cl-ppcre:scan (concatenate 'string "(?<![A-Z0-9-])" (cl-ppcre:quote-meta-chars (string-upcase name)) "(?![A-Z0-9-])")
                             blanked)
          (pushnew (string-upcase name) parameters :test #'string-equal)))
      (dolist (tok (uppercase-tokens text))
        (unless (member tok lambda-list :test #'string-equal)
          (push tok upper)))
      (let ((dates (dates-with-context text)))
        (list :definitions (nreverse definitions)
              :vocabulary (nreverse vocabulary)
              :code (nreverse code)
              :parameters (nreverse parameters)
              :uppercase (nreverse upper)
              :citations (citation-lines text)
              :documents (document-tokens text)
              :spec-links (spec-links text)
              :links (remove-duplicates (scan-all "\\[\\[([A-Za-z0-9_./-]+)\\]\\]" text :group 1) :test #'string=)
              :dates (remove-duplicates (mapcar #'first dates) :test #'string=)
              :measured (remove-duplicates (mapcar #'first (remove :measured dates :key #'second :test-not #'eq)) :test #'string=)
              :history (remove-duplicates (mapcar #'first (remove :history dates :key #'second :test-not #'eq)) :test #'string=)
              :shas (shas text))))))
