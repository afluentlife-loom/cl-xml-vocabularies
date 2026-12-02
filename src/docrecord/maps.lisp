;;;; maps.lisp — a map REFERENCES records and says what they must carry.
;;;;
;;;; THE DITA IDEA, AT THE GRAIN OF A DOCSTRING. A DITA map does not hold
;;;; topics; it references them (topicref), groups them, and says what
;;;; they are for. A map here is a markdown document in docs/maps/ whose
;;;; entries reference RECORDS — one definition by `pkg:name`, or every
;;;; definer in a `file:` or a `package:` — and name the SLOTS each
;;;; record must carry. An unmet slot is a GAP.
;;;;
;;;; THE DOCUMENT OWNS THE BAR. Each map carries `Gap ceiling: N`. The
;;;; gate asserts the map's gaps are at most N and prints TIGHTEN when
;;;; they are fewer — the same ratchet discipline as the ledgers, but the
;;;; number lives in the map, so raising the bar is an edit to the
;;;; document in the open, next to the entries it governs.
;;;;
;;;; SCAFFOLDING. An entry whose definer has NO docstring is the one gap
;;;; a tool can fill: MAP-SCAFFOLD writes a skeleton — the name, a TODO
;;;; contract line, the parameters named so the `parameters` slot is
;;;; already met — through INSERT-DOCSTRING (writer.lisp), which re-reads
;;;; the form and compares, like every write here.
;;;;
;;;; THE FORMAT, small enough to read without this file:
;;;;
;;;;   # Map: <title>
;;;;   Requires: docstring, contract, refs-resolve      ; defaults
;;;;   Gap ceiling: 12
;;;;   ## <group>
;;;;   - `pkg:name`                                      ; one definition
;;;;   - `pkg:name` — requires: citation:XSLT-30         ; adds to defaults
;;;;   - file: src/spec-cohesion/extract.lisp            ; every definer
;;;;   - package: CL-XML-VOCABULARIES/DOCRECORD          ; every record
;;;;
;;;; Requirement vocabulary: docstring · contract · citation ·
;;;; citation:KEY · parameters · refs-resolve · measured · link.

(in-package #:cl-xml-vocabularies/docrecord)

(defparameter *maps-directory* "docs/maps/"
  "Where maps live, relative to the project root.")

(defparameter +requirements+
  '("docstring" "contract" "citation" "parameters" "refs-resolve" "measured" "link")
  "The slot names a map may require. `citation:KEY` is `citation`
   narrowed to one spec key.")

;;; -------------------------------------------------------------------
;;; Parsing a map
;;; -------------------------------------------------------------------

(defun parse-requirements (text)
  "`docstring, contract, citation:XSLT-30` → (\"docstring\" \"contract\"
   (\"citation\" . :XSLT-30)). Unknown names in TEXT are kept as strings so the
   report can name them; MAP-PROBLEMS flags them."
  (let ((out nil))
    (dolist (tok (cl-ppcre:split "\\s*,\\s*" (string-trim " " text)) (nreverse out))
      (let ((tok (string-trim " " tok)))
        (when (plusp (length tok))
          (let ((colon (position #\: tok)))
            (if (and colon (string-equal (subseq tok 0 colon) "citation"))
                (push (cons "citation" (intern (string-upcase (subseq tok (1+ colon))) :keyword)) out)
                (push (string-downcase tok) out))))))))

(defun parse-map (path)
  "Read the map at PATH. Returns a plist: :title :file :requires :ceiling
   :entries ((:ref KIND VALUE :requires (...) :group \"…\" :line N) ...)
   :unparsed ((line . text) ...) for bullets that reference nothing."
  (let ((title nil) (defaults nil) (ceiling 0) (entries nil) (unparsed nil) (group nil))
    (with-open-file (s path :external-format :utf-8)
      (loop for line = (read-line s nil nil)
            for n from 1
            while line
            do (let ((trim (string-trim " " line)))
                 (cond
                   ((and (> (length trim) 2) (string= (subseq trim 0 2) "# "))
                    (setf title (string-trim " " (subseq trim 2))))
                   ((and (> (length trim) 3) (string= (subseq trim 0 3) "## "))
                    (setf group (string-trim " " (subseq trim 3))))
                   ((cl-ppcre:scan "(?i)^requires:" trim)
                    (setf defaults (parse-requirements (subseq trim 9))))
                   ((cl-ppcre:scan "(?i)^gap ceiling:" trim)
                    (setf ceiling (or (parse-integer trim :start 12 :junk-allowed t) 0)))
                   ((and (> (length trim) 2) (string= (subseq trim 0 2) "- "))
                    (let* ((body (subseq trim 2))
                           (req-at (cl-ppcre:scan "(?i)(—|-)?\\s*requires:" body))
                           (head (string-trim " —-" (if req-at (subseq body 0 req-at) body)))
                           (extra (and req-at (parse-requirements
                                               (subseq body (+ (cl-ppcre:scan "(?i)requires:" body) 9)))))
                           (ref (cond
                                  ((cl-ppcre:scan "^`[^`]+`$" head)
                                   (let* ((inner (string-trim "`" head))
                                          (colon (position #\: inner)))
                                     (and colon
                                          (list :definition
                                                (string-upcase (subseq inner 0 colon))
                                                (string-upcase (string-left-trim ":" (subseq inner colon)))))))
                                  ((cl-ppcre:scan "(?i)^file:" head)
                                   (list :file (string-trim " " (subseq head 5))))
                                  ((cl-ppcre:scan "(?i)^package:" head)
                                   (list :package (string-upcase (string-trim " " (subseq head 8)))))
                                  (t nil))))
                      (if ref
                          (push (list :ref ref :requires (union defaults extra :test #'equal)
                                      :group group :line n)
                                entries)
                          (push (cons n body) unparsed))))))))
    (list :title title :file (enough-namestring path (project-root))
          :requires defaults :ceiling ceiling
          :entries (nreverse entries) :unparsed (nreverse unparsed))))

(defun map-files ()
  "Every docs/maps/*.md under the project root."  (directory (merge-pathnames (concatenate 'string *maps-directory* "*.md") (project-root))))

;;; -------------------------------------------------------------------
;;; Expanding entries to (record | undocumented definer)
;;; -------------------------------------------------------------------

(defun file-definers (rel-file)
  "((kind name) ...) for every definer in REL-FILE, documented or not —
   the index holds only documented ones, and a `file:` entry means all."
  (let ((dom (handler-bind ((warning #'muffle-warning))
               (cl-xml-vocabularies/code-dom:file-to-dom (merge-pathnames rel-file (project-root))))))
    (loop for (kind name form) in (definer-forms dom)
          unless (string= kind "in-package")
            collect (list kind name form))))

(defun expand-entry (entry &optional (records (index)))
  "The subjects an ENTRY governs, looked up in RECORDS: a list of (:record R) or
   (:undocumented FILE KIND NAME) or, for a definition nobody defines,
   (:unknown PKG NAME)."
  (destructuring-bind (kind &rest args) (getf entry :ref)
    (ecase kind
      (:definition
       (destructuring-bind (pkg name) args
         (let* ((p (find-package pkg))
                (pkg-name (if p (package-name p) pkg))
                (hits (remove-if-not (lambda (r) (and (string= (record-name r) name)
                                                      (equal (record-package r) pkg-name)))
                                     records)))
           (cond (hits (mapcar (lambda (r) (list :record r)) hits))
                 ;; defined but undocumented? the index saw every definer
                 (t (let ((defs (remove-if-not (lambda (d) (equal (third d) pkg-name))
                                               (and *all-definers* (gethash name *all-definers*)))))
                      (if defs
                          (mapcar (lambda (d) (list :undocumented (first d) (second d) name)) defs)
                          (list (list :unknown pkg name)))))))))
      (:file
       (let ((rel (first args)))
         (loop for (kind name form) in (file-definers rel)
               collect (let ((r (find-if (lambda (r) (and (string= (record-file r) rel)
                                                          (string= (record-name r) name)
                                                          (string-equal (symbol-name (record-kind r)) kind)))
                                         records)))
                         (if r (list :record r) (list :undocumented rel kind name))))))
      (:package
       (let ((pkg (first args)))
         (mapcar (lambda (r) (list :record r))
                 (remove-if-not (lambda (r) (equal (record-package r) pkg)) records)))))))

;;; -------------------------------------------------------------------
;;; Requirements against a record
;;; -------------------------------------------------------------------

(defun contract-of (record)
  "RECORD's opening paragraph — text up to the first blank line — trimmed."
  (let* ((text (record-text record))
         (blank (cl-ppcre:scan "\\n\\s*\\n" text)))
    (string-trim '(#\Space #\Newline) (if blank (subseq text 0 blank) text))))

(defun requirement-met-p (req subject)
  "Is REQ (a string, or (\"citation\" . KEY)) met by SUBJECT? Returns
   (values MET DETAIL)."
  (let ((record (and (eq (first subject) :record) (second subject))))
    (cond
      ((null record) (values (not (equal req "docstring")) "no docstring"))
      ((equal req "docstring") (values t nil))
      ((equal req "contract")
       (let ((c (contract-of record)))
         (values (>= (length c) 20) (format nil "opening paragraph is ~D chars" (length c)))))
      ((equal req "citation")
       (values (plusp (length (record-citations record))) "no §-citation"))
      ((and (consp req) (equal (car req) "citation"))
       (values (some (lambda (c) (eq (getf c :spec) (cdr req))) (record-citations record))
               (format nil "no citation of ~A" (cdr req))))
      ((equal req "parameters")
       (let ((missing (set-difference (record-lambda-list record) (record-parameters record) :test #'string-equal)))
         (values (null missing) (and missing (format nil "parameters not mentioned: ~{~A~^, ~}" missing)))))
      ((equal req "refs-resolve")
       (let ((bad (remove-if (lambda (d) (getf d :resolved)) (record-definitions record))))
         (values (null bad) (and bad (format nil "unresolved: ~{~A~^, ~}" (mapcar (lambda (d) (getf d :token)) bad))))))
      ((equal req "measured") (values (plusp (length (record-measured record))) "no Measured <date>"))
      ((equal req "link") (values (plusp (length (record-links record))) "no [[link]]"))
      (t (values t (format nil "unknown requirement ~A" req))))))

(defun subject-label (subject)
  "SUBJECT as one line for a report: file:line and name for a record, file kind name for an undocumented definer, package:name for one the tree does not define."  (ecase (first subject)
    (:record (let ((r (second subject))) (format nil "~A:~A ~A" (record-file r) (record-line r) (record-name r))))
    (:undocumented (destructuring-bind (file kind name) (rest subject) (format nil "~A ~A ~A" file kind name)))
    (:unknown (destructuring-bind (pkg name) (rest subject) (format nil "~A:~A (not defined)" pkg name)))))

(defun map-gaps (map &optional (records (index)))
  "Every unmet (subject requirement detail) over MAP's entries and RECORDS, plus
   :unknown subjects as gaps of their own kind."
  (let ((gaps nil))
    (dolist (entry (getf map :entries) (nreverse gaps))
      (dolist (subject (expand-entry entry records))
        (if (eq (first subject) :unknown)
            (push (list subject "defined" "the map names a definition the tree does not have") gaps)
            (dolist (req (getf entry :requires))
              (multiple-value-bind (met detail) (requirement-met-p req subject)
                (unless met (push (list subject req detail) gaps)))))))))

(defun map-problems (map)
  "Things wrong with the MAP ITSELF: unknown requirement names, bullets
   that reference nothing, no entries at all."
  (let ((problems nil))
    (when (null (getf map :entries)) (push "no entries" problems))
    (dolist (e (getf map :entries))
      (dolist (r (getf e :requires))
        (unless (or (consp r) (member r +requirements+ :test #'string=))
          (push (format nil "line ~D: unknown requirement `~A`" (getf e :line) r) problems))))
    (dolist (u (getf map :unparsed))
      (push (format nil "line ~D: bullet references nothing: ~A" (car u) (cdr u)) problems))
    (nreverse problems)))

(defun map-report (map &optional (stream *standard-output*) (records (index)))
  "Print MAP's headline — entries, subjects, gaps, ceiling — its problems, a count per requirement, then every gap, to STREAM, over RECORDS. Returns the gap count."  (let ((gaps (map-gaps map records))
        (subjects (loop for e in (getf map :entries) sum (length (expand-entry e records)))))
    (format stream "~&;; map ~A — ~A: ~D entries, ~D subjects, ~D gaps, ceiling ~D~%"
            (getf map :file) (getf map :title) (length (getf map :entries)) subjects (length gaps) (getf map :ceiling))
    (dolist (p (map-problems map)) (format stream ";;   PROBLEM ~A~%" p))
    (let ((by-req (make-hash-table :test 'equal)))
      (dolist (g gaps) (incf (gethash (let ((r (second g))) (if (consp r) (format nil "~A:~A" (car r) (cdr r)) r)) by-req 0)))
      (maphash (lambda (k v) (format stream ";;   ~A: ~D~%" k v)) by-req))
    (dolist (g gaps)
      (format stream "~&   ~A — ~A~@[ (~A)~]~%" (subject-label (first g))
              (let ((r (second g))) (if (consp r) (format nil "~A:~A" (car r) (cdr r)) r)) (third g)))
    (length gaps)))

;;; -------------------------------------------------------------------
;;; Scaffolding
;;; -------------------------------------------------------------------

(defun skeleton-docstring (kind name form)
  "The docstring a scaffold writes for the definer KIND NAME with source FORM: name, a TODO contract, and every
   parameter named so the `parameters` slot is met from the start."
  (let ((params (form-lambda-list form)))
    (format nil "~A — TODO: the contract in one sentence.~@[~%~%   Takes ~{~A~^, ~}.~]~%~%   TODO: cite the section this implements, and say what it refuses."
            (string-downcase name)
            (and (member kind '("defun" "defmacro" "defmethod" "deftype") :test #'string=) params))))

(defun map-scaffold (map &key write (records (index)))
  "For every `docstring` gap in MAP (over RECORDS) whose definer the writer can reach, the
   skeleton it would insert: ((file kind name text) ...). With WRITE,
   inserts each through INSERT-DOCSTRING and returns what was written."
  (let ((out nil))
    (dolist (g (map-gaps map records) (nreverse out))
      (when (and (equal (second g) "docstring") (eq (first (first g)) :undocumented))
        (destructuring-bind (file kind name) (rest (first g))
          (let ((form (third (find name (file-definers file) :key #'second :test #'equal))))
            (when form
              (let ((text (skeleton-docstring kind name form)))
                (when write (insert-docstring file kind name text))
                (push (list file kind name text) out)))))))))
