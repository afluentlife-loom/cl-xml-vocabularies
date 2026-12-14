;;;; tools/citation-document.lisp — one source file's spec citations as an
;;;; XML document, every citation INSIDE the definition that holds it.
;;;;
;;;; WHY (narrative citation-graph-on-edit-2026-10). The citation graph was
;;;; a batch rebuild into committed files, inspected at the gate for
;;;; staleness. The aim is a graph built on demand from the source, with the
;;;; source's GRAPHABILITY checked as a schema property — RELAX NG for the
;;;; shape, Schematron for the cross-references. This is the document those
;;;; schemas read: one per file, so a change to one file changes one
;;;; document and two branches touching different files never collide.
;;;;
;;;; HOW. The citations are exactly spec-cohesion's EXTRACT-FROM-FILE edges
;;;; — the recognisers are not duplicated, and PARITY below holds the two
;;;; to the same set. What this adds is WHERE each one sits, by containment
;;;; in the non-interning parse (cl-xml-vocabularies/source-parse) rather
;;;; than by "the last defun line above": the carrier (docstring, comment,
;;;; string) and the definition, named by its revision-URI pointer
;;;; (rev-uri:form-pointers — function(p::f), method(…), form(n)), so a
;;;; site's identity is the one a rev: URI already uses.
;;;;
;;;; A citation outside every definition is FILE-LEVEL, placed as
;;;;   header    in the comments before the file's first form
;;;;   detached  in a top-level comment separated from the next form
;;;; A top-level comment that runs into a definition with no blank line is
;;;; that definition's, carrier comment-above.

(defpackage #:citation-document
  (:use #:cl)
  (:local-nicknames (#:sp #:cl-xml-vocabularies/source-parse)
                    (#:sc #:cl-xml-vocabularies/spec-cohesion))
  (:export #:file-citations #:citation-document #:write-citation-document
           #:parity))

(in-package #:citation-document)

;;; ── where each edge sits on its line ───────────────────────────────

(defun finder-family (kind)
  (ecase kind
    ((:spec-section :doc-section) :section)
    (:spec-fragment :fragment)
    (:grammar-anchor :grammar)
    (:test-id :test-id)))

(defun family-columns (family line &optional prev-line)
  "The start column of each match FAMILY's finder makes in LINE, in the
order EXTRACT-FROM-FILE emits their edges. PREV-LINE is the line above:
an appendix number is read only where a spec is named for it, which may
be there (SECTION-CITATION-REFS, internal record of 2026-11-10)."
  (ecase family
    (:section (mapcar #'first (sc::section-citation-refs prev-line line)))
    (:fragment (mapcar (lambda (m) (getf m :start)) (sc:find-fragment-refs line)))
    (:grammar (mapcar #'first (sc::find-grammar-anchors line)))
    (:test-id (mapcar #'first (sc::find-test-id-refs line)))))

(defun edge-columns (edges lines)
  "An alist edge → column. Edges of one line and finder family are zipped,
in emission order, with that finder's matches on the line."
  (let ((groups (make-hash-table :test 'equal))
        (out '()))
    (dolist (e edges)
      (push e (gethash (cons (sc:edge-line e) (finder-family (sc:edge-kind e))) groups)))
    (maphash (lambda (key es)
               (let ((columns (family-columns (cdr key) (aref lines (1- (car key)))
                                              (and (> (car key) 1) (aref lines (- (car key) 2))))))
                 (unless (= (length columns) (length es))
                   (error "~D edges but ~D matches at line ~D (~A)"
                          (length es) (length columns) (car key) (cdr key)))
                 (loop for e in (reverse es) for c in columns
                       do (push (cons e c) out))))
             groups)
    out))

;;; ── what holds a position ──────────────────────────────────────────

(defun innermost (nodes position)
  "The chain of nodes containing POSITION, outermost first."
  (let ((n (find-if (lambda (n) (and (<= (sp:node-start n) position)
                                     (< position (sp:node-end n))))
                    nodes)))
    (when n (cons n (innermost (sp:node-children n) position)))))

(defparameter +documented-definers+
  ;; head → index of the docstring among the form's children (head = 0)
  '(("DEFUN" . 3) ("DEFMACRO" . 3) ("DEFGENERIC" . nil) ("DEFVAR" . 3)
    ("DEFPARAMETER" . 3) ("DEFCONSTANT" . 3) ("DEFTYPE" . 3)
    ("DEFINE-CONDITION" . nil) ("DEFCLASS" . nil) ("DEFPACKAGE" . nil)
    ("DEFMETHOD" . :method) ("DEFSTRUCT" . 2)))

(defun code-children (node)
  (remove-if (lambda (c) (member (sp:node-kind c) '(:comment :block-comment)))
             (sp:node-children node)))

(defun docstring-p (string-node chain)
  "Is STRING-NODE, the last of CHAIN, its definition's documentation?"
  (let* ((parent (car (last chain 2)))
         (kids (and parent (code-children parent)))
         (head (and kids (eq (sp:node-kind (first kids)) :token) (sp:node-name (first kids))))
         (rule (assoc head +documented-definers+ :test #'equal))
         (index (position string-node kids)))
    (cond
      ;; (:documentation "…") inside defclass / defgeneric / defpackage …
      ((and kids (eq (sp:node-kind (first kids)) :token)
            (eq (sp:node-package (first kids)) :keyword)
            (string= (sp:node-name (first kids)) "DOCUMENTATION"))
       t)
      ((null rule) nil)
      ;; a function's lone string body is its VALUE, not documentation;
      ;; a variable's documentation is always its last part
      ((integerp (cdr rule))
       (and (eql index (cdr rule))
            (or (not (member head '("DEFUN" "DEFMACRO") :test #'string=))
                (< index (1- (length kids))))))
      ((eq (cdr rule) :method)
       ;; after the name, the qualifiers and the lambda list
       (let ((ll (position-if (lambda (k) (eq (sp:node-kind k) :list)) kids :start 2)))
         (and ll (eql index (1+ ll)) (< index (1- (length kids))))))
      (t nil))))

(defun carrier (chain)
  (let ((leaf (car (last chain))))
    (case (sp:node-kind leaf)
      ((:comment :block-comment) "comment")
      (:string (if (docstring-p leaf chain) "docstring" "string"))
      (t (string-downcase (symbol-name (sp:node-kind leaf)))))))

(defun defined-name (source node)
  "The defined name of top-level NODE as WRITTEN in the source — `foo',
`fn:|string|', `(setf foo)'; for (defstruct (point …)) the struct's name.
NIL when the second part of the form is neither a symbol nor a list."
  (let ((name (second (code-children node))))
    (when name
      (case (sp:node-kind name)
        (:token (sp:node-source-text source name))
        (:list
         (let ((head (first (code-children name))))
           (cond ((and head (eq (sp:node-kind head) :token)
                       (string= (sp:node-name head) "SETF"))
                  (sp:node-source-text source name))
                 ((and head (eq (sp:node-kind head) :token))
                  (sp:node-source-text source head)))))
        (t nil)))))

(defun blank-line-between-p (text from to)
  "Is there an empty line in TEXT[FROM, TO)?"
  (loop for i from from below to
        thereis (and (char= (char text i) #\Newline)
                     (let ((j (position-if-not (lambda (c) (member c '(#\Space #\Tab)))
                                               text :start (1+ i) :end to)))
                       (and j (char= (char text j) #\Newline))))))

(defun comment-semicolons (node)
  "How many semicolons open top-level comment NODE (0 for a block comment)."
  (if (eq (sp:node-kind node) :comment)
      (or (position #\; (sp:node-text node) :test-not #'char=)
          (length (sp:node-text node)))
      0))

(defun code-forms (source)
  (remove-if (lambda (n) (member (sp:node-kind n) '(:comment :block-comment)))
             (sp:source-forms source)))

(defun next-code (source node)
  (find-if (lambda (n) (> (sp:node-start n) (sp:node-start node))) (code-forms source)))

(defun section-heading-p (source node)
  "A top-level ;;; comment that does NOT run into the form after it — a
blank line between — and has a form after it: it heads a section."
  (let ((next (next-code source node)))
    (and (eq (sp:node-kind node) :comment)
         (= 3 (comment-semicolons node))
         next
         (blank-line-between-p (sp:source-text source) (sp:node-end node) (sp:node-start next)))))

(defun section-members (source first)
  "The definitions of the section whose first form is FIRST: FIRST and the
forms after it, up to the first form of the next section."
  (let* ((boundaries (loop for n in (sp:source-forms source)
                           when (section-heading-p source n)
                             collect (next-code source n)))
         (code (code-forms source))
         (from (position first code)))
    (loop for n in (nthcdr from code)
          for i from 0
          until (and (plusp i) (member n boundaries))
          collect n)))

(defun placement (source top)
  "Where top-level comment TOP's citations belong, by the Lisp comment
convention (;;;; the file, ;;; a section of top-level forms, ;; and ; code):
  (values :above NEXT)    it runs into the definition NEXT
  :file                   a ;;;; comment: about the whole file
  (values :section FIRST) a ;;; heading set off by a blank line: about the
                          section whose first definition is FIRST
  :header / :detached     none of these — before the first form, or not
Measured 2026-10-02: of 351 citations outside every definition, 165 sat in
;;;; headers and 179 in ;;; section headings — scope the convention
already states, and the attachment rule did not model."
  (let ((next (next-code source top)))
    (cond ((= 4 (comment-semicolons top)) :file)
          ((and next (not (blank-line-between-p (sp:source-text source)
                                                (sp:node-end top) (sp:node-start next))))
           (values :above next))
          ((section-heading-p source top) (values :section next))
          ((or (null (code-forms source))
               (< (sp:node-start top) (sp:node-start (first (code-forms source)))))
           :header)
          (t :detached))))

;;; ── the per-file record ────────────────────────────────────────────

(defstruct site
  pointer head name node cites
  ;; :definition (one form), :section (a ;;; heading's forms, POINTER being
  ;; the first's, MEMBERS every member's), or :file (a ;;;; comment)
  (scope :definition) members)

(defun single-declared (cites)
  "The one specification CITES declare between them, or NIL (none, or several)."
  (let ((specs (remove-duplicates (remove nil (mapcar (lambda (c) (getf c :declared-spec)) cites)))))
    (and specs (null (rest specs)) (first specs))))

(defun tabled-p (key)
  "Does spec-cohesion hold a section table for KEY? (Its §1 is listed.)"
  (and key (sc::section-entry "§1" key) t))

(defun attribute (cite scope-spec scope-kind file-specs path)
  "CITE with :ATTRIBUTION — on what grounds its specification is believed —
and, when that is a scope's declaration, :INHERITED-SPEC. In order:
  declared   the citation names its specification
  document   it names a project document
  section /  the ;;; heading over it, else the ;;;; file comment, declares
  file       exactly one specification — SCOPE-SPEC — and that spec's section
             table, if it has one, holds the cited section
  verified   the directory's spec has a table holding the section, and no
             other specification the file declares holds it
  path       only the directory says so
  none       nothing does
Measured 2026-10-02 over the 1,510 directory-guessed § citations: 740 held
by the directory's spec alone, 748 by it and another the file cites; the
rest by no table at all. A scope's declaration and a table's evidence are
different claims from the author's own, so each is recorded as what it is."
  (let ((ref (getf cite :spec-id))
        (kind (getf cite :kind)))
    (flet ((with (attribution &optional inherited)
             (list* :attribution attribution
                    (if inherited (list* :inherited-spec inherited cite) cite))))
      (cond
        ((getf cite :declared-spec) (with "declared"))
        ((getf cite :document) (with "document"))
        ((not (member kind '(:spec-section :grammar-anchor)))
         (with (if (sc:edge-spec-key cite) "path" "none")))
        ;; SCOPE-SPEC may be a list of (spec . kind), nearest first: a
        ;; section's spec its table contradicts falls through to the file's
        ((let ((hit (find-if (lambda (sk)
                               (and (car sk)
                                    (or (eq kind :grammar-anchor)
                                        (not (tabled-p (car sk)))
                                        (sc::section-entry ref (car sk)))))
                             (if (listp scope-spec) scope-spec (list (cons scope-spec scope-kind))))))
           (when hit (return-from attribute (with (cdr hit) (car hit))))))
        ((and (eq kind :spec-section) (tabled-p path) (sc::section-entry ref path)
              (notany (lambda (k) (and (not (eq k path)) (sc::section-entry ref k))) file-specs))
         (with "verified"))
        (path (with "path"))
        (t (with "none"))))))

(defun file-citations (path rel)
  "(values SITES FILE-LEVEL SOURCE): every definition of PATH that holds a
citation, with its citations, and the citations outside every definition.
Each citation is a plist: the edge's keys plus :column :carrier and, at
file level, :placement."
  (let* ((source (sp:parse-file path))
         (text (sp:source-text source))
         (lines (coerce (uiop:split-string text :separator '(#\Newline)) 'vector))
         (starts (let ((v (make-array (length lines))) (p 0))
                   (loop for i from 0 below (length lines)
                         do (setf (aref v i) p) (incf p (1+ (length (aref lines i)))))
                   v))
         (edges (sc::extract-from-file path rel))
         (columns (edge-columns edges lines))
         (pointers (let ((h (make-hash-table)))
                     (loop for f in (rev-uri::scan-forms text)
                           for p in (rev-uri:form-pointers text)
                           do (setf (gethash (getf f :start) h) (list p (getf f :head))))
                     h))
         ;; named definitions inside a top-level eval-when, by start: a
         ;; citation inside one belongs to IT, not to the eval-when
         (nested (let ((h (make-hash-table)))
                   (dolist (f (rev-uri::scan-definitions text) h)
                     (when (getf f :nested)
                       (setf (gethash (getf f :start) h)
                             (list (rev-uri::%record-pointer f) (getf f :head)))))))
         (sites (make-hash-table))
         (sections (make-hash-table))
         (file-site nil)
         (file-level '()))
    (labels ((pointer-of (node)
               (destructuring-bind (&optional pointer head)
                   (or (gethash (sp:node-start node) pointers) (gethash (sp:node-start node) nested))
                 (unless pointer
                   (error "~A: no rev-uri pointer for the form at line ~D"
                          rel (sp:node-line source node)))
                 (values pointer head)))
             (site-for (node)
               (or (gethash node sites)
                   (multiple-value-bind (pointer head) (pointer-of node)
                     (setf (gethash node sites)
                           (make-site :pointer pointer :head head :node node
                                      :name (defined-name source node))))))
             (section-for (first)
               (or (gethash first sections)
                   (let ((members (section-members source first)))
                     (setf (gethash first sections)
                           (make-site :scope :section :node first :pointer (pointer-of first)
                                      :members (mapcar #'pointer-of members)
                                      :name (format nil "~D" (length members)))))))
             (file-site ()
               (or file-site (setf file-site (make-site :scope :file)))))
      (dolist (e edges)
        (let* ((column (cdr (assoc e columns :test #'eq)))
               (position (+ (aref starts (1- (sc:edge-line e))) column))
               (chain (innermost (sp:source-forms source) position))
               (top (first chain))
               (cite (append (list :column column :carrier (carrier chain)) e)))
          (cond
            ((null top) (error "~A:~D: a citation outside every node" rel (sc:edge-line e)))
            ((not (member (sp:node-kind top) '(:comment :block-comment)))
             (push cite (site-cites
                         (site-for (or (find-if (lambda (n) (gethash (sp:node-start n) nested))
                                                (rest chain))
                                       top)))))
            (t
             (multiple-value-bind (where next) (placement source top)
               (case where
                 (:above (push (list* :column column :carrier "comment-above" e)
                               (site-cites (site-for next))))
                 (:file (push cite (site-cites (file-site))))
                 (:section (push cite (site-cites (section-for next))))
                 (t (push (list* :placement where cite) file-level)))))))))
    (let ((list '()))
      (maphash (lambda (k v) (declare (ignore k)) (push v list)) sites)
      (maphash (lambda (k v) (declare (ignore k)) (push v list)) sections)
      ;; a section sorts just before the definition it starts with
      (setf list (stable-sort list #'< :key (lambda (s) (- (* 2 (sp:node-start (site-node s)))
                                                          (if (eq (site-scope s) :section) 1 0)))))
      (when file-site (push file-site list))
      (dolist (s list) (setf (site-cites s) (reverse (site-cites s))))
      (setf file-level (reverse file-level))
      ;; ATTRIBUTION: each citation's grounds, from the scopes around it
      (let* ((all (append file-level (loop for s in list append (site-cites s))))
             (file-specs (remove-duplicates (remove nil (mapcar (lambda (c) (getf c :declared-spec)) all))))
             (path (sc:file-path-spec rel))
             (file-spec (and file-site (single-declared (site-cites file-site))))
             (section-of (make-hash-table :test 'equal)))
        (dolist (s list)
          (when (eq (site-scope s) :section)
            (dolist (m (site-members s)) (setf (gethash m section-of) s))))
        (flet ((scopes-of (s)
                 ;; the scopes declaring exactly one spec, nearest first
                 (let* ((sec (case (site-scope s)
                               (:section s)
                               (:definition (gethash (site-pointer s) section-of))))
                        (sec-spec (and sec (single-declared (site-cites sec)))))
                   (remove nil (list (and sec-spec (cons sec-spec "section"))
                                     (and file-spec (cons file-spec "file")))))))
          (dolist (s list)
            (let ((scopes (scopes-of s)))
              (setf (site-cites s)
                    (mapcar (lambda (c) (attribute c scopes nil file-specs path)) (site-cites s)))))
          (setf file-level
                (mapcar (lambda (c) (attribute c (and file-spec (list (cons file-spec "file")))
                                               nil file-specs path))
                        file-level))))
      (values list file-level source))))

;;; ── as XML ─────────────────────────────────────────────────────────

(defparameter +namespace+ "urn:cl-xml-vocabularies:citations")

(defun xml-escape (s)
  (with-output-to-string (o)
    (loop for c across (princ-to-string s)
          do (case c (#\& (write-string "&amp;" o)) (#\< (write-string "&lt;" o))
                     (#\> (write-string "&gt;" o)) (#\" (write-string "&quot;" o))
                     (t (write-char c o))))))

(defun attr (stream name value)
  (when value
    (format stream " ~A=\"~A\"" name
            (xml-escape (if (keywordp value) (string-downcase (symbol-name value)) value)))))

(defun write-cite (cite stream)
  (format stream "~&    <cite")
  (attr stream "kind" (getf cite :kind))
  (attr stream "ref" (getf cite :spec-id))
  ;; the spec the graph believes (SC:EDGE-SPEC-KEY) and on what grounds:
  ;; declared by the citation, a project DOCUMENT, or guessed from the
  ;; file's PATH — the last is what a "declared, not inferred" rule asks
  (let ((spec (sc:edge-spec-key cite)))
    (attr stream "spec" spec)
    (attr stream "attribution"
          (or (getf cite :attribution)      ; see ATTRIBUTE
              (cond ((getf cite :document) "document")
                    ((getf cite :declared-spec) "declared")
                    (spec "path")
                    (t "none")))))
  (attr stream "declared-spec" (getf cite :declared-spec))
  (attr stream "document" (getf cite :document))
  (attr stream "section" (getf cite :section))
  (attr stream "role" (getf cite :role))
  (attr stream "title" (getf cite :title))
  ;; the revision a spec:KEY@REV#FRAGMENT citation names (internal record of 2026-10-31)
  (attr stream "revision" (getf cite :revision))
  (attr stream "slug" (getf cite :slug))
  (attr stream "carrier" (getf cite :carrier))
  (attr stream "placement" (getf cite :placement))
  ;; the reading package (the file's in-package), which resolves the name
  (attr stream "package" (getf cite :package))
  (attr stream "line" (getf cite :line))
  (attr stream "column" (getf cite :column))
  (format stream "/>"))

(defun write-citation-document (path rel stream &key (pointer #'identity))
  "PATH's citation document: the file's own citations (a ;;;; comment), the
citations outside every scope, then each section (a ;;; heading and its
definitions) and definition holding citations, in file order. POINTER maps
each site's pointer as written to the one put in the document — identity
by default; the complete reltable passes REV-URI:CANONICAL-POINTER, so a
nickname-written definition gets a pointer RESOLVE accepts."
  ;; a file the extractor skips says so (citations.rnc `skipped'), rather
  ;; than reading as one that cites nothing
  (when (sc::skip-directory-p rel)
    (format stream "<citations xmlns=\"~A\"" +namespace+)
    (attr stream "file" rel)
    (attr stream "skipped" "meta-tooling")
    (attr stream "reason" "spec-cohesion +skip-directories+: the citation machinery uses §-references in its own prose as EXAMPLES of citations")
    (format stream "/>~%")
    (return-from write-citation-document nil))
  (multiple-value-bind (sites file-level source) (file-citations path rel)
    (format stream "<citations xmlns=\"~A\"" +namespace+)
    (attr stream "file" rel)
    (format stream ">")
    (let ((file-scope (find :file sites :key #'site-scope)))
      (when file-scope
        (format stream "~&  <file-scope>")
        (dolist (c (site-cites file-scope)) (write-cite c stream))
        (format stream "~&  </file-scope>")))
    (when file-level
      (format stream "~&  <file-level>")
      (dolist (c file-level) (write-cite c stream))
      (format stream "~&  </file-level>"))
    (dolist (s (remove :file sites :key #'site-scope))
      (ecase (site-scope s)
        (:section
         (let ((last (car (last (section-members source (site-node s))))))
           (format stream "~&  <section")
           (attr stream "first" (funcall pointer (site-pointer s)))
           (attr stream "line" (sp:node-line source (site-node s)))
           (attr stream "end-line" (sp:node-end-line source last))
           (format stream ">")
           (dolist (m (site-members s))
             (format stream "~&    <member")
             (attr stream "pointer" (funcall pointer m))
             (format stream "/>"))
           (dolist (c (site-cites s)) (write-cite c stream))
           (format stream "~&  </section>")))
        (:definition
         (format stream "~&  <site")
         (attr stream "pointer" (funcall pointer (site-pointer s)))
         (attr stream "head" (site-head s))
         (attr stream "name" (site-name s))
         (attr stream "line" (sp:node-line source (site-node s)))
         (attr stream "end-line" (sp:node-end-line source (site-node s)))
         (format stream ">")
         (dolist (c (site-cites s)) (write-cite c stream))
         (format stream "~&  </site>"))))
    (format stream "~&</citations>~%")))

(defun citation-document (path rel &key (pointer #'identity))
  (with-output-to-string (s) (write-citation-document path rel s :pointer pointer)))

;;; ── parity with the extractor ──────────────────────────────────────

(defun same-definition-p (line-function pointer)
  "Does the line heuristic's LINE-FUNCTION (as written: fn:|x|, foo) name
the definition POINTER (function(p::x), method(p::foo …))? By local name.
A form(HEAD NAME) pointer's name is the part after its head — so the
macro DEFINE-SPEC-RULE is not the (define-spec-rule :x …) it defines."
  (and line-function
       (let* ((local (string-downcase (subseq line-function
                                              (1+ (or (position #\: line-function :from-end t) -1)))))
              (inner (string-downcase (subseq pointer (1+ (position #\( pointer)))))
              (inner (if (eql 0 (search "form(" pointer))
                         (subseq inner (1+ (or (position #\Space inner) (1- (length inner)))))
                         inner))
              (from (let ((p (search "::" inner))) (if p (+ p 2) 0)))
              (to (or (position-if (lambda (c) (member c '(#\Space #\)))) inner :start from)
                      (length inner))))
         (string= local (string-left-trim ":" (subseq inner from to))))))

(defun parity (&key (root (sc::project-root)))
  "Every edge of BUILD-INDEX's files lands in exactly one cite of its file's
document. Returns (values files edges disagreements by-carrier
line-function-differs): the last counts sites where the line heuristic's
function (the last defun line above) is not the containing definition."
  (let ((files 0) (edges 0) (bad '()) (carriers (make-hash-table :test 'equal))
        (differs 0))
    (dolist (pair (sc::walk-source-files))
      (destructuring-bind (abs . rel) pair
        (handler-case
            (multiple-value-bind (sites file-level) (file-citations abs rel)
              (let ((expected (length (sc::extract-from-file abs rel)))
                    (got (+ (length file-level)
                            (reduce #'+ sites :key (lambda (s) (length (site-cites s)))))))
                (incf files) (incf edges got)
                (unless (= expected got) (push (list rel :expected expected :got got) bad))
                (dolist (c file-level)
                  (incf (gethash (format nil "file-level/~(~A~)" (getf c :placement)) carriers 0)))
                (dolist (s sites)
                  (dolist (c (site-cites s))
                    (incf (gethash (getf c :carrier) carriers 0))
                    (unless (same-definition-p (getf c :function) (site-pointer s))
                      (incf differs))))))
          (error (e) (push (list rel (princ-to-string e)) bad)))))
    (values files edges (nreverse bad)
            (sort (loop for k being the hash-keys of carriers using (hash-value v)
                        collect (cons k v))
                  #'> :key #'cdr)
            differs)))
