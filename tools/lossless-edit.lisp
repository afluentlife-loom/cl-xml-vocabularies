;;;; tools/lossless-edit.lisp — the structure editors' checks over the
;;;; LOSSLESS code DOM (docs/backlog/code-dom-lossless.xhtml, "the edit
;;;; half"; narrative 2026-10-09-code-dom-editing).
;;;;
;;;; NESTING (proposal b, 2026-10-09). The editors refused an edit only when
;;;; its result did not READ, and a balanced edit that MOVES a delimiter
;;;; reads: lisp-patch-form accepted moving `(incf pos)' out of a `loop'
;;;; into the enclosing `let' — an infinite loop only the compiler or the
;;;; tests caught. NESTING-CHANGES compares the before and after trees of the
;;;; edited form: the leaves (tokens, strings, characters) are aligned by
;;;; their text, in order (a longest common subsequence), and an aligned
;;;; leaf is an EXISTING node; its ANCESTOR CHAIN is its enclosing lists,
;;;; each named by the first existing leaf it holds (a list holding none is
;;;; new or gone, and not a link). A chain that differs is a nesting change.
;;;; A leaf the alignment does not pair — a renamed symbol, an edited string,
;;;; an inserted or deleted subform — is a new or a gone node, never a moved
;;;; one, so text edits pass. STRUCTURE-CHECK, registered as ai-interact-mcp's
;;;; *STRUCTURE-CHECK*, reports the change in XPath terms over the lossless
;;;; code DOM ("call[@name='INCF'] moved from .../loop to .../let/body"); the
;;;; editor refuses unless the caller passes allow-restructure.
;;;;
;;;; test/lossless-edit-tests.lisp.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "CL-XML-VOCABULARIES/CODE-DOM")
    (asdf:load-system "cl-xml-vocabularies/code-dom"))
  (unless (find-package "FORM-ADDRESS")
    (asdf:load-system "cl-xml-vocabularies/form-address")))

(defpackage #:lossless-edit
  (:use #:cl)
  (:local-nicknames (#:cd #:cl-xml-vocabularies/code-dom)
                    (#:sp #:cl-xml-vocabularies/source-parse))
  (:export #:nesting-changes #:describe-nesting-changes #:structure-check
           #:text-dom
           ;; edits as span operations on the lossless DOM (CD3)
           #:raw-span #:owned-start #:locate #:edit-text #:edit-file
           #:editor-node-edit))

(in-package #:lossless-edit)

;;; ---------------------------------------------------------------------------
;;; Leaves and their chains, from the lexical parse

(defun %leaves (text)
  "TEXT's leaves in order, each (LEAF-TEXT START CHAIN): a token, string,
   character or other childless node of TEXT's lexical parse (comments
   excluded), and CHAIN the start offsets of its enclosing lists and
   vectors, outermost first. A prefix (' #' ` , #+) is transparent: its
   marker is no leaf and no list."
  (let ((out '()))
    (labels ((walk (n chain)
               (case (sp:node-kind n)
                 ((:comment :block-comment) nil)
                 ((:list :vector)
                  (let ((chain (append chain (list (sp:node-start n)))))
                    (dolist (c (sp:node-children n)) (walk c chain))))
                 (t (if (sp:node-children n)
                        (dolist (c (sp:node-children n)) (walk c chain))
                        (push (list (subseq text (sp:node-start n) (sp:node-end n))
                                    (sp:node-start n) chain)
                              out))))))
      (dolist (f (sp:source-forms (sp:parse-source text))) (walk f '())))
    (coerce (nreverse out) 'vector)))

(defparameter +max-aligned-cells+ 4000000
  "The largest LCS table %ALIGN builds (rows x columns of the changed
   middle): 4M fixnums, 32 MB. A patch's middle is a few leaves.")

(defun %align (a b)
  "The pairs (I . J) of an order-preserving alignment of leaf vectors A
   and B by leaf text: the common prefix and suffix, and a longest common
   subsequence of what lies between."
  (let* ((n (length a)) (m (length b))
         (pre (loop for i from 0 below (min n m)
                    while (string= (first (aref a i)) (first (aref b i))) count t))
         (suf (loop for k from 0 below (- (min n m) pre)
                    while (string= (first (aref a (- n 1 k))) (first (aref b (- m 1 k))))
                    count t))
         (a1 pre) (a2 (- n suf)) (b1 pre) (b2 (- m suf))
         (pairs (loop for i from 0 below pre collect (cons i i))))
    ;; a patch changes one region; a middle this large is a rewrite, and
    ;; its table would not fit: say so rather than pass it unchecked
    (when (> (* (1+ (- a2 a1)) (1+ (- b2 b1))) +max-aligned-cells+)
      (error "the edited region is too large to align (~D x ~D leaves); nesting not compared"
             (- a2 a1) (- b2 b1)))
    ;; LCS over the middle: L[i][j] the length for a[i..a2) and b[j..b2)
    (let* ((rows (1+ (- a2 a1))) (cols (1+ (- b2 b1)))
           (l (make-array (list rows cols) :element-type 'fixnum :initial-element 0)))
      (loop for i from (1- rows) downto 0
            do (loop for j from (1- cols) downto 0
                     do (setf (aref l i j)
                              (cond ((or (= i (1- rows)) (= j (1- cols))) 0)
                                    ((string= (first (aref a (+ a1 i))) (first (aref b (+ b1 j))))
                                     (1+ (aref l (1+ i) (1+ j))))
                                    (t (max (aref l (1+ i) j) (aref l i (1+ j))))))))
      (loop with i = 0 and j = 0
            while (and (< i (1- rows)) (< j (1- cols)))
            do (cond ((string= (first (aref a (+ a1 i))) (first (aref b (+ b1 j))))
                      (push (cons (+ a1 i) (+ b1 j)) pairs) (incf i) (incf j))
                     ((>= (aref l (1+ i) j) (aref l i (1+ j))) (incf i))
                     (t (incf j)))))
    (setf pairs (nreverse pairs))
    (append pairs (loop for k from 0 below suf collect (cons (+ a2 k) (+ b2 k))))))

(defun %list-names (leaves index-of)
  "Each list's NAME, list start -> the alignment index of the first
   existing leaf it holds (INDEX-OF maps a leaf start to its index, or
   NIL), in one pass over LEAVES. A list that holds none has no name."
  (let ((names (make-hash-table)))
    (loop for (nil s chain) across leaves
          for k = (gethash s index-of)
          when k do (dolist (start chain)
                      (unless (gethash start names) (setf (gethash start names) k))))
    names))

(defun %named-chain (names chain)
  "CHAIN (list starts) as the NAMES of its lists (%LIST-NAMES); a list with
   no name — one that holds no existing leaf, so new or gone — drops out."
  (loop for start in chain
        for name = (gethash start names)
        when name collect name))

(defun nesting-changes (before after)
  "The existing leaves whose ancestor chain differs between BEFORE and
   AFTER, two texts of one form: a list of (LEAF-TEXT BEFORE-START
   AFTER-START BEFORE-CHAIN AFTER-CHAIN), the chains as list start offsets
   in each text, outermost first. NIL when the edit keeps every existing
   node where it was — a text edit, an insertion, a deletion."
  (let* ((a (%leaves before)) (b (%leaves after))
         (pairs (%align a b))
         (ia (make-hash-table)) (ib (make-hash-table)))
    (loop for (i . j) in pairs for k from 0
          do (setf (gethash (second (aref a i)) ia) k
                   (gethash (second (aref b j)) ib) k))
    (loop with na = (%list-names a ia) and nb = (%list-names b ib)
          for (i . j) in pairs
          for la = (aref a i) and lb = (aref b j)
          unless (equal (%named-chain na (third la)) (%named-chain nb (third lb)))
            collect (list (first la) (second la) (second lb) (third la) (third lb)))))

;;; ---------------------------------------------------------------------------
;;; The report, in XPath terms over the lossless code DOM

(defun text-dom (text)
  "TEXT's lossless code DOM: the FILE element CD:TEXT-TO-DOM builds over it."
  (cd:text-to-dom text))

(defun %element-at (node pos)
  "The innermost element under NODE whose span holds character POS."
  (dolist (c (cd:node-children node) node)
    (let ((s (cd::node-span-start c)) (e (cd::node-span-end c)))
      (when (and s e (<= s pos) (< pos e))
        (return (%element-at c pos))))))

(defun %step (n)
  (let ((name (cdr (assoc "name" (cd:node-attributes-alist n) :test #'string=))))
    (if name (format nil "~A[@name='~A']" (cd:node-tag n) name) (cd:node-tag n))))

(defun %path (n)
  "N's ancestors, from the top-level form down to N's parent, as XPath
   steps; \"file\" when N is itself top-level."
  (let ((steps '()))
    (loop for p = (cd:node-parent n) then (cd:node-parent p)
          while (and p (cd:node-parent p) (not (string= (cd:node-tag p) "file")))
          do (push (%step p) steps))
    (if steps (format nil "~{~A~^/~}" steps) "file")))

(defun %moved-unit (change all-moved)
  "The start of the outermost list enclosing CHANGE's leaf every leaf of
   which moved (ALL-MOVED: list start -> T), else the leaf's own start —
   what the report names as moved."
  (or (find-if (lambda (s) (gethash s all-moved)) (fourth change))
      (second change)))

(defun describe-nesting-changes (before after &optional (changes (nesting-changes before after)))
  "CHANGES as lines in XPath terms over each text's lossless code DOM, one
   per moved unit: \"call[@name='INCF'] moved from defun[@name='SCAN']/body/let/body/loop
   to defun[@name='SCAN']/body/let/body\"."
  (when changes
    (let* ((dom-a (text-dom before)) (dom-b (text-dom after))
           (moved-starts (make-hash-table)) (all-moved (make-hash-table)) (seen '()))
      (dolist (c changes) (setf (gethash (second c) moved-starts) t))
      ;; a list moved whole when every leaf inside it moved
      (dolist (leaf (coerce (%leaves before) 'list))
        (dolist (s (third leaf))
          (multiple-value-bind (v present) (gethash s all-moved)
            (declare (ignore v))
            (setf (gethash s all-moved)
                  (and (or (not present) (gethash s all-moved))
                       (gethash (second leaf) moved-starts) t)))))
      (loop for c in changes
            for unit = (%moved-unit c all-moved)
            unless (member unit seen)
              collect (progn
                        (push unit seen)
                        (let* ((ea (%element-at dom-a unit))
                               ;; in AFTER: the leaf's counterpart, climbed as many
                               ;; lists as the unit stands above the leaf in BEFORE
                               (up (let ((p (position unit (fourth c))))
                                     (if p (- (length (fourth c)) p) 0)))
                               (eb (%element-at dom-b (if (zerop up)
                                                          (third c)
                                                          (or (nth (- (length (fifth c)) up) (fifth c))
                                                              (third c))))))
                          (format nil "~A moved from ~A to ~A"
                                  (%step ea) (%path ea) (%path eb))))))))

(defun structure-check (file before after)
  "ai-interact-mcp's *STRUCTURE-CHECK* protocol: NIL when the edit of one
   form of FILE from BEFORE to AFTER keeps every existing node's ancestor
   chain, else the report — DESCRIBE-NESTING-CHANGES, one line each."
  (declare (ignore file))
  (let ((lines (handler-case (describe-nesting-changes before after)
                 ;; uncompared is reported, so it refuses unless allowed
                 (error (e) (list (princ-to-string e))))))
    (and lines (format nil "~{~A~^~%~}" lines))))

(defun raw-span (text node)
  "NODE's own tokens in TEXT, its file: CD:NODE-RAW-SPAN (splice.lisp owns
   the span rules)."
  (declare (ignore text))
  (cd:node-raw-span node))

(defun owned-start (text file-node element)
  "Where the comments top-level ELEMENT owns begin in TEXT, its file:
   CD:NODE-OWNED-START (splice.lisp owns the rule)."
  (declare (ignore text file-node))
  (cd:node-owned-start element))

(defun locate (text &key form form-type form-name node)
  "(values TARGET TOP FILE-NODE) in TEXT's lossless code DOM. TOP is the
   top-level element (a #+/#- arm whole) named by FORM — a revision-URI
   pointer, function(pkg::f), or an XPath over the file — or by FORM-TYPE +
   FORM-NAME (FORM-ADDRESS's names; `[N]' picks one of several). TARGET is
   the one element NODE, an XPath evaluated with TOP as context, selects, or
   TOP itself. A sub-form is addressed RELATIVE to its top-level form's
   identity, not by position (docs/backlog/code-dom-lossless.xhtml,
   2026-10-09: an identity survives edits elsewhere; a position does not)."
  (let* ((fnode (text-dom text))
         (tops (cond
                 ((and form (form-address:pointer-parts form))
                  (let ((start (form-address::%pointer-form-start text (form-address:pointer-parts form))))
                    (unless start (error "pointer ~S identifies nothing" form))
                    (remove-if-not (lambda (e) (and (<= (cd::node-span-start e) start)
                                                    (< start (cd::node-span-end e))))
                                   (cd:node-children fnode))))
                 (form (form-address:xpath-forms fnode form))
                 ((and form-type form-name)
                  (multiple-value-bind (matches base index) (form-address:name-matches fnode form-type form-name)
                    (declare (ignore base))
                    (let ((tops (remove-duplicates
                                 (mapcar (lambda (n) (form-address::%top-level-node n fnode)) matches))))
                      (cond ((null index) tops)
                            ((< index (length tops)) (list (nth index tops)))
                            (t (error "Index [~D] out of range: ~D form~:P named ~A" index (length tops) form-name))))))
                 (t (error "name the form: a pointer or XPath (FORM), or FORM-TYPE + FORM-NAME"))))
         (top (cond ((null tops) (error "no form ~A" (or form (format nil "~A ~A" form-type form-name))))
                    ((rest tops) (error "~D forms are named ~A; narrow it (an index [N], a lambda list)"
                                        (length tops) (or form form-name)))
                    (t (first tops))))
         (target (if (null node)
                     top
                     (let* ((r (cd:code-query top node))
                            (hits (remove-if-not (lambda (x) (typep x 'cd:code-node))
                                                 (if (listp r) r (list r)))))
                       (case (length hits)
                         (0 (error "node ~S selects no element in the form" node))
                         (1 (first hits))
                         (t (error "node ~S selects ~D elements in the form; narrow it to one"
                                   node (length hits))))))))
    (values target top fnode)))

(defun %damage (text)
  "How damaged TEXT's lexical parse is: the error and unfinished nodes in it,
   plus one when the parse had to resynchronise."
  (let ((src (sp:parse-source text)) (n 0))
    (labels ((walk (node)
               (when (or (eq (sp:node-kind node) :error) (sp:node-incomplete-p node)) (incf n))
               (mapc #'walk (sp:node-children node))))
      (mapc #'walk (sp:source-forms src)))
    (+ n (if (sp:source-recovered-p src) 1 0))))

(defun edit-text (text operation &key form form-type form-name node content old-text new-text
                                     allow-restructure)
  "TEXT with one edit made as a tree operation on its lossless code DOM:
   (values NEW REPORT FROM TO CHECK-BEFORE CHECK-AFTER), NEW being TEXT with
   ONLY [FROM, TO) replaced
   — the rest is TEXT's own characters, never a reprint (proposal (a),
   docs/backlog/code-dom-lossless.xhtml). The target is LOCATE's: a top-level
   form by FORM or FORM-TYPE + FORM-NAME, and a NODE inside it by XPath.
   OPERATION is :REPLACE (the target's tokens become CONTENT), :REPLACE-IN
   (OLD-TEXT, exactly once inside the target and the comments it owns,
   becomes NEW-TEXT), :INSERT-BEFORE, :INSERT-AFTER (CONTENT) or :DELETE.

   Refused, nothing returned: an edit that leaves the text more damaged
   than it found it (an unbalanced delimiter, an unfinished string); and a
   :REPLACE or :REPLACE-IN that changes the nesting of existing code
   (STRUCTURE-CHECK) unless ALLOW-RESTRUCTURE — REPORT then names the moves."
  (multiple-value-bind (target top fnode) (locate text :form form :form-type form-type
                                                       :form-name form-name :node node)
    (let* ((top-p (eq target top))
           (ts (owned-start text fnode top))
           (te (nth-value 1 (raw-span text top))))
      (progn
        (multiple-value-bind (from to new)
            (if (eq operation :replace-in)
                (let* ((s (if top-p ts (cd::node-span-start target)))
                       (e (if top-p te (cd::node-span-end target)))
                       (hit (search old-text text :start2 s :end2 e)))
                  (unless hit (error "old text not found in the target: ~S" old-text))
                  (when (search old-text text :start2 (1+ hit) :end2 e)
                    (error "old text occurs more than once in the target: ~S" old-text))
                  (values hit (+ hit (length old-text)) new-text))
                (cd:span-splice operation target content))
          (let* ((result (concatenate 'string (subseq text 0 from) new (subseq text to)))
                 (delta (- (length result) (length text)))
                 (report nil))
            (when (> (%damage result) (%damage text))
              (error "REFUSED, nothing written: the edit leaves the text damaged — an ~
                      unbalanced delimiter or an unfinished string or comment"))
            (when (member operation '(:replace :replace-in))
              (setf report (structure-check nil (subseq text ts te) (subseq result ts (+ te delta))))
              (when (and report (not allow-restructure))
                (error "REFUSED, nothing written: the edit changes the NESTING of existing ~
                        code —~%~A~%If the restructure is deliberate, pass allow-restructure."
                       report)))
            (values result report from to
                    ;; what a reader must accept for the edit to stand: the
                    ;; top-level form before and after, or for a new top-level
                    ;; form just the content (EDITOR-NODE-EDIT reads them)
                    (cond ((and top-p (member operation '(:insert-before :insert-after))) nil)
                          ((and top-p (eq operation :delete)) nil)
                          (t (subseq text ts te)))
                    (cond ((and top-p (member operation '(:insert-before :insert-after))) content)
                          ((and top-p (eq operation :delete)) nil)
                          (t (subseq result ts (max ts (+ te delta))))))))))))

(defun edit-file (file operation &rest keys &key dry-run &allow-other-keys)
  "EDIT-TEXT on FILE's text (UTF-8), written back unless DRY-RUN or nothing
   changed: (values SUMMARY NEW-TEXT CHANGED-P). SUMMARY names the span
   replaced, as lines and characters, and any allowed restructure — what
   ai-interact-mcp's *NODE-EDITOR* protocol returns to its caller."
  (let ((text (uiop:read-file-string file :external-format :utf-8)))
    (multiple-value-bind (new report from to)
        (apply #'edit-text text operation
               (loop for (k v) on keys by #'cddr unless (eq k :dry-run) collect k and collect v))
      (let ((changed (string/= new text))
            (line (1+ (count #\Newline text :end from))))
        (when (and changed (not dry-run))
          (with-open-file (o file :direction :output :if-exists :supersede :external-format :utf-8)
            (write-string new o)))
        (values (format nil "~(~A~) in ~A: ~A — characters ~D-~D (from line ~D) replaced by ~D; ~
                             every other character is the file's own~@[~%RESTRUCTURE (allowed by allow-restructure):~%~A~]"
                        operation (file-namestring file)
                        (cond ((not changed) "no change")
                              (dry-run "would change (dry run, nothing written)")
                              (t "applied"))
                        from to line (- (length new) (- (length text) (- to from)))
                        report)
                new changed)))))

(defun editor-node-edit (file operation &rest keys)
  "ai-interact-mcp's *NODE-EDITOR* protocol: EDIT-TEXT on FILE's text,
   nothing written — (values NEW-TEXT SUMMARY CHECK-BEFORE CHECK-AFTER), the
   last two what the editors' reader must still accept (their every-arm
   read check), the editors writing NEW-TEXT through their own managed-file
   and post-edit protocols. OPERATION a keyword of EDIT-TEXT; KEYS its
   addressing and content keys."
  (let ((text (uiop:read-file-string file :external-format :utf-8)))
    (multiple-value-bind (new report from to before after) (apply #'edit-text text operation keys)
      (values new
              (format nil "~(~A~) of ~A: characters ~D-~D (from line ~D) became ~D; every other ~
                           character is the file's own~@[~%RESTRUCTURE (allowed by allow-restructure):~%~A~]"
                      operation (or (getf keys :node) "the form") from to
                      (1+ (count #\Newline text :end from))
                      (- (length new) (- (length text) (- to from)))
                      report)
              before after))))

;; ... and as its *NODE-EDITOR*: an edit addressed to a form's sub-form
(let ((s (and (find-package "AI-INTERACT-MCP")
              (find-symbol "*NODE-EDITOR*" "AI-INTERACT-MCP"))))
  (when s (setf (symbol-value s) 'editor-node-edit)))

;;; ---------------------------------------------------------------------------
;;; Register with ai-interact-mcp's structure editors when they are present.

(let ((s (and (find-package "AI-INTERACT-MCP")
              (find-symbol "*STRUCTURE-CHECK*" "AI-INTERACT-MCP"))))
  (when s (setf (symbol-value s) 'structure-check)))
