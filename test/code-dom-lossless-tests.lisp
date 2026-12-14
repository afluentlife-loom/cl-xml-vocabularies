;;;; code-dom-lossless-tests.lisp — PLAY ORACLE (play/cdom-lossless,
;;;; 2026-10-05) for docs/backlog/code-dom-lossless.xhtml. Written before
;;;; the weave was trusted; each cell has a known-bad mutant that must turn
;;;; it red (RUN-FALSIFICATION).
;;;;
;;;; CELLS
;;;;   L0 floor   the scan found >= *FLOOR* files (an empty scan cannot pass)
;;;;   L1 bytes   text+comment nodes in document order, UTF-8 encoded, are
;;;;              the file's octets.          L1x: the same through the
;;;;              engine's string(/), under XDM and under variant (c).
;;;;   L2 local   every element with its own parse node: its text parses to
;;;;              ONE form whose text is that node's; every symbol / string
;;;;              atom: its text parses to a token / string matching @name /
;;;;              @value. (L1 alone is one-sided: one text node holding the
;;;;              whole file satisfies it.)
;;;;   L3 kinds   no text node holds a comment; every comment node is one
;;;;              whole comment.
;;;;   L4 clgrep  A: every comment node is on a line clgrep reports, inside
;;;;              the top-level form clgrep names. B: every clgrep line that
;;;;              begins with ; or #| has a comment node, unless the DOM puts
;;;;              the line inside a string literal (listed, not hidden).
;;;;   L5 owner   leading comment -> the innermost element holding the next
;;;;              token; same-line trailing -> the one holding the previous;
;;;;              detached (blank line before the next token) -> the one
;;;;              holding both.

(defpackage #:code-dom-lossless-tests
  (:use #:cl)
  (:local-nicknames (#:cd #:cl-xml-vocabularies/code-dom)
                    (#:sp #:cl-xml-vocabularies/source-parse)
                    (#:nav #:cl-xml-vocabularies/dom)))

(in-package #:code-dom-lossless-tests)

(defparameter *floor* 300
  "src/ held 312 .lisp files on play/cdom-builder 7ddec3a3.")

(defvar *root* (asdf:system-source-directory :cl-xml-vocabularies)
  "The checkout under test — what ASDF resolved, not the process's working directory.")

(defun src-files (&optional (root *root*))
  (directory (merge-pathnames "src/**/*.lisp" root)))

(defun file-octets (p)
  (with-open-file (s p :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
      (read-sequence v s) v)))

(defun file-text (p) (sp:source-text (sp:parse-file p)))

(defun line-of (starts pos)
  "1-based line of character POS."
  (let ((lo 0) (hi (1- (length starts))))
    (loop while (< lo hi)
          do (let ((mid (ceiling (+ lo hi) 2)))
               (if (<= (aref starts mid) pos) (setf lo mid) (setf hi (1- mid)))))
    (1+ lo)))

(defun line-starts (text)
  (coerce (cons 0 (loop for i below (length text) when (char= (char text i) #\Newline) collect (1+ i)))
          'vector))

;;; ---- offsets of every node, from the DOM alone

(defun kids (n) (nav:child-nodes n))
(defun trivia-p (n) (typep n 'cd::code-trivia))

(defun node-offsets (doc)
  "EQ table node -> (start . end), by accumulating the lengths of the text
   and comment nodes NAV:CHILD-NODES reaches — the XDM view, never the
   builder's spans."
  (let ((table (make-hash-table :test 'eq)) (pos 0))
    (labels ((walk (n)
               (let ((start pos))
                 (if (trivia-p n)
                     (incf pos (length (nav:string-value n)))
                     (mapc #'walk (kids n)))
                 (setf (gethash n table) (cons start pos)))))
      (walk doc))
    table))

(defun reachable-text (doc)
  (with-output-to-string (s)
    (labels ((walk (n) (if (trivia-p n) (write-string (nav:string-value n) s) (mapc #'walk (kids n)))))
      (walk doc))))

(defun elements-under (n)
  (let ((out '()))
    (labels ((walk (x)
               (unless (trivia-p x)
                 (push x out) (mapc #'walk (kids x)))))
      (walk n))
    (nreverse out)))

(defun comments-under (n)
  (let ((out '()))
    (labels ((walk (x)
               (typecase x
                 (cd::code-comment (push x out))
                 (cd::code-text)
                 (t (mapc #'walk (kids x))))))
      (walk n))
    (nreverse out)))

(defun texts-under (n)
  (let ((out '()))
    (labels ((walk (x)
               (typecase x
                 (cd::code-text (push x out))
                 (cd::code-comment)
                 (t (mapc #'walk (kids x))))))
      (walk n))
    (nreverse out)))

(defun innermost-containing (doc offsets pos)
  (let ((best doc))
    (labels ((walk (n)
               (dolist (c (kids n))
                 (unless (trivia-p c)
                   (let ((o (gethash c offsets)))
                     (when (and o (<= (car o) pos) (< pos (cdr o)))
                       (setf best c) (walk c)))))))
      (walk doc))
    best))

(defun significant (pns)
  (remove-if (lambda (p) (member (sp:node-kind p) '(:comment :block-comment))) pns))

;;; ---- one file

(defstruct cell (pass 0) (fail 0) (examples '()) (excepted '()))

(defvar *clgrep* nil
  "True while RUN-ORACLE has clgrep (ai-interact-mcp's copy of cl-mcp's,
   outside this repository): the L4A/L4B cells are its comparison, and
   without it they are SKIPPED — never noted, so they can neither pass nor
   fail. L4C (a raw line regex) runs
   either way.")

(defparameter +clgrep-cells+
  '(:l4a-on-a-clgrep-line :l4a-same-top-level-form :l4b-clgrep-comment-line-has-node))

(defun note (cells key ok &optional example)
  (when (and (not *clgrep*) (member key +clgrep-cells+))
    (return-from note nil))
  (let ((c (or (gethash key cells) (setf (gethash key cells) (make-cell)))))
    (if ok
        (incf (cell-pass c))
        (progn (incf (cell-fail c))
               (when (and example (< (length (cell-examples c)) 4)) (push example (cell-examples c)))))))

(defun except (cells key example)
  (when (and (not *clgrep*) (member key +clgrep-cells+))
    (return-from except nil))
  (let ((c (or (gethash key cells) (setf (gethash key cells) (make-cell)))))
    (push example (cell-excepted c))))

(defun check-file (path cells hits &key engine-string)
  (let* ((text (file-text path))
         (starts (line-starts text))
         (name (enough-namestring path *root*))
         (doc (handler-bind ((warning #'muffle-warning)) (cd:file-document path)))
         (file (nav:document-element doc))
         (offsets (node-offsets doc))
         (src (reachable-text doc)))
    ;; L1
    (note cells :l1-bytes (equalp (sb-ext:string-to-octets src :external-format :utf-8) (file-octets path))
          (list name (length src) (length text)))
    (note cells :l1-source-text (equal (cd:source-text doc) text) name)
    (when engine-string
      (let ((s (cd:code-query doc "string-join(//(text()|comment()), '')")))
        (note cells :l1-xpath (and (stringp s) (string= s text)) (list name (if (stringp s) (length s) s)))))
    ;; P1 identity: one node per gap, whoever asks
    (dolist (e (elements-under doc))
      (let ((a (kids e)) (b (kids e)))
        (note cells :p1-identity (and (= (length a) (length b)) (every #'eq a b)) (list name (cd:node-tag e)))))
    ;; L2
    (dolist (e (elements-under file))
      (let ((pn (cd::node-pn e))
            (etext (let ((o (gethash e offsets))) (subseq src (car o) (cdr o)))))
        (when (and pn (not (eq e file)))
          (let ((forms (significant (sp:source-forms (sp:parse-source etext))))
                (want (subseq text (sp:node-start pn) (sp:node-end pn))))
            (note cells :l2-element
                  (and (= 1 (length forms))
                       (string= want (subseq etext (sp:node-start (first forms)) (sp:node-end (first forms)))))
                  (list name (cd:node-tag e) (subseq want 0 (min 40 (length want)))))))
        (when (and (typep e 'cd:code-atom) (null pn)
                   ;; an origin-less symbol is NIL (or a tail the reader
                   ;; splices, 'b's QUOTE): its text must say so. Until
                   ;; 2026-10-06 a lexical MARKER leaked as a symbol here
                   ;; ((k . ,x) -> UNQUOTE) and was exempted; it is no
                   ;; longer, so a leak fails this cell
                   (member (cd:node-tag e) '("string" "docstring" "symbol") :test #'string=))
          (let* ((forms (significant (sp:source-forms (sp:parse-source etext))))
                 (f (first forms))
                 (attrs (cd:node-attributes-alist e)))
            (note cells :l2-atom
                  (and (= 1 (length forms))
                       (if (string= (cd:node-tag e) "symbol")
                           (or (equal (sp:node-name f) (cdr (assoc "name" attrs :test #'string=)))
                               (and (eq (sp:node-kind f) :list) (null (sp:node-children f))))
                           (equal (sp:node-text f) (cdr (assoc "value" attrs :test #'string=)))))
                  (list name (cd:node-tag e) etext))))
        ;; numbers and characters (2026-10-06): this cell checked symbols
        ;; and strings only, and (max 0 x)'s 0 holding the head token
        ;; `max' passed every cell — a number's text must read as its value
        (when (and (typep e 'cd:code-atom) (null pn)
                   (member (cd:node-tag e) '("integer" "float" "ratio" "number" "character") :test #'string=))
          (let* ((forms (significant (sp:source-forms (sp:parse-source etext))))
                 (f (first forms))
                 (value (cdr (assoc "value" (cd:node-attributes-alist e) :test #'string=))))
            (note cells :l2-number-or-character
                  (and (= 1 (length forms))
                       (if (string= (cd:node-tag e) "character")
                           (eq (sp:node-kind f) :char)
                           (let ((v (let ((*read-eval* nil) (*read-base* 10))
                                      (ignore-errors (read-from-string (subseq etext (sp:node-start f) (sp:node-end f)))))))
                             (and (numberp v) (equal (princ-to-string v) value)))))
                  (list name (cd:node-tag e) etext :value value))))))
    ;; L3
    (dolist (tn (texts-under file))
      (let ((pns (sp:source-forms (sp:parse-source (cd::text-content tn)))))
        (note cells :l3-text-has-no-comment
              (notany (lambda (p) (member (sp:node-kind p) '(:comment :block-comment))) pns)
              (list name (cd::text-content tn)))))
    (dolist (c (comments-under file))
      (let ((pns (sp:source-forms (sp:parse-source (cd::text-content c)))))
        (note cells :l3-comment-is-one-comment
              (and (= 1 (length pns)) (member (sp:node-kind (first pns)) '(:comment :block-comment))
                   (= (sp:node-start (first pns)) 0))
              (list name (cd::text-content c)))))
    ;; L4 A
    (let ((by-line (make-hash-table)))
      (dolist (h hits) (setf (gethash (cdr (assoc :line h)) by-line) h))
      (dolist (c (comments-under file))
        (let* ((o (car (gethash c offsets)))
               (line (line-of starts o))
               (h (gethash line by-line))
               (top (loop for x = c then (cd:node-parent x)
                          while (and x (cd:node-parent x) (not (eq (cd:node-parent x) file)))
                          finally (return (and x (not (eq x c)) (eq (cd:node-parent x) file) x))))
               (top-line (and top (cd::node-pn top) (line-of starts (sp:node-start (cd::node-pn top)))))
               (clgrep-form-line (and h (cdr (assoc :form-type h)) (cdr (assoc :form-start-line h)))))
          (if (and (null h) (plusp (length (cd::text-content c)))
                   (notany (lambda (top) (let ((pn (cd::node-pn top)))
                                           (and pn (<= (sp:node-start pn) o) (< o (sp:node-end pn)))))
                           (remove-if #'trivia-p (kids file))))
              ;; clgrep reports no line outside a top-level form: its blind spot
              (except cells :l4a-on-a-clgrep-line (list name line))
              (note cells :l4a-on-a-clgrep-line (and h (plusp (length (cd::text-content c))))
                    (list name line (cd::text-content c))))
          (when (and h clgrep-form-line (<= clgrep-form-line line))
            ;; clgrep says the comment is inside form F: the DOM's top-level owner is F
            ;; A top-level form under a `#+' / `#-' guard on its own line:
            ;; the DOM's top-level node is the GUARDED form and starts at
            ;; the guard, clgrep names the definer and starts at its
            ;; line. Same form, two starts — the DOM's must come first
            ;; and both must precede the comment (src/dom/byte-scan.lisp,
            ;; 2026-10-10, the first such file under src/).
            (note cells :l4a-same-top-level-form
                  (and top-line
                       (if (let ((s (sp:node-start (cd::node-pn top))))
                             (and (< (1+ s) (length text))
                                  (char= (char text s) #\#)
                                  (member (char text (1+ s)) '(#\+ #\-))))
                           (<= top-line clgrep-form-line line)
                           (eql top-line clgrep-form-line)))
                  (list name line :clgrep clgrep-form-line :dom top-line))))))
    ;; L4 B
    (let ((comment-lines (make-hash-table))
          (strings (remove-if-not (lambda (e) (and (typep e 'cd:code-atom)
                                                   (member (cd:node-tag e) '("string" "docstring") :test #'string=)))
                                  (elements-under file))))
      (dolist (c (comments-under file))
        (let ((o (gethash c offsets)))
          (loop for l from (line-of starts (car o)) to (line-of starts (max (car o) (1- (cdr o))))
                do (setf (gethash l comment-lines) t))))
      (dolist (h hits)
        (let ((line (cdr (assoc :line h))) (m (cdr (assoc :match h))))
          (when (cl-ppcre:scan "^\\s*(;|#\\|)" m)
            (cond ((gethash line comment-lines) (note cells :l4b-clgrep-comment-line-has-node t))
                  ((some (lambda (s) (let ((o (gethash s offsets)))
                                       (and o (< (line-of starts (car o)) line (1+ (line-of starts (max (car o) (1- (cdr o)))))))))
                         strings)
                   (except cells :l4b-clgrep-comment-line-has-node (list name line m)))
                  (t (note cells :l4b-clgrep-comment-line-has-node nil (list name line m))))))))
    ;; L4 C — raw line regex, the instrument for clgrep's blind spot
    (let ((comment-lines (make-hash-table))
          (strings (remove-if-not (lambda (e) (and (typep e 'cd:code-atom)
                                                   (member (cd:node-tag e) '("string" "docstring") :test #'string=)))
                                  (elements-under file))))
      (dolist (c (comments-under file))
        (let ((o (gethash c offsets)))
          (loop for l from (line-of starts (car o)) to (line-of starts (max (car o) (1- (cdr o))))
                do (setf (gethash l comment-lines) t))))
      (loop for ls across starts for line from 1
            for le = (or (position #\Newline text :start ls) (length text))
            for m = (subseq text ls le)
            when (cl-ppcre:scan "^\\s*(;|#\\|)" m)
              do (cond ((gethash line comment-lines) (note cells :l4c-raw-comment-line-has-node t))
                       ((some (lambda (s) (let ((o (gethash s offsets)))
                                            (and o (< (line-of starts (car o)) line (1+ (line-of starts (max (car o) (1- (cdr o)))))))))
                              strings)
                        (except cells :l4c-raw-comment-line-has-node (list name line m)))
                       (t (note cells :l4c-raw-comment-line-has-node nil (list name line m))))))
    ;; L5
    (let* ((ws '(#\Space #\Tab #\Newline #\Return #\Page))
           (cranges (mapcar (lambda (c) (gethash c offsets)) (comments-under file))))
      (flet ((trivia-p (i) (or (member (char src i) ws)
                               (some (lambda (r) (and (<= (car r) i) (< i (cdr r)))) cranges))))
        (dolist (c (comments-under file))
          (let* ((o (gethash c offsets))
                 (p (loop for i downfrom (1- (car o)) to 0 unless (trivia-p i) return i))
                 (n (loop for i from (cdr o) below (length src) unless (trivia-p i) return i))
                 (same-line (and p (not (find #\Newline src :start p :end (car o)))))
                 (blank (and n (cl-ppcre:scan "\\n[ \\t\\r]*\\n" (remove-comments src (cdr o) n cranges))))
                 ;; a ;;;; comment is about the FILE (the Lisp convention,
                 ;; and tools/citation-document.lisp's PLACEMENT): never a
                 ;; definition's leading comment (2026-10-06)
                 (file4 (cl-ppcre:scan "^;;;;(?!;)" (nav:string-value c)))
                 (expect (cond (same-line (innermost-containing doc offsets p))
                               ((and n (not blank) (not file4)) (innermost-containing doc offsets n))
                               (t (common-ancestor (and p (innermost-containing doc offsets p))
                                                   (and n (innermost-containing doc offsets n))
                                                   file))))
                 (actual (cd:node-parent c)))
            (note cells (cond (same-line :l5-trailing) ((and n (not blank) (not file4)) :l5-leading) (t :l5-detached))
                  (eq actual expect)
                  (list name (line-of starts (car o)) :expected (and expect (cd:node-tag expect))
                        :actual (and actual (cd:node-tag actual))))))))
    (values)))

(defun remove-comments (src from to cranges)
  "SRC[FROM,TO) with comment characters blanked to x, so a blank line
   inside a comment does not count as a blank line."
  (let ((s (subseq src from to)))
    (dolist (r cranges s)
      (loop for i from (max from (car r)) below (min to (cdr r))
            do (setf (char s (- i from)) #\x)))))

(defun common-ancestor (a b file)
  (cond ((or (null a) (null b)) file)
        (t (let ((as (loop for x = a then (cd:node-parent x) while x collect x)))
             (loop for y = b then (cd:node-parent y) while y
                   when (member y as) return y
                   finally (return file))))))

;;; ---- the run

(defun clgrep-package ()
  "clgrep's package — ai-interact-mcp's copy of cl-mcp's (a cl-mcp already
   in the image is the fallback), loading the copy's one file when ASDF
   finds ai-interact-mcp; NIL when this host has none (a remote gate's
   shipped closure need not). The FILE, not the system: loading the server
   would make the editors present to the suites that follow in the gate."
  (or (find-package "AI-INTERACT-MCP/CL-MCP/UTILS/CLGREP")
      (find-package "CL-MCP/SRC/UTILS/CLGREP")
      (ignore-errors
       (asdf:load-system "cl-ppcre" :verbose nil)
       (load (merge-pathnames "src/cl-mcp/utils/clgrep.lisp"
                              (asdf:system-source-directory "ai-interact-mcp")))
       (find-package "AI-INTERACT-MCP/CL-MCP/UTILS/CLGREP"))))

(defun clgrep-hits ()
  "(values LOOKUP AVAILABLE-P): LOOKUP maps a file to clgrep's ; and #| lines."
  (let ((pkg (clgrep-package)) (table (make-hash-table :test 'equal)))
    (when pkg
      (dolist (h (funcall (find-symbol "SEMANTIC-GREP" pkg) (merge-pathnames "src/" *root*)
                          ";|#\\|" :include-form nil))
        (push h (gethash (namestring (truename (cdr (assoc :file h)))) table))))
    (values (lambda (p) (gethash (namestring (truename p)) table)) (and pkg t))))

(defun run-oracle (&key (files (src-files)) mutant (lossless t) engine-string (floor *floor*))
  (multiple-value-bind (hits available) (clgrep-hits)
    (setf *clgrep* available)
    (let ((cells (make-hash-table)) (errors '())
          (cd::*lossless* lossless) (cd::*projection-mutant* mutant))
      (note cells :l0-floor (>= (length files) floor) (list (length files) :floor floor))
      (dolist (f files)
        (handler-case (check-file f cells (funcall hits f) :engine-string engine-string)
          (error (e) (push (list (enough-namestring f *root*) (princ-to-string e)) errors))))
      (when errors (note cells :check-errors nil (first errors))
        (setf (cell-fail (gethash :check-errors cells)) (length errors)))
      cells)))

(defun report (cells &optional (stream t) label)
  (format stream "~&=== ~a~%" (or label ""))
  (let ((keys (sort (loop for k being the hash-keys of cells collect k) #'string< :key #'symbol-name)))
    (dolist (k keys)
      (let ((c (gethash k cells)))
        (format stream "  ~30a pass ~7d  fail ~6d~@[  excepted ~d~]~%" k (cell-pass c) (cell-fail c)
                (and (cell-excepted c) (length (cell-excepted c))))
        (dolist (x (reverse (cell-examples c))) (format stream "      e.g. ~s~%" x))))))

(defun red-cells (cells)
  (loop for k being the hash-keys of cells using (hash-value c)
        when (plusp (cell-fail c)) collect k))

;;; ---- P3: an edit must not leave the projection claiming the old text

(defun check-stale (path cells)
  "Replace one call in PATH's tree. Afterwards the reachable text must NOT
   be the file's text — under the :NO-STALE mutant it still is: the old
   call's characters reappear in the gap the replacement left, and the
   tree says the file was never edited."
  (let* ((text (file-text path))
         (doc (handler-bind ((warning #'muffle-warning)) (cd:file-document path)))
         (victim (let ((r (cd:code-query doc "(//defun/body/call)[1]"))) (if (listp r) (first r) r))))
    (note cells :p3-victim-found (and victim t) path)
    (when victim
      (cd:code-replace victim '(cdom-lossless-edited 1))
      (note cells :p3-edit-goes-stale (string/= (reachable-text doc) text)
            (list (enough-namestring path *root*) :reachable-text-still-equals-file))
      (note cells :p3-source-text-refuses (null (cd:source-text doc))
            (list (enough-namestring path *root*) :source-text-after-edit)))))

;;; ---- the gate's suite (tools/verify-everything.lisp)

(defparameter +cells+
  '(:l0-floor :l1-bytes :l1-source-text :l1-xpath :l2-atom :l2-number-or-character :l2-element
    :l3-comment-is-one-comment :l3-text-has-no-comment
    :l4a-on-a-clgrep-line :l4a-same-top-level-form :l4b-clgrep-comment-line-has-node
    :l4c-raw-comment-line-has-node :l5-detached :l5-leading :l5-trailing
    :p1-identity :p3-victim-found :p3-edit-goes-stale :p3-source-text-refuses)
  "Every cell the oracle must answer, LISTED: a cell that goes missing (a
   renamed key, a branch that stops running) fails, it does not vanish.")

(defparameter +falsifications+
  '((:fresh-gaps :p1-identity) (:whole-file :l2-element) (:no-stale :p3-edit-goes-stale)
    (:no-ownership :l5-leading) (:unprojected :l1-bytes) (:empty-scan :l0-floor))
  "Each known-bad projection and the cell it must turn red.")

(defun alignable-texts (text)
  "The source text of each parse node CD::ALIGNABLE-CHILDREN answers for
   TEXT's first form: the direct cell of internal record of 2026-12-08 (decision of 2026-12-08). On SBCL
   2.6.11 the LOOP it was written with lost a dotted tail (internal record of 2026-12-08's REPORT)."
  (let ((pn (first (sp:source-forms (sp:parse-source text)))))
    (mapcar (lambda (c) (subseq text (sp:node-start c) (sp:node-end c)))
            (cd::alignable-children pn))))

(defun run ()
  "One check per cell over all of src/ — green means passes > 0 and no
   failure, so an empty cell is a failure — then one per falsification.
   Returns (:pass :fail :skip :failures)."
  (let ((pass 0) (skip 0) (failures '())
        (piece (merge-pathnames "src/dom/piece.lisp" *root*))
        (few (list (merge-pathnames "src/dom/piece.lisp" *root*)
                   (merge-pathnames "src/code-dom/builder.lisp" *root*))))
    (flet ((check (name ok detail) (if ok (incf pass) (push (list name detail) failures))))
      (let ((cells (run-oracle :engine-string t)))
        (check-stale piece cells)
        (dolist (k +cells+)
          (if (and (member k +clgrep-cells+) (not *clgrep*))
              (progn (incf skip)
                     (format t "~&  [code-dom-lossless SKIP] ~(~a~): clgrep (ai-interact-mcp) is not loadable here~%" k))
              (let ((c (gethash k cells)))
                (check (format nil "~(~a~) over src/" k)
                       (and c (plusp (cell-pass c)) (zerop (cell-fail c)))
                       (if c (list :pass (cell-pass c) :fail (cell-fail c) :e.g. (cell-examples c)) :absent)))))
        (let ((errs (gethash :check-errors cells)))
          (check "no file errored" (null errs) (and errs (cell-examples errs)))))
      (let ((got (alignable-texts "(:a . (b \"x\" :c \"y\"))")))
        (check "alignable-children splices the dotted tail of (:a . (b \"x\" :c \"y\"))"
               (equal got '(":a" "b" "\"x\"" ":c" "\"y\"")) (list :got got)))
      (dolist (m +falsifications+)
        (destructuring-bind (mutant cell) m
          (let ((c (case mutant
                     (:unprojected (run-oracle :files few :floor 1 :lossless nil))
                     (:empty-scan (run-oracle :files '()))
                     (t (let ((c (run-oracle :files few :floor 1 :mutant mutant :engine-string t)))
                          (let ((cd::*projection-mutant* mutant)) (check-stale piece c))
                          c)))))
            (check (format nil "mutant ~(~a~) turns ~(~a~) red" mutant cell)
                   (member cell (red-cells c)) (list :red (red-cells c)))))))
    (list :pass pass :fail (length failures) :skip skip :failures (nreverse failures))))
