;;;; writer.lisp — update a docstring IN THE SOURCE, escaping owned here.
;;;;
;;;; WHY NOT THE CODE DOM'S OWN EDITOR. `serialize-file` copies unmodified
;;;; top-level forms verbatim and PPRINTS the modified ones — so changing
;;;; one docstring would reprint the whole defun, dropping every comment
;;;; inside it and every line break the author chose. A docstring edit
;;;; must move one string literal and nothing else.
;;;;
;;;; SO THE LITERAL IS LOCATED IN THE TEXT. A docstring's source form is
;;;; deterministic — `"` + text with `\` and `"` escaped + `"` — so the
;;;; span is found by searching for exactly that, starting from the
;;;; definition's header. The replacement is the new text escaped the
;;;; same way. Nothing outside the span changes, which is asserted.
;;;;
;;;; AND THEN THE FILE IS RE-READ. The reader is the only judge of
;;;; whether a literal says what was meant: two unescaped-quote incidents
;;;; in one arc (citation-target-ratchet-2026-09) passed a paren/string
;;;; balance check because the quotes PAIRED. After every write the form
;;;; is read back through the code DOM and its docstring compared with
;;;; the text that was asked for; on any mismatch the original bytes are
;;;; restored and an error names the file.

(in-package #:cl-xml-vocabularies/docrecord)

(define-condition docstring-write-error (error)
  ((file :initarg :file :reader docstring-write-error-file)
   (reason :initarg :reason :reader docstring-write-error-reason))
  (:documentation "Signalled by UPDATE-DOCSTRING and INSERT-DOCSTRING when a write is refused or its re-read differs; the FILE and the REASON are readable, and the file has been left as it was.")
  (:report (lambda (c s)
             (format s "docstring write refused for ~A: ~A"
                     (docstring-write-error-file c) (docstring-write-error-reason c)))))

(defun docstring-literal (text)
  "TEXT as the reader will accept it: a double-quoted literal with `\\`
   and `\"` escaped, and NOTHING else touched — line breaks, section
   signs, backticks and non-ASCII pass through, because that is what the
   reader does with them."
  (with-output-to-string (s)
    (write-char #\" s)
    (loop for c across text
          do (when (or (char= c #\\) (char= c #\")) (write-char #\\ s))
             (write-char c s))
    (write-char #\" s)))

(defun read-file-text (path)
  "The whole of PATH as one UTF-8 string."
  (with-open-file (s path :external-format :utf-8)
    (let ((str (make-string (file-length s))))
      (subseq str 0 (read-sequence str s)))))

(defun write-file-text (path text)
  "Replace PATH's contents with TEXT, UTF-8."
  (with-open-file (s path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string text s)))

(defun locate-docstring-span (text kind name docstring)
  "(values START END) of DOCSTRING's literal in TEXT for the definer KIND NAME, searched from the
   `(kind name` header when that can be found, else from the top. NIL
   when the literal is not there — the record is stale, or the source
   spells the string differently from how the reader returned it."
  (let* ((literal (docstring-literal docstring))
         (lower (string-downcase text))
         (header (search (format nil "(~A ~A" (string-downcase kind) (string-downcase name)) lower))
         (from (or header 0))
         (at (search literal text :start2 from)))
    (when at (values at (+ at (length literal))))))

(defun form-docstring-in-file (path kind name)
  "Re-read PATH through the code DOM and return the docstring the reader
   sees for the definer KIND NAME, or NIL."
  (let ((dom (handler-bind ((warning #'muffle-warning))
               (cl-xml-vocabularies/code-dom:file-to-dom path))))
    (dolist (f (definer-forms dom))
      (destructuring-bind (k n form) f
        (when (and (string-equal k kind) (equal n name))
          (return (form-docstring form)))))))

(defun update-docstring (record new-text &key path)
  "Replace RECORD's docstring in its source file with NEW-TEXT, exactly as
   given — no reflow, no re-indentation; continuation lines carry
   whatever indentation NEW-TEXT carries. PATH overrides the record's
   file (a scratch copy, say). Returns the new text.

   Refuses, with the original bytes restored, when the literal cannot be
   located, when it occurs more than once after the header, or when the
   re-read docstring differs from NEW-TEXT."
  (let* ((rel (record-file record))
         (file (or path (merge-pathnames rel (project-root))))
         (kind (string-downcase (symbol-name (record-kind record))))
         (name (record-name record))
         (text (read-file-text file)))
    (multiple-value-bind (start end) (locate-docstring-span text kind name (record-text record))
      (unless start
        (error 'docstring-write-error :file file :reason "the current docstring's literal was not found after the header"))
      (when (search (docstring-literal (record-text record)) text :start2 end)
        (error 'docstring-write-error :file file :reason "the docstring's literal occurs more than once after the header"))
      (let ((new (concatenate 'string (subseq text 0 start) (docstring-literal new-text) (subseq text end))))
        (write-file-text file new)
        (let ((seen (form-docstring-in-file file kind name)))
          (unless (equal seen new-text)
            (write-file-text file text)
            (error 'docstring-write-error :file file
                   :reason (format nil "re-read docstring differs from what was written (~A); original restored"
                                   (if seen "content mismatch" "form unreadable")))))
        new-text))))

(defun set-docstring (symbol new-text &key kind)
  "UPDATE-DOCSTRING with NEW-TEXT for the definition SYMBOL names — the one record, or
   an error when the name is ambiguous across kinds (pass KIND)."
  (let ((records (record-for symbol :kind kind)))
    (case (length records)
      (0 (error "no docstring record for ~S~@[ (~A)~]" symbol kind))
      (1 (update-docstring (first records) new-text))
      (t (error "~D records for ~S — pass :kind (~{~A~^, ~})" (length records) symbol
                (mapcar #'record-kind records))))))

(defun edit-docstring (symbol fn &key kind)
  "SET-DOCSTRING on SYMBOL (narrowed by KIND) with the new text computed by FN from the old."
  (let ((records (record-for symbol :kind kind)))
    (unless (= 1 (length records))
      (error "~D records for ~S~@[ (~A)~]" (length records) symbol kind))
    (update-docstring (first records) (funcall fn (record-text (first records))))))

;;; -------------------------------------------------------------------
;;; Inserting where there was none — for scaffolding
;;; -------------------------------------------------------------------

(defun docstring-slot-position (text kind name package)
  "Where a docstring literal belongs in the definer KIND NAME found in
   TEXT: after the lambda list for defun/defmacro/deftype/defmethod,
   after the value form for defvar/defparameter/defconstant. The forms
   between the header and that slot are READ, in PACKAGE, so the slot is
   found by the reader's own rules and not by counting parens. NIL when
   the header is not found or KIND is not one of those.

   :PRESERVE-WHITESPACE, because READ consumes the whitespace after the
   object it returns, so its end index sat past the newline
   and indentation, and the first fifty insertions landed after a blank
   line with the body glued to the closing quote. Measured 2026-09-03,
   seen in the diff, fixed here and pinned by INSERT-SELF-TEST."
  (let* ((lower (string-downcase text))
         (header (search (format nil "(~A ~A" (string-downcase kind) (string-downcase name)) lower)))
    (when header
      (let ((*package* (or (and package (find-package package)) *package*))
            (pos (+ header 1 (length kind) 1 (length name))))
        (flet ((skip-form () (multiple-value-bind (obj end) (read-from-string text t nil :start pos :preserve-whitespace t)
                               (declare (ignore obj)) (setf pos end))))
          (handler-case
              (cond
                ((member (string-downcase kind) '("defun" "defmacro" "deftype") :test #'string=)
                 (skip-form) pos)
                ((string= (string-downcase kind) "defmethod")
                 ;; qualifiers are symbols; the first list is the lambda list
                 (loop (multiple-value-bind (obj end) (read-from-string text t nil :start pos :preserve-whitespace t)
                         (setf pos end)
                         (when (listp obj) (return pos)))))
                ((member (string-downcase kind) '("defvar" "defparameter" "defconstant") :test #'string=)
                 (skip-form) pos)
                (t nil))
            (error () nil)))))))

(defun insert-docstring (rel-file kind name text &key path)
  "Give the definer KIND NAME in REL-FILE a docstring it does not have:
   TEXT is inserted as a literal on its own line after the lambda list
   (or the value form) — a one-liner's body moves to the next line —
   then the file is re-read and the form's docstring compared with TEXT;
   on mismatch the original bytes are restored and docstring-write-error
   names the file. Refuses a definer that already has one. PATH
   overrides the file, for a scratch copy."
  (let* ((file (or path (merge-pathnames rel-file (project-root))))
         (source (read-file-text file))
         (existing (form-docstring-in-file file kind name))
         (dom (handler-bind ((warning #'muffle-warning)) (cl-xml-vocabularies/code-dom:file-to-dom file)))
         (package (let ((pkg nil))
                    (dolist (n (cl-xml-vocabularies/code-dom:node-children dom) pkg)
                      (let ((form (cl-xml-vocabularies/code-dom:node-source-form n)))
                        (when (and (consp form) (eq (first form) 'in-package)) (setf pkg (second form)))))))
         (slot (docstring-slot-position source kind name package)))
    (when existing
      (error 'docstring-write-error :file file :reason (format nil "~A ~A already has a docstring" kind name)))
    (unless slot
      (error 'docstring-write-error :file file :reason (format nil "no slot found for ~A ~A" kind name)))
    (let* ((line-end (or (position #\Newline source :start slot) (length source)))
           (rest (subseq source slot line-end))
           (one-liner (plusp (length (string-trim '(#\Space #\Tab) rest))))
           (head (subseq source 0 slot))
           (new (if one-liner
                    (concatenate 'string head
                                 (format nil "~%  ~A~%  " (docstring-literal text))
                                 (string-left-trim '(#\Space #\Tab) rest)
                                 (subseq source line-end))
                    (concatenate 'string head
                                 (format nil "~%  ~A" (docstring-literal text))
                                 (subseq source line-end)))))
      (write-file-text file new)
      (let ((seen (form-docstring-in-file file kind name)))
        (unless (equal seen text)
          (write-file-text file source)
          (error 'docstring-write-error :file file
                 :reason (format nil "inserted docstring re-read as ~A; original restored"
                                 (if seen "different text" "nothing")))))
      text)))

(defun insert-self-test ()
  "On a scratch file: a defun, a defparameter and a defmethod with no
   docstrings get one each; each re-reads as written; the file still
   loads; a second insert on the same defun is refused; and the layout
   is right — literal on its own line, body on the next, no blank line.
   Eight checks, (values PASS FAIL)."
  (let ((tmp (merge-pathnames (format nil "docrecord-insert-test-~D.lisp" (get-universal-time)) (uiop:temporary-directory)))
        (pass 0) (fail 0))
    (flet ((check (ok) (if ok (incf pass) (incf fail))))
      (write-file-text tmp (format nil "(in-package :cl-user)~%~%(defun docrecord-scratch-fn (a &optional (b 2)) (+ a b))~%~%(defparameter *docrecord-scratch* (list 1 2)~%  )~%~%(defmethod print-object :around ((x integer) stream)~%  (call-next-method))~%"))
      (unwind-protect
           (progn
             (check (equal (insert-docstring "x" "defun" "DOCRECORD-SCRATCH-FN" (format nil "Adds A and B.~%   With a \"quote\".") :path tmp)
                           (format nil "Adds A and B.~%   With a \"quote\".")))
             (check (equal (insert-docstring "x" "defparameter" "*DOCRECORD-SCRATCH*" "A list." :path tmp) "A list."))
             (check (equal (insert-docstring "x" "defmethod" "PRINT-OBJECT" "Around integers." :path tmp) "Around integers."))
             (check (let ((forms (handler-bind ((warning #'muffle-warning))
                                   (cl-xml-vocabularies/code-dom:read-code-file tmp))))
                      (= 4 (length forms))))
             (check (handler-case (progn (insert-docstring "x" "defun" "DOCRECORD-SCRATCH-FN" "again" :path tmp) nil)
                      (docstring-write-error () t)))
             ;; LAYOUT: the literal on its own line, the body on the next,
             ;; no blank line between the header and the literal
             (let ((after (read-file-text tmp)))
               (check (search (format nil "(defun docrecord-scratch-fn (a &optional (b 2))~%  \"Adds A and B.") after))
               (check (search (format nil "~%  (+ a b))") after))
               (check (not (search (format nil ")~%~%  \"") after)))))
        (ignore-errors (delete-file tmp)))
      (values pass fail))))

;;; -------------------------------------------------------------------
;;; Self-test — on a scratch copy, never on the tree
;;; -------------------------------------------------------------------

(defparameter +hostile-text+
  (format nil "A \"quoted\" word, a back\\slash, an XSLT 3.0 §5.7.2 citation, `edge-spec-key`,~%   an UPPER param, and a line with \\\" both \\\\ escapes.")
  "The docstring the self-test writes: every character class the two
   unescaped-quote incidents were about, on two lines.")

(defun writer-self-test (&key (source "src/docrecord/grammar.lisp") scratch)
  "Copy SOURCE to SCRATCH (a temp file by default), rewrite one docstring
   there with +HOSTILE-TEXT+, re-read, and check: the read docstring
   equals the text; the bytes outside the span are identical; a SECOND
   rewrite back to the original restores the file byte for byte; a STALE
   record is refused with the file untouched; a literal that occurs twice
   is refused with the file untouched. Six checks, (values PASS FAIL).
   Never touches SOURCE."
  (let* ((src (merge-pathnames source (project-root)))
         (tmp (or scratch (merge-pathnames (format nil "docrecord-self-test-~D.lisp" (get-universal-time))
                                           (uiop:temporary-directory))))
         (original (read-file-text src))
         (pass 0) (fail 0))
    (flet ((check (ok) (if ok (incf pass) (incf fail))))
      (write-file-text tmp original)
      (unwind-protect
           (let* ((records (records-for-file source))
                  (record (find "LISP-NAME-P" records :key #'record-name :test #'string=)))
             (check (and record t))
             (when record
               (update-docstring record +hostile-text+ :path tmp)
               (let ((after (read-file-text tmp)))
                 (check (equal (form-docstring-in-file tmp "defun" "LISP-NAME-P") +hostile-text+))
                 ;; everything outside the literal is untouched
                 (multiple-value-bind (s e) (locate-docstring-span original "defun" "LISP-NAME-P" (record-text record))
                   (check (and s (string= (subseq original 0 s) (subseq after 0 s))
                               (string= (subseq original e) (subseq after (- (length after) (- (length original) e)))))))
                 ;; and the way back is exact
                 (update-docstring (list :file source :kind :defun :name "LISP-NAME-P" :text +hostile-text+)
                                   (record-text record) :path tmp)
                 (check (string= (read-file-text tmp) original))
                 ;; REFUSALS. A stale record — its :text is not in the file —
                 ;; must be refused, and the file left alone.
                 (check (and (handler-case
                                 (progn (update-docstring (list :file source :kind :defun :name "LISP-NAME-P"
                                                                :text "not the docstring that is there")
                                                          "anything" :path tmp)
                                        nil)
                               (docstring-write-error () t))
                             (string= (read-file-text tmp) original)))
                 ;; A literal that occurs twice after the header is ambiguous
                 ;; and must be refused, and the file left alone.
                 (let ((doubled (concatenate 'string original
                                             (format nil "~%(defun lisp-name-p-shadow () ~A nil)~%"
                                                     (docstring-literal (record-text record))))))
                   (write-file-text tmp doubled)
                   (check (and (handler-case
                                   (progn (update-docstring record "anything" :path tmp) nil)
                                 (docstring-write-error () t))
                               (string= (read-file-text tmp) doubled)))))))
        (ignore-errors (delete-file tmp)))
      (values pass fail))))
