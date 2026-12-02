;;;; splice.lisp — an edit's output as the file's own text with ONLY the
;;;; edited span replaced (docs/backlog/code-dom-lossless.xhtml, "the edit
;;;; half", proposal (a); narrative 2026-10-09-code-dom-editing).
;;;;
;;;; The edit primitives (edit.lisp) mutate the tree and the serializer
;;;; reprinted every top-level form an edit touched through PPRINT: its
;;;; comments, its layout and its reader conditionals went with it. Here an
;;;; edit is a SPLICE over the projection's buffer — (START END RENDER), the
;;;; characters [START, END) of the file becoming what RENDER prints — and a
;;;; file is written as its buffer with its splices applied. Only what an
;;;; edit made is printed; every other character is the file's.
;;;;
;;;; The span rules live here, once: a node's RAW span (its own tokens, not
;;;; the comments the projection lets it own), where a top-level form's OWNED
;;;; comments begin (the editors' rule, 2026-10-09), and where an insert or a
;;;; delete goes. tools/lossless-edit.lisp's span editor uses them too.

(in-package #:cl-xml-vocabularies/code-dom)

(defun %trivia-end (text from to)
  "The first position in [FROM, TO) of TEXT that is neither whitespace nor
   inside a ; or #| |# comment, or TO."
  (let ((i from))
    (loop
      (cond ((>= i to) (return to))
            ((member (char text i) '(#\Space #\Tab #\Newline #\Return #\Page)) (incf i))
            ((char= (char text i) #\;)
             (setf i (min to (1+ (or (position #\Newline text :start i :end to) (1- to))))))
            ((and (char= (char text i) #\#) (< (1+ i) to) (char= (char text (1+ i)) #\|))
             (setf i (let ((e (search "|#" text :start2 (+ i 2) :end2 to))) (if e (+ e 2) to))))
            (t (return i))))))

(defun node-buffer (node)
  "The text NODE's projection spans: its file as it was read (an edit marks
   the projection stale, and the spans keep describing this text)."
  (let ((p (node-projection node))) (and p (projection-buffer p))))

(defun node-raw-span (node)
  "(values START END): the characters of NODE's file that are its own
   tokens — its span without the comments the projection lets it own (a
   leading comment it touches, a trailing one on its last line). A wrapper
   (body, params) runs from its first child's first token to its last's
   last. NIL for a node with no span."
  (let ((text (node-buffer node)) (s (node-span-start node)) (e (node-span-end node)))
    (when (and text s e)
      (let* ((rs (%trivia-end text s e))
             (forms (remove-if (lambda (n) (member (sp:node-kind n) '(:comment :block-comment)))
                               (sp:source-forms (sp:parse-source (subseq text rs e))))))
        (if forms
            (values rs (+ rs (sp:node-end (car (last forms)))))
            (values rs rs))))))

(defun %trivia-line (text i end)
  "The line of TEXT at I, a line's start, before END — a stretch between two
   top-level forms, so whitespace and comments only: (values NEXT KIND),
   NEXT the start of the line after it (past a #| |# comment that runs on),
   KIND :FILE-COMMENT for a ;;;; comment (exactly four semicolons),
   :COMMENT for any other, :BLANK otherwise."
  (let ((j (or (position-if-not (lambda (c) (member c '(#\Space #\Tab))) text :start i :end end) end)))
    (flet ((after-line (k) (1+ (or (position #\Newline text :start k :end end) (1- end))))
           (semicolons (k) (- (or (position #\; text :start k :end end :test-not #'char=) end) k)))
      (cond ((>= j end) (values end :blank))
            ((char= (char text j) #\;)
             (values (after-line j) (if (= 4 (semicolons j)) :file-comment :comment)))
            ((and (char= (char text j) #\#) (< (1+ j) end) (char= (char text (1+ j)) #\|))
             (let ((close (search "|#" text :start2 (+ j 2) :end2 end)))
               (values (if close (after-line (+ close 2)) end) :comment)))
            (t (values (after-line j) :blank))))))

(defun owned-comment-start (text prev-end start)
  "Where the comments a top-level form beginning at START owns begin in
   TEXT, the previous top-level form ending at PREV-END (NIL for the first):
   the comments between them, blank lines included — the editors' rule
   (David Hart, 2026-10-09), equal to cl-mcp's %OWNED-COMMENT-START on every
   top-level form of src/ and heddle (test/lossless-edit-tests.lisp). Not the
   file header before the first form; not the previous form's same-line
   comment; not a ;;;; comment (the file's, FILE-COMMENT-P) or anything
   above it. The start of the first owned comment's line, or START."
  (let ((p (and prev-end (position #\Newline text :start prev-end :end start)))
        (first-owned nil))
    (when p                             ; past the previous form's own line
      (loop with i = (1+ p)
            while (< i start)
            do (multiple-value-bind (next kind) (%trivia-line text i start)
                 (case kind
                   (:file-comment (setf first-owned nil))
                   (:comment (setf first-owned (or first-owned i))))
                 (setf i next))))
    (or first-owned start)))

(defun node-owned-start (element)
  "Where the comments top-level ELEMENT owns begin in its file
   (OWNED-COMMENT-START): after the previous top-level element that has a
   span, or the file's header when there is none."
  (let* ((rs (node-raw-span element))
         (siblings (node-children (node-parent element)))
         (prev (loop with found = nil
                     for s in siblings
                     until (eq s element)
                     when (node-span-start s) do (setf found s)
                     finally (return found))))
    (owned-comment-start (node-buffer element) (and prev (nth-value 1 (node-raw-span prev))) rs)))

(defun span-splice (op node content)
  "The splice OP makes at NODE: (values FROM TO NEW), the file's [FROM, TO)
   becoming NEW. OP is :REPLACE, :INSERT-BEFORE, :INSERT-AFTER or :DELETE;
   CONTENT the text inserted or put in place. A top-level insert goes above
   the comments the form owns, or after it, one blank line apart; a delete
   takes them and the gap after it. Inside a form, an insert lines up with
   NODE — on a line of its own when NODE is first on its line, else a space
   apart — and a delete takes NODE's lines when it is alone on them, else
   NODE and a space."
  (let* ((text (node-buffer node))
         (top-p (typep (node-parent node) 'code-file)))
    (multiple-value-bind (rs re) (node-raw-span node)
      (let* ((os (if top-p (node-owned-start node) rs))
             (ls (let ((nl (position #\Newline text :end rs :from-end t))) (if nl (1+ nl) 0)))
             (first-on-line (every (lambda (c) (member c '(#\Space #\Tab))) (subseq text ls rs)))
             (sep (if first-on-line (format nil "~%~A" (subseq text ls rs)) " ")))
        (ecase op
          (:replace (values rs re content))
          (:insert-before (if top-p
                              (values os os (format nil "~A~%~%" content))
                              (values rs rs (concatenate 'string content sep))))
          (:insert-after (if top-p
                             (values re re (format nil "~%~%~A" content))
                             (values re re (concatenate 'string sep content))))
          (:delete
           (let* ((eol (or (position #\Newline text :start re) (length text)))
                  (rest-blank (every (lambda (c) (member c '(#\Space #\Tab))) (subseq text re eol)))
                  (blank (lambda (c) (member c '(#\Space #\Tab)))))
             (cond (top-p
                    (values os (or (position-if-not (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return)))
                                                    text :start re)
                                   (length text))
                            ""))
                   ((and first-on-line rest-blank)
                    (values ls (min (length text) (1+ eol)) ""))
                   (t
                    (let ((after (or (position-if-not blank text :start re) (length text))))
                      (if (and (< after (length text)) (char= (char text after) #\)))
                          (values (1+ (or (position-if-not blank text :end rs :from-end t) -1)) re "")
                          (values rs after ""))))))))))))

(defun apply-splices (text splices)
  "TEXT with each splice (START END NEW) applied, NEW a string or a
   function returning one; splices do not overlap, and zero-width ones at
   one position keep the order they were made in."
  (let ((ordered (stable-sort (copy-list (reverse splices)) #'< :key #'first))
        (cursor 0))
    (with-output-to-string (out)
      (dolist (s ordered)
        (destructuring-bind (start end new &rest more) s
          (declare (ignore more))
          (write-string text out :start cursor :end start)
          (write-string (if (functionp new) (funcall new) new) out)
          (setf cursor (max cursor end))))
      (write-string text out :start cursor))))

;;; ---- the edit primitives' splices (edit.lisp)

(defun node-file (node)
  "The code-file NODE belongs to, or NIL when it is detached."
  (loop for n = node then (node-parent n)
        while n
        when (typep n 'code-file) return n))

(defun render-form (form column package)
  "FORM printed for a splice at COLUMN: PPRINTed lower case in PACKAGE, its
   lines after the first indented by COLUMN so it sits where it goes."
  (let* ((*package* (or package *package*))
         (*print-case* :downcase)
         (s (string-trim '(#\Newline #\Space) (with-output-to-string (o) (pprint form o)))))
    (with-output-to-string (out)
      (loop for (line . more) on (uiop:split-string s :separator '(#\Newline))
            for first = t then nil
            do (unless first (dotimes (i column) (write-char #\Space out)))
               (write-string line out)
               (when more (terpri out))))))

(defun file-package (file)
  "The package FILE's first IN-PACKAGE names, when the image has it."
  (let ((ip (find-if (lambda (n) (equalp (cdr (assoc "name" (node-attributes-alist n) :test #'string=))
                                         "IN-PACKAGE"))
                     (node-children file))))
    (and ip (let ((arg (first (node-children ip))))
              (and arg (find-package (or (cdr (assoc "name" (node-attributes-alist arg) :test #'string=)) "")))))))

(defun %made-node-edit (file node op replacement)
  "OP at NODE, which an earlier splice of FILE made (it has no span): a
   replace or a delete changes what that splice prints; an insert beside it
   has no place in the file's text, so FILE goes back to being reprinted
   whole. Inside such a node nothing is recorded — the splice that made it
   prints it as it is when written. Returns the splice, or NIL."
  (let ((made (find node (slot-value file 'splices) :key (lambda (s) (car (fourth s))))))
    (cond ((null made) nil)
          ((eq op :replace) (setf (car (fourth made)) replacement) made)
          ((eq op :delete) (setf (car (fourth made)) nil) made)
          (t (setf (slot-value file 'splices) :reprint) nil))))

(defun %print-kept (node column package keep kept)
  "NODE's form printed for a splice (RENDER-FORM), with KEEP — a node it
   holds, a wrapped form — written as KEPT, its own original text, comments
   and all, rather than reprinted. NODE is serialized here, after KEEP's
   form is swapped for a marker: serialized before, the marker never shows."
  (if (null kept)
      (render-form (serialize-form node) column package)
      (let* ((marker (gensym "SPLICE-KEEP-"))
             (name (string-downcase (prin1-to-string marker)))
             (saved (node-source-form keep))
             (printed (unwind-protect
                           (progn (setf (node-source-form keep) marker)
                                  (render-form (serialize-form node) column package))
                        (setf (node-source-form keep) saved)))
             (at (search name printed)))
        (if at
            (concatenate 'string (subseq printed 0 at) kept (subseq printed (+ at (length name))))
            printed))))

(defun %add-splice (file from to render box)
  "Add the splice (FROM TO RENDER BOX) to FILE's: nothing when it lies
   inside one already made (that one prints what is inside it); the ones it
   lies around it replaces (it prints them). A zero-width splice at the edge
   of another is beside it, not inside. Returns the splice, or NIL."
  (let ((splices (slot-value file 'splices)))
    (flet ((within (s a b)            ; S's range within [A, B), not at an edge
             (and (<= a (first s)) (<= (second s) b)
                  (not (and (= (first s) (second s)) (or (= (first s) a) (= (first s) b)))))))
      (unless (some (lambda (s) (and (< (first s) (second s))
                                     (within (list from to) (first s) (second s))))
                    splices)
        (first (setf (slot-value file 'splices)
                     (cons (list from to render box)
                           (remove-if (lambda (s) (within s from to)) splices))))))))

(defun record-splice (op node &optional replacement keep)
  "Record, on NODE's file, the splice OP at NODE makes, BEFORE the tree is
   mutated (NODE still has its span): :REPLACE and :DELETE over NODE,
   :INSERT-BEFORE and :INSERT-AFTER beside it, REPLACEMENT the node whose
   form is printed there — printed when the file is written, so a later
   edit inside it is in the text too. KEEP, a node REPLACEMENT holds (a
   wrapped form), is written as its own original text (%PRINT-KEPT). A node
   with no span is one an earlier splice made (%MADE-NODE-EDIT). Returns the
   splice, or NIL (%ADD-SPLICE)."
  (let ((file (node-file node)))
    ;; the one change to the tree this edit makes: its parent's children
    (when file (setf (slot-value file 'expect) (node-parent node)))
    (cond
      ((or (null file) (not (listp (slot-value file 'splices))) (null (node-buffer node))) nil)
      ((null (node-span-start node)) (%made-node-edit file node op replacement))
      (t
       (let* ((text (node-buffer node))
              (rs (node-raw-span node))
              (column (- rs (let ((nl (position #\Newline text :end rs :from-end t))) (if nl (1+ nl) 0))))
              (package (file-package file))
              (kept (and keep (multiple-value-bind (ks ke) (node-raw-span keep)
                                (and ks (subseq text ks ke)))))
              (box (list replacement)))
         (multiple-value-bind (from to wrapper) (span-splice op node "~A")
           (let ((hole (search "~A" wrapper)))
             (%add-splice file from to
                          (lambda ()
                            (cond ((null hole) wrapper)      ; a delete
                                  ((null (car box)) "")      ; what it made, deleted since
                                  (t (concatenate 'string (subseq wrapper 0 hole)
                                                  (%print-kept (car box) column package
                                                               keep kept)
                                                  (subseq wrapper (+ 2 hole))))))
                          box))))))))

(defmethod (setf node-children) :after (new (n code-node))
  "A change to the children of a projected node of a file that no recorded
   splice announced (RECORD-SPLICE's EXPECT) — code-gather, code-scatter,
   code-extract rewire the tree directly — is one the splices do not
   describe: the file goes back to being reprinted whole, never written
   without the change. A node an edit made (no span) changes freely: the
   splice that made it prints it as it is."
  (declare (ignore new))
  (when (and (node-projection n) (node-span-start n))
    (let ((file (node-file n)))
      (when file
        (if (eq (slot-value file 'expect) n)
            (setf (slot-value file 'expect) nil)
            (setf (slot-value file 'splices) :reprint))))))

(defun file-spliced-text (file)
  "FILE's text with its recorded splices applied, or NIL when it has none
   or an edit left it to be reprinted whole (RECORD-SPLICE)."
  (let ((splices (slot-value file 'splices)) (text (node-buffer file)))
    (and splices (listp splices) text (apply-splices text splices))))
