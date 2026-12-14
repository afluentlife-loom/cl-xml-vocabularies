;;;; projection.lisp — PLAY (play/cdom-lossless, 2026-10-05): the code DOM
;;;; as a PROJECTION over the file's text. Backlog:
;;;; docs/backlog/code-dom-lossless.xhtml.
;;;;
;;;; THE LAW. The text and comment nodes NAV:CHILD-NODES reaches from a
;;;; file's document, in document order, concatenate to the file's text —
;;;; by construction, not by copying: every element carries a SPAN over
;;;; the one buffer (the lex-file text its origins already hold), and the
;;;; text and comment nodes are the GAPS between a node's child spans,
;;;; made on the first NAV:CHILD-NODES of that node and cached (one node
;;;; per gap, so `is', union and generate-id see one identity). A text
;;;; node is (projection start end): no string until its value is asked.
;;;;
;;;; TWO VIEWS. NODE-CHILDREN stays elements only — the Lisp walkers'
;;;; view (edit, refactor, the serializer, docrecord). NAV:CHILD-NODES is
;;;; the XDM view, mixed content. Measured in the copying prototype that
;;;; preceded this (trivia.lisp, 2b1edaf5): putting text in NODE-CHILDREN
;;;; broke builder, code-document and docstring-maps cells; every one was
;;;; a walker that meant "the forms".
;;;;
;;;; SPANS. An element's span is its parse node's [start, end) — its
;;;; origin, or one the builder NOTEs for a node it makes without a source
;;;; (a slot, a binding, a clause); an atom the lexer never registered (a
;;;; string, a number, a character, NIL) is ALIGNED, in order, to the
;;;; unused parse nodes of its owner; a wrapper (body, test, slots) spans
;;;; its children. Then OWNERSHIP widens it: trivia after an element's last
;;;; token through the end of its line, and before its first token back to
;;;; the last blank line, is the element's WHEN IT HOLDS A COMMENT (a gap
;;;; that is only whitespace stays the parent's, so string(.) of an
;;;; uncommented atom is its token — Roslyn's whitespace-owning rule made
;;;; 52% of atoms differ from their token, measured 2026-10-05).
;;;;
;;;; EDITS. A (setf node-children) on a projected node marks its file's
;;;; projection STALE: the spans no longer describe the tree, so
;;;; NAV:CHILD-NODES falls back to elements and string values to the
;;;; pre-projection rule. Lossless EDITING belongs to the output side (a
;;;; piece-document sink whose unchanged regions are slices of this
;;;; buffer), not here.

(in-package #:cl-xml-vocabularies/code-dom)

(defvar *lossless* t
  "When true, FILE-TO-DOM projects the file: spans on its elements, text and
   comment nodes on NAV:CHILD-NODES. NIL builds the element-only tree.")

(defvar *node-pn* nil
  "While FILE-TO-DOM builds: node -> parse node, for nodes the builder
   makes without a :SOURCE but which do have text of their own.")

(defvar *projection-mutant* nil
  "Known-bad projections for the oracle's own falsification: NIL, or
   :FRESH-GAPS (a new text node per NAV:CHILD-NODES call),
   :NO-STALE (an edit leaves the projection claiming the old text),
   :WHOLE-FILE (one text node under the file, no spans below it),
   :NO-SLICE (gaps do not answer NODE-BUFFER-SLICE: every byte is copied),
   :NO-OWNERSHIP (spans stay raw: every comment is its parent's),
   :FILE-COMMENTS-LEAD (a ;;;; comment is leading trivia like any other).")

(defun note-pn (node object)
  (let ((pn (lex-node object)))
    (when (and pn *node-pn*) (setf (gethash node *node-pn*) pn)))
  node)

;;; ---- the projection of one file

(defclass projection ()
  ((buffer :initarg :buffer :reader projection-buffer)
   (cstarts :initarg :cstarts :reader projection-cstarts
            :documentation "Comment starts, ascending (a simple-vector of fixnums).")
   (cends :initarg :cends :reader projection-cends)
   (stale :initform nil :accessor projection-stale)
   (violations :initform nil :accessor projection-violations
               :documentation "Child spans out of order or outside their parent.")
   (octets :initform nil
           :documentation "Lazily: the buffer as UTF-8 octets, for a piece document to slice.")
   (byte-offsets :initform nil
                 :documentation "Lazily: UTF-8 byte offset of every character, plus the end."))
  (:documentation "One file's buffer and comment index, shared by every node of its tree."))

(defun projection-of (n) (node-projection n))

(defun live-projection (n)
  (let ((p (node-projection n)))
    (and p (not (projection-stale p)) p)))

(defun projection-byte-offset (p char-pos)
  "The UTF-8 byte offset of character CHAR-POS of P's buffer: what a
   piece-document slice over the file's octets needs, since source-parse
   positions count characters (§ and — are 2 and 3 bytes)."
  (let ((v (or (slot-value p 'byte-offsets)
               (setf (slot-value p 'byte-offsets)
                     (let* ((b (projection-buffer p))
                            (v (make-array (1+ (length b)) :element-type 'fixnum)))
                       (loop with off = 0 for i below (length b)
                             do (setf (aref v i) off)
                                (incf off (let ((c (char-code (char b i))))
                                            (cond ((< c #x80) 1) ((< c #x800) 2) ((< c #x10000) 3) (t 4))))
                             finally (setf (aref v (length b)) off))
                       v)))))
    (aref v char-pos)))

(defun node-byte-span (n)
  "N's span as UTF-8 byte offsets into its file, or NIL."
  (let ((p (live-projection n)) (s (node-span-start n)))
    (when (and p s)
      (cons (projection-byte-offset p s) (projection-byte-offset p (node-span-end n))))))

;;; ---- trivia nodes: (projection, start, end), no string

(defclass code-trivia ()
  ((parent :initarg :parent :reader trivia-parent)
   (start :initarg :start :reader text-start)
   (end :initarg :end :reader text-end))
  (:documentation "A gap of a projected node: text or a comment, by span."))

(defclass code-text (code-trivia) ())
(defclass code-comment (code-trivia) ())

(defun text-content (n)
  (subseq (projection-buffer (node-projection (trivia-parent n))) (text-start n) (text-end n)))

(defmethod node-tag ((n code-text)) "#text")
(defmethod node-tag ((n code-comment)) "#comment")
(defmethod node-parent ((n code-trivia)) (trivia-parent n))
(defmethod node-children ((n code-trivia)) nil)
(defmethod node-attributes-alist ((n code-trivia)) nil)
(defmethod nav:node-p ((n code-trivia)) t)
(defmethod nav:node-type ((n code-text)) :text)
(defmethod nav:node-type ((n code-comment)) :comment)
(defmethod nav:local-name ((n code-trivia)) "")
(defmethod nav:namespace-uri ((n code-trivia)) "")
(defmethod nav:qualified-name ((n code-trivia)) "")
(defmethod nav:parent-node ((n code-trivia)) (trivia-parent n))
(defmethod nav:child-nodes ((n code-trivia)) nil)
(defmethod nav:attributes ((n code-trivia)) nil)
(defmethod nav:string-value ((n code-trivia)) (text-content n))
(defmethod print-object ((n code-trivia) stream)
  (print-unreadable-object (n stream :type t)
    (format stream "~D-~D ~S" (text-start n) (text-end n)
            (let ((s (text-content n))) (if (> (length s) 30) (concatenate 'string (subseq s 0 30) "…") s)))))

;;; ---- the XDM view

(defun gap-nodes (parent p from to)
  "Text and comment nodes for [FROM, TO) of P's buffer, under PARENT."
  (let ((cs (projection-cstarts p)) (ce (projection-cends p)) (out '()) (cursor from))
    (flet ((text (a b) (when (< a b) (push (make-instance 'code-text :parent parent :start a :end b) out))))
      (loop for i from (lower-bound cs from) below (length cs)
            while (< (svref cs i) to)
            do (when (<= (svref ce i) to)
                 (text cursor (svref cs i))
                 (push (make-instance 'code-comment :parent parent :start (svref cs i) :end (svref ce i)) out)
                 (setf cursor (svref ce i))))
      (text cursor to))
    (nreverse out)))

(defun lower-bound (v x)
  "The first index of ascending V whose value is >= X."
  (let ((lo 0) (hi (length v)))
    (loop while (< lo hi)
          do (let ((mid (floor (+ lo hi) 2)))
               (if (< (svref v mid) x) (setf lo (1+ mid)) (setf hi mid))))
    lo))

(defclass code-head (code-atom) ()
  (:default-initargs :tag "head")
  (:documentation "A form's HEAD TOKEN as an element of the XDM view: `defun',
   a call's operator, a slot's name — the first token, which the builder
   keeps only as an attribute (@name, @operator). Its text is the token as
   written, so a stylesheet rewriting `defstruct' to `define-record'
   matches defstruct/head instead of hunting the first non-blank text node
   (2026-10-06). Not in NODE-CHILDREN: the Lisp walkers' view keeps the
   forms only."))

(defun node-head (n)
  "N's CODE-HEAD on a live projection — made on first request from the
   head token's OWNED span (start . end), noted at build, and kept — or
   NIL. Owned as any element's span is (OWNED-SPAN): a same-line comment
   after `(defun' is the head's, as the ownership rule says."
  (let ((h (slot-value n 'head)))
    (cond ((null h) nil)
          ((typep h 'code-head) (and (live-projection n) h))
          ((live-projection n)
           (let ((head (make-instance 'code-head)))
             (setf (node-parent head) n
                   (node-span-start head) (car h)
                   (node-span-end head) (cdr h)
                   (node-projection head) (node-projection n)
                   (slot-value n 'head) head)
             head)))))

(defun woven-children (n)
  "N's elements in the XDM view: its head (NODE-HEAD) if any, then its
   NODE-CHILDREN."
  (let ((h (node-head n)))
    (if h (cons h (node-children n)) (node-children n))))

(defun mixed-children (n p)
  (let ((cursor (node-span-start n)) (out '()))
    (dolist (c (woven-children n))
      (let ((s (node-span-start c)))
        (if (null s)
            (push c out)
            (progn (setf out (revappend (gap-nodes n p cursor s) out))
                   (push c out)
                   (setf cursor (node-span-end c))))))
    (nreverse (revappend (gap-nodes n p cursor (node-span-end n)) out))))

(defmethod nav:child-nodes ((n code-node))
  (let ((p (live-projection n)))
    (cond ((or (null p) (null (node-span-start n))) (node-children n))
          ((eq *projection-mutant* :fresh-gaps) (mixed-children n p))
          (t (let ((cached (node-xdm-children n)))
               (if (eq cached :unmade)
                   (setf (node-xdm-children n) (mixed-children n p))
                   cached))))))

(defun comment-free-slice (p from to)
  "P's buffer [FROM, TO) without the comments inside it: the XDM string
   value of a projected element (text descendants only)."
  (let ((cs (projection-cstarts p)) (ce (projection-cends p)) (b (projection-buffer p)))
    (let ((i (lower-bound cs from)))
      (if (or (>= i (length cs)) (>= (svref cs i) to))
          (subseq b from to)
          (with-output-to-string (s)
            (loop with cursor = from
                  for j from i below (length cs)
                  while (< (svref cs j) to)
                  do (write-string b s :start cursor :end (svref cs j))
                     (setf cursor (min to (svref ce j)))
                  finally (write-string b s :start cursor :end to)))))))

(defmethod nav:string-value :around ((n code-node))
  (let ((p (live-projection n)))
    (if (and p (node-span-start n) (not (typep n 'code-attribute)))
        (comment-free-slice p (node-span-start n) (node-span-end n))
        (call-next-method))))

(defun source-text (n)
  "N's exact source: its span of the file, owned comments included; for a
   document, its file's. NIL when N has no live span (unprojected, edited)."
  (let ((n (if (typep n 'code-document) (first (node-children n)) n)))
    (cond ((typep n 'code-trivia) (text-content n))
          ((and n (live-projection n) (node-span-start n))
           (subseq (projection-buffer (node-projection n)) (node-span-start n) (node-span-end n))))))

(defmethod (setf node-children) :before (new (n code-node))
  "An edit to a projected tree makes its spans a description of a tree
   that no longer exists: the projection goes STALE."
  (declare (ignore new))
  (let ((p (node-projection n)))
    (when (and p (not (eq *projection-mutant* :no-stale)))
      (setf (projection-stale p) t))))

;;; ---- spans, at build

(defun comment-pns (source)
  (let ((out '()))
    (labels ((walk (pn)
               (if (member (sp:node-kind pn) '(:comment :block-comment))
                   (push pn out)
                   (mapc #'walk (sp:node-children pn)))))
      (mapc #'walk (sp:source-forms source)))
    (sort out #'< :key #'sp:node-start)))

(defstruct (span-builder (:constructor make-span-builder (text tmap cmap)))
  text tmap cmap (used (make-hash-table :test 'eq)) (raw (make-hash-table :test 'eq))
  (raw-starts nil)
  (comments nil))

(defun bit-map (text source comments)
  "(values TRIVIA COMMENT): a bit per character — trivia is whitespace
   outside every token, or inside a comment."
  (let ((tm (make-array (length text) :element-type 'bit :initial-element 0))
        (cm (make-array (length text) :element-type 'bit :initial-element 0)))
    (loop for i below (length text)
          when (member (char text i) '(#\Space #\Tab #\Newline #\Return #\Page))
            do (setf (aref tm i) 1))
    (labels ((walk (pn)
               (case (sp:node-kind pn)
                 ((:comment :block-comment))
                 ((:token :string :char :dispatch :label-ref :error)
                  (fill tm 0 :start (sp:node-start pn) :end (min (length text) (sp:node-end pn)))
                  (mapc #'walk (sp:node-children pn)))
                 (t (mapc #'walk (sp:node-children pn))))))
      (mapc #'walk (sp:source-forms source)))
    (dolist (c comments)
      (fill tm 1 :start (sp:node-start c) :end (min (length text) (sp:node-end c)))
      (fill cm 1 :start (sp:node-start c) :end (min (length text) (sp:node-end c))))
    (values tm cm)))

(defun node-pn (n)
  (or (car (node-origin n)) (and *node-pn* (gethash n *node-pn*))))

(defun compatible-p (node pn text)
  "Can origin-less atom NODE be the parse node PN of TEXT? A number only a
   token that READS as one (or a #x… dispatch): until 2026-10-06 any
   token would do, and in (max 0 x) the integer 0 took the dropped head
   token `max' — the bytes law held, the atom's text was wrong."
  (let ((tag (node-tag node)) (kind (sp:node-kind pn)))
    (cond ((member tag '("string" "docstring") :test #'string=) (eq kind :string))
          ((string= tag "character") (eq kind :char))
          ((member tag '("integer" "float" "ratio" "number") :test #'string=)
           ;; the token must READ as this number: any #x… once took any
           ;; integer (#xBF held 65535, scaffold.lisp); only a token that
           ;; can be nothing but a number is read (NUMBER-TEXT-VALUE), so
           ;; no symbol is interned into the caller's package (internal record of 2026-11-19)
           (and (member kind '(:token :dispatch))
                (let ((v (number-text-value pn (subseq text (sp:node-start pn) (sp:node-end pn)))))
                  (and (numberp v)
                       (equal (princ-to-string v)
                              (cdr (assoc "value" (node-attributes-alist node) :test #'string=)))))))
          ((string= tag "symbol") (or (and (eq kind :token) (equal (sp:node-name pn) "NIL"))
                                      (and (eq kind :list) (null (sp:node-children pn)))))
          (t (eq kind :dispatch)))))

(defun alignable-children (pn)
  "PN's children, a dotted tail list's spliced in: (a . (b c)) is (a b c)
   to the lexer, so B and C are elements of the outer form. The head is
   collected and the tail appended after the loop, never by LOOP's APPEND X
   AND DO (LOOP-FINISH): SBCL 2.6.11 compiles that clause without the append
   (SB-IMPL::COPY-LIST-TO declared FLUSHABLE; internal record of 2026-12-08's REPORT and its
   sbcl-2.6.11-loop-append-repro.lisp), and lost the tail (decision of 2026-12-08)."
  (let ((tail '()))
    (append (loop for (c . more) on (sp:node-children pn)
                  when (and more (eq (sp:node-kind c) :token) (null (sp:node-package c))
                            (equal (sp:node-name c) ".") (eq (sp:node-kind (first more)) :list))
                    do (setf tail (alignable-children (first more)))
                       (loop-finish)
                  collect c)
            tail)))

(defun assign-raw-spans (b root)
  (let ((all '()))
    (labels ((collect (n) (push n all) (mapc #'collect (node-children n))))
      (collect root))
    (dolist (n all)
      (let ((pn (node-pn n)))
        (when pn (setf (gethash pn (span-builder-used b)) t
                       (gethash n (span-builder-raw b)) (cons (sp:node-start pn) (sp:node-end pn))))))
    ;; in document order, each spanned element a lower bound: an atom
    ;; aligns only after it — a dropped head NIL is compatible with an
    ;; element NIL in (nil bindings nil body)
    (labels ((owned-atoms (n)
               (loop for c in (node-children n)
                     append (cond ((node-pn c) (list (cons :bound (sp:node-end (node-pn c)))))
                                  ((typep c 'code-atom) (list c))
                                  (t (owned-atoms c))))))
      (dolist (owner all)
        (let ((pn (node-pn owner)))
          (when pn
            (let ((cands (remove-if (lambda (c) (or (gethash c (span-builder-used b))
                                                    (member (sp:node-kind c) '(:comment :block-comment))))
                                    (alignable-children pn))))
              (dolist (atom (owned-atoms owner))
                (if (consp atom)
                    (setf cands (remove-if (lambda (c) (< (sp:node-start c) (cdr atom))) cands))
                    (let ((hit (position-if (lambda (c) (compatible-p atom c (span-builder-text b))) cands)))
                      (when hit
                        (let ((c (nth hit cands)))
                          (setf (gethash atom (span-builder-raw b)) (cons (sp:node-start c) (sp:node-end c))
                                (gethash c (span-builder-used b)) t)
                          (setf cands (nthcdr (1+ hit) cands))))))))))))))

(defun prev-token-end (b pos)
  (loop for i downfrom (1- pos) to 0
        when (zerop (aref (span-builder-tmap b) i)) return (1+ i)
        finally (return 0)))

(defun next-token-start (b pos)
  (let ((n (length (span-builder-text b))))
    (loop for i from pos below n
          when (zerop (aref (span-builder-tmap b) i)) return i
          finally (return n))))

(defun in-comment-p (b i) (= 1 (aref (span-builder-cmap b) i)))

(defun trailing-end (b pos)
  (let ((text (span-builder-text b)) (limit (next-token-start b pos)))
    (loop for i from pos below limit
          when (and (char= (char text i) #\Newline) (not (in-comment-p b i)))
            return (1+ i)
          finally (return limit))))

(defun leading-start (b pos)
  (let* ((text (span-builder-text b))
         (prev (prev-token-end b pos))
         (from (min (if (zerop prev) 0 (trailing-end b prev)) pos))
         (cut from))
    (loop with line-start = from and blank = t
          for i from from below pos
          for c = (char text i)
          do (cond ((and (char= c #\Newline) (not (in-comment-p b i)))
                    (when (and blank (or (> i line-start) (> i from))) (setf cut (1+ i)))
                    (setf line-start (1+ i) blank t))
                   ((or (in-comment-p b i) (not (member c '(#\Space #\Tab #\Return #\Page))))
                    (setf blank nil))))
    cut))

(defun has-comment-p (b from to)
  (loop for i from from below to thereis (in-comment-p b i)))

(defun owned-span (b raw)
  (if (eq *projection-mutant* :no-ownership)
      raw
      (owned-span-1 b raw)))

(defun file-comment-p (text pn)
  "A ;;;; comment — exactly four semicolons: about the FILE, by the Lisp
   comment convention, wherever it stands; never a definition's leading
   trivia. tools/citation-document.lisp's PLACEMENT says the same, and the
   two disagreed on the only two such citations over src/ (2026-10-06)."
  (and (eq (sp:node-kind pn) :comment)
       (let ((i (sp:node-start pn)))
         (and (< (+ i 3) (length text)) (string= ";;;;" (subseq text i (+ i 4)))
              (or (>= (+ i 4) (length text)) (char/= (char text (+ i 4)) #\;))))))

(defun past-file-comments (b ls s)
  "LS moved past every ;;;; comment in [LS, S): leading ownership starts
   after the last one."
  (let ((text (span-builder-text b)))
    (when (eq *projection-mutant* :file-comments-lead) (return-from past-file-comments ls))
    (dolist (c (span-builder-comments b) ls)
      (when (and (>= (sp:node-start c) ls) (< (sp:node-start c) s) (file-comment-p text c))
        (setf ls (min s (sp:node-end c)))))))

(defun owned-span-1 (b raw)
  (let* ((s (next-token-start b (car raw))) (e (prev-token-end b (cdr raw)))
         (ls (past-file-comments b (leading-start b s) s)) (te (trailing-end b e)))
    (cons (if (has-comment-p b ls s) ls s)
          (if (has-comment-p b e te) te e))))

(defun raw-start-p (b pos)
  "Does some node of B's tree have its raw span starting at POS?"
  (gethash pos (or (span-builder-raw-starts b)
                   (setf (span-builder-raw-starts b)
                         (let ((h (make-hash-table)))
                           (maphash (lambda (k v) (declare (ignore k)) (setf (gethash (car v) h) t))
                                    (span-builder-raw b))
                           h)))))

(defun head-token-pn (b n)
  "The parse node of N's first token when no node holds it — the builder
   kept it only as an attribute — or NIL. HOLDS is by raw span over the
   whole tree (RAW-START-P): a number, a character or NIL is ALIGNED to its
   token, never built from it, and a cond clause's test token sits inside a
   `test' wrapper, not as a child; checks by origin, then by child, gave
   (10856 0 …) and (t …) heads over tokens already held (2026-10-06)."
  (let ((pn (node-pn n)))
    (when (and pn (eq (sp:node-kind pn) :list))
      (let ((first (find-if-not (lambda (c) (member (sp:node-kind c) '(:comment :block-comment)))
                                (sp:node-children pn))))
        (when (and first (eq (sp:node-kind first) :token)
                   (not (raw-start-p b (sp:node-start first))))
          first)))))

(defun assign-spans (b p n)
  "Store N's owned span and its descendants'; a wrapper spans its spanned
   children; note N's head token (HEAD-TOKEN-PN). Returns N's span or NIL."
  (setf (slot-value n 'head)
        (let ((h (head-token-pn b n)))
          (and h (owned-span b (cons (sp:node-start h) (sp:node-end h))))))
  (let* ((kids (mapcar (lambda (c) (assign-spans b p c)) (node-children n)))
         (raw (gethash n (span-builder-raw b)))
         (span (cond (raw (owned-span b raw))
                     (t (let ((ks (remove nil kids)))
                          (when ks (cons (car (first ks)) (cdr (car (last ks))))))))))
    (when span
      (setf (node-span-start n) (car span) (node-span-end n) (cdr span)))
    (setf (node-projection n) p)
    span))

(defun check-spans (p n)
  "Record children whose spans are out of order or outside N's."
  (when (node-span-start n)
    (let ((cursor (node-span-start n)))
      (dolist (c (node-children n))
        (when (node-span-start c)
          (when (or (< (node-span-start c) cursor) (> (node-span-end c) (node-span-end n)))
            (push (list c (node-span-start c) (node-span-end c) :cursor cursor :parent-end (node-span-end n))
                  (projection-violations p)))
          (setf cursor (max cursor (node-span-end c)))))))
  (mapc (lambda (c) (check-spans p c)) (node-children n)))

(defun project-file (file-node source)
  "Give FILE-NODE's tree its spans over SOURCE's text and seal it."
  (let* ((text (sp:source-text source))
         (comments (comment-pns source))
         (p (make-instance 'projection
              :buffer text
              :cstarts (map 'simple-vector #'sp:node-start comments)
              :cends (map 'simple-vector (lambda (c) (min (length text) (sp:node-end c))) comments))))
    (multiple-value-bind (tm cm) (bit-map text source comments)
      (let ((b (make-span-builder text tm cm)))
        (setf (span-builder-comments b) comments)
        (assign-raw-spans b file-node)
        (dolist (c (node-children file-node)) (assign-spans b p c))))
    (setf (node-span-start file-node) 0 (node-span-end file-node) (length text)
          (node-projection file-node) p)
    (when (eq *projection-mutant* :whole-file)
      (labels ((unspan (n) (setf (node-span-start n) nil (node-span-end n) nil)
                 (mapc #'unspan (node-children n))))
        (mapc #'unspan (node-children file-node))))
    (check-spans p file-node)
    file-node))

;;; ---- the output side: a gap is a slice of the file's octets

(defun projection-octets (p)
  "P's buffer as UTF-8 octets, made once: what a piece document registers,
   so a transform's unchanged regions are slices of the file."
  (or (slot-value p 'octets)
      (setf (slot-value p 'octets)
            (cl-xml-vocabularies/text:encode-string (projection-buffer p)))))

(defmethod nav:node-buffer-slice ((n code-trivia))
  "A live projection's text or comment node is the bytes of its gap: the
   piece sink blits it (PB-BLIT-BUFFER-SLICE) instead of copying it. An
   edited (stale) tree's gaps answer NIL — they are no longer the file."
  (let ((p (node-projection (trivia-parent n))))
    (when (and p (not (projection-stale p)) (not (eq *projection-mutant* :no-slice)))
      (values p (projection-octets p)
              (projection-byte-offset p (text-start n))
              (projection-byte-offset p (text-end n))))))

;;; ---- staying lazy under // (2026-10-06)
;;;
;;; NODE-CHILDREN is the elements of NAV:CHILD-NODES, so a step whose test
;;; can match only elements walks it and never builds a gap; and a node's
;;; span gives its document order without numbering the tree. Measured
;;; before: count(//defun) over src/ made all 872k gap nodes (+90 MB).

(defvar *lazy-paths* t
  "When true, a projected node answers NAV:ELEMENT-CHILDREN from
   NODE-CHILDREN and NAV:NODE-ORDER-KEY from its span. NIL answers as any
   backend does (the default methods): the oracle's A/B, and the way to
   rule these answers out when a query result looks wrong.")

(defmethod nav:element-children ((n code-node))
  (if *lazy-paths* (woven-children n) (call-next-method)))

(defun %node-depth (n)
  (loop for x = (node-parent n) then (node-parent x) while x count t))

(defvar *order-key-mutant* nil
  "Known-bad keys for the oracle: :END (keyed by span end) or :NO-DEPTH.")

(defconstant +spanned-sub+ (* 63 512)
  "SUB of a node with a span (an element or a text/comment gap). A
   ZERO-WIDTH element (an empty wrapper: body, bindings, params with no
   text of their own) sits at the end of its previous spanned sibling,
   before the gap that follows — MIXED-CHILDREN's order — so it takes SUB
   (* 512 k) for the k-th zero-width sibling there, below this. An
   element's attributes take its SUB + 1 + their index: after it, before
   the next zero-width sibling, and before its children (DEPTH + 1).")

(defun %order-key (start depth sub)
  "START (a character offset), DEPTH and SUB as one integer, compared in
   that order: an ancestor and its first descendant may share a START,
   and the shallower comes first; SUB orders what shares both
   (+SPANNED-SUB+)."
  (when (and *lazy-paths* (< depth 4096) (< sub 32768))
    (+ (* (+ (* start 4096) (if (eq *order-key-mutant* :no-depth) 0 depth)) 32768) sub)))

(defun %zero-width-place (n)
  "(values START SUB) for spanless element N: where MIXED-CHILDREN puts it
   among its parent's children — after the previous spanned sibling, the
   K-th zero-width one there — or NIL when the parent has no place."
  (let ((parent (node-parent n)))
    (when parent
      (multiple-value-bind (cursor parent-ok)
          (if (node-span-start parent)
              (values (node-span-start parent) t)
              (let ((s (%zero-width-place parent))) (values s (and s t))))
        (when parent-ok
          (let ((k 0))
            (dolist (c (woven-children parent))
              (cond ((eq c n) (return (values cursor (* 512 (min k 62)))))
                    ((node-span-start c) (setf cursor (node-span-end c) k 0))
                    (t (incf k))))))))))

(defmethod nav:node-order-key ((n code-node))
  (let ((p (live-projection n)) (s (node-span-start n)))
    (when p
      (multiple-value-bind (start sub)
          (if s
              (values (if (eq *order-key-mutant* :end) (node-span-end n) s) +spanned-sub+)
              (%zero-width-place n))
        (when start
          (let ((k (%order-key start (%node-depth n) sub)))
            (when k (values p k))))))))

(defmethod nav:node-order-key ((n code-document))
  (let* ((file (first (node-children n))) (p (and file (live-projection file))))
    (when (and p *lazy-paths*) (values p -1))))

(defmethod nav:node-order-key ((a code-attribute))
  (let ((owner (attr-owner a)))
    (when owner
      (multiple-value-bind (p k) (nav:node-order-key owner)
        (let ((i (and p (position (attr-entry a) (node-attributes-alist owner) :test #'eq))))
          (when (and i (< i 511))
            (values p (+ k 1 i))))))))

(defmethod nav:node-order-key ((n code-trivia))
  (let* ((parent (trivia-parent n)) (p (live-projection parent)))
    (when (and p (node-span-start parent))
      (let ((k (%order-key (text-start n) (1+ (%node-depth parent)) +spanned-sub+)))
        (when k (values p k))))))
