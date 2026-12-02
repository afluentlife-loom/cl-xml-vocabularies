;;;; editor.lisp — editing a Swift file THROUGH its code DOM, losslessly.
;;;; The Swift CodeEditor's surface and guarantees (CodeEditor.swift, the
;;;; Lisp-source editor), over swift-syntax; SwiftSyntaxEditor.swift is the
;;;; port of this file.
;;;;
;;;; THE GUARANTEES:
;;;;   - LOSSLESS. An edit is a splice; only the characters it makes are new.
;;;;     An edit then its undo is the original text.
;;;;   - IDENTITY. Every element has a NodeID (an integer, never reused). A
;;;;     node outside an edit keeps its ID; so does every node containing
;;;;     the edit and the node set-atom / replace changes in place.
;;;;   - THE RE-READ CHECK. After every splice the text is parsed again and
;;;;     the edit is REFUSED — nothing changes — unless the parse is no more
;;;;     damaged than before (no new missing tokens, no new unexpected
;;;;     nodes: swift-syntax is lossless by construction, so damage, not
;;;;     re-read equality, is the integrity question), every node outside the
;;;;     edit is found again under its old parent's counterpart, and nothing
;;;;     new appeared outside the inserted text.
;;;;   - ONE BATCH PER TRANSACTION on the change feed, and one undo step.

(in-package #:cl-xml-vocabularies/swift-dom)

(define-condition swift-edit-refused (error)
  ((reason :initarg :reason :reader refusal-reason)
   (message :initarg :message :reader refusal-message))
  (:report (lambda (c s)
             (format s "swift-edit refused (~(~A~)): ~A" (refusal-reason c) (refusal-message c)))))

(defun refuse (reason fmt &rest args)
  "REASON is one of :unknown-node :not-an-atom :not-a-list :no-span
   :damaged :structure-changed :anchor :unreadable — CodeEditRefusal's."
  (error 'swift-edit-refused :reason reason :message (apply #'format nil fmt args)))

(defstruct (text-splice (:conc-name splice-)) offset removed inserted)

(defstruct (change-batch (:conc-name batch-))
  reason revision splices inserted created retired changed)

(defstruct (entry (:constructor make-entry ()))
  (splices '()) (removed '()) ids-before ids-after (inserted '()) (changed '()))

(defclass swift-editor ()
  ((path :initarg :path :reader editor-path)
   (snapshot :accessor editor-snapshot)
   (ids :accessor editor-ids)                       ; NodeID per element index
   (index-of :accessor editor-index-of :initform (make-hash-table))
   (next-id :accessor editor-next-id :initform 1)
   (revision :accessor editor-revision :initform 0)
   (undo-stack :accessor undo-stack :initform '())
   (redo-stack :accessor redo-stack :initform '())
   (pending :accessor editor-pending :initform nil)
   (observers :accessor editor-observers :initform '())
   (next-observer :accessor next-observer :initform 0)))

(defun %mint (e) (prog1 (editor-next-id e) (incf (editor-next-id e))))

(defun %reindex (e)
  (let ((h (make-hash-table)))
    (loop for id across (editor-ids e) for i from 0 do (setf (gethash id h) i))
    (setf (editor-index-of e) h)))

(defun %read (e text)
  (handler-case (read-swift text :path (editor-path e))
    (error (c) (refuse :unreadable "~A" c))))

(defun make-swift-editor (text &key path)
  (let ((e (make-instance 'swift-editor :path path)))
    (setf (editor-snapshot e) (%read e text))
    (setf (editor-ids e) (coerce (loop repeat (snapshot-count (editor-snapshot e)) collect (%mint e))
                                 'simple-vector))
    (%reindex e)
    e))

(defun open-swift-file (pathname &key (path (file-namestring pathname)))
  (make-swift-editor (uiop:read-file-string pathname :external-format :utf-8) :path path))

(defun editor-text (e) (snapshot-text (editor-snapshot e)))
(defun editor-document (e) (snapshot-document (editor-snapshot e)))

;;; ------------------------------------------------------------------
;;; Identity

(defun editor-id-of (e node)
  (let ((i (gethash node (snapshot-index-of (editor-snapshot e)))))
    (and i (aref (editor-ids e) i))))

(defun editor-node (e id)
  (let ((i (gethash id (editor-index-of e))))
    (and i (selt-node (elt-at (editor-snapshot e) i)))))

(defun editor-contains-p (e id) (and (gethash id (editor-index-of e)) t))

(defun editor-select (e xpath)
  "The elements XPATH selects in the current revision, as NodeIDs."
  (let ((r (swift-query (editor-snapshot e) xpath)))
    (loop for n in (if (listp r) r (coerce r 'list))
          for id = (and (typep n 'nav:slice-node) (editor-id-of e n))
          when id collect id)))

(defun editor-first (e xpath) (first (editor-select e xpath)))

(defun %index (e id)
  (or (gethash id (editor-index-of e))
      (refuse :unknown-node "#~A is not in revision ~A" id (editor-revision e))))

(defun editor-parent (e id)
  (let ((p (elt-parent (editor-snapshot e) (%index e id))))
    (and (>= p 0) (aref (editor-ids e) p))))

(defun editor-children (e id)
  (mapcar (lambda (k) (aref (editor-ids e) k)) (elt-children (editor-snapshot e) (%index e id))))

(defun editor-range (e id)
  "(START . END) of the node's tokens in the text, in characters."
  (let ((s (editor-snapshot e)) (i (%index e id)))
    (cons (elt-start s i) (elt-end s i))))

(defun editor-source (e id)
  (let ((r (editor-range e id))) (subseq (editor-text e) (car r) (cdr r))))

(defun editor-tag (e id) (elt-tag (editor-snapshot e) (%index e id)))

(defun editor-attribute (e name id) (elt-attr (editor-snapshot e) (%index e id) name))

;;; ------------------------------------------------------------------
;;; Edits

(defun %escape-string (value)
  (with-output-to-string (o)
    (loop for c across value
          do (case c
               (#\\ (write-string "\\\\" o))
               (#\" (write-string "\\\"" o))
               (#\Newline (write-string "\\n" o))
               (#\Return (write-string "\\r" o))
               (#\Tab (write-string "\\t" o))
               (t (write-char c o))))))

(defun swift-set-atom (e id value)
  "Set an atom's value, its identity kept: a token's text (it must stay a
   token of its kind), a plain string literal's content (quoted and
   escaped), a number's, a boolean's."
  (let* ((s (editor-snapshot e)) (i (%index e id)) (tag (elt-tag s i)))
    (cond
      ((string= tag "token") (%edit e :replace i value :keep t :keep-tag tag))
      ((string= tag "string")
       (let ((open (find-if (lambda (k) (elt-token-p s k)) (elt-children s i))))
         (unless (and open (equal (elt-attr s open "text") "\""))
           (refuse :not-an-atom "only a plain \"…\" string literal takes a value"))
         (%edit e :replace i (%joined "\"" (%escape-string value) "\"") :keep t :keep-tag tag)))
      ((member tag '("integer" "float" "boolean" "nil") :test #'string=)
       (%edit e :replace i value :keep t :keep-tag tag))
      (t (refuse :not-an-atom "a ~A is not an atom" tag)))))

(defun swift-replace (e id source &key allow-restructure)
  "Replace the node's tokens with SOURCE, in place, its identity kept.
   Refused when existing code would change parents, unless ALLOW-RESTRUCTURE."
  (when (string= source "") (refuse :damaged "a replacement must not be empty: delete the node"))
  (%edit e :replace (%index e id) source :keep t :allow-restructure allow-restructure))

(defun %occurrences (text needle from to)
  (let ((m (length needle)))
    (and (plusp m)
         (loop for k from from to (- to m)
               when (string= needle text :start2 k :end2 (+ k m)) collect k))))

(defun swift-replace-text (e id old new &key allow-restructure)
  "Replace OLD — exactly once inside the node — with NEW."
  (let* ((s (editor-snapshot e)) (i (%index e id))
         (hits (%occurrences (snapshot-text s) old (elt-start s i) (elt-end s i))))
    (unless (= (length hits) 1)
      (if hits
          (refuse :anchor "old text occurs ~D times in the node: ~A" (length hits) old)
          (refuse :anchor "old text not found in the node: ~A" old)))
    (%apply e (make-splice (first hits) (+ (first hits) (length old)) new)
            :allow-restructure allow-restructure)))

(defun swift-insert-before (e id source)
  (%edit e :insert-before (sibling-of (editor-snapshot e) (%index e id)) source))

(defun swift-insert-after (e id source)
  (%edit e :insert-after (sibling-of (editor-snapshot e) (%index e id)) source))

(defun swift-delete (e id)
  (%edit e :delete (sibling-of (editor-snapshot e) (%index e id)) ""))

(defun swift-append (e id source)
  "Append SOURCE as the last element of the node's collection (see
   RESOLVE-LIST): after its last element, or into an empty one."
  (let* ((s (editor-snapshot e)) (i (%index e id))
         (list (or (resolve-list s i)
                   (refuse :not-a-list "a ~A has no collection to append to" (elt-tag s i))))
         (last (car (last (elt-syntax-children s list)))))
    (if last
        (%edit e :insert-after last source)
        (%apply e (or (append-splice s list source)
                      (refuse :not-a-list "no place to append in the empty ~A" (elt-kind s list)))))))

(defun swift-set-property (e key source id)
  "In a call (or anything whose collection is an argument list), make the
   argument labelled KEY's value SOURCE: replaced in place, or `KEY: SOURCE'
   appended when there is none."
  (let* ((s (editor-snapshot e)) (i (%index e id))
         (list (resolve-list s i)))
    (unless (and list (string= (elt-kind s list) "labeledExprList"))
      (refuse :not-a-list "a ~A has no argument list" (elt-tag s i)))
    (let ((arg (find-if (lambda (k) (equal (elt-attr s k "label") key))
                        (elt-syntax-children s list))))
      (if arg
          (swift-replace e (aref (editor-ids e) (first (elt-syntax-children s arg))) source)
          (swift-append e (aref (editor-ids e) list) (%joined key ": " source))))))

;;; ------------------------------------------------------------------
;;; Transactions, undo, the feed

(defun swift-transaction (e thunk)
  "Run THUNK's edits as ONE transaction: one batch on the feed, one undo
   step. A non-local exit undoes every edit THUNK made. Returns the batch,
   or NIL when THUNK changed nothing."
  (when (editor-pending e)
    (incf (car (editor-pending e)))
    (unwind-protect (funcall thunk e) (decf (car (editor-pending e))))
    (return-from swift-transaction nil))
  (let* ((start (list (editor-snapshot e) (editor-ids e) (editor-index-of e)
                      (editor-revision e) (editor-next-id e)))
         (entry (make-entry))
         (ok nil))
    (setf (entry-ids-before entry) (editor-ids e)
          (entry-ids-after entry) (editor-ids e))
    (setf (editor-pending e) (list 0 entry))
    (unwind-protect
         (progn (funcall thunk e) (setf ok t))
      (unless ok
        (destructuring-bind (snap ids index rev next) start
          (setf (editor-snapshot e) snap (editor-ids e) ids (editor-index-of e) index
                (editor-revision e) rev (editor-next-id e) next)))
      (setf (editor-pending e) nil))
    (when (entry-splices entry)
      (setf (entry-ids-after entry) (editor-ids e))
      (let ((live (editor-index-of e)))
        (setf (entry-inserted entry) (remove-if-not (lambda (id) (gethash id live)) (entry-inserted entry))
              (entry-changed entry) (remove-if-not (lambda (id) (gethash id live)) (entry-changed entry))))
      (push entry (undo-stack e))
      (setf (redo-stack e) '())
      (let ((batch (%make-batch e :edit entry t)))
        (%publish e batch)
        batch))))

(defmacro with-swift-transaction ((editor) &body body)
  `(swift-transaction ,editor (lambda (,editor) (declare (ignorable ,editor)) ,@body)))

(defun swift-can-undo-p (e) (and (null (editor-pending e)) (undo-stack e) t))
(defun swift-can-redo-p (e) (and (null (editor-pending e)) (redo-stack e) t))

(defun %replace-range (text from to insert)
  (%joined (subseq text 0 from) insert (subseq text to)))

(defun swift-undo (e)
  (when (swift-can-undo-p e)
    (let ((entry (pop (undo-stack e))) (text (editor-text e)))
      (loop for sp in (reverse (entry-splices entry))
            for removed in (reverse (entry-removed entry))
            do (setf text (%replace-range text (splice-from sp)
                                          (+ (splice-from sp) (length (splice-insert sp))) removed)))
      (%restore e text (entry-ids-before entry))
      (push entry (redo-stack e))
      (let ((batch (%make-batch e :undo entry nil))) (%publish e batch) batch))))

(defun swift-redo (e)
  (when (swift-can-redo-p e)
    (let ((entry (pop (redo-stack e))) (text (editor-text e)))
      (loop for sp in (entry-splices entry)
            do (setf text (%replace-range text (splice-from sp) (splice-to sp) (splice-insert sp))))
      (%restore e text (entry-ids-after entry))
      (push entry (undo-stack e))
      (let ((batch (%make-batch e :redo entry t))) (%publish e batch) batch))))

(defun swift-observe (e handler)
  "Call HANDLER with every batch, after it is applied. Returns a function
   that ends the registration."
  (let ((key (next-observer e)))
    (incf (next-observer e))
    (setf (editor-observers e) (append (editor-observers e) (list (cons key handler))))
    (lambda () (setf (editor-observers e) (remove key (editor-observers e) :key #'car)))))

;;; ------------------------------------------------------------------
;;; The machinery

(defun %edit (e op i content &key keep keep-tag allow-restructure)
  (%apply e (span-splice (editor-snapshot e) op i content)
          :keep (and keep i) :keep-tag keep-tag :allow-restructure allow-restructure))

(defun %apply (e splice &key keep keep-tag allow-restructure)
  "Apply SPLICE: re-read, check, commit — or refuse with nothing changed."
  (let* ((old (editor-snapshot e))
         (removed (subseq (snapshot-text old) (splice-from splice) (splice-to splice)))
         (new (%read e (%replace-range (snapshot-text old) (splice-from splice) (splice-to splice)
                                       (splice-insert splice)))))
    (when (or (> (snapshot-missing new) (snapshot-missing old))
              (> (snapshot-unexpected new) (snapshot-unexpected old)))
      (refuse :damaged "the edit leaves the text damaged: ~D missing token~:P, ~D unexpected (before: ~D, ~D)"
              (snapshot-missing new) (snapshot-unexpected new)
              (snapshot-missing old) (snapshot-unexpected old)))
    (multiple-value-bind (map containing) (%match old new splice keep keep-tag allow-restructure)
      ;; commit
      (let* ((before (editor-ids e))
             (n (snapshot-count new))
             (new-ids (make-array n :initial-element nil))
             (made (make-hash-table))
             (created '()) (inserted '()))
        (maphash (lambda (o k) (setf (aref new-ids k) (aref before o))) map)
        (dotimes (k n)
          (unless (aref new-ids k)
            (let ((id (%mint e)))
              (setf (aref new-ids k) id (gethash k made) t)
              (push id created)
              (let ((p (elt-parent new k)))
                (when (and (>= p 0) (not (gethash p made))) (push id inserted))))))
        (setf created (nreverse created) inserted (nreverse inserted))
        (setf (editor-snapshot e) new
              (editor-ids e) (coerce new-ids 'simple-vector))
        (%reindex e)
        (incf (editor-revision e))
        (let ((retired (loop for o below (length before)
                             unless (nth-value 1 (gethash o map)) collect (aref before o)))
              (changed (remove-duplicates
                        (append (list (aref before 0))
                                (mapcar (lambda (o) (aref before o)) containing)
                                (and keep (nth-value 1 (gethash keep map)) (list (aref before keep))))
                        :from-end t))
              (ts (make-text-splice :offset (splice-from splice) :removed removed
                                    :inserted (splice-insert splice))))
          (if (editor-pending e)
              (let ((entry (second (editor-pending e))))
                (setf (entry-splices entry) (append (entry-splices entry) (list splice))
                      (entry-removed entry) (append (entry-removed entry) (list removed))
                      (entry-inserted entry) (append (entry-inserted entry) inserted)
                      (entry-changed entry) (append (entry-changed entry)
                                                    (remove-if (lambda (id) (member id (entry-changed entry)))
                                                               changed))
                      (entry-ids-after entry) (editor-ids e))
                (make-change-batch :reason :edit :revision (editor-revision e) :splices (list ts)
                                   :inserted inserted :created created :retired retired :changed changed))
              (let ((entry (make-entry)))
                (setf (entry-splices entry) (list splice) (entry-removed entry) (list removed)
                      (entry-ids-before entry) before (entry-ids-after entry) (editor-ids e)
                      (entry-inserted entry) inserted (entry-changed entry) changed)
                (push entry (undo-stack e))
                (setf (redo-stack e) '())
                (let ((batch (%make-batch e :edit entry t)))
                  (%publish e batch)
                  batch))))))))

(defun %same-attributes-p (old o new k)
  (equal (selt-attributes (elt-at old o)) (selt-attributes (elt-at new k))))

(defun %describe (s i)
  (let ((name (or (elt-attr s i "name") (elt-attr s i "text") (elt-attr s i "value")))
        (text (subseq (snapshot-text s) (elt-start s i) (min (elt-end s i) (+ (elt-start s i) 40)))))
    (format nil "~A~@[[~A]~] «~A»" (elt-tag s i) name text)))

(defun %match (old new sp keep keep-tag &optional allow-restructure)
  "The re-read check, and identity: OLD index → NEW index for every node
   that survives, and the old nodes that contain the edit. Refuses unless
   every node outside the splice is found again (its range shifted past
   the splice, its tag and attributes), every node containing it is found
   by its start, shifted end and tag, every surviving node's parent is its
   old parent's counterpart, and every new node lies in the inserted text.
   KEEP's chain — it and its ancestors over exactly its range — is matched
   to the new nodes over exactly the inserted text, outermost first, while
   the tags agree; KEEP itself to the next."
  (let* ((from (splice-from sp)) (to (splice-to sp))
         (delta (- (length (splice-insert sp)) (- to from)))
         (lo from) (hi (+ from (length (splice-insert sp))))
         (by-key (make-hash-table :test 'equal))
         (used (make-hash-table))
         (map (make-hash-table))
         (containing '())
         (chain '()))
    (loop for k from (1- (snapshot-count new)) downto 0
          do (push k (gethash (list (elt-start new k) (elt-end new k) (elt-tag new k)) by-key)))
    (labels ((take (start end tag &optional (accept (constantly t)))
               (let ((k (find-if (lambda (k) (and (not (gethash k used)) (funcall accept k)))
                                 (gethash (list start end tag) by-key))))
                 (when k (setf (gethash k used) t))
                 k))
             (refuse-structure (fmt &rest args)
               (apply #'refuse :structure-changed fmt args))
             (edge-match (o &key start end)
               ;; a node at the edge of the edit, one end fixed, the other
               ;; now in the inserted text: it grew over what was inserted
               ;; there, or lost what was removed
               (let ((k (loop for k below (snapshot-count new)
                              when (and (not (gethash k used))
                                        (string= (elt-tag new k) (elt-tag old o))
                                        (if start
                                            (and (= (elt-start new k) start)
                                                 (<= lo (elt-end new k) hi))
                                            (and (= (elt-end new k) end)
                                                 (<= lo (elt-start new k) hi))))
                                return k)))
                 (when k (setf (gethash k used) t))
                 k)))
      (setf (gethash 0 map) 0 (gethash 0 used) t)
      (when keep
        (let ((rs (elt-start old keep)) (re (elt-end old keep)))
          (loop for a = keep then (elt-parent old a)
                while (and (> a 0) (= (elt-start old a) rs) (= (elt-end old a) re))
                do (push a chain))))
      (loop for o from 1 below (snapshot-count old)
            for rs = (elt-start old o) for re = (elt-end old o)
            unless (member o chain)
              do (flet ((same (k) (%same-attributes-p old o new k))
                        (found (k &optional changed)
                          (setf (gethash o map) k)
                          (when changed (push o containing))))
                   (cond
                     ;; an empty node at an edge of the splice: before it or after it
                     ((and (= rs re) (or (= rs from) (= rs to)))
                      (let ((k (or (and (= rs from) (take rs re (elt-tag old o) #'same))
                                   (and (= rs to) (take (+ rs delta) (+ re delta) (elt-tag old o) #'same)))))
                        (when k (found k))))
                     ;; wholly before, wholly after: found where it was, as it was
                     ((< re from)
                      (let ((k (take rs re (elt-tag old o) #'same)))
                        (if k (found k)
                            (refuse-structure "~A outside the edit is not found again" (%describe old o)))))
                     ((> rs to)
                      (let ((k (take (+ rs delta) (+ re delta) (elt-tag old o) #'same)))
                        (if k (found k)
                            (refuse-structure "~A outside the edit is not found again" (%describe old o)))))
                     ;; containing the edit: its start, its shifted end (a
                     ;; node an insertion only touches does not contain it)
                     ((and (<= rs from) (>= re to) (or (< rs from) (> re to))
                           (/= re from) (/= rs to))
                      (let ((k (take rs (+ re delta) (elt-tag old o))))
                        (if k (found k t)
                            (refuse-structure "~A, which contains the edit, is not found again"
                                              (%describe old o)))))
                     ;; reaching INTO the splice from before it, or touching it:
                     ;; the same start, its end now somewhere in the inserted
                     ;; text (an argument gaining or losing its trailing comma)
                     ((< rs from)
                      (let ((k (or (and (= re from) (take rs re (elt-tag old o) #'same))
                                   (edge-match o :start rs))))
                        (cond ((null k)
                               (refuse-structure "~A, at the edge of the edit, is not found again"
                                                 (%describe old o)))
                              ((and (= re from) (= (elt-end new k) re)) (found k))
                              (t (found k t)))))
                     ;; reaching into it from after it, or touching it
                     ((> re to)
                      (let ((k (or (and (= rs to) (take (+ rs delta) (+ re delta) (elt-tag old o) #'same))
                                   (edge-match o :end (+ re delta)))))
                        (cond ((null k)
                               (refuse-structure "~A, at the edge of the edit, is not found again"
                                                 (%describe old o)))
                              ((and (= rs to) (= (elt-start new k) (+ rs delta))) (found k))
                              (t (found k t)))))
                     ((and (= rs from) (= re to) (null keep))
                      ;; exactly the edited text, with no node kept: it
                      ;; contains the edit when it is found again
                      (let ((k (take rs (+ re delta) (elt-tag old o))))
                        (when k (found k t))))
                     ;; else inside the splice: retired
                     )))
      (when keep
        (let ((exact (loop for k below (snapshot-count new)
                           when (and (not (gethash k used)) (= (elt-start new k) lo) (= (elt-end new k) hi))
                             collect k))
              (outer (butlast chain)))
          (loop for c in outer
                while (and exact (string= (elt-tag new (first exact)) (elt-tag old c)))
                do (let ((k (pop exact)))
                     (setf (gethash k used) t (gethash c map) k)
                     (push c containing)))
          (let ((k (first exact)))
            (when (and k keep-tag
                       (or (string/= (elt-tag new k) keep-tag)
                           (and (string= keep-tag "token")
                                (not (equal (elt-attr new k "kind") (elt-attr old keep "kind"))))))
              (setf k nil))
            (unless k
              (refuse (if keep-tag :not-an-atom :structure-changed)
                      "the new text does not read as one ~A in the node's place"
                      (or keep-tag "node")))
            (setf (gethash k used) t (gethash keep map) k))))
      ;; the same nesting outside the edit (a node of KEEP's chain that was
      ;; not kept may be stepped over: KEEP took its place)
      (maphash (lambda (o k)
                 (when (and (> o 0) (not allow-restructure))
                   (let ((a (elt-parent old o)))
                     (loop while (and (not (nth-value 1 (gethash a map))) (member a chain))
                           do (setf a (elt-parent old a)))
                     (unless (and (nth-value 1 (gethash a map)) (= (gethash a map) (elt-parent new k)))
                       (refuse-structure "~A is no longer where it was: the edit changes the nesting of existing code"
                                         (%describe old o))))))
               map)
      ;; nothing new outside the inserted text
      (loop for k below (snapshot-count new)
            unless (or (gethash k used) (and (>= (elt-start new k) lo) (<= (elt-end new k) hi)))
              do (refuse-structure "~A appeared outside the inserted text" (%describe new k)))
      (values map (sort containing #'<)))))

(defun %restore (e text ids)
  (let ((new (%read e text)))
    (unless (= (snapshot-count new) (length ids))
      (refuse :structure-changed "the restored text reads as ~D nodes, not ~D"
              (snapshot-count new) (length ids)))
    (setf (editor-snapshot e) new (editor-ids e) ids)
    (%reindex e)
    (incf (editor-revision e))))

(defun %make-batch (e reason entry forward)
  (let* ((before (entry-ids-before entry)) (after (entry-ids-after entry))
         (bset (make-hash-table)) (aset (make-hash-table)))
    (loop for id across before do (setf (gethash id bset) t))
    (loop for id across after do (setf (gethash id aset) t))
    (let* ((made (loop for id across after unless (gethash id bset) collect id))
           (gone (loop for id across before unless (gethash id aset) collect id))
           (splices
             (if forward
                 (mapcar (lambda (sp r) (make-text-splice :offset (splice-from sp) :removed r
                                                          :inserted (splice-insert sp)))
                         (entry-splices entry) (entry-removed entry))
                 (reverse (mapcar (lambda (sp r) (make-text-splice :offset (splice-from sp)
                                                                   :removed (splice-insert sp) :inserted r))
                                  (entry-splices entry) (entry-removed entry)))))
           (inserted
             (if forward
                 (entry-inserted entry)
                 ;; the roots of what comes back: retired nodes whose parent stayed
                 (let ((back (make-hash-table)) (s (editor-snapshot e)) (ids (editor-ids e)))
                   (dolist (id gone) (setf (gethash id back) t))
                   (loop for id across before for k from 0
                         when (and (gethash id back)
                                   (let ((p (elt-parent s k)))
                                     (and (>= p 0) (not (gethash (aref ids p) back)))))
                           collect id)))))
      (make-change-batch :reason reason :revision (editor-revision e) :splices splices
                         :inserted inserted
                         :created (if forward made gone) :retired (if forward gone made)
                         :changed (entry-changed entry)))))

(defun %publish (e batch)
  (loop for (nil . h) in (editor-observers e) do (funcall h batch)))
