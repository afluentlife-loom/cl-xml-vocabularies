;;;; canonical-piece.lisp — the canonical piece document, version 1
;;;;
;;;; One XDM document tree as bytes every engine writes alike: the CL,
;;;; Swift and Rust engines each write it from their own store and read it
;;;; into their own store, and the parity matrix compares the bytes
;;;; (docs/canonical-piece-document.xhtml, the size-contracts item's
;;;; parity section, 2026-10-22).
;;;;
;;;; The WRITER walks the navigator protocol, so it writes any store this
;;;; engine has (the scaffold a parse makes, the piece table a transform
;;;; makes, an STP tree) and the bytes say what the store HOLDS: two text
;;;; runs a store failed to merge are written as two, and a reader refuses
;;;; them. The READER verifies everything first (DECODE-CANONICAL-PIECE)
;;;; and only then builds, through the piece builder: the one owner of
;;;; piece-document construction.

(defpackage #:cl-xml-vocabularies/canonical-piece
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom))
  (:export #:canonical-magic #:canonical-version #:canonical-convention
           #:write-canonical-piece #:decode-canonical-piece
           #:read-canonical-piece #:canonical-piece-xml
           #:canonical-piece-refused #:canonical-piece-refused-reason
           #:canonical-piece-refused-detail
           #:canonical-piece-first-difference
           #:cp-names #:cp-kinds #:cp-parents #:cp-name-ids #:cp-offsets
           #:cp-lengths #:cp-namespaces #:cp-content #:cp-octets
           #:canonical-piece-text))

(in-package #:cl-xml-vocabularies/canonical-piece)

;;; ── The constants of the format (docs/canonical-piece-document.xhtml section 3)

(defun canonical-magic ()
  "The eight octets every canonical piece document begins with: the PNG
   idiom, so a 7-bit or line-end-translating transfer is detected."
  (make-array 8 :element-type '(unsigned-byte 8)
                :initial-contents '(#x89 #x58 #x50 #x44 #x0D #x0A #x1A #x0A)))

(defun canonical-version () 1)

(defun canonical-convention ()
  "The counting convention version 1 records (the size-contracts item's
   xdm-nodes/1)."
  "xdm-nodes/1")

(defconstant +none+ #xFFFFFFFF)

(defun %kind-code (node-type)
  "The DOM node-type code the format records for a navigator NODE-TYPE."
  (ecase node-type
    (:document 9) (:element 1) (:attribute 2) (:text 3)
    (:processing-instruction 7) (:comment 8)))

;;; ── Octets

(defun %octets (string)
  (cl-xml-vocabularies/text:encode-string string))

(defun %out ()
  (make-array 1024 :element-type '(unsigned-byte 8) :adjustable t
                   :fill-pointer 0))

(defun %put-octets (out octets)
  (loop for b across octets do (vector-push-extend b out)))

;;; ── The writer

(defstruct (writer (:conc-name w-))
  (records (make-array 0 :element-type '(unsigned-byte 32) :adjustable t
                         :fill-pointer 0))
  (names (make-hash-table :test 'equal))
  (name-list (make-array 0 :adjustable t :fill-pointer 0))
  (namespaces '())
  (content (%out))
  (scopes (make-hash-table :test 'eq)))

(defun %w-count (w)
  (floor (fill-pointer (w-records w)) 5))

(defun %w-name-id (w prefix uri local)
  (let ((key (list prefix uri local)))
    (or (gethash key (w-names w))
        (progn (vector-push-extend key (w-name-list w))
               (setf (gethash key (w-names w))
                     (1- (fill-pointer (w-name-list w))))))))

(defun %w-record (w kind parent name-id string)
  "Append one node record; its content offset is the running total."
  (let ((index (%w-count w))
        (offset (fill-pointer (w-content w)))
        (octets (if string (%octets string) #())))
    (%put-octets (w-content w) octets)
    (dolist (v (list kind parent name-id offset (length octets)))
      (vector-push-extend v (w-records w)))
    index))

(defun %split-qname (qname)
  "(prefix . local) of a lexical QName."
  (let ((colon (position #\: qname)))
    (if colon
        (cons (subseq qname 0 colon) (subseq qname (1+ colon)))
        (cons "" qname))))

(defun %node-name-id (w node)
  (let ((prefix (car (%split-qname (or (nav:qualified-name node) ""))))
        (uri (or (nav:namespace-uri node) ""))
        (local (nav:local-name node)))
    (%w-name-id w prefix uri local)))

(defun %scope (w node)
  "NODE's in-scope namespaces (XDM 3.1 §6.2.4) as a prefix-sorted alist,
   the xml prefix and unbound prefixes left out: an `xmlns=\"\"' nearer
   than a default declaration shadows it, and then the default is not in
   scope at all. Memoised on the raw scope object the store shares."
  (let ((raw (nav:in-scope-namespace-bindings node)))
    (or (gethash raw (w-scopes w))
        (setf (gethash raw (w-scopes w))
              (let ((seen '()))
                (loop for (p . u) in raw
                      for prefix = (or p "")
                      unless (or (string= prefix "xml")
                                 (assoc prefix seen :test #'string=))
                        do (push (cons prefix (or u "")) seen))
                (sort (remove "" seen :key #'cdr :test #'string=)
                      #'string< :key #'car))))))

(defun %scope-difference (parent-scope scope)
  "The namespace table's entries for an element (canonical-piece-document
   section 5): each binding in SCOPE not bound the same in PARENT-SCOPE, and each
   prefix PARENT-SCOPE binds that SCOPE does not, as (prefix . \"\"). Sorted
   by prefix; codepoint order is UTF-8 octet order."
  (sort (nconc (loop for (p . u) in scope
                     unless (equal u (cdr (assoc p parent-scope :test #'string=)))
                       collect (cons p u))
               (loop for (p . nil) in parent-scope
                     unless (assoc p scope :test #'string=)
                       collect (cons p "")))
        #'string< :key #'car))

(defun %w-node (w node parent parent-scope)
  (ecase (nav:node-type node)
    (:element
     (let ((index (%w-record w 1 parent (%node-name-id w node) nil))
           (scope (%scope w node)))
       (loop for (p . u) in (%scope-difference parent-scope scope)
             do (push (list index p u) (w-namespaces w)))
       (dolist (a (nav:attributes node))
         (%w-record w 2 index (%node-name-id w a) (nav:string-value a)))
       (dolist (c (nav:child-nodes node))
         (%w-node w c index scope))))
    (:text (%w-record w 3 parent +none+ (nav:string-value node)))
    (:comment (%w-record w 8 parent +none+ (nav:string-value node)))
    (:processing-instruction
     (%w-record w 7 parent (%w-name-id w "" "" (nav:local-name node))
                (nav:string-value node)))))

(defun %assemble (w)
  "W's tables as one octet array of exactly the size they add up to,
   allocated once: the writer knows its counts before it writes, which is
   the size contract applied to itself (a 53 MB corpus document's 160 MB
   of canonical bytes were three growing copies before, 2026-10-22)."
  (let* ((names (map 'list (lambda (n) (mapcar #'%octets n)) (w-name-list w)))
         (namespaces (mapcar (lambda (e) (list (first e) (%octets (second e)) (%octets (third e))))
                             (reverse (w-namespaces w))))
         (convention (%octets (canonical-convention)))
         (content (w-content w))
         (records (w-records w))
         (size (+ 8 4 4 (length convention) 16
                  (loop for n in names sum (+ 12 (reduce #'+ n :key #'length)))
                  (* 4 (length records))
                  (loop for (nil p u) in namespaces sum (+ 12 (length p) (length u)))
                  (length content)))
         (out (make-array size :element-type '(unsigned-byte 8)))
         (pos 0))
    (labels ((u32 (n)
               (dotimes (i 4)
                 (setf (aref out pos) (ldb (byte 8 (* 8 i)) n))
                 (incf pos)))
             (octets (o)
               (replace out o :start1 pos)
               (incf pos (length o)))
             (str (o) (u32 (length o)) (octets o)))
      (octets (canonical-magic))
      (u32 (canonical-version))
      (str convention)
      (u32 (%w-count w))
      (u32 (length names))
      (u32 (length namespaces))
      (u32 (length content))
      (dolist (n names) (mapc #'str n))
      (loop for v across records do (u32 v))
      (loop for (e p u) in namespaces do (u32 e) (str p) (str u))
      (octets content))
    (assert (= pos size) () "canonical piece: wrote ~d octets of ~d claimed" pos size)
    out))

(defun write-canonical-piece (document)
  "DOCUMENT, a document node of any store the navigator reads, as a
   canonical piece document (docs/canonical-piece-document.xhtml): an
   octet vector. The bytes record the store as it is — see the file
   header."
  (unless (eq (nav:node-type document) :document)
    (error "write-canonical-piece: ~S is not a document node" document))
  (let ((w (make-writer)))
    (%w-record w 9 +none+ +none+ nil)
    (dolist (c (nav:child-nodes document))
      (%w-node w c 0 '()))
    (%assemble w)))

;;; ── The reader: decode and verify (section 6), then build

(define-condition canonical-piece-refused (error)
  ((reason :initarg :reason :reader canonical-piece-refused-reason)
   (detail :initarg :detail :reader canonical-piece-refused-detail))
  (:report (lambda (c s)
             (format s "canonical piece document refused: ~a (~a)"
                     (canonical-piece-refused-reason c)
                     (canonical-piece-refused-detail c)))))

(defun %refuse (reason fmt &rest args)
  (error 'canonical-piece-refused :reason reason
                                  :detail (apply #'format nil fmt args)))

(defstruct (canonical-piece (:conc-name cp-))
  names                                 ; vector of (prefix uri local)
  kinds parents name-ids offsets lengths ; u32 columns of N
  namespaces                            ; vector of (element prefix uri)
  content                               ; (start . length) in OCTETS
  ;; the whole document, verified
  octets)

; vector of N strings (or NIL)

(defun %decode-utf8 (octets start end what)
  (handler-case (cl-xml-vocabularies/text:decode-octets octets :start start :end end
                                                               :errorp t)
    (error () (%refuse "bad-utf8" "~a at octet ~d" what start))))

(defun %decode-tables (octets)
  "The four tables of OCTETS, every length checked against what remains
   before anything is allocated (section 6: a table that runs past its count is
   `truncated', never a reason to grow)."
  (let ((pos 0) (end (length octets)))
    (labels ((need (n what)
               (when (> (+ pos n) end)
                 (%refuse "truncated" "~a needs ~d octets at ~d, ~d remain"
                          what n pos (- end pos))))
             (u32 (what)
               (need 4 what)
               (prog1 (loop for i below 4
                            sum (ash (aref octets (+ pos i)) (* 8 i)))
                 (incf pos 4)))
             (str (what)
               (let ((n (u32 what)))
                 (need n what)
                 (prog1 (%decode-utf8 octets pos (+ pos n) what)
                   (incf pos n)))))
      (need 8 "magic")
      (unless (equalp (subseq octets 0 8) (canonical-magic))
        (%refuse "bad-magic" "~s" (coerce (subseq octets 0 8) 'list)))
      (setf pos 8)
      (let ((version (u32 "version")))
        (unless (= version (canonical-version))
          (%refuse "bad-version" "version ~d" version)))
      (let ((convention (str "convention")))
        (unless (string= convention (canonical-convention))
          (%refuse "bad-convention" "~s" convention)))
      (let* ((n (u32 "node count")) (m (u32 "name count"))
             (k (u32 "namespace count")) (c (u32 "content length")))
        ;; The smallest each table can be, checked before reserving it.
        (need (+ (* 12 m) (* 20 n) (* 12 k) c) "the four tables")
        (let ((names (make-array m))
              (kinds (%u32-column n)) (parents (%u32-column n))
              (name-ids (%u32-column n)) (offsets (%u32-column n))
              (lengths (%u32-column n)) (namespaces (make-array k)))
          (dotimes (i m)
            (setf (aref names i)
                  (list (str "name prefix") (str "name URI") (str "local name"))))
          (dotimes (i n)
            (setf (aref kinds i) (u32 "node kind") (aref parents i) (u32 "parent")
                  (aref name-ids i) (u32 "name") (aref offsets i) (u32 "offset")
                  (aref lengths i) (u32 "length")))
          (dotimes (i k)
            (setf (aref namespaces i)
                  (list (u32 "namespace element") (str "namespace prefix")
                        (str "namespace URI"))))
          (need c "content")
          (let ((content-start pos))
            (incf pos c)
            (when (< pos end)
              (%refuse "trailing-octets" "~d octets after the content"
                       (- end pos)))
            (make-canonical-piece
             :names names :kinds kinds :parents parents :name-ids name-ids
             :offsets offsets :lengths lengths :namespaces namespaces
             :content (cons content-start c) :octets octets)))))))

(defun %utf8-valid-p (octets start end)
  "Is OCTETS[START, END) well-formed UTF-8 (the Unicode Standard's table of
   well-formed byte sequences, chapter 3, Table 3-7):
   no overlong form, no surrogate, nothing past U+10FFFF, no sequence cut
   short by END?"
  (let ((i start))
    (loop while (< i end)
          do (multiple-value-bind (n lo hi)
                 (let ((b (aref octets i)))
                   (cond ((< b #x80) (values 0 0 0))
                         ((<= #xC2 b #xDF) (values 1 #x80 #xBF))
                         ((= b #xE0) (values 2 #xA0 #xBF))
                         ((or (<= #xE1 b #xEC) (<= #xEE b #xEF)) (values 2 #x80 #xBF))
                         ((= b #xED) (values 2 #x80 #x9F))
                         ((= b #xF0) (values 3 #x90 #xBF))
                         ((<= #xF1 b #xF3) (values 3 #x80 #xBF))
                         ((= b #xF4) (values 3 #x80 #x8F))
                         (t (return-from %utf8-valid-p nil))))
               (when (or (> (+ i 1 n) end)
                         (and (plusp n) (not (<= lo (aref octets (1+ i)) hi)))
                         (loop for k from 2 to n
                               thereis (not (<= #x80 (aref octets (+ i k)) #xBF))))
                 (return-from %utf8-valid-p nil))
               (incf i (1+ n))))
    t))

(defun %u32-column (n)
  (make-array n :element-type '(unsigned-byte 32)))

(defun %check-content (cp)
  "Offsets are the running total (section 4), and each content slice is
   well-formed UTF-8 on its own. Nothing is decoded here: a record's text
   is decoded when it is asked for (CANONICAL-PIECE-TEXT), so a verified
   document costs its octets and five integer columns, not a string per
   node (four octets a character; a 53 MB corpus document's two decodings
   exhausted a 3 GB heap, 2026-10-22)."
  (let* ((octets (cp-octets cp))
         (start (car (cp-content cp)))
         (total (cdr (cp-content cp)))
         (running 0))
    (dotimes (i (length (cp-kinds cp)))
      (let ((kind (aref (cp-kinds cp) i))
            (off (aref (cp-offsets cp) i))
            (len (aref (cp-lengths cp) i)))
        (unless (and (= off running) (<= (+ off len) total)
                     (not (and (member kind '(9 1)) (plusp len))))
          (%refuse "content-offset" "record ~d (kind ~d): offset ~d length ~d, running ~d of ~d"
                   i kind off len running total))
        (when (and (= kind 3) (zerop len))
          (%refuse "empty-text" "record ~d" i))
        (unless (%utf8-valid-p octets (+ start off) (+ start off len))
          (%refuse "bad-utf8" "record ~d's content" i))
        (incf running len)))
    (unless (= running total)
      (%refuse "content-offset" "records claim ~d octets, the header ~d" running total))))

(defun canonical-piece-text (cp i)
  "Record I's content as a string, decoded from the content buffer when
   asked; NIL for the document node and elements."
  (unless (member (aref (cp-kinds cp) i) '(9 1))
    (let ((at (+ (car (cp-content cp)) (aref (cp-offsets cp) i))))
      (cl-xml-vocabularies/text:decode-octets (cp-octets cp) :start at :end (+ at (aref (cp-lengths cp) i))
                                                             :errorp t))))

(defun %check-names (cp)
  "Name presence by kind, first-use order, no duplicate or unused entry (section 5)."
  (let* ((names (cp-names cp)) (m (length names))
         (seen (make-hash-table :test 'equal))
         (next 0))
    (loop for name across names
          when (gethash name seen) do (%refuse "name-order" "duplicate name ~s" name)
          do (setf (gethash name seen) t))
    (loop for i from 0 below (length (cp-kinds cp))
          for kind = (aref (cp-kinds cp) i)
          for id = (aref (cp-name-ids cp) i)
          do (cond ((member kind '(1 2 7))
                    (unless (< id m) (%refuse "bad-name" "record ~d: name ~d of ~d" i id m))
                    (destructuring-bind (prefix uri local) (aref names id)
                      (when (zerop (length local))
                        (%refuse "bad-name" "record ~d: empty local name" i))
                      (when (and (= kind 7) (or (plusp (length prefix)) (plusp (length uri))))
                        (%refuse "bad-name" "record ~d: a PI target with a namespace" i)))
                    (cond ((= id next) (incf next))
                          ((> id next) (%refuse "name-order" "record ~d uses name ~d before ~d" i id next))))
                   ((/= id +none+) (%refuse "bad-name" "record ~d (kind ~d) has a name" i kind))))
    (unless (= next m)
      (%refuse "name-order" "~d of ~d names are used" next m))))

(defun %check-tree (cp)
  "Kinds, document order by parent links, attribute placement, adjacent
   text and duplicate attributes (section 4)."
  (let* ((kinds (cp-kinds cp)) (parents (cp-parents cp)) (n (length kinds))
         (stack '()) (host nil) (attribute-names '()))
    (when (zerop n) (%refuse "bad-kind" "no document node"))
    (unless (and (= (aref kinds 0) 9) (= (aref parents 0) +none+))
      (%refuse "bad-kind" "record 0 is not the document node"))
    (push 0 stack)
    (loop for i from 1 below n
          for kind = (aref kinds i)
          for parent = (aref parents i)
          do (unless (member kind '(1 2 3 7 8))
               (%refuse "bad-kind" "record ~d has kind ~d" i kind))
             (unless (< parent i)
               (%refuse "bad-parent" "record ~d's parent ~d" i parent))
             (cond
               ((= kind 2)
                (unless (eql parent host)
                  (%refuse "attribute-out-of-place" "record ~d (parent ~d)" i parent))
                (let ((expanded (cdr (aref (cp-names cp) (aref (cp-name-ids cp) i)))))
                  (when (member expanded attribute-names :test #'equal)
                    (%refuse "duplicate-attribute" "record ~d: ~s" i expanded))
                  (push expanded attribute-names)))
               (t
                (setf host nil attribute-names '())
                (loop while (and stack (/= (first stack) parent)) do (pop stack))
                (unless stack
                  (%refuse "bad-parent" "record ~d's parent ~d is not open" i parent))
                (when (and (= kind 3) (= (aref kinds (1- i)) 3)
                           (= (aref parents (1- i)) parent))
                  (%refuse "adjacent-text" "records ~d and ~d" (1- i) i))
                (when (= kind 1)
                  (push i stack)
                  (setf host i)))))))

(defun %namespace-deltas (cp)
  "The namespace table as each element's difference list, in table order:
   entries owned by elements, sorted by element then prefix, never binding
   xml or xmlns (section 5)."
  (let* ((kinds (cp-kinds cp)) (n (length kinds))
         (deltas (make-array n :initial-element nil))
         (previous nil))
    (loop for entry across (cp-namespaces cp)
          for (element prefix uri) = entry
          do (unless (and (< element n) (= (aref kinds element) 1))
               (%refuse "namespace-owner" "~s" entry))
             (when (and previous
                        (or (< element (first previous))
                            (and (= element (first previous))
                                 (not (string< (second previous) prefix)))))
               (%refuse "namespace-order" "~s after ~s" entry previous))
             (when (member prefix '("xml" "xmlns") :test #'string=)
               (%refuse "bad-namespace" "~s" entry))
             (push (cons prefix uri) (aref deltas element))
             (setf previous entry))
    (map 'vector #'reverse deltas)))

(defun %bound-uri (scope prefix)
  "The URI SCOPE binds PREFIX to, \"\" for none; xml is bound everywhere
   (Namespaces in XML 1.0 §3)."
  (if (string= prefix "xml")
      "http://www.w3.org/XML/1998/namespace"
      (or (cdr (assoc prefix scope :test #'string=)) "")))

(defun %element-scope (cp deltas scopes i)
  "Element I's in-scope bindings: its parent's with its own difference
   applied. A difference entry that is no difference is refused, so the
   table has one form for each tree."
  (let* ((parent (aref (cp-parents cp) i))
         (parent-scope (aref scopes parent))
         (scope (copy-alist parent-scope)))
    (dolist (d (aref deltas i) scope)
      (when (string= (%bound-uri parent-scope (car d)) (cdr d))
        (%refuse "bad-namespace" "record ~d rebinds ~s as its parent does" i d))
      (setf scope (remove (car d) scope :key #'car :test #'string=))
      (when (plusp (length (cdr d))) (push d scope)))))

(defun %check-name-bound (cp scopes i)
  "Record I's name agrees with its scope (section 5): an unprefixed
   attribute is in no namespace; any other prefix is bound to the name's
   URI on the element (the attribute's owner), and a prefix never names
   the empty URI."
  (let ((owner (if (= (aref (cp-kinds cp) i) 1) i (aref (cp-parents cp) i)))
        (name (aref (cp-names cp) (aref (cp-name-ids cp) i))))
    (destructuring-bind (prefix uri local) name
      (declare (ignore local))
      (unless (if (and (= (aref (cp-kinds cp) i) 2) (string= prefix ""))
                  (string= uri "")
                  (and (string= (%bound-uri (aref scopes owner) prefix) uri)
                       (or (string= prefix "") (plusp (length uri)))))
        (%refuse "unbound-prefix" "record ~d: ~s" i name)))))

(defun %check-namespaces (cp)
  "The namespace table (section 5): sorted, owned by elements, a real and
   minimal difference, and every name's prefix bound to its URI. Returns
   the per-element difference lists, for the builder."
  (let* ((deltas (%namespace-deltas cp))
         (scopes (make-array (length deltas) :initial-element nil)))
    (dotimes (i (length deltas))
      (let ((kind (aref (cp-kinds cp) i)))
        (when (= kind 1)
          (setf (aref scopes i) (%element-scope cp deltas scopes i)))
        (when (member kind '(1 2))
          (%check-name-bound cp scopes i))))
    deltas))

(defun decode-canonical-piece (octets)
  "OCTETS verified as a canonical piece document
   (docs/canonical-piece-document.xhtml section 6), as a CANONICAL-PIECE whose
   CONTENT is each record's string; or CANONICAL-PIECE-REFUSED naming the
   reason. Second value: each element's namespace difference."
  (let ((cp (%decode-tables octets)))
    (%check-content cp)
    (%check-names cp)
    (%check-tree cp)
    (values cp (%check-namespaces cp))))

(defun read-canonical-piece (octets)
  "OCTETS as a piece document: its document node. Verified first, built
   through the piece builder second — nothing is built from bytes the
   verifier refused."
  (multiple-value-bind (cp deltas) (decode-canonical-piece octets)
    (let ((b (nav:make-piece-builder))
          (open '(0)))
      (loop for i from 1 below (length (cp-kinds cp))
            for kind = (aref (cp-kinds cp) i)
            for parent = (aref (cp-parents cp) i)
            for name = (let ((id (aref (cp-name-ids cp) i)))
                         (and (/= id +none+) (aref (cp-names cp) id)))
            for text = (canonical-piece-text cp i)
            do (unless (= kind 2)
                 (loop until (= (first open) parent)
                       do (nav:pb-end-element b) (pop open)))
               (ecase kind
                 (1 (destructuring-bind (prefix uri local) name
                      (nav:pb-start-element b prefix local uri))
                    (loop for (p . u) in (aref deltas i)
                          do (nav:pb-declare-namespace b p u))
                    (push i open))
                 (2 (destructuring-bind (prefix uri local) name
                      (nav:pb-add-attribute b prefix local uri text)))
                 (3 (nav:pb-append-text b text))
                 (8 (nav:pb-append-comment b text))
                 (7 (nav:pb-append-processing-instruction b (third name) text))))
      (loop until (= (first open) 0)
            do (nav:pb-end-element b) (pop open))
      (nav:piece-builder-root b))))

(defun canonical-piece-xml (octets)
  "OCTETS read and serialised as XML by this engine's piece serializer:
   the consumer leg of the parity matrix."
  (nav:piece-to-xml-string (read-canonical-piece octets)
                           :omit-xml-declaration t))

;;; ── Where two documents first differ, by node path

(defun %node-path (cp i)
  "An XPath to record I of CP, with positions among same-kind (and
   same-name) siblings."
  (if (zerop i)
      "/"
      (let* ((kinds (cp-kinds cp)) (parents (cp-parents cp))
             (kind (aref kinds i)) (parent (aref parents i))
             (name (let ((id (aref (cp-name-ids cp) i)))
                     (and (/= id +none+) (aref (cp-names cp) id))))
             (lexical (and name (if (plusp (length (first name)))
                                    (format nil "~a:~a" (first name) (third name))
                                    (third name))))
             (position (1+ (loop for j from (1+ parent) below i
                                 count (and (= (aref parents j) parent)
                                            (= (aref kinds j) kind)
                                            (eql (aref (cp-name-ids cp) j)
                                                 (aref (cp-name-ids cp) i))))))
             (step (ecase kind
                     (1 (format nil "~a[~d]" lexical position))
                     (2 (format nil "@~a" lexical))
                     (3 (format nil "text()[~d]" position))
                     (8 (format nil "comment()[~d]" position))
                     (7 (format nil "processing-instruction(~a)[~d]" lexical position))))
             (above (%node-path cp parent)))
        (format nil "~a~:[/~;~]~a" above (string= above "/") step))))

(defun %record-view (cp deltas i)
  (list (aref (cp-kinds cp) i) (aref (cp-parents cp) i)
        (let ((id (aref (cp-name-ids cp) i)))
          (and (/= id +none+) (aref (cp-names cp) id)))
        (canonical-piece-text cp i)
        (aref deltas i)))

(defun canonical-piece-first-difference (a b)
  "NIL when octet vectors A and B are identical; otherwise a string naming
   where they first differ: a refusal of either, or the first record (in
   document order) whose kind, parent, name, content or namespace
   difference disagrees, by its node path in A, or the record counts."
  (if (equalp a b)
      nil
      (flet ((decode (octets label)
               (handler-case (multiple-value-list (decode-canonical-piece octets))
                 (canonical-piece-refused (c)
                   (return-from canonical-piece-first-difference
                     (format nil "~a refused: ~a (~a)" label
                             (canonical-piece-refused-reason c)
                             (canonical-piece-refused-detail c)))))))
        (destructuring-bind (ca da) (decode a "first")
          (destructuring-bind (cb db) (decode b "second")
            (let ((na (length (cp-kinds ca))) (nb (length (cp-kinds cb))))
              (loop for i below (min na nb)
                    for va = (%record-view ca da i)
                    for vb = (%record-view cb db i)
                    unless (equal va vb)
                      do (return-from canonical-piece-first-difference
                           (let ((*print-pretty* nil))
                             (format nil "~a: ~s vs ~s" (%node-path ca i) va vb))))
              (if (/= na nb)
                  (format nil "~d records vs ~d; first extra: ~a" na nb
                          (if (> na nb) (%node-path ca nb) (%node-path cb na)))
                  "same records; the name table's order differs")))))))
