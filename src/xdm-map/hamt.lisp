;;;; hamt.lisp — the persistent structures behind an XDM map.
;;;;
;;;; Two of them, sharing one ENTRY per key:
;;;;
;;;;  - a HASH ARRAY MAPPED TRIE keyed by the map key hash (*MAP-KEY-HASH*,
;;;;    op:same-key's hash once the map package installs it), five bits per
;;;;    level, a bitmap-compressed array per node, and a COLLISION node for
;;;;    keys whose whole hashes agree — compared there with *MAP-KEY-TEST*;
;;;;
;;;;  - an ORDINAL TRIE: a persistent vector indexed by each entry's
;;;;    ordinal, the order it entered the map. XDM 4.0 maps are ordered —
;;;;    spec:fn-40#func-map-items “map:items” returns the values "in entry order" —
;;;;    and tools/map-order-check.lisp pins that this engine delivers it.
;;;;    A removed entry leaves NIL at its ordinal; the map is rebuilt
;;;;    densely once those holes outnumber the entries.
;;;;
;;;; An update copies one path in each (O(log32 n) nodes) and shares the
;;;; rest, which is the whole point: the hash table these replace had to be
;;;; copied entire for every map:put. A bulk build (a finished builder, a
;;;; compaction) allocates each node once.

(in-package #:cl-xml-vocabularies/xdm-map)

(defvar *map-key-test* 'equal
  "The equality of two map keys: op:same-key (F&O 3.1 §17.1.1), which the
   map package defines over the fn: value types and installs here when it
   loads (CL-XML-VOCABULARIES/MAP:SAME-KEY-P, also a hash-table test, for a
   builder's table). EQUAL until then, which agrees with op:same-key on
   strings — the keys anything built before the map package loads could
   have.")

(defvar *map-key-hash* 'sxhash
  "The hash of a map key, consistent with *MAP-KEY-TEST*: op:same-key's
   (CL-XML-VOCABULARIES/MAP::SAME-KEY-HASH), installed by the map package
   when it loads. SXHASH until then, which is consistent with EQUAL.")

(defvar *map-key-canonical* 'identity
  "A map key's canonical form, EQUAL exactly when *MAP-KEY-TEST* says the
   keys are the same: op:same-key's, which is fn:atomic-equal's under 4.0
   (CL-XML-VOCABULARIES/MAP::CANONICAL-KEY), installed by the map package
   when it loads. For a caller below that package that keeps keys in its
   own EQUAL table: XSLT 4.0's fn:key compares non-string keys by
   atomic-equal (FN::KEY-VALUE-HASH-KEYS). IDENTITY until then.")

(defconstant +bits+ 5)
(defconstant +width+ 32)
(defconstant +hash-bits+ 62
  "The bits of a key hash the trie consumes: a non-negative fixnum's.")

(declaim (inline key-hash))
(defun key-hash (key)
  (logand (funcall *map-key-hash* key) most-positive-fixnum))

(defstruct (entry (:constructor make-entry (hash key value ordinal)) (:copier nil))
  "One key / value pair, and the ordinal giving its place in entry order.
   Never changed: a new value is a new entry at the same ordinal."
  (hash 0 :type fixnum :read-only t)
  (key nil :read-only t)
  (value nil :read-only t)
  (ordinal 0 :type fixnum :read-only t))

(defstruct (bnode (:constructor make-bnode (bitmap array)) (:copier nil))
  "A trie node: BITMAP says which of the 32 chunk values are present; ARRAY
   holds their children (ENTRY, BNODE or CNODE) in chunk order."
  (bitmap 0 :type (unsigned-byte 32))
  (array #() :type simple-vector))

(defstruct (cnode (:constructor make-cnode (hash entries)) (:copier nil))
  "Entries whose keys are different but whose whole hashes are equal."
  (hash 0 :type fixnum)
  (entries '() :type list))

(declaim (inline chunk slot-of))
(defun chunk (hash shift) (ldb (byte +bits+ shift) hash))
(defun slot-of (bitmap bit) (logcount (ldb (byte bit 0) bitmap)))

(defun same-key (a b) (funcall *map-key-test* a b))

;;; ------------------------------------------------------------------
;;; The hash trie

(defun hamt-find (node hash key shift)
  "The ENTRY under KEY in NODE, or NIL."
  (loop
    (etypecase node
      (null (return nil))
      (entry (return (and (= (entry-hash node) hash) (same-key (entry-key node) key) node)))
      (cnode (return (and (= (cnode-hash node) hash)
                          (find key (cnode-entries node) :key #'entry-key :test #'same-key))))
      (bnode (let ((bit (chunk hash shift)) (bitmap (bnode-bitmap node)))
               (if (logbitp bit bitmap)
                   (setf node (svref (bnode-array node) (slot-of bitmap bit))
                         shift (+ shift +bits+))
                   (return nil)))))))

(defun join-entries (a b shift)
  "A node holding the two entries A and B (different keys), at SHIFT."
  (if (or (= (entry-hash a) (entry-hash b)) (>= shift +hash-bits+))
      (make-cnode (entry-hash a) (list a b))
      (let ((ca (chunk (entry-hash a) shift)) (cb (chunk (entry-hash b) shift)))
        (if (= ca cb)
            (make-bnode (ash 1 ca) (vector (join-entries a b (+ shift +bits+))))
            (make-bnode (logior (ash 1 ca) (ash 1 cb))
                        (if (< ca cb) (vector a b) (vector b a)))))))

(defun join-into-cnode (c e shift)
  "A node holding the collision node C and the entry E, whose hash differs."
  (let ((cc (chunk (cnode-hash c) shift)) (ce (chunk (entry-hash e) shift)))
    (if (= cc ce)
        (make-bnode (ash 1 cc) (vector (join-into-cnode c e (+ shift +bits+))))
        (make-bnode (logior (ash 1 cc) (ash 1 ce))
                    (if (< cc ce) (vector c e) (vector e c))))))

(defun hamt-put (node e shift)
  "NODE with entry E in place of any entry under the same key (E's key
   object replacing that entry's). NODE is not changed."
  (etypecase node
    (null e)
    (entry (if (and (= (entry-hash node) (entry-hash e)) (same-key (entry-key node) (entry-key e)))
               e
               (join-entries node e shift)))
    (cnode (if (= (cnode-hash node) (entry-hash e))
               (make-cnode (cnode-hash node)
                           (cons e (remove (entry-key e) (cnode-entries node)
                                           :key #'entry-key :test #'same-key)))
               (join-into-cnode node e shift)))
    (bnode (let* ((bit (chunk (entry-hash e) shift))
                  (bitmap (bnode-bitmap node))
                  (array (bnode-array node))
                  (i (slot-of bitmap bit)))
             (if (logbitp bit bitmap)
                 (let ((new (copy-seq array)))
                   (setf (svref new i) (hamt-put (svref array i) e (+ shift +bits+)))
                   (make-bnode bitmap new))
                 (let ((new (make-array (1+ (length array)))))
                   (replace new array :end2 i)
                   (setf (svref new i) e)
                   (replace new array :start1 (1+ i) :start2 i)
                   (make-bnode (logior bitmap (ash 1 bit)) new)))))))

(defun hamt-remove (node hash key shift)
  "NODE without the entry under KEY (NIL when nothing is left). NODE is
   not changed; NODE itself when KEY is absent."
  (etypecase node
    (null nil)
    (entry (if (and (= (entry-hash node) hash) (same-key (entry-key node) key)) nil node))
    (cnode (if (= (cnode-hash node) hash)
               (let ((left (remove key (cnode-entries node) :key #'entry-key :test #'same-key)))
                 (cond ((null (cdr left)) (car left))
                       ((= (length left) (length (cnode-entries node))) node)
                       (t (make-cnode hash left))))
               node))
    (bnode (let ((bit (chunk hash shift)) (bitmap (bnode-bitmap node)))
             (if (not (logbitp bit bitmap))
                 node
                 (let* ((array (bnode-array node))
                        (i (slot-of bitmap bit))
                        (child (svref array i))
                        (new-child (hamt-remove child hash key (+ shift +bits+))))
                   (cond ((eq new-child child) node)
                         (new-child
                          (let ((new (copy-seq array)))
                            (setf (svref new i) new-child)
                            (make-bnode bitmap new)))
                         ((= (length array) 1) nil)
                         (t (let ((new (make-array (1- (length array)))))
                              (replace new array :end2 i)
                              (replace new array :start1 i :start2 (1+ i))
                              (make-bnode (logandc2 bitmap (ash 1 bit)) new))))))))))

(defun hamt-build (entries)
  "A trie of ENTRIES, a simple-vector of entries with distinct keys, which
   this SORTS in place. Sorted in trie order (by hash chunk, lowest chunk
   first), every node's entries are one contiguous run, so the trie is
   built over index ranges and allocates only its own nodes — bucketing by
   consing, as the first version did, re-consed every entry once per level
   (map/keys' 500,000-entry map: +150 MB)."
  (labels ((trie< (a b)
             (let ((x (logxor (entry-hash a) (entry-hash b))))
               (and (/= x 0)
                    (let ((s (* +bits+ (floor (1- (integer-length (logand x (- x)))) +bits+))))
                      (< (chunk (entry-hash a) s) (chunk (entry-hash b) s))))))
           (build (lo hi shift)
             (cond ((and (= (- hi lo) 1) (> shift 0)) (svref entries lo))
                   ;; sorted, so a run whose ends share a hash shares it throughout
                   ((or (>= shift +hash-bits+)
                        (and (> shift 0)
                             (= (entry-hash (svref entries lo)) (entry-hash (svref entries (1- hi))))))
                    (make-cnode (entry-hash (svref entries lo)) (coerce (subseq entries lo hi) 'list)))
                   (t (let ((bitmap 0))
                        (loop for i from lo below hi
                              do (setf bitmap (logior bitmap (ash 1 (chunk (entry-hash (svref entries i)) shift)))))
                        (let ((array (make-array (logcount bitmap))) (slot 0) (i lo))
                          (loop while (< i hi)
                                do (let* ((c (chunk (entry-hash (svref entries i)) shift))
                                          (j (or (position-if (lambda (e) (/= (chunk (entry-hash e) shift) c))
                                                              entries :start i :end hi)
                                                 hi)))
                                     (setf (svref array slot) (build i j (+ shift +bits+)))
                                     (incf slot)
                                     (setf i j)))
                          (make-bnode bitmap array)))))))
    (if (zerop (length entries))
        nil
        (build 0 (length (sort entries #'trie<)) 0))))

;;; ------------------------------------------------------------------
;;; The ordinal trie: simple-vectors, 32 wide, each no longer than it
;;; needs to be (a small map's order is one short vector)

(defun ord-set (node shift i value)
  "NODE (of height SHIFT) with ordinal I set to VALUE. NODE is not changed."
  (let* ((c (ldb (byte +bits+ shift) i))
         (old (or node #()))
         (new (make-array (max (length old) (1+ c)) :initial-element nil)))
    (replace new old)
    (setf (svref new c)
          (if (zerop shift)
              value
              (ord-set (and (< c (length old)) (svref old c)) (- shift +bits+) i value)))
    new))

(defun ord-capacity (shift) (ash 1 (+ shift +bits+)))

(defun ord-grow (node shift)
  "(values NODE SHIFT) one level taller, NODE its first child."
  (values (vector node) (+ shift +bits+)))

(defun ord-walk (node shift fn)
  "Call FN on every entry in NODE, in ordinal order."
  (when node
    (if (zerop shift)
        (loop for e across node when e do (funcall fn e))
        (loop for child across node do (ord-walk child (- shift +bits+) fn)))))

(defun ord-build (entries n)
  "(values NODE SHIFT) for ENTRIES, a simple-vector holding ordinals 0..N-1
   in order. The trie never shares ENTRIES itself (HAMT-BUILD sorts it)."
  (if (<= n +width+)
      (values (if (zerop n) nil (copy-seq entries)) 0)
      (let ((level entries) (shift 0))
        (loop while (> (length level) +width+)
              do (let* ((m (ceiling (length level) +width+))
                        (up (make-array m)))
                   (dotimes (j m)
                     (setf (svref up j) (subseq level (* j +width+) (min n (* (1+ j) +width+)))))
                   (setf level up shift (+ shift +bits+) n m)))
        (values level shift))))
