;;;; protocol.lisp — the XDM map protocol's operations.
;;;;
;;;; XPath 3.1 §3.11.1 Maps: "A map is a function that associates a set
;;;; of keys with values, resulting in a collection of key / value
;;;; pairs." XDM 3.1 §2.8.2: "Each key in the map is unique (there is no
;;;; other key to which it is equal)" — equal under op:same-key. A map
;;;; is never changed in place: map:put and map:remove return a NEW map.
;;;;
;;;; REPRESENTATION, owned here alone: an XDM-MAP over the two persistent
;;;; structures of hamt.lisp. Until 2026-10-08 a map WAS an SBCL hash
;;;; table, every site in the engine recognised one with HASH-TABLE-P, and a
;;;; hash table cannot share structure, so map:put / map:remove copied the
;;;; whole table per call: quadratic in a fold of puts (QT3 op/same-key
;;;; same-key-023, ~4.7 h projected). E1a routed every site through this
;;;; protocol (test-guard-xdm-map-protocol keeps it so); E1b changed the
;;;; representation behind it, in this directory alone.
;;;;
;;;; ENTRY ORDER is kept, as the hash table kept it by accident: a new key
;;;; goes last, a put over an existing key stays where that key was, a
;;;; remove leaves the rest in order (tools/map-order-check.lisp).
;;;;
;;;; BUILDING goes through a builder, so a map of n entries costs n
;;;; insertions into a mutable table and one bulk build, not n persistent
;;;; updates. A builder is small-first: up to +SMALL-BUILDER+ entries it is
;;;; a list, beyond that an EQUAL-or-same-key hash table — most maps a query
;;;; builds are option maps and single entries.

(in-package #:cl-xml-vocabularies/xdm-map)

(defstruct (xdm-map (:constructor %make-map (root count next order shift))
                    (:copier nil))
  "An XDM map: the hash trie ROOT over its COUNT entries; ORDER, the
   ordinal trie of height SHIFT giving entry order; NEXT, the ordinal the
   next new key takes. Never changed after it is made."
  (root nil :read-only t)
  (count 0 :type fixnum :read-only t)
  (next 0 :type fixnum :read-only t)
  (order nil :read-only t)
  (shift 0 :type fixnum :read-only t))

(defmethod print-object ((m xdm-map) stream)
  (print-unreadable-object (m stream :type t :identity t)
    (format stream "~d entr~:@p" (xdm-map-count m))))

(defstruct (xdm-record (:include xdm-map)
                       (:constructor %make-record (root count next order shift record-type))
                       (:copier nil))
  "A RECORD: an XDM map that carries the record type it was made an
   instance of — spec:xpath-40#id-record-test “Record Types”, `[Definition: A record
   is a map that is labeled as belonging to a specific labeled record
   type.]' and `Records now carry a type annotation identifying a record
   type'. A map coerced or cast to a SIMPLE record type is no record
   (spec:xpath-40#id-item-coercion-rules “Item Coercion Rules”, `converted
   to a map N'), so the engine makes one only for a labeled record type
   since 2026-11-06 (internal record of 2026-11-06 S2; the draft of 13 October 2026 made one of
   every coerced map). It IS a map (XDM-MAP-P holds, and every operation of this
   protocol reads it as one); RECORD-TYPE is the annotation, an item type's
   IR the evaluator owns — this package never reads it. Added 2026-10-14
   (R1)."
  (record-type nil :read-only t))

(defun map-as-record (m record-type)
  "A record of M's entries, in M's order, annotated RECORD-TYPE. M itself
   is unchanged; the entries are shared, not copied."
  (%make-record (xdm-map-root m) (xdm-map-count m) (xdm-map-next m)
                (xdm-map-order m) (xdm-map-shift m) record-type))

(defun map-record-type (m)
  "The record type M is annotated with, or NIL when M is a map that is no
   record. A map M's operations make (MAP-WITH, MAP-WITHOUT, a builder) is
   never a record: spec:fn-40#applying-functions-to-records “Applying functions to records”, `When the
   return type of a function is declared as a map type, the result will not
   be a record unless otherwise specified.'"
  (and (xdm-record-p m) (xdm-record-record-type m)))

(defun map-size (m)
  "map:size — the number of entries in the map M."
  (xdm-map-count m))

(defun map-lookup (m key)
  "The value M associates with KEY (op:same-key), as (values VALUE
   PRESENT-P); NIL and NIL when M has no such key."
  (let ((e (hamt-find (xdm-map-root m) (key-hash key) key 0)))
    (if e (values (entry-value e) t) (values nil nil))))

(defun map-has-key-p (m key)
  "True when M has an entry for KEY (op:same-key)."
  (and (hamt-find (xdm-map-root m) (key-hash key) key 0) t))

(defun map-walk (m fn)
  "Call FN on each ENTRY of M, in entry order."
  (ord-walk (xdm-map-order m) (xdm-map-shift m) fn))

(defun map-key-list (m)
  "M's keys, as a list, in entry order."
  (let ((out '()))
    (map-walk m (lambda (e) (push (entry-key e) out)))
    (nreverse out)))

(defmacro do-map ((key value map &optional result) &body body)
  "Evaluate BODY with KEY and VALUE bound to each entry of MAP, in entry
   order; then RESULT. RETURN leaves the loop."
  (let ((e (gensym "ENTRY")))
    `(block nil
       (map-walk ,map (lambda (,e)
                        (let ((,key (entry-key ,e)) (,value (entry-value ,e)))
                          (declare (ignorable ,key ,value))
                          ,@body)))
       ,result)))

;;; ------------------------------------------------------------------
;;; Building

(defconstant +small-builder+ 8
  "Entries a builder holds as a list before it moves to a hash table.")

(defstruct (map-builder (:constructor %make-map-builder ()) (:copier nil))
  "Entries so far: PAIRS, every (KEY . VALUE) cons newest first, which IS
   the entry order whatever the size; past +SMALL-BUILDER+ entries, TABLE, a
   hash table under *MAP-KEY-TEST* from each key to its cons, which FINDS an
   entry and never orders one. A host table's iteration order is insertion
   order on SBCL and not on Clozure CL, where a map built past the small
   builder came back out of order (internal record of 2026-12-13 F1, internal record of 2026-12-14)."
  (pairs '() :type list)
  (count 0 :type fixnum)
  (table nil))

(defun make-map-builder ()
  "A builder: filled with MAP-BUILDER-PUT, then finished into a map with
   MAP-BUILDER-FINISH. Construction (a map constructor, map:merge,
   fn:parse-json, xsl:map) goes through a builder, so building costs one
   insertion per entry and one bulk build."
  (%make-map-builder))

(defun %builder-pair (builder key)
  "BUILDER's (KEY . VALUE) cons for KEY under op:same-key, or NIL."
  (let ((table (map-builder-table builder)))
    (if table
        (values (gethash key table))
        (find key (map-builder-pairs builder) :key #'car :test #'same-key))))

(defun %builder-add (builder key value)
  "Add the absent KEY with VALUE, last in entry order: its cons goes on the
   front of PAIRS, and into TABLE once there is one."
  (let ((cell (cons key value))
        (table (map-builder-table builder)))
    (push cell (map-builder-pairs builder))
    (cond (table (setf (gethash key table) cell))
          ((>= (map-builder-count builder) +small-builder+)
           ;; through the host layer, as every table of a named test is: on
           ;; CCL a test named by HOST:DEFINE-HASH-TABLE-TEST needs its hash
           ;; function passed (internal record of 2026-12-12: CCL refused every map past the small
           ;; builder); on SBCL the compiler macro writes this very call
           (let ((table (host:make-hash-table* :test *map-key-test*)))
             (dolist (p (map-builder-pairs builder))
               (setf (gethash (car p) table) p))
             (setf (map-builder-table builder) table))))
    (incf (map-builder-count builder))))

(defun map-builder-put (builder key value)
  "Set KEY to VALUE in BUILDER, replacing an entry under the same key —
   its key object too: under op:same-key an equal-but-different key (4 vs
   4.0e0) would otherwise keep the OLD key with the new value. The entry
   keeps its place: its cons is updated where it stands."
  (let ((p (%builder-pair builder key)))
    (if p
        (setf (car p) key (cdr p) value)
        (%builder-add builder key value)))
  builder)

(defun map-builder-set-value (builder key value)
  "Set the value BUILDER holds for KEY to VALUE, keeping the key object of
   an entry already there (an absent KEY is added) — for a construction
   whose duplicate-key policy keeps the first key: map:merge."
  (let ((p (%builder-pair builder key)))
    (if p
        (setf (cdr p) value)
        (%builder-add builder key value)))
  builder)

(defun map-builder-lookup (builder key)
  "BUILDER's value for KEY so far, as (values VALUE PRESENT-P) — for a
   construction with a duplicate-key policy (map:merge, xsl:map)."
  (let ((p (%builder-pair builder key)))
    (if p (values (cdr p) t) (values nil nil))))

(defun %map-of-entries (entries n)
  "A map of ENTRIES, a fresh simple-vector in entry order whose ordinals
   are 0..N-1. ENTRIES is consumed: the ordinal trie copies it, then the
   hash trie sorts it in place."
  (multiple-value-bind (order shift) (ord-build entries n)
    (%make-map (hamt-build entries) n n order shift)))

(defun map-builder-finish (builder)
  "The map BUILDER holds, its entries in the order PAIRS holds them (oldest
   first) — never a hash table's iteration order. BUILDER is not to be used
   afterwards."
  (let* ((n (map-builder-count builder))
         (entries (make-array n))
         (i 0))
    (loop for (k . v) in (reverse (map-builder-pairs builder))
          do (setf (svref entries i) (make-entry (key-hash k) k v i))
             (incf i))
    (%map-of-entries entries n)))

(defun map-from-pairs (pairs)
  "A map of PAIRS, a list of (KEY . VALUE); a later pair's key replaces an
   earlier one's."
  (let ((b (make-map-builder)))
    (loop for (k . v) in pairs do (map-builder-put b k v))
    (map-builder-finish b)))

(defun empty-map ()
  "A map with no entries."
  (%make-map nil 0 0 nil 0))

;;; ------------------------------------------------------------------
;;; Persistent updates: one path copied in each trie, the rest shared

(defun map-with (m key value)
  "map:put — a NEW map: M's entries with KEY set to VALUE (replacing an
   entry under the same key, its key object too, in its place). M is
   unchanged."
  (let* ((hash (key-hash key))
         (old (hamt-find (xdm-map-root m) hash key 0)))
    (if old
        (let ((e (make-entry hash key value (entry-ordinal old))))
          (%make-map (hamt-put (xdm-map-root m) e 0)
                     (xdm-map-count m) (xdm-map-next m)
                     (ord-set (xdm-map-order m) (xdm-map-shift m) (entry-ordinal old) e)
                     (xdm-map-shift m)))
        (let* ((ordinal (xdm-map-next m))
               (e (make-entry hash key value ordinal))
               (order (xdm-map-order m))
               (shift (xdm-map-shift m)))
          (when (and order (>= ordinal (ord-capacity shift)))
            (multiple-value-setq (order shift) (ord-grow order shift)))
          (%make-map (hamt-put (xdm-map-root m) e 0)
                     (1+ (xdm-map-count m)) (1+ ordinal)
                     (ord-set order shift ordinal e)
                     shift)))))

(defvar *map-certificates* (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "Map -> the CERTIFICATES it carries: objects a caller gave MAP-CERTIFY
   to say `this map passed my test', for a test of EVERY ENTRY (a map
   type's keys and values), which every map made of a subset of its
   entries passes too. MAP-WITHOUT's result inherits its argument's
   certificates, so a map:remove of a checked map is not checked again
   (internal record of 2026-11-30 R6: XT-Speedo map-wordmap5-0's xsl:iterate parameter,
   as=\"map(xs:string, element()*)\", rechecked whole at each of 1,294
   iterations, was 91.5% of the transform). Weak on the map: it keeps
   nothing alive.")

(defun map-certificates (m)
  "The certificates map M carries (*MAP-CERTIFICATES*), a list."
  (and (plusp (hash-table-count *map-certificates*))
       (values (gethash m *map-certificates*))))

(defun map-certify (m certificate)
  "Record that map M passed the every-entry test CERTIFICATE stands for
   (*MAP-CERTIFICATES*). The empty map is shared and passes every such
   test vacuously: it carries none."
  (unless (zerop (xdm-map-count m))
    (let ((held (gethash m *map-certificates*)))
      (unless (member certificate held :test #'eq)
        (setf (gethash m *map-certificates*) (cons certificate held)))))
  m)

(defun %map-without (m keys)
  "MAP-WITHOUT's map: M's entries except those whose key is op:same-key to
   one of KEYS, the rest in their order; M itself when no key is present.
   Rebuilt densely once removed ordinals outnumber the entries."
  (let ((root (xdm-map-root m)) (order (xdm-map-order m))
        (shift (xdm-map-shift m)) (count (xdm-map-count m)))
    (dolist (key keys)
      (let* ((hash (key-hash key)) (e (hamt-find root hash key 0)))
        (when e
          (setf root (hamt-remove root hash key 0)
                order (ord-set order shift (entry-ordinal e) nil))
          (decf count))))
    (cond ((= count (xdm-map-count m)) m)
          ((zerop count) (empty-map))
          ((and (> (xdm-map-next m) +width+) (< (* 2 count) (xdm-map-next m)))
           (let ((entries (make-array count)) (i 0))
             (ord-walk order shift
                       (lambda (e)
                         (setf (svref entries i) (make-entry (entry-hash e) (entry-key e) (entry-value e) i))
                         (incf i)))
             (%map-of-entries entries count)))
          (t (%make-map root count (xdm-map-next m) order shift)))))

(defun map-without (m keys)
  "map:remove — a NEW map: M's entries except those whose key is
   op:same-key to one of KEYS (a list), the rest in their order. M is
   unchanged; M itself when no key is present (%MAP-WITHOUT). The new map
   carries M's certificates (*MAP-CERTIFICATES*, internal record of 2026-11-30 R6): its
   entries are some of M's."
  (let ((result (%map-without m keys))
        (certificates (map-certificates m)))
    (unless (or (eq result m) (null certificates) (zerop (xdm-map-count result)))
      (setf (gethash result *map-certificates*) certificates))
    result))
