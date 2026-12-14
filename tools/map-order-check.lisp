;;;; tools/map-order-check.lisp — XDM 4.0 ENTRY ORDER, which this
;;;; engine already delivers and did not assert.
;;;;
;;;; 2026-10-08, READ THIS FIRST: a map is no longer a hash table. It is an
;;;; XDM-MAP (src/xdm-map/), a persistent hash trie plus an ORDINAL trie
;;;; that owns entry order outright, and map:put no longer copies. The
;;;; account below of WHY order held — the hash table's free list — is the
;;;; history of the previous representation; tier 1 is unchanged and now
;;;; holds by construction, and tier 2 pins what carries the order now.
;;;;
;;;; THE FINDING THAT PRODUCED THIS FILE. F&O 4.0 says map:keys,
;;;; map:items and map:entries return their answers "in entry
;;;; orderDM", and src/map/functions-40.lisp was written saying that
;;;; order is not modelled — a hash table has no such order, so the
;;;; three functions were made to agree with each other and the
;;;; shortfall was recorded rather than claimed away.
;;;;
;;;; MEASURED 2026-09-21, THAT WAS WRONG. Through the public API the
;;;; engine is in entry order in every case asked of it: construction,
;;;; map:merge, map:remove, remove-then-put, and put of an EXISTING key
;;;; (which correctly leaves the entry where it was). A 2000-entry map,
;;;; across several rehashes, comes back in order.
;;;;
;;;; IT HOLDS FOR A REASON, AND THE REASON IS NARROWER THAN THE FIRST
;;;; DRAFT OF THIS FILE CLAIMED. SBCL iterates a hash table in the
;;;; order its storage vector was filled; deleting in place frees slots
;;;; onto a LIFO free list that later insertions REUSE. So order
;;;; survives exactly while no table both LOSES and GAINS an entry.
;;;;
;;;; This file first said "because maps are IMMUTABLE", and
;;;; falsification cut that down. Measured, perturbing the two
;;;; functions that could reuse a slot:
;;;;
;;;;   map:remove mutates in place   — order HOLDS  (map:put's copy
;;;;                                   inherits no free list)
;;;;   map:put mutates in place      — order HOLDS  (map:remove's copy
;;;;                                   left no free list to inherit)
;;;;   BOTH mutate in place          — order BREAKS: (1 7 6 4 5)
;;;;
;;;; So the load-bearing property is "AT LEAST ONE OF THE PAIR
;;;; COPIES", and tier 1's remove-then-put cell is what notices when
;;;; neither does. An in-place map:put would still be a bug — the
;;;; caller's own map would change under them — but that is aliasing,
;;;; not ordering, and this suite neither catches it nor should.
;;;;
;;;; THE FREE LIST ALSO WORKS FOR US. MAP:|put| copies, then REMHASHes
;;;; the key and re-inserts into the SAME fresh table, so a put over an
;;;; EXISTING key reuses that key's slot and the entry keeps its
;;;; position — which is what XDM requires. Tier 1 pins that too.
;;;;
;;;; SO THIS SUITE ASSERTS A PROPERTY RATHER THAN ADDING A FEATURE. The
;;;; alternative — an ordered map representation — would touch 51
;;;; `hash-table-p' sites and carries the perf hazard QT3's
;;;; 500,000-entry map/for-each case already demonstrated (63.5% of a
;;;; whole gate run, before that function was made linear). Measuring
;;;; first said the change was not needed.
;;;;
;;;; Run cold:  sbcl --dynamic-space-size 3072 --non-interactive \
;;;;              --eval '(asdf:load-system :cl-xml-vocabularies/impl)' \
;;;;              --load tools/map-order-check.lisp \
;;;;              --eval '(map-order-check:report)'

(defpackage #:map-order-check
  (:use #:cl)
  (:local-nicknames (#:ck #:cl-xml-vocabularies/coercion-kernel))
  (:export #:check #:report))

(in-package #:map-order-check)

(defvar *failures* '())
(defvar *checks* 0)

(defun fail (fmt &rest args)
  (push (apply #'format nil fmt args) *failures*))

(defun ans (expr &optional (version :3.1))
  (handler-case
      (let ((ck:*language-version* version))
        (princ-to-string
         (funcall (find-symbol "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL")
                  expr :environment
                  (funcall (find-symbol "MAKE-ENVIRONMENT" "CL-XML-VOCABULARIES/EVAL")))))
    (error (c) (format nil "ERROR: ~a" c))))

(defparameter *order-cells*
  '((:3.1 "map:keys(map{1:'a',2:'b',3:'c',4:'d',5:'e'})" "(1 2 3 4 5)"
     "construction: entry order is the order written")
    (:3.1 "map:keys(map:merge((map{1:'a'},map{2:'b'},map{3:'c'})))" "(1 2 3)"
     "map:merge concatenates in argument order")
    (:3.1 "map:keys(map:remove(map{1:'a',2:'b',3:'c',4:'d',5:'e'}, (2,3)))" "(1 4 5)"
     "map:remove KEEPS the order of what survives")
    ;; THE CELL THAT CATCHES A MUTATING IMPLEMENTATION, and the only
    ;; one that does. Removing two entries frees two slots; if BOTH
    ;; map:remove and map:put stopped copying, those slots would go to
    ;; the next two insertions, LIFO, and this answers (1 7 6 4 5) —
    ;; measured. Either one copying is enough to keep the append.
    (:3.1 "map:keys(map:put(map:put(map:remove(map{1:'a',2:'b',3:'c',4:'d',5:'e'},(2,3)),6,'f'),7,'g'))"
     "(1 4 5 6 7)"
     "remove then put APPENDS — freed slots are not reused")
    ;; XDM: replacing a value does not move the entry.
    (:3.1 "map:keys(map:put(map{1:'a',2:'b',3:'c'}, 2, 'B'))" "(1 2 3)"
     "map:put on an EXISTING key leaves the entry where it was")
    (:3.1 "map:for-each(map{1:'a',2:'b',3:'c'}, function($k,$v){$k})" "(1 2 3)"
     "map:for-each visits in entry order")
    ;; SCALE: 2000 entries crosses several rehashes, which is the point
    ;; — a rehash rebuilds the storage vector, and order survives it.
    (:3.1 "let $m := map:merge(for $i in 1 to 2000 return map:entry($i,$i)) return deep-equal(map:keys($m), 1 to 2000)"
     "TRUE" "2000 entries, across rehashes, still in order")
    (:3.1 "let $m := map:remove(map:merge(for $i in 1 to 50 return map:entry($i,$i)), (10,20,30)) return deep-equal(map:keys($m), (1 to 9, 11 to 19, 21 to 29, 31 to 50))"
     "TRUE" "removals from the middle do not disturb the rest")
    ;; THE 4.0 FUNCTIONS, which are the ones whose specification says
    ;; "in entry order" in as many words.
    (:4.0 "map:items(map{1:'a',2:'b',3:'c'})" "(a b c)"
     "map:items is in entry order (spec:fn-40#func-map-items “map:items”)")
    (:4.0 "string-join(for $e in map:entries(map{1:'a',2:'b',3:'c'}) return string(map:keys($e)),',')"
     "1,2,3" "map:entries is in entry order (spec:fn-40#func-map-entries “map:entries”)")
    ;; AND THAT THE FOUR AGREE. Even where the order were unspecified,
    ;; a caller zipping keys against items must get matching pairs.
    (:4.0 "deep-equal(map:keys(map{1:'a',2:'b',3:'c'}), map:items(map{1:'a',2:'b',3:'c'}) ! 1)"
     "FALSE" "CONTROL: keys and items are different sequences, not the same one")
    (:4.0 "let $m := map{'x':1,'y':2,'z':3} return deep-equal(map:items($m), map:for-each($m, function($k,$v){$v}))"
     "TRUE" "map:items and map:for-each agree"))
  "(VERSION EXPRESSION ANSWER LABEL), through the PUBLIC API only.")

(defun check-order ()
  (dolist (cell *order-cells*)
    (destructuring-bind (version expr want label) cell
      (incf *checks*)
      (let ((got (ans expr version)))
        (unless (equal got want)
          (fail "~a [~a]: got ~s, wanted ~s" label expr got want))))))

(defun check-the-hazard ()
  "TIER 2 — WHAT CARRIES THE ORDER, asserted below the API.

   Until 2026-10-08 a map was an SBCL hash table and this cell showed the
   freed-slot hazard tier 1 was avoiding. A map is now an XDM-MAP whose
   entry order is its own ordinal trie (src/xdm-map/hamt.lisp), so two
   things carry the order and each is pinned here:

   (1) PERSISTENCE. Deriving maps by removal and insertion never changes
       the map they came from — the property an in-place update would
       break, whatever it did to order.
   (2) THE BUILDER'S ORDER. Past +SMALL-BUILDER+ entries a builder indexes
       its entries in a hash table. Until internal record of 2026-12-14 that table also ORDERED
       them: a put over an existing key was REMHASH then SETF, which kept
       the entry's place only because SBCL reuses the slot just freed, and
       finishing walked the table — on Clozure CL, whose tables do not
       iterate in insertion order, this cell failed (internal record of 2026-12-13). The order
       is now the builder's own list of entries; this cell says so if a
       repeated key ever moves again."
  (let ((xm (find-package "CL-XML-VOCABULARIES/XDM-MAP")))
    (flet ((xm (name &rest args) (apply (find-symbol name xm) args)))
      (incf *checks*)
      (if (not xm)
          (fail "the XDM map protocol is not loaded")
          (let* ((m (xm "MAP-FROM-PAIRS" (mapcar (lambda (k) (cons k k)) '(:a :b :c :d :e))))
                 (before (xm "MAP-KEY-LIST" m))
                 (derived (xm "MAP-WITH" (xm "MAP-WITH" (xm "MAP-WITHOUT" m '(:b :c)) :f :f) :g :g)))
            (unless (and (equal before '(:a :b :c :d :e))
                         (equal (xm "MAP-KEY-LIST" m) before)
                         (equal (xm "MAP-KEY-LIST" derived) '(:a :d :e :f :g)))
              (fail "persistence: the source map became ~s, the derived ~s"
                    (xm "MAP-KEY-LIST" m) (xm "MAP-KEY-LIST" derived)))))
      (incf *checks*)
      (when xm
        (let ((b (xm "MAKE-MAP-BUILDER")))
          (dotimes (i 12) (xm "MAP-BUILDER-PUT" b i i))
          (xm "MAP-BUILDER-PUT" b 3 :again)
          (let ((got (xm "MAP-KEY-LIST" (xm "MAP-BUILDER-FINISH" b))))
            (unless (equal got '(0 1 2 3 4 5 6 7 8 9 10 11))
              (fail "the builder moved a re-put key: ~s" got))))))))

(defun check ()
  "Returns (values PASS REPORT)."
  (let ((*failures* '()) (*checks* 0))
    (if (find-package "CL-XML-VOCABULARIES/MAP")
        (progn (check-order) (check-the-hazard))
        (fail "the map library is not loaded; this suite has nothing to ask"))
    (values (null *failures*)
            (format nil "map-order: ~d checks, ~d failure~:p~{~%    ~a~}"
                    *checks* (length *failures*) (reverse *failures*)))))

(defun report ()
  (multiple-value-bind (pass report) (check)
    (format t "~&~a~%" report)
    ;; UIOP's, not SB-EXT:EXIT: the file reads on Clozure CL (internal record of 2026-12-14)
    (unless pass (uiop:quit 1))))
