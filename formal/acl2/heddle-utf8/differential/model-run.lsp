; formal/acl2/heddle-utf8/differential/model-run.lsp — ACL2 runs the
; CERTIFIED model over the differential's families of buffers and writes,
; per chunk, a fingerprint of every value it computes (RUN-CHUNKS); for
; chunks named, every value, buffer by buffer (RUN-DETAILS). run.sh drives it.
;
; The enumeration of buffers and of operations is the contract with
; heddle-driver.lisp, which computes the same values with heddle's own
; functions in the same order (README, "The differential"):
;
;   A  for I in [0, N), for E in {I+1 .. min(N, I+4)} u {N}, ascending:
;        code, width of the decoder at I with END = E — twice (heddle's
;        %UTF8-CHAR-AT on a simple octet vector, %UTF8-CHAR-AT* on an
;        adjustable one; the model has one decoder)
;   B  the characters of %UTF8-STRING, %DECODE-UTF8-INTO (adjustable
;        vector), %DECODE-UTF8-OCTETS over [0, N): each its count, then its
;        codes
;   C  for I in [1, N], for FLOOR in {0} u {max(0, I-4) .. I-1}, ascending:
;        code, start of %UTF8-CHAR-BEFORE
;   D  for START in {0} u {1 if N > 1}: for FROM in [START, N]:
;        %UTF8-CHAR-COUNT START FROM N; then for K in [0, C+1], C the count
;        to N: %UTF8-OCTET-AFTER START N K
;   family X4 only: A for I = 0, E = 4 (once); C for I = 4, FLOOR = 0.
;
; A value is hashed as 0 for NIL, V+1 for an integer V. Two running hashes
; modulo 2^31-1, multipliers 1000003 and 16807, and the count of values.

(include-book "../count")

(set-inhibit-output-lst '(prove event summary proof-tree observation warning))

(defconst *m* 2147483647)

(defun enc (v) (declare (xargs :mode :program)) (if (integerp v) (+ v 1) 0))

; the accumulator: (h1 h2 n record-p values), VALUES newest first and kept
; only when RECORD-P
(defun acc1 (v a)
  (declare (xargs :mode :program))
  (let ((x (enc v)))
    (list (mod (+ (* (car a) 1000003) x) *m*)
          (mod (+ (* (cadr a) 16807) x) *m*)
          (+ 1 (caddr a))
          (cadddr a)
          (if (cadddr a) (cons x (car (cddddr a))) nil))))

(defun acc-list (vs a)
  (declare (xargs :mode :program))
  (if (endp vs) a (acc-list (cdr vs) (acc1 (car vs) a))))

(defun ends-for (i n e acc)
  ;; E from I+1 to min(N, I+4), then N if not already there; ascending
  (declare (xargs :mode :program))
  (if (or (> e n) (> e (+ i 4)))
      (reverse (if (member n acc) acc (cons n acc)))
    (ends-for i n (+ e 1) (cons e acc))))

(defun loop-range (a b)
  (declare (xargs :mode :program))
  (if (> a b) nil (cons a (loop-range (+ a 1) b))))

(defun floors-for (i)
  (declare (xargs :mode :program))
  (let ((lo (max 0 (- i 4))))
    (if (equal lo 0)
        (loop-range 0 (- i 1))
      (cons 0 (loop-range lo (- i 1))))))

(defun op-a-ends (buf i ends a)
  (declare (xargs :mode :program))
  (if (endp ends) a
    (mv-let (c w) (utf8-decode buf i (car ends))
      (op-a-ends buf i (cdr ends)
                 (acc1 w (acc1 c (acc1 w (acc1 c a))))))))

(defun op-a (buf i n a)
  (declare (xargs :mode :program))
  (if (>= i n) a
    (op-a buf (+ i 1) n (op-a-ends buf i (ends-for i n (+ i 1) nil) a))))

(defun op-b (buf n a)
  (declare (xargs :mode :program))
  (let* ((s (utf8-string buf 0 n))
         (a (acc-list s (acc1 (len s) a)))
         (d (decode-utf8-into buf 0 n))
         (a (acc-list d (acc1 (len d) a)))
         (o (decode-utf8-octets buf 0 n)))
    (acc-list o (acc1 (len o) a))))

(defun op-c-floors (buf i fs a)
  (declare (xargs :mode :program))
  (if (endp fs) a
    (mv-let (c j) (utf8-char-before buf i (car fs))
      (op-c-floors buf i (cdr fs) (acc1 j (acc1 c a))))))

(defun op-c (buf i n a)
  (declare (xargs :mode :program))
  (if (> i n) a
    (op-c buf (+ i 1) n (op-c-floors buf i (floors-for i) a))))

(defun op-d-counts (buf s from n a)
  (declare (xargs :mode :program))
  (if (> from n) a
    (op-d-counts buf s (+ from 1) n (acc1 (utf8-char-count buf s from n) a))))

(defun op-d-afters (buf s n k kmax a)
  (declare (xargs :mode :program))
  (if (> k kmax) a
    (op-d-afters buf s n (+ k 1) kmax (acc1 (utf8-octet-after buf s n k) a))))

(defun op-d-start (buf s n a)
  (declare (xargs :mode :program))
  (let ((a (op-d-counts buf s s n a)))
    (op-d-afters buf s n 0 (+ 1 (utf8-char-count buf s n n)) a)))

(defun op-d (buf n a)
  (declare (xargs :mode :program))
  (let ((a (op-d-start buf 0 n a)))
    (if (> n 1) (op-d-start buf 1 n a) a)))

(defun ops-full (buf a)
  (declare (xargs :mode :program))
  (let ((n (len buf)))
    (op-d buf n (op-c buf 1 n (op-b buf n (op-a buf 0 n a))))))

(defun ops-x4 (buf a)
  (declare (xargs :mode :program))
  (mv-let (c w) (utf8-decode buf 0 4)
    (mv-let (c2 j) (utf8-char-before buf 4 0)
      (acc1 j (acc1 c2 (acc1 w (acc1 c a)))))))

(defun ops (family buf a)
  (declare (xargs :mode :program))
  (if (eq family :x4) (ops-x4 buf a) (ops-full buf a)))

; ------------------------------------------------------------- the families

(defconst *boundary-octets*
  ;; one octet from each edge Table 3-7 draws, and ASCII
  '(#x00 #x41 #x7F #x80 #x81 #x8F #x90 #x9F #xA0 #xBF #xC0 #xC1 #xC2
    #xDF #xE0 #xE1 #xEC #xED #xEE #xEF #xF0 #xF1 #xF3 #xF4 #xF5 #xFF))

(defun range-list (a b) (declare (xargs :mode :program)) (loop-range a b))

; a chunk's buffers, as a function of the family and the chunk index;
; enumerated by a fold so that nothing large is built.

(defun fold-1 (family pre ys a)
  (declare (xargs :mode :program))
  (if (endp ys) a
    (fold-1 family pre (cdr ys) (ops family (append pre (list (car ys))) a))))

(defun fold-2 (family pre xs ys a)
  ;; buffers PRE ++ (x y), x over XS outer, y over YS inner
  (declare (xargs :mode :program))
  (if (endp xs) a
    (fold-2 family pre (cdr xs) ys (fold-1 family (append pre (list (car xs))) ys a))))

(defun fold-3 (family pre xs ys zs a)
  (declare (xargs :mode :program))
  (if (endp xs) a
    (fold-3 family pre (cdr xs) ys zs
            (fold-2 family (append pre (list (car xs))) ys zs a))))

(defconst *all-octets* (loop-range 0 255))
(defconst *continuations* (loop-range #x80 #xBF))

(defun chunk-count (family)
  (declare (xargs :mode :program))
  (case family
    (:x1 1) (:x2 256) (:x3 256) (:x4 65536) (:w4 320)
    (:b4 26) (:r4 256)
    (otherwise 0)))

(defun run-list (family bufs a)
  (declare (xargs :mode :program))
  (if (endp bufs) a (run-list family (cdr bufs) (ops family (car bufs) a))))

(defun run-chunk (family k corpus)
  (declare (xargs :mode :program))
  (let ((a (list 0 0 0 nil nil)))
    (case family
      (:x1 (fold-1 family nil *all-octets* a))
      (:x2 (fold-1 family (list k) *all-octets* a))
      (:x3 (fold-2 family (list k) *all-octets* *all-octets* a))
      (:x4 (fold-2 family (list (floor k 256) (mod k 256)) *all-octets* *all-octets* a))
      (:w4 (fold-2 family (list (+ #xF0 (floor k 64)) (+ #x80 (mod k 64)))
                   *continuations* *continuations* a))
      (:b4 (fold-3 family (list (nth k *boundary-octets*))
                   *boundary-octets* *boundary-octets* *boundary-octets* a))
      (:r4 (fold-3 family (list k)
                   *boundary-octets* *boundary-octets* *boundary-octets* a))
      ;; corpus families: chunk K is the K-th group of buffers
      (otherwise (run-list family (nth k corpus) a)))))

(defun write-chunks (family k kmax corpus channel state)
  ;; CORPUS: for the corpus families, their chunks
  (declare (xargs :mode :program :stobjs state))
  (if (>= k kmax)
      state
    (let ((a (run-chunk family k corpus)))
      (pprogn (princ$ (symbol-name family) channel state)
              (princ$ " " channel state) (princ$ k channel state)
              (princ$ " " channel state) (princ$ (caddr a) channel state)
              (princ$ " " channel state) (princ$ (car a) channel state)
              (princ$ " " channel state) (princ$ (cadr a) channel state)
              (newline channel state)
              (write-chunks family (+ k 1) kmax corpus channel state)))))

(defun run-chunks (family k0 k1 corpus file state)
  ;; chunks K0 <= K < K1 of FAMILY to FILE: "FAMILY K NVALUES H1 H2". CORPUS
  ;; is the family's list of chunks for EDGE and RAND, else NIL.
  (declare (xargs :mode :program :stobjs state))
  (mv-let (channel state) (open-output-channel file :character state)
    (let ((state (write-chunks family k0 k1 corpus channel state)))
      (close-output-channel channel state))))

; ------------------------------------------------------------- detail
; For a chunk whose fingerprints differ: every buffer and every value, one
; buffer per line: "FAMILY K : OCTETS... : VALUES..." (values encoded as
; hashed: 0 for NIL, V+1 for V). The buffers are enumerated again here, as
; RUN-CHUNK does, by the same folds over a recording accumulator.

(defun print-list (xs channel state)
  (declare (xargs :mode :program :stobjs state))
  (if (endp xs) state
    (pprogn (princ$ " " channel state) (princ$ (car xs) channel state)
            (print-list (cdr xs) channel state))))

(defun detail-bufs (family k bufs channel state)
  (declare (xargs :mode :program :stobjs state))
  (if (endp bufs) state
    (let ((a (ops family (car bufs) (list 0 0 0 t nil))))
      (pprogn (princ$ (symbol-name family) channel state)
              (princ$ " " channel state) (princ$ k channel state)
              (princ$ " :" channel state)
              (print-list (car bufs) channel state)
              (princ$ " :" channel state)
              (print-list (reverse (car (cddddr a))) channel state)
              (newline channel state)
              (detail-bufs family k (cdr bufs) channel state)))))

(mutual-recursion
(defun cross (pre xss)
  ;; every PRE ++ (x1 ... xn), xi over the i-th of XSS, first outermost
  (declare (xargs :mode :program))
  (if (endp xss) (list pre)
    (cross-each pre (car xss) (cdr xss))))

(defun cross-each (pre xs rest)
  (declare (xargs :mode :program))
  (if (endp xs) nil
    (append (cross (append pre (list (car xs))) rest)
            (cross-each pre (cdr xs) rest)))))

(defun chunk-bufs (family k corpus)
  (declare (xargs :mode :program))
  (case family
    (:x1 (cross nil (list *all-octets*)))
    (:x2 (cross (list k) (list *all-octets*)))
    (:x3 (cross (list k) (list *all-octets* *all-octets*)))
    (:x4 (cross (list (floor k 256) (mod k 256)) (list *all-octets* *all-octets*)))
    (:w4 (cross (list (+ #xF0 (floor k 64)) (+ #x80 (mod k 64)))
                (list *continuations* *continuations*)))
    (:b4 (cross (list (nth k *boundary-octets*))
                (list *boundary-octets* *boundary-octets* *boundary-octets*)))
    (:r4 (cross (list k) (list *boundary-octets* *boundary-octets* *boundary-octets*)))
    (otherwise (nth k corpus))))

(defun write-details (fks corpora channel state)
  ;; FKS: ((family . k) ...); CORPORA: ((family . chunks) ...)
  (declare (xargs :mode :program :stobjs state))
  (if (endp fks) state
    (let* ((family (car (car fks))) (k (cdr (car fks)))
           (corpus (cdr (assoc-eq family corpora))))
      (pprogn (detail-bufs family k (chunk-bufs family k corpus) channel state)
              (write-details (cdr fks) corpora channel state)))))

(defun run-details (fks corpora file state)
  (declare (xargs :mode :program :stobjs state))
  (mv-let (channel state) (open-output-channel file :character state)
    (let ((state (write-details fks corpora channel state)))
      (close-output-channel channel state))))
