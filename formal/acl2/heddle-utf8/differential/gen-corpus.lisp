;;; formal/acl2/heddle-utf8/differential/gen-corpus.lisp — the corpus the
;;; exhaustive families do not reach: buffers longer than four octets, the
;;; boundaries in context, and a seeded random corpus of mixed well-formed
;;; and ill-formed text. Plain Common Lisp, no system loaded:
;;;
;;;   CORPUS_OUT=corpus.lsp CORPUS_SEED=7919 CORPUS_RANDOM=100000 \
;;;     sbcl --script gen-corpus.lisp
;;;
;;; Writes two forms ACL2 and SBCL both read:
;;;   (defconst *edge-corpus* '(CHUNK ...))
;;;   (defconst *rand-corpus* '(CHUNK ...))
;;; a CHUNK being a list of buffers, a buffer a list of octets. The random
;;; numbers are Park and Miller's minimal standard generator, so the corpus
;;; is the same on every implementation for one seed.

(defvar *state* 1)

(defun rnd (n)
  "An integer in [0, N)."
  (setf *state* (mod (* *state* 16807) 2147483647))
  (mod *state* n))

(defun pick (list) (nth (rnd (length list)) list))

(defun encode (c)
  "Table 3-6: the octets of scalar value C."
  (cond ((< c #x80) (list c))
        ((< c #x800) (list (logior #xC0 (ash c -6)) (logior #x80 (logand c #x3F))))
        ((< c #x10000) (list (logior #xE0 (ash c -12))
                             (logior #x80 (logand (ash c -6) #x3F))
                             (logior #x80 (logand c #x3F))))
        (t (list (logior #xF0 (ash c -18))
                 (logior #x80 (logand (ash c -12) #x3F))
                 (logior #x80 (logand (ash c -6) #x3F))
                 (logior #x80 (logand c #x3F))))))

(defun raw (c)
  "The octets Table 3-6's bit pattern gives C, scalar value or not (a
   surrogate, or above 10FFFF while it fits four octets)."
  (encode c))

(defparameter *scalar-edges*
  '(#x0 #x7F #x80 #x7FF #x800 #xFFF #x1000 #xCFFF #xD000 #xD7FF #xE000
    #xFFFD #xFFFE #xFFFF #x10000 #x3FFFF #x40000 #xFFFFF #x100000 #x10FFFF))

(defparameter *ill-formed*
  ;; overlongs, whole and truncated
  '((#xC0 #x80) (#xC0 #xAF) (#xC1 #xBF) (#xE0 #x80 #x80) (#xE0 #x9F #xBF)
    (#xE0 #x80) (#xF0 #x80 #x80 #x80) (#xF0 #x8F #xBF #xBF) (#xF0 #x80 #x80)
    (#xF0 #x8F)
    ;; surrogates D800-DFFF, whole and truncated
    (#xED #xA0 #x80) (#xED #xAF #xBF) (#xED #xB0 #x80) (#xED #xBF #xBF)
    (#xED #xA0) (#xED #xBF)
    ;; above 10FFFF
    (#xF4 #x90 #x80 #x80) (#xF4 #xBF #xBF #xBF) (#xF5 #x80 #x80 #x80)
    (#xF7 #xBF #xBF #xBF) (#xF8 #x88 #x80 #x80 #x80) (#xFC #x84 #x80 #x80 #x80 #x80)
    (#xFE) (#xFF) (#xF4 #x90)
    ;; lone continuations, and leads without them
    (#x80) (#xBF) (#x80 #x80 #x80 #x80 #x80) (#xC2) (#xE1) (#xF1) (#xE1 #x80)
    (#xF1 #x80) (#xF1 #x80 #x80)
    ;; Unicode ch. 3, Tables 3-8 to 3-11
    (#xC0 #xAF #xE0 #x80 #xBF #xF0 #x81 #x82 #x41)
    (#xED #xA0 #x80 #xED #xBF #xBF #xED #xAF #x41)
    (#xF4 #x91 #x92 #x93 #xFF #x41 #x80 #xBF #x42)
    (#xE1 #x80 #xE2 #xF0 #x91 #x92 #xF1 #xBF #x41)))

(defun prefixes (octets)
  (loop for k from 1 to (length octets) collect (subseq octets 0 k)))

(defun contexts (octets)
  "OCTETS alone, between 'a' and 'b', twice, and after a well-formed
   character of each width."
  (list octets
        (append '(#x61) octets '(#x62))
        (append octets octets)
        (append '(#x61) octets)
        (append octets '(#x62))
        (append (encode #xE9) octets (encode #xE9))
        (append (encode #x20AC) octets)
        (append (encode #x1F600) octets (encode #x1F600))))

(defun edge-buffers ()
  (let ((bufs '()))
    (dolist (c *scalar-edges*)
      ;; the character, every truncation of it, and in context
      (dolist (p (prefixes (encode c)))
        (dolist (b (contexts p)) (push b bufs))))
    (dolist (s *ill-formed*)
      (dolist (p (prefixes s))
        (dolist (b (contexts p)) (push b bufs))))
    ;; every surrogate, and the first and last of each plane beyond 10FFFF
    ;; that four octets reach, in context
    (loop for c from #xD800 to #xDFFF
          do (push (append '(#x61) (raw c) '(#x62)) bufs))
    (loop for c from #x110000 to #x1FFFFF by #x10000
          do (push (append '(#x61) (raw c) '(#x62)) bufs)
             (push (append '(#x61) (raw (+ c #xFFFF)) '(#x62)) bufs))
    (nreverse bufs)))

(defun random-piece ()
  "One piece of mixed text: mostly well-formed, some ill-formed."
  (case (rnd 10)
    ((0 1 2) (list (+ #x20 (rnd 95))))
    (3 (encode (+ #x80 (rnd (- #x800 #x80)))))
    (4 (encode (let ((c (+ #x800 (rnd (- #x10000 #x800)))))
                 (if (<= #xD800 c #xDFFF) (+ c #x800) c))))
    (5 (encode (+ #x10000 (rnd (- #x110000 #x10000)))))
    (6 (let ((s (encode (+ #x80 (rnd (- #x110000 #x80))))))
         ;; a truncated character, when it is longer than one octet
         (if (rest s) (subseq s 0 (1+ (rnd (1- (length s))))) s)))
    (7 (list (rnd 256)))
    (8 (pick *ill-formed*))
    (t (raw (+ #xD800 (rnd #x800))))))

(defun random-buffer ()
  (let ((goal (rnd 17)) (buf '()))
    (loop while (< (length buf) goal)
          do (setf buf (append buf (random-piece))))
    (if (> (length buf) 24) (subseq buf 0 24) buf)))

(defun chunks (list size)
  (loop while list
        collect (loop repeat size while list collect (pop list))))

(defun env (name default)
  (let ((v (sb-ext:posix-getenv name)))
    (if (and v (plusp (length v))) v default)))

(let* ((out (env "CORPUS_OUT" "corpus.lsp"))
       (seed (parse-integer (env "CORPUS_SEED" "7919")))
       (count (parse-integer (env "CORPUS_RANDOM" "100000")))
       (edge (edge-buffers)))
  (setf *state* (max 1 (mod seed 2147483647)))
  (let ((rand (loop repeat count collect (random-buffer))))
    (with-open-file (s out :direction :output :if-exists :supersede)
      (with-standard-io-syntax
        (let ((*print-base* 10) (*print-readably* nil) (*print-right-margin* 100))
          (format s "; ~D edge buffers, ~D random (seed ~D)~%"
                  (length edge) count seed)
          (format s "(defconst *edge-corpus* '~S)~%" (chunks edge 500))
          (format s "(defconst *rand-corpus* '~S)~%" (chunks rand 1000)))))
    (with-open-file (s (concatenate 'string out ".chunks") :direction :output
                                                            :if-exists :supersede)
      (format s "EDGE ~D~%RAND ~D~%" (ceiling (length edge) 500) (ceiling count 1000)))
    (format t "corpus: ~D edge buffers, ~D random (seed ~D) -> ~A~%"
            (length edge) count seed out)))
