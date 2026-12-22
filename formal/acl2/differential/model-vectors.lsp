; formal/acl2/differential/model-vectors.lsp — the model's side of the
; differential test.  run.sh loads it in ACL2 from formal/acl2/differential/.
;
; It includes the CERTIFIED books, so the functions executed are the very
; definitions the theorems are about.  RTF-BITS, RTF-CORE and RTF-VALUE are
; guard-verified, so ACL2 runs their compiled Common Lisp; that this
; computes what the logical definition says is ACL2's guard theorem.  The
; model is not translated or re-typed anywhere: the vectors come from it.
;
; One line per corpus rational R:
;   DBITS SBITS DC DE SC SE NBITS
; DBITS / SBITS: RTF-BITS at binary64 / binary32 (a natural, or INF+ /
; INF-); DC DE: the model's double value as C x 2^DE with C odd (signed), or
; 0 0 for zero, or INF INF; SC SE likewise for the float; NBITS: the model's
; double value narrowed to binary32 by the model (RTF-BITS of it), or - when
; the double is infinite -- the narrowing the key function asks the host's
; COERCE for.

(include-book "rtl/rel11/portcullis" :dir :system)
(in-package "RTL")
(include-book "../keys")

(defun odd-part (c e)
  (declare (xargs :mode :program))
  (if (or (zerop c) (oddp c)) (mv c e) (odd-part (/ c 2) (+ e 1))))

(defun emit-bits (b chan state)
  (declare (xargs :mode :program :stobjs state))
  (cond ((eq b :+inf) (princ$ "INF+" chan state))
        ((eq b :-inf) (princ$ "INF-" chan state))
        (t (princ$ b chan state))))

(defun emit-value (r double chan state)
  (declare (xargs :mode :program :stobjs state))
  (if (= r 0)
      (princ$ "0 0" chan state)
    (mv-let (overflow c e) (rtf-core (abs (numerator r)) (denominator r) double)
      (if overflow
          (princ$ "INF INF" chan state)
        (mv-let (c e) (odd-part c e)
          (pprogn (princ$ (if (< r 0) (- c) c) chan state)
                  (princ$ " " chan state)
                  (princ$ (if (= c 0) 0 e) chan state)))))))

(defun emit-all (lst chan state)
  (declare (xargs :mode :program :stobjs state))
  (if (endp lst)
      state
    (let* ((r (car lst))
           (dv (rtf-value r t)))
      (pprogn (emit-bits (rtf-bits r t) chan state)
              (princ$ " " chan state)
              (emit-bits (rtf-bits r nil) chan state)
              (princ$ " " chan state)
              (emit-value r t chan state)
              (princ$ " " chan state)
              (emit-value r nil chan state)
              (princ$ " " chan state)
              (if (rationalp dv)
                  (emit-bits (rtf-bits dv nil) chan state)
                (princ$ "-" chan state))
              (newline chan state)
              (emit-all (cdr lst) chan state)))))

(defun write-vectors (lst path state)
  (declare (xargs :mode :program :stobjs state))
  (mv-let (chan state) (open-output-channel path :character state)
    (pprogn (emit-all lst chan state)
            (close-output-channel chan state))))

; run.sh then loads the corpus (a DEFCONST of *CORPUS*) and calls
;   (write-vectors *corpus* "<out>" state)
