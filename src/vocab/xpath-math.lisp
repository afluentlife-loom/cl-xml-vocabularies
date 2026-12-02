;;;; xpath-math.lisp — XPath math functions
;;;;
;;;; URI: http://www.w3.org/2005/xpath-functions/math
;;;; Conventional prefix: math

(cl-xml-xmlns:define-xml-vocabulary math
  :full-name "com.afluentlife.math"
  :uri "http://www.w3.org/2005/xpath-functions/math"
  :exports ("pi" "exp" "exp10" "log" "log10" "pow" "sqrt"
            "sin" "cos" "tan" "asin" "acos" "atan" "atan2"
            ;; --- F&O 4.0 (2026-09-21) ---
            ;; The namespace is the same in 4.0; 4.0 simply declares
            ;; more names in it, so the names belong here and the
            ;; VERSION gate lives at resolution (ENV-RESOLVE-FUNCTION),
            ;; not in the vocabulary.
            "e" "sinh" "cosh" "tanh"))
