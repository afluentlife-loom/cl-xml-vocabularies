;;;; xpath-array.lisp — XPath 3.1 array functions
;;;;
;;;; URI: http://www.w3.org/2005/xpath-functions/array
;;;; Conventional prefix: array

(cl-xml-xmlns:define-xml-vocabulary array
  :full-name "com.afluentlife.array"
  :uri "http://www.w3.org/2005/xpath-functions/array"
  :exports ("size" "get" "put" "append" "subarray"
            "remove" "insert-before"
            "head" "tail" "reverse" "join"
            "for-each" "filter"
            "fold-left" "fold-right" "for-each-pair"
            "sort" "flatten"
            ;; --- F&O 4.0 (2026-09-21) ---
            ;; The namespace is the same in 4.0; 4.0 simply declares
            ;; more names in it, so the names belong here and the
            ;; VERSION gate lives at resolution (ENV-RESOLVE-FUNCTION),
            ;; not in the vocabulary.
            "empty" "foot" "trunk" "items" "split" "slice"
            ;; the sequence family (afl-f4 F2, 2026-10-11)
            "index-where"
            ;; sorting (afl-f4 F3)
            "sort-by" "sort-with"
            ;; maps and arrays (afl-f4 F4)
            "build" "index-of"
            ;; JNodes (J6, 2026-10-15)
            "members" "of-members"))
