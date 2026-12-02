;;;; xpath-map.lisp — XPath 3.1 map functions
;;;;
;;;; URI: http://www.w3.org/2005/xpath-functions/map
;;;; Conventional prefix: map

(cl-xml-xmlns:define-xml-vocabulary map
  :full-name "com.afluentlife.map"
  :uri "http://www.w3.org/2005/xpath-functions/map"
  :exports ("merge" "size" "keys" "contains" "get" "find"
            "put" "entry" "remove" "for-each"
            ;; NOT map:new (the 2014 drafts' name for map:merge): the
            ;; namespace is RESERVED (XSLT 3.0 §5.1.3), so a name no
            ;; published spec defines is XPST0017 here, as on every
            ;; conforming processor (maps-901a-e). Removed 2026-10-04.
            ;; --- F&O 4.0 (2026-09-21) ---
            ;; The namespace is the same in 4.0; 4.0 simply declares
            ;; more names in it, so the names belong here and the
            ;; VERSION gate lives at resolution (ENV-RESOLVE-FUNCTION),
            ;; not in the vocabulary.
            "empty" "items" "entries"
            ;; maps and arrays (afl-f4 F4, 2026-10-11)
            "build" "filter"))
