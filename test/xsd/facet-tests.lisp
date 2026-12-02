;;;; facet-tests.lisp — Tests for facet compilation and
;;;; VALIDATE-AGAINST-TYPE.
;;;;
;;;; Three layers:
;;;;   1. Built-in types have compiled validators (xs:int, etc.)
;;;;   2. User-defined types get validators at walk time
;;;;   3. VALIDATE-AGAINST-TYPE walks the base chain correctly,
;;;;      first-declaration-wins

(in-package #:cl-xml-vocabularies/xsd-test)

;;; ===================================================================
;;; Built-in validators
;;; ===================================================================

(defun test-builtin-range-validators ()
  (format t "~%=== facets: built-in numeric range validators ===~%")
  (let ((xs-int (xt "int"))
        (xs-unsigned-byte (xt "unsignedByte"))
        (xs-positive-integer (xt "positiveInteger")))
    (check "xs:int accepts 0"
           (nth-value 0 (xsd:validate-against-type 0 xs-int)) t)
    (check "xs:int accepts 2147483647 (max)"
           (nth-value 0 (xsd:validate-against-type 2147483647 xs-int)) t)
    (check "xs:int REJECTS 2147483648"
           (nth-value 0 (xsd:validate-against-type 2147483648 xs-int)) nil)
    (check "xs:int rejection reports :max-inclusive"
           (nth-value 1 (xsd:validate-against-type 2147483648 xs-int))
           :max-inclusive)
    (check "xs:int accepts -2147483648 (min)"
           (nth-value 0 (xsd:validate-against-type -2147483648 xs-int)) t)
    (check "xs:int REJECTS -2147483649"
           (nth-value 0 (xsd:validate-against-type -2147483649 xs-int)) nil)
    (check "xs:unsignedByte accepts 0"
           (nth-value 0 (xsd:validate-against-type 0 xs-unsigned-byte)) t)
    (check "xs:unsignedByte accepts 255"
           (nth-value 0 (xsd:validate-against-type 255 xs-unsigned-byte)) t)
    (check "xs:unsignedByte REJECTS 256"
           (nth-value 0 (xsd:validate-against-type 256 xs-unsigned-byte)) nil)
    (check "xs:positiveInteger accepts 1"
           (nth-value 0 (xsd:validate-against-type 1 xs-positive-integer)) t)
    (check "xs:positiveInteger REJECTS 0"
           (nth-value 0 (xsd:validate-against-type 0 xs-positive-integer)) nil)
    (check "xs:positiveInteger REJECTS -1"
           (nth-value 0 (xsd:validate-against-type -1 xs-positive-integer)) nil)))

(defun test-builtin-pattern-validator ()
  (format t "~%=== facets: built-in pattern (xs:integer regex) ===~%")
  ;; xs:integer declares pattern "[\\-+]?[0-9]+". xs:integer's
  ;; validators are compiled at type-construction, so we just call
  ;; VALIDATE-AGAINST-TYPE with a STRING value and check pattern hits.
  (let ((xs-integer (xt "integer")))
    ;; Pattern-only check: we need to bypass the max-inclusive/
    ;; min-inclusive constraints (which take numbers, not strings).
    ;; Just check the pattern validator directly.
    (let ((pat-validator
            (cdr (assoc :pattern
                        (xsd:xsd-atomic-type-validators xs-integer)))))
      (check "pattern accepts '42'"  (funcall pat-validator "42")  t)
      (check "pattern accepts '-7'"  (funcall pat-validator "-7")  t)
      (check "pattern accepts '+9'"  (funcall pat-validator "+9")  t)
      (check "pattern REJECTS 'abc'" (funcall pat-validator "abc") nil)
      (check "pattern REJECTS '3.14'" (funcall pat-validator "3.14") nil)
      (check "pattern REJECTS '' (empty)" (funcall pat-validator "") nil))))

;;; ===================================================================
;;; User-defined types get validators at walk time
;;; ===================================================================

(defun test-walker-compiles-validators ()
  (format t "~%=== facets: walker compiles user-type validators ===~%")
  (let* ((ns "http://example.com/facet-tests-walker")
         (tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xs "targetNamespace") . ,ns))
             (,(xs "simpleType")
              ((,(xs "name") . "Percent"))
              (,(xs "restriction")
               ((,(xs "base") . "xs:decimal"))
               (,(xs "minInclusive") ((,(xs "value") . "0")))
               (,(xs "maxInclusive") ((,(xs "value") . "100")))))))
         (registry (xsd:walk-schema tree))
         (percent (xsd:find-type registry
                                 (xsd:make-qname ns "Percent"))))
    (check "Percent accepts 0"
           (nth-value 0 (xsd:validate-against-type 0 percent)) t)
    (check "Percent accepts 50"
           (nth-value 0 (xsd:validate-against-type 50 percent)) t)
    (check "Percent accepts 100"
           (nth-value 0 (xsd:validate-against-type 100 percent)) t)
    (check "Percent REJECTS -1"
           (nth-value 0 (xsd:validate-against-type -1 percent)) nil)
    (check "Percent REJECTS 101"
           (nth-value 0 (xsd:validate-against-type 101 percent)) nil)
    (check "Percent REJECTS 50.5 → rational; still in range"
           (nth-value 0 (xsd:validate-against-type 1/2 percent)) t)
    (check "Percent REJECTS non-number"
           (nth-value 0 (xsd:validate-against-type "50" percent)) nil)))

;;; ===================================================================
;;; Enumeration — multiple entries collapse, membership test
;;; ===================================================================

(defun test-enumeration-validator ()
  (format t "~%=== facets: enumeration (multiple entries → membership) ===~%")
  (let* ((ns "http://example.com/facet-tests-enum")
         (tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xs "targetNamespace") . ,ns))
             (,(xs "simpleType")
              ((,(xs "name") . "Status"))
              (,(xs "restriction")
               ((,(xs "base") . "xs:string"))
               (,(xs "enumeration") ((,(xs "value") . "active")))
               (,(xs "enumeration") ((,(xs "value") . "inactive")))
               (,(xs "enumeration") ((,(xs "value") . "pending")))))))
         (registry (xsd:walk-schema tree))
         (status (xsd:find-type registry
                                (xsd:make-qname ns "Status"))))
    (check "Status accepts 'active'"
           (nth-value 0 (xsd:validate-against-type "active" status)) t)
    (check "Status accepts 'inactive'"
           (nth-value 0 (xsd:validate-against-type "inactive" status)) t)
    (check "Status accepts 'pending'"
           (nth-value 0 (xsd:validate-against-type "pending" status)) t)
    (check "Status REJECTS 'paused'"
           (nth-value 0 (xsd:validate-against-type "paused" status)) nil)
    (check "Status rejection reports :enumeration"
           (nth-value 1 (xsd:validate-against-type "paused" status))
           :enumeration)))

;;; ===================================================================
;;; Length facets
;;; ===================================================================

(defun test-length-facets ()
  (format t "~%=== facets: length / min-length / max-length ===~%")
  (let* ((ns "http://example.com/facet-tests-length")
         (tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xs "targetNamespace") . ,ns))
             (,(xs "simpleType")
              ((,(xs "name") . "ShortName"))
              (,(xs "restriction")
               ((,(xs "base") . "xs:string"))
               (,(xs "minLength") ((,(xs "value") . "2")))
               (,(xs "maxLength") ((,(xs "value") . "10")))))
             (,(xs "simpleType")
              ((,(xs "name") . "FiveLetter"))
              (,(xs "restriction")
               ((,(xs "base") . "xs:string"))
               (,(xs "length") ((,(xs "value") . "5")))))))
         (registry (xsd:walk-schema tree))
         (short-name (xsd:find-type registry (xsd:make-qname ns "ShortName")))
         (five-letter (xsd:find-type registry (xsd:make-qname ns "FiveLetter"))))
    (check "ShortName accepts 'ok'"
           (nth-value 0 (xsd:validate-against-type "ok" short-name)) t)
    (check "ShortName REJECTS 'a' (too short)"
           (nth-value 0 (xsd:validate-against-type "a" short-name)) nil)
    (check "ShortName accepts 'abcdefghij' (max 10)"
           (nth-value 0 (xsd:validate-against-type "abcdefghij" short-name)) t)
    (check "ShortName REJECTS 'abcdefghijk' (too long)"
           (nth-value 0 (xsd:validate-against-type "abcdefghijk" short-name)) nil)
    (check "FiveLetter accepts 'hello'"
           (nth-value 0 (xsd:validate-against-type "hello" five-letter)) t)
    (check "FiveLetter REJECTS 'hi'"
           (nth-value 0 (xsd:validate-against-type "hi" five-letter)) nil)
    (check "FiveLetter REJECTS 'helloworld'"
           (nth-value 0 (xsd:validate-against-type "helloworld" five-letter)) nil)))

;;; ===================================================================
;;; Numeric precision — :fraction-digits / :total-digits
;;; ===================================================================

(defun test-precision-facets ()
  (format t "~%=== facets: fraction-digits / total-digits ===~%")
  (let* ((ns "http://example.com/facet-tests-precision")
         (tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xs "targetNamespace") . ,ns))
             ;; Money: ≤ 2 fractional digits, ≤ 8 total digits.
             ;;   range: 0.01 ... 999999.99
             (,(xs "simpleType")
              ((,(xs "name") . "Money"))
              (,(xs "restriction")
               ((,(xs "base") . "xs:decimal"))
               (,(xs "fractionDigits") ((,(xs "value") . "2")))
               (,(xs "totalDigits") ((,(xs "value") . "8")))))
             ;; CountryCode: ≤ 3 total digits, integer-only.
             (,(xs "simpleType")
              ((,(xs "name") . "CountryCode"))
              (,(xs "restriction")
               ((,(xs "base") . "xs:integer"))
               (,(xs "totalDigits") ((,(xs "value") . "3")))))))
         (registry (xsd:walk-schema tree))
         (money (xsd:find-type registry (xsd:make-qname ns "Money")))
         (cc    (xsd:find-type registry (xsd:make-qname ns "CountryCode"))))
    ;; --- Money: fractionDigits=2, totalDigits=8 ---
    (check "Money accepts 15.99 (2 frac, 4 total)"
           (nth-value 0 (xsd:validate-against-type 1599/100 money)) t)
    (check "Money accepts 999999.99 (2 frac, 8 total)"
           (nth-value 0 (xsd:validate-against-type 99999999/100 money)) t)
    (check "Money REJECTS 15.999 (3 frac > 2)"
           (nth-value 0 (xsd:validate-against-type 15999/1000 money)) nil)
    (check "Money 15.999 reports :fraction-digits"
           (nth-value 1 (xsd:validate-against-type 15999/1000 money))
           :fraction-digits)
    (check "Money REJECTS 1234567.89 (9 total > 8)"
           (nth-value 0 (xsd:validate-against-type 123456789/100 money)) nil)
    (check "Money 1234567.89 reports :total-digits"
           (nth-value 1 (xsd:validate-against-type 123456789/100 money))
           :total-digits)
    (check "Money accepts integer 100 (0 frac, 3 total)"
           (nth-value 0 (xsd:validate-against-type 100 money)) t)
    (check "Money REJECTS NaN"
           (nth-value 0 (xsd:validate-against-type
                         cl-xml-vocabularies/xnum:+nan+ money)) nil)
    ;; --- CountryCode: totalDigits=3 ---
    (check "CountryCode accepts 0"
           (nth-value 0 (xsd:validate-against-type 0 cc)) t)
    (check "CountryCode accepts 999"
           (nth-value 0 (xsd:validate-against-type 999 cc)) t)
    (check "CountryCode REJECTS 1000 (4 total > 3)"
           (nth-value 0 (xsd:validate-against-type 1000 cc)) nil)
    (check "CountryCode REJECTS -1234 (4 total > 3)"
           (nth-value 0 (xsd:validate-against-type -1234 cc)) nil)))

;;; ===================================================================
;;; Pattern facets (user-declared)
;;; ===================================================================

(defun test-pattern-facet ()
  (format t "~%=== facets: user-declared pattern (postcode) ===~%")
  (let* ((ns "http://example.com/facet-tests-pattern")
         (tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xs "targetNamespace") . ,ns))
             (,(xs "simpleType")
              ((,(xs "name") . "AUPostcode"))
              (,(xs "restriction")
               ((,(xs "base") . "xs:string"))
               (,(xs "pattern") ((,(xs "value") . "[0-9]{4}")))))))
         (registry (xsd:walk-schema tree))
         (au-postcode (xsd:find-type registry
                                     (xsd:make-qname ns "AUPostcode"))))
    (check "AUPostcode accepts '4000'"
           (nth-value 0 (xsd:validate-against-type "4000" au-postcode)) t)
    (check "AUPostcode accepts '2000'"
           (nth-value 0 (xsd:validate-against-type "2000" au-postcode)) t)
    (check "AUPostcode REJECTS '200' (too short)"
           (nth-value 0 (xsd:validate-against-type "200" au-postcode)) nil)
    (check "AUPostcode REJECTS '40000' (too long)"
           (nth-value 0 (xsd:validate-against-type "40000" au-postcode)) nil)
    (check "AUPostcode REJECTS 'XYZW'"
           (nth-value 0 (xsd:validate-against-type "XYZW" au-postcode)) nil)))

;;; ===================================================================
;;; Base-chain walk + first-declaration-wins
;;; ===================================================================

(defun test-base-chain-validator-walk ()
  (format t "~%=== facets: base chain walk (derived restrictions) ===~%")
  (let* ((ns "http://example.com/facet-tests-inherit")
         (tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xmlns-sym "demo") . ,ns)
              (,(xs "targetNamespace") . ,ns))
             ;; Score: xs:decimal restricted to [0, 100]
             (,(xs "simpleType")
              ((,(xs "name") . "Score"))
              (,(xs "restriction")
               ((,(xs "base") . "xs:decimal"))
               (,(xs "minInclusive") ((,(xs "value") . "0")))
               (,(xs "maxInclusive") ((,(xs "value") . "100")))))
             ;; TopScore: Score restricted to [90, 100] — narrows min
             (,(xs "simpleType")
              ((,(xs "name") . "TopScore"))
              (,(xs "restriction")
               ((,(xs "base") . "demo:Score"))
               (,(xs "minInclusive") ((,(xs "value") . "90")))))))
         (registry (xsd:walk-schema tree))
         (score (xsd:find-type registry (xsd:make-qname ns "Score")))
         (top-score (xsd:find-type registry (xsd:make-qname ns "TopScore"))))
    ;; Score baseline
    (check "Score accepts 50" (nth-value 0 (xsd:validate-against-type 50 score)) t)
    ;; TopScore narrows min-inclusive
    (check "TopScore accepts 95"
           (nth-value 0 (xsd:validate-against-type 95 top-score)) t)
    (check "TopScore REJECTS 50 (below narrowed min)"
           (nth-value 0 (xsd:validate-against-type 50 top-score)) nil)
    ;; TopScore inherits max-inclusive from Score
    (check "TopScore REJECTS 101 (above inherited max)"
           (nth-value 0 (xsd:validate-against-type 101 top-score)) nil)
    (check "TopScore rejection for 101 attributes failure to Score"
           (nth-value 2 (xsd:validate-against-type 101 top-score))
           score)))

(defun test-pattern-steps ()
  "XSD 1.1 Part 2 §4.3.4.2: a step's patterns OR, the steps' AND —
   through BOTH chain walkers, VALIDATE-AGAINST-TYPE (fail-fast) and
   COLLECT-TYPE-VIOLATIONS (every violation), which select facets the
   same way and must agree."
  (format t "~%=== facets: patterns OR within a step, AND across steps ===~%")
  (let* ((ns "http://example.com/facet-tests-pattern-steps")
         (tree
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xmlns-sym "demo") . ,ns)
              (,(xs "targetNamespace") . ,ns))
             ;; AorB: two patterns on ONE step
             (,(xs "simpleType")
              ((,(xs "name") . "AorB"))
              (,(xs "restriction")
               ((,(xs "base") . "xs:string"))
               (,(xs "pattern") ((,(xs "value") . "a+")))
               (,(xs "pattern") ((,(xs "value") . "b+")))))
             ;; Lower, then Three restricting it: two steps
             (,(xs "simpleType")
              ((,(xs "name") . "Lower"))
              (,(xs "restriction")
               ((,(xs "base") . "xs:string"))
               (,(xs "pattern") ((,(xs "value") . "[a-z]+")))))
             (,(xs "simpleType")
              ((,(xs "name") . "Three"))
              (,(xs "restriction")
               ((,(xs "base") . "demo:Lower"))
               (,(xs "pattern") ((,(xs "value") . ".{3}")))))))
         (registry (xsd:walk-schema tree))
         (aorb (xsd:find-type registry (xsd:make-qname ns "AorB")))
         (three (xsd:find-type registry (xsd:make-qname ns "Three"))))
    (flet ((both (value type)
             (list (nth-value 0 (xsd:validate-against-type value type))
                   (null (xsd:collect-type-violations value type)))))
      (check "AorB `aa': the first pattern" (both "aa" aorb) '(t t))
      (check "AorB `bb': the SECOND pattern (ORed)" (both "bb" aorb) '(t t))
      (check "AorB `ab': neither (control)" (both "ab" aorb) '(nil nil))
      (check "Three `abc': both steps" (both "abc" three) '(t t))
      (check "Three `ABC': the derived step only (ANDed: REJECTED)" (both "ABC" three) '(nil nil))
      (check "Three `abcd': the base step only (control)" (both "abcd" three) '(nil nil)))))

;;; ===================================================================
;;; Define-schema-vocabulary flow — validators are live in *REGISTRY*
;;; ===================================================================

(defun test-define-schema-vocabulary-validators ()
  (format t "~%=== facets: validators reachable via *REGISTRY* ===~%")
  (let ((full-name "com.afluentlife.test.fv-rating"))
    (tear-down-test-package full-name)
    (let* ((ns "http://example.com/fv-rating")
           (schema-form
             `(,(xs "schema")
               ((,(xmlns-sym "xs") . ,+xs-uri+)
                (,(xs "targetNamespace") . ,ns))
               (,(xs "simpleType")
                ((,(xs "name") . "Rating"))
                (,(xs "restriction")
                 ((,(xs "base") . "xs:int"))
                 (,(xs "minInclusive") ((,(xs "value") . "1")))
                 (,(xs "maxInclusive") ((,(xs "value") . "5"))))))))
      (make-test-vocabulary 'fv-rating full-name ns schema-form)
      (let* ((pkg (find-package full-name))
             (registry (symbol-value (find-symbol "*REGISTRY*" pkg)))
             (rating (xsd:find-type registry (xsd:make-qname ns "Rating"))))
        (check "Rating validators compiled"
               (length (xsd:xsd-atomic-type-validators rating)) 2)
        (check "Rating accepts 3"
               (nth-value 0 (xsd:validate-against-type 3 rating)) t)
        (check "Rating REJECTS 0"
               (nth-value 0 (xsd:validate-against-type 0 rating)) nil)
        (check "Rating REJECTS 6"
               (nth-value 0 (xsd:validate-against-type 6 rating)) nil)))))
