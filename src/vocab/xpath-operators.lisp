;;;; xpath-operators.lisp — XPath operator namespace
;;;;
;;;; URI: http://www.w3.org/2005/xpath-functions/op
;;;; No conventional prefix (operators are not called by name in XPath
;;;; expressions — they are invoked via syntax like +, *, eq, etc.)
;;;;
;;;; These names exist for specification reference and for
;;;; implementations that need to reference operator identities.

(cl-xml-xmlns:define-xml-vocabulary op
  :full-name "com.afluentlife.op"
  :uri "http://www.w3.org/2005/xpath-functions/op"
  :exports (;; --- Numeric arithmetic ---
            "numeric-add" "numeric-subtract"
            "numeric-multiply" "numeric-divide"
            "numeric-integer-divide" "numeric-mod"
            "numeric-unary-plus" "numeric-unary-minus"
            ;; --- Numeric comparison ---
            "numeric-equal" "numeric-less-than"
            "numeric-greater-than"
            ;; --- Boolean ---
            "boolean-equal" "boolean-less-than"
            "boolean-greater-than"
            ;; --- String comparison ---
            "string-equal" "string-less-than"
            "string-greater-than"
            ;; --- Duration arithmetic ---
            "add-yearMonthDurations" "subtract-yearMonthDurations"
            "multiply-yearMonthDuration" "divide-yearMonthDuration"
            "divide-yearMonthDuration-by-yearMonthDuration"
            "add-dayTimeDurations" "subtract-dayTimeDurations"
            "multiply-dayTimeDuration" "divide-dayTimeDuration"
            "divide-dayTimeDuration-by-dayTimeDuration"
            ;; --- Duration comparison ---
            "duration-equal"
            "yearMonthDuration-less-than" "yearMonthDuration-greater-than"
            "dayTimeDuration-less-than" "dayTimeDuration-greater-than"
            ;; --- DateTime arithmetic ---
            "subtract-dateTimes" "subtract-dates" "subtract-times"
            "add-yearMonthDuration-to-dateTime"
            "add-dayTimeDuration-to-dateTime"
            "subtract-yearMonthDuration-from-dateTime"
            "subtract-dayTimeDuration-from-dateTime"
            "add-yearMonthDuration-to-date"
            "add-dayTimeDuration-to-date"
            "subtract-yearMonthDuration-from-date"
            "subtract-dayTimeDuration-from-date"
            "add-dayTimeDuration-to-time"
            "subtract-dayTimeDuration-from-time"
            ;; --- DateTime comparison ---
            "dateTime-equal" "dateTime-less-than" "dateTime-greater-than"
            "date-equal" "date-less-than" "date-greater-than"
            "time-equal" "time-less-than" "time-greater-than"
            "gYearMonth-equal" "gYear-equal"
            "gMonthDay-equal" "gMonth-equal" "gDay-equal"
            ;; --- QName ---
            "QName-equal"
            ;; --- hexBinary / base64Binary ---
            "hexBinary-equal" "hexBinary-less-than" "hexBinary-greater-than"
            "base64Binary-equal" "base64Binary-less-than" "base64Binary-greater-than"
            ;; --- Node ---
            "is-same-node" "node-before" "node-after"
            ;; --- Sequence ---
            "concatenate" "union" "intersect" "except"
            "to"))
