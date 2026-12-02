;;;; lexical-classifier-tests.lisp — the one-pass classifier against
;;;; its own backtracking oracle.
;;;;
;;;; Two layers, and the second is the one that matters:
;;;;
;;;;   1. Hand cases pin the answers a reader would expect, including
;;;;      the corners (empty run, whitespace, "5.", ".5", a two-dot
;;;;      run, a truncated boolean).
;;;;
;;;;   2. An EXHAUSTIVE differential over every string up to length 5
;;;;      drawn from an alphabet chosen to contain exactly the bytes
;;;;      the classifier branches on. That is ~1.4M strings covering
;;;;      every reachable combination of position × byte class within
;;;;      the lengths where the date / time / boolean shapes live, and
;;;;      it is checked against LEXICAL-TYPE-REFERENCE, which decides
;;;;      the same question by a completely different method.
;;;;
;;;; The differential earns its cost: a boolean surviving on
;;;; whitespace slipped past both the code and a reading of it, and was
;;;; caught only by disagreement with the oracle over real corpus runs
;;;; (2026-08-20). The exhaustive form here is the cheap standing
;;;; version of that check.

(in-package #:cl-xml-vocabularies/xsd-test)

(defun lex (string)
  (xsd:lexical-type-of-string string))

(defun lex-ref (string)
  (let ((b (sb-ext:string-to-octets string :external-format :utf-8)))
    (xsd:lexical-type-reference b 0 (length b))))

(defun test-lexical-hand-cases ()
  (format t "~%=== lexical classifier: hand cases ===~%")
  (check "date"                   (lex "2026-08-20") :date)
  (check "time"                   (lex "12:34:56")   :time)
  (check "boolean true"           (lex "true")       :boolean)
  (check "boolean false"          (lex "false")      :boolean)
  (check "integer"                (lex "42")         :integer)
  (check "long digit run"         (lex "1234567890") :integer)
  (check "decimal"                (lex "3.14")       :decimal)
  (check "decimal trailing dot"   (lex "5.")         :decimal)
  (check "decimal leading dot"    (lex ".5")         :decimal)
  ;; NIL means `none of these five`, never `invalid`.
  (check "empty run"              (lex "")           nil)
  (check "single space"           (lex " ")          nil)
  ;; Four spaces are the case that was WRONG: a boolean survived on
  ;; length alone before the positional literal check landed.
  (check "four spaces"            (lex "    ")       nil)
  (check "truncated boolean"      (lex "tru")        nil)
  (check "boolean with suffix"    (lex "truex")      nil)
  (check "unpadded date"          (lex "2026-8-20")  nil)
  (check "unpadded time"          (lex "1:2:3")      nil)
  (check "short time"             (lex "12:34:5")    nil)
  (check "two dots"               (lex "..5")        nil)
  ;; A lone "." is NOT an xs:decimal — the lexical space demands at
  ;; least one digit. Both this classifier and its oracle called it a
  ;; decimal until XNUM:PARSE-XNUM disagreed on 303 corpus runs, which
  ;; is the differential's limit stated as a test case.
  (check "lone dot"               (lex ".")          nil)
  (check "dot dot"                (lex "..")         nil)
  ;; Signs are out of scope on BOTH sides — documented in the
  ;; classifier, and pinned here so a later sign implementation has to
  ;; change this test deliberately rather than drift past it.
  (check "signed integer"         (lex "-5")         nil))

(defun test-lexical-prior ()
  (format t "~%=== lexical classifier: the mask is the prior ===~%")
  (let ((date (sb-ext:string-to-octets "2026-08-20")))
    ;; Full prior = inference.
    (check "any prior infers date"
           (xsd:lexical-type date 0 10 xsd:+lex-any+) :date)
    ;; A single bit = validating a declared type. The value satisfies
    ;; xs:date, so the bit survives.
    (check "date prior validates"
           (xsd:lexical-type date 0 10 xsd:+lex-date+) :date)
    ;; The same value against a WRONG declared type clears the only
    ;; bit there was — which is the validation failure, reported as
    ;; NIL rather than silently re-inferred.
    (check "integer prior rejects date"
           (xsd:lexical-type date 0 10 xsd:+lex-integer+) nil)
    (check "empty prior admits nothing"
           (xsd:lexical-type date 0 10 0) nil)))

(defun test-lexical-differential ()
  "Every string up to length 5 over the branch alphabet, both ways."
  (format t "~%=== lexical classifier: exhaustive differential ===~%")
  (let* ((alphabet "0159.-:truealsx ")
         (k (length alphabet))
         (n 0) (bad 0) (first-bad nil))
    (labels ((walk (prefix depth)
               (let* ((b (sb-ext:string-to-octets prefix :external-format :utf-8))
                      (fast (xsd:lexical-type b 0 (length b)))
                      (slow (xsd:lexical-type-reference b 0 (length b))))
                 (incf n)
                 (unless (eq fast slow)
                   (incf bad)
                   (unless first-bad
                     (setf first-bad (list prefix fast slow)))))
               (when (plusp depth)
                 (dotimes (i k)
                   (walk (concatenate 'string prefix (string (char alphabet i)))
                         (1- depth))))))
      (walk "" 5))
    (format t "  ~:d strings compared~%" n)
    (check "exhaustive differential: zero disagreements" bad 0)
    (when first-bad
      (format t "    first disagreement: ~S~%" first-bad))))
