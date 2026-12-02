;;;; receiver-error-tests.lisp — pinning the contract for receiver-
;;;; codable validation errors at the SAX boundary.
;;;;
;;;; Phase 3.5 (commit 5fb1ad1) introduced xsd-sax-validation-error
;;;; with type-name / value / lexical / kind slots. That foundation
;;;; let receivers pattern-match on kind, but five gaps prevented
;;;; the receiver from constructing context-aware messages:
;;;;
;;;;   1. No element-path — receiver knows the type but not the field
;;;;   2. No source location — no line/column for "where in the file"
;;;;   3. kind/limit fused into a list — receivers had to destructure
;;;;   4. No schema annotation — schema author's intent unreachable
;;;;   5. No suggested correction — deferred (product-level)
;;;;
;;;; Gaps 1-4 close here; gap 5 stays product-level.
;;;;
;;;; The framing (David's): "return to sender problem." When parsing
;;;; fails, the engine has plenty of information to construct an
;;;; actionable message; the question is whether the implementation
;;;; allows easily coding a *receiver* that turns that information
;;;; into operator-language errors. The test below IS a receiver,
;;;; written first per the discipline.

(in-package #:cl-xml-vocabularies/xsd-test)

(defun receiver-test-setup ()
  "Common setup: clear registry, walk the library schema, write a
   doc with an out-of-range Year value. Returns the doc path."
  (xsd:clear-vocabulary-registry)
  (xsd:walk-xsd-file
    (asdf:system-relative-pathname "cl-xml-vocabularies" "data/test-schemas/library.xsd"))
  (let ((doc-path (namestring (merge-pathnames "receiver-error-test.xml" (uiop:temporary-directory)))))
    (with-open-file (s doc-path :direction :output :if-exists :supersede)
      ;; Two-line header + one-line library wrapper + book on lines 4-7.
      ;; Year overflow is on the line containing <published>.
      (write-string "<?xml version='1.0'?>
<library xmlns='http://example.org/library' xmlns:dc='http://purl.org/dc/elements/1.1/'>
  <book isbn='9' status='active' id='b1' recorded='2024-09-15T10:30:00Z'>
    <dc:title>Test</dc:title>
    <published>99999</published>
  </book>
</library>" s))
    doc-path))

(defun catch-validation-error (doc-path)
  "Run parse-to-symbol-tree on DOC-PATH; return the
   xsd-sax-validation-error condition object on signal, NIL on
   clean parse, or :other-error on an unexpected condition."
  (handler-case (progn (xsd:parse-to-symbol-tree doc-path) nil)
    (xsd:xsd-sax-validation-error (c) c)
    (error () :other-error)))

(defun test-receiver-condition-has-type-and-value ()
  (format t "~%=== receiver: type-name + value + lexical preserved ===~%")
  (let ((c (catch-validation-error (receiver-test-setup))))
    (check "condition is xsd-sax-validation-error"
           (typep c 'xsd:xsd-sax-validation-error) t)
    (check "type-name is \"Year\""
           (xsd:sax-validation-error-type-name c) "Year")
    (check "value is parsed integer 99999"
           (xsd:sax-validation-error-value c) 99999)
    (check "lexical is \"99999\""
           (xsd:sax-validation-error-lexical c) "99999")))

(defun test-receiver-condition-kind-and-limit-separated ()
  (format t "~%=== receiver: kind and limit are separate slots ===~%")
  (let ((c (catch-validation-error (receiver-test-setup))))
    (check "kind is bare keyword :max-inclusive"
           (xsd:sax-validation-error-kind c) :max-inclusive)
    (check "limit is the bound \"3000\""
           (xsd:sax-validation-error-limit c) "3000")))

(defun test-receiver-condition-element-path ()
  (format t "~%=== receiver: element-path traces document position ===~%")
  (let* ((c (catch-validation-error (receiver-test-setup)))
         (path (xsd:sax-validation-error-element-path c)))
    ;; Path is an ordered list from root to the offending element.
    ;; Each entry is (URI . LOCAL-NAME). For a Year value inside a
    ;; <book> inside a <library>, we expect three entries.
    (check "element-path is a list" (listp path) t)
    (check "element-path has 3 entries" (length path) 3)
    (check "first entry's local-name is \"library\""
           (cdr (first path)) "library")
    (check "second entry's local-name is \"book\""
           (cdr (second path)) "book")
    (check "third entry's local-name is \"published\""
           (cdr (third path)) "published")
    (check "first entry's URI is library namespace"
           (car (first path)) "http://example.org/library")))

(defun test-receiver-condition-location ()
  (format t "~%=== receiver: source location captures line/column ===~%")
  (let* ((c (catch-validation-error (receiver-test-setup)))
         (loc (xsd:sax-validation-error-location c)))
    ;; Location is (LINE COLUMN) per cxml's conventions. The exact
    ;; numbers depend on cxml's tokenizer behaviour; the test checks
    ;; that the slot is populated with positive integers, not the
    ;; specific values (which would be brittle).
    (check "location is a list" (listp loc) t)
    (check "location has line component"
           (and (integerp (first loc)) (plusp (first loc))) t)
    (check "location has column component"
           (and (integerp (second loc)) (plusp (second loc))) t)
    ;; The published element is on line 5 of the test doc (lines:
    ;; 1=xmldecl, 2=library, 3=book, 4=title, 5=published).
    ;; cxml's line-number reports the line of the current token;
    ;; verify we're in the right ballpark.
    (check "location's line is around line 5 (the <published> line)"
           (and (>= (first loc) 4) (<= (first loc) 6)) t)))

(defun test-receiver-condition-annotation ()
  (format t "~%=== receiver: schema annotation is captured ===~%")
  (let* ((c (catch-validation-error (receiver-test-setup)))
         (annotation (xsd:sax-validation-error-annotation c)))
    ;; Year's xs:documentation text:
    ;;   "Year of publication; CE year between -3000 and 3000."
    (check "annotation slot exists and is non-NIL"
           (not (null annotation)) t)
    (check "annotation contains 'Year of publication'"
           (and (stringp annotation)
                (search "Year of publication" annotation))
           0))) ; SEARCH returns 0 for match-at-start

(defun test-receiver-clean-parse-no-error ()
  (format t "~%=== receiver: in-range value parses cleanly ===~%")
  (xsd:clear-vocabulary-registry)
  (xsd:walk-xsd-file
    (asdf:system-relative-pathname "cl-xml-vocabularies" "data/test-schemas/library.xsd"))
  (let ((doc-path (namestring (merge-pathnames "receiver-error-test-good.xml" (uiop:temporary-directory)))))
    (with-open-file (s doc-path :direction :output :if-exists :supersede)
      (write-string "<?xml version='1.0'?>
<library xmlns='http://example.org/library' xmlns:dc='http://purl.org/dc/elements/1.1/'>
  <book isbn='9' status='active' id='b1' recorded='2024-09-15T10:30:00Z'>
    <dc:title>OK</dc:title>
    <published>1985</published>
  </book>
</library>" s))
    (let ((result (catch-validation-error doc-path)))
      (check "clean parse returns NIL (no condition raised)"
             result nil))))
