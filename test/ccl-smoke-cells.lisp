;;;; test/ccl-smoke-cells.lisp — the ccl-smoke label's CELLS (internal record of 2026-12-12, decisions 2365 and
;;;; 2433): XPath expressions over parsed documents, each evaluated with the engine's own door
;;;; (eval:evaluate-xpath over dom:parse-xml) and its value written in a CANONICAL form that
;;;; does not depend on the Lisp's printer — an integer, a ratio, a float's exact
;;;; INTEGER-DECODE-FLOAT, a string, a keyword, a sequence of those, and any other value as
;;;; its type and the engine's own string of it (eval::val-to-string). The same file is
;;;; loaded in the gate's SBCL image and in a cold Clozure CL child that has loaded DOM and
;;;; XPath alone (test/ccl-smoke.lisp), so the oracle is SBCL by construction and no answer
;;;; is stored (internal record of 2026-12-12 Q2). It needs cl-xml-vocabularies/xpath and nothing else.
;;;;
;;;; The cells: internal record of 2026-12-12's 30 expressions (arithmetic, doubles, strings, Unicode case,
;;;; normalisation and astral characters, regex, paths with namespaces, dates, numbers,
;;;; maps, arrays, sort, big integers) less fn:serialize (which /xpath alone does not load),
;;;; and more: the DOM's axes and node identity, maps past the small builder (internal record of 2026-12-12
;;;; found their table refused on CCL), higher-order functions, a deep recursion the stack
;;;; headroom check refuses (internal record of 2026-12-12 Q5), and a 2,000-element document. Last, two STORE
;;;; cells, not XPath: CCL's nested specialised-store shape written as the engine writes it,
;;;; compiled and run in each image, which an x86-64 CCL can get wrong too (internal record of 2026-12-13).

(defpackage #:ccl-smoke-cells
  (:use #:cl)
  (:export #:*cells* #:run-cells #:print-cells #:canonical))

(in-package #:ccl-smoke-cells)

(defparameter *documents*
  (list
   (cons :order
         "<order id='o7' xmlns:x='urn:x'><item price='2.50' qty='3'>tea</item><item price='4.25' qty='1'>cake</item><x:note>fresh &amp; hot</x:note></order>")
   (cons :book
         "<?xml version='1.0'?><!-- a library --><lib xmlns='urn:lib' xml:lang='en'><book id='b1' year='1999'><title>Alpha</title><?keep it?></book><book id='b2' year='2005'><title xml:lang='fr'>Bêta</title></book><book id='b3' year='2005'><title>Gamma &#x1F600;</title></book></lib>")
   (cons :big
         (with-output-to-string (s)
           (write-string "<rows>" s)
           (dotimes (i 2000) (format s "<r n='~d'>~d</r>" i (* i i)))
           (write-string "</rows>" s))))
  "(KEY . XML) of each document a cell runs over: internal record of 2026-12-12's order, a namespaced
   library with a comment, a PI, xml:lang and an astral character, and 2,000 rows.")

(defparameter *cells*
  '(;; internal record of 2026-12-12's 30, less fn:serialize
    (:order "1 + 2 * 3")
    (:order "10 div 4")
    (:order "7 idiv 2")
    (:order "0.1 + 0.2")
    (:order "1e300 * 1e10")
    (:order "xs:double('NaN') = xs:double('NaN')")
    (:order "string-join(('a','b','c'), '-')")
    (:order "upper-case(codepoints-to-string((115, 116, 114, 97, 223, 101)))")
    (:order "normalize-unicode(codepoints-to-string((101, 769))) eq codepoints-to-string(233)")
    (:order "string-length(codepoints-to-string((128512, 120)))")
    (:order "substring('hello world', 7)")
    (:order "matches('abc123', '^[a-z]+\\d+$')")
    (:order "replace('2026-12-12', '(\\d+)-(\\d+)-(\\d+)', '$3/$2/$1')")
    (:order "tokenize('a, b,c', ',\\s*')")
    (:order "string-join(//item, ' and ')")
    (:order "sum(/order/item/@price)")
    (:order "sum(for $i in //item return $i/@price * $i/@qty)")
    (:order "count(//*)")
    (:order "string(/order/@id)")
    (:order "string(//*:note)")
    (:order "name(/*/*[last()])")
    (:order "xs:date('2026-12-12') + xs:dayTimeDuration('P20D')")
    (:order "format-number(1234.5, '#,##0.00')")
    (:order "string(current-date() instance of xs:date)")
    (:order "array:size([1, 2, (3, 4)])")
    (:order "sort((3, 1, 2))")
    (:order "string-join(for $c in string-to-codepoints(codepoints-to-string((937, 233))) return string($c), ',')")
    (:order "compare('a', 'B')")
    (:order "xs:integer('0012345678901234567890')")
    ;; the DOM: namespaces, axes, kinds, identity, document order
    (:book "count(//*:book)")
    (:book "string-join(//*:book[@year = 2005]/@id, ',')")
    (:book "string((//*:title)[2])")
    (:book "string-join(for $t in //*:title return lang('fr', $t) ! string(.), ',')")
    (:book "namespace-uri(/*)")
    (:book "local-name((//*:book)[1]/*[1])")
    (:book "string(//comment())")
    (:book "string(//processing-instruction('keep'))")
    (:book "count(//*:book[1]/following-sibling::*)")
    (:book "string((//*:title)[3]/preceding::*:title[1])")
    (:book "(//*:book)[2] is (//*:book[@id='b2'])")
    (:book "(//*:book)[1] << (//*:book)[3]")
    (:book "string-length(string((//*:title)[3]))")
    (:book "string-join(distinct-values(//*:book/@year), ',')")
    (:book "count(//node())")
    (:book "string-join(//*:book ! (@id || ':' || *:title), ';')")
    ;; numbers and dates
    (:order "round-half-to-even(2.5)")
    (:order "string(1e-7)")
    (:order "string(xs:float('1.5e10'))")
    (:order "xs:double('-0') eq 0")
    (:order "format-integer(1999, 'I')")
    (:order "string(xs:dateTime('2026-12-12T23:30:00+08:00') - xs:dateTime('2026-12-12T00:00:00Z'))")
    (:order "month-from-date(xs:date('2024-02-29') + xs:yearMonthDuration('P1Y'))")
    (:order "count(distinct-values((xs:double('NaN'), 0 div 0e0, 1, 1.0)))")
    ;; maps past the small builder (8 entries), arrays, higher-order functions
    (:order "map:size(map:merge(for $i in 1 to 40 return map { $i : $i * $i }))")
    (:order "map:merge(for $i in 1 to 40 return map { $i : $i * $i })(17)")
    (:order "map:merge(for $i in 1 to 40 return map { string($i) : $i })('31') + map { 1.0 : 1, 2 : 2 }(1)")
    (:order "array:fold-left([1, 2, 3, 4], 0, function($a, $b) { $a + $b })")
    (:order "sum(filter(1 to 100, function($n) { $n mod 7 = 0 }))")
    (:order "string-join(for-each(('x', 'y'), upper-case#1), '')")
    (:order "sort(('b', 'C', 'a'), (), lower-case#1)")
    (:order "deep-equal([1, map { 'k': (2, 3) }], [1, map { 'k': (2, 3) }])")
    ;; a recursion the stack headroom check refuses, and one it does not
    (:order "let $f := function($f, $n) { if ($n le 0) then 0 else 1 + $f($f, $n - 1) } return $f($f, 300)")
    (:order "let $f := function($f, $n) { if ($n le 0) then 0 else 1 + $f($f, $n - 1) } return $f($f, 1000000)")
    ;; 2,000 rows
    (:big "count(//r)")
    (:big "sum(//r/@n)")
    (:big "string(//r[@n = 1999])")
    (:big "sum(//r[position() mod 100 = 0] ! xs:integer(.))")
    ;; the store cells (*STORE-SHAPES*, below): not XPath, the engine's own nested store
    (:store "nested store: 5 into (signed-byte 32), its value into (signed-byte 64)")
    (:store "nested store: 5 into (unsigned-byte 8), its value into (signed-byte 32)"))
  "(DOCUMENT-KEY EXPRESSION) of each cell, in order: its id is its 1-based position. A :STORE
   cell's EXPRESSION names a *STORE-SHAPES* entry, answered by STORE-ANSWER.")

(defun canonical (value)
  "VALUE written so two Lisps' answers compare as text whatever their printers: an
   integer and a ratio exactly, a float as its type and INTEGER-DECODE-FLOAT (exact
   bits), a string as itself, a symbol as its package and name, a list as a
   sequence of those, anything else as its type and the engine's own string of it."
  (typecase value
    (integer (format nil "integer ~d" value))
    (ratio (format nil "ratio ~d/~d" (numerator value) (denominator value)))
    (float (multiple-value-bind (m e s) (integer-decode-float value)
             (format nil "~(~a~) ~d ~d ~d" (if (typep value 'double-float) 'double 'single) m e s)))
    (string (format nil "string ~s" value))
    (null "()")
    (symbol (format nil "symbol ~a:~a"
                    (if (symbol-package value) (package-name (symbol-package value)) "#")
                    (symbol-name value)))
    (cons (format nil "(~{~a~^ | ~})" (mapcar #'canonical value)))
    (t (format nil "~(~a~) ~s"
               (type-of value)
               (handler-case (funcall (find-symbol "VAL-TO-STRING" "CL-XML-VOCABULARIES/EVAL") value)
                 (error (e) (format nil "(no string: ~a)" (type-of e))))))))

(defun answer (document expression)
  "EXPRESSION's value over the parsed DOCUMENT, CANONICAL; an error its condition's type
   (the engine's, the same class on both Lisps) and its error code, never its text.
   Second value: a condition's text on one line, at most 300 characters, or NIL — what a
   red label shows (internal record of 2026-12-12), never what it compares."
  (handler-case
      (values
       (canonical
        (funcall (find-symbol "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL")
                 expression
                 :environment (funcall (find-symbol "MAKE-ENVIRONMENT" "CL-XML-VOCABULARIES/EVAL")
                                       :context-item (funcall (find-symbol "PARSE-XML" "CL-XML-VOCABULARIES/DOM")
                                                              document))))
       nil)
    (serious-condition (c)
      (values
       (format nil "condition ~a ~a" (type-of c)
               (let ((code (find-symbol "XPATH-ERROR-CODE" "CL-XML-VOCABULARIES/EVAL")))
                 (or (and code (ignore-errors (funcall code c))) "-")))
       (let ((text (substitute #\Space #\Newline
                               (or (ignore-errors (princ-to-string c)) "(no text)"))))
         (subseq text 0 (min 300 (length text))))))))

;;; THE STORE CELLS (internal record of 2026-12-13; internal record of 2026-12-13's recommendation). The engine's own nested stores
;;; compile right on x86-64 CCL 1.14 even unpatched and with HOST:SETF-VALUE reverted, so no
;;; XPath cell can see CCL's nested specialised-store defect there (internal record of 2026-12-13). These cells
;;; compile the upstream report's own shape, a constant stored into a specialised vector whose
;;; SETF value is stored into another, AT RUN TIME in the image that answers, written as the
;;; engine writes such a store (the inner SETF through HOST:SETF-VALUE). Each answers the outer
;;; vector's element: 5 where the store is right. They hold on both ports whatever the
;;; compiler patch's state while HOST:SETF-VALUE is in place, and go red on x86-64 too if it
;;; were reverted with the patch off. The element-type pairs are the patch's own probes: the
;;; ones its x86-64 and ARM64 halves found silently wrong (src/host/ccl-store-patch.lisp).
(defparameter *store-shapes*
  '(("nested store: 5 into (signed-byte 32), its value into (signed-byte 64)"
     (signed-byte 32) (signed-byte 64))
    ("nested store: 5 into (unsigned-byte 8), its value into (signed-byte 32)"
     (unsigned-byte 8) (signed-byte 32)))
  "(DESCRIPTION INNER OUTER) of each store cell, a :STORE entry of *CELLS* by DESCRIPTION.")

(defun store-answer (description)
  "The store cell DESCRIPTION's answer, CANONICAL: the outer element after a freshly compiled
   (SETF (AREF W 0) (HOST:SETF-VALUE (AREF V 0) 5)), V and W of *STORE-SHAPES*'s element types;
   a condition its type. Second value as ANSWER's: a condition's text, or NIL."
  (destructuring-bind (inner outer) (rest (assoc description *store-shapes* :test #'string=))
    (handler-case
        (let ((f (handler-bind ((warning #'muffle-warning))
                   (compile nil `(lambda (v w)
                                   (declare (type (simple-array ,inner (*)) v)
                                            (type (simple-array ,outer (*)) w))
                                   (setf (aref w 0)
                                         (,(find-symbol "SETF-VALUE" "CL-XML-VOCABULARIES/HOST")
                                          (aref v 0) 5))
                                   (aref w 0))))))
          (values (canonical (funcall f (make-array 1 :element-type inner :initial-element 0)
                                      (make-array 1 :element-type outer :initial-element 0)))
                  nil))
      (serious-condition (c)
        (values (format nil "condition ~a -" (type-of c))
                (let ((text (substitute #\Space #\Newline
                                        (or (ignore-errors (princ-to-string c)) "(no text)"))))
                  (subseq text 0 (min 300 (length text)))))))))

(defun run-cells ()
  "Each cell's (ID EXPRESSION ANSWER CONDITION-TEXT), ID its 1-based position in *CELLS*,
   CONDITION-TEXT NIL unless the cell raised."
  (loop for (key expression) in *cells*
        for id from 1
        collect (multiple-value-bind (answer text) (if (eq key :store)
                                                       (store-answer expression)
                                                       (answer (cdr (assoc key *documents*)) expression))
                  (list id expression answer text))))

(defun print-cells (&optional (stream *standard-output*))
  "One CELL line each, `CELL ID ANSWER', newlines in an answer written \\n, and after a
   cell that raised a `CELL-CONDITION ID TEXT' line (internal record of 2026-12-12: what a red shows); then
   CELLS-DONE N."
  (let ((cells (run-cells)))
    (dolist (c cells)
      (format stream "~&CELL ~d ~a~%" (first c)
              (with-output-to-string (o)
                (loop for ch across (third c)
                      do (if (char= ch #\Newline) (write-string "\\n" o) (write-char ch o)))))
      (when (fourth c)
        (format stream "~&CELL-CONDITION ~d ~a~%" (first c) (fourth c))))
    (format stream "~&CELLS-DONE ~d~%" (length cells))
    cells))
