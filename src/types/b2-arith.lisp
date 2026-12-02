;;;; b2-arith.lisp — the reader over +B2-ARITH+.
;;;;
;;;; HAND-WRITTEN, and separate from b2-arith-derived.lisp for one
;;;; reason: that file is GENERATED, and a derived file is only safely
;;;; regenerable if its generator can reproduce EVERYTHING in it. This
;;;; reader lived at the bottom of the generated file for exactly one
;;;; gate run, which reported it as 59 lines of drift — the artefact
;;;; had 207 lines and tools/b2-arith.sh renders 148. The freshness
;;;; check was right and the file was wrong; regenerating would have
;;;; silently deleted the reader.
;;;;
;;;; The table above it is VERBATIM cell text so it can be diffed
;;;; against the document. Everything here turns it into the one
;;;; question the arithmetic dispatch needs to ask, and asks it once.

(in-package #:cl-xml-vocabularies/types)

(defparameter +b2-arith-type-keywords+
  '(("numeric"                . :numeric)
    ("xs:date"                . :date)
    ("xs:time"                . :time)
    ("xs:dateTime"            . :dateTime)
    ("xs:yearMonthDuration"   . :yearMonthDuration)
    ("xs:dayTimeDuration"     . :dayTimeDuration))
  "B.2's operand-type spellings, for the arithmetic rows only, mapped to
   the SAME keywords B2-OPERAND-FAMILY produces for the comparison side.

   Deliberately PARTIAL, and the partiality is the point: a spelling
   absent here (`xs:duration`, `xs:string`, `xs:anyURI`, …) yields NIL,
   and NIL means `no row', which is exactly the answer XPTY0004 is
   raised on. `xs:duration` is absent because B.2 NEVER declares an
   arithmetic row for it — that absence is the whole content of the ten
   cbcl-plus / five cbcl-minus QT3 cases, which exist to check that a
   base xs:duration is not silently treated as one of its subtypes.")

(defun %b2-arith-index (table type-keywords)
  "(OPERATOR FAMILY [FAMILY]) -> T for every row of TABLE (+B2-ARITH+'s
   shape) whose operand spellings TYPE-KEYWORDS names. A spelling maps to a
   family keyword or to a LIST of them — the families whose values are
   instances of the type the cell names (XPath 4.0's xs:duration row covers
   its two subtypes) — and a row is indexed once per combination. The one
   builder of both tables' indexes (afl-q4c Q2c, 2026-10-22)."
  (let ((h (make-hash-table :test #'equal)))
    (flet ((families (cell)
             (let ((k (cdr (assoc cell type-keywords :test #'string=))))
               (if (listp k) k (list k)))))
      (dolist (row (cdr (assoc :binary table)))
        (destructuring-bind (op a b fn result) row
          (declare (ignore fn result))
          (dolist (ka (families a))
            (dolist (kb (families b))
              (setf (gethash (list op ka kb) h) t)))))
      (dolist (row (cdr (assoc :unary table)))
        (destructuring-bind (op a fn result) row
          (declare (ignore fn result))
          (dolist (ka (families a))
            (setf (gethash (list op ka) h) t)))))
    h))

(defparameter +b2-arith-index+
  (%b2-arith-index +b2-arith+ +b2-arith-type-keywords+)
  "(OPERATOR FAMILY [FAMILY]) -> T for every arithmetic row B.2 declares
   whose operand spellings this engine's dispatch can name. Built once
   from +B2-ARITH+, so there is one transcription and it is the
   document's.")

(defparameter +b2-arith-40-type-keywords+
  '(("xs:numeric"             . :numeric)
    ("xs:date"                . :date)
    ("xs:time"                . :time)
    ("xs:dateTime"            . :dateTime)
    ("xs:yearMonthDuration"   . :yearMonthDuration)
    ("xs:dayTimeDuration"     . :dayTimeDuration)
    ("xs:duration"            . (:duration :yearMonthDuration :dayTimeDuration)))
  "spec:xpath-40#id-arithmetic “Arithmetic Expressions”'s operand-type spellings, as +B2-ARITH-TYPE-KEYWORDS+ is
   3.1's. Two differ: the numeric family is spelled xs:numeric, and the
   table declares rows for xs:duration (spec:fn-40#func-multiply-duration-by-number “op:multiply-duration-by-number”
   op:multiply-duration-by-number, `The operation now applies to any
   xs:duration, not exclusively to instances of xs:yearMonthDuration and
   xs:dayTimeDuration'), which a value of either subtype is an instance of,
   so the spelling names all three families (afl-q4c Q2c, 2026-10-22).")

(defparameter +b2-arith-40-index+
  (%b2-arith-index +b2-arith-40+ +b2-arith-40-type-keywords+)
  "+B2-ARITH-INDEX+ for spec:xpath-40#id-arithmetic “Arithmetic Expressions”'s tables (+B2-ARITH-40+), asked
   where 4.0 is in force.")

(defun b2-arith-binary-defined-p (op family-a family-b &optional v40)
  "Does XPath 3.1 appendix B.2 declare OP (\"A + B\", \"A - B\", …) between
   these two operand families — or, where V40, spec:xpath-40#id-arithmetic “Arithmetic Expressions” Arithmetic
   Expressions' table? NIL is `no row', i.e. err:XPTY0004.

   Both families must be ones the table names for arithmetic; anything
   else — xs:duration under 3.1 most importantly — is NIL by construction
   rather than by a test, because the table simply has no such row. Under
   4.0 it has: xs:duration times or divided by a number."
  (and family-a family-b
       (gethash (list op family-a family-b)
                (if v40 +b2-arith-40-index+ +b2-arith-index+))))

(defun b2-arith-unary-defined-p (op family &optional v40)
  "Does B.2 (spec:xpath-40#id-arithmetic “Arithmetic Expressions”'s table where V40) declare unary OP (\"+ A\" /
   \"- A\") for this operand family? Only `numeric' is declared, which is
   why `+\"a string\"' and `+xs:date('2007-11-29')' are XPTY0004."
  (and family (gethash (list op family)
                       (if v40 +b2-arith-40-index+ +b2-arith-index+))))
