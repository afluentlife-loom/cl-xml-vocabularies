;;;; formal/acl2/differential/edge-probe.lisp — the overflow-edge finding at
;;;; the XPath level, in this checkout's engine.
;;;;
;;;;   CL_SOURCE_REGISTRY="$PWD//:" sbcl --non-interactive \
;;;;     --load formal/acl2/differential/edge-probe.lisp
;;;;
;;;; keys.lisp proves that a decimal promoting to an infinity is equal to it
;;;; (XPath 3.1 B.1) yet keyed apart from it (OVERFLOW-EDGE-FLOAT /
;;;; -DOUBLE). This prints what the engine answers for the same pairs, by eq,
;;;; by cast, and by fn:distinct-values (one item if it joins them, two if
;;;; not). Read-only: nothing is repaired.

(require "asdf")
(asdf:load-system "cl-xml-vocabularies/xpath")

(defparameter *expressions*
  '("xs:float(xs:integer('1' || string-join((1 to 39) ! '0')))"
    "xs:float('INF') eq xs:integer('1' || string-join((1 to 39) ! '0'))"
    "count(distinct-values((xs:float('INF'), xs:integer('1' || string-join((1 to 39) ! '0')))))"
    "xs:double(xs:integer('1' || string-join((1 to 309) ! '0')))"
    "xs:double('INF') eq xs:integer('1' || string-join((1 to 309) ! '0'))"
    "count(distinct-values((xs:double('INF'), xs:integer('1' || string-join((1 to 309) ! '0')))))"
    "count(distinct-values((xs:float('3.4028235E38'), xs:decimal('340282356779733661637539395458142568447.5'))))"
    "count(distinct-values((xs:double('1.7976931348623157E308'), xs:integer('17976931348623158' || string-join((1 to 292) ! '0')))))"))

(dolist (e *expressions*)
  (format t "~a~%  => ~a~%" e
          (handler-case (cl-xml-vocabularies/eval:evaluate-xpath e)
            (error (c) (format nil "ERROR ~a" c)))))
