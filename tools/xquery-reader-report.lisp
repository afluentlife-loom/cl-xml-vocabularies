;;;; tools/xquery-reader-report.lisp — what the spec-to-code reader
;;;; actually covers.
;;;;
;;;; STANDALONE ON PURPOSE. This is not wired into
;;;; tools/verify-everything.lisp. The reader is a prototype of a
;;;; WORKFLOW, and a gate number would assert a stability the thing does
;;;; not yet have; the numbers below are for arguing about, not for
;;;; ratcheting. When the reader stops being a prototype this file is
;;;; the suite it becomes.
;;;;
;;;; WHAT IT REPORTS, and why each number is here rather than asserted:
;;;;
;;;;   productions            239 - mechanical, from the REC's markup
;;;;   notes implemented      against the REC's OWN catalogue, both ways
;;;;   inlined prose          every quote a substring of the spec's text
;;;;   the REC's examples     the discriminating cases from the notes
;;;;   corpus                 text -> s-xquery -> value, end to end
;;;;   productions exercised  of 239, by that corpus
;;;;
;;;; RUN IT
;;;;   sbcl --dynamic-space-size 3072 --non-interactive \
;;;;        --eval '(asdf:load-system "cl-xml-vocabularies/xquery")' \
;;;;        --load tools/xquery-reader-report.lisp \
;;;;        --eval '(xquery-reader-report:run)'

(defpackage #:xquery-reader-report
  (:use #:cl)
  (:export #:run #:*corpus*))

(in-package #:xquery-reader-report)

(defun xq (name) (find-symbol name "CL-XML-VOCABULARIES/XQUERY"))
(defun call (name &rest args) (apply (symbol-function (xq name)) args))
(defun val (name) (symbol-value (xq name)))

(defparameter *corpus*
  '(;; literals and operators
    "1 + 2 * 3" "2.5 + 0.5" "1e2" "'hello'" "'it''s'" "(1, 2, 3)" "()"
    "1 to 5" "(1,2,3)[2]" "not(false())" "3 idiv 2" "7 mod 3"
    "'a' || 'b'" "1 = 1" "1 lt 2"
    ;; control
    "if (1 = 1) then 'yes' else 'no'"
    "some $x in (1,2,3) satisfies $x > 2"
    "every $x in (1,2,3) satisfies $x > 0"
    ;; FLWOR, every clause the AST speaks
    "for $i in 1 to 5 return $i * $i"
    "for $i in 1 to 6 where $i mod 2 = 0 return $i"
    "for $i in (3,1,2) order by $i return $i"
    "for $i in (3,1,2) order by $i descending return $i"
    "for $i in 1 to 3 let $d := $i * 2 return $d"
    "for $i in ('a','b') count $c return concat($c, $i)"
    ;; `at $p' precedes `in': [45] ForBinding ::= "$" VarName
    ;; TypeDeclaration? AllowingEmpty? PositionalVar? "in" ExprSingle.
    ;; This entry was written the other way round first and the
    ;; generated recogniser rejected it, correctly.
    "for $i at $p in (1,2) return $p * $i"
    "let $x := 10 return $x + 1"
    ;; functions
    "count((1,2,3))" "concat('a', 'b', 'c')" "fn:count((1,2))"
    "string-join(for $i in 1 to 3 return string($i), '-')"
    ;; constructors
    "<n>{1 + 1}</n>" "<p a=\"1\">text</p>" "for $i in 1 to 3 return <n>{$i}</n>"
    "<a><b>1</b></a>"
    ;; prolog
    "declare variable $k := 7; $k * 3"
    "declare function local:sq($x) { $x * $x }; local:sq(9)"
    ;; comments
    "(: a comment :) 42")
  "Queries this reader is claimed to handle END TO END: text through the
   generated recogniser, through the hand-written actions, to a value
   from the evaluator that already existed. Every entry is run; the
   count printed is the count that worked.")

(defun artefact-order ()
  "The production names in src/xquery/grammar-31.xml, in document order."
  (let* ((doc (funcall (find-symbol "SCAFFOLD-PARSE" "CL-XML-VOCABULARIES/DOM")
                       (merge-pathnames "src/xquery/grammar-31.xml"
                                        (asdf:system-source-directory :cl-xml-vocabularies))))
         (env (funcall (find-symbol "ENV-WITH-CONTEXT-ITEM" "CL-XML-VOCABULARIES/EVAL")
                       (funcall (find-symbol "MAKE-ENVIRONMENT" "CL-XML-VOCABULARIES/EVAL"))
                       doc))
         (joined (funcall (find-symbol "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL")
                          "string-join(//production/@name,' ')" :environment env)))
    (remove "" (loop with start = 0 for i = (position #\Space joined :start start)
                     collect (subseq joined start (or i (length joined)))
                     do (if i (setf start (1+ i)) (loop-finish)))
            :test #'string=)))

(defun check-generated-matches-artefact ()
  "Is the loaded grammar still the artefact's grammar?

   COMPARED AS AN ORDERED SEQUENCE, not as a set. A set comparison
   passes a pure reordering, and a reordering is exactly what a changed
   extractor produces — the lesson [[xpr-generator-2026-08]] paid for.
   Returns NIL when they agree, or the first position at which they
   diverge."
  (let ((artefact (artefact-order))
        (loaded (mapcar (lambda (p) (funcall (symbol-function (xq "PRODUCTION-NAME")) p))
                        (funcall (symbol-function (xq "PRODUCTIONS-IN-ORDER"))))))
    (cond ((/= (length artefact) (length loaded))
           (list :length (length artefact) (length loaded)))
          (t (loop for a in artefact for l in loaded for i from 0
                   unless (string= a l) return (list :diverges-at i :artefact a :loaded l))))))

(defun run ()
  (let* ((prods (val "*PRODUCTIONS*"))
         (notes (val "*GRAMMAR-NOTES*"))
         (impls (val "*NOTE-IMPLEMENTATIONS*"))
         (exercised (make-hash-table :test #'equal))
         (parsed 0) (evaluated 0) (failures '()))
    (dolist (q *corpus*)
      (handler-case
          (let ((node (call "PARSE-PRODUCTION" q "Module")))
            (incf parsed)
            (labels ((walk (n)
                       (setf (gethash (call "PNODE-NAME" n) exercised) t)
                       (mapc #'walk (call "SUB-NODES" n))))
              (walk node))
            (handler-case (progn (call "EVALUATE-XQUERY" q) (incf evaluated))
              (error (e) (push (list q :eval e) failures))))
        (error (e) (push (list q :parse e) failures))))
    (multiple-value-bind (missing wrong) (call "CHECK-NOTE-COVERAGE")
      (multiple-value-bind (ok total bad) (call "NOTE-SELF-TEST-SUMMARY")
        (format t "~&~%XQuery reader — generated from specs/xquery-rec31.xhtml~%~%")
        (format t "  productions in the grammar ....... ~D~%" (hash-table-count prods))
        (format t "  ws:explicit (lexical) ............ ~D~%"
                (count-if (lambda (p) (call "PRODUCTION-EXPLICIT-WS" p))
                          (loop for p being the hash-values of prods collect p)))
        (format t "  named notes in the REC ........... ~D~%" (length notes))
        (format t "  note implementations ............. ~D  (the 7 named, plus~%" (length impls))
        (format t "                                        A.2.4.1 and A.2.2, which~%")
        (format t "                                        state rules the notes only~%")
        (format t "                                        point at)~%")
        (format t "  notes catalogued but unimplemented ~D~@[  ~S~]~%" (length missing) missing)
        (format t "  notes claiming the wrong reach ... ~D~@[  ~S~]~%" (length wrong) wrong)
        (format t "  inlined quotes not found in the REC ~D~@[  ~S~]~%"
                (length (call "CHECK-INLINED-PROSE")) (call "CHECK-INLINED-PROSE"))
        (format t "  the REC's own examples ........... ~D/~D~@[  ~S~]~%" ok total bad)
        (let ((drift (check-generated-matches-artefact)))
          (format t "  generated vs artefact (BY ORDER) . ~:[~S~;identical~]~%"
                  (null drift) drift))
        (format t "  s-xquery actions ................. ~D  (the rest ride the~%"
                (hash-table-count (val "*ACTIONS*")))
        (format t "                                        pass-through rule)~%")
        (format t "  cross-references carried ......... ~D  (prose links, which a~%"
                (let ((n 0)) (maphash (lambda (k v) (declare (ignore k)) (incf n (getf v :inbound)))
                                      (val "*ANCHOR-GRAPH*")) n))
        (format t "                                        text extraction discards)~%")
        (format t "  findings, anchored to the REC .... ~D  ~S~%"
                (length (val "*FINDINGS*")) (call "FINDINGS-SUMMARY"))
        (format t "  findings misquoting the REC ...... ~D~@[  ~S~]~%"
                (length (call "CHECK-FINDINGS")) (call "CHECK-FINDINGS"))
        (multiple-value-bind (agree disagree) (call "DELIMITATION-COMPARISON")
          (multiple-value-bind (expl unexpl) (call "EXPLAIN-DELIMITATION-DISAGREEMENTS")
            (declare (ignore expl))
            (format t "  A.2.2 vs the guess it replaced ... ~D agree, ~D differ, ~D unexplained~%"
                    agree (length disagree) (length unexpl))))
        (format t "  corpus parsed .................... ~D/~D~%" parsed (length *corpus*))
        (format t "  corpus evaluated end to end ...... ~D/~D~%" evaluated (length *corpus*))
        (format t "  productions exercised by it ...... ~D of ~D~%"
                (hash-table-count exercised) (hash-table-count prods))
        (when failures
          (format t "~%  failures:~%")
          (dolist (f (reverse failures))
            (format t "    ~A ~S~%      ~A~%" (second f) (first f) (third f))))
        (list :parsed parsed :evaluated evaluated :of (length *corpus*)
              :notes (length impls) :examples (list ok total)
              :exercised (hash-table-count exercised))))))
