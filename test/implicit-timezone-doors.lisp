;;;; implicit-timezone-doors.lisp — one instant for every door, under every
;;;; implicit timezone, and one setting of that timezone for every host.
;;;;
;;;; THE JUDGMENT. F&O 3.1 op:dateTime-equal: `If either $arg1 or $arg2 has
;;;; no timezone component, the effective value of the argument is obtained by
;;;; substituting the implicit timezone from the dynamic evaluation context';
;;;; op:date-equal and op:time-equal (on the reference date 1972-12-31) and the
;;;; less-than operators alike. Every door that places a date or time on the
;;;; timeline asks it: value and general comparison, subtraction, fn:index-of,
;;;; fn:distinct-values, fn:deep-equal, group by, the sort family, order by,
;;;; fn:min and fn:max, xsl:sort, xsl:key (eq's rule under XSLT 3.0),
;;;; for-each-group and SPARQL's operators. Map keys and XSLT 4.0's key() are
;;;; the exception the spec writes: a value with a timezone is never the same
;;;; key as one without.
;;;;
;;;; WHY THIS SUITE. The engine shipped with three readings of an instant:
;;;; eq, lt, index-of, distinct-values, xsl:sort and SPARQL read an absent
;;;; timezone as Z; fn:min and fn:max had helpers of their own that did the
;;;; same; subtraction, deep-equal, sort, grouping, map keys and xsl:key
;;;; applied the implicit timezone. At an implicit timezone of zero they agree,
;;;; which is where the W3C corpora run, so nothing showed it. One reader is
;;;; asked now (FN:DATETIME-TO-SECONDS-WITH-IMPLICIT-TZ, through
;;;; FN:INSTANT-EQUAL-P and FN:INSTANT-LESS-P). Beside them: fn:min/max on
;;;; durations by DT:DURATION-ORDER, and the sort family's numeric arm by
;;;; CK:NUMERIC-LESS-P with the keys as supplied, so xs:float('INF') meets
;;;; 10^39 as a float.
;;;;
;;;; WHERE THE EXPECTATIONS COME FROM. Not from the engine: the cells are
;;;; generated with their expectations by the investigation's generator
;;;; (internal record of 2026-12-15), which computes
;;;; each instant itself (a proleptic Gregorian day count with year zero), and
;;;; each cell compares every door's answer with them in the same query. This
;;;; suite runs the committed cell files; a cell answers `LABEL PASS' or
;;;; `LABEL FAIL door=answer ...'.
;;;;
;;;; THE HOST'S ONE SETTING. A host sets the implicit timezone by binding
;;;; FN:*DEFAULT-IMPLICIT-TIMEZONE-MINUTES*; XPath, XQuery, XSLT and SPARQL
;;;; read it. HOST-CELLS checks that each does, by fn:implicit-timezone() and
;;;; by one mixed comparison.

(defpackage #:implicit-timezone-doors
  (:use #:cl)
  (:export #:check #:run-cells #:host-cells))

(in-package #:implicit-timezone-doors)

(defparameter +cell-files+
  '("docs/investigations/plan-1121/cells/timeline.cells"
    "docs/investigations/plan-1121/cells/durations.cells"
    "docs/investigations/plan-1121/cells/numeric.cells")
  "The generated cells, run as committed.")

(defun root ()
  (asdf:system-source-directory :cl-xml-vocabularies))

(defun strip-prefixes (line)
  "LINE's directives — @tz=MINUTES and @v4, in any order — and the rest:
   (values BODY TZ V4)."
  (let ((tz nil) (v4 nil))
    (loop
      (setf line (string-left-trim " " line))
      (cond ((and (> (length line) 4) (string= "@tz=" line :end2 4))
             (let ((sp (or (position #\Space line) (length line))))
               (setf tz (parse-integer line :start 4 :end sp)
                     line (subseq line sp))))
            ((and (>= (length line) 3) (string= "@v4" line :end2 3)
                  (or (= (length line) 3) (char= #\Space (char line 3))))
             (setf v4 t line (subseq line 3)))
            (t (return (values line tz v4)))))))

(defun host-answer (host text &key v4)
  "TEXT's answer from HOST — :xquery (a query; 4.0 when V4), :xslt (a
   stylesheet file under the repository, run on <a/>; the 4.0 processor when
   V4), :sparql (a SELECT whose first solution's ?v is the answer) or :xpath
   (an expression, no environment) — as a list of output lines."
  (flet ((lines (s)
           (remove "" (mapcar (lambda (l) (string-trim '(#\Space #\Tab #\Return) l))
                              (uiop:split-string s :separator '(#\Newline)))
                   :test #'string=)))
    (ecase host
      (:xquery
       (let ((r (uiop:symbol-call "CL-XML-VOCABULARIES/XQUERY" "EVALUATE-XQUERY"
                                  text :language-version (if v4 :4.0 :3.1))))
         (list (format nil "~{~A~^ ~}" (mapcar #'princ-to-string (if (listp r) r (list r)))))))
      (:xpath
       (let ((r (cl-xml-vocabularies/eval:evaluate-xpath text)))
         (list (format nil "~{~A~^ ~}" (mapcar #'princ-to-string (if (listp r) r (list r)))))))
      (:xslt
       (let* ((version (find-symbol "*XSLT-PROCESSOR-VERSION*" "CL-XML-VOCABULARIES/EVAL"))
              (out (progv (list version)
                       (list (if v4 :4.0 (symbol-value version)))
                     (uiop:symbol-call "CL-XML-VOCABULARIES/XSLT" "TRANSFORM-STRING"
                                       (uiop:read-file-string (merge-pathnames text (root)))
                                       "<a/>"))))
         (lines (if (stringp out) out (princ-to-string out)))))
      (:sparql
       (let* ((r (uiop:symbol-call "CL-XML-VOCABULARIES/SPARQL" "EVALUATE-SPARQL" text))
              (v (cdr (assoc "v" (first r) :test #'string=))))
         (list (if v
                   (uiop:symbol-call "CL-XML-VOCABULARIES/RDF" "LITERAL-LEXICAL-FORM" v)
                   (princ-to-string r))))))))

(defun run-line (line)
  "LINE's rows, each (CELL VERDICT-TEXT), its implicit timezone bound the one
   way a host binds it. An error is a row of its own, which fails."
  (multiple-value-bind (body tz v4) (strip-prefixes line)
    (let ((cl-xml-vocabularies/fn:*default-implicit-timezone-minutes*
            (or tz cl-xml-vocabularies/fn:*default-implicit-timezone-minutes*)))
      (handler-case
          (let* ((sp (or (position #\Space body) (length body)))
                 (host (cdr (assoc (subseq body 0 sp)
                                   '(("@xq" . :xquery) ("@xsl" . :xslt) ("@sparql" . :sparql))
                                   :test #'string=))))
            (loop for out in (host-answer host (string-trim " " (subseq body sp)) :v4 v4)
                  for cut = (or (position #\Space out) (length out))
                  collect (list (subseq out 0 cut) (string-trim " " (subseq out cut)))))
        (error (e)
          (list (list (format nil "?ERROR ~a" (subseq body 0 (min 60 (length body))))
                      (substitute #\Space #\Newline (princ-to-string e)))))))))

(defun run-cells ()
  "Every committed cell's row, (CELL VERDICT-TEXT), sorted by cell."
  (sort (loop for f in +cell-files+
              append (with-open-file (in (merge-pathnames f (root)))
                       (loop for line = (read-line in nil) while line
                             unless (or (zerop (length (string-trim " " line)))
                                        (char= #\# (char line 0)))
                               append (run-line line))))
        #'string< :key #'first))

(defun host-cells ()
  "Each host under the one setting (FN:*DEFAULT-IMPLICIT-TIMEZONE-MINUTES*
   bound to -300): (HOST WHAT EXPECTED ACTUAL). The mixed pair is one instant
   at -05:00, 2000-01-01T05:00:00Z, and a different one at zero."
  (let ((cl-xml-vocabularies/fn:*default-implicit-timezone-minutes* -300)
        (eq-xp "xs:dateTime('2000-01-01T05:00:00Z') eq xs:dateTime('2000-01-01T00:00:00')")
        (xsl (format nil "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform' xmlns:xs='http://www.w3.org/2001/XMLSchema'><xsl:output method='text'/><xsl:template match='/'><xsl:value-of select=\"string(implicit-timezone()), ~a\"/></xsl:template></xsl:stylesheet>"
                     "xs:dateTime('2000-01-01T05:00:00Z') eq xs:dateTime('2000-01-01T00:00:00')"))
        (sparql "PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT ?v WHERE { BIND(\"2000-01-01T05:00:00Z\"^^xsd:dateTime AS ?a) BIND(\"2000-01-01T00:00:00\"^^xsd:dateTime AS ?b) BIND(STR(?a = ?b) AS ?v) }"))
    (flet ((ask (thunk) (handler-case (funcall thunk) (error (e) (list :error (princ-to-string e))))))
      (list (list :xpath "implicit-timezone()" "-PT5H"
                  (ask (lambda () (first (host-answer :xpath "string(implicit-timezone())")))))
            (list :xpath "eq" "true" (ask (lambda () (first (host-answer :xpath (format nil "string(~a)" eq-xp))))))
            (list :xquery "implicit-timezone() and eq" "-PT5H true"
                  (ask (lambda () (first (host-answer :xquery (format nil "string(implicit-timezone()) || ' ' || string(~a)" eq-xp))))))
            (list :xslt "implicit-timezone() and eq" "-PT5H true"
                  (ask (lambda () (first (let ((out (uiop:symbol-call "CL-XML-VOCABULARIES/XSLT" "TRANSFORM-STRING" xsl "<a/>")))
                                            (list (string-trim '(#\Space #\Newline) (if (stringp out) out (princ-to-string out)))))))))
            (list :sparql "=" "true" (ask (lambda () (first (host-answer :sparql sparql)))))))))

(defun check ()
  "The gate's entry: (values PASS FAIL). Each failing cell and host is printed.
   It REFUSES (one more FAIL) when the cells are below their floor of 700 or
   lack the cell the defect was measured by — eq at -05:00 on
   2000-01-01T05:00:00Z and 2000-01-01T00:00:00 — so a generator that stops
   producing cells cannot read as a clean run."
  (let* ((rows (run-cells))
         (hosts (host-cells))
         (pass 0) (fail 0))
    (dolist (r rows)
      (if (string= (second r) "PASS")
          (incf pass)
          (progn (incf fail) (format t "~&  FAIL ~a ~a~%" (first r) (second r)))))
    (dolist (h hosts)
      (if (equal (third h) (fourth h))
          (incf pass)
          (progn (incf fail)
                 (format t "~&  FAIL host ~a, ~a: expected ~s, actual ~s~%"
                         (first h) (second h) (third h) (fourth h)))))
    (format t "~&implicit-timezone-doors: ~d cells and ~d hosts, ~d pass, ~d fail~%"
            (length rows) (length hosts) pass fail)
    (when (< (length rows) 700)
      (format t "~&  FAIL the cell set is below its floor of 700 (~d)~%" (length rows))
      (incf fail))
    (let ((named (find "dt-mixed-eq5@-300" rows :key #'first :test #'string=)))
      (unless (and named (string= (second named) "PASS"))
        (format t "~&  FAIL the named cell dt-mixed-eq5@-300 is ~:[missing~;not passing~]~%" named)
        (incf fail)))
    (values pass fail)))
