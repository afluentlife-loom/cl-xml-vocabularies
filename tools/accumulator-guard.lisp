;;;; accumulator-guard.lisp — xsl:accumulator's contract, pinned.
;;;;
;;;; The suite's accumulator set is the broad measure (22 passing at
;;;; guard-writing, 8 named fails as the frontier); this guard pins
;;;; the semantics the implementation committed to, so a regression
;;;; in the walk is a red line here and not a wiggle in a survey
;;;; number: before = value AFTER the start-phase rule at the node;
;;;; after = value after the subtree incl. the end-phase rule; rules
;;;; reset and accumulate; $value is the previous value; the cycle
;;;; is XTDE3400 and an unknown name is XTDE3340 — both by name.

(unless (find-package "CL-XML-VOCABULARIES/XSLT")
  (asdf:load-system "cl-xml-vocabularies/impl"))

(defpackage #:accumulator-guard
  (:use #:cl)
  (:local-nicknames (#:xslt #:cl-xml-vocabularies/xslt))
  (:export #:check))

(in-package #:accumulator-guard)

(defun run (sheet src)
  (handler-case
      (values (xslt:transform-string sheet src) nil)
    (error (c) (values nil (princ-to-string c)))))

(defparameter *fig-sheet*
  "<xsl:stylesheet xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\"
     xmlns:xs=\"http://www.w3.org/2001/XMLSchema\" version=\"3.0\">
     <xsl:accumulator name=\"figNr\" as=\"xs:integer\" initial-value=\"0\">
       <xsl:accumulator-rule match=\"chap\" select=\"0\"/>
       <xsl:accumulator-rule match=\"fig\" select=\"$value + 1\"/>
     </xsl:accumulator>
     <xsl:mode on-no-match=\"shallow-skip\" use-accumulators=\"figNr\"/>
     <xsl:template match=\"fig\">
       <f b=\"{accumulator-before('figNr')}\" a=\"{accumulator-after('figNr')}\"/>
     </xsl:template>
     <xsl:template match=\"/\"><o><xsl:apply-templates/></o></xsl:template>
   </xsl:stylesheet>")

(defparameter *depth-sheet*
  "<xsl:stylesheet xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\"
     xmlns:xs=\"http://www.w3.org/2001/XMLSchema\" version=\"3.0\">
     <xsl:accumulator name=\"depth\" as=\"xs:integer\" initial-value=\"0\">
       <xsl:accumulator-rule match=\"*\" phase=\"start\" select=\"$value + 1\"/>
       <xsl:accumulator-rule match=\"*\" phase=\"end\" select=\"$value - 1\"/>
     </xsl:accumulator>
     <xsl:mode on-no-match=\"shallow-skip\" use-accumulators=\"depth\"/>
     <xsl:template match=\"leaf\">
       <d n=\"{accumulator-before('depth')}\"/>
     </xsl:template>
     <xsl:template match=\"/\"><o><xsl:apply-templates/></o></xsl:template>
   </xsl:stylesheet>")

(defun check (&key verbose)
  (declare (ignore verbose))
  (let ((pass 0) (fail 0))
    (flet ((is (label ok)
             (if ok (incf pass)
                 (progn (incf fail)
                        (format t "~&  ACCUMULATOR ~A failed~%" label)))))
      (multiple-value-bind (out e)
          (run *fig-sheet* "<doc><chap><fig/><fig/></chap><chap><fig/></chap></doc>")
        (is "number-and-reset"
            (and (null e)
                 (search "<f b=\"1\" a=\"1\"/><f b=\"2\" a=\"2\"/><f b=\"1\" a=\"1\"/>"
                         out))))
      (multiple-value-bind (out e)
          (run *depth-sheet* "<a><b><leaf/></b><leaf/></a>")
        (is "start/end phases balance (depth counter)"
            (and (null e) (search "<d n=\"3\"/><d n=\"2\"/>" out))))
      (multiple-value-bind (out e)
          (run "<xsl:stylesheet xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\" version=\"3.0\">
                  <xsl:template match=\"/\"><o><xsl:value-of select=\"accumulator-before('nope')\"/></o></xsl:template>
                </xsl:stylesheet>" "<d/>")
        (declare (ignore out))
        (is "unknown name is XTDE3340" (and e (search "XTDE3340" e))))
      (multiple-value-bind (out e)
          (run "<xsl:stylesheet xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\"
                  xmlns:xs=\"http://www.w3.org/2001/XMLSchema\" version=\"3.0\">
                  <xsl:accumulator name=\"loop\" as=\"xs:integer\" initial-value=\"0\">
                    <xsl:accumulator-rule match=\"*\" select=\"accumulator-before('loop')\"/>
                  </xsl:accumulator>
                  <xsl:template match=\"/\"><o><xsl:value-of select=\"accumulator-after('loop')\"/></o></xsl:template>
                </xsl:stylesheet>" "<d/>")
        (declare (ignore out))
        (is "self-dependence is XTDE3400, not a stack overflow"
            (and e (search "XTDE3400" e)))))
    (format t "~&accumulator-guard: ~D pass, ~D fail~%" pass fail)
    (values pass fail)))
