;;;; xforms/test/qj2-decision of 2026-11-18.lisp — QJ2 (2026-10-18): the design note
;;;; (docs/backlog/xforms-compiler.xhtml) compares decision of 2026-11-18's two options,
;;;; the generic adapter and the generated subclass, for David, in its
;;;; section 3.7. Pins, by XPath over the note: the comparison's rows (what
;;;; each emits and needs at run time, R1–R10, the confirmed shapes, the
;;;; re-save, the three-layer rule); which rows are the same for both; the
;;;; unverified runtime fact named; a recommendation that does not decide;
;;;; and decision of 2026-11-18 itself still open, pointing at the comparison.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +qj2-table+
  "(//*:h3[@id = 'decision of 2026-11-18']/following-sibling::*:table)[1]"
  "QJ2: the note's section 3.7 comparison table, as an XPath.")

(defparameter +qj2-cells+
  `(("section 3.7: its heading and the two options as columns"
     ,(format nil "(//*:h3[@id = 'decision of 2026-11-18']/normalize-space(), ~a/*:tr[1]/*:th/string())" +qj2-table+)
     ("3.7 Decision of 2026-11-18, compared: generic adapter or generated subclass"
      "Against" "A: generic adapter" "B: generated subclass"))
    ("section 3.7: each row, with how many cells answer it (1: the same for both)"
     ,(format nil "for $r in ~a/*:tr[position() gt 1]
                   return concat(replace($r/*:td[1]/normalize-space(), codepoints-to-string(167), 'S'), '=', count($r/*:td) - 1)"
              +qj2-table+)
     ("What it emits=2" "What it needs at run time=2" "R1 (childrenKeyPath)=2"
      "R2 (foreign attributes dropped)=2" "R3–R7, R9, R10=1" "R8 and selectedObject=1"
      "The confirmed shapes (S3.6)=2" "What survives an IB re-save=1" "The three-layer rule=2"
      "keyPathsForValuesAffecting…=2"))
    ("section 3.7: A's runtime names the unverified fact; B's names the compile"
     ,(format nil "let $r := ~a/*:tr[*:td[1] = 'What it needs at run time']
                   return (string(contains($r/*:td[2], 'Not verified')),
                           string(exists($r/*:td[2]/*:code[. = 'value(forUndefinedKey:)'])),
                           string(contains($r/*:td[3], 'Swift compile')))"
              +qj2-table+)
     ("true" "true" "true"))
    ("section 3.7: the three-layer row keeps truth in FormModel on both sides"
     ,(format nil "~a/*:tr[*:td[1] = 'The three-layer rule']/*:td[position() gt 1]/string(exists(*:code[. = 'FormModel']))"
              +qj2-table+)
     ("true" "true"))
    ("section 3.7: the recommendation does not decide, names the probe and the fallback"
     "let $p := //*:h3[@id = 'decision of 2026-11-18']/following-sibling::*:p[*:strong[1] = 'Recommended'][1]
      return (string(starts-with(normalize-space($p), 'Recommended (not decided)')),
              $p/*:strong[position() gt 1]/string(),
              string(exists($p/*:code[. = 'runtime.sh'])), string(exists($p/*:code[. = 'q2/'])))"
     ("true" "A" "B" "true" "true"))
    ("section 7: decision of 2026-11-18 pointing at the comparison, decided since QJ3; still eight decisions"
     "let $d := (//*:h2[starts-with(., '7.')]/following-sibling::*:ol)[1]/*:li
      return (string(count($d)), $d[3]/*:strong[1]/normalize-space(),
              string(exists($d[3]/*:strong[. = 'Decided'])), string(contains($d[3], 'Still open')),
              string(contains($d[3], codepoints-to-string((167, 51, 46, 55)))))"
     ("8" "Generic adapter or generated subclass" "true" "false" "true"))
    ("F7: Q8 names the comparison; section 3.1 points at it"
     "(string(contains(//*:tr[*:td[1] = 'Q8'], codepoints-to-string((167, 51, 46, 55)))),
       string(contains(string-join(//*:h3[starts-with(., '3.1')]/following-sibling::*:p[preceding-sibling::*:h3[1][starts-with(., '3.1')]]), codepoints-to-string((167, 51, 46, 55)))))"
     ("true" "true")))
  "QJ2: (LABEL XPATH EXPECTED) over the design note.")

(defun test-xquery-reader-qj2-decision-3 ()
  "QJ2 (2026-10-18): the design note compares decision of 2026-11-18's options against
   R1–R10 and the confirmed binding shapes, recommends without deciding, and
   points decision of 2026-11-18 at it (decided since QJ3)."
  (format t "~%--- QJ2: the design note compares decision of 2026-11-18's options ---~%")
  (loop for (label expr expected) in +qj2-cells+
        do (check (format nil "qj2 note: ~a" label) expected (xe3-q expr) :test #'equal)))
