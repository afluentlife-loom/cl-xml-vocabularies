;;;; xforms/test/qj3-decision-3-decided.lisp — QJ3 (2026-10-19): David decided
;;;; decision of 2026-11-18 on cl-xml-vocabularies issue 1, "go with proposed": per-form
;;;; (or per-repeat-item) classes registered by Lisp at run time as thin
;;;; subclasses of one generic adapter, named as the nibs name them. Pins, by
;;;; XPath over the design note (docs/backlog/xforms-compiler.xhtml): the
;;;; decision in section 7 and in section 3.7, the evidence it cites (the
;;;; IB-oracle catalogue's R11–R18), what it changes against the table, and
;;;; the Q8 row and section 3.6 brought up to date.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +qj3-cells+
  `(("section 7: decision of 2026-11-18 decided, with David's words and the evidence"
     "let $d := (//*:h2[starts-with(., '7.')]/following-sibling::*:ol)[1]/*:li[3]
      return ($d/*:strong/string(), string(contains($d, '2026-10-19')),
              string(contains($d, 'go with proposed')),
              string(contains($d, 'registered by Lisp at run time')),
              string(contains($d, 'R11–R18')))"
     ("Generic adapter or generated subclass" "Decided" "true" "true" "true" "true"))
    ("section 3.7: the decision follows the recommendation"
     "let $p := //*:h3[@id = 'decision of 2026-11-18']/following-sibling::*:p[*:strong[1] = 'Decided'][1]
      return (string(exists($p/preceding-sibling::*:p[*:strong[1] = 'Recommended'])),
              string(contains($p, 'go with proposed')),
              string(contains($p, 'thin subclasses of one generic adapter')),
              string(exists($p/*:code[. = 'selvedge-studio/xcode-storyboard/ib-oracle'])))"
     ("true" "true" "true" "true"))
    ("section 3.7: the evidence, rule by rule"
     "let $p := //*:h3[@id = 'decision of 2026-11-18']/following-sibling::*:p[*:strong[1] = 'Decided'][1]
      return for $li in $p/following-sibling::*[1][self::*:ul]/*:li
             return concat($li/*:strong[1]/normalize-space(), ' ',
                           substring-before(substring-after($li, '('), ')'))"
     ("The probe passed R11–R13"
      "Lisp-registered classes stand where a nib names a class R14–R16"
      "The failure rule R17" "The editor's save R18"))
    ("section 3.7: per-form classes answer keyPathsForValuesAffecting…, and B's third artifact does not arise"
     "let $p := //*:h3[@id = 'decision of 2026-11-18']/following-sibling::*:p[starts-with(., 'What this changes')][1]
      return (string(exists($p/*:code[. = 'keyPathsForValuesAffecting…'])),
              string(contains($p, 'per form')), string(contains($p, '.xib ↔ IR')))"
     ("true" "true" "true"))
    ("section 3.1: the probe passed and the choice is named"
     "string(contains(normalize-space(string-join(//*:h3[starts-with(., '3.1')]/following-sibling::*:p[preceding-sibling::*:h3[1][starts-with(., '3.1')]], ' ')),
                      'The probe passed'))"
     ("true"))
    ("section 3.6: the editor's save answered by R18, no longer open"
     "let $p := //*:p[contains(., 'Still open there')]
      return (string(contains($p, 'R18')), string(contains($p, 'canvasLocation')))"
     ("true" "true")))
  "QJ3: (LABEL XPATH EXPECTED) over the design note.")

(defun test-xquery-reader-qj3-decision-3-decided ()
  "QJ3 (2026-10-19): the design note records decision of 2026-11-18 as decided — Lisp
   registers thin per-form subclasses of one generic adapter — with the
   IB-oracle evidence it rests on."
  (format t "~%--- QJ3: the design note records decision of 2026-11-18 as decided ---~%")
  (loop for (label expr expected) in +qj3-cells+
        do (check (format nil "qj3 note: ~a" label) expected (xe3-q expr) :test #'equal)))
