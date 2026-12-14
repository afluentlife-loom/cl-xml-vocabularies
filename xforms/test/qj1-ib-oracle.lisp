;;;; xforms/test/qj1-ib-oracle.lisp — QJ1 (2026-10-18): the design note
;;;; (docs/backlog/xforms-compiler.xhtml) records the IB oracle's Q1 and its
;;;; second round (the catalogue's "Q2"), run on the Apple M5 Max machine by the Selvedge
;;;; Development session. Pins, by XPath over the note: section 3.6 names the
;;;; catalogue and cites its anchors; the binding shapes the runtime
;;;; confirmed; the emitter's rules R1–R10 in the catalogue's order; the
;;;; Apple-sample options with their XForms candidates, each XForms 1.1
;;;; sentence found verbatim in specs/xforms-rec11.xml under the section the
;;;; note names; the F7 rows Q1, Q2 and Q8 saying what changed.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +qj1-section+
  "//*:h3[@id = 'ib-oracle']/following-sibling::*[preceding-sibling::*:h3[1][@id = 'ib-oracle']]"
  "QJ1: the elements of the note's section 3.6, as an XPath.")

(defparameter +qj1-cells+
  `(("section 3.6: its heading, and the catalogue named with its six anchors"
     ,(format nil "let $s := ~a
                   return (//*:h3[@id = 'ib-oracle']/normalize-space(),
                           $s[1]/*:code[1]/string(),
                           $s[1]/*:code[starts-with(., '#')]/string())"
              +qj1-section+)
     ("3.6 Interface Builder as the oracle (Q1, 2026-10-18)"
      "selvedge-studio/xcode-storyboard/ib-oracle/README.md"
      "#q1-the-three-controllers-xforms-compiler-row-q1" "#rules"
      "#q2-the-rest-of-the-binding-mapping" "#apples-sample-code-files-xcode-wrote"
      "#the-check-emitter-rulessch" "#open"))
    ("section 3.6: the binding table, one row per XForms construct"
     ,(format nil "(~a)[self::*:table][1]/*:tr[position() gt 1]/*:td[1]/normalize-space()" +qj1-section+)
     ("a control's ref (one object)" "repeat" "nested repeat" "select1" "relevant" "readonly"))
    ("section 3.6: the binding shapes the runtime confirmed"
     ,(format nil "let $t := (~a)[self::*:table][1]
                   return for $k in ('repeat', 'nested repeat', 'select1', 'relevant', 'readonly')
                   return concat($k, '=', string-join($t/*:tr[*:td[1] = $k]/*:td[2]/*:code/string(), ' '))"
              +qj1-section+)
     ("repeat=arrayController contentArray self.items tableView content arrangedObjects selectionIndexes selectionIndexes value tableCellView objectValue.name"
      "nested repeat=treeController childrenKeyPath=\"children\" contentArray self.roots outlineView selectionIndexPaths treeSelection"
      "select1=content arrangedObjects contentValues arrangedObjects.name selectedObject choice previousBinding"
      "relevant=hidden selection.relevant NSNegateBoolean enabled selection.relevant"
      "readonly=editable selection.readonly NSNegateBoolean"))
    ("section 3.6: the rules R1–R10, in the catalogue's order"
     ,(format nil "(~a)[self::*:ol][1]/*:li/*:strong[1]/substring-before(normalize-space(), '.')" +qj1-section+)
     ("R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10"))
    ("section 3.6: each rule's fact"
     ,(format nil "let $r := (~a)[self::*:ol][1]/*:li
                   return (string(contains($r[1], 'childrenKeyPath') and contains($r[1], 'NSInternalInconsistencyException')),
                           string(contains($r[2], 'DROPPED') and contains($r[2], 'sidecar') and contains($r[2], 'xfc:lens')),
                           string(contains($r[3], 'toolsVersion') and contains($r[3], '25098')),
                           string(contains($r[4], 'tableHeaderCell') and contains($r[4], 'status 255')),
                           string(contains($r[5], 'dataCell') and contains($r[5], 'cell != nil')),
                           string(contains($r[6], 'customClass=\"NSObject\"') and contains($r[6], 'normal form')),
                           string(contains($r[7], 'sorted by name') and contains($r[7], 'previousBinding')),
                           string(contains($r[8], 'No Value') and contains($r[8], 'selectedObject')),
                           string(contains($r[9], 'tableCellView') and contains($r[9], 'x=\"10\"')),
                           string(contains($r[10], 'header rewrite') and contains($r[10], 'systemVersion')))"
              +qj1-section+)
     ("true" "true" "true" "true" "true" "true" "true" "true" "true" "true"))
    ("section 3.6: the Apple-sample options and their XForms candidates"
     ,(format nil "for $r in (~a)[self::*:table][2]/*:tr[position() gt 1]
                   return concat($r/*:td[1]/*:code[1], ' -> ', $r/*:td[2]/normalize-space())"
              +qj1-section+)
     ("NSContinuouslyUpdatesValue -> incremental=\"true\""
      "NSConditionallySetsEditable -> readonly, without a negated binding: editability from the model's validate…"
      "NSNoSelectionPlaceholder -> the empty select1 value of R8; the text of a control whose repeat has no current item"
      "doubleClickTarget -> trigger, and the DOMActivate it dispatches"))
    ("section 3.3: the controller spelling is no longer unverified"
     "let $p := //*:h3[starts-with(., '3.3')]/following-sibling::*:p[contains(., 'Not verified on this machine')]
      return (string(contains($p, 'Done on the Apple M5 Max machine')), string(exists($p/*:code[. = 'treeController'])))"
     ("true" "true"))
    ("F7: Q1 done, citing the catalogue by anchor; Q2 not the catalogue's Q2"
     "(let $q1 := //*:tr[*:td[1] = 'Q1']/*:td[3]
       return (string(starts-with(normalize-space($q1), 'done (2026-10-18')),
               string(exists($q1/*:code[. = '#q1-the-three-controllers-xforms-compiler-row-q1'])),
               string(exists($q1/*:code[. = '#q2-the-rest-of-the-binding-mapping'])),
               string(contains($q1, codepoints-to-string((167, 51, 46, 54))))),
       string(contains(//*:tr[*:td[1] = 'Q2']/*:td[3], 'is not this row')))"
     ("true" "true" "true" "true" "true"))
    ("F7: Q8 has decision of 2026-11-18 decided (QJ3) and waits only on the Apple M5 Max machine; decision 8 still named"
     "let $r := normalize-space(//*:tr[*:td[1] = 'Q8']/*:td[3])
      return (string(contains($r, 'Decision of 2026-11-18 is decided')), string(contains($r, 'waits only on the Apple M5 Max machine')),
              string(contains($r, 'sidecar')), string(contains($r, 'decision 8')))"
     ("true" "true" "true" "true")))
  "QJ1: (LABEL XPATH EXPECTED) over the design note.")

(defparameter +qj1-spec-quotes+
  '(("When true, this form control will generate additional xforms-value-changed events" "8.1.2")
    ("If a form control binds to a readonly node, then the form control must not allow the user to modify the node value" "8.1.1")
    ("The user agent must provide a means to generate an DOMActivate event on the form control" "8.1.8"))
  "QJ1: (SENTENCE SECTION) — each XForms 1.1 sentence section 3.6 quotes, and
   the section it names.")

(defun qj1-spec-quote-p (sentence section)
  "Whether SENTENCE is in XForms 1.1 (specs/xforms-rec11.xml) under the
   heading numbered SECTION, and the note quotes it naming that section
   (XForms 1.1 §SECTION); a list (IN-SPEC IN-NOTE) of \"true\"/\"false\",
   or (:ERROR …)."
  (handler-case
      (let ((spec (nav:parse-xml (coerce (uiop:read-file-string
                                          (asdf:system-relative-pathname "cl-xml-vocabularies" "specs/xforms-rec11.xml"))
                                         '(simple-array character (*))))))
        (append
         (xc-xpath-strings
          (format nil "string(exists(//*[self::*:p or self::*:dd][contains(normalize-space(), '~a')]
                                       [preceding::*[self::*:h3 or self::*:h4][1][starts-with(normalize-space(), '~a ')]]))"
                  sentence section)
          spec)
         (xe3-q (format nil "string(exists(//*:td[contains(normalize-space(), '~a')][contains(normalize-space(), 'XForms 1.1 §~a')]))"
                        sentence section))))
    (error (e) (list :error (princ-to-string e)))))

(defun test-xquery-reader-qj1-ib-oracle ()
  "QJ1 (2026-10-18): the design note records the IB oracle's Q1 (with its
   second round): the catalogue by anchor, the confirmed binding shapes, the
   rules R1–R10, the options to map with their XForms 1.1 sentences, and the
   F7 rows Q1, Q2 and Q8."
  (format t "~%--- QJ1: the design note records the IB oracle ---~%")
  (loop for (label expr expected) in +qj1-cells+
        do (check (format nil "qj1 note: ~a" label) expected (xe3-q expr) :test #'equal))
  ;; each quote is checked against XForms 1.1's copy: without it, a skip
  ;; naming the copy (SPEC-COPIES, internal record of 2026-12-01)
  (loop for (sentence section) in +qj1-spec-quotes+
        for name = (format nil "qj1 note: XForms 1.1 §~a quoted verbatim, under its section: ~a" section sentence)
        do (if (spec-copies:copy-present-p "xforms-11")
               (check name '("true" "true") (qj1-spec-quote-p sentence section) :test #'equal)
               (skip-check name (spec-copies:copy-name "xforms-11")))))
