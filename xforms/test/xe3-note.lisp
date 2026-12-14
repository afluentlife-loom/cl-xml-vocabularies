;;;; xforms/test/xe3-note.lisp — XE3 (2026-10-17): the design note
;;;; (docs/backlog/xforms-compiler.xhtml) records David's two X4e decisions.
;;;; Pins, by XPath over the note: its section 7 decisions — the lens decided, the
;;;; three-layer rule defined, decision of 2026-10-16's second half still open — each
;;;; quoting David verbatim; its sections 4.4 and 5.3 carrying the rule each decision
;;;; set; the F7 rows the decisions unblock saying so; and every file the
;;;; note names as about it existing.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +xe3-lens-words+
  "what about an existing mechanism like processing-instruction? If not go b"
  "XE3: David's lens decision, 2026-10-17, verbatim.")

(defparameter +xe3-layer-words+
  "preserving the inner core would preserve business decisions that have become relied on while being able to update your presentation layers"
  "XE3: David's three-layer words, 2026-10-17, verbatim (their close).")

(defun xe3-note ()
  "The design note, parsed."
  (nav:parse-xml (coerce (uiop:read-file-string
                          (asdf:system-relative-pathname "cl-xml-vocabularies" "docs/backlog/xforms-compiler.xhtml"))
                         '(simple-array character (*)))))

(defun xe3-q (expr)
  "EXPR over the note (its XHTML elements matched as *:NAME), as a list of
   strings, or (:ERROR …)."
  (handler-case (xc-xpath-strings expr (xe3-note))
    (error (e) (list :error (princ-to-string e)))))

(defparameter +xe3-cells+
  `(("the design note's section 7, decisions: eight, the seventh the lens and the eighth the three-layer rule"
     "let $d := (//*:h2[starts-with(., '7.')]/following-sibling::*:ol)[1]/*:li
      return (string(count($d)), $d[7]/*:strong[1]/normalize-space(), $d[7]/*:strong[2]/normalize-space(),
              $d[8]/*:strong[1]/normalize-space(), $d[8]/*:strong[2]/normalize-space())"
     ("8" "How a ValueLens is chosen" "Decided" "The three-layer rule" "Defined"))
    ("the design note's section 7, decision of 2026-11-04 quotes David verbatim and names xfc:lens"
     ,(format nil "let $d := (//*:h2[starts-with(., '7.')]/following-sibling::*:ol)[1]/*:li[7]
                   return (string(contains(normalize-space($d), '~a')), string(contains($d, '2026-10-17')), $d/*:code[1]/string())"
              +xe3-lens-words+)
     ("true" "true" "xfc:lens"))
    ("the design note's section 7, decision 8 quotes David verbatim"
     ,(format nil "let $d := (//*:h2[starts-with(., '7.')]/following-sibling::*:ol)[1]/*:li[8]
                   return (string(contains(normalize-space($d), '~a')), string(contains($d, '2026-10-17')))"
              +xe3-layer-words+)
     ("true" "true"))
    ("the design note's section 7, decision of 2026-10-16: the IR's publication still open"
     "let $d := (//*:h2[starts-with(., '7.')]/following-sibling::*:ol)[1]/*:li[5]
      return (string(contains($d, 'Whether the IR is published is still')), string(contains($d, 'still open after decisions 7 and 8')))"
     ("true" "true"))
    ("the design note's section 5.3: the lens rule, quoting David, with the exception and the attribute"
     ,(format nil "let $s := //*:h3[starts-with(., '5.3')]/following-sibling::*[preceding-sibling::*:h3[1][starts-with(., '5.3')]]
                   return (string(contains(normalize-space(string-join($s, ' ')), '~a')),
                           string(exists($s//*:code[. = 'xfc:lens-exception'])),
                           string(exists($s//*:code[. = 'xfc:lens=\"xml-text|cl-string|cl-symbol\"'])),
                           string(contains(string-join($s, ' '), 'Foreign attributes are allowed on all XForms elements')))"
              +xe3-lens-words+)
     ("true" "true" "true" "true"))
    ("the design note's section 4.4: the three layers defined, quoting David, with the overrides per layer"
     ,(format nil "let $s := //*:h3[starts-with(., '4.4')]/following-sibling::*[preceding-sibling::*:h3[1][starts-with(., '4.4')]]
                   return (string(contains(normalize-space(string-join($s, ' ')), '~a')),
                           $s//*:li/*:strong[. = ('Truth', 'Declared effects', 'Substrate')]/string(),
                           string(exists($s//*:code[. = 'xforms/xsl/substrate.rnc'])))"
              +xe3-layer-words+)
     ("true" "Truth" "Declared effects" "Substrate" "Declared effects" "Substrate" "true"))
    ("the F7 rows the decisions unblock name them: Q4 wired, Q6 / Q8 / Q10 / Q12 updated"
     "for $q in ('Q4', 'Q6', 'Q8', 'Q10', 'Q12')
      return let $r := //*:tr[*:td[1] = $q]
      return concat($q, '=', string(contains($r, if ($q eq 'Q4') then 'The two decisions, wired' else if ($q = ('Q6', 'Q12')) then 'decision of 2026-11-04' else 'decision 8')))"
     ("Q4=true" "Q6=true" "Q8=true" "Q10=true" "Q12=true"))
    ("the Q4 row no longer says the lenses wait"
     "string(contains(//*:tr[*:td[1] = 'Q4'], 'wait on two decisions'))"
     ("false")))
  "XE3: (LABEL XPATH EXPECTED) over the design note.")

(defun test-xquery-reader-xe3-note ()
  "XE3 (2026-10-17): the design note records the lens decision and the
   three-layer rule, the IR's publication still open, and the F7 rows they
   unblock; every file it names as about it exists."
  (format t "~%--- XE3: the design note records both decisions ---~%")
  (loop for (label expr expected) in +xe3-cells+
        do (check (format nil "xe3 note: ~a" label) expected (xe3-q expr) :test #'equal))
  ;; a link to a spec copy this tree lacks (the public snapshot carries no
  ;; specs/) cannot be judged: then the cell is a skip naming the copies,
  ;; unless another link already fails it (SPEC-COPIES, internal record of 2026-12-01)
  (let* ((hrefs (xe3-q "//*:link[@rel = 'about']/@href ! string()"))
         (missing (if (eq (first hrefs) :error)
                      hrefs
                      (remove-if (lambda (h) (probe-file (asdf:system-relative-pathname "cl-xml-vocabularies" h))) hrefs)))
         (absent (and (not (eq (first hrefs) :error))
                      (remove-if-not (lambda (h)
                                       (and (eql 0 (search "specs/" h))
                                            (not (spec-copies:copy-present-p (subseq h (length "specs/"))))))
                                     missing))))
    (if (and absent (null (set-difference missing absent :test #'string=)))
        (skip-check "xe3 note: every link rel=about names a file that exists"
                    (format nil "~{~a~^, ~}" (mapcar (lambda (h) (spec-copies:copy-name (subseq h (length "specs/"))))
                                                     absent)))
        (check "xe3 note: every link rel=about names a file that exists" nil missing :test #'equal))))
