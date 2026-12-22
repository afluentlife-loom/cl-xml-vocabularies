;;;; xforms/test/xf18-repeat-index-refresh.lisp — XF18: the repeat index
;;;; when a repeat's collection changes without an insert or a delete (a
;;;; setvalue or a calculate makes rows match its filter, or stop matching).
;;;; XForms 1.1 (specs/xforms-rec11.xml, 9.3.3 Repeat Processing) lists "A
;;;; setvalue action or a calculate may change a value that causes one or more
;;;; nodes to match the repeat nodeset" among the ways items are added, but
;;;; sets the index only "by an insert action". XForms 2.0
;;;; (specs/xforms-20.xml, Index Processing) sets it whatever adds them: "If
;;;; items are added to the repeat collection, then the repeat index is set to
;;;; the position of the last item added", and on removal keeps the same item,
;;;; else the new size: an index "only ever zero if the sequence is empty".
;;;; The engine applies 2.0's rule at refresh; an index an action set stands
;;;; until the collection changes again.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +xf18-rows+
  "<d:r><d:f>off</d:f><d:row><d:k>a</d:k><d:s>~a</d:s></d:row><d:row><d:k>b</d:k><d:s>~a</d:s></d:row><d:row><d:k>c</d:k><d:s>~a</d:s></d:row></d:r>"
  "Three rows, a, b and c, each with a status s (y shows it), and a switch f.")

(defun xf18-run (statuses binds triggers presses &key (nodeset "d:row[d:s = 'y']"))
  "A form over three rows whose STATUSES (three strings) are y or n, BINDS
   (text), a repeat 'rep' over NODESET, and TRIGGERS ((LABEL ACTIONS) ...);
   the LABELS in PRESSES activated in turn. (INDEX ROWS): index('rep') and the
   keys of the rows it shows, as strings."
  (xf3c-run (format nil "<xf:model id='m'><xf:instance>~?</xf:instance>~a</xf:model>" +xf18-rows+ statuses binds)
            (format nil "<xf:repeat id='rep' nodeset=\"~a\"><xf:output ref='d:k'/></xf:repeat>~{~{<xf:trigger><xf:label>~a</xf:label><xf:action ev:event='DOMActivate'>~a</xf:action></xf:trigger>~}~}"
                    nodeset triggers)
            (lambda (fm)
              (dolist (p presses) (xf:form-model-activate fm :label p))
              (list (xf1-value fm "index('rep')")
                    (xf1-value fm (format nil "string-join(~a/d:k, '')" nodeset))))))

(defparameter +xf18-cells+
  `(;; items added
    ("an empty filter; a setvalue makes rows a and c match: the last added, c, at 2"
     ("n" "n" "n") "" (("go" "<xf:setvalue ref=\"d:row[1]/d:s\">y</xf:setvalue><xf:setvalue ref=\"d:row[3]/d:s\">y</xf:setvalue>"))
     ("go") ("2" "ac"))
    ("an empty filter; a calculate makes all three match: the last added, at 3"
     ("n" "n" "n") "<xf:bind nodeset='d:row/d:s' calculate=\"if (/d:r/d:f = 'on') then 'y' else 'n'\"/>"
     (("go" "<xf:setvalue ref=\"d:f\">on</xf:setvalue>"))
     ("go") ("3" "abc"))
    ("a repeat of a (index 1); a setvalue makes c match too: the last added, at 2"
     ("y" "n" "n") "" (("go" "<xf:setvalue ref=\"d:row[3]/d:s\">y</xf:setvalue>"))
     ("go") ("2" "ac"))
    ("a repeat of a and c (index 1); b, between them, starts to match: the last added, b, at 2"
     ("y" "n" "y") "" (("one" "<xf:setindex repeat='rep' index='1'/>")
                       ("go" "<xf:setvalue ref=\"d:row[2]/d:s\">y</xf:setvalue>"))
     ("one" "go") ("2" "abc"))
    ;; items removed
    ("index on c (3); a stops matching: the same item, c, now at 2"
     ("y" "y" "y") "" (("last" "<xf:setindex repeat='rep' index='3'/>")
                       ("go" "<xf:setvalue ref=\"d:row[1]/d:s\">n</xf:setvalue>"))
     ("last" "go") ("2" "bc"))
    ("index on c (3); c stops matching: the new size, 2"
     ("y" "y" "y") "" (("last" "<xf:setindex repeat='rep' index='3'/>")
                       ("go" "<xf:setvalue ref=\"d:row[3]/d:s\">n</xf:setvalue>"))
     ("last" "go") ("2" "ab"))
    ("index on a (1); b stops matching: unchanged, 1"
     ("y" "y" "y") "" (("go" "<xf:setvalue ref=\"d:row[2]/d:s\">n</xf:setvalue>"))
     ("go") ("1" "ac"))
    ("every row stops matching: 0, the collection empty"
     ("y" "y" "n") "" (("go" "<xf:setvalue ref=\"d:row[1]/d:s\">n</xf:setvalue><xf:setvalue ref=\"d:row[2]/d:s\">n</xf:setvalue>"))
     ("go") ("0" ""))
    ;; an index an action set stands until the collection changes again
    ("setindex 1 over an unchanged collection, then a write elsewhere: 1 stands"
     ("y" "y" "y") "" (("one" "<xf:setindex repeat='rep' index='1'/>")
                       ("go" "<xf:setvalue ref=\"d:f\">on</xf:setvalue>"))
     ("one" "go") ("1" "abc"))
    ("an insert of a row, then setindex 1 in the same handler: 1 stands after the refresh"
     ("y" "y" "y") "" (("go" "<xf:insert nodeset=\"d:row\" origin=\"d:row[1]\"/><xf:setindex repeat='rep' index='1'/>"))
     ("go") ("1" "abca")))
  "XF18: (LABEL STATUSES BINDS TRIGGERS PRESSES (INDEX ROWS)).")

(defun test-xquery-reader-xf18-repeat-index-refresh ()
  "XF18: XForms 2.0's repeat index rule at refresh."
  (format t "~%--- XF18: the repeat index when rows appear or leave without an insert ---~%")
  (loop for (label statuses binds triggers presses expected) in +xf18-cells+
        do (check (format nil "xf18 XForms 2.0 Index Processing, \"set to the position of the last item added\"; on removal the same item, else the new size: ~a" label)
                  expected
                  (xf18-run statuses binds triggers presses)
                  :test #'equal)))
