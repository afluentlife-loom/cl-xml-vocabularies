;;;; generator.lisp — Parse a UCA allkeys-format table and generate CL
;;;; collation tables.
;;;;
;;;; Usage:
;;;;   (generate-collation-tables
;;;;     :source #P"src/collation/allkeys_CLDR.txt"
;;;;     :output-dir #P"src/collation/tables/"
;;;;     :blocks +generated-blocks+)
;;;;
;;;; Each block becomes a .lisp file of register-collation-entries calls,
;;;; plus `version.lisp` carrying the table's `@version`. Files are
;;;; deterministic: same source → same output.
;;;;
;;;; THE SOURCE IS CLDR ROOT (Arc 4 of the collation census, 2026-09-02):
;;;; `allkeys_CLDR.txt` from the CLDR release, not `allkeys.txt` from
;;;; the UCA release. F&O 3.1 §5.3.3 makes UTS #35 (LDML) normative for
;;;; the UCA collation family, and CLDR root is DUCET with LDML's own
;;;; tailorings — the same table ICU implements, which is what the
;;;; PostgreSQL oracle answers with. Same file format; the differences
;;;; are in the weights, not the syntax.
;;;;
;;;; WHAT EACH ENTRY KEEPS. A collation element is (P S T V): the three
;;;; UCA weights and a VARIABLE flag — 1 when the source spelled the
;;;; element `[*…]` rather than `[.…]`. The flag is what `alternate=
;;;; shifted|blanked` acts on (UTS #10 §4), and the first generator
;;;; threw it away, which is why `alternate` could only ever be accepted
;;;; and ignored.

(in-package #:cl-xml-vocabularies/collation)

;;; Unicode block ranges (codepoint start . end)
(defparameter *unicode-blocks*
  '((:basic-latin                 #x0000 #x007F)
    (:latin-1-supplement          #x0080 #x00FF)
    (:latin-extended-a            #x0100 #x017F)
    (:latin-extended-b            #x0180 #x024F)
    (:ipa-extensions              #x0250 #x02AF)
    (:spacing-modifier-letters    #x02B0 #x02FF)
    (:combining-diacritical-marks #x0300 #x036F)
    (:greek-and-coptic            #x0370 #x03FF)
    (:cyrillic                    #x0400 #x04FF)
    (:cyrillic-supplement         #x0500 #x052F)
    (:hebrew                      #x0590 #x05FF)
    (:arabic                      #x0600 #x06FF)
    (:latin-extended-additional   #x1E00 #x1EFF)
    (:greek-extended              #x1F00 #x1FFF)
    (:general-punctuation         #x2000 #x206F)
    (:superscripts-and-subscripts #x2070 #x209F)
    (:currency-symbols            #x20A0 #x20CF)
    (:letterlike-symbols          #x2100 #x214F)
    (:number-forms                #x2150 #x218F)
    (:arrows                      #x2190 #x21FF)
    (:mathematical-operators      #x2200 #x22FF)
    (:cjk-symbols-and-punctuation #x3000 #x303F)
    (:hiragana                    #x3040 #x309F)
    (:katakana                    #x30A0 #x30FF)
    (:halfwidth-and-fullwidth-forms #xFF00 #xFFEF)))

(defparameter +generated-blocks+
  (mapcar #'first *unicode-blocks*)
  "Every block above is generated and loaded. What is NOT here — CJK
   unified ideographs, Hangul syllables (decomposed algorithmically,
   never in the table), and every other script — takes UTS #10
   UTS #10 §10.1.3's IMPLICIT weights (DERIVED-COLLATION-ELEMENTS), which
   order it after every explicit primary and by codepoint within its
   plane, instead of the raw codepoint the first fallback used.")

(defun parse-allkeys-line (line)
  "Parse one line of an allkeys-format table.
   Returns (values codepoints elements) or NIL for comments, blank
   lines and directives. CODEPOINTS is a list of integers; ELEMENTS a
   list of (P S T V) with V = 1 for a variable element (`[*…]`)."
  (when (or (zerop (length line))
            (char= (char line 0) #\#)
            (char= (char line 0) #\@)
            (char= (char line 0) #\[))
    (return-from parse-allkeys-line nil))
  (let ((semi (position #\; line)))
    (unless semi (return-from parse-allkeys-line nil))
    (let* ((cp-str (string-trim '(#\Space) (subseq line 0 semi)))
           (rest (subseq line (1+ semi)))
           (codepoints (mapcar (lambda (s) (parse-integer s :radix 16))
                               (remove "" (uiop:split-string cp-str :separator " ")
                                       :test #'string=)))
           (elements nil))
      (cl-ppcre:do-matches-as-strings (m "\\[([^\\]]+)\\]" rest)
        (let* ((inner (subseq m 1 (1- (length m))))
               (variable (if (char= (char inner 0) #\*) 1 0))
               (parts (remove "" (cl-ppcre:split "[.*]" inner) :test #'string=)))
          (push (append (mapcar (lambda (s)
                                  (parse-integer (string-trim '(#\Space) s) :radix 16))
                                parts)
                        (list variable))
                elements)))
      (values codepoints (nreverse elements)))))

(defun table-version (source)
  "The `@version' directive of SOURCE — the UCA version the table
   implements. Stamped into version.lisp so the module can say which
   version it provides (F&O §5.3.3's `version' parameter is honoured
   against it) instead of the version being a fact about a gitignored
   file nobody can read from the image."
  (with-open-file (f source :direction :input)
    (loop for line = (read-line f nil nil)
          while line
          when (and (> (length line) 9) (string= line "@version " :end1 9))
            return (string-trim '(#\Space) (subseq line 9)))))

(defun generate-collation-tables (&key source output-dir (blocks +generated-blocks+))
  "Parse SOURCE and generate per-block CL table files plus version.lisp."
  (let ((entries-by-block (make-hash-table))
        (version (table-version source)))
    (dolist (block blocks)
      (setf (gethash block entries-by-block) nil))
    (with-open-file (f source :direction :input)
      (loop for line = (read-line f nil nil)
            while line
            do (multiple-value-bind (codepoints elements)
                   (parse-allkeys-line line)
                 ;; Single-codepoint entries only. Contractions (two or
                 ;; more codepoints mapping to one element sequence) are
                 ;; not generated; the comparator forms elements per
                 ;; character. Logged, not hidden: a tailoring that
                 ;; depends on contractions (Czech `ch', Spanish `ll')
                 ;; is not provided by this table.
                 (when (and codepoints (= (length codepoints) 1))
                   (let ((cp (first codepoints)))
                     (dolist (block blocks)
                       (destructuring-bind (name start end)
                           (assoc block *unicode-blocks*)
                         (declare (ignore name))
                         (when (and (<= start cp) (<= cp end))
                           (push (cons cp elements)
                                 (gethash block entries-by-block))))))))))
    (dolist (block blocks)
      (let ((entries (sort (gethash block entries-by-block) #'< :key #'car))
            (path (merge-pathnames (format nil "~(~A~).lisp" block) output-dir)))
        (format t "Generating ~A (~D entries)~%" path (length entries))
        (with-open-file (f path :direction :output
                                :if-exists :supersede
                                :if-does-not-exist :create)
          (format f ";;;; ~(~A~).lisp — CLDR root collation elements (UCA ~A)~%" block version)
          (format f ";;;; Generated from ~A by generator.lisp — DO NOT EDIT~%"
                  (file-namestring source))
          (format f "(in-package #:cl-xml-vocabularies/collation)~%~%")
          (format f "(register-collation-entries~%  '(")
          (loop for (cp . elements) in entries
                for i from 0
                do (when (plusp i) (format f "~%    "))
                   (format f "(#x~4,'0X . ~S)" cp elements))
          (format f "))~%"))))
    (let ((path (merge-pathnames "version.lisp" output-dir)))
      (with-open-file (f path :direction :output :if-exists :supersede
                              :if-does-not-exist :create)
        (format f ";;;; version.lisp — the UCA version the generated tables implement~%")
        (format f ";;;; Generated from ~A by generator.lisp — DO NOT EDIT~%"
                (file-namestring source))
        (format f "(in-package #:cl-xml-vocabularies/collation)~%~%")
        (format f "(register-collation-version ~S ~S)~%" version (file-namestring source)))
      (format t "Wrote ~A (UCA ~A)~%" (file-namestring path) version))
    (format t "Done.~%")
    version))
