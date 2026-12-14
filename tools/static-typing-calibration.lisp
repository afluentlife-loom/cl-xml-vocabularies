;;;; tools/static-typing-calibration.lisp — the sweep half of the
;;;; Static Typing Feature's calibration against XmlPrime.
;;;;
;;;; WHY THIS EXISTS. src/eval/static-type.lisp implements XPath 3.1
;;;; §4.1's OPTIONAL Static Typing Feature and is INERT by default,
;;;; because claiming it would newly refuse 93 corpus cases that pass
;;;; today. Whether those 93 refusals are CORRECT is not a question the
;;;; specification answers: 3.1 supplies no inference rules (the 2.0
;;;; Formal Semantics was dropped) and says pessimism is
;;;; implementation-defined. tools/static-typing-guard.lisp says so in
;;;; its own header — `"does not regress" is the ONLY calibration that
;;;; exists`. This file, and the C# harness beside it, are what retire
;;;; that sentence: XmlPrime's Pedantic mode implements exactly the
;;;; dropped Formal Semantics, and it is the only reachable processor
;;;; that ever claimed the feature.
;;;;
;;;; WHAT IT EMITS, and why it emits rather than decides: a cell file
;;;; of (name, query-text, our-code, expected-codes) read by
;;;; tools/xmlprime-arbitrate/, which asks XmlPrime and writes back its
;;;; verdict. The two halves are separate processes because the oracle
;;;; is .NET and this is SBCL; they meet in a file.
;;;;
;;;; THE QUERY TEXT IS THE CATALOG'S, VERBATIM — never reconstructed
;;;; from our IR. Handing the oracle a re-serialisation of our own
;;;; parse would let the judgment under test shape its own arbitration,
;;;; which is the failure feedback_oracle_encoding_from_data records
;;;; (a broken order kept Z3 and CDuce green because the encoding came
;;;; from the judgment rather than the declared table).
;;;;
;;;; CONTROLS ARE WRITTEN FIRST AND TRAVEL IN THE SAME FILE. A
;;;; differential that only ever sees agreement proves nothing, and one
;;;; that only sees under-refusal REWARDS a permissive leak
;;;; (feedback_one_sided_oracle). *CONTROL-CELLS* below carries cells
;;;; whose XmlPrime verdict is KNOWN in both directions; a run in which
;;;; a control does not answer as declared is reported as a HARNESS
;;;; FAILURE and the corpus cells are not interpreted at all.

;; CORPUS-CACHE:CORPUS-ROOT below must be readable: this file is LOADed,
;; not a component of a system that could declare the dependency.

(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  ;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a
  ;; system loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (load-without-reload:load-without-reload "cl-xml-vocabularies/corpora"))

(defpackage #:static-typing-calibration
  (:use #:cl)
  (:export #:sweep #:write-cells #:*control-cells*))

(in-package #:static-typing-calibration)

(defparameter *control-cells*
  '(;; (id query must-be xmlprime-pedantic-expectation)
    ;;
    ;; KNOWN-BAD: XmlPrime Pedantic MUST refuse these statically. If it
    ;; accepts one, the harness is not doing what it claims — either
    ;; the mode is not being set or the query is not reaching it.
    ("ctl-bad-plus-union"  "let $x := (1, 'a')[1] return $x + 1"  :refuse)
    ("ctl-bad-concat-node" "let $x := (1, 'a')[1] return $x - 1"  :refuse)
    ;; KNOWN-GOOD: XmlPrime Pedantic MUST accept these. If it refuses
    ;; one, the mode is over-refusing and every `agreement' below is
    ;; an artefact of that, not evidence.
    ("ctl-good-int"        "1 + 1"                                :accept)
    ("ctl-good-seq"        "(1, 2, 3)"                            :accept)
    ("ctl-good-string"     "concat('a', 'b')"                     :accept)
    ;; THE SECOND SHAPE. XmlPrime phrases an XPST0005-style refusal as
    ;; "Static type analysis has determined ... always returns
    ;; empty-sequence()", nothing like the XPTY0004 wording above. The
    ;; first arbitration run classified 15 such cells as UNUSABLE
    ;; because the harness knew only the first shape — an error biased
    ;; in ONE direction, undercounting the oracle's refusals and so
    ;; overstating our over-refusal. Both shapes are controlled now.
    ("ctl-bad-empty-axis"  "let $d := /a return $d/@b/child::c"   :refuse)
    ("ctl-good-axis"       "let $d := /a return $d/child::c"      :accept))
  "Cells whose oracle verdict is known BEFORE the corpus is looked at.

   Two directions, deliberately. A one-sided control set — only cases
   the oracle must refuse — cannot catch an oracle that refuses
   EVERYTHING, and that is the failure mode that would make all 93
   corpus cells read as `XmlPrime agrees, our refusals are correct'.")

(defun %set-files ()
  "Every QT3 test-set file under test/qt3tests, as namestrings."
  (sort (mapcar #'namestring
                (remove-if-not
                 (lambda (p) (equal (pathname-type p) "xml"))
                 ;; was (directory "test/qt3tests/*/*.xml"): relative to the
                 ;; CURRENT DIRECTORY, so it read nothing unless run from the root
                 (directory (corpus-cache:corpus-root :qt3tests "*/*.xml"))))
        #'string<))

(defun %strings (query)
  "QUERY evaluated by the engine, as a list of strings."
  (let ((r (cl-xml-vocabularies/eval:evaluate-xpath query)))
    (cond ((null r) '())
          ((listp r) (mapcar #'princ-to-string r))
          (t (list (princ-to-string r))))))

(defun %cases-for (file)
  "Every test-case in FILE as (NAME QUERY CODES).

   THREE PARALLEL SEQUENCES, NOT ONE DELIMITED STRING. All three
   iterate the same `//*:test-case' in document order and each yields
   exactly one item per case — `string()' gives "" for an absent
   child — so position i is the same case in all three and no
   delimiter is needed.

   IT TOOK TWO DELIMITERS TO GET HERE, and both failures are the same
   mistake at different depths. § was chosen as `unlikely in a query'
   and `re00218' contains one: it enumerates the Latin-1 Supplement.
   U+0001 was then chosen because XML FORBIDS it in content, so no
   query could contain one — and `codepoints-to-string(1)' raises
   FOCH0001 for exactly that reason, so the delimiter could not be
   built either. A character outside the data's space is also outside
   the transport's. The fix is not a third delimiter; it is to stop
   needing one.

   Reads the engine's own catalog through the engine's own XPath, per
   the project's rule against line-grepping namespaced XML."
  (handler-case
      (let* ((base (format nil "doc('~a')//*:test-case" file))
             (names (%strings (format nil "for $c in ~a return string($c/@name)" base)))
             (tests (%strings (format nil "for $c in ~a return string($c/*:test)" base)))
             (codes (%strings (format nil "for $c in ~a return ~
                                           string-join($c/*:result//*:error/@code, ',')"
                                      base))))
        (if (and (= (length names) (length tests)) (= (length names) (length codes)))
            (mapcar #'list names tests codes)
            ;; Unequal lengths would silently misalign every cell after
            ;; the first gap, which is worse than reading nothing.
            (progn (format *error-output*
                           "~&  [MISALIGNED ~a: ~d names, ~d tests, ~d codes]~%"
                           file (length names) (length tests) (length codes))
                   '())))
    (error (e)
      (format *error-output* "~&  [unreadable ~a: ~a]~%" file e)
      '())))

(defun %split (s ch)
  (let (out (start 0))
    (loop for i = (position ch s :start start)
          do (push (subseq s start (or i (length s))) out)
             (if i (setf start (1+ i)) (return)))
    (nreverse out)))

(defun %our-static-code (query)
  "The code our static pass raises for QUERY with the feature FORCED
   ON, or NIL if it raises none; :UNPARSEABLE when the XPath front end
   cannot read it.

   An unparseable expression is NOT a cell — most are XQuery-only
   syntax, and an expression we cannot parse is one we could never
   refuse, spuriously or otherwise."
  (let ((ir (handler-case (cl-xml-vocabularies/parser:parse-xpath query)
              (error () :unparseable))))
    (if (eq ir :unparseable)
        :unparseable
        (let ((cl-xml-vocabularies/eval:*static-typing-enabled* t))
          (handler-case (progn (cl-xml-vocabularies/eval:static-check-ir ir) nil)
            (error (e)
              (let ((m (princ-to-string e)))
                (or (let ((p (search "XPTY" m))) (and p (subseq m p (+ p 8))))
                    (let ((p (search "XPST" m))) (and p (subseq m p (+ p 8))))
                    "OTHER"))))))))

(defun sweep (&key (files (%set-files)) (verbose nil))
  "Force the feature ON over the corpus and classify every case.

   Returns (values CELLS STATS), where CELLS are the cases our static
   pass would newly refuse — it raises and the corpus expects no such
   code — i.e. the population the 93 named. STATS carries the three
   counts the scope doc states, so a drift in the denominator is
   visible rather than silent."
  (let ((cells '()) (n 0) (unparseable 0) (raised 0) (expected 0))
    (dolist (f files)
      (dolist (rec (%cases-for f))
        (destructuring-bind (name query codes) rec
          (when (plusp (length query))
            (incf n)
            (let ((ours (%our-static-code query)))
              (cond
                ((eq ours :unparseable) (incf unparseable))
                ((null ours))
                (t (incf raised)
                   (let ((declared (remove "" (%split codes #\,) :test #'equal)))
                     (if (member ours declared :test #'equal)
                         (incf expected)
                         (progn
                           (push (list :name name :file (file-namestring f)
                                       :query query :ours ours :expects declared)
                                 cells)
                           (when verbose
                             (format t "~&  ~a: we raise ~a, corpus expects ~
                                        ~:[nothing~;~:*~{~a~^/~}~]~%"
                                     name ours declared))))))))))))
    (format t "~&static-typing calibration sweep:~%  ~d case~:p with a query, ~
               ~d unparseable by the XPath front end~%  ~d static raise~:p, ~
               ~d of them a code the corpus EXPECTS~%  ~d would NEWLY REFUSE ~
               a case the corpus does not fail~%"
            n unparseable raised expected (length cells))
    (values (nreverse cells)
            (list :cases n :unparseable unparseable :raised raised
                  :expected expected :spurious (length cells)))))

(defun %json (s)
  "S as a JSON string literal.

   CL's ~s escapes \" and \\ and prints everything else verbatim —
   INCLUDING newlines, which silently breaks a one-object-per-line
   file: the first draft wrote 148 records as 228 lines because 80 QT3
   queries are multi-line, and the C# reader consumes the file by line.
   The third transport fault of this arc, and the same shape as the two
   delimiters: the channel could not carry what the data contains."
  (with-output-to-string (o)
    (write-char #\" o)
    (loop for c across (or s "")
          do (case c
               (#\" (write-string "\\\"" o))
               (#\\ (write-string "\\\\" o))
               (#\Newline (write-string "\\n" o))
               (#\Return (write-string "\\r" o))
               (#\Tab (write-string "\\t" o))
               (t (if (< (char-code c) 32)
                      (format o "\\u~4,'0x" (char-code c))
                      (write-char c o)))))
    (write-char #\" o)))

(defun write-cells (path &key (cells nil cells-p))
  "Write the arbitration cells for the C# harness: the controls FIRST,
   then the corpus candidates, one JSON object per line.

   Controls travel in the same file and in the same format precisely so
   they cannot be skipped or run under different settings than the
   cases they vouch for."
  (let ((cells (if cells-p cells (sweep))))
    (with-open-file (out path :direction :output :if-exists :supersede
                              :external-format :utf-8)
      (flet ((emit (id kind query expect)
               (format out "{\"id\":~a,\"kind\":~a,\"query\":~a,\"expect\":~a}~%"
                       (%json id) (%json kind) (%json query) (%json expect))))
        (dolist (c *control-cells*)
          (emit (first c) "control" (second c) (string-downcase (third c))))
        (dolist (c cells)
          (emit (getf c :name) "corpus" (getf c :query) (getf c :ours)))))
    (format t "~&wrote ~d control + ~d corpus cell~:p to ~a~%"
            (length *control-cells*) (length cells) path)
    (length cells)))
