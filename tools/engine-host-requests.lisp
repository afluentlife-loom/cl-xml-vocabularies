;;;; tools/engine-host-requests.lisp — THE ENGINE HOST'S 200-REQUEST RUN,
;;;; PINNED (internal record of 2026-11-19, decision of 2026-11-19; internal record of 2026-11-19 R3). internal record of 2026-11-18's driver
;;;; (internal record of 2026-11-18), promoted from
;;;; its record's instruments, with one change: the 200 are READ from the
;;;; tracked list data/engine-host-requests.sexp, not rebuilt from directory
;;;; listings each time.
;;;;
;;;; WHY. The rule that chose them (RULE-200: every fifth investigation
;;;; record, every eighth src/**/*.lisp, every third spec, each list a sorted
;;;; directory listing) moves with the tree: a source file that sorts inside
;;;; the code-DOM prefix shifts every pick after it, so the 200 of one commit
;;;; are not the 200 of the next (internal record of 2026-11-19 compared 146 of them; 34 had
;;;; moved). Read from the file, the set is the same at every commit until
;;;; someone regenerates it, deliberately.
;;;;
;;;; THE FILE. One request a line, (LANGUAGE TARGET EXPRESSION . KEYS) —
;;;; KEYS :CODE-DOM T or :VERSION "4.0" — in run order: 180 distinct, then
;;;; the repeats of every ninth. The host's corpus directory (the .docx, in
;;;; the worktree's state directory: host-specific) is spelled
;;;; +CORPUS-TOKEN+ in targets and expressions, and replaced when read.
;;;;
;;;; Usage:
;;;;   (engine-host-requests:mixed-200)       the 200, as ENGINE-HOST:XML-QUERY's arguments
;;;;   (engine-host-requests:run (engine-host-requests:mixed-200) "tag" out)
;;;;   (engine-host-requests:regenerate)      DELIBERATELY: the file from RULE-200 at the tree as it stands
;;;;   (engine-host-requests:check)           => (values PASS REPORT), the pin (suite engine-host-requests)
;;;; RUN, CONCURRENCY and the corpus default want tools/engine-host.lisp
;;;; loaded (tools/engine-host.sh start); the list and the pin do not.

;; GETK, loaded here when nothing has loaded it yet, as the host's siblings
;; load it: so the file LOADs cold on its own (tools/cold-compile-guard.lisp).
(unless (find-package "ENGINE-HOST-JSON")
  (load (merge-pathnames "engine-host-json.lisp" (or *load-truename* *compile-file-truename*))))

;; SPEC-COPIES (tools/spec-copies.lisp, internal record of 2026-12-01): a pinned target under
;; specs/, and the twin whose rule lists specs/*.xml, skip by the absent
;; copies' names
(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SPEC-COPIES")
    (asdf:load-system "cl-xml-vocabularies/spec-copies")))

(defpackage #:engine-host-requests
  (:use #:cl)
  (:export #:mixed-200 #:pin-20 #:pairs #:heavy-pairs #:run #:concurrency
           #:rule-200 #:regenerate #:read-rows #:check #:*requests-file*))

(in-package #:engine-host-requests)

(defparameter *requests-file* "data/engine-host-requests.sexp"
  "The pinned 200, relative to the worktree.")

(defparameter +corpus-token+ "@corpus/"
  "How the file spells the host's corpus directory.")

(defparameter *docx*
  (mapcar (lambda (n) (format nil "~aF2025C00050VOL0~dREC01.docx" +corpus-token+ n)) '(3 4))
  "The two archives, in the corpus directory.")

(defun worktree ()
  "The worktree this image loaded cl-xml-vocabularies from."
  (asdf:system-source-directory "cl-xml-vocabularies"))

;;; ── THE RULE (internal record of 2026-11-18's): what REGENERATE writes; the run never reads it
(defun files (pattern root)
  "ROOT's files matching PATTERN, relative and sorted."
  (sort (mapcar (lambda (p) (enough-namestring p root)) (directory (merge-pathnames pattern root)))
        #'string<))

(defun every-nth (list n &optional (start 0))
  "Every Nth element of LIST from START."
  (loop for x in (nthcdr start list) for i from 0 when (zerop (mod i n)) collect x))

(defun interleave (&rest lists)
  "LISTS' elements round-robin, in order."
  (loop while (some #'identity lists)
        append (loop for l on lists when (car l) collect (pop (car l)))))

(defun sheet (body &rest namespaces)
  "An XSLT 3.0 stylesheet with text output whose one template, matching
   the document node, is BODY; NAMESPACES pairs of prefix and URI declared
   on it."
  (format nil "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='3.0'~{ xmlns:~a='~a'~}><xsl:output method='text'/><xsl:template match='/'>~a</xsl:template></xsl:stylesheet>"
          namespaces body))

(defun investigation-requests (root)
  "50 requests over every fifth internal record docs/investigations/*.xml record of ROOT:
   XPath, XQuery and XSLT in a fixed rotation of ten."
  (let ((xpaths '("count(//*:hypothesis)" "string(/*/@status)" "string-join(//*:step/@id, ' ')"
                  "count(//*:recommendation[@status = 'open'])" "normalize-space((//*:title)[1])"))
        (xqueries '("for $h in //*:hypothesis return string($h/@id) || ':' || string-length($h/*:claim)"
                    "declare default element namespace 'urn:cl-xml-vocabularies:investigation'; count(//finding)"
                    "let $r := /* return map { 'id': string($r/@id), 'kind': string($r/@kind) }"))
        (sheets (list (sheet "<xsl:for-each select='//*:step'><xsl:value-of select='@id, @status'/><xsl:text>;</xsl:text></xsl:for-each>")
                      (sheet "<xsl:value-of select='count(//*:finding)'/>"))))
    (loop for file in (subseq (every-nth (files "docs/investigations/*.xml" root) 5) 0 50)
          for i from 0
          collect (let ((k (mod i 10)))
                    (cond ((< k 5) (list file "xpath" (nth k xpaths)))
                          ((< k 8) (list file "xquery" (nth (- k 5) xqueries)))
                          (t (list file "xslt" (nth (- k 8) sheets))))))))

(defun docs-requests (root)
  "10 requests over ROOT's docs/*.xml, five each."
  (loop for file in (files "docs/*.xml" root)
        append (list (list file "xpath" "count(//*)")
                     (list file "xpath" "string-join(distinct-values(//*/local-name())[position() le 8], ' ')")
                     (list file "xpath" "count(//@*)")
                     (list file "xquery" "count(distinct-values(//*/local-name()))")
                     (list file "xslt" (sheet "<xsl:value-of select='count(//*), name(/*)'/>")))))

(defun spec-requests (root)
  "30 requests over every third specs/*.xml of ROOT (fifteen specs), two each."
  (loop for file in (subseq (every-nth (files "specs/*.xml" root) 3) 0 15)
        append (list (list file "xpath" "count(//div1)")
                     (list file "xquery" "string-join((//div1/head)[position() le 3] ! normalize-space(), ' | ')"))))

(defun ooxml-requests ()
  "36 requests over members of the two .docx, eighteen each; prefixed name
   tests resolve through the document element's namespaces (R-NS), a
   stylesheet declares its own."
  (let ((w "http://schemas.openxmlformats.org/wordprocessingml/2006/main"))
    (loop for docx in *docx*
          append (flet ((m (member language text) (list (format nil "~a!~a" docx member) language text)))
                   (list (m "word/document.xml" "xpath" "count(//w:p)")
                         (m "word/document.xml" "xpath" "count(//w:tbl)")
                         (m "word/document.xml" "xpath" "count(//w:p[w:pPr/w:pStyle])")
                         (m "word/document.xml" "xpath" "string-join(distinct-values(//w:pStyle/@w:val)[position() le 10], ' ')")
                         (m "word/document.xml" "xquery" "count(//w:r[w:rPr/w:b])")
                         (m "word/document.xml" "xquery" "for $p in (//w:p[.//w:t])[position() le 3] return string-join($p//w:t, '')")
                         (m "word/document.xml" "xslt" (sheet "<xsl:value-of select='count(//w:p), count(//w:t)'/>" "w" w))
                         (m "word/styles.xml" "xpath" "count(//w:style)")
                         (m "word/styles.xml" "xpath" "string-join((//w:style[@w:type='paragraph']/w:name/@w:val)[position() le 5], ', ')")
                         (m "word/styles.xml" "xslt" (sheet "<xsl:for-each select='(//w:style)[position() le 4]'><xsl:value-of select='@w:styleId'/><xsl:text> </xsl:text></xsl:for-each>" "w" w))
                         (m "word/numbering.xml" "xpath" "count(//w:abstractNum)")
                         (m "word/settings.xml" "xpath" "count(/*/*)")
                         (m "word/footnotes.xml" "xquery" "count(//w:footnote)")
                         (m "word/header1.xml" "xpath" "string((//w:t)[1])")
                         (m "[Content_Types].xml" "xpath" "count(/*/*)")
                         (m "[Content_Types].xml" "xpath" "string-join(/*/*:Default/@Extension, ' ')")
                         (m "docProps/core.xml" "xpath" "string(//dc:title)")
                         (m "word/_rels/document.xml.rels" "xquery" "count(/*/*)"))))))

(defun code-dom-requests (root)
  "44 code-DOM requests over every eighth src/**/*.lisp of ROOT, a fixed
   rotation of five XPaths through CODE-QUERY. The list internal record of 2026-11-19 R3 names:
   a source file sorting inside its first 44 picks moves every pick after it."
  (let ((xpaths '("count(/file/defun)" "string((/file/defun)[1]/@name)" "count(//call[@name = 'ERROR'])"
                  "string-join((/file/*/@name)[position() le 5], ' ')" "count(//cl::format)")))
    (loop for file in (subseq (every-nth (files "src/**/*.lisp" root) 8) 0 44)
          for i from 0
          collect (list file "xpath" (nth (mod i 5) xpaths) :code-dom t))))

(defun other-requests ()
  "14: five at 4.0 and one 4.0 function at 3.1 (whose right answer is
   XPST0017), six wrong on purpose, and two naming the archive: spelling."
  (let ((record "docs/investigations/plan-0365-cl-qualified-door.xml")
        (archive (format nil "archive://~a!word/document.xml" (second *docx*))))
    (list (list record "xpath" "(//*:step/@id) => string-join(', ') => upper-case()" :version "4.0")
          (list record "xpath" "char('amp')" :version "4.0")
          (list record "xpath" "char('amp')")
          (list record "xpath" "array:build(1 to 3, fn($n) { $n * $n })" :version "4.0")
          (list record "xquery" "for member $m in [1, 2, 3] return $m * 2" :version "4.0")
          (list record "xpath" "//*:hypothesis ! string(@id) => count()" :version "4.0")
          (list record "xpath" "1 +")
          (list record "xpath" "1 + 'a'")
          (list record "xpath" "nosuch()")
          (list record "xquery" "declare variable $x external; $x")
          (list record "xslt" "<xsl:stylesheet")
          (list record "xpath" "error(xs:QName('err:FOER0000'))")
          (list record "xpath" (format nil "count(doc('~a')//*)" archive))
          (list record "xquery" (format nil "count(doc('~a')//*:p)" archive)))))

(defun rule-200 (&optional (root (worktree)))
  "THE RULE, run over the tree ROOT: the first 180 of the six kinds
   interleaved, then exact repeats of every ninth of those. Corpus paths
   spelled +CORPUS-TOKEN+. What REGENERATE writes; MIXED-200 never calls it."
  (let ((distinct (subseq (interleave (investigation-requests root) (code-dom-requests root) (ooxml-requests)
                                      (spec-requests root) (docs-requests root) (other-requests))
                          0 180)))
    (append distinct (every-nth distinct 9))))

;;; ── THE PINNED 200: the file, its deliberate regeneration, and what the run reads
(defun write-rows (requests path)
  "REQUESTS written to PATH as the file's rows, (LANGUAGE TARGET EXPRESSION
   . KEYS), one a line under a header."
  (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
    (format o ";;;; data/engine-host-requests.sexp — the engine host's 200-request run, PINNED
;;;; (internal record of 2026-11-19, decision of 2026-11-19): read by tools/engine-host-requests.lisp
;;;; MIXED-200 and never rebuilt from the tree, so the same requests run at
;;;; every commit. One request a line, (LANGUAGE TARGET EXPRESSION . KEYS);
;;;; ~a is the host's corpus directory. Changed only by
;;;; (engine-host-requests:regenerate), deliberately, which writes the rule's
;;;; 200 (RULE-200) at the tree as it stands; first written at c06e119d.~%"
            +corpus-token+)
    (with-standard-io-syntax
      (let ((*print-readably* nil) (*print-right-margin* most-positive-fixnum))
        (dolist (r requests)
          (destructuring-bind (target language text &rest keys) r
            (prin1 (list* language target text keys) o)
            (terpri o)))))))

(defun regenerate (&key (root (worktree)) (path (merge-pathnames *requests-file* root)))
  "DELIBERATELY change the pinned 200: write RULE-200 over ROOT to PATH (the
   tracked file by default). Answers the count written. A before/after
   comparison across the commit that regenerates compares different
   requests; say so in the commit."
  (let ((requests (rule-200 root)))
    (write-rows requests path)
    (length requests)))

(defun read-rows (&optional (root (worktree)))
  "The pinned file's rows under ROOT, as READ, in order."
  (with-open-file (in (merge-pathnames *requests-file* root) :external-format :utf-8)
    (with-standard-io-syntax
      (let ((*read-eval* nil))
        (loop for row = (read in nil in) until (eq row in) collect row)))))

(defun corpus-directory ()
  "The host's corpus directory, corpus/ under ENGINE-HOST:*STATE-DIRECTORY*
   (the worktree's state directory), as a namestring; NIL when the host is
   not loaded."
  (let ((state (and (find-package "ENGINE-HOST") (find-symbol "*STATE-DIRECTORY*" "ENGINE-HOST"))))
    (and state (boundp state) (namestring (merge-pathnames "corpus/" (symbol-value state))))))

(defun resolve (string corpus)
  "STRING with every +CORPUS-TOKEN+ replaced by CORPUS; STRING itself when
   CORPUS is NIL."
  (if (null corpus)
      string
      (with-output-to-string (o)
        (loop with n = (length +corpus-token+)
              for start = 0 then (+ at n)
              for at = (search +corpus-token+ string :start2 start)
              do (write-string string o :start start :end at)
              while at
              do (write-string corpus o)))))

(defun request (row corpus)
  "The file's ROW, (LANGUAGE TARGET EXPRESSION . KEYS), as
   ENGINE-HOST:XML-QUERY's arguments (TARGET LANGUAGE TEXT . KEYS), the
   corpus token replaced by CORPUS."
  (destructuring-bind (language target text &rest keys) row
    (list* (resolve target corpus) language (resolve text corpus) keys)))

(defun mixed-200 (&key (root (worktree)) (corpus (corpus-directory)))
  "THE 200, read from the pinned file under ROOT, as ENGINE-HOST:XML-QUERY's
   arguments in run order: 180 distinct, then the repeats of every ninth.
   CORPUS (default the host's corpus directory) replaces the corpus token;
   NIL keeps it."
  (mapcar (lambda (row) (request row corpus)) (read-rows root)))

(defun pin-20 ()
  "The restart pin: every ninth of the 180, twenty requests of every kind."
  (every-nth (subseq (mixed-200) 0 180) 9))

(defun pairs ()
  "The concurrency pairs: eleven of neighbours in the 180 (I and I+1, I
   every seventeenth, so the kinds paired rotate), plus two pairs of one
   request with itself."
  (let ((all (subseq (mixed-200) 0 180)))
    (append (loop for i from 0 below 179 by 17 collect (list (nth i all) (nth (1+ i) all)))
            (list (list (nth 2 all) (nth 2 all)) (list (nth 1 all) (nth 1 all))))))

(defun heavy-pairs (&optional (corpus (corpus-directory)))
  "Pairs that overlap in time: each request parses a whole .docx part
   (about 120 ms) or a large spec, or reads a source file no request has
   read (its first read interns symbols, SBCL's package tables shared by
   both threads). Named here, not chosen from a listing."
  (let ((doc3 (resolve (format nil "~a!word/document.xml" (first *docx*)) corpus))
        (doc4 (resolve (format nil "~a!word/document.xml" (second *docx*)) corpus)))
    (list (list (list doc3 "xpath" "count(//w:p)") (list doc4 "xpath" "count(//w:p)"))
          (list (list doc4 "xquery" "count(//w:r[w:rPr/w:b])") (list doc4 "xslt" (sheet "<xsl:value-of select='count(//w:p), count(//w:t)'/>" "w" "http://schemas.openxmlformats.org/wordprocessingml/2006/main")))
          (list (list "specs/xslt-rec30.xml" "xpath" "count(//*)") (list "specs/functions-and-operators-40.xml" "xquery" "count(//*:a)"))
          (list (list "src/xslt/xslt.lisp" "xpath" "count(/file/defun)" :code-dom t)
                (list "src/xquery/eval.lisp" "xpath" "count(/file/defun)" :code-dom t))
          (list (list "src/fn/uri-schemes.lisp" "xpath" "count(//call[@name = 'ERROR'])" :code-dom t)
                (list doc3 "xpath" "count(//w:tbl)")))))

;;; ── THE RUN (the host loaded)
(defun answer-key (answer)
  "What a pin compares of an XML-QUERY ANSWER: status, codes and the
   result, never the time or the id."
  (if (stringp answer)
      (list "died" answer)
      (list (engine-host-json:getk answer "status")
            (coerce (engine-host-json:getk answer "codes") 'list)
            (engine-host-json:getk answer "result"))))

(defun xml-query (request tag)
  "REQUEST through ENGINE-HOST:XML-QUERY, logged under TAG (the host
   loaded: tools/engine-host.lisp)."
  (apply #'uiop:symbol-call "ENGINE-HOST" "XML-QUERY" (append request (list :tag tag))))

(defun run (requests tag &optional out)
  "REQUESTS through ENGINE-HOST:XML-QUERY in order, logged under TAG; one
   line each to *STANDARD-OUTPUT*, and to the file OUT (when given) the
   request and its answer key, one READable form a line. Answers the keys."
  (let ((keys (loop for r in requests for i from 1
                    collect (let ((a (xml-query r tag)))
                              (format t "~&~3d ~a ~a ~a~%" i (engine-host-json:getk a "id")
                                      (engine-host-json:getk a "status") (engine-host-json:getk a "ms"))
                              (finish-output)
                              (answer-key a)))))
    (when out
      (with-open-file (o out :direction :output :if-exists :supersede :external-format :utf-8)
        (with-standard-io-syntax
          (let ((*print-readably* nil))
            (loop for r in requests for k in keys do (prin1 (list r k) o) (terpri o))))))
    keys))

(defun concurrency (out &optional (pairs (pairs)))
  "Each of PAIRS (default the function PAIRS's) run serially, then both at
   once on two threads, three rounds; to OUT one line a pair and round: SAME
   or DIFFERENT, and the keys that differ. Answers the count of pairs-rounds
   that differ."
  (let ((different 0))
    (with-open-file (o out :direction :output :if-exists :supersede :external-format :utf-8)
      (loop for pair in pairs for n from 1
            for serial = (mapcar (lambda (r) (answer-key (xml-query r "concurrent-serial"))) pair)
            do (dotimes (round 3)
                 (let ((together (mapcar #'answer-key
                                         (uiop:symbol-call "ENGINE-HOST" "RUN-CONCURRENTLY" pair :tag "concurrent"))))
                   (if (equal serial together)
                       (format o "pair ~d round ~d SAME ~{~a~^ + ~}~%" n round
                               (mapcar (lambda (r) (format nil "~a ~a" (first r) (second r))) pair))
                       (progn (incf different)
                              (format o "pair ~d round ~d DIFFERENT~%  requests ~s~%  serial   ~s~%  together ~s~%"
                                      n round pair serial together)))))))
    different))

;;; ── THE PIN: the set read equals the file, and a new source file moves none of it
(defparameter *scratch-source* "src/aaa-plan-0391-scratch.lisp"
  "The source file the pin adds to its twin tree: it sorts first in
   src/**/*.lisp, so under the rule it moves every code-DOM pick.")

(defun make-twin (root dir)
  "DIR made a twin of the tree ROOT as the rule and the driver see it: an
   empty file at every path the rule lists, and the pinned file copied."
  (dolist (pattern '("docs/investigations/*.xml" "docs/*.xml" "specs/*.xml" "src/**/*.lisp"))
    (dolist (file (files pattern root))
      (let ((path (merge-pathnames file dir)))
        (ensure-directories-exist path)
        (close (open path :direction :output :if-exists :supersede)))))
  (let ((pinned (merge-pathnames *requests-file* dir)))
    (ensure-directories-exist pinned)
    (uiop:copy-file (merge-pathnames *requests-file* root) pinned))
  dir)

(defun check (&optional (root (worktree)))
  "THE PIN (suite engine-host-requests): (1) the driver's 200 are the
   pinned file's rows as READ, in order — 200, the first 180 distinct, the
   last 20 every ninth of those — and every target the file names in the
   tree still exists; (2) on a twin of the tree, adding *SCRATCH-SOURCE*
   leaves the driver's 200 as they were, while RULE-200 on the same twin
   moves (the twin has teeth). Answers (values PASS REPORT SKIPPED).

   A tree without the spec copies (SPEC-COPIES, internal record of 2026-12-01: the public
   snapshot carries no specs/): a target under specs/ whose copy is absent
   is not a missing target but a skip naming it, and the twin, whose rule
   lists specs/*.xml, is a skip naming the copies it lacks — SKIPPED counts
   the two, PASS what was judged."
  (let* ((rows (read-rows root))
         (driver (mixed-200 :root root :corpus nil))
         (distinct (subseq driver 0 (min 180 (length driver))))
         (absent-targets '())
         (missing (loop for (nil target) in rows
                        unless (or (search +corpus-token+ target) (probe-file (merge-pathnames target root)))
                          if (and (eql 0 (search "specs/" target))
                                  (not (spec-copies:copy-present-p (subseq target (length "specs/")))))
                            do (pushnew target absent-targets :test #'string=)
                          else collect target))
         (absent-copies (spec-copies:absent-copies
                         (loop for row in (spec-copies:manifest)
                               for file = (getf row :file)
                               when (string-equal (pathname-type file) "xml") collect file)))
         (read-ok (and (= (length driver) 200)
                       (equal driver (mapcar (lambda (row) (request row nil)) rows))
                       (= (length (remove-duplicates distinct :test #'equal)) 180)
                       (equal (nthcdr 180 driver) (every-nth distinct 9))
                       (null missing)))
         (skipped (+ (if absent-targets 1 0) (if absent-copies 1 0)))
         (skips (format nil "~@[; ~d target~:p skipped — ~{~a~^, ~}~]~@[; the twin skipped — ~a~]"
                        (and absent-targets (length absent-targets))
                        (mapcar (lambda (target) (spec-copies:absent-reason (subseq target (length "specs/"))))
                                (reverse absent-targets))
                        (and absent-copies
                             (format nil "its rule lists specs/*.xml, and ~d cop~:@p absent, first ~a"
                                     (length absent-copies) (spec-copies:absent-reason (first absent-copies))))))
         (dir (merge-pathnames (format nil "engine-host-requests-~36r/" (random (expt 36 8) (make-random-state t)))
                               (uiop:temporary-directory))))
    (when absent-copies
      (return-from check
        (values read-ok
                (format nil "engine-host-requests: ~d requests read from ~a (~d distinct of the first 180, repeats ~:[NOT every ninth~;every ninth~]), ~d target~:p missing~@[ ~s~]~a: ~:[RED~;GREEN~]"
                        (length driver) *requests-file* (length (remove-duplicates distinct :test #'equal))
                        (equal (nthcdr 180 driver) (every-nth distinct 9))
                        (length missing) missing skips read-ok)
                skipped)))
    (unwind-protect
         (progn
           (make-twin root dir)
           (let ((driver-before (mixed-200 :root dir :corpus nil))
                 (rule-before (rule-200 dir)))
             (close (open (merge-pathnames *scratch-source* dir) :direction :output :if-exists :supersede))
             (let* ((driver-after (mixed-200 :root dir :corpus nil))
                    (rule-after (rule-200 dir))
                    (driver-moved (count nil (mapcar #'equal driver-before driver-after)))
                    (rule-moved (count nil (mapcar #'equal rule-before rule-after)))
                    (twin-ok (and (equal driver-before driver) (equal driver-after driver) (plusp rule-moved))))
               (values (and read-ok twin-ok)
                       (format nil "engine-host-requests: ~d requests read from ~a (~d distinct of the first 180, repeats ~:[NOT every ninth~;every ninth~]), ~d target~:p missing~@[ ~s~]; ~
                                    with ~a added to a twin tree the driver's 200 moved ~d (want 0), the rule's ~d (want > 0)~a: ~:[RED~;GREEN~]"
                               (length driver) *requests-file* (length (remove-duplicates distinct :test #'equal))
                               (equal (nthcdr 180 driver) (every-nth distinct 9))
                               (length missing) missing *scratch-source* driver-moved rule-moved skips
                               (and read-ok twin-ok))
                       skipped))))
      (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))
