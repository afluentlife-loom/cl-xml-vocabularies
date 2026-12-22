;;;; test/spec-geometry-tests.lisp — the spec geometry held (internal record of 2026-12-07,
;;;; decision of 2026-12-07; label spec-geometry; tools/spec-geometry.lisp, the design
;;;; docs/design-spec-geometry.md §4 "What the gate checks").
;;;;
;;;;   CELLS   B1: the read part reproduces internal record of 2026-12-07 S1's figures (222 / 210
;;;;           definitions, 75 / 55 / 54, 99.7% / 100%, the three undefined
;;;;           codes XTDC0016, XTDE0770, XTTY0570). Each cell is PINNED to the
;;;;           digest of the copies S1 measured: over a copy that has moved, the
;;;;           cell is a REPORT (a skip naming the copy and the figure now),
;;;;           never red — check 4: the text is upstream's, not ours.
;;;;   ARMS    B1 (check 5), each one moved datum in the read, the copy
;;;;           untouched, restored after: an id removed moves the dangling
;;;;           count by its uses; a target id removed moves the resolving links
;;;;           by its inbound; one own-words title's texts made one moves
;;;;           :term-drift by one; a planted definition of err-XTDC0016 moves
;;;;           :undefined's codes by one.
;;;;   ROWS    B2 (check 1): every hand row of data/spec-geometry.sexp — each
;;;;           anchor's quote found by its hash at its XPath in the copy with
;;;;           its digest, and placed in its section by spec-queries' :find
;;;;           (SG:ANCHOR-PROBLEMS, spec-links' mechanism), the failure naming
;;;;           the row; and the row's shape: an occludes row whose lens stops
;;;;           at a union, a mask or a repair carries no depth (no axis, no tie
;;;;           rule, no look-through). Then internal record of 2026-12-07 S2's tally of the lens
;;;;           (9 / 2 / 7), reproduced by the rows.
;;;;   ROW ARMS B2 (check 5): a quote moved by one word fails its row by name;
;;;;           a union given an axis fails its shape by name.
;;;;   TIES    internal record of 2026-12-07 finding 3, gate cells since internal record of 2026-12-07 (item 9): for each
;;;;           row whose :tie names an error code, two declarations of one name
;;;;           at one import precedence (TIE: the row's code) and the same two in
;;;;           an imported module under a nearer one (HIDDEN: no error where the
;;;;           row says :unless :a-nearer-layer-hides-both, else the code) — 18
;;;;           cells, the expectation read from data/spec-geometry.sexp when the
;;;;           label runs; the arm, one row's :tie code moved on a copy, fails
;;;;           that row's TIE cell alone, by name.
;;;;   SPARQL  the triples (SG:TRIPLES) read by the project's RDF reader and
;;;;           asked by its SPARQL evaluator count what the door counts (H4).
;;;;   LATER   check 2 (fills rows name a reference-level register row: B4)
;;;;           and check 3 (a family's qualifier columns match a member: B3)
;;;;           are places, reported as skips naming their plan step.
;;;;   REPORT  check 4: the read part's figures printed, not judged.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SPEC-GEOMETRY")
    (load (merge-pathnames "tools/spec-geometry.lisp"
                           (asdf:system-source-directory :cl-xml-vocabularies)))))

(defpackage #:spec-geometry-tests
  (:use #:cl)
  (:local-nicknames (#:sg #:spec-geometry) (#:sl #:spec-links))
  (:export #:check #:cells #:arms #:rows #:row-arms #:sparql-checks))

(in-package #:spec-geometry-tests)

(defparameter +s1-digests+
  '((:xdm-40 . "77947365348ff193") (:fn-40 . "f9e678460bfd9c1d")
    (:xpath-40 . "5ccc7db2eca68592") (:xquery-40 . "90d40ae650e7db97")
    (:xslt-40 . "3400bad273416152") (:ser-40 . "5ddb9540954403bf")
    (:xslt-streaming-40 . "1eae0f95a0fe01e4") (:xslt-30 . "3a053bd3ce491ff6")
    (:xpath-31 . "c3c6d5e89bf02f5a") (:xquery-31 . "99797a41766c6719")
    (:fn-31 . "f56b6f49a7b6af88"))
  "The copies internal record of 2026-12-07 S1 measured (at 41e895973; no copy under specs/ moved
   between it and 9421acca7, where internal record of 2026-12-07 pinned these): the digest each
   cell's figure holds at.")

(defparameter +s1-cells+
  '(("xslt-40 definitions" (:copy :xslt-40 :definitions) 222)
    ("xpath-40 definitions" (:copy :xpath-40 :definitions) 210)
    ("xpath-40 definitions not on a dt- id" (:copy :xpath-40 :not-dt) 22)
    ("xdm-40 definitions" (:copy :xdm-40 :definitions) 60)
    ("fn-40 definitions" (:copy :fn-40 :definitions) 55)
    ("xquery-40 definitions" (:copy :xquery-40 :definitions) 284)
    ("ser-40 definitions" (:copy :ser-40 :definitions) 48)
    ("xslt-streaming-40 definitions" (:copy :xslt-streaming-40 :definitions) 47)
    ("xslt-40 local termrefs" (:copy :xslt-40 :local-termrefs) 3976)
    ("xslt-40 dangling termrefs" (:copy :xslt-40 :dangling) 1)
    ("xpath-40 local termrefs" (:copy :xpath-40 :local-termrefs) 1562)
    ("xpath-40 dangling termrefs" (:copy :xpath-40 :dangling) 0)
    ("xslt-40 error-defining anchors" (:copy :xslt-40 :error-definitions) 240)
    ("xslt-40 span.error" (:copy :xslt-40 :span-error) 544)
    ("xslt-40 error references" (:copy :xslt-40 :error-references) 291)
    ("xslt-40 dangling error references" (:copy :xslt-40 :error-dangling) 4)
    ("xslt-40 sections" (:copy :xslt-40 :sections) 409)
    ("xpath-40 sections" (:copy :xpath-40 :sections) 247)
    ("xslt-40 links into the 4.0 copies" (:copy :xslt-40 :links) 886)
    ("xslt-40 links resolving (99.7%)" (:copy :xslt-40 :resolving) 883)
    ("xpath-40 links into the 4.0 copies" (:copy :xpath-40 :links) 377)
    ("xpath-40 links resolving (100%)" (:copy :xpath-40 :resolving) 377)
    ("titles in two or more 4.0 copies" (:terms :multi) 235)
    ("of them outside the XPath/XQuery pair" (:terms :beyond) 75)
    ("of the 75, text differs" (:terms :differ) 66)
    ("of the 75, verbatim" (:terms :verbatim) 9)
    ("of the differing, one only points at another" (:terms :by-reference) 20)
    ("own, different words (:term-drift)" (:terms :own-words) 55)
    ("one id, different text" (:terms :same-id) 54)
    ("titles defined twice inside one copy" (:terms :twice-in-one) 5)
    ("error codes referenced and defined nowhere (:undefined)" (:undefined-codes)
     ("XTDC0016" "XTDE0770" "XTTY0570")))
  "(NAME PATH EXPECTED): internal record of 2026-12-07 S1's figures (s1-read-part.txt), each a
   cell. PATH (:copy KEY FIGURE) is COPY-FIGURES' figure for KEY, held at
   KEY's S1 digest; (:terms FIGURE) DRIFT-FIGURES', held at the seven 4.0
   copies'; (:undefined-codes) the codes of :undefined, held at all eleven.")

(defun path-copies (path)
  "The copies a cell's PATH reads."
  (case (first path)
    (:copy (list (second path)))
    (:terms sg:*family-40*)
    (t (append sg:*family-40* sg:*family-31*))))

(defun moved-copies (keys)
  "Those of KEYS whose copy's digest is no longer the one S1 measured."
  (remove-if (lambda (k) (equal (sg:doc-digest (sg:read-of k)) (cdr (assoc k +s1-digests+))))
             keys))

(defun undefined-codes ()
  "The error codes :undefined names."
  (loop for u in (sg:undefined) when (eq (getf u :kind) :error-code) collect (getf u :code)))

(defun figure (path)
  "The door's figure at a cell's PATH."
  (ecase (first path)
    (:copy (getf (sg:copy-figures (second path)) (third path)))
    (:terms (getf (sg:drift-figures) (second path)))
    (:undefined-codes (undefined-codes))))

(defun cells ()
  "B1's cells, a (VERDICT MESSAGE) each: :PASS at S1's figure; :SKIP, a
   REPORT naming the moved copies and the figure now, where a copy the cell
   reads has moved since S1; :FAIL otherwise."
  (loop for (name path expected) in +s1-cells+
        collect (let ((got (figure path)) (moved (moved-copies (path-copies path))))
                  (cond ((equal got expected) (list :pass name))
                        (moved (list :skip (format nil "~A: REPORT — ~{~(~A~)~^, ~} moved since internal record of 2026-12-07 S1; now ~S (S1: ~S)"
                                                   name moved got expected)))
                        (t (list :fail (format nil "~A: ~S, where internal record of 2026-12-07 S1 measured ~S at the same copies"
                                               name got expected)))))))

(defun call-with-id (key id count thunk)
  "THUNK's value with KEY's read carrying ID COUNT times (NIL: not at all),
   the read restored after — one moved datum, the copy untouched."
  (let* ((ids (sg:doc-ids (sg:read-of key))) (old (gethash id ids)))
    (if count (setf (gethash id ids) count) (remhash id ids))
    (unwind-protect (funcall thunk)
      (if old (setf (gethash id ids) old) (remhash id ids)))))

(defun arm (name ok detail)
  (list (if ok :pass :fail) (format nil "arm: ~A — ~A~:[ (DID NOT MOVE AS PREDICTED)~;~]" name detail ok)))

(defun arm-dangling (&optional (key :xslt-40) (id "dt-static-error"))
  "Remove ID from KEY's read: the dangling local term references move by
   exactly ID's local uses (internal record of 2026-12-07 S1: 1 -> 288, its 287 uses)."
  (let* ((uses (getf (sg:uses key id :keys (list key)) :local))
         (before (getf (sg:copy-figures key) :dangling))
         (after (call-with-id key id nil (lambda () (getf (sg:copy-figures key) :dangling)))))
    (arm (format nil "~(~A~)'s ~A removed: dangling moves by its uses" key id)
         (and (plusp uses) (= (- after before) uses))
         (format nil "~D -> ~D, its uses ~D" before after uses))))

(defun arm-resolving (&optional (from :xslt-40) (to :xpath-40) (id "prod-xpath40-EQName"))
  "Remove ID from TO's read: FROM's links resolving into TO move by exactly
   FROM's links to ID (internal record of 2026-12-07 S1: 481 -> 455, its 26 inbound)."
  (flet ((resolving () (length (nth-value 1 (sg:resolving-links (sg:read-of from) (list to))))))
    (let* ((inbound (or (second (assoc from (getf (sg:uses to id :keys (list from)) :from))) 0))
           (before (resolving))
           (after (call-with-id to id nil #'resolving)))
      (arm (format nil "~(~A~)'s ~A removed: ~(~A~)'s resolving links move by its inbound" to id from)
           (and (plusp inbound) (= (- before after) inbound))
           (format nil "~D -> ~D, its inbound ~D" before after inbound)))))

(defun arm-drift (&optional (title "context position"))
  "Make every 4.0 definition of TITLE say what the first says: :term-drift
   loses exactly that title (55 -> 54)."
  (let* ((defs (loop for k in sg:*family-40*
                     append (remove title (sg:doc-definitions (sg:read-of k))
                                    :key (lambda (d) (string-downcase (getf d :title)))
                                    :test-not #'string=)))
         (saved (mapcar (lambda (d) (getf d :text)) defs))
         (before (length (sg:term-drift)))
         (after (unwind-protect
                     (progn (dolist (d defs) (setf (getf d :text) (first saved)))
                            (length (sg:term-drift)))
                  (loop for d in defs for s in saved do (setf (getf d :text) s)))))
    (arm (format nil "the 4.0 definitions of ~S made one text: :term-drift loses it" title)
         (and (> (length defs) 1) (= (- before after) 1))
         (format nil "~D -> ~D over its ~D definitions" before after (length defs)))))

(defun arm-undefined (&optional (key :xslt-40) (id "err-XTDC0016"))
  "Plant ID's definition in KEY's read: :undefined's codes lose exactly it
   (internal record of 2026-12-07 S1: 3 -> 2)."
  (let* ((before (undefined-codes))
         (after (call-with-id key id 1 #'undefined-codes)))
    (arm (format nil "~A planted in ~(~A~): :undefined loses it" id key)
         (equal (set-difference before after :test #'string=) (list (subseq id 4)))
         (format nil "~D -> ~D codes" (length before) (length after)))))

(defun arms ()
  "B1's arms (design §4 check 5), a (VERDICT MESSAGE) each."
  (list (arm-dangling) (arm-resolving) (arm-drift) (arm-undefined)))

(defun occludes-rows ()
  "data/spec-geometry.sexp's occludes rows (B2)."
  (remove :occludes (sg:geometry-rows) :key (lambda (r) (getf r :edge)) :test-not #'eq))

(defun rows ()
  "B2's rows (design §4 check 1 and the lens's shape), a (VERDICT MESSAGE)
   per hand row, named: :PASS when every anchor holds in its copy and the
   row's shape is its lens's; :FAIL with each problem (SG:GEOMETRY-PROBLEMS,
   which names the row and the anchor's role); then a cell for internal record of 2026-12-07 S2's
   tally of the lens (9 fit, 2 with a limit, 7 stop: 4 merge, 1 union, 1 mask,
   1 repair), which the rows must reproduce."
  (let ((rows (occludes-rows)))
    (append
     (loop for row in rows
           collect (let ((problems (sg:geometry-problems (list row))))
                     (if problems
                         (list :fail (format nil "row ~A~{~%      ~A~}" (sg:row-name row) problems))
                         (list :pass (format nil "row ~A: ~D anchor~:P held, its shape its lens's"
                                             (sg:row-name row) (length (getf row :anchors)))))))
     (let* ((lens (lambda (l) (count l rows :key (lambda (r) (getf r :lens)))))
            (stop (lambda (s) (count s rows :key (lambda (r) (getf r :stop)))))
            (got (list (length rows) (funcall lens :fits) (funcall lens :fits-with-limit) (funcall lens :stops)
                       (funcall stop :merge) (funcall stop :union) (funcall stop :mask) (funcall stop :repair))))
       (list (list (if (equal got '(18 9 2 7 4 1 1 1)) :pass :fail)
                   (format nil "the lens over the rows: ~{~D rows, ~D fit, ~D with a limit, ~D stop (~D merge, ~D union, ~D mask, ~D repair)~} (internal record of 2026-12-07 S2: 18, 9, 2, 7 (4, 1, 1, 1))"
                           got)))))))

(defun row-arms (&optional (moved "C11") (word "same") (by "identical") (stopped "C10"))
  "B2's arms (design §4 check 5), on copies of the rows, the file untouched:
   MOVED's first anchor's quote with its first WORD made BY fails, and every
   failure names the row; STOPPED (a union) given an :axis fails its shape,
   by name."
  (flet ((row (case) (copy-list (find case (occludes-rows) :key (lambda (r) (getf r :case)) :test #'string=)))
         (named-p (row problems)
           (and problems (every (lambda (p) (sg::prefix-p (sg:row-name row) p)) problems))))
    (let* ((r (row moved))
           (a (copy-list (first (getf r :anchors))))
           (quote (getf a :quote))
           (at (search word quote)))
      (setf (getf a :quote) (concatenate 'string (subseq quote 0 at) by (subseq quote (+ at (length word))))
            (getf r :anchors) (cons a (rest (getf r :anchors))))
      (let ((problems (sg:geometry-problems (list r)))
            (s (row stopped)))
        (setf (getf s :axis) '(:import-precedence))
        (let ((shape (sg:geometry-problems (list s))))
          (list (arm (format nil "~A's quote moved by one word (~S -> ~S): its row fails by name" moved word by)
                     (named-p r problems)
                     (format nil "~D problem~:P, the first: ~A" (length problems) (first problems)))
                (arm (format nil "~A, a union, given an :axis: its shape fails by name" stopped)
                     (named-p s shape)
                     (format nil "~D problem~:P, the first: ~A" (length shape) (first shape)))))))))

(defparameter +tie-kinds+
  ;; (CASE KIND DECL-A DECL-B NEARER USE): one declaration of a name per kind, twice with
  ;; DIFFERENT values (so a merge cannot pass silently), the nearer declaration that hides
  ;; both, and the reference that makes the name used. Fixtures only: every EXPECTATION is
  ;; the row's, read from data/spec-geometry.sexp when the cells run (TIE-EXPECTED).
  '(("C4" "global variable"
     "<xsl:variable name='v' select='1'/>" "<xsl:variable name='v' select='2'/>"
     "<xsl:variable name='v' select='3'/>" "<xsl:template match='/'><out><xsl:value-of select='$v'/></out></xsl:template>")
    ("C4" "named template"
     "<xsl:template name='n'>1</xsl:template>" "<xsl:template name='n'>2</xsl:template>"
     "<xsl:template name='n'>3</xsl:template>" "<xsl:template match='/'><out><xsl:call-template name='n'/></out></xsl:template>")
    ("C4" "function"
     "<xsl:function name='f:g'><xsl:sequence select='1'/></xsl:function>" "<xsl:function name='f:g'><xsl:sequence select='2'/></xsl:function>"
     "<xsl:function name='f:g'><xsl:sequence select='3'/></xsl:function>" "<xsl:template match='/'><out><xsl:value-of select='f:g()'/></out></xsl:template>")
    ("C4" "accumulator"
     "<xsl:accumulator name='acc' initial-value='1'><xsl:accumulator-rule match='r' select='$value'/></xsl:accumulator>"
     "<xsl:accumulator name='acc' initial-value='2'><xsl:accumulator-rule match='r' select='$value'/></xsl:accumulator>"
     "<xsl:accumulator name='acc' initial-value='3'><xsl:accumulator-rule match='r' select='$value'/></xsl:accumulator>"
     "<xsl:mode use-accumulators='acc'/><xsl:template match='/'><out><xsl:value-of select='accumulator-before(&quot;acc&quot;)'/></out></xsl:template>")
    ("C8" "xsl:output"
     "<xsl:output indent='yes'/>" "<xsl:output indent='no'/>"
     "<xsl:output indent='no'/>" "<xsl:template match='/'><out>x</out></xsl:template>")
    ("C9" "decimal format"
     "<xsl:decimal-format name='d' decimal-separator=','  grouping-separator='.'/>" "<xsl:decimal-format name='d' decimal-separator='.' grouping-separator=','/>"
     "<xsl:decimal-format name='d' decimal-separator='.' grouping-separator=','/>" "<xsl:template match='/'><out><xsl:value-of select='format-number(1, &quot;0.0&quot;, &quot;d&quot;)'/></out></xsl:template>")
    ("C11" "namespace alias"
     "<xsl:namespace-alias stylesheet-prefix='a' result-prefix='f'/>" "<xsl:namespace-alias stylesheet-prefix='a' result-prefix='xs'/>"
     "<xsl:namespace-alias stylesheet-prefix='a' result-prefix='f'/>" "<xsl:template match='/'><a:out/></xsl:template>")
    ("C12" "whitespace stripping"
     "<xsl:strip-space elements='r'/>" "<xsl:preserve-space elements='r'/>"
     "<xsl:strip-space elements='r'/>" "<xsl:template match='/'><out>x</out></xsl:template>")
    ("C18" "mode"
     "<xsl:mode name='m' on-no-match='shallow-copy'/>" "<xsl:mode name='m' on-no-match='deep-skip'/>"
     "<xsl:mode name='m' on-no-match='shallow-copy'/>" "<xsl:template match='/'><out><xsl:apply-templates mode='m'/></out></xsl:template>"))
  "internal record of 2026-12-07 finding 3's tie fixtures (internal record of 2026-12-07/
   cell-tie-rules.lisp), gate cells since internal record of 2026-12-07 (item 9).")

(defun tie-run (dir main &optional imported)
  "MAIN (with IMPORTED as imported.xsl beside it) run over <r/> by the engine: \"OK …\" or
   \"ERROR CODE\". Files under DIR, for xsl:import to resolve."
  (flet ((put (name text)
           (let ((p (merge-pathnames name dir)))
             (with-open-file (s p :direction :output :if-exists :supersede :external-format :utf-8)
               (write-string text s))
             p))
         (sym (name package) (find-symbol name package)))
    (when imported (put "imported.xsl" imported))
    (let ((main-path (put "main.xsl" main))
          (parse (sym "PARSE-XML" "CL-XML-VOCABULARIES/DOM")))
      (progv (list (sym "*TRUST-EXTERNAL*" "CL-XML-VOCABULARIES/DOM")) (list t)
        (handler-case
            (let ((out (funcall (sym "TRANSFORM-TO-STRING" "CL-XML-VOCABULARIES/XSLT")
                                (funcall parse main-path) (funcall parse "<r/>")
                                :base-uri (cl-xml-vocabularies/fn::path-to-file-uri (namestring main-path)))))
              (format nil "OK ~S" (string-trim '(#\Space #\Newline) (subseq out (let ((p (search "?>" out))) (if p (+ p 2) 0))))))
          (error (e)
            (let* ((text (princ-to-string e))
                   (code (uiop:symbol-call "CL-PPCRE" "SCAN-TO-STRINGS" "[A-Z]{4}[0-9]{4}" text)))
              (format nil "ERROR ~A" (or code (subseq text 0 (min 80 (length text))))))))))))

(defun tie-answers ()
  "The engine's answer to each +TIE-KINDS+ fixture, (CASE KIND TIE HIDDEN): TIE the two
   declarations at one import precedence, HIDDEN the same two in an imported module under a
   nearer declaration of the name. Computed once per call, in a fresh scratch directory
   removed after."
  (let ((dir (uiop:ensure-directory-pathname
              (merge-pathnames (format nil "spec-geometry-ties-~36R/" (random (expt 36 8) (make-random-state t)))
                               (uiop:temporary-directory))))
        (head "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform' xmlns:f='urn:f' xmlns:a='urn:a' xmlns:xs='http://www.w3.org/2001/XMLSchema' exclude-result-prefixes='#all'>"))
    (ensure-directories-exist dir)
    (unwind-protect
         (loop for (row-case kind a b nearer use) in +tie-kinds+
               collect (list row-case kind
                             (tie-run dir (format nil "~A~A~A~A</xsl:stylesheet>" head a b use))
                             (tie-run dir (format nil "~A<xsl:import href='imported.xsl'/>~A~A</xsl:stylesheet>" head nearer use)
                                      (format nil "~A~A~A</xsl:stylesheet>" head a b))))
      (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))

(defun tie-expected (rows row-case kind)
  "What ROW-CASE's row among ROWS says of KIND: (values TIE-CODE HIDDEN), TIE-CODE the error two
   declarations at one import precedence raise (a row naming several codes gives KIND the one
   at its place among the row's components written in words, not as xsl: elements), HIDDEN
   :NO-ERROR where the row says :unless :a-nearer-layer-hides-both, else TIE-CODE (a row with
   no escape clause raises it in the hidden case too: the letter, internal record of 2026-12-07 finding 3's C12)."
  (let* ((row (find row-case rows :key (lambda (r) (getf r :case)) :test #'equal))
         (tie (getf row :tie))
         (codes (or (getf tie :codes) (and (getf tie :code) (list (getf tie :code)))))
         (worded (remove-if (lambda (c) (eql 0 (search "xsl:" c))) (getf row :components)))
         (code (if (rest codes) (nth (position kind worded :test #'equal) codes) (first codes))))
    (values code (if (eq (getf tie :unless) :a-nearer-layer-hides-both) :no-error code))))

(defun tie-cells (answers &optional (rows (sg:geometry-rows)))
  "internal record of 2026-12-07 finding 3's 18 cells, GENERATED FROM THE GEOMETRY (internal record of 2026-12-07 item 9), a
   (VERDICT MESSAGE) each, named TIE or HIDDEN and the row: ANSWERS (TIE-ANSWERS) judged
   against ROWS (data/spec-geometry.sexp, read when the label runs) by TIE-EXPECTED. A row
   whose :tie moves fails its cell by name; so does an engine resolver that drifts from the
   family (the nine per-kind resolvers, CHECK-*-CONFLICTS and the rest)."
  (loop for (row-case kind tie hidden) in answers
        nconc (multiple-value-bind (code hidden-want) (tie-expected rows row-case kind)
                (flet ((judge (what want got)
                         (let ((ok (if (eq want :no-error)
                                       (eql 0 (search "OK" got))
                                       (and want (string= got (format nil "ERROR ~A" want))))))
                           (list (if ok :pass :fail)
                                 (format nil "~A ~A ~A: ~A, the row's ~A"
                                         what row-case kind got (if (eq want :no-error) "no error" want))))))
                  (list (judge "TIE" code tie) (judge "HIDDEN" hidden-want hidden))))))

(defun tie-arm (answers &optional (row-case "C8") (code "XTSE9999"))
  "The tie cells' arm (design §4 check 5), on copies of the rows, the file untouched:
   ROW-CASE's :tie code made CODE fails ROW-CASE's TIE cell and no other, by name."
  (let* ((rows (mapcar (lambda (r)
                         (if (equal (getf r :case) row-case)
                             (let ((r (copy-list r)) (tie (copy-list (getf r :tie))))
                               (setf (getf tie :code) code (getf r :tie) tie)
                               r)
                             r))
                       (sg:geometry-rows)))
         (failed (remove :pass (tie-cells answers rows) :key #'first)))
    (arm (format nil "~A's :tie code made ~A: its TIE cell, and only it, fails by name" row-case code)
         (and (= (length failed) 1)
              (eql 0 (search (format nil "TIE ~A " row-case) (second (first failed)))))
         (format nil "~D cell~:P failed~@[, the first: ~A~]" (length failed) (second (first failed))))))

(defun door-count (key wording)
  "KEY's terms whose WORDING (SG::WORDING over the 4.0 titles) is WORDING,
   counted by the door: distinct ids."
  (let ((ids '()))
    (maphash (lambda (title defs)
               (declare (ignore title))
               (dolist (d defs)
                 (when (and (eq (getf d :key) key) (eq (sg::wording d defs) wording))
                   (pushnew (getf d :id) ids :test #'string=))))
             (sg::title-table sg:*family-40*))
    (length ids)))

(defun graph-count (key wording &optional turtle)
  "KEY's terms whose :wording is WORDING, counted by the project's SPARQL over
   the door's triples (or TURTLE): an integer, NIL when no count comes back."
  (let* ((answer (sg:sparql (format nil "PREFIX : <https://afluentlife.com/cl-xml-vocabularies/ontology/>
SELECT (COUNT(DISTINCT ?t) AS ?n) WHERE { ?t a :SpecTerm ; :inSpec ~A ; :wording \"~(~A~)\" }"
                                    (sl::call "SPEC-KEY-TO-IRI" "CL-XML-VOCABULARIES/SPEC-COHESION" key)
                                    wording)
                            :turtle turtle))
         ;; the binding is an RDF literal (cl-xml-vocabularies/rdf LITERAL)
         (v (cdr (assoc "n" (first answer) :test #'string=))))
    (and v (parse-integer (sl::call "LITERAL-LEXICAL-FORM" "CL-XML-VOCABULARIES/RDF" v) :junk-allowed t))))

(defun sparql-checks (&optional (key :xslt-40) (wording :own-words))
  "H4, a cell and its arm: KEY's terms worded WORDING, counted by SPARQL over
   the triples and by the door, are equal; and with one such term's line
   taken out of the triples, the SPARQL count moves by exactly one — the
   graph, not the door, is what was asked."
  (let* ((door (door-count key wording))
         (text (sg:triples))
         (needle (format nil "a :SpecTerm ; rdfs:label"))
         (mark (format nil ":wording \"~(~A~)\"" wording))
         (prefix (format nil "<spec:~(~A~)#" key))
         (line (loop for start = 0 then (1+ end)
                     for end = (position #\Newline text :start start)
                     while end
                     do (let ((l (subseq text start end)))
                          (when (and (sg::prefix-p prefix l) (search needle l) (search mark l))
                            (return (cons start (1+ end)))))))
         (graph (graph-count key wording))
         (moved (and line (graph-count key wording (concatenate 'string (subseq text 0 (car line))
                                                                (subseq text (cdr line)))))))
    (list (list (if (and graph (plusp door) (= graph door)) :pass :fail)
                (format nil "~(~A~) terms worded ~(~A~): SPARQL over the triples ~S, the door ~D" key wording graph door))
          (arm (format nil "one ~(~A~) ~(~A~) term's line taken out of the triples: the SPARQL count moves by one" key wording)
               (and graph moved (= (- graph moved) 1))
               (format nil "~S -> ~S" graph moved)))))

(defun later ()
  "The design's checks a later plan builds: a place each, reported as a skip
   naming its step (decision of 2026-12-07: B3, B4 later)."
  (list (list :skip "check 2 (each fills row names a reference-level register row): B4, a later plan — no fills rows yet")
        (list :skip "check 3 (each family's qualifier columns match a member): B3, a later plan — no families yet")))

(defun report-figures (stream)
  "Check 4: the read part's figures, printed, judged by nothing."
  (format stream "~&spec-geometry REPORT (design §4 check 4: reported, not ratcheted)~%")
  (dolist (k (append sg:*family-40* sg:*family-31*))
    (let ((f (sg:copy-figures k)))
      (format stream "  ~(~18A~) definitions ~4D (+~D other shapes)  termrefs ~5D dangling ~3D  error defs ~3D refs ~3D dangling ~D  links ~4D resolving ~4D  sections ~3D~%"
              k (getf f :definitions) (getf f :other-shapes) (getf f :local-termrefs) (getf f :dangling)
              (getf f :error-definitions) (getf f :error-references) (getf f :error-dangling)
              (getf f :links) (getf f :resolving) (getf f :sections))))
  (format stream "  terms ~S~%" (sg:drift-figures))
  (dolist (e (sg:edition-figures)) (format stream "  edition ~S~%" e))
  (format stream "  undefined codes ~{~A~^ ~}~%" (undefined-codes)))

(defun results ()
  "Every check's (VERDICT MESSAGE), in the order the header lists them."
  (let ((answers (tie-answers)))
    (append (cells) (arms) (rows) (row-arms) (tie-cells answers) (list (tie-arm answers))
            (sparql-checks) (later))))

(defun check (&key verbose (stream *standard-output*))
  "Run the label: (values PASS FAIL SKIP). A failure and a skip are printed
   with their message, a pass too when VERBOSE. A copy this tree lacks
   (SPEC-COPIES) skips the whole label by its name."
  (spec-copies:call-skipping-absent
   (lambda ()
     (sg:read-part)
     (report-figures stream)
     (let ((pass 0) (fail 0) (skip 0))
       (dolist (r (results))
         (ecase (first r)
           (:pass (incf pass) (when verbose (format stream "~&  pass ~A~%" (second r))))
           (:fail (incf fail) (format stream "~&  FAIL ~A~%" (second r)))
           (:skip (incf skip) (format stream "~&  skip ~A~%" (second r)))))
       (values pass fail skip)))
   (lambda (copy)
     (format stream "~&  skip spec-geometry: ~A~%" (spec-copies:absent-reason copy))
     (values 0 0 1))))
