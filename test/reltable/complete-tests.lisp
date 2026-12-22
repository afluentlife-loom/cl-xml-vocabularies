;;;; test/reltable/complete-tests.lisp — the COMPLETE reltable, made on demand
;;;; (tools/reltable-complete.lisp + .xsl), against oracles that are not the
;;;; transform:
;;;;
;;;;   STORED   nothing derived is: data/reltable.xml holds no citation row;
;;;;   PARITY   every file's citation row says what its citation document
;;;;            says, read here directly — the transform adds nothing, drops
;;;;            nothing, and counts mentions as the graph does;
;;;;   IDENTITY every site resolves through rev-uri (a nickname-written
;;;;            definition included: CANONICAL-POINTER), and every anchored
;;;;            section is one the spec's derived section table holds;
;;;;   COMMIT   citations: reads a file AT a commit (materialised), and the
;;;;            transform takes its table from that commit.

(defpackage #:reltable-complete-tests
  (:use #:cl)
  (:local-nicknames (#:rng #:cl-xml-vocabularies/relaxng)
                    (#:dom #:cl-xml-vocabularies/dom)
                    (#:xl #:cl-xml-vocabularies/xlink)
                    (#:sc #:cl-xml-vocabularies/spec-cohesion))
  (:export #:run))

(in-package #:reltable-complete-tests)

(defvar *pass* 0)
(defvar *fail* 0)

(defun check (label ok &optional detail)
  (if ok (incf *pass*) (incf *fail*))
  (format t "~&  ~:[x~;+~]  ~a~@[ — ~a~]~%" ok label (unless ok detail)))

(defun root () (namestring (asdf:system-source-directory :cl-xml-vocabularies)))

(defun parse (text) (dom:parse-xml (coerce (subseq text (search "<" text :start2 (or (search "?>" text) 0))) '(simple-array character (*)))))

(defun xpath (expr node)
  "EXPR over NODE, `xlink:' standing for the XLink namespace; a singleton
   unwrapped, a sequence a list; an error is the check's answer."
  (handler-case
      (cl-xml-vocabularies/eval:evaluate-xpath
       (with-output-to-string (o)
         (loop with i = 0 while (< i (length expr))
               do (if (and (<= (+ i 6) (length expr)) (string= "xlink:" expr :start2 i :end2 (+ i 6)))
                      (progn (write-string "Q{http://www.w3.org/1999/xlink}" o) (incf i 6))
                      (progn (write-char (char expr i) o) (incf i)))))
       :environment (cl-xml-vocabularies/eval:make-environment :context-item node))
    (error (e) (list :error (princ-to-string e)))))

(defun strings (v) (mapcar #'princ-to-string (if (listp v) v (list v))))

(defun document-element (doc) (find :element (dom:child-nodes doc) :key #'dom:node-type))

(defun triples-of-row (row)
  "(\"site-href spec-key ref\" …) a citations ROW asserts, one per arc, with
   its mentions: ((TRIPLE . MENTIONS) …), sorted."
  (sort (loop for arc in (strings (xpath "*:arc ! concat(@xlink:from, ' ', @xlink:to, ' ', @mentions)" row))
              collect (destructuring-bind (from to mentions) (uiop:split-string arc :separator " ")
                        ;; a scope is its ROLE and its href: a ;;; section
                        ;; starting at a definition shares that definition's
                        ;; pointer and is still another scope
                        (cons (format nil "~a ~a ~a ~a"
                                      (first (strings (xpath (format nil "substring-after(*:site[@xlink:label='~a']/@xlink:role, 'reltable:')" from) row)))
                                      (first (strings (xpath (format nil "string(*:site[@xlink:label='~a']/@xlink:href)" from) row)))
                                      (first (strings (xpath (format nil "string(*:section[@xlink:label='~a']/@xlink:href)" to) row)))
                                      (first (strings (xpath (format nil "string(*:section[@xlink:label='~a']/@xlink:title)" to) row))))
                              (parse-integer mentions))))
        #'string< :key #'car))

(defun doc-slug (document section)
  "The slug of DOCUMENT's heading numbered as SECTION (`§2'), or NIL — read
   from the markdown here, line by line, with derived-tables' own heading
   reader and slug rule: the oracle is independent of the TRANSFORM's path
   (doc-sections:, the skeleton, the XPath match), not of the slug rule,
   which is derived-tables' to keep."
  (let ((path (merge-pathnames document (root)))
        (number (string-left-trim (list (code-char #x00A7) #\Space) section))
        (fenced nil))
    (when (and (probe-file path) (search ".md" document :from-end t))
      (with-open-file (s path :external-format :utf-8)
        (loop for line = (read-line s nil nil)
              while line
              do (if (and (>= (length line) 3) (string= "```" (subseq line 0 3)))
                     (setf fenced (not fenced))
                     (unless fenced
                       (multiple-value-bind (level n title) (uiop:symbol-call :derived-tables :markdown-heading line)
                         (declare (ignore level))
                         (when (and n (string= n number))
                           (return (uiop:symbol-call :derived-tables :github-heading-slug
                                                     (format nil "~a ~a" n title))))))))))))

(defun triples-of-document (file text)
  "The same triples, from FILE's citation document TEXT read directly: each
   citing scope × its cites that name a spec, grouped by (spec, ref). An
   unreadable document is (:ERROR …): this file's check fails, not the run."
  (handler-case
      (let* ((doc (parse text))
             (sections (make-hash-table :test 'equal))
             (table (make-hash-table :test 'equal))
             (scopes (xpath "/*/(*:file-scope | *:site | *:section)[*:cite[@spec or (@kind = 'doc-section' and @document) or (@kind = 'spec-section' and not(@spec) and @attribution = 'none')]]" doc)))
        (loop for (key . rows) in sc::*derived-section-titles*
              do (loop for (number anchor) in rows
                       do (setf (gethash (format nil "~(~a~) §~a" key number) sections) anchor
                                (gethash (format nil "~(~a~) #~a" key anchor) sections) anchor)))
        (when (and (consp scopes) (eq (first scopes) :error)) (error "~a" (second scopes)))
        (dolist (scope (if (listp scopes) scopes (list scopes)))
          (let* ((file-scope (eq (xpath "exists(self::*:file-scope)" scope) :true))
                 (role (cond (file-scope "source-file")
                             ((eq (xpath "exists(self::*:section)" scope) :true) "file-section")
                             (t "definition")))
                 (pointer (first (strings (xpath "string((@pointer, @first)[1])" scope))))
                 (href (format nil "~a ~a" role (iri (if file-scope file (format nil "~a#~a" file pointer))))))
            (dolist (c (strings (xpath "*:cite[@spec] ! concat(@spec, ' ', @ref)" scope)))
              (let* ((sp (position #\Space c)) (spec (subseq c 0 sp)) (ref (subseq c (1+ sp)))
                     (anchor (gethash (format nil "~a ~a" spec ref) sections)))
                (incf (gethash (format nil "~a ~a ~a" href (iri (format nil "spec:~a~@[#~a~]" spec anchor)) ref) table 0))))
            ;; UNATTRIBUTED spec sections: a resource, no href, titled by the ref
            (dolist (ref (strings (xpath "*:cite[@kind = 'spec-section' and not(@spec) and @attribution = 'none'] ! string(@ref)" scope)))
              (incf (gethash (format nil "~a  ~a" href ref) table 0)))
            ;; DOCUMENT sections: tracked ⇒ the file, #the slug of the heading
            ;; numbered as cited (none ⇒ the bare file); untracked ⇒ a
            ;; resource, no href — read here from the markdown directly
            (dolist (c (strings (xpath "*:cite[@kind = 'doc-section' and @document and not(@spec)] ! concat(@document, ' ', @section)" scope)))
              (let* ((sp (position #\Space c)) (document (subseq c 0 sp)) (section (subseq c (1+ sp))))
                (incf (gethash (format nil "~a ~a ~a" href
                                       (if (probe-file (merge-pathnames document (root)))
                                           (iri (format nil "~a~@[#~a~]" document (doc-slug document section)))
                                           "")
                                       section)
                               table 0))))))
        (sort (loop for k being the hash-keys of table using (hash-value v) collect (cons k v)) #'string< :key #'car))
    (error (e) (list :error (princ-to-string e)))))

(defun iri (s)
  "As the declared table writes an href — the IRI module's rule, restated
   here so the oracle is not the code it checks: space and controls, DEL,
   % < > \" { } | \\ ^ ` [ ] percent-encoded; non-ASCII KEPT (an IRI). Until
   2026-10-04 the transform followed fn:iri-to-uri, which encodes non-ASCII,
   and this oracle restated that."
  (with-output-to-string (o)
    (loop for c across s
          do (if (or (char<= c #\Space) (= (char-code c) 127) (find c "%<>\"{}|\\^`[]"))
                 (format o "%~2,'0X" (char-code c))
                 (write-char c o)))))

(defun literate-checks (doc declared)
  "The literate rows of the complete table DOC, against the TANGLER's own
   reading (literate:tangle-records — a code block's id is its data-for)
   and rev-uri, which must resolve every block (an XML node, holding the
   code whose data-for its arc names) and every definition."
  (format t "~&--- literate links (N6), on demand ---~%")
  (let* ((root (root))
         (managed (mapcar (lambda (f) (enough-namestring f root))
                          (uiop:symbol-call :literate :managed-files)))
         ;; managed-files' own answer, NOT intersected with the .asd's
         ;; components: managed-ness is a tree convention, and the one
         ;; managed file is named by no system (a first cut of this check
         ;; intersected, and agreed with the transform on NIL — a uniform
         ;; answer both sides shared)
         (expected-files (sort (copy-list managed) #'string<))
         (rows (sort (strings (xpath "/*/*:literate/@file ! string(.)" doc)) #'string<)))
    (check "data/reltable.xml stores no literate row"
           (eql 0 (xpath "count(//*:literate)" declared)))
    (check "one literate row per managed file (a .lisp with a sibling .xhtml, as literate:managed-files finds them)"
           (and expected-files (equal rows expected-files)) (format nil "rows ~s managed ~s" rows expected-files))
    (dolist (f rows)
      (let* ((row (let ((r (xpath (format nil "/*/*:literate[@file = '~a']" f) doc))) (if (listp r) (first r) r)))
             (source (first (strings (xpath "string(@source)" row))))
             (tangled (sort (remove-if-not (lambda (id) (position #\# id))
                                           (mapcar #'car (uiop:symbol-call :literate :tangle-records
                                                                           (uiop:read-file-string (merge-pathnames source root)))))
                            #'string<))
             (definitions (sort (mapcar #'rev-uri::%percent-decode
                                        (strings (xpath "*:definition/@xlink:href ! string(.)" row)))
                                #'string<))
             (pairs (loop for arc in (strings (xpath "*:arc ! concat(@xlink:from, ' ', @xlink:to)" row))
                          collect (destructuring-bind (b d) (uiop:split-string arc :separator " ")
                                    (cons (first (strings (xpath (format nil "string(*:block[@xlink:label='~a']/@xlink:href)" b) row)))
                                          (rev-uri::%percent-decode
                                           (first (strings (xpath (format nil "string(*:definition[@xlink:label='~a']/@xlink:href)" d) row)))))))))
        (check (format nil "~a: its definitions are exactly the blocks the tangler reads" f)
               (equal definitions tangled) (format nil "row ~d tangler ~d" (length definitions) (length tangled)))
        (check (format nil "~a: every arc runs block → definition, one per block" f)
               (and (= (length pairs) (length tangled))
                    (eql 0 (xpath "count(*:arc[not(starts-with(@xlink:from, 'b') and starts-with(@xlink:to, 'd'))])" row))))
        (let ((bad (loop for (block . definition) in pairs
                         for node = (ignore-errors (rev-uri:resolve (format nil "rev:cl-xml-vocabularies@WORKTREE/~a" block)))
                         for text = (ignore-errors (rev-uri:resolve (format nil "rev:cl-xml-vocabularies@WORKTREE/~a" definition)))
                         unless (and node (not (stringp node)) (stringp text)
                                     (equal (first (strings (xpath "string((descendant-or-self::*[@data-for])[1]/@data-for)" node)))
                                            definition))
                           collect block)))
          (check (format nil "~a: every block resolves to the code that declares its arc's definition, which resolves too" f)
                 (null bad) (format nil "~d, first ~a" (length bad) (first bad))))
        ;; the NAIVE form: a named definition's block is F.xhtml#<typed id>,
        ;; the typed id being rev-uri:encode-pointer of the definition's
        ;; pointer (typed xml:id, cdaf2f29); an ordinal keeps the xpointer
        (let ((wrong (loop for (block . definition) in pairs
                           for pointer = (subseq definition (1+ (position #\# definition)))
                           for ordinal = (and (> (length pointer) 6) (string= "form(" pointer :end2 5)
                                              (every #'digit-char-p (subseq pointer 5 (1- (length pointer)))))
                           unless (if ordinal
                                      (search "#xpointer(" block)
                                      (equal block (format nil "~a#~a" source (rev-uri:encode-pointer pointer))))
                             collect block)))
          (check (format nil "~a: a named block is addressed by the naive #<typed id>, an ordinal by xpointer" f)
                 (and (null wrong) pairs) (format nil "~d, first ~a" (length wrong) (first wrong))))))))

(defun capability-status-checks (doc root)
  "Derived capability status (narrative capabilities-2026-10): the XSLT
   derivation against a Lisp restatement of the rule over data/capabilities.xml,
   through CONFORMANCE-COUNTS and EVIDENCE-VALUE called directly (not the
   conformance: scheme); synthetic cells for the read and the count; and the
   live cells whose answer is known. The driver-parity oracle (text read ≡
   loaded value; scopes name real sets) is the capability-conformance suite."
  (format t "~&--- capabilities: derived status ---~%")
  (let* ((declared (parse (uiop:read-file-string (merge-pathnames "data/capabilities.xml" root))))
         (specs (strings (xpath "/*/*:capability[not(@status)]/@spec ! string(.)" declared)))
         (wrong '()))
    (dolist (s specs)
      (let* ((ev (xpath (format nil "/*/*:capability[@spec = '~a']/*:evidence" s) declared))
             (ev (if (listp ev) ev (list ev)))
             (reads (loop for e in ev
                          for kind = (xpath "string(@kind)" e)
                          collect (if (string= kind "clean-suite")
                                      (list nil 0)
                                      (multiple-value-bind (rows state)
                                          (reltable-complete::evidence-value
                                           (format nil "rev:cl-xml-vocabularies@WORKTREE/~a" (xpath "string(@href)" e)))
                                        (if state
                                            (list state nil)
                                            (list nil (nth-value 1 (reltable-complete::conformance-counts
                                                                    rows (remove "" (uiop:split-string (xpath "string(@scope)" e) :separator " ")
                                                                                 :test #'string=)))))))))
             (want (cond ((or (null ev) (some #'first reads)) "undeclared")
                         ((every (lambda (r) (eql 0 (second r))) reads) "implements")
                         (t "partial")))
             (got (xpath (format nil "string(/*/*:capability[@spec = '~a']/@status)" s) doc))
             (booked (strings (xpath (format nil "/*/*:capability[@spec = '~a']/*:evidence/string(@booked)" s) doc))))
        (unless (and (equal want got)
                     (equal booked (mapcar (lambda (r) (if (second r) (princ-to-string (second r)) "")) reads)))
          (push (list s want got booked) wrong))))
    (check "every implementation row's derived status and per-evidence booked count follow the rule, restated in Lisp"
           (and specs (null wrong)) (format nil "~d rows; wrong ~s" (length specs) wrong))
    (check "derived rows say so (derived=\"true\"); implements alone carries coverage=\"suite\""
           (and (eql (xpath "count(/*/*:capability[not(@derived)][not(@status = ('planned','considered','declined'))])" doc) 0)
                (eql (xpath "count(/*/*:capability[@coverage][not(@status = 'implements')])" doc) 0)
                (eql (xpath "count(/*/*:capability[@status = 'implements'][not(@coverage = 'suite')])" doc) 0)))
    (check "intent rows pass through unchanged: okf-02 considered, xpath-40 planned, no derived attribute"
           (and (equal (xpath "string(/*/*:capability[@spec='okf-02']/@status)" doc) "considered")
                (equal (xpath "string(/*/*:capability[@spec='xpath-40']/@status)" doc) "planned")
                (eql 0 (xpath "count(/*/*:capability[@spec=('okf-02','xpath-40')][@derived])" doc))))
    ;; the known answers: books > 0, books nothing, has no evidence
    (check "xslt-30 derives partial: its ceilings book failures"
           (and (equal (xpath "string(/*/*:capability[@spec='xslt-30']/@status)" doc) "partial")
                (plusp (xpath "sum(/*/*:capability[@spec='xslt-30']/*:evidence/@booked)" doc))))
    (check "relaxng derives implements, coverage=suite: a clean suite"
           (equal (xpath "string(/*/*:capability[@spec='relaxng']/@coverage)" doc) "suite"))
    (check "xinclude-10 derives undeclared: it names a system and no evidence"
           (equal (xpath "string(/*/*:capability[@spec='xinclude-10']/@status)" doc) "undeclared")))
  ;; the derive TEMPLATE on rows no live entry has: evidence that is not a
  ;; literal (*placeholder-hole* is (list :hole) — computed) must make the
  ;; row undeclared even beside a clean suite; a clean suite alone implements
  (let* ((x "urn:cl-xml-vocabularies:reltable")
         (rows (format nil "<t xmlns=\"~a\" xmlns:xlink=\"http://www.w3.org/1999/xlink\"><capability xlink:type=\"extended\" spec=\"p1\" assessed=\"2026-10-04\"><evidence xlink:type=\"locator\" xlink:href=\"src/eval/eval.lisp#variable(cl-xml-vocabularies/eval::*placeholder-hole*)\" xlink:label=\"evidence\" xlink:role=\"r\" kind=\"expected-failures\"/><evidence xlink:type=\"locator\" xlink:href=\"test/relaxng/driver.lisp\" xlink:label=\"evidence\" xlink:role=\"r\" kind=\"clean-suite\"/></capability><capability xlink:type=\"extended\" spec=\"p2\" assessed=\"2026-10-04\"><evidence xlink:type=\"locator\" xlink:href=\"test/relaxng/driver.lisp\" xlink:label=\"evidence\" xlink:role=\"r\" kind=\"clean-suite\"/></capability></t>" x))
         (xsl (format nil "<xsl:stylesheet version=\"3.0\" xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\" xmlns:r=\"~a\"><xsl:import href=\"~a\"/><xsl:template match=\"/\"><out><xsl:apply-templates select=\"/r:t/r:capability\" mode=\"derive\"><xsl:with-param name=\"base\" select=\"'rev:cl-xml-vocabularies@WORKTREE/'\" tunnel=\"yes\"/></xsl:apply-templates></out></xsl:template></xsl:stylesheet>"
                      x (cl-xml-vocabularies/fn::path-to-file-uri (namestring reltable-complete::*stylesheet*))))
         (out (handler-case (parse (funcall (find-symbol "TRANSFORM-STRING" "CL-XML-VOCABULARIES/XSLT") xsl rows))
                (error (e) (check "derive probe: the stylesheet runs" nil (princ-to-string e)) nil))))
    (when out
      (check "evidence that is not a literal (computed) makes the row undeclared, beside a clean suite; its state says computed"
             (and (equal (xpath "string(//*:capability[@spec='p1']/@status)" out) "undeclared")
                  (equal (xpath "string(//*:capability[@spec='p1']/*:evidence[1]/@state)" out) "computed"))
             (xpath "string(//*:capability[@spec='p1']/@status)" out))
      (check "a clean suite alone derives implements, coverage=suite"
             (and (equal (xpath "string(//*:capability[@spec='p2']/@status)" out) "implements")
                  (equal (xpath "string(//*:capability[@spec='p2']/@coverage)" out) "suite")))))
  ;; synthetic: the read
  (flet ((ev (text) (multiple-value-list (reltable-complete::evidence-value-of-text text))))
    (check "a quoted literal is read: its rows, no state"
           (equal (ev "(defparameter *x* '((\"a\" . 1) (\"b\" . 0)) \"doc\")") '((("a" . 1) ("b" . 0)) nil)))
    (check "a COMPUTED value is :computed, nothing counted from its shape"
           (equal (ev "(defparameter *x* (append '(1) '(2)))") '(nil :computed)))
    (check "an UNREADABLE value (#. with *read-eval* off; a missing package) is :unreadable"
           (and (equal (ev "(defparameter *x* '#.(list 1))") '(nil :unreadable))
                (equal (ev "(defparameter *x* '(no-such-package-zz::y))") '(nil :unreadable)))))
  ;; synthetic: the count
  (flet ((cc (rows scope) (multiple-value-list (reltable-complete::conformance-counts rows scope))))
    (check "ceilings alist: booked is the sum of the cdrs"
           (equal (cc '(("a" . 2) ("b" . 0) ("c" . 5)) nil) '(3 7)))
    (check "a list of rows: booked is the row count"
           (equal (cc '(("fn/abs.xml" "t1") ("prod/x.xml" "t2")) nil) '(2 2)))
    (check "scope filters by key prefix; a scope matching no row is clean (0, 0)"
           (and (equal (cc '(("fn/abs.xml" "t1") ("prod/x.xml" "t2")) '("prod/")) '(1 1))
                (equal (cc '(("fn/abs.xml" "t1")) '("prod/")) '(0 0))))
    (check "a string row's key is the row itself (unsupported features)"
           (equal (cc '("namespace-axis" "staticTyping") '("static")) '(1 1)))))

(defun run ()
  "(values PASS FAIL)."
  (setf *pass* 0 *fail* 0)
  ;; the oracle reads the tree a file at a time, as the transform does: the
  ;; same request-scoped memo (REV-URI::*MEMOISE-WORKTREE*)
  (let* ((rev-uri::*memoise-worktree* t)
         (rev-uri::*package-index-memo* (make-hash-table :test 'equal))
         (rev-uri::*reltable-memo* (make-hash-table :test 'equal))
         (root (root))
         ;; a transform that fails is ONE failed check, not the suite's end
         (text (handler-case (reltable-complete:complete)
                 (error (e)
                   (check "the complete table is built at all" nil (princ-to-string e))
                   (format t "~&  reltable-complete: ~d pass, ~d fail~%" *pass* *fail*)
                   (return-from run (values *pass* *fail*)))))
         (doc (parse text))
         (top (document-element doc))
         (declared (parse (uiop:read-file-string (merge-pathnames "data/reltable.xml" root)))))
    (format t "~&--- the complete reltable, on demand ---~%")
    (check "data/reltable.xml stores no derived row: no citations element"
           (eql 0 (xpath "count(//*:citations)" declared)))
    (check "the complete table carries every declared row, unchanged in number"
           (and (eql (xpath "count(/*/*[not(self::*:citations or self::*:literate)])" doc) (xpath "count(/*/*)" declared))
                (string= (first (strings (xpath "string(/*/@complete)" doc))) "true")))
    (let ((grammar (rng::compile-compact (uiop:read-file-string (merge-pathnames "tools/reltable/reltable.rnc" root)))))
      (check "valid against reltable.rnc (the complete form)" (rng:validate grammar top)))
    (let ((v (xl:xlink-violations-in-tree top)))
      (check "no XLink 1.1 constraint violated" (null v)
             (format nil "~d, first ~a" (length v) (and v (xl:xlink-violation-message (first v))))))
    ;; PARITY, file by file, against the citation document read directly
    (let ((rows (strings (xpath "/*/*:citations/@file ! string(.)" doc)))
          (bad '()) (files 0) (mentions 0)
          ;; the SKIP: every component's document says skipped iff the
          ;; extractor's rule (SC::SKIP-DIRECTORY-P) skips it; and the
          ;; unattributed population, counted from the documents
          (skipped '()) (skip-wrong '()) (unattributed 0))
      (dolist (f (strings (xpath "distinct-values(/*/*:system/*:component[not(@state)]/@xlink:href/string())" doc)))
        (let* ((text (reltable-complete:citations-document (format nil "rev:cl-xml-vocabularies@WORKTREE/~a" f)))
               (cd (ignore-errors (parse text)))
               (marked (and cd (eq :true (xpath "exists(/*[@skipped = 'meta-tooling'])" cd))))
               (expected (triples-of-document f text))
               (row (xpath (format nil "/*/*:citations[@file = '~a']" f) doc)))
          (when marked (push f skipped))
          (unless (eq (and marked t) (and (sc::skip-directory-p f) t)) (push f skip-wrong))
          (when cd
            (incf unattributed
                  (xpath "count(/*/(*:file-scope | *:site | *:section)/*:cite[@kind = 'spec-section'][not(@spec)][@attribution = 'none'])" cd)))
          (when expected (incf files))
          (incf mentions (reduce #'+ expected :key #'cdr))
          ;; one row or none: a singleton may come back as a one-node list;
          ;; two rows for one file is itself a failure
          (unless (equal expected (cond ((null row) nil)
                                        ((not (listp row)) (triples-of-row row))
                                        ((and (= (length row) 1) (not (keywordp (first row)))) (triples-of-row (first row)))
                                        (t :duplicate-or-error)))
            (push f bad))))
      (check "every file's citation row is its citation document — no triple added, dropped or miscounted"
             (and (null bad) (= files (length rows)) (> files 100))
             (format nil "~d files, ~d rows; differ: ~{~a~^ ~}" files (length rows) (subseq bad 0 (min 5 (length bad)))))
      (check "mentions total = the citations that name a spec, across the tree"
             (= mentions (round (xpath "sum(/*/*:citations/*:arc/@mentions)" doc))))
      ;; THE SKIP (2026-10-04, the literate session's cite-extract): a file
      ;; the extractor skips SAYS so — skipped="meta-tooling" — and the
      ;; complete table renders no row for it. An empty document would be a
      ;; silent skip, indistinguishable from a file that cites nothing.
      (check "skip: a component's citation document is marked skipped iff the extractor's rule skips it"
             (null skip-wrong) (format nil "~d disagree, first ~a" (length skip-wrong) (first skip-wrong)))
      (check "… and the skipped set is not empty (the rule is exercised), and no skipped file has a row"
             (and skipped
                  (notany (lambda (f) (member f rows :test #'string=)) skipped))
             (format nil "~d skipped" (length skipped)))
      ;; the unattributed POPULATION, derived — not a constant: rendered
      ;; mentions equal the unattributed cites the documents hold (the
      ;; floor of 200 this replaced sat ~4 above the real count once the
      ;; skip removed the machinery's meta-mentions)
      (check "unattributed: rendered mentions = the documents' unattributed cites, and there are some"
             (let ((rendered (xpath "sum(for $r in /*/*:citations, $a in $r/*:arc return if ($r/*:section[@xlink:label = $a/@xlink:to][@state='unattributed']) then xs:integer($a/@mentions) else 0)" doc)))
               (and (plusp unattributed) (= rendered unattributed)))
             (format nil "~d in the documents" unattributed)))
    ;; IDENTITY
    ;; every site, by FIND-DEFINITION — RESOLVE's matcher, against the file's
    ;; scoped package index, one scan per file — and one site per file end to
    ;; end through RESOLVE (2327 resolves re-read and re-scan: 20 s)
    (let ((unresolved '()) (end-to-end '()) (seen (make-hash-table :test 'equal)))
      (dolist (href (strings (xpath "distinct-values(/*/*:citations/*:site/@xlink:href[contains(., '#')]/string())" doc)))
        (let* ((hash (position #\# href))
               (path (subseq href 0 hash))
               (pointer (rev-uri::%percent-decode (subseq href (1+ hash))))
               (open (position #\( pointer))
               (forms (or (gethash path seen)
                          (setf (gethash path seen)
                                (rev-uri::scan-definitions (rev-uri::file-text "cl-xml-vocabularies" :worktree path))))))
          (unless (ignore-errors
                   (let ((rev-uri::*package-index* (rev-uri::package-index "cl-xml-vocabularies" :worktree path)))
                     (rev-uri:find-definition forms (subseq pointer 0 open) (subseq pointer (1+ open) (1- (length pointer))))))
            (push href unresolved))
          (unless (gethash (list :resolved path) seen)
            (setf (gethash (list :resolved path) seen) t)
            ;; the href AS IS: rev-uri percent-decodes a fragment itself
            (unless (ignore-errors (stringp (rev-uri:resolve (format nil "rev:cl-xml-vocabularies@WORKTREE/~a" href))))
              (push href end-to-end)))))
      (check "every citing site is found by its pointer — nickname-written definitions by their full name"
             (null unresolved) (format nil "~d, first ~a" (length unresolved) (first unresolved)))
      (check "… and one site per file resolves end to end through rev-uri:resolve"
             (and (null end-to-end) (> (hash-table-count seen) 100))
             (format nil "~d, first ~a" (length end-to-end) (first end-to-end))))
    (check "fn:|dateTime|'s site is com.afluentlife.fn::|dateTime| (canonical), not fn::"
           (eql 1 (xpath "count(/*/*:citations[@file='src/fn/datetime.lisp']/*:site[ends-with(@xlink:href, 'function(com.afluentlife.fn::%7CdateTime%7C)')])" doc)))
    (let ((bad (loop for href in (strings (xpath "/*/*:citations/*:section[not(@state)][starts-with(@xlink:href, 'spec:')]/@xlink:href ! string(.)" doc))
                     for title in (strings (xpath "/*/*:citations/*:section[not(@state)][starts-with(@xlink:href, 'spec:')]/@xlink:title ! string(.)" doc))
                     for hash = (position #\# href)
                     for key = (and hash (> hash 5) (subseq href 5 hash))
                     for anchor = (and hash (rev-uri::%percent-decode (subseq href (1+ hash))))
                     for rows = (and key (cdr (assoc key sc::*derived-section-titles* :test #'string-equal)))
                     unless (find-if (lambda (r) (and (string= (second r) anchor)
                                                      (or (string= title (format nil "§~a" (first r)))
                                                          (string= title (format nil "#~a" anchor)))))
                                     rows)
                       collect href)))
      (check "every anchored section is the spec's own: its anchor and its number agree in the derived table"
             (null bad) (format nil "~d, first ~a" (length bad) (first bad))))
    (check "a section left unanchored says why: untracked (no document), unresolved (no such section) or unattributed (no spec named)"
           (eql 0 (xpath "count(/*/*:citations/*:section[not(contains(@xlink:href, '#'))][not(@state = ('untracked', 'unresolved', 'unattributed'))])" doc)))
    ;; DOCUMENT sections (2026-10-04) — the J4 cells the literate session
    ;; found: rows that did not exist because every citation was to a
    ;; project document, not a spec
    (check "doc-section: eqname.lisp has a row, citing docs/naming-substrate-spec.md §2 by its heading slug"
           (eql 1 (xpath "count(/*/*:citations[@file='src/vocab/eqname.lisp']/*:section[@xlink:href = 'docs/naming-substrate-spec.md#2-the-table'][@xlink:title = '§2'][ends-with(@xlink:role, 'doc-section')])" doc)))
    ;; (2026-10-17: re-pointed from placeholders.lisp, whose memory-doc
    ;; citation left the tree with the client material)
    (check "doc-section: a memory-dir document (design_clos_navigator.md) is an untracked RESOURCE, no href"
           (let ((row "/*/*:citations[@file='src/clos-navigator/methods.lisp']"))
             (and (plusp (xpath (format nil "count(~a/*:section[@xlink:type='resource'][@document='design_clos_navigator.md'][@state='untracked'])" row) doc))
                  (eql 0 (xpath (format nil "count(~a/*:section[@xlink:type='resource'][@xlink:href])" row) doc)))))
    (flet ((site-p (file name)
             (plusp (xpath (format nil "count(/*/*:citations[@file='~a']/*:site[contains(@xlink:href, '~a')])" file name) doc))))
      (check "doc-section: the J4 definitions that cite only documents are sites now"
             (every (lambda (fp) (site-p (first fp) (second fp)))
                    '(("src/vocab/eqname.lisp" "name-symbol") ("src/clos-navigator/methods.lisp" "attributes")
                      ("src/xslt/xslt.lisp" "invoke-template-scenario"))))
      ;; the control: a definition citing only a W3C TEST (kind test-id) is
      ;; still not a site — a different kind, not rendered; this goes red
      ;; the day test-id is, and is then a cell to flip, not a mystery
      (check "… and one citing only a test-id (xpath-stream streamability-note) is NOT — test-id is not rendered"
             (not (site-p "src/xpath-stream/xpath-stream.lisp" "streamability-note"))))
    (check "doc-section: every tracked document target with a fragment names a heading of that number"
           (let ((bad (loop for href in (strings (xpath "/*/*:citations/*:section[ends-with(@xlink:role, 'doc-section')][contains(@xlink:href, '#')]/@xlink:href ! string(.)" doc))
                            for title in (strings (xpath "/*/*:citations/*:section[ends-with(@xlink:role, 'doc-section')][contains(@xlink:href, '#')]/@xlink:title ! string(.)" doc))
                            for hash = (position #\# href)
                            unless (equal (rev-uri::%percent-decode (subseq href (1+ hash))) (doc-slug (rev-uri::%percent-decode (subseq href 0 hash)) title))
                              collect href)))
             (null bad))
           "")
    ;; UNATTRIBUTED spec sections (2026-10-04, census class A)
    (check "unattributed: engine-gaps.lisp has a row whose §11.1.4 is an unattributed RESOURCE, no href"
           (let ((row "/*/*:citations[@file='test/engine-gaps.lisp']"))
             (and (plusp (xpath (format nil "count(~a/*:section[@xlink:type='resource'][@state='unattributed'][@xlink:title='§11.1.4'])" row) doc))
                  (eql 0 (xpath "count(/*/*:citations/*:section[@state='unattributed'][@xlink:href])" doc)))))
    ;; the CONTROL: a file whose citations are all attributed renders no
    ;; unattributed target — the precondition read from its citation
    ;; document, not assumed (a vacuous control is no control)
    (let* ((f "src/fn/datetime.lisp")
           (cd (parse (reltable-complete:citations-document (format nil "rev:cl-xml-vocabularies@WORKTREE/~a" f))))
           (none-in-doc (xpath "count(//*:cite[@kind='spec-section'][not(@spec)][@attribution='none'])" cd))
           (attributed (xpath "count(//*:cite[@spec])" cd)))
      (check "unattributed: an all-attributed file (datetime.lisp) renders none"
             (and (eql none-in-doc 0) (plusp attributed)
                  (eql 0 (xpath (format nil "count(/*/*:citations[@file='~a']/*:section[@state='unattributed'])" f) doc)))
             (format nil "~a unattributed in its document, ~a attributed" none-in-doc attributed)))
    ;; r:href IS iri:encode, restated in XPath: the two compared on every
    ;; XML character below 384 (the C0 controls XML 1.0 admits: tab, LF, CR)
    ;; and a few beyond (— U+FFFD 𝄞), one per string
    (let* ((cps (append '(9 10 13) (loop for c from 32 below 384 collect c) '(#x2014 #xFFFD #x1D11E)))
           (xsl (format nil "<xsl:stylesheet version=\"3.0\" xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\" xmlns:r=\"urn:cl-xml-vocabularies:reltable\"><xsl:import href=\"~a\"/><xsl:template match=\"/\"><out><xsl:for-each select=\"~{~a~^, ~}\"><x><xsl:value-of select=\"r:href(concat('a', codepoints-to-string(.), 'b'))\"/></x></xsl:for-each></out></xsl:template></xsl:stylesheet>"
(cl-xml-vocabularies/fn::path-to-file-uri                         ;; the stylesheet COMPLETE runs, not a path beside it
                        (namestring reltable-complete::*stylesheet*)) cps))
           (out (handler-case (parse (funcall (find-symbol "TRANSFORM-STRING" "CL-XML-VOCABULARIES/XSLT") xsl "<in/>"))
                  (error (e) (check "r:href parity: the probe stylesheet runs" nil (princ-to-string e)) nil)))
           (got (and out (strings (xpath "/out/x ! string(.)" out))))
           (bad (loop for c in cps for g in got
                      for want = (cl-xml-vocabularies/iri:encode (format nil "a~cb" (code-char c)))
                      unless (equal g want) collect (list c g want))))
      (check "r:href is iri:encode: the XPath restatement agrees on every code point probed"
             (and (= (length got) (length cps)) (null bad))
             (format nil "~d probed, ~d got, ~d differ, first ~s" (length cps) (length got) (length bad) (first bad))))
    ;; canonical-pointer, one cell each
    (check "canonical-pointer: a nickname-written pointer gets the package's name"
           (equal (rev-uri:canonical-pointer "cl-xml-vocabularies" "WORKTREE" "src/fn/datetime.lisp" "function(fn::|dateTime|)")
                  "function(com.afluentlife.fn::|dateTime|)"))
    (check "canonical-pointer: a full-name pointer, and form(n), are unchanged"
           (and (equal (rev-uri:canonical-pointer "cl-xml-vocabularies" "WORKTREE" "src/fn/datetime.lisp"
                                                  "function(cl-xml-vocabularies/fn::compute-current-datetime)")
                       "function(cl-xml-vocabularies/fn::compute-current-datetime)")
                (equal (rev-uri:canonical-pointer "cl-xml-vocabularies" "WORKTREE" "src/fn/datetime.lisp" "form(0)") "form(0)")))
    (literate-checks doc declared)
    (capability-status-checks doc root)
    ;; COMMIT
    ;; at the commit that LAST TOUCHED the file its blob is the working
    ;; tree's (a gate runs on a clean checkout) — a FIXED commit is not: this
    ;; check named 444efee5 and went red the day fn:parse-ietf-date edited
    ;; datetime.lisp on main (06c7fac8, merged in 59938d46)
    (let ((last (rev-uri::%last-touch (rev-uri::repo-clone "cl-xml-vocabularies") "HEAD" "src/fn/datetime.lisp")))
      (check "citations: at a commit (the blob materialised) — datetime.lisp at its last-touching commit is its working-tree document"
             (handler-case
                 (and (plusp (length last))
                      (equal (reltable-complete:citations-document (format nil "rev:cl-xml-vocabularies@~a/src/fn/datetime.lisp" last))
                             (reltable-complete:citations-document "rev:cl-xml-vocabularies@WORKTREE/src/fn/datetime.lisp")))
               (error () nil))
             (format nil "last touch ~a" (subseq last 0 (min 60 (length last))))))
    (let ((old (parse (reltable-complete:complete :commit "444efee5"))))
      (check "the transform takes its table FROM the commit: 444efee5 predates load-order rows"
             (and (eql 0 (xpath "count(/*/*:load-order)" old))
                  (plusp (xpath "count(/*/*:load-order)" doc))
                  (plusp (xpath "count(/*/*:citations)" old))))
      (check "… and its literate rows come from that commit too (the sibling .xhtml read there)"
             (eql (xpath "count(/*/*:literate/*:block)" old)
                  (length (remove-if-not (lambda (id) (position #\# id))
                                         (mapcar #'car (uiop:symbol-call
                                                        :literate :tangle-records
                                                        (rev-uri::file-text "cl-xml-vocabularies"
                                                                            (rev-uri::canonical-commit "cl-xml-vocabularies" "444efee5")
                                                                            "tools/script-pin-check.xhtml")))))))))
  (format t "~&  reltable-complete: ~d pass, ~d fail~%" *pass* *fail*)
  (values *pass* *fail*))
