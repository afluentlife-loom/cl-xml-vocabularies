;;;; streamed-execution-tests.lisp — the streamed executor's standing
;;;; guard (narrative/streamed-execution-2026-09).
;;;;
;;;; Three kinds of check, each a claim the arc made and a way for it
;;;; to be wrong:
;;;;
;;;;   PULL LAYER     the stream-node backend agrees with the scaffold
;;;;                  tree on what a document contains (children,
;;;;                  string values, order), and the producer thread is
;;;;                  reclaimed — src/dom/stream-source.lisp.
;;;;   DIFFERENTIAL   a fixed set of streamable stylesheets produces
;;;;                  BYTE-IDENTICAL output streamed and non-streamed,
;;;;                  through the doors (not the snapshot): the degrade
;;;;                  counter must read ZERO for every one of them, and
;;;;                  at least one door must have fired. A stylesheet
;;;;                  that starts degrading is a regression of the
;;;;                  executor even if its output is still right.
;;;;   FALSIFIERS     the guards fire: a second read of a streamed
;;;;                  node's subtree outside a door signals
;;;;                  STREAM-NAVIGATION-ERROR by name; fn:last() over a
;;;;                  streamed focus refuses rather than answering -1.
;;;;                  GREEN proves nothing when "correct no-op" and
;;;;                  "inert" look the same (feedback_falsify_the_guard).
;;;;
;;;; Cheap: books.xml (2.6 KB) and a 100-byte inline document; the
;;;; whole suite runs in well under a second. The corpus-wide
;;;; differential (every `si-`/`su-`/`sx-`/`sf-` set, streamed against
;;;; tree) is the arc's measuring instrument and lives beside the
;;;; driver as RUN-STREAMING-DIFFERENTIAL, too slow for the gate.

(in-package #:cl-xml-vocabularies/test)

(defvar *streamed-execution-failures* '()
  "Failure records of the last RUN-STREAMED-EXECUTION-TESTS.")

(defun %se-books-path ()
  (corpus-cache:corpus-root :xslt30-test "tests/strm/docs/books.xml"))

(defun %se-check (name ok &rest detail)
  (if ok
      t
      (progn (push (list* name detail) *streamed-execution-failures*)
             nil)))

;;; ------------------------------------------------------------------
;;; Pull layer
;;; ------------------------------------------------------------------

(defun %se-pull-layer-checks ()
  "The stream-node backend against the scaffold tree on books.xml: the
   ITEM children of BOOKLIST/BOOKS (six), the first read, the second left
   unread and skipped by the door, the third read after the skip."
  (let* ((file (%se-books-path))
         (tree (nav:scaffold-parse file))
         (tree-root (nav:document-element tree))
         (tree-books (find "BOOKS" (nav:child-nodes tree-root)
                           :key (lambda (n) (and (eq (nav:node-type n) :element) (nav:local-name n)))
                           :test #'equal))
         (tree-kids (nav:child-nodes tree-books))
         (tree-elts (remove-if-not (lambda (n) (eq (nav:node-type n) :element)) tree-kids))
         (threads-before (length (host:list-all-threads)))
         (kids 0) (elts '()) (ordinals-ok t) (last-ord -1)
         (first-sv nil) (third-sv nil) (root-name nil) (first-attrs nil) (books-attrs nil))
    (nav:with-stream-document (doc file)
      (nav:stream-map-children
       doc
       (lambda (root)
         (setf root-name (nav:qualified-name root))
         (nav:stream-map-children
          root
          (lambda (books)
            (when (and (eq (nav:node-type books) :element)
                       (equal (nav:local-name books) "BOOKS"))
              (setf books-attrs (mapcar (lambda (a) (cons (nav:qualified-name a) (nav:string-value a)))
                                        (nav:attributes books)))
              (nav:stream-map-children
               books
               (lambda (c)
                 (incf kids)
                 (unless (> (nav:stn-ordinal c) last-ord) (setf ordinals-ok nil))
                 (setf last-ord (nav:stn-ordinal c))
                 (when (eq (nav:node-type c) :element)
                   (push c elts)
                   (case (length elts)
                     (1 (setf first-attrs (mapcar (lambda (a) (cons (nav:qualified-name a) (nav:string-value a)))
                                                  (nav:attributes c))
                              first-sv (nav:string-value c)))
                     ;; the second is left unread: the door skips it
                     (3 (setf third-sv (nav:string-value c)))))))))))))
    (%se-check :pull-root-name (equal root-name (nav:qualified-name tree-root)) root-name)
    (%se-check :pull-books-attributes
               (equal books-attrs
                      (mapcar (lambda (a) (cons (nav:qualified-name a) (nav:string-value a)))
                              (nav:attributes tree-books)))
               books-attrs)
    (%se-check :pull-child-count (= kids (length tree-kids)) kids (length tree-kids))
    (%se-check :pull-element-count (= (length elts) (length tree-elts)) (length elts))
    (%se-check :pull-ordinals-monotone ordinals-ok)
    (%se-check :pull-first-attributes
               (equal first-attrs
                      (mapcar (lambda (a) (cons (nav:qualified-name a) (nav:string-value a)))
                              (nav:attributes (first tree-elts)))))
    (%se-check :pull-first-string-value (equal first-sv (nav:string-value (first tree-elts))))
    (%se-check :pull-string-value-after-skip
               (equal third-sv (nav:string-value (third tree-elts))))
    (%se-check :pull-producer-reclaimed
               (= threads-before (length (host:list-all-threads)))
               (mapcar #'host:thread-name (host:list-all-threads)))))

;;; ------------------------------------------------------------------
;;; Differential
;;; ------------------------------------------------------------------

(defparameter +se-nested-doc+
  "<d><x>a<x>b</x>c</x><x>d</x><y k='1'/><y k='2'/></d>"
  "An inline document with a nested same-name element: the shape where
   absorbing a descendant step must deliver the outer match (its text
   includes the inner's) before the inner, and still deliver the inner.")

(defun %se-stylesheet (href body &key (mode "") (globals ""))
  (format nil "<xsl:stylesheet xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\" version=\"3.0\" xmlns:xs=\"http://www.w3.org/2001/XMLSchema\" exclude-result-prefixes=\"xs\">
  <xsl:output method=\"xml\" omit-xml-declaration=\"yes\"/>
  ~a~a
  <xsl:template name=\"main\">
    <xsl:source-document streamable=\"yes\" href=\"~a\">~a</xsl:source-document>
  </xsl:template>
</xsl:stylesheet>" mode globals
          ;; HREF, a fixture's native path, as the file URI naming it (internal record of 2026-12-16's
          ;; rule): on Windows C:/… read as a URI has `c' for its scheme
          (cl-xml-vocabularies/fn::path-to-file-uri href) body))

(defun %se-differential-cases (books-href nested-href)
  "(name stylesheet-string &optional expected-literal) — each streamable,
   each expected to go through the doors with no degrade."
  (list
   (list :identity-shallow-copy
         (%se-stylesheet books-href "<out><xsl:apply-templates/></out>"
                         :mode "<xsl:mode streamable=\"yes\" on-no-match=\"shallow-copy\"/>"))
   (list :value-of-sum-splice
         (%se-stylesheet books-href "<out><xsl:value-of select=\"sum(BOOKLIST/BOOKS/ITEM/PRICE)\"/></out>"))
   (list :count-inspection-splice
         (%se-stylesheet books-href "<out><xsl:value-of select=\"count(BOOKLIST/BOOKS/ITEM)\"/></out>")
         "<out>6</out>")
   (list :copy-of-self
         (%se-stylesheet books-href "<out><xsl:copy-of select=\".\"/></out>"))
   (list :for-each-positional
         (%se-stylesheet books-href
                         "<out><xsl:for-each select=\"BOOKLIST/BOOKS/ITEM[position() lt 3]\"><t><xsl:value-of select=\"TITLE\"/></t></xsl:for-each></out>"))
   (list :iterate-fold
         (%se-stylesheet books-href
                         "<out><xsl:iterate select=\"BOOKLIST/BOOKS/ITEM\"><xsl:param name=\"n\" select=\"0\"/><xsl:on-completion><xsl:value-of select=\"$n\"/></xsl:on-completion><xsl:next-iteration><xsl:with-param name=\"n\" select=\"$n + number(PRICE)\"/></xsl:next-iteration></xsl:iterate></out>"))
   (list :comma-sequence-grounded-first
         (%se-stylesheet books-href
                         "<out><xsl:for-each select=\"$extra, BOOKLIST/BOOKS/ITEM/TITLE\"><i><xsl:value-of select=\".\"/></i></xsl:for-each></out>"
                         :globals "<xsl:variable name=\"extra\" select=\"'x'\"/>"))
   (list :subsequence-filter
         (%se-stylesheet books-href
                         "<out><xsl:for-each select=\"subsequence(BOOKLIST/BOOKS/ITEM, 2, 2)\"><t><xsl:value-of select=\"TITLE\"/></t></xsl:for-each></out>"))
   (list :expression-step
         (%se-stylesheet books-href
                         "<out><xsl:for-each select=\"BOOKLIST/BOOKS/ITEM/string(@CAT)\"><c><xsl:value-of select=\".\"/></c></xsl:for-each></out>"))
   (list :template-with-attributes-and-ancestors
         (%se-stylesheet books-href "<out><xsl:apply-templates select=\"BOOKLIST/BOOKS\"/></out>"
                         :mode "<xsl:mode streamable=\"yes\" on-no-match=\"shallow-skip\"/>
  <xsl:template match=\"ITEM\"><i cat=\"{@CAT}\" owner=\"{../@OWNER}\"><xsl:value-of select=\"TITLE\"/></i></xsl:template>"))
   (list :descendant-absorption-nested
         (%se-stylesheet nested-href "<out><xsl:value-of select=\"string-join(//x, '|')\"/></out>")
         "<out>abc|b|d</out>")
   ;; ONE consuming operand per body: two (`count(//x), count(//y)') are
   ;; XTSE3430, which the analysis raised when this case first had both
   (list :descendant-inspection-count
         (%se-stylesheet nested-href "<out><xsl:value-of select=\"count(//x)\"/></out>")
         "<out>3</out>")
   (list :descendant-predicate-count
         (%se-stylesheet nested-href "<out><xsl:value-of select=\"count(//y[@k = '2'])\"/></out>")
         "<out>1</out>")
   ;; fn:current() in a kernel's predicate is the instruction's item,
   ;; not the candidate (sf-current-002)
   (list :predicate-current
         (%se-stylesheet books-href
                         "<out><xsl:for-each select=\"head(BOOKLIST/BOOKS/ITEM)\"><xsl:copy-of select=\"*[.. is current()]\"/></xsl:for-each></out>"))
   ;; a degrade moved fn:current() to the snapshot with the context node
   ;; (sf-current-004: `current()/PRICE' was a second read); since
   ;; internal record of 2026-12-02 H11 `current()/PRICE' at the select's outer focus is
   ;; ./PRICE, walked, no degrade
   (list :current-after-degrade
         (%se-stylesheet books-href
                         "<out><xsl:for-each select=\"head(BOOKLIST/BOOKS/ITEM)\"><xsl:copy-of select=\"current()/PRICE\"/></xsl:for-each></out>")
         "<out><PRICE>4.95</PRICE></out>")
   ;; fn:deep-equal absorbs but wants NODES: text nodes, not their values
   ;; (sf-deep-equal-009)
   (list :deep-equal-text-nodes
         (%se-stylesheet books-href
                         "<out><xsl:value-of select=\"deep-equal(BOOKLIST/BOOKS/ITEM/PAGES/text(), $expected/text())\"/></out>"
                         :globals "<xsl:variable name=\"expected\" as=\"element()*\"><N>352</N><N>430</N><N>480</N><N>528</N><N>346</N><N>384</N></xsl:variable>")
         "<out>true</out>")
   ;; fn:has-children peeks; the node stays open for apply-templates
   ;; (sf-has-children-001)
   ;; the context node matches the kernel AND the walk must go on below
   ;; it (streamable-032: the `.' arm swallowed the descendants)
   (list :descendant-or-self-absorption
         (%se-stylesheet books-href "<out><xsl:apply-templates select=\"BOOKLIST/BOOKS/ITEM[1]\"/></out>"
                         :mode "<xsl:mode streamable=\"yes\" on-no-match=\"shallow-skip\"/>
  <xsl:template match=\"ITEM\"><v><xsl:value-of select=\"descendant-or-self::*\" separator=\" ~ \"/></v></xsl:template>"))
   ;; a copy-of of attributes INSIDE a variable's for-each over the
   ;; descendants: the items collector must take the same door the
   ;; instruction does, not snapshot the context node out from under the
   ;; walk (streamable-030)
   (list :variable-copy-of-attributes
         (%se-stylesheet books-href "<out><xsl:apply-templates select=\"BOOKLIST/BOOKS\"/></out>"
                         :mode "<xsl:mode streamable=\"yes\" on-no-match=\"shallow-skip\"/>
  <xsl:template match=\"BOOKS\"><xsl:variable name=\"temp\" as=\"node()*\"><xsl:for-each select=\".//*\"><xsl:copy select=\".\"/><xsl:copy-of select=\"@*\"/></xsl:for-each></xsl:variable><e n=\"{count($temp[. instance of element()])}\" a=\"{count($temp[. instance of attribute()])}\"/></xsl:template>")
         "<out><e n=\"72\" a=\"18\"/></out>")
   ;; a copied element under a DEFAULT namespace keeps its xmlns="…"
   ;; (si-copy-of-021: the sink read a missing skip-prefix as the default)
   (list :copy-keeps-default-namespace
         (%se-stylesheet (namestring (merge-pathnames "citygml.xml" books-href))
                         "<out><xsl:copy-of select=\"/*/*:description\"/></out>"))
   ;; THE FAN-OUT (step 4): two branches, each consuming the same
   ;; subtree, computed in one pass
   (list :fork-two-branches
         (%se-stylesheet books-href
                         "<out><xsl:fork><xsl:sequence><a><xsl:value-of select=\"sum(BOOKLIST/BOOKS/ITEM/PRICE)\"/></a></xsl:sequence><xsl:sequence><b><xsl:value-of select=\"count(BOOKLIST/BOOKS/ITEM)\"/></b></xsl:sequence><xsl:sequence select=\"']'\"/></xsl:fork></out>"))
   ;; xsl:map's entries are a fork's branches (§19.8.4.15)
   (list :map-two-entries
         (%se-stylesheet books-href
                         "<xsl:variable name=\"m\" as=\"map(*)\"><xsl:map><xsl:map-entry key=\"'n'\" select=\"count(BOOKLIST/BOOKS/ITEM)\"/><xsl:map-entry key=\"'s'\" select=\"sum(BOOKLIST/BOOKS/ITEM/PRICE)\"/></xsl:map></xsl:variable><out><xsl:value-of select=\"$m('n')\"/>|<xsl:value-of select=\"$m('s')\"/></out>")
         "<out>6|54.37</out>")
   ;; a branch the fan-out cannot carry (apply-templates hands the nodes
   ;; over) holds the fork back to the snapshot — counted, still identical
   (list :fork-held-back
         (%se-stylesheet books-href
                         "<out><xsl:fork><xsl:sequence><xsl:apply-templates select=\"BOOKLIST/BOOKS/ITEM\"/></xsl:sequence><xsl:sequence><n><xsl:value-of select=\"count(BOOKLIST/BOOKS/ITEM)\"/></n></xsl:sequence></xsl:fork></out>"
                         :mode "<xsl:mode streamable=\"yes\" on-no-match=\"shallow-skip\"/>
  <xsl:template match=\"ITEM\"><i t=\"{TITLE}\"/></xsl:template>")
         nil :degrade t :door :none)
   ;; STREAMED GROUPING (step 4): the population open, the key on the
   ;; open item, the body's one consuming operand computed per item
   (list :group-adjacent-sum
         (%se-stylesheet books-href
                         "<out><xsl:for-each-group select=\"BOOKLIST/BOOKS/ITEM\" group-adjacent=\"@CAT\"><g k=\"{current-grouping-key()}\" s=\"{sum(current-group()/PRICE)}\"/></xsl:for-each-group></out>"))
   (list :group-starting-copy
         (%se-stylesheet books-href
                         "<out><xsl:for-each-group select=\"BOOKLIST/BOOKS/ITEM\" group-starting-with=\"ITEM[@CAT='H']\"><g><xsl:copy-of select=\"current-group()/TITLE\"/></g></xsl:for-each-group></out>"))
   ;; an operand over the group's FIRST item (the body's context item)
   (list :group-ending-first-item
         (%se-stylesheet books-href
                         "<out><xsl:for-each-group select=\"BOOKLIST/BOOKS/ITEM\" group-ending-with=\"ITEM[@CAT='MMP']\"><g t=\"{TITLE}\"/></xsl:for-each-group></out>"))
   ;; a STYLESHEET FUNCTION called in a template over an open node: the
   ;; door resolves it as the analysis did — no decline, no snapshot
   ;; (found in a downstream stylesheet, 2026-09-10: every trial snapshotted)
   (list :stylesheet-function-in-template
         (%se-stylesheet books-href "<out><xsl:apply-templates select=\"BOOKLIST/BOOKS/ITEM\"/></out>"
                         :mode "<xsl:mode streamable=\"yes\" on-no-match=\"shallow-skip\"/>
  <xsl:function name=\"f:pct\" as=\"xs:double\" xmlns:f=\"urn:f\"><xsl:param name=\"a\" as=\"array(*)\"/><xsl:param name=\"p\" as=\"xs:double\"/><xsl:sequence select=\"array:get($a, xs:integer(ceiling(array:size($a) * $p div 100)))\" xmlns:array=\"http://www.w3.org/2005/xpath-functions/array\"/></xsl:function>
  <xsl:template match=\"ITEM\" xmlns:f=\"urn:f\"><i p=\"{f:pct([1.0, 2.0, 3.0], 50)}\" t=\"{TITLE}\"/></xsl:template>")
         nil :door t)
   (list :has-children-peek
         (%se-stylesheet books-href "<out><xsl:apply-templates select=\"BOOKLIST/CATEGORIES\"/></out>"
                         :mode "<xsl:mode streamable=\"yes\" on-no-match=\"shallow-skip\"/>
  <xsl:template match=\"CATEGORIES\"><cs h=\"{has-children(.)}\"><xsl:apply-templates/></cs></xsl:template>
  <xsl:template match=\"CATEGORY\"><c h=\"{has-children(.)}\"/></xsl:template>"))))

(defun %se-run-stylesheet (xsl streamed)
  (let* ((ss (nav:parse-xml xsl))
         (xslt::*stream-execution* streamed))
    (xslt::reset-stream-counters)
    (values (xslt:transform-to-string ss nil :initial-template "main")
            (xslt::stream-counters))))

(defun %se-differential-checks ()
  (let* ((books-href (namestring (%se-books-path)))
         (nested (merge-pathnames "streamed-execution-nested.xml" (uiop:temporary-directory))))
    (with-open-file (out nested :direction :output :if-exists :supersede)
      (write-string +se-nested-doc+ out))
    (dolist (case (%se-differential-cases books-href (namestring nested)))
      (destructuring-bind (name xsl &optional expected &key degrade door) case
        (handler-case
            (multiple-value-bind (streamed counters) (%se-run-stylesheet xsl t)
              (let ((tree (%se-run-stylesheet xsl nil)))
                (%se-check (list name :identical) (equal streamed tree) streamed tree)
                ;; a case marked :degrade T is about the FALLBACK — the
                ;; snapshot must have been taken, and the body must still
                ;; agree with the tree after it
                (if degrade
                    (%se-check (list name :degraded) (getf counters :degrades)
                               (getf counters :degrades))
                    (%se-check (list name :no-degrade) (null (getf counters :degrades))
                               (getf counters :degrades)))
                ;; :door :none — the snapshot took the whole body: no door
                ;; but the source document's may have fired
                (let ((fired (find-if (lambda (d) (not (eq (car d) :source-document)))
                                      (getf counters :doors))))
                  (if (eq door :none)
                      (%se-check (list name :no-door-past-the-snapshot) (null fired)
                                 (getf counters :doors))
                      (%se-check (list name :a-door-fired) fired
                                 (getf counters :doors))))
                (when expected
                  (%se-check (list name :expected) (equal streamed expected) streamed))))
          (error (c)
            (%se-check (list name :ran) nil (princ-to-string c))))))))

;;; ------------------------------------------------------------------
;;; Falsifiers
;;; ------------------------------------------------------------------

(defun %se-falsifier-checks ()
  ;; a second read outside a door
  (let ((signalled nil))
    (nav:with-stream-document (doc (%se-books-path))
      (nav:stream-map-children
       doc
       (lambda (root)
         (handler-case (progn (nav:child-nodes root) nil)
           (nav:stream-navigation-error (c)
             (setf signalled (eq (nav:stream-navigation-error-node c) root)))))))
    (%se-check :falsifier-second-read-refused signalled))
  ;; a read after the subtree is done
  (let ((signalled nil))
    (nav:with-stream-document (doc (%se-books-path))
      (nav:stream-map-children
       doc
       (lambda (root)
         (nav:stream-string-value root)   ; consumes
         (handler-case (progn (nav:stream-map-children root (lambda (c) c)) nil)
           (nav:stream-navigation-error () (setf signalled t))))))
    (%se-check :falsifier-read-after-done-refused signalled))
  ;; fn:last over a streamed focus
  (let ((refused nil))
    (handler-case
        (cl-xml-vocabularies/fn:with-xpath-context
            (:context-item 1 :context-position 1 :context-size -1)
          ;; |last| is homed in the fn NAMESPACE package, not the
          ;; implementation package that DEFUNs it (CLAUDE.md)
          (|com.afluentlife.fn|:|last|)
          nil)
      (error (c) (setf refused (search "streamed" (princ-to-string c)))))
    (%se-check :falsifier-last-refused refused))
  ;; the switch off: no door fires, output identical (the tree path)
  (multiple-value-bind (out counters)
      (%se-run-stylesheet
       (%se-stylesheet (namestring (%se-books-path))
                       "<out><xsl:value-of select=\"count(BOOKLIST/BOOKS/ITEM)\"/></out>")
       nil)
    (%se-check :falsifier-switch-off (and (equal out "<out>6</out>") (null (getf counters :doors)))
               out counters)))

;;; ------------------------------------------------------------------
;;; Range operands (internal record of 2026-11-22)
;;; ------------------------------------------------------------------

(defparameter +se-range-operands+
  '("1 to 3" "xs:byte(1) to 3" "xs:positiveInteger(2) to xs:unsignedByte(4)"
    "xs:long(-1) to xs:short(1)" "1.0 to 3" "1 to 3.0" "1 to (4 div 2)"
    "(let $d := 4 div 2 return 1 to $d)" "xs:decimal('3') to 4" "-2 to (2 mod 0.5)"
    "1 * -3 to --2 mod (0.5 - 0.1 + --0.1)" "1.5 to 3" "1 to 2.5" "1e0 to 3" "1 to 3e0"
    "1.5e0 to 3" "xs:double('NaN') to 3" "1 to xs:double('INF')" "xs:float(1) to 3"
    "xs:float(1.5) to 3" "xs:untypedAtomic('1') to 3" "1 to xs:untypedAtomic(' 3 ')"
    "xs:untypedAtomic('1.5') to 3" "xs:untypedAtomic('1.0') to 3" "'1' to 3" "1 to '3'"
    "() to 3" "1 to ()" "(1, 2) to 3" "1 to (2, 3)")
  "internal record of 2026-11-21's 30 XPath operand cells, each a range (its
   instruments/cells.lisp). Asked as `position() = E' and `position() eq E'
   on a streamed step, each must answer as the tree path does: until
   internal record of 2026-11-22 the walk's count decision took any numeric literal bound, and
   `eq', so 1.5 to 3, 1 to 2.5, 1e0 to 3, 1 to 3e0, 1.5e0 to 3 (and, under
   `eq', 1 to 3) selected where the tree path raised XPTY0004 (XPath 3.1
   §3.4.1 Constructing Sequences, XPath 3.1 §3.7.1 Value Comparisons).")

(defun %se-outcome (xsl streamed)
  "XSL's output on one path, or `ERR' and the bracketed code of its
   refusal."
  (handler-case (values (%se-run-stylesheet xsl streamed))
    (error (c)
      (let* ((m (princ-to-string c))
             (open (position #\[ m))
             (close (and open (position #\] m :start open))))
        (format nil "ERR ~a" (if close (subseq m (1+ open) close) (type-of c)))))))

(defun %se-range-operand-checks ()
  "Each range operand in each shape, streamed against the tree path: the
   same answer or the same code."
  (let ((doc (merge-pathnames "streamed-execution-range.xml" (uiop:temporary-directory))))
    (with-open-file (out doc :direction :output :if-exists :supersede)
      (write-string "<r><a/><b/><c/><d/></r>" out))
    (dolist (op '("=" "eq"))
      (dolist (operand +se-range-operands+)
        (let* ((predicate (format nil "position() ~a ~a" op operand))
               (xsl (%se-stylesheet (namestring doc)
                                    (format nil "<out><xsl:for-each select=\"r/*[~a]\"><xsl:value-of select=\"name()\"/></xsl:for-each></out>"
                                            predicate)))
               (streamed (%se-outcome xsl t))
               (tree (%se-outcome xsl nil)))
          (%se-check (list :range-operand predicate) (equal streamed tree) streamed tree))))))

(defparameter +se-range-eq-rows+
  '(("position() eq 2 to 2" "<out>b</out>") ("position() eq 1 to 2" "ERR XPTY0004"))
  "`position() eq E' over a range on a streamed step, with the answer XPath
   3.1 §3.7.1 Value Comparisons (XPath 3.1) gives: a one-item range is one
   atomic value, a two-item one XPTY0004. internal record of 2026-11-22's door hands `eq' to
   the evaluator (R-EQ), so the streamed answer follows the evaluator's:
   until internal record of 2026-11-23 (decision of 2026-11-23) both paths refused `eq 2 to 2'.")

(defun %se-range-eq-checks ()
  "Each +SE-RANGE-EQ-ROWS+ predicate on a streamed step and on the tree
   path, each against the spec's answer (not only against each other)."
  (let ((doc (merge-pathnames "streamed-execution-range-eq.xml" (uiop:temporary-directory))))
    (with-open-file (out doc :direction :output :if-exists :supersede)
      (write-string "<r><a/><b/><c/><d/></r>" out))
    (dolist (row +se-range-eq-rows+)
      (destructuring-bind (predicate expected) row
        (let ((xsl (%se-stylesheet (namestring doc)
                                   (format nil "<out><xsl:for-each select=\"r/*[~a]\"><xsl:value-of select=\"name()\"/></xsl:for-each></out>"
                                           predicate))))
          (dolist (streamed '(t nil))
            (let ((got (%se-outcome xsl streamed)))
              (%se-check (list :range-eq predicate (if streamed :streamed :tree))
                         (equal got expected) got expected))))))))

;;; ------------------------------------------------------------------
;;; Entry
;;; ------------------------------------------------------------------

(defun run-streamed-execution-tests ()
  "Run every check; return (values PASS FAIL) and leave the failures
   in *STREAMED-EXECUTION-FAILURES*."
  (setf *streamed-execution-failures* '())
  (let ((checks 0))
    (flet ((count-checks (thunk)
             (handler-case (funcall thunk)
               (error (c) (push (list :suite-error (princ-to-string c))
                                *streamed-execution-failures*)))))
      (count-checks #'%se-pull-layer-checks)
      (count-checks #'%se-differential-checks)
      (count-checks #'%se-falsifier-checks)
      (count-checks #'%se-range-operand-checks)
      (count-checks #'%se-range-eq-checks))
    ;; 9 pull + 27 cases x 3 (+8 expected) + 4 falsifiers + the range
    ;; operands in two shapes (internal record of 2026-11-22) + the `eq' rows on both paths
    ;; (internal record of 2026-11-23)
    (setf checks (+ 9 (* 27 3) 8 4 (* 2 (length +se-range-operands+))
                    (* 2 (length +se-range-eq-rows+))))
    (let ((fail (length *streamed-execution-failures*)))
      (when *streamed-execution-failures*
        (format t "~&streamed-execution: ~D failure~:P~%" fail)
        (dolist (f (reverse *streamed-execution-failures*))
          (format t "  ~S~%" (let ((s (princ-to-string f))) (subseq s 0 (min 300 (length s)))))))
      (values (max 0 (- checks fail)) fail))))
