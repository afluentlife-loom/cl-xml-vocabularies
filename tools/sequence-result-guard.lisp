;;;; sequence-result-guard.lisp — WHEN may a sequence constructor's
;;;; atomic items be merged into a text node?
;;;;
;;;; The third guard on §10.4 and the first that is not about the
;;;; SWITCH. tools/evaluate-guard.lisp pins what xsl:evaluate DOES;
;;;; tools/dynamic-evaluation-guard.lisp pins what the processor must
;;;; REPORT while it is switched off; this one pins what its result
;;;; IS — a sequence, at the arity and the item types the target
;;;; expression produced.
;;;;
;;;; WHY A GUARD AND NOT A CONFORMANCE SET. The W3C insn/evaluate set
;;;; has 57 cases and CANNOT SEE this defect. Measured 2026-09-01 by
;;;; XPath over _evaluate-test-set.xml: 42 <assert> expressions, 21
;;;; <assert-xml>, 20 <error> — and among the asserts, ZERO contain
;;;; `instance of', ZERO contain `deep-equal', and ZERO call count().
;;;; Every one of them compares a STRING VALUE or a serialized tree,
;;;; which is precisely the projection under which one merged text
;;;; node "1 2 3" and the three integers (1,2,3) are identical. A
;;;; suite that passes 57/57 is not evidence about arity, because it
;;;; never asks. (Two asserts DO contain the letters `count' — inside
;;;; the expected string literal "DYNAMIC(B) count=2". A grep for
;;;; count would report two arity assertions where there are none,
;;;; which is why this was answered structurally.)
;;;;
;;;; THE ONE-SIDED ORACLE THIS REPLACES. The chip that opened the arc
;;;; measured ARITY, against Saxon-EE 12, and arity alone detects
;;;; MERGING and nothing else. It therefore scored `42' and `()' and
;;;; `/cases/case' as ok — and `42' was WRONG, a text node rather than
;;;; an xs:integer, invisible because count() and string() agree on it.
;;;; Every cell below asserts arity AND item type, and the mixed cell
;;;; (1, node, 2) is in the table because its ARITY is accidentally
;;;; correct (atomic -> text node, node -> node, atomic -> text node)
;;;; while every atomic identity is destroyed. See
;;;; memory feedback_one_sided_oracle.
;;;;
;;;; THE QUOTES ARE CHECKED BOTH WAYS against
;;;; src/xslt/sequence-result-30.xml, the artefact
;;;; tools/xslt-sequence-result.xsl copies out of specs/xslt-rec30.xml
;;;; (the 8 June 2017 REC, not the xslt-lcwd30.xml draft that sat
;;;; beside it until 2026-10-09):
;;;; edit a quote here and the check fails; re-extract a changed spec
;;;; and the check fails.

(unless (find-package "CL-XML-VOCABULARIES/XSLT")
  (asdf:load-system "cl-xml-vocabularies/impl"))

(defpackage #:sequence-result-guard
  (:use #:cl)
  (:local-nicknames (#:xslt #:cl-xml-vocabularies/xslt))
  (:export #:check))

(in-package #:sequence-result-guard)

(defparameter +source+
  "<cases><case n='1'/><case n='2'/><case n='3'/><case n='4'/><case n='5'/><case n='6'/></cases>")

;;; The report asks for arity AND identity in one pass. A cell that
;;; only reported count() would be the very oracle this guard exists
;;; to replace.
(defparameter +report+
  (concatenate 'string
    "<out count=\"{count($r)}\""
    " nodes=\"{count($r[. instance of node()])}\""
    " ints=\"{count($r[. instance of xs:integer])}\""
    " strs=\"{count($r[. instance of xs:string])}\""
    " bools=\"{count($r[. instance of xs:boolean])}\""
    " joined=\"{string-join(for $i in $r return string($i),'|')}\"/>"))

(defparameter +named-templates+
  "<xsl:template name=\"t3\"><xsl:sequence select=\"(1,2,3)\"/></xsl:template>
   <xsl:template name=\"tn\"><xsl:sequence select=\"/cases/case\"/></xsl:template>
   <xsl:template match=\"cases\"><xsl:sequence select=\"(1,2,3)\"/></xsl:template>
   <xsl:template match=\"case\"><xsl:sequence select=\".\"/></xsl:template>
   <xsl:template name=\"tc\"><xsl:copy-of select=\"/cases/case\"/></xsl:template>
   <xsl:template name=\"tm\"><xsl:copy-of select=\"(1,2,3)\"/></xsl:template>"
  "Callees for the call-template / apply-templates cells: each one\'s
   body is an xsl:sequence, so what the CALLER contributes is exactly
   what the callee\'s body produced — which is the property under test.")

(defun identity-sheet (inner)
  "A stylesheet reporting NODE IDENTITY: `same\' counts result nodes
   that ARE source nodes. INTERSECT is node identity by definition, and
   the typed intermediate exists because `is\' wants a statically-node
   operand — Saxon refuses it otherwise, which is how the first version
   of this probe was found to be wrong."
  (format nil "<xsl:stylesheet version=\"3.0\" ~
               xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\" ~
               xmlns:xs=\"http://www.w3.org/2001/XMLSchema\" ~
               exclude-result-prefixes=\"xs\">~
               <xsl:template match=\"/\">~
               <xsl:variable name=\"r\" as=\"item()*\">~a</xsl:variable>~
               <xsl:variable name=\"rn\" as=\"node()*\" select=\"$r[. instance of node()]\"/>~
               <xsl:variable name=\"cs\" as=\"node()*\" select=\"/cases/case\"/>~
               <out nodes=\"{count($rn)}\" same=\"{count($rn intersect $cs)}\"/>~
               </xsl:template>~a</xsl:stylesheet>" inner +named-templates+))

(defun sheet (inner &key (as "item()*") templates)
  (format nil "<xsl:stylesheet version=\"3.0\" ~
               xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\" ~
               xmlns:xs=\"http://www.w3.org/2001/XMLSchema\" ~
               exclude-result-prefixes=\"xs\">~
               <xsl:template match=\"/\">~
               <xsl:variable name=\"r\"~a>~a</xsl:variable>~a~
               </xsl:template>~a</xsl:stylesheet>"
          (if as (format nil " as=\"~a\"" as) "") inner +report+
          (if templates +named-templates+ "")))

(defun evaluate-of (xpath)
  (format nil "<xsl:evaluate xpath=\"'~a'\" context-item=\".\"/>" xpath))

(defun run (sheet &key (enabled t))
  "Returns (values output nil) or (values nil error-text)."
  (handler-case
      (values (let ((xslt:*dynamic-evaluation-enabled* enabled))
                (xslt:transform-string sheet +source+))
              nil)
    (error (c) (values nil (princ-to-string c)))))

(defun attr (out name)
  (let ((p (search (format nil "~a=\"" name) out)))
    (when p
      (let* ((s (+ p (length name) 2))
             (e (position #\" out :start s)))
        (subseq out s e)))))

(defun profile (out)
  "count/nodes/ints/strs/bools as a list of integers, or NIL."
  (when out
    (let ((vs (mapcar (lambda (n) (attr out n))
                      '("count" "nodes" "ints" "strs" "bools"))))
      (when (every #'identity vs) (mapcar #'parse-integer vs)))))

;;; ------------------------------------------------------------------
;;; The quotes. Each is inlined here AND asserted to be a substring of
;;; the tracked artefact, on a SQUEEZED comparison — a quote in a
;;; docstring or a `;;' comment is line-wrapped and re-prefixed, so a
;;; plain search passes only for quotes short enough to fit one line,
;;; which are exactly the quotes not worth checking.
;;; ------------------------------------------------------------------

(defparameter +quotes+
  '(("dynamic-xpath"
     "The result after conversion is returned as the result of the xsl:evaluate instruction.")
    ("creating-text-nodes"
     "Within the sequence itself, however, they exist as distinct nodes.")
    ("creating-text-nodes"
     "is used to form the content of a node")
    ("sequence-constructors"
     "The function conversion rules do not merge adjacent text nodes or insert separators between adjacent items.")
    ("copy-of"
     "The result of evaluating the instruction is a sequence of items corresponding one-to-one with the supplied sequence, and retaining its order.")))

(defun squeeze (s)
  (with-output-to-string (o)
    (let ((sp nil))
      (loop for ch across s
            do (if (or (member ch '(#\Space #\Tab #\Newline #\Return)) (char= ch #\;))
                   (setf sp t)
                   (progn (when (and sp (plusp (file-position o)))
                            (write-char #\Space o))
                          (setf sp nil)
                          (write-char ch o)))))))

(defun artefact-text ()
  (let ((p (merge-pathnames "src/xslt/sequence-result-30.xml"
                            (asdf:system-source-directory :cl-xml-vocabularies))))
    (when (probe-file p)
      (with-open-file (in p :external-format :utf-8)
        (let ((s (make-string (file-length in))))
          (subseq s 0 (read-sequence s in)))))))

(defun strip-markup (s)
  (with-output-to-string (o)
    (let ((in-tag nil))
      (loop for ch across s
            do (cond ((char= ch #\<) (setf in-tag t))
                     ((char= ch #\>) (setf in-tag nil) (write-char #\Space o))
                     ((not in-tag) (write-char ch o)))))))

(defun check (&key verbose)
  (declare (ignore verbose))
  (let ((pass 0) (fail 0))
    (labels ((is (label ok)
               (if ok (incf pass)
                   (progn (incf fail)
                          (format t "~&  SEQUENCE-RESULT ~A failed~%" label))))
             (cell (label xpath expected &key (as "item()*"))
               ;; EXPECTED is (count nodes ints strs bools).
               (multiple-value-bind (out e) (run (sheet (evaluate-of xpath) :as as))
                 (let ((got (and (null e) (profile out))))
                   (is label (equal got expected))
                   (unless (equal got expected)
                     (format t "~&    xpath=~s as=~s got=~s want=~s~@[ err=~a~]~%"
                             xpath as got expected e))))))

      ;; ---------------- CONTROLS FIRST ----------------
      ;; Until these pass, every green cell below means nothing: a probe
      ;; that cannot express arity-3, cannot express item identity, or
      ;; cannot express FAILURE is unfalsifiable. Slice 3 of this arc
      ;; shipped a matrix in exactly that state for one revision.
      (multiple-value-bind (out e)
          (run (sheet "<xsl:sequence select=\"(1,2,3)\"/>"))
        (is "CONTROL xsl:sequence reports three integers"
            (and (null e) (equal (profile out) '(3 0 3 0 0)))))
      (multiple-value-bind (out e)
          (run (sheet "<xsl:sequence select=\"('a','b')\"/>"))
        (is "CONTROL the probe distinguishes strings from integers"
            (and (null e) (equal (profile out) '(2 0 0 2 0)))))
      (multiple-value-bind (out e)
          (run (sheet "<xsl:value-of select=\"(1,2,3)\"/>"))
        (is "CONTROL a NODE-constructing instruction still reports one node"
            (and (null e) (equal (profile out) '(1 1 0 0 0)))))
      (multiple-value-bind (out e) (run (sheet (evaluate-of "1 +")))
        (declare (ignore out))
        (is "CONTROL the probe can express FAILURE" (and e (search "XTDE3160" e))))

      ;; ---------------- ARITY AND IDENTITY ----------------
      ;; Saxon-EE 12 arbitrates the arity column; the identity columns
      ;; follow from §10.4's "returned as the result of".
      (cell "atomic sequence (1,2,3) is three integers"  "(1,2,3)"        '(3 0 3 0 0))
      (cell "range 1 to 10 is ten integers"              "1 to 10"        '(10 0 10 0 0))
      (cell "('a','b','c') is three strings"             "(''a'',''b'',''c'')" '(3 0 0 3 0))
      (cell "a SINGLE integer is an integer, not a text node" "42"        '(1 0 1 0 0))
      (cell "a SINGLE string is a string, not a text node"    "''a''"     '(1 0 0 1 0))
      (cell "a boolean survives as a boolean"            "true()"        '(1 0 0 0 1))
      (cell "the empty sequence is empty"                "()"            '(0 0 0 0 0))
      (cell "a node sequence keeps its six nodes"        "/cases/case"   '(6 6 0 0 0))
      ;; The cell whose ARITY is accidentally right.
      (cell "mixed (1,node,2): three items, two of them integers"
            "(1,/cases/case[1],2)" '(3 1 2 0 0))
      ;; as= is applied to a real sequence, not to a lexical "1 2 3".
      (cell "as=xs:integer* converts three items, not one string"
            "(1,2,3)" '(3 0 3 0 0) :as "xs:integer*")
      (cell "as=xs:string* keeps two strings apart"
            "(''a'',''b'')" '(2 0 0 2 0) :as "xs:string*")

      ;; ---------------- xsl:copy-of (§11.9.2) ----------------
      ;; Added 2026-09-01 (slice 5). The same mechanism as xsl:evaluate
      ;; — COLLECT-CONSTRUCTOR-ITEMS' one-instruction RTF fallback — but
      ;; on a sentence that states the rule as ARITY outright: "The
      ;; result of evaluating the instruction is a sequence of items
      ;; corresponding one-to-one with the supplied sequence, and
      ;; retaining its order."
      (multiple-value-bind (out e) (run (sheet "<xsl:copy-of select=\"(1,2,3)\"/>"))
        (is "copy-of: three atomics stay three items"
            (and (null e) (equal (profile out) '(3 0 3 0 0)))))
      (multiple-value-bind (out e) (run (sheet "<xsl:copy-of select=\"1 to 3\"/>"))
        (is "copy-of: a RANGE materialises to three items"
            (and (null e) (equal (profile out) '(3 0 3 0 0)))))
      (multiple-value-bind (out e)
          (run (sheet "<xsl:copy-of select=\"(1,/cases/case[1],2)\"/>"))
        (is "copy-of: mixed atomics and a node stay three items"
            (and (null e) (equal (profile out) '(3 1 2 0 0)))))

      ;; THE IDENTITY PIN, and it is the cell that keeps this fix
      ;; honest. xsl:copy-of is the ONE instruction in this family
      ;; whose nodes must NOT survive by reference: §11.9.2 says
      ;; "construct a COPY". Arbitrated against Saxon-EE 12 — for a
      ;; six-node selection Saxon returns six nodes of which ZERO are
      ;; the source nodes, where the same selection through
      ;; xsl:sequence returns the six source nodes THEMSELVES. So a
      ;; clause that pushed the raw selection would have fixed the
      ;; arity and silently broken identity, and no arity-only cell
      ;; could have seen it. `intersect' IS node identity, by
      ;; definition; the typed intermediate exists because `is' wants a
      ;; statically-node operand (Saxon refuses it otherwise, which is
      ;; how this probe was found to be wrong the first time).
      (dolist (spec '(("copy-of DEEP-COPIES its nodes (Saxon: same=0)"
                       "<xsl:copy-of select=\"/cases/case\"/>" "0")
                      ("xsl:sequence passes nodes BY REFERENCE (same=6)"
                       "<xsl:sequence select=\"/cases/case\"/>" "6")))
        (destructuring-bind (label inner want) spec
          (multiple-value-bind (out e)
              (run (format nil "<xsl:stylesheet version=\"3.0\" xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\" xmlns:xs=\"http://www.w3.org/2001/XMLSchema\" exclude-result-prefixes=\"xs\"><xsl:template match=\"/\"><xsl:variable name=\"r\" as=\"item()*\">~a</xsl:variable><xsl:variable name=\"rn\" as=\"node()*\" select=\"$r[. instance of node()]\"/><xsl:variable name=\"cs\" as=\"node()*\" select=\"/cases/case\"/><out nodes=\"{count($rn)}\" same=\"{count($rn intersect $cs)}\"/></xsl:template></xsl:stylesheet>" inner))
            (is label (and (null e)
                           (equal (attr out "nodes") "6")
                           (equal (attr out "same") want))))))

      ;; copy-of's two must-not-change cells, the same pair the
      ;; xsl:evaluate cells pin: §11.4 confines the merging rule to a
      ;; sequence "used to form the content of a node", and both of
      ;; these ARE that.
      (multiple-value-bind (out e)
          (run (sheet "<xsl:copy-of select=\"(1,2,3)\"/>" :as nil))
        (is "copy-of with NO as=: a temporary tree still merges"
            (and (null e) (equal (profile out) '(1 1 0 0 0)))))
      (multiple-value-bind (out e)
          (run "<xsl:stylesheet version=\"3.0\" xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\"><xsl:template match=\"/\"><out><xsl:copy-of select=\"(1,2,3)\"/></out></xsl:template></xsl:stylesheet>")
        (is "copy-of straight into an element still joins with one space"
            (and (null e) (search "<out>1 2 3</out>" out))))

      ;; ---------------- THE SEQUENCE SINK: the other six tags ----------
      ;; Slice 6. These six never had a clause and fell to
      ;; COLLECT-CONSTRUCTOR-ITEMS' `t' fallback, which ran the
      ;; instruction as its own one-instruction temporary tree. That
      ;; broke TWO things at once, and an arity-only probe can only see
      ;; the first: adjacent atomics merged (§5.7.1 applied to a
      ;; sequence §11.4 exempts) AND every node was deep-copied on the
      ;; way through. Both are gone because the fallback now runs the
      ;; instruction into a NAV:SEQUENCE-SINK instead — no per-tag arm,
      ;; which is why fixing six tags LOWERED this function's
      ;; complexity (39 -> 38) rather than raising it.
      ;;
      ;; Every expectation below is Saxon-EE 12's answer on the same
      ;; stylesheet, not a reading of the spec.
      (dolist (spec '(("call-template"  "<xsl:call-template name=\"t3\"/>")
                      ("apply-templates" "<xsl:apply-templates select=\"/cases\"/>")
                      ("try"            "<xsl:try><xsl:sequence select=\"(1,2,3)\"/><xsl:catch><xsl:sequence select=\"0\"/></xsl:catch></xsl:try>")
                      ("iterate"        "<xsl:iterate select=\"1 to 3\"><xsl:sequence select=\".\"/></xsl:iterate>")
                      ("for-each-group" "<xsl:for-each-group select=\"1 to 3\" group-by=\".\"><xsl:sequence select=\"current-group()\"/></xsl:for-each-group>")
                      ("analyze-string" "<xsl:analyze-string select=\"'abc'\" regex=\"[a-c]\"><xsl:matching-substring><xsl:sequence select=\"1\"/></xsl:matching-substring></xsl:analyze-string>")))
        (destructuring-bind (label inner) spec
          (multiple-value-bind (out e) (run (sheet inner :templates t))
            (is (format nil "~a: three atomics stay three integers" label)
                (and (null e) (equal (profile out) '(3 0 3 0 0)))))))

      ;; BUG B — node IDENTITY. The five body-running tags pass the
      ;; SOURCE nodes; the RTF fallback used to hand back six copies,
      ;; and no arity cell could tell. xsl:copy-of is the control that
      ;; keeps this honest: it must still answer same=0 (§11.9.2 says
      ;; "construct a copy"), and Saxon agrees.
      (dolist (spec '(("call-template"   "<xsl:call-template name=\"tn\"/>" "6")
                      ("apply-templates" "<xsl:apply-templates select=\"/cases/case\"/>" "6")
                      ("try"             "<xsl:try><xsl:sequence select=\"/cases/case\"/><xsl:catch/></xsl:try>" "6")
                      ("iterate"         "<xsl:iterate select=\"/cases/case\"><xsl:sequence select=\".\"/></xsl:iterate>" "6")
                      ("for-each-group"  "<xsl:for-each-group select=\"/cases/case\" group-by=\"@n\"><xsl:sequence select=\"current-group()\"/></xsl:for-each-group>" "6")))
        (destructuring-bind (label inner want) spec
          (multiple-value-bind (out e) (run (identity-sheet inner))
            (is (format nil "~a: nodes arrive BY REFERENCE (same=~a)" label want)
                (and (null e)
                     (equal (attr out "nodes") "6")
                     (equal (attr out "same") want))))))

      ;; The sequence sink must still BUILD nodes. This cell is not
      ;; decoration: it went red on the sink's first run with
      ;; `XTDE0450: cannot create an element here', because
      ;; REFUSE-NODE-IN-ITEM-BUILDER asked ITEM-BUILDER-P — a question
      ;; about representation — where it meant to ask about xsl:map's
      ;; CONTENT MODEL, and the two stopped coinciding the moment a
      ;; second item sink existed. MAP-BUILDER-P now asks the second.
      (multiple-value-bind (out e)
          (run (sheet "<a/><b/><xsl:sequence select=\"7\"/>"))
        (is "the sink still BUILDS nodes: two elements and an atomic"
            (and (null e) (equal (profile out) '(3 2 1 0 0)))))
      ;; ...and the narrowing must not have gone too far: xsl:map's own
      ;; content model still refuses a constructed node (§21.1).
      (multiple-value-bind (out e)
          (run "<xsl:stylesheet version=\"3.0\" xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\" xmlns:map=\"http://www.w3.org/2005/xpath-functions/map\"><xsl:template match=\"/\"><xsl:variable name=\"m\" as=\"map(*)\"><xsl:map><a/></xsl:map></xsl:variable><out n=\"{map:size($m)}\"/></xsl:template></xsl:stylesheet>")
        (declare (ignore out))
        (is "xsl:map still refuses a constructed node (XTDE0450)"
            (and e (search "XTDE0450" e))))

      ;; ---------------- the sink's STRUCTURE, and its two traps -------
      ;; These six cells exist because the falsification pass found two
      ;; mutations INERT, and closing each one found a real defect the
      ;; differential had not covered.
      ;;
      ;; NESTING (mutation P3 was inert without these): the sink tracks
      ;; an element DEPTH, and the first cells only ever built
      ;; siblings, so breaking the depth bookkeeping changed nothing.
      (multiple-value-bind (out e) (run (sheet "<a><b/><c/></a><d/>"))
        (is "nested construction yields the OUTER elements only"
            (and (null e) (equal (profile out) '(2 2 0 0 0)))))
      (multiple-value-bind (out e) (run (sheet "<a><b><c/></b></a>"))
        (is "two levels of nesting still yield ONE item"
            (and (null e) (equal (profile out) '(1 1 0 0 0)))))

      ;; COPY THROUGH THE SINK (mutation P6 was inert without these,
      ;; and closing it found TWO live bugs, not a bad mutation).
      ;; xsl:copy-of NESTED inside one of the six body-running tags
      ;; reaches the sequence sink instead of slice 5's clause, and
      ;; took the old EMIT-RESULT-SEQUENCE path: its atomics merged,
      ;; and — worse — its nodes arrived BY REFERENCE, because a
      ;; SEQUENCE-SINK inherited ITEM-SINK's "push what you are
      ;; handed". A %SINK-COPY event MEANS copy. Saxon: six nodes,
      ;; none of them the source nodes.
      (multiple-value-bind (out e) (run (sheet "<xsl:call-template name=\"tm\"/>" :templates t))
        (is "copy-of nested in call-template: atomics stay three items"
            (and (null e) (equal (profile out) '(3 0 3 0 0)))))
      (multiple-value-bind (out e) (run (identity-sheet "<xsl:call-template name=\"tc\"/>"))
        (is "copy-of nested in call-template: nodes are COPIES (same=0)"
            (and (null e) (equal (attr out "nodes") "6") (equal (attr out "same") "0"))))
      (multiple-value-bind (out e)
          (run (identity-sheet "<xsl:for-each select=\"/cases/case\"><xsl:copy/></xsl:for-each>"))
        (is "xsl:copy through the sink is a copy too (same=0)"
            (and (null e) (equal (attr out "nodes") "6") (equal (attr out "same") "0"))))

      ;; validation= still applies on the collecting route. The
      ;; item-builder arm is FIRST in EXEC-COPY-OF's cond, so it would
      ;; be easy for it to bypass §19.1 silently; it does not, because
      ;; COPY-OF-RESULT-ITEMS calls the same COPY-OF-VALIDATE-ITEM the
      ;; emit route does — which is the whole reason slice 5 extracted
      ;; it rather than inlining the two cond arms twice.
      (multiple-value-bind (out e)
          (run (identity-sheet "<xsl:copy-of select=\"/cases/case\" validation=\"strip\"/>"))
        (is "copy-of with validation= still copies, six nodes, same=0"
            (and (null e) (equal (attr out "nodes") "6") (equal (attr out "same") "0"))))

      ;; THE STATE QUESTION. Inside an open element a copy-of is that
      ;; element's CONTENT, so the tree rules apply and the item rules
      ;; do not. Dispatching on ITEM-BUILDER-P — the sink's TYPE —
      ;; sent an ITEM event to the inner piece builder, which refuses
      ;; one outright ("sink PIECE-BUILDER does not accept ITEM").
      ;; NAV:SINK-COLLECTING-ITEMS-P asks the sink's STATE instead.
      (multiple-value-bind (out e)
          (run (sheet "<a><xsl:copy-of select=\"/cases/case\"/></a>"))
        (is "copy-of INSIDE an open element is that element's content"
            (and (null e) (equal (profile out) '(1 1 0 0 0)))))

      ;; ---------------- THE ITEM SINK ----------------
      ;; EXEC-EVALUATE's own emit path, which the typed-variable cells
      ;; above do NOT reach: they go through COLLECT-CONSTRUCTOR-ITEMS
      ;; and never build a sink at all. This cell is the only one that
      ;; exercises the ITEM-BUILDER-P arm, and it exists because
      ;; falsification said so — reverting EXEC-EVALUATE to its old
      ;; two-arm cond left the whole guard GREEN until this was added.
      ;; An xsl:map is an item sink, and a map is the one item kind that
      ;; CANNOT survive being merged into a text node (§21.1 makes that
      ;; XTDE0450), so the two arms give visibly different answers here.
      (multiple-value-bind (out e)
          (run "<xsl:stylesheet version=\"3.0\" xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\" xmlns:map=\"http://www.w3.org/2005/xpath-functions/map\" xmlns:xs=\"http://www.w3.org/2001/XMLSchema\" exclude-result-prefixes=\"xs map\"><xsl:template match=\"/\"><xsl:variable name=\"m\" as=\"map(*)\"><xsl:map><xsl:evaluate xpath=\"'map{1:&quot;a&quot;, 2:&quot;b&quot;}'\" context-item=\".\"/></xsl:map></xsl:variable><out size=\"{map:size($m)}\" one=\"{$m(1)}\"/></xsl:template></xsl:stylesheet>")
        (is "into an ITEM SINK (xsl:map), maps arrive as maps"
            (and (null e) (search "size=\"2\"" out) (search "one=\"a\"" out))))

      ;; xsl:evaluate's OWN as= (§10.4), which is a different attribute
      ;; from the containing variable's and is applied by
      ;; EVALUATE-RESULT-ITEMS itself. Both cells exist because
      ;; falsification said so: a first attempt put as="xs:double*" on
      ;; the VARIABLE, and deleting the instruction's coercion outright
      ;; left that green — the variable binding coerces too, so the
      ;; cell was measuring the wrong one of two conversions. Putting
      ;; the type on the instruction is what reaches this code.
      ;;
      ;; Integer-to-double is a promotion the function conversion rules
      ;; DO perform; integer-to-string is not (XTTE0570), which is why
      ;; the promotion cell uses a numeric type.
      (multiple-value-bind (out e)
          (run (sheet "<xsl:evaluate xpath=\"'(1,2,3)'\" context-item=\".\" as=\"xs:double*\"/>"))
        (is "the instruction's own as=xs:double* promotes each item"
            (and (null e)
                 (equal (attr out "count") "3")
                 (equal (attr out "ints") "0"))))
      (multiple-value-bind (out e)
          (run (sheet "<xsl:evaluate xpath=\"'(1,2,3)'\" context-item=\".\" as=\"xs:date*\"/>"))
        (declare (ignore out))
        ;; XPTY0004 since 2026-09-07 (the evaluate arc): §10.4 converts
        ;; the result "using the function conversion rules. This may
        ;; cause a type error" and names no code of its own — XTTE3210
        ;; is the context-item cardinality error two sentences on, and
        ;; XSLT30TS evaluate-023 accepts XPTY0004|XTTE0780, not it.
        (is "the instruction's own as= mismatch is XPTY0004 (the function conversion rules)"
            (and e (search "XPTY0004" e))))

      ;; ---------------- WHAT MUST NOT CHANGE ----------------
      ;; §11.4 confines the merging rule to a sequence "used to form the
      ;; content of a node". These two cells ARE that, so merging is
      ;; CORRECT here and a fix that changed them would be a regression.
      (cell "NO as=: a temporary tree still merges (§5.7.1)"
            "(1,2,3)" '(1 1 0 0 0) :as nil)
      (multiple-value-bind (out e)
          (run "<xsl:stylesheet version=\"3.0\" xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\"><xsl:template match=\"/\"><out><xsl:evaluate xpath=\"'(1,2,3)'\" context-item=\".\"/></out></xsl:template></xsl:stylesheet>")
        (is "emitted straight into an element, atomics still join with one space"
            (and (null e) (search "<out>1 2 3</out>" out))))

      ;; ---------------- THE ERROR LEGS ----------------
      ;; Verified against Saxon-EE 12 on the chip that opened the arc:
      ;; all five agree exactly. They were correct BEFORE this fix, so
      ;; they are regression guards rather than evidence for it — which
      ;; is worth saying, per memory feedback_falsify_the_guard.
      (dolist (spec '(("XTDE3160 for a string that does not parse" "1 +" "XTDE3160")
                      ;; unprefixed since i418: internal record of 2026-12-06 judges the target's
                      ;; prefixes against its own static context (the
                      ;; instruction's in-scope namespaces, XSLT 3.0 §10.4.1),
                      ;; and this sheet declares no fn: prefix, so fn:filter
                      ;; would be XPST0081 before the type error is met; the
                      ;; default function namespace reaches the same function
                      ("XPTY0004 for a static type error in the target" "filter(1 to 10, 1)" "XPTY0004")
                      ("XPTY0004 for count(1)+xs:date(...)"
                       "count(1)+xs:date(&quot;2020-01-01&quot;)" "XPTY0004")
                      ("FORG0001 for xs:integer(&quot;abc&quot;)"
                       "xs:integer(&quot;abc&quot;)" "FORG0001")
                      ("FOAR0001 for 1 idiv 0" "1 idiv 0" "FOAR0001")))
        (destructuring-bind (label xpath code) spec
          (multiple-value-bind (out e) (run (sheet (evaluate-of xpath)))
            (declare (ignore out))
            (is label (and e (search code e))))))
      ;; And with the feature off, every one of them is XTDE3175 first.
      (multiple-value-bind (out e) (run (sheet (evaluate-of "(1,2,3)")) :enabled nil)
        (declare (ignore out))
        (is "disabled: XTDE3175 regardless of the target expression"
            (and e (search "XTDE3175" e))))

      ;; ---------------- THE QUOTES, BOTH DIRECTIONS ----------------
      (let ((art (artefact-text)))
        (is "the tracked artefact src/xslt/sequence-result-30.xml exists" art)
        (when art
          (let ((corpus (squeeze (strip-markup art))))
            (dolist (q +quotes+)
              (destructuring-bind (section text) q
                (is (format nil "quote from ~a is verbatim in the artefact" section)
                    (search (squeeze text) corpus))))
            ;; The artefact must still be about the REC, and about all
            ;; four sections — a re-extraction that silently lost one
            ;; would leave every quote above still passing from the
            ;; three that remain.
            (is "artefact names the 8 June 2017 Recommendation"
                (search "W3C Recommendation 8 June 2017" art))
            (is "artefact carries all four scoped sections"
                (search "sections-in-scope=\"4\"" art))
            (dolist (id '("sequence-constructors" "dynamic-xpath"
                          "creating-text-nodes" "copy-of"))
              (is (format nil "artefact carries section ~a" id)
                  (search (format nil "<section id=\"~a\"" id) art)))))))
    (values pass fail)))
