;;;; cast-error-code-census.lisp — WHICH error code a failing cast owes.
;;;;
;;;; The third exercise of `.claude/skills/judgment-census`, against
;;;; `docs/census-targets/cast-error-code-assignment.md` (2026-08-28).
;;;;
;;;; THE JUDGMENT, and why it is not the one the two sibling censuses
;;;; closed. `temporal-lexical-census` and `numeric-binary-lexical-census`
;;;; decide WHEN a cast refuses — membership of a lexical form in a
;;;; type's lexical space. This one decides WHICH CODE it raises once it
;;;; has refused. F&O 3.0 §18 assigns by the KIND of failure:
;;;;
;;;;   the (ST, TT) pair is not supported at all      -> XPTY0004
;;;;   TT is NOTATION / anySimpleType / anyAtomicType -> XPST0080
;;;;   the value is outside TT's LEXICAL space        -> FORG0001
;;;;   well-formed, but no image in TT's VALUE space  -> FOCA0002
;;;;   over the implementation's magnitude limits     -> FODT0001 /
;;;;                                                     FOAR0002
;;;;
;;;; The engine collapsed the middle two: `cast-result-valid-p` failing
;;;; raised FORG0001 unconditionally, so `xs:integer(xs:double('NaN'))`
;;;; — a value that IS in xs:double's lexical space and simply has no
;;;; image among the integers — was blamed on its lexical form. 93 QT3
;;;; cases had been failing on it.
;;;;
;;;; WHAT THE RUN FOUND THAT THE TARGET DID NOT, all of it measured and
;;;; all of it recorded back into the target file:
;;;;
;;;;   * K2, K3 and K4 of the target's four-mechanism kill floor are
;;;;     NOT DEFECTS. K3 (7 cells) and K4 (2 cells) are corpus <any-of>
;;;;     cases whose value branch this engine takes — and SaxonC returns
;;;;     the identical values. K2 reads XPath 2.0 semantics onto a 3.0
;;;;     engine: F&O 3.0 §18.2 says in terms "This version also removes
;;;;     the rule that only a string literal (rather than a dynamic
;;;;     string) may be cast to an xs:QName", and the corpus carries the
;;;;     versioned pair that settles it — `K-SeqExprCast-422` (spec
;;;;     XP20, wants XPTY0004) beside `-422a` (spec XP30+, wants
;;;;     FORG0001, which is what we raise).
;;;;   * The domain is 95 corpus cases in TWO sets, not 93 in one:
;;;;     `misc/CombinedErrorCodes.xml` holds `FOCA0002_1`, which no
;;;;     named-cell check over the other set could have found.
;;;;   * The repair had to go BEFORE the constructor, not at the raise
;;;;     site the target nominated. Placed after, 12 of the 84 cells
;;;;     moved; the other 72 were already being refused by a FACET
;;;;     validator comparing NaN against xs:positiveInteger's
;;;;     :MIN-INCLUSIVE — F&O §18.3.4's step three answering a question
;;;;     step two had settled.
;;;;
;;;; WHY IT MINES AT RUN TIME. Same reason as its two siblings: a suite
;;;; that reads the corpus every run cannot drift from it, because its
;;;; cells ARE the corpus. Reading is LEXICAL-CENSUS-MINER's, shared.
;;;;
;;;; POLARITY. 84 of the 84 designed cells expect an error, so an
;;;; instrument that raised FOCA0002 for everything would score
;;;; perfectly on that leg alone. The ACCEPT and CONTROL legs are the
;;;; companion that makes the score mean something, and the corpus leg
;;;; carries 470 cells that must STAY FORG0001 for the same reason.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "LEXICAL-CENSUS-MINER")
    (load (merge-pathnames "test/lexical-census-miner.lisp"
                           (asdf:system-source-directory :cl-xml-vocabularies)))))

(defpackage #:cast-error-code-census
  (:use #:cl)
  (:local-nicknames (#:lcm #:lexical-census-miner))
  (:export #:check))

(in-package #:cast-error-code-census)

;;; ===================================================================
;;; The door
;;; ===================================================================

(defun door (expr)
  "Put EXPR to the XPath front door and report what came back:
   a code string, :NO-ERROR, :UNCODED, or :UNPARSEABLE.

   :UNCODED is its own answer rather than a failure code, because a
   failing cast that carries no code at all fails THIS judgment in a
   different way from one that carries the wrong code, and folding
   them together would hide which."
  (handler-case (progn (cl-xml-vocabularies/eval:evaluate-xpath expr) :no-error)
    (error (e)
      (let ((code (cl-ppcre:scan-to-strings "[A-Z]{4}[0-9]{4}"
                                            (princ-to-string e))))
        (cond ((null code) :uncoded)
              ((string= code "XPST0003") :unparseable)
              (t code))))))

(defun cast-shaped-p (expr)
  "Is EXPR a cast expression or a constructor call?

   A deliberately PERMISSIVE filter, and the permissiveness is the
   point. Both of this miner's sibling shapes have been burned by
   tight matching — `[A-Za-z]+` could not match `base64Binary`, and a
   `K*-SeqExprCast` name filter missed `CastAs690`. Here the shape does
   not have to identify the cell, only to exclude the XQuery prolog and
   flwor cases that share these test-sets without making this
   judgment."
  (or (search " cast as " expr)
      (cl-ppcre:scan "(^|[^-A-Za-z0-9])xs:[A-Za-z0-9]+\\s*\\(" expr)))

;;; ===================================================================
;;; The declared residue — a TRIPLE ratchet
;;; ===================================================================

(defparameter +declared-uncoded+
  '()
  "Cells where a cast FAILS and answers NO CODE AT ALL — this
   judgment's loudest failure, declared rather than fixed.

   EMPTY since 2026-10-04: the two rows below (CastAs672, XPTY0004_04)
   were retired when APPLY-CAST-EXPRESSION's multi-item refusal took
   XPTY0004, the code CAST-VALUE's twin of it already raised
   (narrative engine-gaps-2026-10, arc C). This census reported them
   stale itself. What follows is their history, kept as written.

   Both remaining rows are CARDINALITY refusals: a three- or two-item
   sequence is not a single atomic value, so the code owed is XPTY0004
   and the judgment is `is this operand admissible at all`, not `which
   code does a failing cast owe`. A different question, left to
   whatever answers it.

   DO NOT be misled by the QT3 driver disagreeing about these two. It
   reports `CastAs672: expected XPTY0004, raised XPDY0000` where this
   list says NO CODE AT ALL, and both are right: the condition's code
   slot is genuinely NIL (verified 2026-08-28 — `cast as: cannot cast a
   sequence of 3 items`, raised by an UNTYPED `eval-error`), and the
   driver renders an absent code as XPDY0000, the unclassified-dynamic
   default. Two instruments, one fact, different spellings of `absent`.

   THE THREE xs:duration ROWS ARE GONE (2026-08-28, one commit after
   the census landed), and how they went is the point of this
   comment's second half. They were the CONSTRUCTOR door answering a
   bare SIMPLE-ERROR — `xs:duration(\"\")` — where `\"\" cast as
   xs:duration` answered FORG0001, because the perception layer
   (`WITH-CAST-LEXICAL-ERRORS`) was applied per DOOR at five sites and
   the constructor was a sixth nobody had wrapped. It now lives inside
   CAST-VALUE, the meet all six share.

   A TRIPLE RATCHET, and this list is the first thing in the codebase
   to have exercised the middle arm in anger: an UNDECLARED uncoded
   cell fails; a DECLARED one that has started answering a code fails;
   and a DECLARED one the mine never even presented fails too. When
   the constructor door was repaired the suite went red with three
   named lines — *K-SeqExprCast-147 is in +DECLARED-UNCODED+ but now
   answers FORG0001 — delete the entry and its argument* — which is
   the whole reason the arm exists. A one-way ledger would have gone
   green and kept three declarations for a defect that no longer
   existed, which is how fn:filter hid for eight days.

   The third arm has its own history: the first five names here were
   written from a bucket SAMPLE rather than the full list, three were
   wrong, and nothing said so — three undeclared failures reported,
   three dead declarations silent. A ledger that cannot notice its own
   dead entries is a ledger that cannot be trusted to be short.")

(defun declared-uncoded-p (name)
  (assoc name +declared-uncoded+ :test #'string=))

(defun check-declared-uncoded-live (cells)
  "The ratchet's THIRD arm: every entry in +DECLARED-UNCODED+ must
   correspond to a cell the mine actually produced. A declaration
   naming a case that is not in the set is not harmless — it is a
   ledger entry no measurement can ever retire."
  (let ((fail 0))
    (dolist (entry +declared-uncoded+)
      (unless (assoc (first entry) cells :test #'string=)
        (incf fail)
        (format t "  FAIL +DECLARED-UNCODED+ names ~a, which the mine did not ~
                   produce — a dead declaration; delete it or find out why the ~
                   cell vanished~%" (first entry))))
    fail))

;;; ===================================================================
;;; Leg 1 — the CORPUS
;;; ===================================================================

(defparameter +corpus-floor+ 1200
  "Below this many scorable cells the mine is broken, not the corpus.

   A FLOOR GUARDS AGAINST ZERO AND NOTHING ELSE — the lesson the
   numeric/binary run paid for, where `[A-Za-z]+` silently dropped every
   base64Binary case and left counts that looked entirely plausible.
   CHECK-NAMED-CELLS below is the guard against a partial mine, and it
   is the one that matters.")

(defparameter +named-cells+
  '(("K2-SeqExprCast-242" "the head of the contiguous FOCA0002 block")
    ("K2-SeqExprCast-299" "the one FOCA0002 case with a second permitted code")
    ("CastAs180"          "the OTHER corpus shape — `xs:S(\"v\") cast as xs:T`")
    ("CastAs217"          "…and its sibling")
    ("CastAs213"          "an <any-of> of two CODES: a cell, not an ambiguity")
    ("FOCA0002_1"         "in misc/CombinedErrorCodes.xml — a WHOLE SET the target never named")
    ("K-SeqExprCast-422a" "the XP30+ half of the versioned QName pair"))
  "Cells that MUST be in the generated set, each with why it is here.

   *A floor cannot see a partial mine.* Every entry answers a specific
   way the mine could go quietly wrong: two corpus shapes, two corpus
   SETS, the two flavours of <any-of>, and the spec-dependency read
   without which `K-SeqExprCast-422`'s 2.0 expectation would indict a
   3.1 engine.")

(defun check-named-cells (cells)
  (let ((fail 0))
    (dolist (entry +named-cells+)
      (destructuring-bind (name why) entry
        (unless (assoc name cells :test #'string=)
          (incf fail)
          (format t "  FAIL named-cell ~a ABSENT from the mine — ~a~%" name why))))
    ;; K-SeqExprCast-422 is the converse check: it MUST be excluded.
    (when (assoc "K-SeqExprCast-422" cells :test #'string=)
      (incf fail)
      (format t "  FAIL K-SeqExprCast-422 is IN the mine — its spec=\"XQ10 XP20\" ~
                 dependency should have excluded it; it demands XPTY0004 where ~
                 F&O 3.0 demands FORG0001~%"))
    fail))

(defun check-corpus-leg (verbose)
  "Every cast-shaped corpus case whose <result> is error codes ALONE:
   if the engine raises a code, it must be one the corpus permits.

   THREE ANSWERS ARE COUNTED BUT NOT SCORED, and each is reported so
   the leg cannot imply coverage it does not have:

     :NO-ERROR      a MISSING REFUSAL — a different judgment (WHETHER
                    to refuse, not WHICH code), out of this census's
                    scope by the target's own reasoning, and the reason
                    the 11 general-comparison survivors are not swept in
     :UNPARSEABLE   out of reach of the XPath text front end (an XQuery
                    flwor), not a wrong code
     :UNCODED       scored against +DECLARED-UNCODED+, both ways"
  (multiple-value-bind (all ambiguous no-error wrong-version) (lcm:mine-code-cells)
    (let ((cells (remove-if-not (lambda (c) (cast-shaped-p (second c))) all))
          (pass 0) (fail 0) (missing-refusal 0) (unparseable 0) (uncoded 0))
      (format t "  corpus: ~d cast-shaped cell(s) of ~d error-expecting; ~
                 not cells: ~d <any-of> value-or-error, ~d expect a value, ~
                 ~d wrong spec/xsd version~%"
              (length cells) (length all) ambiguous no-error wrong-version)
      (incf fail (check-named-cells cells))
      (incf fail (check-declared-uncoded-live cells))
      (when (< (length cells) +corpus-floor+)
        (incf fail)
        (format t "  FAIL corpus mine returned ~d cells, below the floor of ~d — ~
                   the MINER is broken, not the engine~%"
                (length cells) +corpus-floor+))
      (dolist (cell cells)
        (destructuring-bind (name expr codes) cell
          (let ((got (door expr)))
            (case got
              (:no-error (incf missing-refusal))
              (:unparseable (incf unparseable))
              (:uncoded
               (incf uncoded)
               (unless (declared-uncoded-p name)
                 (incf fail)
                 (format t "  FAIL ~a: cast failed with NO ERROR CODE where ~
                            ~{~a~^ or ~} is owed — ~a~%" name codes expr)))
              (t
               (cond
                 ((declared-uncoded-p name)
                  (incf fail)
                  (format t "  FAIL ~a is in +DECLARED-UNCODED+ but now answers ~a ~
                             — delete the entry and its argument~%" name got))
                 ((member got codes :test #'string=) (incf pass))
                 (t (incf fail)
                    (format t "  FAIL ~a: expected ~{~a~^ or ~}, raised ~a — ~a~%"
                            name codes got expr))))))))
      (format t "  corpus: ~d scored pass, ~d fail; unscored: ~d missing refusal ~
                 (a different judgment), ~d unparseable, ~d uncoded~%"
              pass fail missing-refusal unparseable uncoded)
      (when verbose
        (format t "    the missing-refusal count is REPORTED, not hidden: those ~
                   cells decide WHETHER to refuse, which is the judgment the ~
                   temporal and numeric/binary censuses closed for the lexical ~
                   family and which this one deliberately does not touch.~%"))
      (values pass fail))))

;;; ===================================================================
;;; Leg 2 — the DESIGNED cells, expectation DERIVED
;;; ===================================================================

(defparameter +special-values+ '("NaN" "INF" "-INF"))
(defparameter +special-sources+ '("float" "double"))

(defparameter +value-space-targets+
  '("decimal" "integer" "long" "int" "short" "byte"
    "unsignedLong" "unsignedInt" "unsignedShort" "unsignedByte"
    "nonNegativeInteger" "nonPositiveInteger"
    "positiveInteger" "negativeInteger")
  "xs:decimal and the thirteen built-in integer types — the closed
   target set of F&O §18.1.2.3 and §18.1.2.4, reached for the derived
   thirteen through §18.3.4's step two.

   Deliberately a SECOND spelling of the engine's own
   +INTEGER-FAMILY-TYPE-NAMES+ rather than a reference to it: a suite
   that imports the implementation's list can only ever agree with it,
   and this list is transcribed from the SPEC. If they ever disagree
   that is the finding, and it is one an import would erase.")

(defparameter +other-targets+
  '("float" "double" "boolean" "string" "untypedAtomic")
  "Targets NOT in the value-space rule, for which the same special
   values must NOT produce FOCA0002. The rule is a corner, and a corner
   is only demonstrated by showing where it stops.")

(defun designed-cells ()
  "(expr expected-code) over the full closed domain, expectation
   DERIVED from the F&O rule rather than written per cell — the
   distinction the method insists on, because a hand-written
   expectation encodes the author's model, which is what was wrong the
   two times this went wrong."
  (let (cells)
    (dolist (target (append +value-space-targets+ +other-targets+))
      (dolist (source +special-sources+)
        (dolist (v +special-values+)
          (push (list (format nil "xs:~a(xs:~a('~a'))" target source v)
                      (if (member target +value-space-targets+ :test #'string=)
                          "FOCA0002"
                          :not-foca0002))
                cells))))
    (nreverse cells)))

(defun check-designed-leg ()
  (let ((pass 0) (fail 0))
    (dolist (cell (designed-cells))
      (destructuring-bind (expr expected) cell
        (let ((got (door expr)))
          (cond
            ((and (stringp expected) (equal got expected)) (incf pass))
            ((stringp expected)
             (incf fail)
             (format t "  FAIL designed ~a: expected ~a, got ~a~%" expr expected got))
            ;; :not-foca0002 — anything but FOCA0002 conforms here; the
            ;; cell exists to show the rule STOPS, not to pin a value.
            ((equal got "FOCA0002")
             (incf fail)
             (format t "  FAIL designed ~a: FOCA0002 leaked to a target outside ~
                        §18.1.2.3/§18.1.2.4's closed set~%" expr))
            (t (incf pass))))))
    (format t "  designed: ~d pass, ~d fail (~d value-space cells + ~d ~
               where the rule must NOT reach)~%"
            pass fail
            (* (length +value-space-targets+) 6) (* (length +other-targets+) 6))
    (values pass fail)))

;;; ===================================================================
;;; Leg 3 — MUST-ACCEPT, the polarity companion
;;; ===================================================================

(defparameter +must-accept+
  '(("xs:integer(xs:double('3.7'))"            "3")
    ("xs:integer(xs:double('-3.7'))"           "-3")
    ("xs:decimal(xs:double('1.5'))"            "1.5")
    ("xs:integer(xs:decimal('42'))"            "42")
    ("xs:positiveInteger(xs:double('7'))"      "7")
    ("xs:byte(xs:double('-8'))"                "-8")
    ("xs:unsignedByte(xs:double('200'))"       "200")
    ("string(xs:double(xs:float('NaN')))"      "NaN")
    ("string(xs:float(xs:double('INF')))"      "INF")
    ("string(xs:boolean(xs:double('NaN')))"    "false")
    ("string(xs:string(xs:double('-INF')))"    "-INF"))
  "Casts that must keep WORKING, with the value they must produce.

   Every designed cell in leg 2's value-space half expects an error, so
   an instrument that raised FOCA0002 unconditionally would look
   perfect there. These are the cells that refuse that reading, and the
   last four are the sharp ones: NaN and INF cast to float, double,
   boolean and string are the SAME special values against targets the
   rule does not cover, and they must come through as values.")

(defun check-accept-leg ()
  (let ((pass 0) (fail 0))
    (dolist (cell +must-accept+)
      (destructuring-bind (expr want) cell
        (let* ((got (handler-case
                        (princ-to-string
                         (cl-xml-vocabularies/fn::to-xpath-string
                          (cl-xml-vocabularies/eval:evaluate-xpath expr)))
                      (error (e) (format nil "ERROR ~a"
                                         (let ((s (princ-to-string e)))
                                           (subseq s 0 (min 60 (length s)))))))))
          (if (string= got want)
              (incf pass)
              (progn (incf fail)
                     (format t "  FAIL accept ~a: want ~s, got ~s~%" expr want got))))))
    (format t "  accept: ~d pass, ~d fail~%" pass fail)
    (values pass fail)))

;;; ===================================================================
;;; Leg 4 — CONTROLS that must not move
;;; ===================================================================

(defparameter +controls+
  '(("'foo' cast as xs:NOTATION"        "XPST0080")
    ("'foo' cast as xs:anySimpleType"   "XPST0080")
    ("'foo' cast as xs:anyAtomicType"   "XPST0080")
    ("xs:integer('nine')"               "FORG0001")
    ("xs:integer('NaN')"                "FORG0001")
    ("xs:decimal('INF')"                "FORG0001")
    ("xs:integer('-INF')"               "FORG0001")
    ("xs:byte(xs:double('300'))"        "FORG0001")
    ("xs:positiveInteger(xs:double('0'))" "FORG0001")
    ("xs:negativeInteger(xs:double('5'))" "FORG0001")
    ("xs:dateTime(xs:double('NaN'))"    "XPTY0004")
    ("xs:hexBinary(xs:double('NaN'))"   "XPTY0004"))
  "The codes that must be UNCHANGED by this census's repair.

   The three XPST0080 rows are the target's own named controls. The
   four STRING-source rows are the ones that matter most: `xs:integer('NaN')`
   is a LEXICAL failure — 'NaN' is not in xs:integer's lexical space —
   and it must stay FORG0001 even though the same three words name the
   value that owes FOCA0002 from a numeric source. That single
   distinction is the whole census: the code follows the KIND of
   failure, not the spelling of the value.

   The last four are the closed set's edges: a facet violation from a
   NON-special numeric source stays FORG0001, and an unsupported (ST,TT)
   pair stays XPTY0004.")

(defun check-control-leg ()
  (let ((pass 0) (fail 0))
    (dolist (cell +controls+)
      (destructuring-bind (expr want) cell
        (let ((got (door expr)))
          (if (equal got want)
              (incf pass)
              (progn (incf fail)
                     (format t "  FAIL control ~a: want ~a, got ~a~%" expr want got))))))
    (format t "  controls: ~d pass, ~d fail~%" pass fail)
    (values pass fail)))

;;; ===================================================================
;;; Leg 5 — SAXON, the oracle beyond the corpus
;;; ===================================================================

(defvar *saxon-loaded* nil)

(defun saxon-ready-p ()
  (unless *saxon-loaded*
    (setf *saxon-loaded* t)
    (handler-case (load (merge-pathnames "tools/saxon-differential.lisp"
                                         (asdf:system-source-directory :cl-xml-vocabularies)))
      (error () nil)))
  (let ((f (find-symbol "SAXON-AVAILABLE-P" "SAXON-DIFFERENTIAL")))
    (and f (fboundp f) (handler-case (funcall f) (error () nil)))))

(defun %xml-escape (s)
  (with-output-to-string (o)
    (loop for c across s
          do (case c (#\& (write-string "&amp;" o))
               (#\< (write-string "&lt;" o))
               (#\> (write-string "&gt;" o))
               (#\" (write-string "&quot;" o))
               (t (write-char c o))))))

(defun door-saxon (expr)
  "The reference implementation's answer for EXPR, as a code string,
   the value, or :UNUSABLE.

   Via `xsl:try/@catch` rather than `castable as`, because this
   judgment is about WHICH code and a boolean cannot say. Two harness
   bugs were paid for getting here, both caught by a `1 + 1` control
   answering something other than 2: the SAXON-XSLT package does not
   exist until SAXON-AVAILABLE-P loads it, and `$err:code` needs
   `xmlns:err` declared — an undeclared prefix fails STYLESHEET
   COMPILATION, so every cell answers the same harness error, which is
   the uniform-probe tell in its purest form."
  (handler-case
      ;; FP TRAPS MASKED, and this is not defensive noise. SaxonC is a
      ;; NATIVE library called in-process, and an expression whose
      ;; evaluation overflows or produces NaN — `xs:float('1e40')`,
      ;; `xs:double('0') div xs:double('0')` — trips SBCL's trap mask on
      ;; the way back out. Unmasked, three of the beyond-corpus cells
      ;; reported "Saxon answered neither a value nor a code", which is
      ;; a statement about this bridge and not about Saxon: those are
      ;; precisely the overflow cells the oracle is here to arbitrate,
      ;; so the harness was silent exactly where it was needed.
      (let ((r (string-trim '(#\Space #\Newline #\Return)
                (sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :underflow :inexact)
                 (funcall (find-symbol "TRANSFORM-STRING" "SAXON-DIFFERENTIAL")
                  (format nil "<xsl:stylesheet version='3.0' ~
xmlns:xsl='http://www.w3.org/1999/XSL/Transform' ~
xmlns:xs='http://www.w3.org/2001/XMLSchema' ~
xmlns:err='http://www.w3.org/2005/xqt-errors'><xsl:output method='text'/>~
<xsl:template match='/'><xsl:try><xsl:value-of select=\"~a\"/>~
<xsl:catch><xsl:value-of select=\"concat('ERR:',local-name-from-QName($err:code))\"/>~
</xsl:catch></xsl:try></xsl:template></xsl:stylesheet>" (%xml-escape expr))
                  "<r/>")))))
        (if (and (> (length r) 4) (string= "ERR:" r :end2 4)) (subseq r 4) r))
    (error () :unusable)))

(defparameter +saxon-declared-divergences+ '()
  "Cells where we deliberately differ from SaxonC, with the
   investigation that earned the exemption. A DOUBLE ratchet.

   EMPTY, and that is a measurement, not an omission. Saxon was asked
   about all 84 designed cells on 2026-08-28 and answered FOCA0002 to
   every one — two independent implementations of §18.1.2.3/§18.1.2.4
   landing in the same place. It also answered FOCA0002, not FOCA0001,
   for `xs:decimal(xs:double('1e400'))`, which is why FOCA0001 and
   FOCA0003 are recorded as unowed in src/eval/spec-codes.lisp rather
   than declared.")

(defparameter +saxon-cells+
  '("xs:decimal(xs:double('1e400'))"
    "xs:integer(xs:double('1e400'))"
    "xs:integer(xs:float('1e40'))"
    "xs:decimal(xs:float('-1e40'))"
    "xs:decimal(xs:double('0') div xs:double('0'))"
    "xs:positiveInteger(xs:double('NaN'))"
    "xs:positiveInteger(xs:float('INF'))"
    "xs:positiveInteger(xs:double('-INF'))"
    "xs:nonPositiveInteger(xs:double('NaN'))"
    "xs:unsignedByte(xs:float('-INF'))"
    "xs:integer('NaN')"
    "xs:decimal('INF')"
    "xs:byte(xs:double('300'))")
  "Cells BEYOND the corpus by construction, where our own reading of
   the spec is one voter and the weaker warrant.

   The six positiveInteger / nonPositiveInteger rows are the ones the
   census target required: positiveInteger appears nowhere in the
   corpus for this judgment, so the corpus's W3C-blessed expectation
   simply stops there. The four overflow rows matter more than they
   look — `xs:double('1e400')` is INF, so they test that the rule is on
   the VALUE and not on the literal 'INF' spelling, and they are where
   FOCA0001 would have been owed if this engine had a decimal limit.
   The last three are the negative controls: string sources and a plain
   facet violation, where Saxon must AGREE that FOCA0002 is wrong.")

(defun check-saxon-leg ()
  (let ((pass 0) (fail 0))
    (if (not (saxon-ready-p))
        (format t "  cast-error-code-census: SaxonC unavailable — ~d ~
                   beyond-corpus cell(s) NOT arbitrated by the reference ~
                   implementation this run (spec-derived warrant only)~%"
                (length +saxon-cells+))
        (dolist (expr +saxon-cells+)
          (let ((ours (door expr))
                (theirs (door-saxon expr))
                (declared (member expr +saxon-declared-divergences+ :test #'equal)))
            (cond
              ((eq theirs :unusable)
               (incf fail)
               (format t "  FAIL saxon ~a: Saxon answered neither a value nor a code~%" expr))
              ((and declared (equal ours theirs))
               (incf fail)
               (format t "  FAIL saxon ~a: a DECLARED divergence has STOPPED ~
                          diverging — delete the entry and its argument, or find ~
                          out what changed~%" expr))
              (declared (incf pass))
              ((equal ours theirs) (incf pass))
              (t (incf fail)
                 (format t "  FAIL saxon ~a: we ~a, Saxon ~a — a difference from ~
                            the reference implementation that nothing has ~
                            investigated. Argue it and declare it, or fix it.~%"
                         expr ours theirs))))))
    (format t "  saxon: ~d pass, ~d fail~%" pass fail)
    (values pass fail)))

;;; ===================================================================

(defun check (&key (verbose nil))
  "Run the census. Returns (values passed failed).

   Five legs, each answering a different question:

     CORPUS    — does the engine raise the code the W3C corpus names,
                 over every cast-shaped case in the three sets that
                 carry this judgment?
     DESIGNED  — over the full closed domain of F&O §18.1.2.3/.4,
                 including the six positiveInteger cells the corpus
                 does not have, with the expectation DERIVED from the
                 rule rather than written per cell — and including the
                 targets where the rule must NOT reach.
     ACCEPT    — do the casts that must keep working still work? The
                 polarity companion, without which a leg where every
                 cell expects an error means nothing.
     CONTROLS  — are the codes this repair must NOT change unchanged?
     SAXON     — does the reference implementation agree, on the cells
                 beyond the corpus where our reading is one voter?

   WHICH LEGS WERE INERT ON THE PRE-FIX BUILD, so a green run is not
   over-read: ACCEPT and CONTROLS were GREEN ON BOTH builds and cannot
   distinguish them — their job is to catch a regression this change
   might introduce, not to indict the old code. CORPUS (93 cells),
   DESIGNED (84) and SAXON (9 of 13) all went from red to green."
  (format t "~&cast-error-code-census:~%")
  (let ((pass 0) (fail 0))
    (flet ((leg (fn) (multiple-value-bind (p f) (funcall fn)
                       (incf pass p) (incf fail f))))
      (multiple-value-bind (p f) (check-corpus-leg verbose)
        (incf pass p) (incf fail f))
      (leg #'check-designed-leg)
      (leg #'check-accept-leg)
      (leg #'check-control-leg)
      (leg #'check-saxon-leg))
    (format t "  cast-error-code-census: ~d passed, ~d failed~%" pass fail)
    (values pass fail)))
