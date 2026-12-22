;;;; lexical-census-miner.lisp — the shared QT3 cell miner for the
;;;; lexical-space judgment censuses.
;;;;
;;;; ONE JUDGMENT, ONE MINER. Extracted 2026-08-27 from
;;;; test/temporal-lexical-census.lisp when the numeric/binary census
;;;; needed the same reader and the copy was about to become two. The
;;;; census suites differ in their types, their productions and their
;;;; doors; the way they READ the corpus is the same question and now
;;;; has one answer.
;;;;
;;;; WHY MINE AT RUN TIME. A suite that reads the corpus on every run
;;;; cannot drift from it, because its cells ARE the corpus.
;;;; Transcribed cells are a copy that ages. The previous temporal pass
;;;; probed values chosen from the author's own model of the lexical
;;;; space, fixed what it imagined, and left 85 named corpus cases it
;;;; never looked at.
;;;;
;;;; THE SCORING BUG THIS FILE EXISTS TO CLOSE. The temporal miner
;;;; scored a case as expecting-valid with
;;;;
;;;;     (not (search "FORG0001" codes))
;;;;
;;;; which is wrong twice, and both ways manufacture PHANTOM FAILURES
;;;; — an instrument reporting defects the engine does not have:
;;;;
;;;;   1. A corpus <any-of> permitting BOTH a value and FORG0001 says
;;;;      "either answer conforms". Scored as expecting-valid, it
;;;;      indicts an engine that took the other permitted branch. Two
;;;;      anyURI cells hit this during the 2026-08-27 numeric scoping
;;;;      sweep (`http:\\invalid>URI\someURI`, `foo://`).
;;;;   2. A case expecting a DIFFERENT error code (XPST0017, XPTY0004,
;;;;      XPST0080) is not a lexical-space case at all. Scored as
;;;;      expecting-valid, `xs:anyAtomic("1")` and `xs:name("input")`
;;;;      — both XPST0017 cases this engine handles correctly — were
;;;;      reported as failures.
;;;;
;;;; Neither bug changed the temporal verdict, because its type filter
;;;; excludes every cell that trips them. That is exactly why it
;;;; survived: A LATENT SCORING BUG IN A MINER IS INVISIBLE WHILE THE
;;;; CELLS IT MIS-SCORES ARE ABSENT. Ten phantom failures were the
;;;; first thing the numeric sweep produced.
;;;;
;;;; A THIRD SCORING BUG was found by running the repaired miner: a
;;;; case's `xsd-version` DEPENDENCY is part of its expectation. XSD 1.0
;;;; admits INF/-INF/NaN and not `+INF`; XSD 1.1 admits `+INF` as well,
;;;; and the corpus gates the difference explicitly —
;;;; K2-SeqExprCast-231/-232 carry xsd-version=1.0 and expect FORG0001
;;;; while -231a/-232a carry 1.1 and expect a value. A miner that reads
;;;; the <result> and ignores the <dependency> reports four phantom
;;;; failures against an engine that is correct for the version it
;;;; implements. This engine is XSD 1.1, and test/qt3-driver.lisp
;;;; already skips every case whose xsd-version dependency says
;;;; otherwise; MINE-CELLS now applies the same policy and COUNTS what
;;;; it dropped.
;;;;
;;;; So the scoring here is THREE-VALUED and the third value is not
;;;; silently dropped: MINE-CELLS returns the ambiguous and
;;;; wrong-judgment counts alongside the cells, and its callers print
;;;; them. A cell an instrument cannot interpret must be visible as
;;;; such — no silent caps.

(defpackage #:lexical-census-miner
  (:use #:cl)
  (:export #:corpus-root
           #:+default-cast-sets+
           #:+code-cast-sets+
           #:mine-cells
           #:mine-canonical-cells
           #:mine-code-cells))

(in-package #:lexical-census-miner)

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "../tools/load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

;; CORPUS-CACHE:CORPUS-ROOT below must be readable: this file is LOADed,
;; not a component of a system that could declare the dependency.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (load-without-reload:load-without-reload "cl-xml-vocabularies/corpora"))

(defparameter +default-cast-sets+
  '("prod/CastExpr.xml" "prod/CastableExpr.xml")
  "The QT3 sets whose test-cases ARE this judgment. Both censuses read
   the same two; a set is added here, never in a caller.")

(defparameter +code-cast-sets+
  '("prod/CastExpr.xml" "prod/CastableExpr.xml" "misc/CombinedErrorCodes.xml")
  "The QT3 sets that state WHICH ERROR CODE a failing cast owes — a
   DIFFERENT judgment from the lexical-space one +DEFAULT-CAST-SETS+
   serves, and therefore a different set list rather than a widening of
   that one.

   `misc/CombinedErrorCodes.xml` is the reason this constant exists.
   The 2026-08-28 cast-error-code census target scoped its domain as
   \"the contiguous block K2-SeqExprCast-242…-331 plus CastAs180/217/218\"
   — 93 cases, all in prod/CastExpr.xml. Swept for the CODE across the
   whole corpus, there is a 95th: `FOCA0002_1` = `xs:float('INF') cast
   as xs:integer`, sitting in a set nobody had looked in, and a miner
   reading only +DEFAULT-CAST-SETS+ cannot see it.

   What makes that worth a comment rather than a fix is that the
   target's own NAMED-CELL CHECK would NOT have caught it: it names
   K2-SeqExprCast-242, CastAs180 and a positiveInteger cell, and all
   three are in the set that WAS read. *Naming a cell you know must be
   present guards the filter, not the corpus.* The check that finds
   this one is to sweep the whole corpus for the CODE before deciding
   which sets hold the judgment.")

(defun corpus-root ()
  (corpus-cache:corpus-root :qt3tests))

(defparameter +field-separator+ (string (code-char #xE000))
  "U+E000 (private use), not `|`. A lexical form is arbitrary text and
   the corpus does contain pipes; a separator that can occur inside a
   field turns a row into a silently mis-split cell. It was U+0001
   until internal record of 2026-12-08: the separator is spliced into the XPath text, and a
   query's characters are XML Chars of the run's version (1.0 by
   default), which U+0001 is not, so the mining query was refused
   with XPST0003 and every census mined 0 cells. U+E000 is a Char in
   XML 1.0 and 1.1 and occurs in none of the mined sets.")

(defun %rows-for-set (path)
  "One string per test-case in PATH:
   name SEP test-text SEP error-codes SEP assert-element-count SEP
   xsd-version-dependency-values SEP spec-dependency-values.

   Queried with the engine's own XPath rather than a line-grep,
   because these catalogs are namespaced XML and grepping them is the
   failure mode the project rule exists to prevent."
  (let ((rows (cl-xml-vocabularies/eval:evaluate-xpath
               (format nil "for $t in doc('~a')//*:test-case ~
                            return string-join((string($t/@name), ~
                              normalize-space(string($t/*:test)), ~
                              string-join(for $e in $t/*:result//*:error ~
                                          return string($e/@code),' '), ~
                              string(count($t/*:result//*[starts-with(local-name(),'assert')])), ~
                              string-join(for $d in $t/*:dependency[@type='xsd-version'] ~
                                          return string($d/@value),' '), ~
                              string-join(for $d in $t/*:dependency[@type='spec'] ~
                                          return string($d/@value),' ')), ~
                              '~a')"
                       (cl-xml-vocabularies/fn::path-to-file-uri (namestring path)) +field-separator+))))
    (if (listp rows) rows (list rows))))

(defun %split-row (row)
  "ROW into its six fields, or NIL if it does not have six.

   The sixth, the `spec` dependency, was added 2026-08-28 by the
   cast-error-code census. `K-SeqExprCast-422` expects XPTY0004 for
   `xs:untypedAtomic(…) cast as xs:QName` and carries `spec='XQ10 XP20'`;
   its sibling `-422a` carries `XQ30+ XP30+` and expects FORG0001,
   because F&O 3.0 §18.2 REMOVED the rule that only a string literal
   may be cast to xs:QName. A miner blind to the dependency reads the
   2.0 case as an indictment of a 3.1 engine — and that misreading is
   exactly what the census target's K2 arm was."
  (let ((parts nil) (start 0) (sep (char +field-separator+ 0)))
    (loop for pos = (position sep row :start start)
          do (push (subseq row start (or pos (length row))) parts)
             (if pos (setf start (1+ pos)) (return)))
    (let ((p (nreverse parts)))
      (and (= (length p) 6) p))))

(defun %score (codes assert-count)
  "The corpus's own verdict on a lexical form: :VALID, :INVALID, or a
   reason the case cannot be scored.

   CODES is the space-joined error codes the <result> permits;
   ASSERT-COUNT is how many assert* elements it contains.

     asserts and errors together  -> :AMBIGUOUS (an <any-of>: both
                                     answers conform, so no cell)
     asserts only                 -> :VALID
     FORG0001 among the errors    -> :INVALID
     other errors only            -> :OTHER-JUDGMENT (XPST0017 and
                                     friends: not a lexical-space case)
     neither                      -> :UNSCORABLE"
  (let ((has-error (plusp (length codes)))
        (has-assert (plusp assert-count)))
    (cond ((and has-assert has-error) :ambiguous)
          (has-assert :valid)
          ((and has-error (search "FORG0001" codes)) :invalid)
          (has-error :other-judgment)
          (t :unscorable))))

(defparameter +engine-xsd-version+ "1.1"
  "The XSD version this engine implements. A corpus case carrying an
   xsd-version dependency for any other version is not a statement
   about THIS engine, and test/qt3-driver.lisp already skips those on
   the same grounds.")

(defparameter +engine-xpath-version+ 31
  "This engine's XPath version as 10*major+minor — the same constant
   test/qt3-driver.lisp keeps, and it must stay the same number. Held
   here too because the miner loads without the driver.")

(defun %spec-token-applies-p (token)
  "Does one spec-dependency TOKEN (XP20, XP30+, XQ10+) cover this
   engine? XQ tokens never can: an XQuery-only case is not a statement
   about the XPath front end."
  (let* ((plus (and (plusp (length token))
                    (char= (char token (1- (length token))) #\+)))
         (base (if plus (subseq token 0 (1- (length token))) token)))
    (when (and (= (length base) 4) (string= "XP" base :end2 2))
      (let ((n (ignore-errors (parse-integer (subseq base 2)))))
        (and n (if plus (>= +engine-xpath-version+ n) (= +engine-xpath-version+ n)))))))

(defun %wrong-spec-p (specs)
  "True when the case declares a `spec` dependency and none of its
   alternatives admits this engine's version — i.e. the case asserts
   behaviour SPECIFIC to a version we do not implement, so running it
   here measures nothing."
  (and (plusp (length specs))
       (notany #'%spec-token-applies-p (cl-ppcre:split " +" specs))))

(defun %wrong-version-p (versions)
  "True when the case declares an xsd-version dependency and none of
   the declared values is the one this engine implements."
  (and (plusp (length versions))
       (notany (lambda (v) (string= v +engine-xsd-version+))
               (cl-ppcre:split " +" versions))))

;;; A FOURTH MINING BUG, and the one that most deserved to be caught
;;; earlier: the type group used to be `[A-Za-z]+`, inherited from the
;;; temporal miner where every type name is alphabetic. `base64Binary`
;;; CONTAINS DIGITS, so every one of its cases silently failed to
;;; match — including `K-SeqExprCast-129`, which is the single corpus
;;; case the numeric/binary census target named as its whole QT3
;;; payoff. The suite reported a clean cast leg over a set the case was
;;; not in.
;;;
;;; It was found by looking for that case BY NAME in the failure list
;;; and not finding it. Nothing about the output looked wrong: cell
;;; counts were plausible, the floor was cleared, the leg was green.
;;; *Select by the SHAPE you can interpret* is not enough on its own —
;;; the shape has to actually admit the domain, and the check on that
;;; is to name a cell you KNOW must be in the set and confirm it is.

(defun mine-cells (type-wanted-p &key (sets +default-cast-sets+))
  "The corpus's own named cases for the lexical-space judgment.

   Returns (values CELLS AMBIGUOUS OTHER-JUDGMENT UNSCORABLE
   WRONG-VERSION), where CELLS is a list of
   (case-name type lexical corpus-expects-valid-p) and the four counts
   are cases this miner deliberately did NOT turn into cells, so a
   caller can report them rather than imply coverage it does not have.

   TYPE-WANTED-P is called on the type's local name; only the types a
   census owns become cells. That is a SCOPE filter on the judgment's
   domain, not a name filter on the test — filtering by naming
   convention is what cost the temporal pass a whole rule of its fix
   (`xs:duration('PT30.S')` is `CastAs690`, not a `K*-SeqExprCast`).

   Only the simple `xs:T(\"lex\")` shape is taken: a compound
   expression's result is not a statement about one lexical form, and
   the skill's rule is to probe each edge at ITS OWN surface rather
   than through an argument door. MINE-CANONICAL-CELLS below reads the
   one compound shape that IS interpretable."
  (let ((cells nil) (ambiguous 0) (other 0) (unscorable 0) (wrong-version 0))
    (dolist (set sets)
      (let ((path (merge-pathnames set (corpus-root))))
        (when (probe-file path)
          (dolist (row (%rows-for-set path))
            (let ((fields (%split-row row)))
              (when fields
                (destructuring-bind (name test codes asserts versions specs) fields
                  (declare (ignore specs))
                  (cl-ppcre:register-groups-bind (type lex)
                      ("^xs:([A-Za-z0-9]+)\\([\"']([^\"']*)[\"']\\)$" test)
                    (when (funcall type-wanted-p type)
                      (cond
                        ((%wrong-version-p versions) (incf wrong-version))
                        (t
                         (case (%score codes (parse-integer asserts :junk-allowed t))
                           (:valid   (push (list name type lex t) cells))
                           (:invalid (push (list name type lex nil) cells))
                           (:ambiguous (incf ambiguous))
                           (:other-judgment (incf other))
                           (t (incf unscorable))))))))))))))
    (values (nreverse cells) ambiguous other unscorable wrong-version)))

(defun mine-canonical-cells (type-wanted-p &key (sets +default-cast-sets+))
  "The corpus's `xs:string(xs:T(\"lex\")) eq \"canon\"` cases, as
   (case-name type lexical canonical-form).

   A SECOND shape, and it earns its place because the judgment's
   sharpest failure mode is not a missing refusal but a WRONG VALUE
   that looks plausible. `xs:base64Binary(\"frfhforlksid745323==\")`
   returned `\"frfhforlksid74532w==\"` on 7f10484 — silently
   re-canonicalising `3` to `w` rather than refusing a lexical form
   whose final tetragram breaks the zero-bit rule. An accept/refuse
   instrument cannot see that; a round-trip one can.

   These are also the corpus's own POSITIVE controls for the binary
   types (`K-SeqExprCast-126`, `-127`, `-142`, `-130`…`-139`), which
   the simple-shape miner cannot reach because they are compound."
  (let ((cells nil))
    (dolist (set sets (nreverse cells))
      (let ((path (merge-pathnames set (corpus-root))))
        (when (probe-file path)
          (dolist (row (%rows-for-set path))
            (let ((fields (%split-row row)))
              (when fields
                (destructuring-bind (name test codes asserts versions specs) fields
                  (declare (ignore codes asserts specs))
                  (unless (%wrong-version-p versions)
                  (cl-ppcre:register-groups-bind (type lex canon)
                      ("^xs:string\\(xs:([A-Za-z0-9]+)\\(\"([^\"]*)\"\\)\\) eq \"([^\"]*)\"$" test)
                    (when (funcall type-wanted-p type)
                      (push (list name type lex canon) cells)))))))))))))

;;; ===================================================================
;;; The CODE judgment — which error a failing cast owes
;;; ===================================================================
;;;
;;; A THIRD mining shape, and a different QUESTION from the two above.
;;; MINE-CELLS and MINE-CANONICAL-CELLS both ask whether a lexical form
;;; is IN a type's space; this one asks, of a cast that has already
;;; failed, WHICH of F&O §18's codes it owes. The two are independent:
;;; the temporal and numeric/binary censuses closed the first and never
;;; touched the second, which is exactly why the "FORG0001 pair" in
;;; docs/history/tractability-datasheet.md stopped being a pair.
;;;
;;; WHY IT TAKES NO SHAPE FILTER. Both functions above match a specific
;;; expression shape, and both have been burned by it — `[A-Za-z]+`
;;; could not match `base64Binary`, and a `K*-SeqExprCast` name filter
;;; missed `CastAs690`. Here the shape is not needed: a case whose
;;; <result> is error codes ALONE is interpretable whatever its
;;; expression says, because the whole judgment is "run it, read the
;;; code". Not filtering is strictly safer than filtering correctly.
;;;
;;; TWO KINDS OF <any-of>, and they are scored DIFFERENTLY.
;;;
;;;   value-or-error  (an assert branch AND an error branch) — the
;;;       corpus permits a value, so a code cell cannot be built:
;;;       :AMBIGUOUS, counted, no cell. Every one of the census
;;;       target's K3 and K4 cells is this shape, which is why all
;;;       nine of them PASS and none was ever a defect.
;;;   error-or-error  (two codes, no assert) — a perfectly good cell
;;;       with more than one acceptable answer, so EXPECTED-CODES is a
;;;       LIST and membership is the test. `CastAs213`
;;;       (`xs:double("INF") cast as xs:decimal`) permits FOCA0002 OR
;;;       FORG0001, which is why 94 corpus cases expecting FOCA0002
;;;       produced 93 survey failures — an arithmetic the census target
;;;       closed by accident, having missed the case entirely.

(defun mine-code-cells (&key (sets +code-cast-sets+))
  "The corpus's own statement of which code each failing cast owes, as
   (case-name expression expected-codes), where EXPECTED-CODES is the
   list of codes the <result> permits.

   Returns (values CELLS AMBIGUOUS NO-ERROR WRONG-VERSION) — the three
   counts being cases deliberately NOT turned into cells, so a caller
   reports them rather than implying coverage it does not have:

     AMBIGUOUS      an <any-of> with both an assert and an error: the
                    corpus permits either answer, so there is no cell
     NO-ERROR       a case expecting a value, not an error
     WRONG-VERSION  an xsd-version OR spec dependency this engine does
                    not implement — `K-SeqExprCast-422` is the case
                    that matters: it demands XPTY0004 under `XP20`,
                    where its `XP30+` sibling `-422a` demands FORG0001"
  (let ((cells nil) (ambiguous 0) (no-error 0) (wrong-version 0))
    (dolist (set sets)
      (let ((path (merge-pathnames set (corpus-root))))
        (when (probe-file path)
          (dolist (row (%rows-for-set path))
            (let ((fields (%split-row row)))
              (when fields
                (destructuring-bind (name test codes asserts versions specs) fields
                  (let ((has-assert (plusp (or (parse-integer asserts :junk-allowed t) 0)))
                        (has-error (plusp (length codes))))
                    (cond
                      ((or (%wrong-version-p versions) (%wrong-spec-p specs))
                       (incf wrong-version))
                      ((and has-assert has-error) (incf ambiguous))
                      ((not has-error) (incf no-error))
                      (t (push (list name test (cl-ppcre:split " +" codes))
                               cells)))))))))))
    (values (nreverse cells) ambiguous no-error wrong-version)))
