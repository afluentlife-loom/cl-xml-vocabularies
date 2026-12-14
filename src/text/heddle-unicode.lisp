;;;; heddle-unicode.lisp — heddle's Unicode questions answered by the seam
;;;; (U1, 2026-10-22).
;;;;
;;;; heddle (the regex engine, a package of its own) carries its own Unicode:
;;;; cl-unicode's 13.0 for \p{Lu}, \d and \w, and a hand table of XSD 1.0's
;;;; block ranges with cl-unicode behind it. It has no seam to be handed
;;;; another, but every answer it gives passes through one of five doors,
;;;; and the engine takes all five:
;;;;
;;;;   CHAR-NODE-TEST     (generic) the predicate a \p, \P, \d, \D, \w or \W
;;;;                      node matches with — an :AROUND method here;
;;;;   CHAR-NODE-CHARSET  (generic) the SAME set as code-point ranges, which
;;;;                      heddle builds once a regex is warm (its search DFA,
;;;;                      prefilters and SIMD classes key on it) — an :AROUND
;;;;                      method here. Taking the first door and not this one
;;;;                      was measured wrong: \d found the Tangsa digits
;;;;                      (Unicode 14.0) on a regex's first scans and lost
;;;;                      them once it warmed, answering from cl-unicode again;
;;;;   CHAR-PROPERTY-TEST (function) what heddle's parser RUNS to validate a
;;;;                      \p name, so acceptance and matching are one decision
;;;;                      — wrapped with SB-INT:ENCAPSULATE (the wrapping TRACE
;;;;                      is built on, reversible by name);
;;;;   *XPATH-WORD-TEST*  (special) the word test F&O 4.0's \b and \B read,
;;;;                      `matches \w' (spec:fn-40#regex-boundary-assertions
;;;;                      “Boundary assertions”) — set here to the seam's \w
;;;;                      under the run's version (SEAM-WORD-TEST, decision
;;;;                      747). Its companion: heddle's context caches
;;;;                      (CONTEXT-CHARSETS, *CONTEXT-KINDS-ASCII*), built
;;;;                      from the word test once per image and keyed by
;;;;                      nothing, are put back to the run's version's
;;;;                      whenever heddle asks for them under another
;;;;                      (HEDDLE-CONTEXT-CHARSETS, wrapped as
;;;;                      CHAR-PROPERTY-TEST is). Without it \w answered
;;;;                      from 15.1.0 and \b beside it from cl-unicode's
;;;;                      13.0: 5,901 code points (internal record of 2026-11-22, internal record of 2026-11-22);
;;;;   *CASE-FOLD-PROVIDER* (special) the fold table the i flag compares
;;;;                      characters by, its case-variants
;;;;                      (spec:fn-40#flags “Flags”) — set here to hand
;;;;                      heddle the run's version's simple case folding
;;;;                      (CaseFolding.txt, C and S, in each table set;
;;;;                      SEAM-CASE-FOLDS, decisions of 2026-11-22 and 2026-11-23), with
;;;;                      the rows where it and the spec's case-variant
;;;;                      disagree (+CASE-VARIANT-FOLDS+, decision of 2026-11-24;
;;;;                      U+03D1 / U+03F4, which no fold can part, named
;;;;                      there; internal record of 2026-11-25). heddle
;;;;                      builds a warm literal's or range's preimages from
;;;;                      the table it is handed and keeps them per table,
;;;;                      so neither CASE-FOLD-CHAR nor %FOLD-TABLE is
;;;;                      wrapped (internal record of 2026-11-23 wrapped both; internal record of 2026-11-24).
;;;;                      Without it the i flag answered cl-unicode 13.0's
;;;;                      lowercase mapping at every version: the 40 case
;;;;                      pairs 14.0 added unmatched at 15.1.0, Georgian
;;;;                      Mtavruli matched at 9.0.0 (internal record of 2026-11-23).
;;;;
;;;; A node records the database it was compiled under, so its charset —
;;;; built later, when the regex warms — is that version's, whatever the run
;;;; binds by then. Each non-default version compiles into its own cache
;;;; (CALL-WITH-UNICODE-REGEX-CACHE, bound at the engine's COMPILE-PATTERN):
;;;; heddle keys its cache on the pattern and the flags only. A pattern
;;;; compiled elsewhere (an XSD facet, at schema load) shares heddle's cache
;;;; whatever the version — named, not fixed: no suite binds a version
;;;; around a schema load.
;;;;
;;;; The better door is a provider in heddle itself, as the fifth door now
;;;; is (heddle's *CASE-FOLD-PROVIDER*, decision of 2026-11-23); when heddle has one
;;;; for properties too this file becomes that provider and the wraps go.
;;;;
;;;; LEFT TO HEDDLE, and so still at cl-unicode's version: the :ppcre
;;;; backend's matching (cl-ppcre-unicode resolves
;;;; its \p; its names are validated here all the same). No :auto route
;;;; reaches :ppcre since decision of 2026-11-15 sent a count past the NFA state limit
;;;; to :native, at any version: only a caller naming :ppcre gets cl-ppcre's
;;;; categories (internal record of 2026-11-16, closing internal record of 2026-11-15's E1; guard 18,
;;;; TEST-GUARD-AUTO-ROUTING-UNICODE-VERSIONS).

(in-package #:cl-xml-vocabularies/text)

(defvar *heddle-unicode-installed* nil
  "True while heddle's Unicode doors answer from the seam
   (INSTALL-HEDDLE-UNICODE). NIL restores heddle's own cl-unicode answers —
   what a falsification of the seam's pins does.")

(defvar *node-databases* (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "A heddle property or shorthand node -> the UNICODE-DATABASE its test was
   built from, so its charset is built from the same one.")

(defun xsd-property-ranges (name db)
  "The (START . END) ranges \\p{NAME} denotes under DB (XSD 1.1 Part 2
   §G.4.2.2 and §G.4.2.3): a general category or major class, or `Is' and a
   block name compared loosely — Blocks.txt's names, then XSD 1.0's renamed
   ones. Anything else is an error, which heddle's parser reports as `no
   such Unicode property' and the engine as err:FORX0002: a block the
   version does not have is refused, never answered from another version."
  (let ((name (remove #\Space name)))
    (or (category-ranges name db)
        (and (> (length name) 2) (string= "Is" name :end2 2)
             (block-ranges (subseq name 2) db))
        (error "Unicode ~a has no general category or block ~s" (ucd-version db) name))))

(defun xsd-property-predicate (name &optional (db (unicode-database)))
  "The predicate \\p{NAME} denotes under DB; refused as XSD-PROPERTY-RANGES
   refuses. A category tests its id (an array read and a LOGBITP); a block
   its few ranges."
  (let ((name (remove #\Space name)))
    (or (category-predicate name db)
        (let ((ranges (xsd-property-ranges name db)))
          (lambda (char)
            (let ((cp (char-code char)))
              (loop for (lo . hi) in ranges thereis (<= lo cp hi))))))))

(defun xsd-word-predicate (&optional (db (unicode-database)))
  "XSD's \\w, [#x0000-#x10FFFF]-[\\p{P}\\p{Z}\\p{C}], under DB."
  (let ((p (category-predicate "P" db)) (z (category-predicate "Z" db)) (c (category-predicate "C" db)))
    (lambda (char) (not (or (funcall p char) (funcall z char) (funcall c char))))))

(defvar *seam-charsets* (host:make-hash-table* :test 'equal :synchronized t)
  "(version kind name negated) -> heddle charset, built once: a category's
   ranges cost a walk of the code space.")

(defun seam-charset (db kind name negated)
  "heddle's charset for \\p{NAME} (KIND :property) or the shorthand NAME
   (:d or :w, KIND :shorthand) under DB, complemented when NEGATED."
  (let ((key (list (ucd-version db) kind name negated)))
    (or (gethash key *seam-charsets*)
        (setf (gethash key *seam-charsets*)
              (let* ((ranges (ecase kind
                               (:property (xsd-property-ranges name db))
                               (:shorthand
                                (ecase name
                                  (:d (category-ranges "Nd" db))
                                  (:w (append (category-ranges "P" db) (category-ranges "Z" db)
                                              (category-ranges "C" db)))))))
                     (cs (heddle::charset-from-pairs (copy-tree ranges)))
                     (complemented (if (eq name :w) (not negated) negated)))
                (if complemented (heddle::charset-complement cs) cs))))))

(defmethod heddle::char-node-test :around ((node heddle::rx-property) case-insensitive)
  (declare (ignore case-insensitive))
  (if *heddle-unicode-installed*
      (let ((db (unicode-database)))
        (setf (gethash node *node-databases*) db)
        (let ((p (xsd-property-predicate (heddle::rx-property-name node) db)))
          (if (heddle::rx-property-negated-p node) (complement p) p)))
      (call-next-method)))

(defmethod heddle::char-node-test :around ((node heddle::rx-shorthand) case-insensitive)
  (declare (ignore case-insensitive))
  (let ((kind (heddle::rx-shorthand-kind node)))
    (if (and *heddle-unicode-installed* (member kind '(:d :w)))
        (let* ((db (unicode-database))
               (p (if (eq kind :d) (category-predicate "Nd" db) (xsd-word-predicate db))))
          (setf (gethash node *node-databases*) db)
          (if (heddle::rx-shorthand-negated-p node) (complement p) p))
        ;; \s: four fixed characters, heddle's
        (call-next-method))))

(defmethod heddle::char-node-charset :around ((node heddle::rx-property) case-insensitive)
  (declare (ignore case-insensitive))
  (if *heddle-unicode-installed*
      (seam-charset (or (gethash node *node-databases*) (unicode-database)) :property
                    (heddle::rx-property-name node) (heddle::rx-property-negated-p node))
      (call-next-method)))

(defmethod heddle::char-node-charset :around ((node heddle::rx-shorthand) case-insensitive)
  (declare (ignore case-insensitive))
  (let ((kind (heddle::rx-shorthand-kind node)))
    (if (and *heddle-unicode-installed* (member kind '(:d :w)))
        (seam-charset (or (gethash node *node-databases*) (unicode-database)) :shorthand
                      kind (heddle::rx-shorthand-negated-p node))
        (call-next-method))))

(defun heddle-property-test (original name negated-p)
  "Encapsulation of HEDDLE::CHAR-PROPERTY-TEST — the parser's validation of
   a \\p name runs it — answering \\p{NAME} from the seam."
  (if *heddle-unicode-installed*
      (let ((p (xsd-property-predicate name)))
        (if negated-p (complement p) p))
      (funcall original name negated-p)))

(defvar *word-predicates* (host:make-hash-table* :test 'equal :synchronized t)
  "Unicode version -> XSD-WORD-PREDICATE under it: the fourth door's \\w,
   built once per version.")

(defvar *last-word-predicate* (cons nil nil)
  "(version . predicate) SEAM-WORD-TEST answered from last, so a run that
   does not change version asks one EQ per character, not a hash.")

(defun seam-word-test (char)
  "HEDDLE::*XPATH-WORD-TEST* while the seam is installed — the fourth door.
   F&O 4.0's \\b and \\B ask whether the characters beside a position match
   \\w (spec:fn-40#regex-boundary-assertions “Boundary assertions”); this
   answers as the seam's \\w does, under the run's
   version (*UNICODE-VERSION*, read at call time), so one regex never
   answers \\w from one Unicode version and \\b from another."
  (let ((last *last-word-predicate*) (version *unicode-version*))
    (if (eq (car last) version)
        (funcall (the function (cdr last)) char)
        (let ((p (or (gethash version *word-predicates*)
                     (setf (gethash version *word-predicates*)
                           (xsd-word-predicate (unicode-database version))))))
          (setf *last-word-predicate* (cons version p))
          (funcall (the function p) char)))))

(defvar *context-version* nil
  "The Unicode version heddle's context caches in place were built under,
   or NIL once they are dropped (INSTALL-HEDDLE-UNICODE).")

(defvar *context-caches* (host:make-hash-table* :test 'equal :synchronized t)
  "Unicode version -> heddle's context charsets as built under it, set
   aside when another version's are put in place.")

(defun heddle-context-charsets (original)
  "Encapsulation of HEDDLE::CONTEXT-CHARSETS. A warm program's alphabet
   reads the kind of the characters beside a \\b from these charsets, which
   heddle builds once from the word test and keys by nothing. Asked under a
   version other than the one they were built under, they are dropped —
   the run's version's put back if built before — and with them heddle's
   ASCII kinds (*CONTEXT-KINDS-ASCII*, the same test over 128 codes), so
   the fourth door holds once a regex is warm."
  (when *heddle-unicode-installed*
    (let ((version *unicode-version*))
      (unless (equal version *context-version*)
        (when *context-version*
          (setf (gethash *context-version* *context-caches*) heddle::*context-charsets*))
        (setf heddle::*context-charsets* (gethash version *context-caches*)
              heddle::*context-kinds-ascii* nil
              *context-version* version))))
  (funcall original))

(defparameter +case-variant-folds+
  '(;; U+0131 LATIN SMALL LETTER DOTLESS I: its upper-case is I, so it is a
    ;; case-variant of I and i; CaseFolding folds it only by status T
    (#x0131 #x0069 :all)
    ;; full upper-cases the same string (U+0399 U+0308 U+0301, U+03A5
    ;; U+0308 U+0301, S T): case-variants, folded alike by 15.0's S rows
    ;; only — the file's own rows at 15.1.0
    (#x1FD3 #x0390 ("3.1.0" "4.1.0" "5.2.0" "6.0.0" "6.2.0" "7.0.0" "9.0.0"))
    (#x1FE3 #x03B0 ("3.1.0" "4.1.0" "5.2.0" "6.0.0" "6.2.0" "7.0.0" "9.0.0"))
    (#xFB05 #xFB06 ("3.1.0" "4.1.0" "5.2.0" "6.0.0" "6.2.0" "7.0.0" "9.0.0"))
    ;; U+0130: 3.1.0's SpecialCasing (SpecialCasing-4.txt) lower-cases it
    ;; to i unconditionally, so there it is a case-variant of I and i
    (#x0130 #x0069 ("3.1.0")))
  "(CODE FOLDED VERSIONS): the rows the i flag's fold table takes beside a
   version's simple case folding, where that folding and the spec's
   case-variant (spec:fn-40#flags “Flags”) (`fn:lower-case(C1) eq fn:lower-case(C2) or fn:upper-case(C1)
   eq fn:upper-case(C2)', by the full mappings) disagree — decision of 2026-11-24,
   internal record of 2026-11-24's census. VERSIONS is :ALL or the shipped versions the row is
   for. U+03D1 / U+03F4 is not here: each is a case-variant of U+0398 and
   U+03B8 and neither of the other, a relation no fold (an equivalence)
   carries, and the folding's one class for the four is wrong in the fewest
   pairs, one; so is 3.1.0's U+0130 / U+0131, in the class this table makes
   (internal record of 2026-11-25).

   The engine's reading there, by decision of 2026-11-25: the four stay in ONE class,
   since heddle compares under the i flag by a fold, an equivalence, and of
   every class a fold can make of them that one answers wrongly in the
   fewest pairs. Measured, not argued: internal record of 2026-11-25's PARTITION lines
   (internal record of 2026-11-25/s1-cells.txt, s2-cells.txt) try all 15 partitions of each
   four-member cluster at every shipped version — the fewest pairs any
   partition answers wrongly is 1, by {U+0398 U+03B8 U+03D1 U+03F4} at every
   version (U+03D1 / U+03F4 the wrong pair) and by {U+0049 U+0069 U+0130
   U+0131} at 3.1.0 (U+0130 / U+0131), and this table's classes are wrong in
   exactly that one pair and in no pair elsewhere.")

(defvar *case-variant-tables* (host:make-hash-table* :test 'equal :synchronized t)
  "Unicode version -> its fold table with +CASE-VARIANT-FOLDS+ applied, built
   once, so the table heddle keeps a version's preimages under (EQ,
   internal record of 2026-11-24) is the same object at every call.")

(defun case-variant-folds (version)
  "The i flag's fold table under VERSION: its simple case folding
   (CaseFolding.txt, C and S) with the rows +CASE-VARIANT-FOLDS+ gives it,
   code -> folded code; the table set's own is left as it is."
  (or (gethash version *case-variant-tables*)
      (setf (gethash version *case-variant-tables*)
            (let ((h (make-hash-table)))
              (maphash (lambda (code folded) (setf (gethash code h) folded))
                       (ucd-case-folds (unicode-database version)))
              (loop for (code folded versions) in +case-variant-folds+
                    when (or (eq versions :all) (member version versions :test #'string=))
                      do (setf (gethash code h) folded))
              h))))

(defvar *last-case-folds* (cons nil nil)
  "(version . its case-fold table) SEAM-CASE-FOLDS answered from last, so
   a run that does not change version asks one EQ per character, not a
   hash of the version.")

(defun seam-case-folds ()
  "HEDDLE:*CASE-FOLD-PROVIDER* while the seam is installed — the fifth
   door. Under the i flag a character matches its case-variants
   (spec:fn-40#flags “Flags”), which heddle compares by a fold; this hands
   heddle the run's version's simple case folding (CaseFolding.txt, C and
   S; *UNICODE-VERSION* read at call time), code -> folded code, where
   heddle's own fold is cl-unicode 13.0's lowercase mapping, which has no
   fold for the case pairs 14.0 added (internal record of 2026-11-22, internal record of 2026-11-23) — with the
   rows where that folding and the spec's case-variant disagree
   (CASE-VARIANT-FOLDS, decision of 2026-11-24). heddle keeps a table's preimages per
   table, so a warm literal or range reads the run's version's (internal record of 2026-11-24,
   decision of 2026-11-23)."
  (let ((last *last-case-folds*) (version *unicode-version*))
    (if (eq (car last) version)
        (cdr last)
        (let ((h (case-variant-folds version)))
          (setf *last-case-folds* (cons version h))
          h))))

(defvar *version-regex-caches* (host:make-hash-table* :test 'equal :synchronized t)
  "Unicode version -> the heddle compile cache used under it; the default
   version keeps heddle's own.")

(defun call-with-unicode-regex-cache (thunk)
  "Call THUNK, which compiles through HEDDLE:COMPILE-XPATH-REGEX, with
   heddle's compile cache the run's version's: heddle keys its cache on the
   pattern and the flags only, so \\p{Lu} compiled for 5.2.0 must not answer
   a 15.1.0 run. The default version keeps heddle's own cache.

   A BINDING at the engine's compile door (COMPILE-PATTERN), not a wrap of
   heddle's function: wrapping COMPILE-XPATH-REGEX hid its lambda list from
   HEDDLE-ACCEPTS-KEY-P, which asks it whether heddle takes :captures and
   :comments, and eleven RX2/RY1 pins went red (2026-10-22).

   The run's database is asked for FIRST, outside heddle: heddle's parser
   reads any error from a property lookup as `no such Unicode property'
   (FORX0002), so a version whose pack is absent or refused (CXUP0001,
   CXUP0002; decision of 2026-12-09) is refused here, with its own code."
  (unicode-database)
  (if (string= *unicode-version* +default-unicode-version+)
      (funcall thunk)
      (let ((cache (or (gethash *unicode-version* *version-regex-caches*)
                       (setf (gethash *unicode-version* *version-regex-caches*)
                             (host:make-hash-table* :test 'equal :synchronized t)))))
        (progv (list (find-symbol "*REGEX-CACHE*" "HEDDLE")) (list cache)
          (funcall thunk)))))

(defvar *pattern-memo-clearer* nil
  "A function of no arguments that empties the function library's compiled
   pattern memo (FN::*COMPILE-PATTERN-MEMO*), filled by the library, which
   loads after this file; NIL before it has. INSTALL-HEDDLE-UNICODE calls
   it, since each memoised pattern holds the answers of the side that built
   it. Until internal record of 2026-12-04 (decision of 2026-12-04) the memo was looked up by name.")

(defparameter +heddle-unicode-encapsulations+
  '(("CHAR-PROPERTY-TEST" . heddle-property-test)
    ("CONTEXT-CHARSETS" . heddle-context-charsets))
  "heddle's function name -> the seam's wrapper for it.")

(defun install-heddle-unicode (&optional (on t))
  "Answer heddle's Unicode questions from the seam (ON true) or hand them
   back to heddle's cl-unicode (ON NIL). Idempotent; every compiled pattern
   and heddle's context caches are dropped either way, since each holds the
   answers of the side that built it."
  (loop for (name . wrapper) in +heddle-unicode-encapsulations+
        for fn = (find-symbol name "HEDDLE")
        do (when (host:encapsulated-p fn 'unicode-database)
             (host:unencapsulate fn 'unicode-database))
           (host:encapsulate fn 'unicode-database
                               (let ((w (symbol-function wrapper)))
                                 (lambda (original &rest args) (apply w original args)))))
  (setf *heddle-unicode-installed* (and on t))
  ;; the fourth door: \b's word test, and the caches heddle built from it
  (setf heddle::*xpath-word-test* (if on #'seam-word-test #'heddle::xpath-word-p)
        heddle::*context-charsets* nil
        heddle::*context-kinds-ascii* nil
        *context-version* nil)
  (clrhash *context-caches*)
  ;; the fifth door: the i flag's fold table, handed to heddle, which keeps
  ;; each table's preimages apart
  (setf heddle:*case-fold-provider* (and on #'seam-case-folds))
  (heddle:clear-regex-cache)
  (clrhash *version-regex-caches*)
  ;; fn's memo, when fn is loaded (it loads after this file and fills
  ;; *PATTERN-MEMO-CLEARER*; internal record of 2026-12-04, until then looked up by name)
  (when *pattern-memo-clearer* (funcall *pattern-memo-clearer*))
  on)

(install-heddle-unicode t)
