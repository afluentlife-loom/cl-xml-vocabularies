;;;; compare.lisp — UCA string comparison using DUCET weight tables: the
;;;; collations of F&O 3.1 §5.3 (an undeclared § here is F&O 3.1's; UTS #10's
;;;; sections are named).

(in-package #:cl-xml-vocabularies/collation)

;;; ===================================================================
;;; Collation table — codepoint → list of (primary secondary tertiary) weights
;;; ===================================================================

(defvar *collation-table* (host:make-hash-table* :test 'eql :synchronized t)
  "Codepoint -> list of collation elements (P S T V): the three UCA
   weights and the VARIABLE flag, from the generated CLDR-root tables.
   Synchronized because ENSURE-COLLATION-LOADED fills it at the first
   comparison, and two threads' first comparisons fill it at once
   (internal record of 2026-11-24; a loop of UCA compares measured 10% slower for it).")

(defvar *collation-uca-version* nil
  "The UCA version the loaded tables implement — `@version' of the
   source table, stamped by the generator into tables/version.lisp.
   F&O 3.1 §5.3.3's `version' parameter is honoured against this.")

(defvar *collation-table-source* nil
  "The file the tables were generated from (allkeys_CLDR.txt).")

(defun register-collation-entries (entries)
  "Load collation entries into the table.
   ENTRIES is an alist of (codepoint . ((p s t v) ...))."
  (dolist (entry entries)
    (setf (gethash (car entry) *collation-table*) (cdr entry)))
  (hash-table-count *collation-table*))

(defun register-collation-version (version source)
  "Called by the generated tables/version.lisp."
  (setf *collation-uca-version* version
        *collation-table-source* source))

(defun load-collation-block (block-name)
  "Load a generated collation table file."
  (let ((path (asdf:system-relative-pathname
                :cl-xml-vocabularies/impl
                (format nil "src/collation/tables/~(~A~).lisp" block-name))))
    (if (probe-file path)
        (progn (load path) t)
        (warn "Collation block ~A not found at ~A" block-name path))))

(defvar *collation-loaded* nil)

(defun ensure-collation-loaded ()
  "Load EVERY generated block, and the version stamp, on first use.

   Until 2026-09-02 this loaded basic-latin and latin-1 only, so
   `latin-extended-a' — generated since April — never reached the
   table and `ł' compared by its raw codepoint (Arc 4 of the collation
   census: the R6 baseline cell). +GENERATED-BLOCKS+ is the
   generator's own list, so a block that is generated is a block that
   is loaded, by construction."
  (unless *collation-loaded*
    (dolist (block +generated-blocks+)
      (load-collation-block block))
    (load-collation-block :version)
    (setf *collation-loaded* t)))

(defun collation-uca-version ()
  "The UCA version this processor's tables implement (a string such
   as \"16.0.0\"), or NIL if no version stamp loaded."
  (ensure-collation-loaded)
  *collation-uca-version*)

;;; ===================================================================
;;; Collation elements
;;; ===================================================================

(defun implicit-elements (cp)
  "UTS #10 §10.1.3, implicit weights for a codepoint the table does not
   list: two elements [AAAA.0020.0002][BBBB.0000.0000] with AAAA =
   base + (cp >> 15) and BBBB = (cp & 0x7FFF) | 0x8000, base FB40 for
   the core CJK ideographs, FB80 for the extension blocks, FBC0 for
   everything else. Every implicit primary is above every explicit
   one, and codepoints order among themselves within a plane — which
   is what the first fallback (the raw codepoint AS the primary) did
   not give: it put Cyrillic below Latin, since U+0430 < 0x1C47."
  (let* ((core (or (<= #x4E00 cp #x9FFF) (<= #xFA0E cp #xFA29)))
         (ext (or (<= #x3400 cp #x4DBF) (<= #x20000 cp #x2A6DF)
                  (<= #x2A700 cp #x2EBEF) (<= #x30000 cp #x323AF)))
         (base (cond (core #xFB40) (ext #xFB80) (t #xFBC0)))
         (aaaa (+ base (ash cp -15)))
         (bbbb (logior (logand cp #x7FFF) #x8000)))
    (list (list aaaa #x20 #x2 0) (list bbbb 0 0 0))))

(defun char-elements (ch)
  "The collation elements of CH: the table's, or UTS #10's implicit
   ones. A completely ignorable character (a control) has ()."
  (multiple-value-bind (elements found) (gethash (char-code ch) *collation-table*)
    (if found elements (implicit-elements (char-code ch)))))

(defun ascii-casefold (s)
  "Fold ASCII A-Z to a-z, leave all other characters unchanged.
   Used for html-ascii-case-insensitive collation."
  (map 'string (lambda (c)
                 (if (and (char<= #\A c) (char<= c #\Z))
                     (code-char (+ (char-code c) 32))
                     c))
       s))

(defun unicode-casefold (s)
  "S lower-cased as fn:lower-case does it — the Unicode Default Case
   Algorithm's full lowercase mapping in the engine's owned Unicode
   (TEXT:OWNED-LOWER-CASE, the call TEXT:TO-LOWER-CASE, fn:lower-case's
   owner, makes; internal record of 2026-12-08). The key of the Unicode
   case-insensitive collation: spec:fn-40#unicode-case-insensitive-collation “The Unicode case-insensitive collation” The Unicode case-insensitive
   collation, `For any two strings $A and $B, the result of the comparison
   fn:compare($A, $B, $UCI) is defined to be the same as the result of
   fn:compare(lower-case($A), lower-case($B), $UCC).'"
  (cl-xml-vocabularies/text:owned-lower-case s))

(defun unicode-unit-casefold (s)
  "S folded one codepoint at a time for substring matching under the
   Unicode case-insensitive collation: spec:fn-40#unicode-case-insensitive-collation “The Unicode case-insensitive collation”, `The collation
   supports collation units and can therefore be used with functions such
   as fn:contains; each Unicode codepoint is a single collation unit.' Each
   character becomes its lowercase (UNICODE-CASEFOLD) where that is one
   character, and stays itself where the mapping expands (U+0130 → i +
   U+0307), so the result is as long as S and a match's position in it is
   the position in S — what the substring functions' fold path
   (%WITH-SUBSTRING-COLLATION) needs."
  (map 'string (lambda (c)
                 (let ((l (unicode-casefold (string c))))
                   (if (= (length l) 1) (char l 0) c)))
       s))

;;; ===================================================================
;;; The collation object — a URI's strength and F&O §5.3.3 parameters
;;; ===================================================================

(defparameter +tailoring-scale+ 16
  "Sort-key weights of a tailored collation are its weights times this:
   tailored weights are multiples of 1/16 between root integers
   (tailoring.lisp). Here, before %BUILD-SORT-KEY reads it.")

(defstruct tailoring
  "A locale's tailoring (tailoring.lisp builds it): LANG, the codepoint →
   collation-elements TABLE that overrides the root table, and the
   PROVENANCE line of its rules. Defined HERE, before STRING-ELEMENTS
   reads TAILORING-TABLE: defined in tailoring.lisp, which loads after
   this file, the accessor could not be inlined and the cold-compile
   guard counted the style warning (gate x30-collation, 2026-10-05)."
  (lang "" :type string)
  (table (make-hash-table :test 'eql))
  (provenance ""))

(defstruct (collation (:constructor %make-collation))
  "A resolved collation: the URI it was asked for by, and what this
   processor makes of it. STRENGTH is :primary, :secondary, :tertiary,
   :quaternary, :identical, :html-ascii, or NIL for codepoint; STATUS
   is :exact or :best-effort (F&O §5.3.4's fallback rule). The
   remaining slots are §5.3.3's parameters as the comparator applies
   them (Arc 4 of the collation census): ALTERNATE is :non-ignorable
   (the default), :shifted or :blanked; MAX-VARIABLE :space, :punct
   (the default), :symbol or :currency; CASE-FIRST NIL, :upper or
   :lower; CASE-LEVEL, NUMERIC, BACKWARDS and NORMALIZATION are
   booleans.

   One object per distinct URI, interned in *COLLATION-CACHE*, so the
   default collation can be bound once per expression and compared by
   EQ where a fast path wants to know 'is this just codepoint'."
  (uri "" :type string)
  (strength nil)
  (status :exact)
  (alternate :non-ignorable)
  (max-variable :punct)
  (case-first nil)
  (case-level nil)
  (numeric nil)
  (backwards nil)
  (normalization nil)
  ;; the `lang' parameter's locale TAILORING (tailoring.lisp), or NIL
  (tailoring nil)
  ;; string → sort key, bounded (COLLATION-SORT-KEY): a sort or merge
  ;; keys the same strings again and again — XSLT30TS merge-070 built
  ;; 17,212 keys over ~2,000 names (2026-10-05)
  ;; Made only for an INTERNED collation (RESOLVE-COLLATION); a transient
  ;; one for a bare strength keyword keeps NIL and is not cached.
  (key-cache nil))

(defun %designator-collation (designator)
  "A COLLATION for any strength designator the doors pass: a collation
   object (returned as is), a bare strength keyword (a transient object
   at that strength — the pre-Arc-4 calling convention, still used by
   the xsl:sort case-order tie-break), or NIL / :html-ascii / :unicode-ci."
  (cond ((collation-p designator) designator)
        ((null designator) nil)
        (t (%make-collation :uri "" :strength designator))))

(defun collation-case-fold (coll &key units)
  "The fold a case-folding collation COLL compares by, or NIL for any
   other: THE ONE OWNER of which strengths are folds. :html-ascii,
   spec:fn-40#html-ascii-case-insensitive-collation “The HTML ASCII Case-Insensitive Collation”, folds A-Z
   (ASCII-CASEFOLD); :unicode-ci, spec:fn-40#unicode-case-insensitive-collation “The Unicode case-insensitive collation” The Unicode
   case-insensitive collation, lower-cases — the whole string for a key or
   a comparison (UNICODE-CASEFOLD), one codepoint at a time when UNITS, for
   substring matching (UNICODE-UNIT-CASEFOLD). %BUILD-SORT-KEY and
   %WITH-SUBSTRING-COLLATION ask it; until 2026-10-22 (afl-q4c Q2a) each
   tested :html-ascii itself and the Unicode collation was FOCH0002."
  (case (and coll (collation-strength coll))
    (:html-ascii #'ascii-casefold)
    (:unicode-ci (if units #'unicode-unit-casefold #'unicode-casefold))))

;;; ===================================================================
;;; Sort keys — UTS #10 §7, with §4's alternate handling
;;; ===================================================================

(defun %variable-p (ch element coll)
  "Is ELEMENT of CH variable under COLL's maxVariable? The table flags
   CLDR root's variables (space and punctuation — its default group is
   `punct'); `space' narrows that to whitespace, `symbol' and
   `currency' widen it to the corresponding general categories."
  (let ((flag (= (fourth element) 1)))
    (flet ((in (&rest categories)
             ;; the owned version's category, as collation's case and normalisation (internal record of 2026-12-10)
             (member (cl-xml-vocabularies/text:general-category
                      (char-code ch) (cl-xml-vocabularies/text:owned-unicode-database))
                     categories :test #'string=)))
      (ecase (collation-max-variable coll)
        (:punct flag)
        (:space (and flag (in "Zs" "Zl" "Zp" "Cc")))
        (:symbol (or flag (in "Sm" "So" "Sk")))
        (:currency (or flag (in "Sm" "So" "Sk" "Sc")))))))

(defun %upper-element-p (element)
  "DUCET/CLDR encode case in the tertiary weight: 0002 for lowercase
   and uncased, 0008-000F for uppercase (and 0004/0006 for other
   variants that count as lowercase here)."
  (let ((tert (third element)))
    (and (>= tert #x08) (< tert #x10))))

(defun %numeric-digit-value (ch)
  "CH's decimal digit value (0-9) when it is a decimal digit — General_Category
   Nd — in the owned Unicode database, else NIL: what numeric=yes reads as a
   digit. F&O 3.1 §5.3.3 says only `a sequence of consecutive digits is
   interpreted as a number'; its parameters are LDML's (UTS #35), whose numeric
   setting takes the decimal digits (Nd) by numeric value. Asked of the database
   the rest of collation asks (%VARIABLE-P), not of the host Lisp's DIGIT-CHAR-P,
   which on SBCL (Unicode 15.0) misses U+0660 ARABIC-INDIC DIGIT ZERO and every
   digit encoded since (internal record of 2026-12-12)."
  (cl-xml-vocabularies/text:decimal-digit-value
   (char-code ch) (cl-xml-vocabularies/text:owned-unicode-database)))

(defun %numeric-run-elements (digits)
  "The elements for a run of decimal DIGITS (%NUMERIC-DIGIT-VALUE: Nd, any
   family) under numeric=yes: the run compares by VALUE. Leading digits of value
   0 are dropped — in any family, `٠٢' as `2' — keeping the last when every
   digit is 0; then two elements lead — the primary of DIGIT ZERO, and that
   primary plus the number of significant digits — followed by each digit's own
   elements, or, for a digit the table does not list (one newer than its UCA
   version), the ASCII digit's of the same value. Two runs therefore compare
   first by length (more digits, larger value) and then digit by digit; `Chap2'
   < `Chap10' (QT3 compare-034), `a٢' < `a١٠'."
  (let* ((lead (or (position-if-not (lambda (d) (eql 0 (%numeric-digit-value d))) digits)
                   (1- (length digits))))
         (stripped (subseq digits lead))
         (zero (first (char-elements #\0)))
         (p0 (first zero)))
    (append (list (list p0 #x20 #x2 0)
                  (list (+ p0 (min 200 (length stripped))) #x20 #x2 0))
            (loop for d across stripped
                  append (multiple-value-bind (elements found)
                             (gethash (char-code d) *collation-table*)
                           (if found
                               elements
                               (char-elements (digit-char (%numeric-digit-value d)))))))))

(defun string-elements (s coll)
  "The collation elements of S under COLL, as a list of
   (element char-index ordinal count): the element, the index of the
   character it came from, its position among that character's
   elements, and how many that character has — what substring
   matching needs to keep a match on character boundaries."
  (let ((s (cond ((collation-tailoring coll)
                  ;; a tailoring names PRECOMPOSED characters (sv's å, ä,
                  ;; ö): NFC first, so a decomposed spelling — canonically
                  ;; equivalent — meets the same entry
                  (cl-xml-vocabularies/text:owned-normalize s :nfc))
                 ((collation-normalization coll)
                  (cl-xml-vocabularies/text:owned-normalize s :nfd))
                 (t s)))
        (table (let ((tl (collation-tailoring coll))) (and tl (tailoring-table tl))))
        (out nil)
        (i 0)
        (n (length s)))
    (loop while (< i n)
          do (let ((ch (char s i)))
               (if (and (collation-numeric coll) (%numeric-digit-value ch))
                   (let* ((j (or (position-if-not #'%numeric-digit-value s :start i) n))
                          (elements (%numeric-run-elements (subseq s i j)))
                          (count (length elements)))
                     (loop for e in elements for k from 0
                           do (push (list e i k count) out))
                     (setf i j))
                   (let* ((elements (multiple-value-bind (e found)
                                        (and table (gethash (char-code ch) table))
                                      (if found e (char-elements ch))))
                          (count (length elements)))
                     (loop for e in elements for k from 0
                           do (push (list e i k count) out))
                     (incf i)))))
    (nreverse out)))

(defun %level-limit (strength)
  (ecase strength
    (:primary 1) (:secondary 2) (:tertiary 3) (:quaternary 4) (:identical 5)))

(defun %string-elements-with-alternate (s coll)
  "STRING-ELEMENTS with UTS #10 §4's alternate handling applied to
   each element: under `blanked' a variable element is dropped; under
   `shifted' a variable element (and any completely-ignorable element
   following one) becomes [0.0.0.p] and every other element gets a
   quaternary FFFF. Under `non-ignorable' the quaternary is FFFF
   throughout. Returns a list of (weights char-index ordinal count)
   where WEIGHTS is (p s t q upper-p)."
  (let ((shifted (eq (collation-alternate coll) :shifted))
        (blanked (eq (collation-alternate coll) :blanked))
        (after-variable nil)
        (out nil))
    (dolist (item (string-elements s coll) (nreverse out))
      (destructuring-bind (element index ordinal count) item
        (let* ((ch (char s (min index (1- (length s)))))
               (variable (and (or shifted blanked) (%variable-p ch element coll)))
               (p (first element)) (sec (second element)) (tert (third element))
               (ignorable (and (zerop p) (zerop sec) (zerop tert))))
          (cond
            ((and blanked variable) nil)
            ((and shifted variable)
             (setf after-variable t)
             (push (list (list 0 0 0 p nil) index ordinal count) out))
            ((and shifted after-variable ignorable)
             (push (list (list 0 0 0 0 nil) index ordinal count) out))
            (t
             (setf after-variable nil)
             (push (list (list p sec tert #xFFFF (%upper-element-p element)) index ordinal count)
                   out))))))))

(defun %build-sort-key (s designator)
  "The UTS #10 §7 sort key of S under DESIGNATOR, as a string whose
   codepoint order and equality are the collation's: level by level,
   the non-zero weights of that level as characters, levels separated
   by code 0 (below every weight, so a prefix keys lower). Level order:
   primary, secondary (reversed under backwards=yes), the CASE level
   when caseLevel=yes or caseFirst is given (0 for the case that comes
   first), tertiary, quaternary (only meaningful under shifted), and
   for `identical' the NFD codepoints. Codepoint keys are the string
   itself; a case-folding collation's, the fold (COLLATION-CASE-FOLD)."
  (let ((coll (%designator-collation designator)))
    (cond
      ((null coll) s)
      ((collation-case-fold coll) (funcall (collation-case-fold coll) s))
      (t
       (ensure-collation-loaded)
       (let* ((strength (collation-strength coll))
              (limit (%level-limit strength))
              (items (mapcar #'first (%string-elements-with-alternate s coll)))
              (out (make-string-output-stream)))
         (flet ((emit (weights)
                  ;; a tailored collation's weights are multiples of 1/16
                  ;; (tailoring.lisp): scaled to integers here, all of
                  ;; them, so the order between root and tailored holds
                  (let ((scale (if (collation-tailoring coll) +tailoring-scale+ 1)))
                    (dolist (w weights) (write-char (code-char (* scale w)) out))))
                (level (n) (remove 0 (mapcar (lambda (w) (nth n w)) items))))
           ;; L1
           (emit (level 0))
           ;; L2
           (when (>= limit 2)
             (write-char (code-char 0) out)
             (emit (if (collation-backwards coll) (reverse (level 1)) (level 1))))
           ;; case level, between L2 and L3
           (when (or (collation-case-level coll) (collation-case-first coll))
             (write-char (code-char 0) out)
             (let ((upper-first (eq (collation-case-first coll) :upper)))
               (dolist (w items)
                 ;; only elements with a non-zero primary carry case
                 (unless (zerop (first w))
                   (write-char (code-char (if (fifth w)
                                              (if upper-first 1 2)
                                              (if upper-first 2 1)))
                               out)))))
           ;; L3
           (when (>= limit 3)
             (write-char (code-char 0) out)
             (emit (level 2)))
           ;; L4 — the shifted quaternary
           (when (>= limit 4)
             (write-char (code-char 0) out)
             (emit (level 3)))
           ;; identical — the NFD codepoints
           (when (>= limit 5)
             (write-char (code-char 0) out)
             (loop for c across (cl-xml-vocabularies/text:owned-normalize s :nfd)
                   do (write-char (code-char (1+ (char-code c))) out))))
         (get-output-stream-string out))))))

(defparameter +sort-key-cache-limit+ 8192
  "Entries an interned collation's KEY-CACHE holds before it is cleared.")

(defun collation-sort-key (s designator)
  "%BUILD-SORT-KEY's key for S under DESIGNATOR — memoized in an interned
   collation's KEY-CACHE, which is cleared once it passes
   +SORT-KEY-CACHE-LIMIT+. A sort or merge compares each string several
   times and every comparison built both keys afresh: XSLT30TS merge-070
   built 17,212 keys over ~2,000 city names, half its allocation
   (2026-10-05). A key is a pure function of (S, collation), so the
   memo changes no answer."
  (let* ((coll (and (collation-p designator) designator))
         (cache (and coll (collation-key-cache coll))))
    (if (and cache (stringp s))
        (or (gethash s cache)
            (progn
              (when (> (hash-table-count cache) +sort-key-cache-limit+)
                (clrhash cache))
              (setf (gethash s cache) (%build-sort-key s designator))))
        (%build-sort-key s designator))))

(defun collation-compare (a b &key (strength :tertiary))
  "Compare two strings under STRENGTH — a strength keyword, a COLLATION
   object carrying every F&O 3.1 §5.3.3 parameter, :html-ascii, or NIL for
   codepoint. Returns -1, 0, or 1: the codepoint comparison of the two
   sort keys, which is the definition of the collation's order."
  (let ((ka (collation-sort-key a strength))
        (kb (collation-sort-key b strength)))
    (cond ((string< ka kb) -1)
          ((string> ka kb) 1)
          (t 0))))

;;; ===================================================================
;;; Substring matching — F&O 3.1 §5.3.6, over collation elements
;;; ===================================================================

(defun %match-units (s coll)
  "The units substring matching compares: for each element of S under
   COLL, its weights truncated to the strength's levels, with
   completely-ignorable-at-that-strength elements dropped; each with
   the character index, ordinal and count STRING-ELEMENTS gave it."
  (let ((limit (%level-limit (collation-strength coll))))
    (loop for (weights index ordinal count) in (%string-elements-with-alternate s coll)
          for key = (subseq weights 0 (min 4 limit))
          unless (every #'zerop key)
            collect (list key index ordinal count))))

(defun %find-units (hay needle &key (start 0) from-end)
  "The (start end) unit positions where NEEDLE's unit keys occur
   contiguously in HAY's, or NIL. A match must begin on a character's
   first element and end on a character's last element (F&O §5.3.6's
   'collation units' — half a character's expansion is not a match)."
  (let ((n (length needle)) (m (length hay)))
    (when (zerop n) (return-from %find-units (if from-end (list m m) (list start start))))
    (flet ((match-at (i)
             (and (<= (+ i n) m)
                  (= (third (nth i hay)) 0)
                  (let ((last (nth (+ i n -1) hay)))
                    (= (third last) (1- (fourth last))))
                  (loop for k below n
                        always (equal (first (nth (+ i k) hay)) (first (nth k needle)))))))
      (if from-end
          (loop for i from (- m n) downto start
                when (match-at i) return (list i (+ i n)))
          (loop for i from start to (- m n)
                when (match-at i) return (list i (+ i n)))))))

(defun %char-bounds (hay units-start units-end s)
  "The character range [from, to) of S that the unit range covers."
  (let ((from (if (< units-start (length hay)) (second (nth units-start hay)) (length s)))
        (to (if (< units-end (length hay)) (second (nth units-end hay)) (length s))))
    (values from to)))

(defun %match-char-end (s coll hay hit)
  "The character index just past a MINIMAL match HIT (unit positions in
   HAY, S's match units under COLL): the end of the character of the last
   matched unit, so ignorable characters after it stay outside the match.
   F&O 3.1 §5.5 Functions based on substring matching: \"The characters in
   $arg1 that match are the characters corresponding to these collation
   units\", and its minimal match is UTS #10 DS4's. %CHAR-BOUNDS ends a
   range at the NEXT unit's character, which swallowed the ignorables
   between: until 2026-10-11 fn:substring-after(\"abc--d-e-fghi\",
   \"--d-e-\", <UCA alternate=blanked strength=primary>) answered \"fghi\",
   where F&O 3.1 §5.5.5 fn:substring-after's own example returns \"-fghi\"
   (QT3 fo-test-fn-substring-after-005, -006). An empty match is at the
   start: a needle of ignorables alone is the zero-length string."
  (destructuring-bind (start end) hit
    (if (= start end)
        0
        (let ((last (second (nth (1- end) hay))))
          (or (loop for element in (string-elements s coll)
                    for index = (second element)
                    when (> index last) return index)
              (length s))))))

(defmacro %with-substring-collation ((coll designator) fast-codepoint fast-fold &body body)
  "Dispatch the codepoint and case-fold fast paths, else BODY with
   COLL bound to the collation object. FAST-FOLD runs for a case-folding
   collation (COLLATION-CASE-FOLD) with the local function CASEFOLD bound to
   its per-unit fold, which keeps a string's length, so a position in the
   folded string is a position in the original (the html-ascii fold, and
   the Unicode collation's UNICODE-UNIT-CASEFOLD since 2026-10-22)."
  `(let ((,coll (%designator-collation ,designator)))
     (cond ((null ,coll) ,fast-codepoint)
           ((collation-case-fold ,coll)
            (let ((fold (collation-case-fold ,coll :units t)))
              (flet ((casefold (s) (funcall fold s)))
                ,fast-fold)))
           (t (ensure-collation-loaded) ,@body))))

(defun collation-contains (haystack needle &key (strength :tertiary))
  "True if HAYSTACK contains NEEDLE under the collation (F&O §5.3.6:
   the needle's collation units occur contiguously in the haystack's)."
  (%with-substring-collation (coll strength)
      (and (search needle haystack) t)
      (and (search (casefold needle) (casefold haystack)) t)
    (and (%find-units (%match-units haystack coll) (%match-units needle coll)) t)))

(defun collation-starts-with (str prefix &key (strength :tertiary))
  (%with-substring-collation (coll strength)
      (and (>= (length str) (length prefix)) (string= str prefix :end1 (length prefix)))
      (let ((a (casefold str)) (b (casefold prefix)))
        (and (>= (length a) (length b)) (string= a b :end1 (length b))))
    (let* ((hay (%match-units str coll)) (nd (%match-units prefix coll))
           (hit (%find-units hay nd)))
      (and hit (zerop (first hit))))))

(defun collation-ends-with (str suffix &key (strength :tertiary))
  (%with-substring-collation (coll strength)
      (and (>= (length str) (length suffix))
           (string= str suffix :start1 (- (length str) (length suffix))))
      (let ((a (casefold str)) (b (casefold suffix)))
        (and (>= (length a) (length b)) (string= a b :start1 (- (length a) (length b)))))
    (let* ((hay (%match-units str coll)) (nd (%match-units suffix coll))
           (hit (%find-units hay nd :from-end t)))
      (and hit (= (second hit) (length hay))))))

(defun collation-substring-before (str target &key (strength :tertiary))
  "The part of STR before the first occurrence of TARGET, or \"\"."
  (%with-substring-collation (coll strength)
      (let ((p (search target str))) (if p (subseq str 0 p) ""))
      (let ((p (search (casefold target) (casefold str)))) (if p (subseq str 0 p) ""))
    (let* ((hay (%match-units str coll)) (nd (%match-units target coll))
           (hit (%find-units hay nd)))
      (if hit
          (multiple-value-bind (from to) (%char-bounds hay (first hit) (second hit) str)
            (declare (ignore to))
            (subseq str 0 from))
          ""))))

(defun collation-substring-after (str target &key (strength :tertiary))
  "The part of STR after the first occurrence of TARGET, or \"\"."
  (%with-substring-collation (coll strength)
      (let ((p (search target str))) (if p (subseq str (+ p (length target))) ""))
      (let ((p (search (casefold target) (casefold str))))
        (if p (subseq str (+ p (length target))) ""))
    (let* ((hay (%match-units str coll)) (nd (%match-units target coll))
           (hit (%find-units hay nd)))
      (if hit
          (subseq str (%match-char-end str coll hay hit))
          ""))))

(defun collation-substring-before-last (str target &key (strength :tertiary))
  "The part of STR before the LAST occurrence of TARGET, or \"\" —
   spec:fn-40#func-substring-before-last “fn:substring-before-last” (the draft of 13 October 2026): `The
   last occurrence is the one that starts last in $value', so occurrences
   may overlap (\"aaa\", \"aa\" → \"a\"). A zero-length TARGET, or one of
   ignorable units alone, `returns the value of $value' — itself the
   zero-length string when it holds only ignorable units."
  (%with-substring-collation (coll strength)
      (let ((p (search target str :from-end t))) (if p (subseq str 0 p) ""))
      (let ((p (search (casefold target) (casefold str) :from-end t)))
        (if p (subseq str 0 p) ""))
    (let* ((hay (%match-units str coll)) (nd (%match-units target coll))
           (hit (and hay (%find-units hay nd :from-end t))))
      (if hit
          (multiple-value-bind (from to) (%char-bounds hay (first hit) (second hit) str)
            (declare (ignore to))
            (subseq str 0 from))
          ""))))

(defun collation-substring-after-last (str target &key (strength :tertiary))
  "The part of STR after the LAST occurrence of TARGET, or \"\" —
   spec:fn-40#func-substring-after-last “fn:substring-after-last” (the draft of 13 October 2026). `A
   zero-length $substring is regarded as occurring at the end of $value,
   which is why the result is then the zero-length string, while
   fn:substring-after returns $value' — and a TARGET of ignorable units
   alone is that zero-length string. The match is minimal, ending at its
   last matched unit's character (%MATCH-CHAR-END), as in
   COLLATION-SUBSTRING-AFTER."
  (%with-substring-collation (coll strength)
      (let ((p (search target str :from-end t)))
        (if p (subseq str (+ p (length target))) ""))
      (let ((p (search (casefold target) (casefold str) :from-end t)))
        (if p (subseq str (+ p (length target))) ""))
    (let* ((hay (%match-units str coll)) (nd (%match-units target coll))
           (hit (and nd (%find-units hay nd :from-end t))))
      (if hit
          (subseq str (%match-char-end str coll hay hit))
          ""))))

;;; ===================================================================
;;; Collation URI parsing
;;; ===================================================================

(define-condition unsupported-collation (error)
  ((uri :initarg :uri :reader unsupported-collation-uri)
   (reason :initarg :reason :initform nil :reader unsupported-collation-reason)
   (spec-code :initform "FOCH0002" :reader unsupported-collation-spec-code))
  (:report (lambda (c stream)
             (format stream "FOCH0002: unsupported collation ~s~@[ (~a)~]"
                     (unsupported-collation-uri c)
                     (unsupported-collation-reason c))))
  (:documentation
   "Raised for a collation this processor cannot provide.

    The code travels as a SLOT as well as in the report: this package
    sits below the eval layer, so it cannot use `eval-error`, and the
    XSLT side's error-code channel scrapes the report. Carrying it
    both ways means neither consumer has to parse prose."))

(defparameter +uca-parameters-honoured+
  '("strength" "fallback" "alternate" "maxVariable" "caseLevel" "caseFirst"
    "numeric" "backwards" "normalization")
  "UCA collation parameters this processor honours EXACTLY (Arc 4 of
   the collation census, 2026-09-02: every one but `strength' and
   `fallback' was lax before). `version' is honoured when it equals
   COLLATION-UCA-VERSION and lax otherwise — decided per URI in
   PARSE-COLLATION-URI, not by this list.")

(defparameter +uca-parameters-lax+
  '("lang" "reorder")
  "UCA parameters accepted but NOT applied.

   Declared rather than implied, because the difference decides what
   `fallback=no` must do — and because a second implementation has to
   agree with this list to give the same answers. Emitted to the Swift
   side by tools/emit-swift.lisp.

   Honesty note: `lang` is listed lax because most languages have no
   tailoring here, so `lang=de` and `lang=en` compare identically. A
   language whose CLDR rules are shipped (data/cldr/collation/LANG.rules,
   tailoring.lisp — `sv' since 2026-10-05) IS tailored, and for it
   %UCA-UNHONOURED-PARAMETERS counts `lang' honoured.")

(defparameter +uca-parameter-values+
  '(("fallback"      "yes" "no")
    ("lang"          :any)
    ("version"       :any)
    ("strength"      "primary" "secondary" "tertiary" "quaternary" "identical"
                     "1" "2" "3" "4" "5")
    ("maxVariable"   "space" "punct" "symbol" "currency")
    ("alternate"     "non-ignorable" "shifted" "blanked")
    ("backwards"     "yes" "no")
    ("normalization" "yes" "no")
    ("caseLevel"     "yes" "no")
    ("caseFirst"     "upper" "lower")
    ("numeric"       "yes" "no")
    ("reorder"       :any))
  "F&O 3.1 §5.3.3's parameter table (specs/functions-and-operators-
   rec31.xml, uca-collations), keyword -> admitted values, transcribed
   as engine data so the recogniser asks the TABLE rather than a cond.
   :ANY marks the three whose value space the section leaves open
   (a language code, a version string, a reorder list); `strength'
   carries the digit synonyms the section names ('or 1|2|3|4|5 as
   synonyms'). What the table decides, verbatim from the same section:

     'If a query parameter uses a keyword or value which is not
      defined in this specification then the meaning is
      implementation-defined. ... if it does not recognize the
      keyword or value then if the fallback parameter is present with
      the value no it should reject the collation as unsupported,
      otherwise it should ignore the unrecognized parameter.'

     'If two query parameters use the same keyword then the last one
      wins.'

   So an unknown keyword or an out-of-table value is a REFUSAL only
   under fallback=no, and is dropped otherwise. Until 2026-09-02 an
   unknown VALUE was never noticed at all: `strength=unknown;
   fallback=no' compared at tertiary strength and answered -1 where
   QT3 UCA-collation-003 expects FOCH0002 (Arc 3 of the collation
   census).")

(defparameter +codepoint-collation-uri+
  "http://www.w3.org/2005/xpath-functions/collation/codepoint"
  "F&O 3.1 §5.3.2 — the one collation every processor must support,
   and the default when nothing declares another.")

(defparameter +uca-collation-uri+ "http://www.w3.org/2013/collation/UCA"
  "F&O 3.1 §5.3.3: 'This family of URIs use the scheme and path
   http://www.w3.org/2013/collation/UCA followed by an optional query
   part.'")

(defparameter +html-ascii-case-insensitive-collation-uri+
  "http://www.w3.org/2005/xpath-functions/collation/html-ascii-case-insensitive"
  "F&O 3.1 §5.3.4.")

(defparameter +unicode-case-insensitive-collation-uri+
  "http://www.w3.org/2005/xpath-functions/collation/unicode-case-insensitive"
  "spec:fn-40#unicode-case-insensitive-collation “The Unicode case-insensitive collation”: `The collation
   URI http://www.w3.org/2005/xpath-functions/collation/unicode-case-insensitive
   must be recognized by every implementation.' Strength :unicode-ci
   (COLLATION-CASE-FOLD). Recognised since 2026-10-22 (afl-q4c Q2a).")

(defparameter +test-suite-caseblind-collation-uris+
  '("http://www.w3.org/2010/09/qt-fots-catalog/collation/caseblind"
    "http://www.w3.org/xslts/collation/caseblind")
  "The two conformance suites' declared case-blind collations (QT3's
   catalog <collation> environment; XSLT30TS's). Provided as
   SECONDARY-strength UCA — case-insensitive, accent-sensitive —
   which is what both suites' cells expect of them; declared here as
   exact URIs rather than recognised by the substring `caseblind',
   which is what this recogniser did until 2026-09-02.")

(defun %uca-query-parameters (uri)
  "The keyword=value pairs of a UCA URI's query, as an alist, in
   order. §5.3.3's 'last one wins' is applied by the reader, which
   looks each keyword up from the END."
  (let ((question (position #\? uri)))
    (when question
      (let ((query (subseq uri (1+ question)))
            (out nil)
            (start 0))
        (loop for i = (position #\; query :start start)
              do (let* ((piece (subseq query start (or i (length query))))
                        (eq-pos (position #\= piece)))
                   (when eq-pos
                     (push (cons (subseq piece 0 eq-pos) (subseq piece (1+ eq-pos)))
                           out)))
                 (if i (setf start (1+ i)) (return)))
        (nreverse out)))))

(defun %uca-parameter (params keyword)
  "The value of KEYWORD in PARAMS, last occurrence winning (§5.3.3),
   or NIL."
  (let ((hit (find keyword (reverse params) :key #'car :test #'string=)))
    (and hit (cdr hit))))

(defun %uca-unrecognised-parameters (params)
  "The (keyword . value) pairs of PARAMS that +UCA-PARAMETER-VALUES+
   does not admit — an unknown keyword, or a known keyword with a
   value outside its list. Keywords are case-sensitive, as LDML's
   are."
  (remove-if (lambda (p)
               (let ((row (assoc (car p) +uca-parameter-values+ :test #'string=)))
                 (and row
                      (or (eq (second row) :any)
                          (member (cdr p) (cdr row) :test #'string=)))))
             params))

(defun %uca-uri-p (uri)
  "Exactly the UCA family: the scheme-and-path, followed by nothing
   or by `?' and a query."
  (let ((n (length +uca-collation-uri+)))
    (and (>= (length uri) n)
         (string= uri +uca-collation-uri+ :end1 n)
         (or (= (length uri) n)
             (char= (char uri n) #\?)))))

(defparameter +uca-strength-levels+
  '((("primary" "1") . :primary)
    (("secondary" "2") . :secondary)
    (("tertiary" "3") . :tertiary)
    (("quaternary" "4") . :quaternary)
    (("identical" "5") . :identical))
  "F&O §5.3.3 `strength' spellings, each pair naming one UTS #10 level.
   Absent or unrecognised is tertiary (the parameter table's default).")

(defun %uca-strength-level (strength)
  "The UTS #10 level a `strength' value names; :TERTIARY when STRENGTH
   is NIL or unrecognised."
  (or (and strength
           (cdr (find strength +uca-strength-levels+
                      :test (lambda (s names) (member s names :test #'string=))
                      :key #'car)))
      :tertiary))

(defun %uca-unhonoured-parameters (params)
  "The recognised parameters this processor does NOT apply exactly:
   everything outside +UCA-PARAMETERS-HONOURED+ except a `version'
   naming the table the engine carries (§5.3.3 `version', honoured
   exactly when the versions agree)."
  (remove-if (lambda (p)
               (or (member (car p) +uca-parameters-honoured+ :test #'string=)
                   ;; lang IS honoured for a language with a tailoring
                   (and (string= (car p) "lang") (tailoring-for-lang (cdr p)))
                   (and (string= (car p) "version")
                        (progn (ensure-collation-loaded)
                               (equal (cdr p) *collation-uca-version*)))))
             params))

(defun %refuse-inexact-uca (uri unrecognised unhonoured)
  "The fallback=no refusals (F&O §5.3.3): an unrecognised keyword or
   value first, then a recognised parameter this processor cannot
   honour. Each is FOCH0002 with the offending names in the reason."
  (when unrecognised
    (error 'unsupported-collation
           :uri uri
           :reason (format nil "fallback=no, and ~{~a~^, ~} not defined by F&O §5.3.3"
                           (mapcar (lambda (p) (format nil "~a=~a" (car p) (cdr p)))
                                   unrecognised))))
  (when unhonoured
    (error 'unsupported-collation
           :uri uri
           :reason (format nil "fallback=no, and ~{~a~^, ~} not honoured"
                           (mapcar #'car unhonoured)))))

(defun %uca-keyword (params keyword table default)
  "PARAMS' value for KEYWORD mapped through TABLE (an alist of spelling
   . keyword), or DEFAULT when absent or unlisted."
  (let ((hit (assoc (%uca-parameter params keyword) table :test #'equal)))
    (if hit (cdr hit) default)))

(defun %uca-options (params)
  "The parameters the comparator applies, as the plist the COLLATION
   object is built from (RESOLVE-COLLATION). Defaults are the §5.3.3
   parameter table's."
  (list :alternate (%uca-keyword params "alternate"
                                 '(("shifted" . :shifted) ("blanked" . :blanked))
                                 :non-ignorable)
        :max-variable (%uca-keyword params "maxVariable"
                                    '(("space" . :space) ("symbol" . :symbol)
                                      ("currency" . :currency))
                                    :punct)
        :case-first (%uca-keyword params "caseFirst"
                                  '(("upper" . :upper) ("lower" . :lower))
                                  nil)
        :case-level (equal (%uca-parameter params "caseLevel") "yes")
        :numeric (equal (%uca-parameter params "numeric") "yes")
        :backwards (equal (%uca-parameter params "backwards") "yes")
        :normalization (equal (%uca-parameter params "normalization") "yes")
        ;; `lang': the locale's tailoring when one is shipped
        ;; (data/cldr/collation/LANG.rules), else root — see
        ;; +UCA-PARAMETERS-LAX+
        :tailoring (tailoring-for-lang (%uca-parameter params "lang"))))

(defun parse-collation-uri (uri)
  "Resolve a collation URI to what this processor makes of it.

   Returns (values STRENGTH STATUS), where STRENGTH is :primary,
   :secondary, :tertiary, :html-ascii, :unicode-ci or NIL (codepoint), and STATUS
   is :exact or :best-effort. Signals UNSUPPORTED-COLLATION (FOCH0002)
   when the collation cannot be provided.

   RECOGNITION IS EXACT (Arc 3 of the collation census, 2026-09-02).
   Until then this matched by SUBSTRING — `codepoint', `UCA',
   `caseblind' anywhere in the URI — so
   `http://example.com/codepoint-foo' and `…/collation/codepoint/
   unknown' were both the codepoint collation, and a relative
   reference like `collation/codepoint' resolved by accident rather
   than against the static base URI (which RESOLVE-COLLATION now does,
   F&O §5.3.5 arm 3, before this function sees the string). The
   recognised set is DECLARED: +CODEPOINT-COLLATION-URI+,
   +HTML-ASCII-CASE-INSENSITIVE-COLLATION-URI+,
   +UNICODE-CASE-INSENSITIVE-COLLATION-URI+, the two
   +TEST-SUITE-CASEBLIND-COLLATION-URIS+, and the UCA family under
   +UCA-PARAMETER-VALUES+.

   THE FALLBACK RULE (F&O §5.3.3, quoted at +UCA-PARAMETER-VALUES+).
   With fallback absent or yes, a well-formed UCA URI is ACCEPTED and
   served best-effort — an unknown keyword or value is ignored, a
   tailoring this processor does not apply is degraded. With
   fallback=no, an unknown keyword or value, or any parameter beyond
   strength (this processor's DUCET has no locale tailoring, so lang
   included), means the request cannot be honoured exactly: refuse.
   Saxon-HE behaves the same way and does not implement UCA either
   (it falls back); full UCA there means Saxon-PE/EE with ICU."
  (cond
    ((null uri) (values nil :exact))
    ((string= uri "") (values nil :exact))
    ((string= uri +codepoint-collation-uri+) (values nil :exact))
    ((string= uri +html-ascii-case-insensitive-collation-uri+) (values :html-ascii :exact))
    ((string= uri +unicode-case-insensitive-collation-uri+) (values :unicode-ci :exact))
    ((member uri +test-suite-caseblind-collation-uris+ :test #'string=)
     (values :secondary :best-effort))
    ((%uca-uri-p uri)
     (let* ((params (%uca-query-parameters uri))
            (fallback (or (%uca-parameter params "fallback") "yes"))
            (unrecognised (%uca-unrecognised-parameters params))
            (unhonoured (%uca-unhonoured-parameters params)))
       (when (string= fallback "no")
         (%refuse-inexact-uca uri unrecognised unhonoured))
       (values (%uca-strength-level (%uca-parameter params "strength"))
               (if (or unhonoured unrecognised) :best-effort :exact)
               (%uca-options params))))
    (t
     (error 'unsupported-collation :uri uri :reason "unrecognised collation URI"))))

;;; ===================================================================
;;; The collation OBJECT and the default-collation CARRIER
;;; ===================================================================
;;;
;;; Until 2026-09-02 a collation reached a comparison as a STRENGTH
;;; KEYWORD handed from PARSE-COLLATION-URI straight to the caller,
;;; and "which collation applies when none is given" had no carrier
;;; at all: fn:default-collation was a constant, the XSLT
;;; [xsl:]default-collation attribute was declared on 77 element
;;; models and read by nothing, and XQuery's DefaultCollationDecl was
;;; parsed and dropped. Every door therefore defaulted to codepoint —
;;; XSLT30TS `collations` measured 13/43 cold on 86d7a8b, and 22 of
;;; the 30 failures were this one absence. See
;;; docs/census-targets/collation-selection.md.
;;;
;;; XPath 3.1 §2.1.1, verbatim (specs/xpath-rec31.xml, static_context):
;;;
;;;   "Default collation. This identifies one of the collations in
;;;    statically known collations as the collation to be used by
;;;    functions and operators for comparing and ordering values of
;;;    type xs:string and xs:anyURI (and types derived from them) when
;;;    no explicit collation is specified."
;;;
;;; That component lives HERE, beneath eval/fn/xslt/xquery, because
;;; every one of them reads it and none of them may own it.

(defvar *collation-cache* (host:make-hash-table* :test 'equal :synchronized t)
  "URI -> COLLATION. Resolution is pure in the URI, so caching is
   safe; an unsupported URI is NOT cached (it signals every time,
   which is what a refusal should do). Synchronized because evaluations
   on several threads resolve at once (internal record of 2026-11-24).")

(defun %relative-uri-p (uri)
  "A URI reference with no scheme — RFC 3986 §4.2. The scheme, if
   present, precedes the first ':' and starts with a letter; a '/',
   '?' or '#' before any ':' means there is none."
  (let ((colon (position #\: uri)))
    (or (null colon)
        (zerop colon)
        (not (alpha-char-p (char uri 0)))
        (find-if (lambda (c) (member c '(#\/ #\? #\#))) uri :end colon))))

(defvar *relative-collation-base* nil
  "A function of no arguments answering the static context's base URI
   as a string (or NIL) for a caller that passes RESOLVE-COLLATION no
   :BASE-URI of its own — F&O 3.1 §5.3.5's @third-arm third arm needs the base
   at evaluation time, and this package sits beneath the runtime that
   knows it. FN installs a reader of fn:static-base-uri's carrier;
   nothing here depends on how. NIL means no base is known, and a
   relative reference is then unresolvable (§5.3.5 @foch0002-unresolvable: FOCH0002).")

(defun resolve-collation (uri &key base-uri)
  "The COLLATION object for URI, or NIL for 'the codepoint default'
   when URI is NIL. Signals UNSUPPORTED-COLLATION (FOCH0002) when the
   URI is not one this processor provides.

   F&O 3.1 §5.3.5 @third-arm, third arm: 'If the value of the collation argument
   is a relative URI reference, it is resolved against the base-URI
   from the static context.' BASE-URI is that base when the caller
   has one; without it a relative reference is passed through as
   written, which is what every caller did before this function
   existed (the substring recogniser in PARSE-COLLATION-URI is what
   makes `collation/codepoint' resolve at all — Arc 3 of the census
   replaces that with exact recognition, and this is the seam it
   will use)."
  (when uri
    (let* ((base (or base-uri
                     (and *relative-collation-base* (funcall *relative-collation-base*))))
           (uri (cond ((not (%relative-uri-p uri)) uri)
                      ;; §5.3.5 @relative-uri-reference: 'If it is a relative URI reference and
                      ;; cannot be resolved (for example, because the
                      ;; base-URI is not known) a dynamic error is
                      ;; raised [err:FOCH0002].' Until 2026-09-02 the
                      ;; substring recogniser accepted `collation/
                      ;; codepoint' unresolved.
                      ((null base)
                       (error 'unsupported-collation :uri uri
                              :reason "relative reference and no static base URI to resolve it against"))
                      (t (handler-case
                             (puri:render-uri (puri:merge-uris uri base) nil)
                           (error () uri))))))
      (or (gethash uri *collation-cache*)
          (multiple-value-bind (strength status options) (parse-collation-uri uri)
            (setf (gethash uri *collation-cache*)
                  (apply #'%make-collation :uri uri :strength strength
                         :status status
                         ;; interned, so worth a sort-key memo
                         ;; (COLLATION-SORT-KEY)
                         :key-cache (host:make-hash-table* :test 'equal :synchronized t)
                         options)))))))

(defvar *default-collation* nil
  "The static context's DEFAULT COLLATION (XPath 3.1 §2.1.1) in force
   for the expression being evaluated: a COLLATION object, or NIL for
   the codepoint collation.

   BOUND, never assigned. The XSLT compiler stamps each expression
   with `(:default-collation URI ir)' from the nearest
   [xsl:]default-collation attribute (XSLT 3.0 §3.4), the XQueryX
   translator stamps a module's expressions from its
   DefaultCollationDecl (XQuery 3.1 §4.4), and the evaluators bind
   this around the wrapped IR — the same scope-rebound shape as
   NAV:*DEFAULT-ELEMENT-NAMESPACE*, for the same reason: which
   collation an unqualified comparison uses is a property of WHERE
   THE EXPRESSION WAS WRITTEN.

   Read by fn:default-collation, by XPATH-VALUE-COMPARE's string arm
   (value and general comparison of xs:string / xs:anyURI), and by
   every F&O function with a $collation parameter when that argument
   is absent (EFFECTIVE-COLLATION-STRENGTH).")

(declaim (inline default-collation-uri default-collation-strength))

(defun default-collation-uri ()
  "The URI fn:default-collation answers with."
  (if *default-collation*
      (collation-uri *default-collation*)
      +codepoint-collation-uri+))

(defun default-collation-strength ()
  "The collation a comparison with no explicit collation compares
   under — the COLLATION object itself since Arc 4 (it carries every
   §5.3.3 parameter, not just a strength), or NIL for codepoint. Every
   comparator entry point accepts the object where it accepted a
   strength keyword, so the name is kept for its callers."
  (and *default-collation*
       (if (collation-strength *default-collation*) *default-collation* nil)))

(defun effective-collation-strength (explicit &key base-uri)
  "F&O 3.1 §5.3.5, the first two arms in one place:

     'If the function specifies an explicit collation, CollationA
      ... then: If CollationA is supported by the implementation,
      then CollationA is used. Otherwise, a dynamic error is raised
      [err:FOCH0002].'
     'If no collation is explicitly specified for the function and
      the default collation in the XQuery/XPath static context is
      CollationB, then: If CollationB is supported ... CollationB is
      used.'

   EXPLICIT is the $collation argument as given (a string, or NIL /
   empty for absent). Returns the strength to compare at — NIL for
   codepoint — and signals FOCH0002 for an explicit URI this
   processor cannot provide. Every F&O door with a $collation
   parameter goes through here, so 'explicit else default' is decided
   once rather than once per function."
  (if (and (stringp explicit) (plusp (length explicit)))
      (let ((c (resolve-collation explicit :base-uri base-uri)))
        (and (collation-strength c) c))
      (default-collation-strength)))

(defun resolve-default-collation-list (value &key base-uri)
  "XSLT 3.0 §3.4 @default-collation-attribute, the [xsl:]default-collation attribute, verbatim
   (specs/xslt-rec30.xml, standard-attributes):

     'If the implementation recognizes one or more of the resulting
      absolute collation URIs, then it uses the first one that it
      recognizes as the default collation.'

   VALUE is the attribute's whitespace-separated list. Returns the
   COLLATION for the first recognised URI, or NIL when none is
   recognised — the caller turns NIL into XTSE0125, which is XSLT's
   code, not this module's. An EMPTY list also returns NIL, and the
   caller must treat that as the same static error; XSLT 3.0 §3.4's @default-collation-rule rule has
   no arm for 'no URI at all'."
  (let ((start 0) (n (length value)))
    (loop
      (let ((s (position-if-not #'%xml-whitespace-p value :start start)))
        (unless s (return nil))
        (let* ((e (or (position-if #'%xml-whitespace-p value :start s) n))
               (uri (subseq value s e))
               (c (handler-case (resolve-collation uri :base-uri base-uri)
                    (unsupported-collation () nil))))
          (when c (return c))
          (setf start e))))))

(defun %xml-whitespace-p (c)
  (member c '(#\Space #\Tab #\Newline #\Return)))

;;; ===================================================================
;;; The collation object's three operations: EQUAL, COMPARE, KEY
;;; ===================================================================
;;;
;;; Arc 2 of the collation census (docs/census-targets/collation-
;;; selection.md): every door that VALIDATED a collation and then
;;; compared by codepoint — fn:distinct-values / index-of / max / min,
;;; xsl:sort, xsl:for-each-group, xsl:key, XQuery order-by — needs
;;; one of these three, and a KEY is what lets grouping and key
;;; indexes hash under a collation instead of comparing pairwise.

(defun collation-key-string (s &optional (strength (default-collation-strength)))
  "A string whose CODEPOINT order and equality agree with
   COLLATION-COMPARE under STRENGTH — F&O 3.1 §5.3.8's contract for
   fn:collation-key, in the engine's own currency (a string, so a hash
   table keyed on it groups under the collation). Since Arc 4 this IS
   the UTS #10 sort key (COLLATION-SORT-KEY), with every §5.3.3
   parameter applied; NIL strength is codepoint (the string itself)
   and :html-ascii the ASCII fold."
  (collation-sort-key s strength))

(defun collation-key-octets (s &optional (strength (default-collation-strength)))
  "fn:collation-key's value proper: the octets of COLLATION-KEY-STRING,
   three per character (big-endian, so octet order is code order and
   supplementary-plane codepoints under the codepoint collation keep
   their order). F&O 3.1 §5.3.8: 'the result ... is an xs:base64Binary
   value ... such that comparing two such values ... gives the same
   result as comparing the original strings under the collation'."
  (let* ((k (collation-key-string s strength))
         (v (make-array (* 3 (length k)) :element-type '(unsigned-byte 8))))
    (loop for c across k
          for i from 0 by 3
          for code = (char-code c)
          do (setf (aref v i) (ldb (byte 8 16) code)
                   (aref v (+ i 1)) (ldb (byte 8 8) code)
                   (aref v (+ i 2)) (ldb (byte 8 0) code)))
    v))

(defun collation-equal-p (a b &optional (strength (default-collation-strength)))
  "Are strings A and B equal under STRENGTH? Codepoint (NIL) is
   STRING=; anything else is COLLATION-COMPARE answering zero."
  (if strength
      (zerop (collation-compare a b :strength strength))
      (string= a b)))

(defun collation-less-p (a b &optional (strength (default-collation-strength)))
  "Is string A before string B under STRENGTH?"
  (if strength
      (minusp (collation-compare a b :strength strength))
      (and (string< a b) t)))

(defun call-with-collation (explicit thunk &key base-uri)
  "Run THUNK with *DEFAULT-COLLATION* bound to EXPLICIT when a
   non-empty explicit collation URI is given — F&O 3.1 §5.3.5's @first-arm first
   arm, refusing an unsupported one as FOCH0002 — and unchanged (the
   static context's default, §5.3.5's @second-arm second arm) otherwise. This is
   how a function's $collation argument reaches a comparator that
   was written against the default collation only: the comparator
   keeps one door, and the explicit argument walks through it."
  (if (and (stringp explicit) (plusp (length explicit)))
      (let ((*default-collation* (resolve-collation explicit :base-uri base-uri)))
        (funcall thunk))
      (funcall thunk)))
