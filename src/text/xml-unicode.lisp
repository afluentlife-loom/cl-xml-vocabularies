;;;; xml-unicode.lisp — the XML specifications' own Unicode notions, a thin
;;;; layer over the Unicode library's operations (internal record of 2026-12-12; internal record of 2026-12-12
;;;; recommendation R2): F&O's composing character and FULLY-NORMALIZED
;;;; (fn:normalize-unicode, the same words in F&O 3.1 and 4.0) and XSD 1.0's
;;;; names for blocks Unicode has since renamed or split. Unicode defines none
;;;; of them, so the library (cl-xml-vocabularies/unicode, src/unicode/) keeps
;;;; none: each is built here from what the library answers — the canonical
;;;; decomposition mapping, the combining class, Composition_Exclusion, the
;;;; version's own blocks and UAX #15's four forms.
;;;;
;;;; NORMALIZE and BLOCK-RANGES are this package's own symbols (the package
;;;; shadows the library's), so every caller of TEXT:NORMALIZE and
;;;; TEXT:BLOCK-RANGES reaches the layer under the name it always used.

(in-package #:cl-xml-vocabularies/text)

;;; ── XSD 1.0's block names ────────────────────────────────────────────────

(defparameter +xsd10-block-names+
  '(("greek" (#x370 . #x3FF))
    ("combiningmarksforsymbols" (#x20D0 . #x20FF))
    ("privateuse" (#xE000 . #xF8FF) (#xF0000 . #xFFFFD) (#x100000 . #x10FFFD)))
  "XSD 1.0 Appendix F's names for blocks Unicode has since renamed or split,
   by loose name: IsGreek is Greek and Coptic, IsCombiningMarksforSymbols is
   Combining Diacritical Marks for Symbols, IsPrivateUse ALL THREE
   private-use ranges. Consulted only when the version's Blocks.txt has no
   block of the name (so 3.1.0's own Private Use block answers there), as the
   Swift port's legacyBlocks are.")

(defun block-ranges (name &optional (db (current-unicode)))
  "The (START . END) ranges of the block NAME names in DB (NAME without the
   `Is' of `\\p{IsX}'), compared loosely; XSD 1.0's renamed names after the
   version's own (the library's BLOCK-RANGES); NIL when the version has no
   such block."
  (or (cl-xml-vocabularies/unicode:block-ranges name db)
      (rest (assoc (loose-name name) +xsd10-block-names+ :test #'string=))))

;;; ── F&O's composing character and FULLY-NORMALIZED ─────────────────────
;;;
(defvar *composing-seconds* (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "A Unicode database -> its COMPOSING-SECONDS table, made the first time a
   composing character is asked of that version.")

(defun composing-seconds (db)
  "The code points of DB's version that are the second character in the
   canonical decomposition mapping of a character not in the Composition
   Exclusion Table, as a table code -> T: COMPOSING-CHARACTER-P's first
   clause, from the library's DECOMPOSITION-MAPPING and
   COMPOSITION-EXCLUSION-P over the code space, once per version."
  (or (gethash db *composing-seconds*)
      (setf (gethash db *composing-seconds*)
            (let ((seconds (make-hash-table)))
              (dotimes (code #x110000 seconds)
                (let ((entry (decomposition-mapping code db)))
                  (when (and entry (not (car entry)) (= (length (cdr entry)) 2)
                             (not (composition-exclusion-p code db)))
                    (setf (gethash (second (cdr entry)) seconds) t))))))))

(defun composing-character-p (code &optional (db (current-unicode)))
  "Is CODE a composing character in DB's Unicode version? fn:normalize-unicode
   defines it for FULLY-NORMALIZED, word for word the same in F&O 3.1 and 4.0:
   spec:fn-31#func-normalize-unicode (implements) “A composing character is a character that is one or both of the following” — optional in 3.1: an implementation may support FULLY-NORMALIZED;
   spec:fn-40#func-normalize-unicode (implements) “A composing character is a character that is one or both of the following” — unchanged in 4.0, and still optional.
   Its two clauses (the second character in the canonical decomposition
   mapping of a character not in the Composition Exclusion Table; of
   non-zero canonical combining class) are COMPOSING-SECONDS and the
   library's COMBINING-CLASS."
  (or (plusp (combining-class code db))
      (and (gethash code (composing-seconds db)) t)))

(defun fully-normalize (string db)
  "STRING converted to FULLY-NORMALIZED form, by the algorithm F&O 3.1 and
   4.0 state identically:
   spec:fn-31#func-normalize-unicode (implements) “A string is converted to FULLY-NORMALIZED form as follows: if the first character in the string is a composing character, prepend a single space (x20); convert the resulting string to normalization form NFC” — optional in 3.1;
   spec:fn-40#func-normalize-unicode (implements) “A string is converted to FULLY-NORMALIZED form as follows: if the first character in the string is a composing character, prepend a single space (x20); convert the resulting string to normalization form NFC” — unchanged in 4.0, still optional."
  (cl-xml-vocabularies/unicode:normalize
   (if (and (plusp (length string))
            (composing-character-p (char-code (char string 0)) db))
       (concatenate 'string " " string)
       string)
   :nfc db))

(defun normalize (string form &optional (db (current-unicode)))
  "STRING in normalization FORM (:nfc, :nfd, :nfkc, :nfkd or
   :fully-normalized) under DB's Unicode version: the four UAX #15 forms are
   the library's NORMALIZE; :fully-normalized is F&O's, NFC after
   FULLY-NORMALIZE's leading space. A string wholly below U+00A0 is its own
   normal form in all five (no composing character is below it) and is
   returned as it is. FULLY-NORMALIZED was refused (FOCH0003) until
   2026-10-29; it was the library's until internal record of 2026-12-12."
  (if (eq form :fully-normalized)
      (if (every (lambda (ch) (< (char-code ch) #xA0)) string)
          string
          (fully-normalize string db))
      (cl-xml-vocabularies/unicode:normalize string form db)))
