;;;; extract.lisp — walk the source tree, extract spec↔code edges.
;;;;
;;;; Patterns recognised in source comments and docstrings:
;;;;
;;;;   §N(.N)*                  → :spec-section
;;;;                              W3C spec section reference
;;;;                              ("§17.3" / "§17.4.1.7" / "§3.1.3")
;;;;
;;;;   <doc>.md §N(.N)*         → :doc-section
;;;;                              PROJECT-document section reference
;;;;                              ("docs/xspec-harness-spec.md §4.2")
;;;;                              — the same § token, but the prose
;;;;                              beside it names a markdown document
;;;;                              rather than a specification. A document
;;;;                              that is ALSO in *DECLARED-DOCUMENTS*
;;;;                              (the three derived project documents)
;;;;                              stays a :spec-section, because the
;;;;                              corpus can resolve it.
;;;;
;;;;   @grammar/<topic>         → :grammar-anchor
;;;;                              Cross-file grammar-production anchor
;;;;                              ("@grammar/SubSelect-at-group-top")
;;;;
;;;;   W3C <test-id>            → :test-id
;;;;                              W3C DAWG / RDF-tests test identifier
;;;;                              ("W3C bev-6" / "W3C subset-02")
;;;;
;;;; For each match, the extractor records:
;;;;   :spec-id    — the matched text (canonicalised). For :doc-section
;;;;                 this is QUALIFIED by the document —
;;;;                 "docs/xspec-harness-spec.md §4.2" — because a bare
;;;;                 "§4.2" is not an identifier there: several project
;;;;                 documents have one, and so does every specification.
;;;;   :kind       — one of :spec-section :doc-section :grammar-anchor
;;;;                 :test-id
;;;;   :file       — relative path from project root
;;;;   :line       — 1-based line number
;;;;   :function   — name of the enclosing defun/defmethod/defmacro,
;;;;                 or NIL if the match is in a top-level comment
;;;;   :declared-spec — the spec key NAMED in the prose before the
;;;;                 citation ("XSLT 2.0 §20.2.6"), or NIL. Beats the
;;;;                 file's directory mapping, which is a guess. Read
;;;;                 across ONE line break, because the name is often on
;;;;                 the line above — see DECLARED-SPEC-ACROSS-LINES.
;;;;   :document   — for :doc-section, the markdown document named in the
;;;;                 prose, as written ("docs/xspec-harness-spec.md").
;;;;   :section    — for :doc-section, the bare section token ("§4.2"),
;;;;                 kept separately because :spec-id is qualified.
;;;;   :package    — the file's reading package, from its `in-package`.
;;;;                 Without it :function is a LOCAL name and a consumer
;;;;                 cannot look the symbol up; see
;;;;                 EDGE-QUALIFIED-FUNCTION.
;;;;
;;;; Function detection is a heuristic: track the most recent
;;;; `(defun NAME` / `(defmethod NAME` / `(defmacro NAME` / `(defgeneric
;;;; NAME` line seen, and attribute subsequent matches to it. Doesn't
;;;; handle nested defuns inside macros perfectly — good enough for
;;;; navigation queries which is the use case.

(in-package #:cl-xml-vocabularies/spec-cohesion)

;;; ===================================================================
;;; Edge constructors + accessors
;;; ===================================================================

(defun make-edge (&key spec-id kind file line function package declared-spec
                       document section role title slug revision)
  "One citation edge as a plist — see the file header for every key; DOCUMENT and SECTION are set only for :doc-section edges; ROLE, TITLE and REVISION only for :spec-fragment edges (the XLink-shaped citation, see FIND-FRAGMENT-REFS; REVISION is the KEY@REV a citation names, NIL for the current revision); SLUG is the author's name for what THIS use is for (see SLUG-AT), and is what the locator addresses instead of an ordinal; a :spec-fragment edge carries one too since internal record of 2026-11-01. :REVISION is in the plist only when set, so an edge without one is the plist it always was."
  (append (list :spec-id spec-id :kind kind :file file :line line
                :function function :package package :declared-spec declared-spec
                :document document :section section :role role :title title
                :slug slug)
          (and revision (list :revision revision))))

(defun edge-spec-id  (e)
  "The :spec-id of edge E — see MAKE-EDGE and the file header."
  (getf e :spec-id))
(defun edge-kind     (e)
  "The :kind of edge E — see MAKE-EDGE and the file header."
  (getf e :kind))
(defun edge-file     (e)
  "The :file of edge E — see MAKE-EDGE and the file header."
  (getf e :file))
(defun edge-line     (e)
  "The :line of edge E — see MAKE-EDGE and the file header."
  (getf e :line))
(defun edge-function (e)
  "The :function of edge E — see MAKE-EDGE and the file header."
  (getf e :function))
(defun edge-package  (e)
  "The :package of edge E — see MAKE-EDGE and the file header."
  (getf e :package))
(defun edge-declared-spec (e)
  "The :declared-spec of edge E — see MAKE-EDGE and the file header."
  (getf e :declared-spec))
(defun edge-document (e)
  "The :document of edge E — see MAKE-EDGE and the file header."
  (getf e :document))
(defun edge-section  (e)
  "The :section of edge E — see MAKE-EDGE and the file header."
  (getf e :section))

(defun edge-role (e)
  "A :spec-fragment edge's XLink role — confirms, sharpens, gap, artefact, implements, or cites (the default)."
  (getf e :role))

(defun edge-title (e)
  "A :spec-fragment edge's title — the phrase the citing site quotes from the target, or NIL."
  (getf e :title))

(defun edge-revision (e)
  "The revision a :spec-fragment edge names after its key — `2026-09-15'
   in spec:fn-40@2026-09-15#… (a draft's own date, or 8 or more hex digits
   of its retrieval SHA-256; specs/drafts/register.xml) — or NIL: a citation
   naming no revision cites the current one. internal record of 2026-10-31."
  (getf e :revision))

(defun edge-slug (e)
  "The author's name for what this citation site is FOR, or NIL.

   NIL is the ordinary case and always will be: a slug is only needed
   where one function cites one section more than once, which was 429
   of 2784 citations when slugs were introduced. Everywhere else
   (file, function, section) already identifies the site and a name
   would be ceremony."
  (getf e :slug))

(defun edge-qualified-function (e)
  "EDGE-FUNCTION as a name you can actually look a symbol up with, or NIL.

   Added 2026-08-30. :FUNCTION alone is a LOCAL name — measured over the
   1532 edges then in the index, 1311 were bare (`filter-passes-p`) and
   187 had no function at all. The remaining 34 look qualified but are
   qualified with a PACKAGE-LOCAL NICKNAME (`xarray:|subarray|`), and this
   project's convention is explicit that a prefix like that resolves via
   the FILE's `in-package` and never via a symbol's home package. So a
   consumer holding only :FUNCTION cannot resolve 1345 of 1532 names
   without going back to the source file — which is the indirection this
   removes.

   A name that ALREADY carries a prefix is left alone rather than
   double-qualified: `xarray:|subarray|` is resolvable once you know the
   reading package, and `pkg::xarray:|subarray|` would be resolvable as
   nothing. EDGE-PACKAGE is what makes that resolution possible, so it is
   recorded either way."
  (let ((fn (edge-function e))
        (pkg (edge-package e)))
    (cond ((null fn) nil)
          ((find #\: fn) fn)            ; already prefixed — see above
          ((null pkg) fn)                ; no in-package seen; say so by omission
          (t (concatenate 'string pkg "::" fn)))))

;;; ===================================================================
;;; Pattern matchers
;;; ===================================================================
;;;
;;; Each `find-*-in-line` returns a list of (start end matched-text)
;;; tuples for each occurrence in the line. They scan for the
;;; canonicalised pattern and emit canonical spec-ids — so multiple
;;; surface forms (§17.3 / §17.3, / "§17.3") all map to "§17.3".

(defparameter +section-mark+ (code-char #x00A7)
  "U+00A7 SECTION SIGN — the canonical marker for spec-section refs.")

(defparameter +slug-mark+ #\@
  "The character that introduces a SLUG after a citation — the author's
   name for what THIS use of the cited rule is for:

       ;; XSLT 3.0 §5.4.2 @empty-sequence-guard — prose continues

   CHOSEN BY MEASUREMENT, not taste. `[' was the obvious delimiter and
   is already taken: over src/, 3064 lines carry a section sign and 29
   of them follow it with a bracket — XML grammar production numbers,
   `§2.3 [4]/[4a]', transcribed verbatim from the REC. Parsing those as
   slugs would have silently mis-read a real citation convention. `{'
   occurs twice after a section sign; `@' occurs ZERO times, which is
   why it is this character and not a nicer-looking one.

   The slug's charset is +SLUG-CHARSET+: lowercase, digits and hyphen,
   deliberately narrow because a slug becomes a path segment in a
   locator fragment (`#function/slug') and anything needing
   percent-encoding would make the reference harder to read for no
   gain.")

(defparameter +slug-charset+ "abcdefghijklmnopqrstuvwxyz0123456789-"
  "The characters a slug may contain. SLUG-AT stops at the first
   character outside this set, so `@guard, and then more prose' yields
   the slug `guard' and leaves the prose alone.")

(defun slug-at (line position)
  "The slug written immediately after POSITION in LINE, or NIL.

   POSITION is where a citation reference ENDED — where
   FIND-SECTION-REFS or FIND-FRAGMENT-REFS stopped scanning. One
   optional space, then +SLUG-MARK+, then a run of +SLUG-CHARSET+.
   Anything else is ordinary prose and answers NIL, so an `@' used as
   English (`see @ the end') cannot become a slug: it would have to sit
   immediately after a citation AND be followed by slug characters.

   Returns (values SLUG END), END being where the slug finished so a
   caller can resume; END is POSITION when there is no slug."
  (let ((n (length line))
        (i position))
    ;; A POSSESSIVE BELONGS TO THE CITATION, so the mark may follow it:
    ;; `§13.1's @value-space rule'. Measured 2026-09-22 while draining
    ;; the queue — of the 90 sites where a slug had nowhere to go, 85
    ;; were this one construction, and every one of them would
    ;; otherwise have to be REWRITTEN rather than annotated. Many span
    ;; two lines (`§5.3.5's first' / `arm …'), so rewriting means
    ;; restructuring hand-written prose 85 times to say what it
    ;; already says.
    ;;
    ;; It is `'s' and nothing else: a lone apostrophe is a CLOSING
    ;; QUOTE in this codebase's prose (`XPath 4.0 §4.11.1'), and
    ;; skipping that would read the words after a quoted citation as
    ;; its slug.
    (when (and (< (1+ i) n)
               (char= (char line i) #\')
               (char-equal (char line (1+ i)) #\s))
      (incf i 2))
    (when (and (< i n) (char= (char line i) #\Space)) (incf i))
    (if (and (< i n) (char= (char line i) +slug-mark+))
        (let* ((start (1+ i))
               (j start))
          (loop while (and (< j n) (find (char line j) +slug-charset+))
                do (incf j))
          (if (> j start)
              (values (subseq line start j) j)
              (values nil position)))
        (values nil position))))

(defun %tightly-quoted-p (line start end)
  "Is LINE[START,END) — one §-reference — enclosed by a quote pair that hugs
   it: `§17.3' `§17.3` \"§17.3\"? That is a MENTION of the token, not a
   citation by it (the use–mention distinction quotation marks exist for).

   Only the TIGHT form is a mention. Measured 2026-10-04 over the 3,882
   section references the walk sees (narrative citation-extraction-2026-10):
   the tight rule drops 0 attributed citations; a phrase-level rule — the
   reference anywhere inside a quoted span — drops 207, because a Lisp \"…\"
   is a docstring or an error message (\"… (XSLT 3.0 §19.8.10)\"), and a
   backtick-only phrase rule still drops 2."
  (let ((before (and (> start 0) (char line (1- start))))
        (after (and (< end (length line)) (char line end))))
    (or (and (eql before #\`) (member after '(#\' #\`)))
        (and (eql before #\") (eql after #\")))))

(defun %section-number-end (line num-start)
  "The end of the section number in LINE starting at NUM-START: N(.N)*,
   then a `bis'/`ter' suffix and the digits after it, trailing dots
   trimmed (`§17.3.'). NUM-START itself when no number is there. Split out
   of FIND-SECTION-REFS on 2026-10-04, when the tight-quote clause took it
   into the cc band."
  (let ((n (length line))
        (j num-start))
    (flet ((scan-digits ()
             (loop while (and (< j n)
                              (or (digit-char-p (char line j))
                                  (char= (char line j) #\.)))
                   do (incf j))))
      (scan-digits)
      ;; …then `bis'/`ter', and the digits that may follow it.
      (let ((suffix (find-if (lambda (s)
                               (and (<= (+ j (length s)) n)
                                    (string-equal s line :start2 j
                                                    :end2 (+ j (length s)))))
                             '("bis" "ter"))))
        ;; …and the suffix must END the word. Without this
        ;; `§3bistro' would read as `§3bis' with `tro' left
        ;; over — the same swallowing the letter restriction
        ;; above is there to prevent, one character in.
        (when (and suffix (> j num-start)
                   (let ((after (+ j (length suffix))))
                     (or (>= after n) (not (alpha-char-p (char line after))))))
          (incf j (length suffix))
          (scan-digits)))
      ;; Trim trailing dots (e.g. "§17.3.")
      (loop while (and (> j num-start)
                       (char= (char line (1- j)) #\.))
            do (decf j))
      j)))

(defun find-section-refs (line)
  "Locate §N(.N)* occurrences in LINE, the number optionally carrying a
   `bis'/`ter' suffix. Returns list of (start end text).

   BIS IS PART OF THE NUMBER, and reading it as prose was a defect
   measured 2026-09-22: the scan stopped at the first non-digit, so
   every `§14bis.4' was recorded as a citation of `§14' with `bis.4'
   left behind as ordinary text. Eleven distinct sections — §14bis
   through §14bis.10 — collapsed into ONE, and the graph asserted 21
   references to a §14 the prose never cites. A wrong section reads
   exactly like a right one, which is why this was invisible.

   `bis' and `ter' name an INSERTED section, the drafting convention
   that lets §14bis sit between §14 and §15 without renumbering what
   follows — so it is a section number, and only these two spellings
   are admitted rather than any letters, which would swallow the
   following word."
  (let ((results nil)
        (i 0)
        (n (length line)))
    (loop while (< i n) do
      (cond
        ((char= (char line i) +section-mark+)
         (let ((start i)
               (j (1+ i)))
           ;; Skip optional space after §
           (when (and (< j n) (char= (char line j) #\Space))
             (incf j))
           ;; Match N(.N)*, a bis/ter suffix, trailing dots trimmed
           (let ((num-start j))
             (setf j (%section-number-end line num-start))
             (cond
               ;; a reference its quote marks hug is a MENTION: skipped, but
               ;; scanned past (%TIGHTLY-QUOTED-P)
               ((and (> j num-start) (%tightly-quoted-p line start j))
                (setf i j))
               ((> j num-start)
                (push (list start j
                            (concatenate 'string
                                         (string +section-mark+)
                                         (subseq line num-start j)))
                      results)
                (setf i j))
               (t (incf i))))))
        (t (incf i))))
    (nreverse results)))

(defun find-appendix-refs (line)
  "Locate §X.N(.N)* occurrences in LINE — an APPENDIX number: one capital
   letter, then at least one .N (`§H.1', `§A.3.4.2'). Returns (start end
   text) as FIND-SECTION-REFS does, a tightly quoted one skipped as there.

   Not part of FIND-SECTION-REFS, whose readers (the declaration-spent
   rule, citation documents, the docrecord grammar) count numbers only: a
   letter after the section sign is an appendix only where a SPEC is named
   for it, which SECTION-CITATION-REFS decides. Measured 2026-11-10
   (internal record of 2026-11-10): `§H.1' after XPath 4.0's name gave no edge at all, so a
   moving draft's appendix citation was outside every check. (Every
   appendix number in this file's prose is quoted tight, a MENTION: src/ is
   scanned.)"
  (let ((results nil)
        (n (length line)))
    (loop for start = (position +section-mark+ line) then (position +section-mark+ line :start (1+ start))
          while start
          do (let* ((j (if (and (< (1+ start) n) (char= (char line (1+ start)) #\Space))
                           (+ start 2)
                           (1+ start)))
                    (end (and (< (+ j 2) n)
                              (char<= #\A (char line j) #\Z)
                              (char= (char line (1+ j)) #\.)
                              (digit-char-p (char line (+ j 2)))
                              (%section-number-end line (1+ j)))))
               (when (and end (not (%tightly-quoted-p line start end)))
                 (push (list start end (concatenate 'string (string +section-mark+)
                                                    (subseq line j end)))
                       results))))
    (nreverse results)))

(defparameter +fragment-roles+
  '("confirms" "sharpens" "gap" "artefact" "implements" "cites")
  "The roles an XLink-shaped citation may carry. The first four are the
   return-leg kinds of the spec-driven-repair loop (what building
   against a sentence found out about it); IMPLEMENTS says the citing
   code is the rule's implementation; CITES is the default and claims
   nothing beyond the reference.")

(defun %fragment-role-at (line p)
  "The role in parentheses at LINE's position P (after spaces), when it
   is one of +FRAGMENT-ROLES+. Returns (values ROLE POSITION-AFTER), or
   (values NIL P) when there is none."
  (let ((q (position #\Space line :start p :test-not #'char=)))
    (if (and q (char= (char line q) #\())
        (let ((close (position #\) line :start q)))
          (if close
              (let ((r (string-downcase (subseq line (1+ q) close))))
                (if (member r +fragment-roles+ :test #'string=)
                    (values r (1+ close))
                    (values nil p)))
              (values nil p)))
        (values nil p))))

(defun %fragment-title-at (line p)
  "The curly-quoted title at LINE's position P (after spaces), with the
   docstring's escapes removed — a source LINE carries them, the title
   is the phrase. Returns (values TITLE POSITION-AFTER), or (values NIL P)."
  (let ((q (position #\Space line :start p :test-not #'char=)))
    (if (and q (char= (char line q) (code-char #x201C)))
        (let ((close (position (code-char #x201D) line :start q)))
          (if close
              (values (remove #\\ (subseq line (1+ q) close)) (1+ close))
              (values nil p)))
        (values nil p))))

(defun find-fragment-refs (line)
  "Locate XLink-shaped citations in LINE: the `spec:` URI scheme, then
   the document KEY, `#' and the FRAGMENT id, optionally followed by a
   role in parentheses and a title in curly quotes — for the XSLT 3.0
   error XTSE0265 that is key xslt-30, fragment err-XTSE0265, role
   confirms, and the sentence as the title. (Not written out here in
   full: this docstring is scanned too, and an example would be a
   citation of its own.)
   The key may name a REVISION of a moving document after an `@' — a
   draft's own date or 8+ hex digits of its retrieval SHA-256, as
   specs/drafts/register.xml names it — and the citation is then of THAT
   revision (internal record of 2026-10-31; before it, the `@' made the line no citation).
   A SLUG may follow, as after a section citation (SLUG-AT; internal record of 2026-11-01).
   Returns a list of plists (:start :end :key :fragment :revision :role
   :title :slug): KEY as the citation guards' keyword (:xslt-30), REVISION the
   text after `@' or NIL (\"\" for an `@' with nothing after it, which the
   checks refuse rather than this dropping it), ROLE one of
   +FRAGMENT-ROLES+ (\"cites\" when absent), TITLE the quoted phrase or
   NIL. Line-based like FIND-SECTION-REFS, so a title must sit on the
   locator's line; the curly quotes are what let a title contain the
   straight quotes a docstring escapes. David, 2026-09-04: an XPointer
   embedded in a function's documentation is the obvious citation, and
   an XLink carries the context a reader may explore when the need
   arises — the role and the title are that context."
  (let ((out nil) (n (length line)) (start 0))
    (loop
      (let ((at (search "spec:" line :start2 start)))
        (unless at (return (nreverse out)))
        (let* ((j (+ at 5))
               (k (or (position-if-not (lambda (c) (or (alphanumericp c) (char= c #\-))) line :start j) n))
               ;; KEY@REV (internal record of 2026-10-31): the revision is read up to the `#',
               ;; and an EMPTY one is kept as "" so the checks refuse it —
               ;; until 2026-10-31 any `@' here dropped the citation unseen
               (r (and (< k n) (char= (char line k) #\@)
                       (or (position-if-not (lambda (c) (or (alphanumericp c) (char= c #\-))) line :start (1+ k)) n)))
               (h (or r k))
               (f (1+ h))
               (g (if (and (> k j) (< h n) (char= (char line h) #\#))
                      (or (position-if-not (lambda (c) (or (alphanumericp c) (find c "_.:-"))) line :start f) n)
                      f)))
          ;; a trailing dot or colon is the sentence's, not the fragment's
          ;; (`#ID:' then a quotation cites ID; internal record of 2026-12-08, decision of 2026-12-06).
          ;; No tracked anchor ends in either; a colon inside or at the
          ;; start of one (RELAX NG's `:pattern') is kept
          (loop while (and (> g f) (find (char line (1- g)) ".:")) do (decf g))
          (cond
            ((> g f)
             (multiple-value-bind (role p) (%fragment-role-at line g)
               (multiple-value-bind (title p2) (%fragment-title-at line p)
                 ;; a SLUG after the title, as after a section citation
                 ;; (SLUG-AT): internal record of 2026-11-01 re-cites § citations by anchor,
                 ;; and their slugs come with them
                 (multiple-value-bind (slug p3) (slug-at line p2)
                   (push (list :start at :end p3
                               :key (intern (string-upcase (subseq line j k)) :keyword)
                               :fragment (subseq line f g)
                               :revision (and r (subseq line (1+ k) r))
                               :role (or role "cites") :title title :slug slug)
                         out)
                   (setf start p3)))))
            (t (setf start (max (1+ at) k)))))))))

(defun find-grammar-anchors (line)
  "Locate @grammar/<topic> occurrences. Topic is [A-Za-z][\\w-]*."
  (let ((results nil)
        (i 0)
        (n (length line))
        (prefix "@grammar/"))
    (loop while (<= (+ i (length prefix)) n) do
      (cond
        ((string= line prefix :start1 i :end1 (+ i (length prefix)))
         (let* ((start i)
                (j (+ i (length prefix))))
           (when (and (< j n) (alpha-char-p (char line j)))
             (incf j)
             (loop while (and (< j n)
                              (or (alphanumericp (char line j))
                                  (char= (char line j) #\-)
                                  (char= (char line j) #\_)))
                   do (incf j))
             (push (list start j (subseq line start j)) results)
             (setf i j))
           (when (= i start) (incf i))))
        (t (incf i))))
    (nreverse results)))

(defun likely-test-id-p (id)
  "Heuristic: W3C test IDs always contain at least one digit OR
   at least one hyphen. Pure-alpha names like 'XQuery' / 'DAWG' /
   'Recommendation' that appear after `W3C ` in prose are
   organisation / spec / general references, not test IDs."
  (and (plusp (length id))
       ;; the CONCEPT, not an id: `W3C test-id' / `W3C test-ID' in prose
       ;; about test ids (dropped-kinds census, 2026-10-04)
       (not (string-equal id "test-id"))
       ;; (an id ending in `-' at a line's end was CUT by a wrap; it is not
       ;; refused here — `rdfms-difference-between-ID-and-' / `about' is a
       ;; real W3C test — but completed by EXTRACT-FROM-FILE from the next
       ;; line: measured 2026-10-04, refusing it dropped that citation)
       (or (find-if #'digit-char-p id)
           (find #\- id))))

(defun find-test-id-refs (line)
  "Locate `W3C <test-id>` patterns. Test-id is a hyphen / underscore
   / digit identifier with at least one digit or hyphen (filters
   out prose like `W3C DAWG` / `W3C XQuery` — those are spec or
   organisation references, not test identifiers)."
  (let ((results nil)
        (i 0)
        (n (length line))
        (prefix "W3C "))
    (loop while (<= (+ i (length prefix)) n) do
      (cond
        ((and (string= line prefix :start1 i :end1 (+ i (length prefix)))
              (or (zerop i)
                  (not (alphanumericp (char line (1- i))))))
         (let* ((start i)
                (j (+ i (length prefix))))
           (when (and (< j n)
                      (or (alphanumericp (char line j))
                          (char= (char line j) #\-)
                          (char= (char line j) #\_)))
             (loop while (and (< j n)
                              (or (alphanumericp (char line j))
                                  (char= (char line j) #\-)
                                  (char= (char line j) #\_)))
                   do (incf j))
             (let ((id (subseq line (+ i (length prefix)) j)))
               (when (likely-test-id-p id)
                 (push (list start j (concatenate 'string "W3C " id))
                       results))
               (setf i j)))
           (when (= i start) (incf i))))
        (t (incf i))))
    (nreverse results)))

;;; ===================================================================
;;; Function-of-line detection
;;; ===================================================================

(defparameter +defun-forms+
  '("defun" "defmethod" "defmacro" "defgeneric" "defstruct" "defclass"
    "defvar" "defparameter" "defconstant")
  "Forms recognised as introducing a new named definition.")

(defun defun-line-function-name (line)
  "If LINE begins (at column 0, possibly after whitespace) with
   `(<defun-form> NAME ...`, return NAME as a string. Else NIL.

   THE NAME MAY BE THE LAST THING ON THE LINE, and until 2026-09-21
   that case was missed: the terminator search returned NIL, the
   `(when (and name-end ...))' guard rejected the line, and the
   definition was never seen. `(defun f (x)' was found because the
   lambda list's `(' terminated the name; `(defstruct iri-parts' and
   `(defparameter +b2-eq+' were not, because nothing followed.

   IT IS NOT A MISSING DEFINITION, IT IS A MIS-ATTRIBUTED ONE. The
   walker keeps the last name it saw, so every citation inside an
   undetected definition was recorded against the PRECEDING one —
   measured in src/rdf/turtle.lisp, where the `RFC 3986 §5.3' in
   `iri-parts`'s own docstring was filed under `tp-resolve-iri', the
   defun above it. 390 definitions in src/ end their name at
   end-of-line (273 defparameter, 68 defstruct, 30 defvar, 14
   defmethod, 2 defgeneric, 2 defclass, 1 defun), so this is the
   identity half of the locator being wrong at scale — exactly what
   keying locators on (file, function, section) was meant to fix."
  (let ((trimmed (string-left-trim '(#\Space #\Tab) line)))
    (when (and (plusp (length trimmed))
               (char= (char trimmed 0) #\())
      (let* ((after-paren (subseq trimmed 1))
             (sp (position #\Space after-paren)))
        (when sp
          (let ((form (subseq after-paren 0 sp)))
            (when (member form +defun-forms+ :test #'string-equal)
              (let* ((rest (string-right-trim
                             '(#\Space #\Tab #\Return #\Newline)
                             (string-left-trim '(#\Space #\Tab)
                                               (subseq after-paren sp))))
                     ;; `(defstruct (NAME (:constructor ...)) ...)' —
                     ;; the OPTIONS form, where the name is the head of
                     ;; a nested list rather than a bare symbol. Six of
                     ;; them in src/, and they were invisible for the
                     ;; same reason as the end-of-line case: the name
                     ;; scan stopped at offset 0 on the `('. Found by
                     ;; the CORPUS arm of the guard, not by the unit
                     ;; cells — the cells state the rule, and real code
                     ;; keeps a shape the rule did not imagine.
                     (rest (if (and (plusp (length rest))
                                    (char= (char rest 0) #\())
                               (subseq rest 1)
                               rest))
                     ;; END OF LINE IS A TERMINATOR, like a space or a
                     ;; paren. Falling back to (LENGTH REST) is the
                     ;; whole fix; the guard below still rejects a
                     ;; form with no name at all, where REST is empty
                     ;; and the fallback is 0.
                     (name-end (or (position-if (lambda (c)
                                                  (or (char= c #\Space)
                                                      (char= c #\Tab)
                                                      (char= c #\()
                                                      (char= c #\))))
                                                rest)
                                   (length rest))))
                (when (plusp name-end)
                  (subseq rest 0 name-end))))))))))

;;; ===================================================================
;;; File walker
;;; ===================================================================

(defun in-package-line-package (line)
  "The package named by a top-level `(in-package #:FOO)` on LINE, or NIL.

   The scanner already reads every line to find the enclosing defun; the
   file's reading package was sitting in the same stream and was simply
   not recorded. Accepts the three spellings this tree uses:
   `#:foo`, `:foo` and `\"FOO\"`."
  (let* ((trimmed (string-left-trim " \t" line)))
    (when (and (> (length trimmed) 12)
               (string-equal "(in-package" (subseq trimmed 0 11)))
      (let* ((rest (string-left-trim " \t" (subseq trimmed 11)))
             (rest (string-left-trim "#:\"" rest))
             (end (position-if (lambda (c) (member c '(#\) #\Space #\Tab #\"))) rest)))
        (when (and end (plusp end))
          (string-upcase (subseq rest 0 end)))))))


;;; ===================================================================
;;; The declared document — what the citation says about itself
;;; ===================================================================
;;;
;;; A citation's spec was inferred from its FILE's directory, one spec per
;;; directory. Measured 2026-08-30 over 1473 section citations: 468 NAME
;;; their document in the prose right before the section sign, and 191 of
;;; those name a document the directory map does not. `src/types/` is
;;; mapped to XPath 3.1 and cites "F&O §18.1.2.3"; `character-map.lisp`
;;; sits under src/xslt/ and says "XSLT 2.0 §20.2.6". The information was
;;; always there, written by the person who knew, and thrown away.
;;;
;;; SO: the declaration wins, and the directory map is the fallback for
;;; the 1005 citations that declare nothing.
;;;
;;; ENUMERATED FROM THE DATA, not from memory — every surface form below
;;; was counted in the source before being written down, which is how the
;;; two-word forms (`XSD 1.1 Part 2`, `XPath 2.0 F&O`) were found at all.
;;;
;;; ORDER IS LOAD-BEARING: longest match first. `F&O 3.0` occurs 8 times
;;; and must not be eaten by `F&O`, which defaults to 3.1.
;;;
;;; BARE FORMS resolve to the edition this engine implements, the same
;;; default *SPEC-META* already encodes. That is a choice, not a reading:
;;; a citation saying only "F&O" does not say which edition, and 3.1 is
;;; the one the rest of the file would have been checked against.

(defparameter *declared-documents*
  '(;; Added 2026-08-30 with the documents. Each earns its place by the
    ;; rule in the docstring below — naming something the DIRECTORY map
    ;; does not. src/xinclude/ routes to XInclude and cites the XPointer
    ;; Framework; src/xpointer/ routes to the Framework and cites XML
    ;; Names. Both were resolving to the file's own spec before this,
    ;; which is a confident wrong deep-link rather than a missing one:
    ;; XInclude §3.2 is "xi:fallback Element" and the Framework's §3 is
    ;; "Language and Processing", so both looked plausible.
    ;; A PROJECT document, and the form is its FILENAME because that is
    ;; how the tree cites it: `docs/typing-rung-scope.md §29`. It earns a
    ;; row for the ordinary reason — a citation to it was being attributed
    ;; to whatever the citing file's directory maps to, which for
    ;; src/eval/ meant XPath 3.1 and a §29 that specification does not
    ;; have. Cited from ten files, so this is a DECLARED form rather than
    ;; a per-file map entry.
    ("typing-rung-scope.md" . :typing-rung-scope)
    ("static-typing-scope.md" . :static-typing-scope)
    ;; The third derived project document, and until 2026-09-03 the only
    ;; one with NO surface form: it was reached by a per-FILE map
    ;; (mutation.lisp, piece.lisp) and nothing else. So
    ;; `docs/scaffold-mutation-spec.md §5` in src/dom/package.lisp fell
    ;; through to the directory and rendered as XML 1.0 §5 Conformance.
    ;; With the row it resolves to the derived table like its siblings —
    ;; and it is what keeps a citation to a DERIVED document a
    ;; :spec-section rather than a :doc-section: the surface form starts
    ;; five characters after the `docs/` path token and nearest wins.
    ("scaffold-mutation-spec.md" . :scaffold-mutation)
    ("XPointer Framework" . :xpointer-framework)
    ("XPointer element()" . :xpointer-element)
    ("XPointer xmlns()"   . :xpointer-xmlns)
    ;; The document's own title, alongside the "XML Names" short form
    ;; already below. Before Namespaces in XML §3, the longer spelling
    ;; matched nothing and fell through to the directory.
    ("Namespaces in XML" . :xml-names)
    ("XInclude 1.0"      . :xinclude-10)
    ;; The 2016 Note (untracked): fragid and media-type parse, 2026-10-01
    ("XInclude 1.1"      . :xinclude-11)
    ("XLink 1.1"         . :xlink-11)
    ;; XForms (2026-10-15, XForms Q2): the XPath 1.0 compatibility pins cite
    ;; the XForms 1.1 Function Library by section (§7.7.1 avg(), …), and the
    ;; test directory routes to no specification. Both documents are tracked
    ;; (specs/xforms-rec11.xml, specs/xforms-20.xml) but have no section
    ;; table here, so a citation of either ABSTAINS rather than borrowing
    ;; XPath's §7.
    ("XForms 1.1"        . :xforms-11)
    ("XForms 2.0"        . :xforms-20)
    ;; XSD 1.1 Part 1 (Structures) is UNTRACKED, so it ABSTAINS — and
    ;; the row must exist: without it "XSD 1.1 Part 1 §3.9.6.3"
    ;; matched the bare "XSD 1.1" row below, which is Part 2
    ;; (Datatypes), and named a section that document does not have
    ;; (the emptiable-groups arc, 2026-09-03, cites §3.9.4.3 and
    ;; §3.9.6.3 of Part 1 from instance-validator.lisp).
    ("XSD 1.1 Part 1"  . :xsd-11-1)
    ("XSD 1.1 Part 2"  . :xsd-11)
    ("XPath 2.0 F&O"   . :fn-20)
    ;; Namespaces in XML 1.1 (internal record of 2026-11-11, decision of 2026-11-11), in XQuery 3.1's
    ;; spelling: it ties "XML Names" on position and wins as the longer.
    ;; The document's own title has a row since internal record of 2026-11-14 (decision of 2026-11-12):
    ;; it CONTAINS "XML 1.1" and ends where it ends, so it wins over it
    ;; (NEAREST-DECLARED-DOCUMENT). Before, nearest-by-start gave the
    ;; inner "XML 1.1", and the thirteen such citations internal record of 2026-11-11 found
    ;; read as XML 1.1's Conformance section until re-cited as below.
    ("Namespaces in XML 1.1" . :xml-names-11)
    ("XML Names 1.1"   . :xml-names-11)
    ("XML Names"       . :xml-names)
    ;; THE 4.0 GENERATION, added 2026-09-20. These earn their rows the
    ;; ordinary way — naming something the directory map does not — but
    ;; they are the first entries here for documents that MOVE, and the
    ;; distinction matters at the call site rather than in this table:
    ;; a citation to a REC needs a section, a citation to a draft needs
    ;; a section AND the revision it was read at. See
    ;; CITED-DRAFT-REVISIONS in tools/citation-target-check.lisp.
    ;;
    ;; Longer forms must precede shorter ones that prefix them, because
    ;; ties on position go to the longer match and a MISS falls back to
    ;; the directory. "XPath 4.0" and "XPath 3.1" do not prefix each
    ;; other, so the two generations are independent here.
    ("XPath 4.0"        . :xpath-40)
    ("XQuery 4.0"       . :xquery-40)
    ("XSLT 4.0"         . :xslt-40)
    ("XSLT Streaming 4.0" . :xslt-streaming-40)
    ("F&O 4.0"          . :fn-40)
    ("Serialization 4.0" . :ser-40)
    ("XDM 4.0"          . :xdm-40)
    ("XDM 3.1"         . :xdm-31)
    ;; XQuery Update Facility, cited once by src/dom/mutation.lisp for
    ;; the text-merging rule at insertion seams. Untracked, so it
    ;; ABSTAINS — which is exactly the point: without this row the
    ;; citation fell through to the file's own document and named a
    ;; §2.4.4 that document does not have.
    ;; XQUF 3.0, the Note (internal record of 2026-12-01): the code writes "XQUF 3.0 §8.2.3"
    ;; about 200 times, and with "XQUF" alone here every one was read
    ;; against XQUF 1.0 — 248 numbers 1.0 lacks, and 58 that it has with
    ;; another title (3.0's §5.1 read as 1.0's Minimal Conformance) once
    ;; 1.0 was fetched. The longer name first, as for RELAX NG below.
    ("XQUF 3.0"        . :xquf-30)
    ("XQUF"            . :xquf)
    ("RFC 3986"        . :rfc-3986)
    ;; RELAX NG (2026-09-30). The longer names FIRST: "RELAX NG" is a
    ;; prefix of all three, and a citation of the Compact Syntax must not
    ;; resolve to the main specification's §4 because it matched first.
    ("RELAX NG Compact Syntax"    . :relaxng-compact)
    ("RELAX NG DTD Compatibility" . :relaxng-dtd-compat)
    ("RELAX NG XSD Datatypes"     . :relaxng-xsd)
    ("RELAX NG"                   . :relaxng)
    ("XSLT 3.0"        . :xslt-30)
    ("XSLT 2.0"        . :xslt-20)
    ;; 2026-10-02 (citation-repair, declared): "XSLT 1.0 §5.6" in
    ;; instructions.lisp read as XSLT 3.0 §5.6 (Value Templates) by
    ;; inheritance, because 1.0 was not a name. No tracked document.
    ("XSLT 1.0"        . :xslt-10)
    ;; and two more the same hand repair met: XQ.E17 amends XQuery 1.0
    ;; §3.8.3 (order by); fn/context.lisp cites RFC 7303 §5 (XML media
    ;; types). No tracked document for either.
    ("XQuery 1.0"      . :xquery-10)
    ("RFC 7303"        . :rfc-7303)
    ;; the RDF family as src/rdf/ writes it (the same pass): N-Triples and
    ;; RDF Concepts have keys but no section tables; BCP 47 has neither;
    ;; OWL 2 Profiles has both (plans 0948 and 0965). Each is named so a
    ;; citation of it is not read as the directory's spec
    ("N-Triples 1.1"   . :ntriples)
    ("NT 1.1"          . :ntriples)
    ("RDF Concepts 1.1" . :rdf-concepts)
    ("RDF Concepts"    . :rdf-concepts)
    ("OWL 2 Profiles"  . :owl2-profiles)
    ("BCP-47"          . :bcp-47)
    ("BCP 47"          . :bcp-47)
    ;; and two from the `attributed' repair (citations resolving to no
    ;; spec at all): src/collation/ cites the Unicode Collation Algorithm
    ;; as "UTS #10 §7", src/transforms/ the OOXML standard as "ECMA-376"
    ("UTS #10"         . :uts-10)
    ("ECMA-376"        . :ecma-376)
    ;; Serialization 4.0's canonical (the x86-64 Linux machine X40a-5, 2026-10-16): fn/json.lisp
    ;; cites RFC 8785 §3.2.x and ECMA-262 §7.1.12.1, which read as F&O
    ;; 3.1's sections by inheritance until named here. Untracked: ABSTAIN.
    ("RFC 8785"        . :rfc-8785)
    ;; the network stack's RFCs (internal record of 2026-12-17 S9, David #59), the 25 its
    ;; citations.xml indexes hold, as src/net/ writes them: `RFC 9000 §17.2'.
    ;; Untracked here (the stack's copies are in src/net/quic/specs/ and its
    ;; CHECK-CITATIONS resolves each section there): they ABSTAIN on sections.
    ("RFC 4055" . :rfc-4055) ("RFC 5280" . :rfc-5280) ("RFC 5758" . :rfc-5758)
    ("RFC 5869" . :rfc-5869) ("RFC 6066" . :rfc-6066) ("RFC 7301" . :rfc-7301)
    ("RFC 7515" . :rfc-7515) ("RFC 7518" . :rfc-7518) ("RFC 7519" . :rfc-7519)
    ("RFC 7541" . :rfc-7541) ("RFC 8017" . :rfc-8017) ("RFC 8439" . :rfc-8439)
    ("RFC 8446" . :rfc-8446) ("RFC 8448" . :rfc-8448) ("RFC 9000" . :rfc-9000)
    ("RFC 9001" . :rfc-9001) ("RFC 9002" . :rfc-9002) ("RFC 9110" . :rfc-9110)
    ("RFC 9113" . :rfc-9113) ("RFC 9114" . :rfc-9114) ("RFC 9204" . :rfc-9204)
    ("RFC 9218" . :rfc-9218) ("RFC 9221" . :rfc-9221) ("RFC 9525" . :rfc-9525)
    ("RFC 9651" . :rfc-9651)
    ("ECMA-262"        . :ecma-262)
    ("Canonical XML 1.1" . :c14n-11)
    ("XPath 3.1"       . :xpath-31)
    ("XPath 2.0"       . :xpath-20)
    ("XPath 1.0"       . :xpath-10)
    ("XQuery 3.1"      . :xquery-31)
    ("XQuery 3.0"      . :xquery-30)
    ("XPath F&O"       . :fn-31)
    ("F&O 3.1"         . :fn-31)
    ("F&O 3.0"         . :fn-30)
    ("F&O 2.0"         . :fn-20)
    ;; BEFORE "SPARQL 1.1" and "SPARQL", because longest wins and this is
    ;; a DIFFERENT DOCUMENT. src/sparql/ cites `SPARQL Update §3.1.3` for
    ;; DELETE WHERE and `§3.1.2` for WITH; both matched the bare `SPARQL`
    ;; row and were attributed to SPARQL 1.1 QUERY, which has no such
    ;; sections. Update is untracked, so these now ABSTAIN — the honest
    ;; answer, and a named one.
    ("SPARQL Update"    . :sparql-update)
    ;; the same for the Results JSON format (2026-10-03): its §3.2.1 is
    ;; `bindings', and read as SPARQL Query's it named a section that
    ;; document does not have
    ("SPARQL Results JSON" . :sparql-results-json)
    ;; the WHATWG HTML Living Standard (2026-10-15, the x86-64 Linux machine E queue): src/dom/
    ;; cites its §14.2 `Parsing XML documents' for the public identifiers
    ;; whose DTD supplies HTML's named character references; read as the
    ;; directory's XML 1.0 it named a section that document lacks
    ("HTML Standard"   . :html-living)
    ("SPARQL 1.1"      . :sparql-query)
    ("Turtle 1.1"      . :turtle)
    ("RDF 1.1"         . :rdf-concepts)
    ("RDF/XML"         . :rdf-xml)
    ("XSD 1.1"         . :xsd-11)
    ;; XSD 1.0 Part 1 (internal record of 2026-12-01): "XSD 1.0 Part 1 §3.4.2" matched the
    ;; bare "XSD 1.0" row, which is Part 2, and once Part 2 was fetched
    ;; §3.3.2 resolved to its `token' section. Untracked: it abstains.
    ("XSD 1.0 Part 1"  . :xsd-10-1)
    ("XSD 1.0"         . :xsd-10)
    ;; BEFORE "XML 1.0" is not required (they do not overlap as strings)
    ;; but the DISTINCTION is load-bearing: both specifications have a
    ;; §2.11 End-of-Line Handling and they DIFFER there, which is exactly
    ;; what src/eval/spec-rules.lisp cites the pair for. Without this row
    ;; `XML 1.1 §2.11` resolved to XML 1.0's §2.11 — the wrong document's
    ;; section, and worse than not resolving, because the sentence is
    ;; about the two documents disagreeing.
    ("XML 1.1"         . :xml-11)
    ("XML 1.0"         . :xml-10)
    ("XDM"             . :xdm-31)
    ("Part 2"          . :xsd-11)
    ("Serialization"   . :ser-31)
    ("SPARQL"          . :sparql-query)
    ("Turtle"          . :turtle)
    ("F&O"             . :fn-31))
  "Surface form → spec key, LONGEST FIRST. A declared-domain table: the
   spec's own vocabulary as engine data, one row per form actually found
   in the source.

   Bare `XSLT` / `XPath` / `XQuery` / `XML` are deliberately ABSENT. They
   name a family without an edition, and the only file that would say
   `XSLT §5.5.3` is one the directory map already routes to XSLT — so the
   row would add no information while risking a wrong edition. A form
   earns a place here by naming something the directory does not.")

(defparameter +declared-scan-window+ 40
  "How far back from the section sign to look. 40 characters covers every
   form measured; a citation that names its document a sentence earlier is
   not making a claim this scanner can safely read.")

(defun word-boundary-match-p (needle haystack start)
  "True when NEEDLE sits at START in HAYSTACK on WORD BOUNDARIES.

   Substring matching alone is wrong here and the data said so: scanning
   for `ISO` found `comparisons`, and `RDF` found `rdf-compare-table.lisp`.
   A document name must not be a fragment of a longer word."
  (let ((end (+ start (length needle))))
    (and (or (zerop start)
             (not (alphanumericp (char haystack (1- start)))))
         (or (>= end (length haystack))
             (not (alphanumericp (char haystack end)))))))

(defparameter +document-suffix+ ".md"
  "The extension that makes a token a PROJECT DOCUMENT rather than prose.

   Written 2026-08-30 in worktree epic-torvalds-22dd4d, ported 2026-09-03.
   Every project-document reference in src/ is written as a path —
   `docs/xspec-harness-spec.md`, `design_clos_navigator.md` — so the
   suffix is the whole detector. That is a different kind of rule from
   *DECLARED-DOCUMENTS*, which is a hand-enumerated table of proper nouns:
   a specification's name is a thing you have to know, a file path
   announces itself.")

(defun document-token-bounds (haystack dot-position)
  "Bounds of the document path whose `.md` sits at DOT-POSITION, or NIL.

   Extends BACKWARD over path characters to the token start. `.md` must
   end on a word boundary, so `foo.mdx` is not a document, and the token
   must carry at least one letter or digit before the dot, so a bare
   `.md` is not one either."
  (let ((end (+ dot-position (length +document-suffix+))))
    (when (or (>= end (length haystack))
              (not (alphanumericp (char haystack end))))
      (let ((start dot-position))
        (loop while (and (> start 0)
                         (let ((c (char haystack (1- start))))
                           (or (alphanumericp c)
                               (find c "._-/"))))
              do (decf start))
        (when (and (< start dot-position)
                   (find-if #'alphanumericp haystack :start start :end dot-position))
          (cons start end))))))

(defun find-document-refs (line)
  "Locate `<path>.md` tokens in LINE. Returns list of (start end text)."
  (let ((results nil)
        (i 0))
    (loop for at = (search +document-suffix+ line :start2 i)
          while at
          do (let ((bounds (document-token-bounds line at)))
               (cond
                 (bounds
                  (push (list (car bounds) (cdr bounds)
                              (subseq line (car bounds) (cdr bounds)))
                        results)
                  (setf i (cdr bounds)))
                 (t (setf i (1+ at))))))
    (nreverse results)))

(defun nearest-declared-document (text limit)
  "The nearest thing named in TEXT's +DECLARED-SCAN-WINDOW+ before LIMIT
   that a § could belong to.

   Returns (values KIND VALUE START END): KIND is :SPEC with a spec key,
   or :DOCUMENT with a markdown path as written; START/END bound the
   surface form in TEXT. NIL when nothing is named. The one definition of
   the scan — DECLARED-SPEC-IN-LINE and DECLARED-REFERENCE-ACROSS-LINES
   differ only in what they hand it as TEXT, and the END offset is what
   lets the cross-line caller ask whether an intervening citation already
   spent the declaration.

   ONE nearest-wins contest over BOTH candidate sets, not two passes. A
   line can name both — `docs/typing-rung-scope.md §29` sits in files whose
   comments discuss XPath 3.1 a clause earlier — and the answer must be
   the token ADJACENT to the section sign, by the rule already used for
   two competing specs. Running the tables in sequence would make the
   answer depend on which was consulted first, which is not a property of
   the source.

   A DERIVED project document is in both sets and the spec row wins: the
   surface form `typing-rung-scope.md` starts five characters after the
   path token `docs/typing-rung-scope.md`, so it is nearer. That is the
   intended outcome — a document the corpus can resolve resolves.

   ONE EXCEPTION to nearest-by-start, between spec forms only: a declared
   form that ends where the winner ends, and so contains it, wins over it
   (internal record of 2026-11-14, decision of 2026-11-12). Measured before it was made, it moved sixteen
   citations in src/, test/ and tools/ and nothing else there
   (internal record of 2026-11-14/s1-prediction.txt)."
  (let* ((start (max 0 (- limit +declared-scan-window+)))
         (before (subseq text start limit))
         ;; best-at starts BELOW every position: a whole document token may
         ;; begin before the window (a negative position), and at -1 it could
         ;; never win — the fixture for the truncation fix caught exactly that
         (best nil) (best-kind nil) (best-at most-negative-fixnum) (best-len -1)
         ;; every declared form found, (AT LEN KEY), for the containing rule
         (forms nil))
    (flet ((offer (kind value at len)
             (when (or (> at best-at)
                       (and (= at best-at) (> len best-len)))
               (setf best value best-kind kind best-at at best-len len))))
      (loop for (surface . key) in *declared-documents*
            do (let ((at (search surface before :from-end t)))
                 (when (and at (word-boundary-match-p surface before at))
                   (push (list at (length surface) key) forms)
                   (offer :spec key at (length surface)))))
      ;; WHOLE TOKENS: a path is found in the text up to LIMIT and kept when it
      ;; reaches into the window. Found in the window alone it was CUT at the
      ;; window's edge — `sparql-2026-05.md' read as `l-2026-05.md'
      ;; (eval.lisp, measured 2026-10-04). Its position may lie before the
      ;; window (negative), which only makes it farther in the contest.
      (let ((docs (remove-if-not (lambda (d) (> (second d) start))
                                 (find-document-refs (subseq text 0 limit)))))
        (when docs
          (let ((last (car (last docs))))
            (offer :document (third last) (- (first last) start)
                   (- (second last) (first last)))))))
    ;; A CONTAINING NAME WINS (internal record of 2026-11-14, decision of 2026-11-12): a declared form that
    ;; ENDS where the winning spec form ends and starts before it CONTAINS it,
    ;; and names the document more specifically — `Canonical XML 1.1' around
    ;; `XML 1.1', `XPath 2.0 F&O' around `F&O'. Nearest-by-start gave the
    ;; inner name, and it RESOLVED, to the wrong document's section. The
    ;; longest such form wins; a project-document path never takes part.
    (when (eq best-kind :spec)
      (loop for (at len key) in forms
            when (and (< at best-at) (= (+ at len) (+ best-at best-len)))
              do (setf best key best-at at best-len len)))
    ;; A SENTENCE ENDS between the name and the section sign: the name was a
    ;; pointer (`see narrative sparql-2026-05.md.'), not a declaration that the
    ;; next § belongs to it — eval.lisp's `§3.4' continues the `XPath 2.0 §3.4'
    ;; a paragraph above and was given to that narrative file.
    (when (and best (search ". " (subseq text (+ start best-at best-len) limit)))
      (setf best nil))
    (when best
      (values best-kind best (+ start best-at) (+ start best-at best-len)))))

(defun declared-spec-in-line (line section-position)
  "The spec key named in the prose just before SECTION-POSITION, or NIL.

   NEAREST match wins, not first-in-table. A line can name two documents —
   `json.lisp` opens with \"JSON functions for XPath 3.1 / XSLT 3.0
   (F&O 3.1 §17.5)\" —
   and the one that qualifies the section is the one next to it. Picking
   by table order instead would have made the answer depend on how this
   file happens to be sorted, which is not a property of the source.

   Ties on position go to the LONGER form, so `F&O 3.0` beats `F&O`
   starting at the same place.

   CASE-SENSITIVE, deliberately. A document name is a proper noun, and
   case-insensitive matching made `serialization` the ordinary English
   word indistinguishable from `Serialization` the specification —
   measured, it mis-attributed `src/xslt/stp-sink.lisp:624` and
   `xslt.lisp:1015`, both of which use the word and cite XSLT 3.0
   sections. A citation written in lower case is missed, which costs a
   fallback to the directory map; a citation mis-read is worse, because it
   produces a confident wrong answer.

   ONE LINE, as the name says. A citation whose document name wrapped to
   the line above declares nothing this function can see; that case is
   DECLARED-SPEC-ACROSS-LINES, which is what the walker calls. This stays
   the single-line half so the two are separately testable.

   ONE value, not the helper's four — this is a predicate-ish accessor
   and its callers put it in argument position. NIL when the nearest
   declaration is a project DOCUMENT rather than a specification."
  (multiple-value-bind (kind value)
      (nearest-declared-document line section-position)
    (when (eq kind :spec) value)))

(defun declaration-spent-p (text from)
  "True when a §N citation sits in TEXT at or after FROM.

   A document name that has already qualified a citation of its own is
   SPENT: it stated the document for THAT section sign, and the prose
   after it is free to be about something else. Measured over the three
   cross-line candidates this rejects, that is exactly what happens —
   `RFC 3986 §3.1. N-Triples §3` names two documents and the second
   citation belongs to the one this table does not carry."
  (and (find-section-refs (subseq text from)) t))

(defun declared-spec-across-lines (prev-line line section-position)
  "DECLARED-SPEC-IN-LINE, continued across ONE line break.

   A citation whose document name wrapped to the previous source line
   declares nothing the single-line scan can see, and falls through to the
   directory map's guess — SILENTLY, and indistinguishably from a citation
   that never named a document at all. Found by hand in
   `test/qt3-driver.lisp`, where `F&O 3.1` and `§5.6.1` were one
   citation split across two comment lines; fixed there by reflowing, which
   left the question of how many more there were.

   MEASURED 2026-09-02 over the 1037 §-citations that declare nothing:
   39 name a document at the tail of the previous line. 36 survive the
   spent-declaration rule below; of those, 15 CHANGE the answer the
   directory map was giving (`src/eval/eval.lisp:2992` is XDM §2.4.4, not
   XPath 3.1's; `src/datetime/types.lisp:269` is XSD 1.0 SE, not F&O) and
   one is a file the directory map has no entry for at all.

   THE WINDOW IS NOT WIDENED. +DECLARED-SCAN-WINDOW+ is still 40
   characters; this joins the previous line's tail to the current line's
   comment CONTENT — the leading whitespace and `;;` stripped, because
   they are the reason the window ran out — and scans the same 40. A
   citation whose document name sits a sentence earlier is still not
   making a claim this scanner reads. Widening the window instead would
   have been the riskier change: it buys the same sites and also reaches
   back over prose the author did not write as one clause.

   ONE line back, never two. Every measured site is a single wrap.

   The SPENT rule is what keeps this from being a false-positive machine.
   Without it the join mis-attributes `src/rdf/ntriples.lisp:162` — whose
   §3 is N-Triples', reached past `RFC 3986 §3.1` on the line before —
   turning a citation the directory map resolves CORRECTLY into a
   confident wrong deep-link, which is the trade this module has refused
   everywhere else. It costs one true positive: `src/rdf/turtle.lisp:655`
   really is RFC 3986 §5.2.3 and stays on the directory map's `:turtle`,
   exactly as wrong as it is today and no worse.

   The spent rule deliberately does NOT apply within a single line, where
   the existing scan still lets one document name qualify two citations 40
   characters apart. That is the older behaviour and changing it would
   move declarations this arc did not measure."
  (multiple-value-bind (kind value)
      (declared-reference-across-lines prev-line line section-position)
    (when (eq kind :spec) value)))

(defun declared-reference-across-lines (prev-line line section-position)
  "What the prose before SECTION-POSITION says the § belongs to, looking
   across ONE line break — DECLARED-SPEC-ACROSS-LINES generalised to both
   candidate kinds. Returns (values KIND VALUE) as NEAREST-DECLARED-
   DOCUMENT does, or NIL NIL.

   The current line is consulted first and on its own; only when it names
   nothing does the previous line's tail join it, under the same SPENT
   rule.

   A document name that WRAPPED — `design_schema_aware_sax_' / `builder.md
   §4' — is joined back WITHOUT a space: when the current line's name starts
   its text and the previous line ends mid-name (`_' `-' `/'), the two halves
   are one token. Until 2026-10-04 the current line's tail `builder.md' won
   first and was recorded as an absent document (narrative
   citation-extraction-2026-10)."
  (let* ((cur (string-left-trim
               '(#\Space #\Tab)
               (string-left-trim
                '(#\;)
                (string-left-trim '(#\Space #\Tab) (subseq line 0 section-position)))))
         (prev (and prev-line (string-right-trim '(#\Space #\Tab) prev-line)))
         (text-start (- section-position (length cur))))
    (multiple-value-bind (kind value start)
        (nearest-declared-document line section-position)
      (cond
        ;; the wrapped name: glue the previous line's tail to this one
        ((and kind (eq kind :document) prev (plusp (length prev))
              (= start text-start)
              (find (char prev (1- (length prev))) "_-/"))
         (let ((glued (concatenate 'string prev cur)))
           (multiple-value-bind (k v) (nearest-declared-document glued (length glued))
             (if k (values k v) (values kind value)))))
        (kind (values kind value))
        (prev
         (let ((joined (concatenate 'string prev " " cur)))
           (multiple-value-bind (kind value start end)
               (nearest-declared-document joined (length joined))
             (declare (ignore start))
             (when (and kind (not (declaration-spent-p joined end)))
               (values kind value)))))))))

(defun doc-section-spec-id (document section)
  "The identifier of a project-document section citation.

   QUALIFIED BY THE DOCUMENT, deliberately. `§4` is an identifier in a
   specification's namespace and not in the project's: measured
   2026-08-30, `§4` alone was four documents and thirteen spec sites under
   one heading. The document is what makes the number mean something, so
   it is part of the name."
  (concatenate 'string document " " section))

(defun document-present-p (document)
  "True when DOCUMENT resolves to a file in the repository.

   A reference that does NOT resolve is still a document reference and is
   still not a W3C citation — the classification does not depend on this.
   What it buys is a gap list, and the gap list found two things worth
   knowing on the first run: one cited document was a memory topic
   file (the maintainer's notes) rather than a repo artefact, and `builder.md` in
   `src/xsd/symbol-walker.lisp` is the tail of
   `design_schema_aware_sax_builder.md` WRAPPED ACROSS TWO COMMENT LINES.
   Both stop being XSD 1.1 §4 either way; the report is what says the
   name is partial."
  (and document
       (ignore-errors (probe-file (merge-pathnames document (project-root))))
       t))

(defun resolve-document-name (document)
  "DOCUMENT as the repository holds it: a bare name that is not a file but
   is one under docs/ becomes that path. Five citations wrote
   `xspec-harness-spec.md §4' for docs/xspec-harness-spec.md, and an
   unresolvable name read as an absent document (measured 2026-10-04). A
   name found nowhere is kept as written — a memory-directory file
   (design_*.md) is genuinely not in the repository, and the gap list says
   so."
  (if (and (not (find #\/ document))
           (not (document-present-p document))
           (document-present-p (concatenate 'string "docs/" document)))
      (concatenate 'string "docs/" document)
      document))

(defun section-citation-refs (prev-line line)
  "The section-sign citations EXTRACT-FROM-FILE reads on LINE, in order:
   every FIND-SECTION-REFS number, and every FIND-APPENDIX-REFS appendix
   number whose declaration (DECLARED-REFERENCE-ACROSS-LINES, PREV-LINE
   the line above) names a SPEC — `§H.1' after XPath 4.0's name, `§C.2'
   after F&O 4.0's — so it
   becomes a section edge of that spec, and the moving-section check sees
   it (internal record of 2026-11-10, David's decision of 2026-11-10). A bare `§H.1', or one after a
   project document, names nothing an appendix could belong to and stays
   unread, as before."
  (sort (append (find-section-refs line)
                (remove-if-not (lambda (m)
                                 (eq (declared-reference-across-lines prev-line line (first m)) :spec))
                               (find-appendix-refs line)))
        #'< :key #'first))

(defparameter +xml-predefined-entities+
  '(("amp" . #\&) ("lt" . #\<) ("gt" . #\>) ("quot" . #\") ("apos" . #\'))
  "The five entities every XML processor knows with no DTD —
   spec:xml-10#sec-predefined-ent “Predefined Entities”. With numeric
   character references they are the whole set DECODE-XML-REFERENCES
   reads (internal record of 2026-11-10, David's decision of 2026-11-10).")

(defparameter +xml-reference-file-types+ '("xhtml" "xml" "html" "xsl")
  "The file types whose lines EXTRACT-FROM-FILE reads with their XML
   references decoded (LINE-DECODER). In a .lisp or .md file `&amp;' is the
   five characters written — 55 .lisp files under src/, tools/ and test/
   carry it in strings and comments (2026-11-10) — and decoding there would
   read text the author did not write.")

(defun xml-reference-char (name)
  "The character the reference `&NAME;' stands for, or NIL: one of the
   five +XML-PREDEFINED-ENTITIES+, or a numeric character reference,
   `#N' decimal or `#xH' hexadecimal
   (spec:xml-10#sec-references “Character and Entity References”). Any
   other name is NIL — `&nbsp;'
   and `&sect;' are HTML's, undeclared in a page with no DOCTYPE, which is
   then not well-formed, so they are not decoded."
  (let ((named (assoc name +xml-predefined-entities+ :test #'string=)))
    (if named
        (cdr named)
        (let* ((hex (and (> (length name) 1) (char= (char name 1) #\x)))
               (digits (subseq name (min (length name) (if hex 2 1))))
               (radix (if hex 16 10)))
          (when (and (plusp (length digits)) (char= (char name 0) #\#)
                     (every (lambda (c) (digit-char-p c radix)) digits))
            (let ((code (parse-integer digits :radix radix)))
              (and (< 0 code char-code-limit) (code-char code))))))))

(defun decode-xml-references (line)
  "LINE with each XML reference XML-REFERENCE-CHAR knows replaced by its
   character; every other `&' kept as written. Once: `&amp;amp;' is
   `&amp;', the text an XML processor would hand on."
  (if (null (find #\& line))
      line
      (with-output-to-string (out)
        (let ((i 0) (n (length line)))
          (loop while (< i n)
                do (let* ((semi (and (char= (char line i) #\&) (position #\; line :start i)))
                          (char (and semi (xml-reference-char (subseq line (1+ i) semi)))))
                     (cond (char (write-char char out) (setf i (1+ semi)))
                           (t (write-char (char line i) out) (incf i)))))))))

(defun line-decoder (path)
  "The function each line of PATH is read through before any finder
   looks at it: DECODE-XML-REFERENCES for a file of +XML-REFERENCE-FILE-TYPES+,
   IDENTITY otherwise. NIL (the end of the file) passes through.

   WHY THE LINE, NOT THE NAME. XHTML writes F&O 4.0 as `F&amp;O 4.0', and
   *DECLARED-DOCUMENTS* matches `F&O 4.0': every F&O 4.0 section number in
   docs/backlog/jnodes.xhtml and dtd-validation.xhtml was a key-NIL edge the
   moving-section check never saw (fourteen, internal record of 2026-11-10). Decoding only the
   text a name is looked for in would put the window, the spent rule and
   the columns on two texts; decoding the line, and so the line above it,
   puts every finder on one — the text the page says (internal record of 2026-11-10, David's
   decision of 2026-11-10)."
  (if (member (pathname-type path) +xml-reference-file-types+ :test #'equalp)
      (lambda (line) (and line (decode-xml-references line)))
      #'identity))

(defun extract-from-file (path &optional rel-path)
  "Scan PATH (an absolute pathname) for edges. REL-PATH is the
   project-relative path string used in the emitted edges. Returns
   a list of edge plists."
  ;; +SKIP-DIRECTORIES+ is honoured HERE, by every consumer — the walk, the
  ;; citation documents (and so the reltable), the edit hook. Only the walk
  ;; honoured it, so the reltable read the citation machinery's own EXAMPLES
  ;; as citations (66 rows, the dropped-kinds census 2026-10-04).
  (when (and rel-path (skip-directory-p rel-path))
    (return-from extract-from-file nil))
  (let ((edges nil)
        (current-fn nil)
        (current-pkg nil)
        (wrapped-test-id nil)
        ;; an .xhtml page's `F&amp;O 4.0' read as F&O 4.0 (internal record of 2026-11-10)
        (decode (line-decoder path))
        (file-id (or rel-path (namestring path))))
    (with-open-file (s path :direction :input :external-format :utf-8)
      (loop with prev-line = nil
            for line = (funcall decode (read-line s nil nil))
            for line-num from 1
            while line
            do
              ;; the second half of a WRAPPED test id: this line's leading
              ;; token, after any comment prefix (glued-word class)
              (when wrapped-test-id
                (let* ((text (string-left-trim '(#\Space #\Tab)
                                               (string-left-trim '(#\;) (string-left-trim '(#\Space #\Tab) line))))
                       (end (or (position-if-not (lambda (c) (or (alphanumericp c) (find c "-_"))) text)
                                (length text))))
                  (setf (getf wrapped-test-id :spec-id)
                        (concatenate 'string (getf wrapped-test-id :spec-id) (subseq text 0 end)))
                  (setf wrapped-test-id nil)))
              ;; Update current-fn if this line starts a definition.
              (let ((fn-name (defun-line-function-name line)))
                (when fn-name (setf current-fn fn-name)))
              ;; ...and the file's reading package, which is what makes
              ;; the function name resolvable.
              (let ((pkg (in-package-line-package line)))
                (when pkg (setf current-pkg pkg)))
              ;; Scan for all three pattern types.
              ;; The § token is the same either way; what it BELONGS to is
              ;; what the prose beside it declares. A citation naming a
              ;; project document becomes a :doc-section edge and never
              ;; reaches the directory map — see EDGE-SPEC-KEY in
              ;; corpus.lisp, where the map would otherwise supply a
              ;; specification the citation never claimed.
              (dolist (m (section-citation-refs prev-line line))
                (multiple-value-bind (kind value)
                    (declared-reference-across-lines prev-line line (first m))
                  (case kind
                    (:document
                     (setf value (resolve-document-name value))
                     (push (make-edge :spec-id (doc-section-spec-id value (third m))
                                      :kind :doc-section
                                      :file file-id
                                      :line line-num
                                      :function current-fn
                                      :package current-pkg
                                      :document value
                                      :section (third m)
                                      :slug (slug-at line (second m)))
                           edges))
                    (t
                     (push (make-edge :spec-id (third m)
                                      :kind :spec-section
                                      :file file-id
                                      :line line-num
                                      :function current-fn
                                      :package current-pkg
                                      :declared-spec (when (eq kind :spec) value)
                                      ;; (second m) is where the reference
                                      ;; ENDED, which is the only place a
                                      ;; slug may sit — see SLUG-AT.
                                      :slug (slug-at line (second m)))
                           edges)))))
              ;; XLink-shaped citations: a fragment of a named document,
              ;; with the role and title the site asserts about it.
              (dolist (m (find-fragment-refs line))
                (push (make-edge :spec-id (concatenate 'string "#" (getf m :fragment))
                                 :kind :spec-fragment
                                 :file file-id
                                 :line line-num
                                 :function current-fn
                                 :package current-pkg
                                 :declared-spec (getf m :key)
                                 :role (getf m :role)
                                 :title (getf m :title)
                                 :revision (getf m :revision)
                                 :slug (getf m :slug))
                      edges))
              (dolist (m (find-grammar-anchors line))
                (push (make-edge :spec-id (third m)
                                 :kind :grammar-anchor
                                 :file file-id
                                 :line line-num
                                 :function current-fn
                                 :package current-pkg
                                 ;; Same shape as a section ref — (second m)
                                 ;; is where the reference ENDED — so the slug
                                 ;; is read the same way. Wired 2026-09-21:
                                 ;; only SECTION refs carried slugs, so a
                                 ;; function citing one grammar anchor twice
                                 ;; was stuck with an ordinal and could not
                                 ;; leave the queue however it was written.
                                 :slug (slug-at line (second m)))
                      edges))
              (dolist (m (find-test-id-refs line))
                (push (make-edge :spec-id (third m)
                                 :kind :test-id
                                 :file file-id
                                 :line line-num
                                 :function current-fn
                                 :package current-pkg
                                 :slug (slug-at line (second m)))
                      edges)
                ;; a test id CUT by the line's end (`W3C rdfms-…-ID-and-' /
                ;; `about'): completed from the next line, below. The edge
                ;; stays on THIS line, where its finder reports it.
                (when (and (char= (char (third m) (1- (length (third m)))) #\-)
                           (string= "" (string-trim '(#\Space #\Tab) (subseq line (second m)))))
                  (setf wrapped-test-id (first edges))))
              (setf prev-line line)))
    (nreverse edges)))

(defun project-root ()
  "Resolve the project root from this system's asd location."
  (asdf:system-source-directory :cl-xml-vocabularies/spec-cohesion))

(defparameter *views-directory* "build/citation-views/"
  "Where the citation VIEWS are written — cohesion.ttl, citation-linkbase.xml,
   audit-report.md, spec-coverage.md — relative to the project root, and
   gitignored. Until 2026-10-02 they were written into docs/ and COMMITTED,
   then inspected at the gate for staleness; they were retired in favour of
   the graph built on demand from the source (tools/citation-graph.lisp,
   narrative citation-graph-on-edit-2026-10). A view is a file for a reader
   who wants one, never a tracked claim, so running a generator can no
   longer bring a retired artefact back.")

(defparameter +skip-directories+
  '("spec-cohesion/")
  "Project-relative directory paths to skip during extraction. The
   spec-cohesion module itself uses `§17.3` and similar in its own
   documentation as EXAMPLES of citations — those aren't real
   implementation sites and would pollute the index. Add other
   meta-tooling directories here if/when they appear. What skipping costs
   — the genuine citations inside a skipped directory — is declared as
   +SKIPPED-REAL-CITATIONS+ in test/citation-document-tests.lisp, beside
   the check that reads it (decision of 2026-11-25, internal record of 2026-11-25).")

(defun skip-directory-p (rel)
  "True iff REL (a project-relative path string) lies under any of
   the +SKIP-DIRECTORIES+. The check is a substring match anywhere
   in REL since project-root vs src-root layouts differ."
  (some (lambda (skip) (search skip rel)) +skip-directories+))

(defparameter *extra-cited-files*
  '("test/qt3-driver.lisp")
  "Project-relative .lisp files OUTSIDE `src/` that carry real
   citations, walked alongside it. The exact sibling of
   +SKIP-DIRECTORIES+: one subtracts from the walk, this adds to it.

   Added 2026-08-30 with `test/qt3-driver.lisp`, which holds the QT3
   skip taxonomy and both skip ledgers — the largest single body of
   `here is what this engine does not do, and why` in the tree — and
   contributed ZERO edges because this walk defaults to `src/`. A
   citation the graph cannot see is not a weaker citation; it is
   absent, and the file's four §-citations were.

   Deliberately a FILE list, not a directory. `test/` is mostly
   corpus drivers and generated matrices with no citations, so
   walking it would trade four real edges for a large coverage-gap
   list. And a file here gets NO entry in `*spec-prefixes*`: this
   driver cites F&O, XSD 1.1 Part 2 and a project doc, so the
   directory map — a guess of ONE spec per location — has no right
   answer for it. Its citations resolve by DECLARING their document,
   which is the corpus's own stated order (see `edge-spec-key`).")

(defun extra-cited-file-pairs ()
  "(absolute . project-relative) for each *EXTRA-CITED-FILES* entry
   that exists. A named file that has been moved or deleted is
   silently dropped rather than signalling — the walk is a query, not
   a build step — but `spec-cohesion` callers that care can compare
   the lengths."
  (let ((root (project-root)))
    (loop for rel in *extra-cited-files*
          for abs = (merge-pathnames rel root)
          when (probe-file abs) collect (cons abs rel))))

(defun walk-source-files (&optional (root-rel "src/"))
  "Return a list of (absolute-path . project-relative-path) for every
   .lisp file under ROOT-REL (relative to project root). Skips any
   path matching +SKIP-DIRECTORIES+.

   When ROOT-REL is the default `src/`, *EXTRA-CITED-FILES* are
   appended — they are cited files that happen to live elsewhere. A
   caller that passes an explicit root is asking about THAT subtree
   and gets only it."
  (let* ((root (project-root))
         (full-root (merge-pathnames root-rel root))
         (root-namestring (namestring root))
         (out nil))
    (labels ((rec (dir)
               (dolist (entry (uiop:subdirectories dir))
                 (rec entry))
               (dolist (file (uiop:directory-files dir))
                 (when (string= (pathname-type file) "lisp")
                   (let* ((abs (namestring file))
                          (rel (cond
                                 ((and (>= (length abs)
                                           (length root-namestring))
                                       (string= abs root-namestring
                                                :end1 (length root-namestring)))
                                  (subseq abs (length root-namestring)))
                                 (t abs))))
                     (unless (skip-directory-p rel)
                       (push (cons file rel) out)))))))
      (rec full-root))
    (append (nreverse out)
            (when (string= root-rel "src/") (extra-cited-file-pairs)))))

(defun build-index (&key (root-rel "src/"))
  "Walk every .lisp file under ROOT-REL; return the full edge list."
  (let ((all nil))
    (dolist (pair (walk-source-files root-rel) all)
      (let ((edges (extract-from-file (car pair) (cdr pair))))
        (setf all (nconc all edges))))))
