;;;; spec-prose.lisp — read the NORMATIVE PROSE at the REPL.
;;;;
;;;; The four W3C source documents this engine implements have been
;;;; sitting in specs/ all along — the XSLT 3.0 LCWD,
;;;; the XSLT 2.0 REC, and F&O 2.0/3.0 — and until 2026-08-21 nothing
;;;; read them but a human with grep. That day's XTDE3530 arc made the
;;;; case: quoting two sentences of §13.2 changed the design twice and
;;;; exposed a test pin that had recorded this engine's own gap rather
;;;; than a reading of the spec. The extraction was done by hand, with
;;;; python, three times. This is that, mechanised.
;;;;
;;;; See memory feedback_spec_prose_in_docstrings for WHEN to quote
;;;; what this returns (short version: verbatim only when the code's
;;;; SHAPE depends on the sentence; the anchor alone otherwise).
;;;;
;;;; STANDALONE AND COLD-LOADABLE, deliberately: no ASDF system, no
;;;; engine, no cl-ppcre, nothing but CL. `(load "tools/spec-prose")`
;;;; works in a bare SBCL. That is not tidiness — it is the point.
;;;; The moment you most want to know what the spec ACTUALLY says is
;;;; the moment the engine will not build, and an instrument that
;;;; needs the engine to answer a question about the engine's own
;;;; correctness is unavailable exactly when it matters.
;;;;
;;;; WHY NOT OUR OWN PARSER — NO LONGER TRUE, CORRECTED 2026-08-29.
;;;; This said: "the W3C sources carry DTD internal subsets full of
;;;; entity DEFINITIONS, and scaffold-parse refuses those by design",
;;;; and told the next session not to re-derive the dead end. Measured
;;;; against all 18 files in specs/ today: ZERO entity declarations,
;;;; ZERO internal subsets, and SCAFFOLD-PARSE reads every one of them
;;;; in 15-29 ms. The corpus was made well-formed and moved wholly into
;;;; the XHTML namespace, which removed the obstruction this paragraph
;;;; was written about. tools/spec-corpus.lisp now parses all nine and
;;;; runs an XSLT 3.0 stylesheet over them in this engine.
;;;;
;;;; So the dead end is open, and the note that closed it would now
;;;; misdirect — which is the reverse of what it was for. THIS FILE
;;;; still uses text extraction, deliberately, for the reason below it
;;;; (cold-loadable, no engine); that is a different argument and it
;;;; stands. What does not stand is "the parser cannot read these".

(defpackage #:cl-xml-vocabularies/spec-prose
  (:use #:cl)
  (:nicknames #:spec-prose)
  (:export #:error-prose #:find-prose #:audit-codes
           #:spec-files #:*spec-directory* #:stripped-text))

(in-package #:cl-xml-vocabularies/spec-prose)

(defparameter *project-root*
  (or (and *load-truename*
           (merge-pathnames "../" (make-pathname
                                    :directory (pathname-directory *load-truename*))))
      *default-pathname-defaults*)
  "The checkout root, derived from this file's own location at load
   time so a bare `(load \"tools/spec-prose.lisp\")` needs no ASDF and
   no configuration.")

(defparameter *spec-directory*
  (merge-pathnames "specs/" *project-root*)
  "Where the W3C source documents live.

   MOVED OUT OF THE CORPUS 2026-08-29, from test/xslt30-test/specs/.
   These are reference documents, not test data, and sitting inside
   test/xslt30-test/ made them test data to the two gate suites that
   walk that tree: SCAFFOLD-DIFFERENTIAL and C14N-PARITY both sample
   `**/*.xml` under it at :stride 12 :limit 200, so ACQUIRING A SPEC
   SHIFTED WHICH 200 FILES THEY RAN. That moved the gate total three
   times in one day with no code change — once by -1, once by +4 —
   each needing a per-suite diff to prove it was not a regression.
   A gate total should answer for the code; a document you read is
   not the code.

   CORRECTED 2026-08-30. This said the documents here are STILL
   GITIGNORED and that clone-gate picks them up automatically because
   it symlinks every ignored entry whole. That went stale in ONE HALF
   on 819929c, the commit that promoted them to tracked, gated
   sources — the same failure shape that commit's own arc recorded
   about the paragraph above it. The .xml sources are TRACKED, and
   clone-gate carries a changed one as a STAGED BLOB, not as a
   symlink; only the derived .xhtml stay ignored (.gitignore line
   112). The distinction is load-bearing rather than cosmetic: an
   extraction pointed at a .xhtml works on the machine that built the
   corpus and nowhere else, and a tracked OUTPUT masks that, because
   everything downstream still loads.")

(defun spec-files (&key all)
  "The available spec documents as (KEYWORD . PATHNAME), newest
   revision of each language first — ERROR-PROSE searches in this
   order and reports which document answered. ALL: every registered
   document, its copy present or not — so a caller can tell a key this
   file does not carry from a copy this tree lacks (internal record of 2026-12-01)."
  (remove nil
          (mapcar (lambda (entry)
                    (destructuring-bind (key . name) entry
                      (let ((path (merge-pathnames name *spec-directory*)))
                        (when (or all (probe-file path)) (cons key path)))))
                  '((:xslt30  . "xslt-rec30.xml")
                    ;; The REC of 8 June 2017, NOT the Last Call Working
                    ;; Draft that sat here until 2026-08-29. The draft
                    ;; file was kept beside it, unregistered, until
                    ;; 2026-10-09 (git history holds it), because the
                    ;; migration's diff is only auditable against it:
                    ;; 10 of 33 quotes had drifted and appendix F had
                    ;; been consolidated 61 entries -> 49.
                    ;; (:xslt30-draft . "xslt-lcwd30.xml")
                    (:xslt20  . "xslt-rec20.xml")
                    (:fo30    . "functions-and-operators-rec30.xml")
                    (:fo20    . "functions-and-operators-rec20.xml")
                    ;; The 3.1 family, all three RECs of 21 March 2017,
                    ;; added 2026-08-29. F&O 3.1 and Serialization 3.1
                    ;; came in together with XPath 3.1 because the
                    ;; engine's own error channel named them: of the
                    ;; declared codes that cite no carried document,
                    ;; FOJS/FOAY/FOAP/FOXX are F&O 3.1's (JSON, arrays,
                    ;; maps) and SE/SENR are Serialization's.
                    (:fo31    . "functions-and-operators-rec31.xml")
                    (:ser31   . "serialization-rec31.xml")
                    ;; XQuery 3.1 completes the 3.1 family. Its status
                    ;; section was READ before it was trusted — "This is
                    ;; a Recommendation of the W3C" — because the XSLT
                    ;; 3.0 document beside it says the opposite and its
                    ;; filename was the only warning.
                    (:xquery31 . "xquery-rec31.xml")
                    ;; XPath 3.1 REC, 21 March 2017 — added 2026-08-29.
                    ;; The language this engine implements MOST of, and
                    ;; absent until now: rules could cite the two host
                    ;; languages and the function library but not the
                    ;; expression language underneath them. A measured
                    ;; consequence rather than a tidiness point — the
                    ;; `element(e)` default-namespace deviation had to
                    ;; stay a memory note because XPath 3.1 §2.5.5.3
                    ;; could not be quoted from this tree.
                    (:xpath31 . "xpath-rec31.xml")
                    ;; SPARQL 1.1 Query, the REC of 21 March 2013 —
                    ;; added 2026-08-30, and the first document here
                    ;; that is not XML-family. It is carried because
                    ;; the citation graph already demanded it: of the
                    ;; 1,518 spec-citation edges in src/, 218 are in
                    ;; src/sparql/ and resolved to a URL with no
                    ;; document behind it, so every rung above "the
                    ;; anchor alone" was unavailable for them — no
                    ;; checked verbatim quote, no extracted artefact,
                    ;; no entailment. The key matches the one
                    ;; src/spec-cohesion/corpus.lisp already used.
                    (:sparql-query . "sparql-query-rec11.xml")
                    ;; The RDF family, RECs of 25 February 2014, added
                    ;; 2026-08-30. First ReSpec documents in the corpus —
                    ;; the other ten come from the XSL/xmlspec toolchains.
                    (:rdf-xml . "rdf-xml-rec11.xml")
                    (:turtle  . "turtle-rec11.xml")))))

;;; ===================================================================
;;; Markup → prose
;;; ===================================================================

(defun %decode-entities (string)
  "The five predefined entities plus numeric references. Applied
   AFTER tag stripping, never before: decoding `&lt;` first would
   manufacture tags for the stripper to eat, taking real prose with
   them. `&amp;` is decoded LAST for the same reason in miniature.

   Entity references the DTD defines (`&xslt-ns;` and friends) are
   left as written — resolving them would mean reading the internal
   subset, which is the whole reason this file does not parse XML."
  (let ((out (make-string-output-stream))
        (n (length string))
        (i 0))
    (flet ((expansion (name)
             ;; The replacement text for &NAME;, or NIL to leave the
             ;; reference verbatim.
             (cond
               ((string= name "lt") "<")
               ((string= name "gt") ">")
               ((string= name "quot") "\"")
               ((string= name "apos") "'")
               ((string= name "amp") "&")
               ((and (> (length name) 1) (char= (char name 0) #\#))
                (let* ((hexp (char-equal (char name 1) #\x))
                       (code (ignore-errors
                               (parse-integer name :start (if hexp 2 1)
                                                   :radix (if hexp 16 10)))))
                  (when (and code (< 0 code char-code-limit))
                    (string (code-char code)))))
               (t nil))))
      (loop while (< i n)
            for c = (char string i)
            for semi = (and (char= c #\&)
                            (position #\; string :start i
                                                 :end (min n (+ i 12))))
            for name = (and semi (subseq string (1+ i) semi))
            for text = (and name (expansion name))
            do (cond
                 (text (write-string text out) (setf i (1+ semi)))
                 (name (write-string (subseq string i (1+ semi)) out)
                       (setf i (1+ semi)))
                 (t (write-char c out) (incf i)))))
    (get-output-stream-string out)))

(defun %strip-markup (string)
  "STRING with every tag removed, entities decoded and whitespace
   collapsed to single spaces — the form every search here runs
   against. Tags go FIRST (see %DECODE-ENTITIES on why the order is
   load-bearing).

   Comments (`<!-- -->'), processing instructions (`<? ?>') and the
   DOCTYPE are dropped WHOLE, and a CDATA section contributes its
   content: until 2026-09-04 a comment was cut at its first `>' and the
   rest of it kept as prose, so every document's leading comment about
   the conversion recipe read as its first sentence. The parity guard
   in tools/spec-queries.lisp — strip ≡ parse, character for character
   with whitespace removed — is what found it, on its first run, for
   all thirteen documents."
  (let ((out (make-string-output-stream))
        ;; Character data since the last piece of markup, decoded when
        ;; markup ends it. CDATA content is written to OUT as it stands:
        ;; it holds no references, and the 1.2 drafts' JSON-LD carries a
        ;; literal `&amp;' there, which decoding the whole output made
        ;; `&' (internal record of 2026-12-08: strip≡parse red for all nine drafts)
        (text (make-string-output-stream))
        (n (length string))
        (i 0))
    (labels ((flush ()
               (write-string (%decode-entities (get-output-stream-string text)) out))
             (skip-past (marker)
               ;; Advance past the next MARKER, or to EOF when unclosed.
               (let ((at (search marker string :start2 i)))
                 (setf i (if at (+ at (length marker)) n)))
               (flush)
               (write-char #\Space out)))
      (loop while (< i n)
            do (let ((c (char string i)))
                 (cond
                   ((and (char= c #\<) (string= "<!--" string :start2 i :end2 (min n (+ i 4))))
                    (skip-past "-->"))
                   ((and (char= c #\<) (string= "<![CDATA[" string :start2 i :end2 (min n (+ i 9))))
                    (let ((end (search "]]>" string :start2 i)))
                      (flush)
                      (write-string string out :start (+ i 9) :end (or end n))
                      (setf i (if end (+ end 3) n))))
                   ((and (char= c #\<) (string= "<?" string :start2 i :end2 (min n (+ i 2))))
                    (skip-past "?>"))
                   ((char= c #\<)
                    ;; The tag ends at the first `>' OUTSIDE a quoted
                    ;; attribute value: XML lets a value carry `>'
                    ;; unescaped, and RDF 1.1 N-Triples, N-Quads and TriG
                    ;; (ReSpec's data-grammar-* attributes) do, so a scan
                    ;; to the first `>' leaked the rest of the value as
                    ;; prose (internal record of 2026-12-08: strip≡parse red for all three)
                    (let ((close (loop with quote = nil
                                       for j from (1+ i) below n
                                       for d = (char string j)
                                       do (cond (quote (when (char= d quote) (setf quote nil)))
                                                ((or (char= d #\") (char= d #\')) (setf quote d))
                                                ((char= d #\>) (return j))))))
                      ;; An unclosed `<` at EOF: keep the rest as text
                      ;; rather than silently dropping the tail.
                      (setf i (if close (1+ close) n))
                      ;; A removed tag is a word boundary, not a join.
                      (flush)
                      (write-char #\Space out)))
                   (t (write-char c text) (incf i)))))
      (flush))
    (let* ((raw (get-output-stream-string out))
           (collapsed (make-string-output-stream))
           (pending-space nil)
           (started nil))
      (loop for c across raw
            do (if (member c '(#\Space #\Tab #\Newline #\Return #\Page))
                   (setf pending-space started)
                   (progn (when pending-space (write-char #\Space collapsed))
                          (setf pending-space nil started t)
                          (write-char c collapsed))))
      (get-output-stream-string collapsed))))

(defvar *stripped-cache* (make-hash-table :test 'equal)
  "PATHNAME-string → stripped text. These files are 1-3 MB and never
   change under us; stripping each once per image is the difference
   between an instrument you use and one you avoid.")

(defun stripped-text (path)
  "PATH's prose: tags gone, entities decoded, whitespace collapsed.
   Memoized per image."
  (let ((key (namestring path)))
    (or (gethash key *stripped-cache*)
        (setf (gethash key *stripped-cache*)
              (%strip-markup
                (with-open-file (in path :external-format :utf-8)
                  (let ((buf (make-string (file-length in))))
                    (subseq buf 0 (read-sequence buf in)))))))))

;;; ===================================================================
;;; Finding an error code's definition
;;; ===================================================================

(defun %code-at-p (s i)
  "T iff S has a W3C error code (four uppercase letters, four digits)
   starting at I, on token boundaries. The same shape
   tools/spec-code-conformance.lisp scans src/ for — kept as its own
   local scanner rather than shared, because this file's whole
   contract is that it loads with nothing else."
  (let ((n (length s)))
    (and (<= (+ i 8) n)
         (loop for j from i below (+ i 4) always (char<= #\A (char s j) #\Z))
         (loop for j from (+ i 4) below (+ i 8) always (digit-char-p (char s j)))
         (or (zerop i) (not (alphanumericp (char s (1- i)))))
         (or (= (+ i 8) n) (not (alphanumericp (char s (+ i 8))))))))

(defun %next-code-position (s start)
  "Where the next error code begins at or after START, or NIL."
  (loop for i from start below (length s)
        when (%code-at-p s i) return i))

(defun %tidy-chunk (chunk)
  "CHUNK with the leading bracket/colon debris of the reference form
   and the trailing `ERR` / `err:` marker that introduces the NEXT
   summary entry removed — extraction stops at the next CODE, which
   leaves that entry's own marker dangling on the end."
  (let ((s (string-trim " ]:.,;" chunk)))
    (dolist (tail '("ERR" "err:" "err" "[ERR" "[err:") s)
      (let ((n (length tail)))
        (when (and (> (length s) n)
                   (string= tail s :start2 (- (length s) n)))
          (setf s (string-right-trim " []:.,;" (subseq s 0 (- (length s) n)))))))))

(defun %definitional-p (chunk)
  "T when CHUNK reads like the START of a definition rather than the
   middle of one. A definition opens a sentence; a running-prose
   REFERENCE to the code lands mid-sentence and the extraction begins
   with a lowercase word or punctuation — `is raised. For example…`
   after `[err:FORG0001]`, or `; this may be overridden…` where the
   code sits inside its OWN definition (XTMM9001 does exactly that:
   `The default error code is XTMM9001 ; this may be…`). One
   uppercase test separates the two across all four documents."
  (and (plusp (length chunk))
       (or (upper-case-p (char chunk 0))
           (digit-char-p (char chunk 0)))))

(defun %markup-query (name key &rest args)
  "tools/spec-queries.lisp's answer, when that file is loaded and the
   engine with it — the MARKUP route, which every search below prefers
   to its own tag-stripped text (David, 2026-09-04: stripping tags for
   a reader is an entropy smell; the structure is the value). NIL when
   the markup route is unavailable, and the caller falls back to the
   stripped text and SAYS SO on *ERROR-OUTPUT*, so a cold image never
   answers silently from the lesser source."
  (let ((query (let ((p (find-package "SPEC-QUERIES")))
                 (and p (find-symbol "QUERY" p))))
        (available (let ((p (find-package "SPEC-QUERIES")))
                     (and p (find-symbol "ENGINE-AVAILABLE-P" p)))))
    (if (and query available (funcall available))
        (apply query name key args)
        (progn
          (format *error-output* "~&spec-prose: markup queries unavailable (load tools/spec-queries.lisp with the engine); answering from tag-stripped text~%")
          nil))))

(defun %split-lines (s)
  (loop with start = 0
        for nl = (position #\Newline s :start start)
        collect (subseq s start (or nl (length s)))
        while nl
        do (setf start (1+ nl))))

(defun error-prose (code &key spec (limit 900) all)
  "The normative definition of error CODE (e.g. \"XTDE3530\") as it
   is written in the spec — the sentence to QUOTE when a docstring's
   shape depends on it.

   Returns (values PROSE SPEC-KEYWORD), or NIL when no document
   defines the code. SPEC restricts the search to one document
   (:xslt30 :xslt20 :fo30 :fo20); by default they are tried
   newest-first and the first document that mentions the code wins.
   ALL returns every distinct occurrence instead, in document order.

   THE LAST OCCURRENCE IS THE DEFINITION, and that is the whole
   selection rule — measured, not guessed. Every one of these
   documents ends with an error summary listing the codes back to
   back, so the final mention is the definitional one; the earlier
   mentions are running-prose REFERENCES (\"[err:FORG0001] is
   raised\", or the inline paragraph that then runs on into an
   example for another 700 characters). Taking the first hit instead
   returned, for FORG0001, a passage about constructor-function
   semantics that never defines the error at all.

   The extraction runs from just after the code to the start of the
   NEXT error code — consecutive in the summary, which is why the
   definitional candidate is also reliably the short one — capped at
   LIMIT characters for occurrences that run on."
  ;; The markup route first: the definition is the paragraph (XSLT
  ;; family) or the appendix entry (XPath/F&O family) carrying the
  ;; code's anchor — a query, not a heuristic over flattened text.
  (unless all
    (dolist (entry (if spec
                       (remove-if-not (lambda (e) (eq (car e) spec)) (spec-files))
                       (spec-files)))
      (let ((answer (%markup-query :error-definition (car entry) :code (string-upcase (string code)))))
        (when (null answer) (return))          ; route unavailable: fall through
        (when (plusp (length answer))
          (return-from error-prose (values answer (car entry)))))))
  (let ((wanted (string-upcase (string code)))
        (results '()))
    (dolist (entry (if spec
                       (remove-if-not (lambda (e) (eq (car e) spec)) (spec-files))
                       (spec-files)))
      (destructuring-bind (key . path) entry
        (let ((text (stripped-text path)))
          (loop with start = 0
                for hit = (search wanted text :start2 start)
                while hit
                do (setf start (+ hit (length wanted)))
                   (when (%code-at-p text hit)
                     (let* ((after (+ hit (length wanted)))
                            (next (%next-code-position text after))
                            (end (min (length text)
                                      (or (and next (min next (+ after limit)))
                                          (+ after limit))))
                            (chunk (%tidy-chunk (subseq text after end))))
                       (when (plusp (length chunk))
                         (pushnew (cons key chunk) results :test #'equal
                                                           :key #'cdr)))))
          (when (and results (not all)) (return)))))
    (setf results (nreverse results))
    (cond
      ((null results) nil)
      (all results)
      ;; LAST definitional candidate — see the docstring on why last,
      ;; and %DEFINITIONAL-P on why filtered. Falling back to the
      ;; plain last keeps the tool from answering NIL when a document
      ;; words an entry unusually; the caller can always ask :all.
      (t (let ((best (or (car (last (remove-if-not #'%definitional-p results
                                                   :key #'cdr)))
                         (car (last results)))))
           (values (cdr best) (car best)))))))

(defun find-prose (substring &key spec (context 700) (limit 4))
  "Windows of prose around each occurrence of SUBSTRING — for reading
   AROUND a concept rather than looking up a code. This is the call
   that answers \"what does the spec actually say about final output
   state?\", which is how the XTDE3530 design was settled.

   Returns a list of (SPEC-KEYWORD . WINDOW), at most LIMIT of them.
   Case-insensitive."
  ;; The markup route first: each hit is the enclosing paragraph-level
  ;; element with its section id, not a character window.
  (let ((structured '()))
    (dolist (entry (if spec
                       (remove spec (spec-files) :key #'car :test-not #'eq)
                       (spec-files)))
      (when (>= (length structured) limit) (return))
      (let ((answer (%markup-query :find (car entry) :text substring)))
        (when (null answer) (return))
        (dolist (line (%split-lines answer))
          (when (and (plusp (length line)) (< (length structured) limit))
            (push (cons (car entry) line) structured)))))
    (when structured
      (return-from find-prose (nreverse structured))))
  (let ((results '()))
    (dolist (entry (if spec
                       (remove spec (spec-files) :key #'car :test-not #'eq)
                       (spec-files)))
      (destructuring-bind (key . path) entry
        (let ((text (stripped-text path)))
          (loop with start = 0
                while (< (length results) limit)
                for hit = (search substring text :start2 start :test #'char-equal)
                while hit
                do (setf start (+ hit (length substring)))
                   (push (cons key
                               (subseq text
                                       (max 0 (- hit (floor context 3)))
                                       (min (length text) (+ hit context))))
                         results)))))
    (nreverse results)))

;;; ===================================================================
;;; The spec-codes.lisp audit — a REPORT, not a gate
;;; ===================================================================

(defun %significant-words (string)
  (let ((words '()) (current (make-string-output-stream)))
    (flet ((flush ()
             (let ((w (string-downcase (get-output-stream-string current))))
               (when (and (> (length w) 3)
                          (not (member w '("that" "this" "with" "from" "when"
                                           "have" "been" "were" "does" "must"
                                           "will" "such" "than" "then" "into"
                                           "error" "dynamic" "static" "type")
                                       :test #'string=)))
                 (push w words)))))
      (loop for c across string
            do (if (alpha-char-p c) (write-char c current) (flush)))
      (flush))
    (remove-duplicates words :test #'string=)))

(defun audit-codes (&key (threshold 1) verbose)
  "Compare src/eval/spec-codes.lisp's one-line descriptions against
   the W3C documents' own ERR sentences, and report the ones worth a
   human look.

   A REPORT, NOT A GATE, deliberately. Our descriptions are
   ABBREVIATIONS by design — \"xsl:map: two entries with the same
   key.\" against the REC's full sentence — so any strict comparison
   would fire constantly on variation that is intended. Gating on it
   would be Deming's funnel: intervening on common-cause noise and
   adding variance. What it CAN do honestly is rank by keyword
   overlap and show the weakest, where a genuinely wrong description
   would sit. THRESHOLD is the overlap count at or below which an
   entry is surfaced.

   Reads spec-codes.lisp as TEXT — this file loads without the engine
   and the audit must not be the thing that breaks that."
  (let* ((path (merge-pathnames "src/eval/spec-codes.lisp" *project-root*))
         (declared '()))
    (unless (probe-file path)
      (format t "~&spec-prose: cannot find ~A~%" path)
      (return-from audit-codes nil))
    (with-open-file (in path :external-format :utf-8)
      (loop for line = (read-line in nil)
            while line
            do (let ((q1 (position #\" line)))
                 (when (and q1 (%code-at-p line (1+ q1)))
                   (let* ((code (subseq line (1+ q1) (+ q1 9)))
                          (d1 (position #\" line :start (+ q1 10)))
                          (d2 (and d1 (position #\" line :start (1+ d1)
                                                     :from-end t))))
                     (when (and d1 d2 (> d2 d1))
                       (push (cons code (subseq line (1+ d1) d2)) declared)))))))
    (setf declared (nreverse declared))
    (let ((missing '()) (weak '()) (checked 0))
      (dolist (entry declared)
        (destructuring-bind (code . ours) entry
          (let ((theirs (error-prose code)))
            (cond
              ((null theirs) (push code missing))
              (t (incf checked)
                 (let* ((a (%significant-words ours))
                        (b (%significant-words theirs))
                        (overlap (length (intersection a b :test #'string=))))
                   (when (<= overlap threshold)
                     (push (list code overlap ours theirs) weak))))))))
      (format t "~&~D codes declared; ~D found in the specs, ~D not~%"
              (length declared) checked (length missing))
      (format t "~&~D with keyword overlap <= ~D (worth a look, NOT failures):~%~%"
              (length weak) threshold)
      (dolist (w (nreverse weak))
        (destructuring-bind (code overlap ours theirs) w
          (format t "  ~A  (overlap ~D)~%    ours:  ~A~%    spec:  ~A~%~%"
                  code overlap ours
                  (if (> (length theirs) 220)
                      (concatenate 'string (subseq theirs 0 220) "…")
                      theirs))))
      (when (and verbose missing)
        (format t "~&Not found in the local specs (XQuery/serialisation ~
                   codes live in documents we do not carry):~%  ~{~A~^ ~}~%"
                missing))
      (values weak missing))))
