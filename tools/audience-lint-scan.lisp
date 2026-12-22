;;;; tools/audience-lint-scan.lisp — the audience lint (internal record of 2026-12-06 design b, built
;;;; by internal record of 2026-12-08; decision of 2026-12-06 gave it its report mode): what the published
;;;; pages say to a reader who does not share the project's history, counted.
;;;; In Lisp since internal record of 2026-12-16, which ratified it against the Perl script it
;;;; replaces (tools/audience-lint.pl, deleted then): the same arguments,
;;;; output and exit codes. The gate label `audience-lint' (tools/audience-lint.lisp)
;;;; runs it in-process.
;;;;
;;;; From a shell:
;;;;   sbcl --noinform --non-interactive --load tools/audience-lint-scan.lisp \
;;;;        --eval '(audience-lint-scan:main)' --end-toplevel-options MODE ROOT [LEDGER]
;;;;   MODE report ROOT          per page, TSV, then the totals
;;;;   MODE summary ROOT         the totals only
;;;;   MODE ledger ROOT          page<TAB>kind-1 count, the ledger form
;;;;   MODE check ROOT LEDGER    exit 1 when a page's kind-1 count grew past
;;;;                             its ledger row, or a page is refused
;;;; From Lisp: (audience-lint-scan:run (list MODE ROOT ...)), which returns
;;;; the exit code, the output and the error output, strings.
;;;;
;;;; ROOT is a tree: the development tree (a git checkout; its tracked files
;;;; are the candidates) or a snapshot's tree (every file under it). THE
;;;; PAGES are the candidates that are .md, .html or .xhtml, less the paths
;;;; tools/public-snapshot.sh's NOT_PUBLISHED names (read from ROOT's own copy
;;;; of the script, so the lint and the snapshot cannot disagree on what
;;;; ships), less test fixtures and the literate tools' examples (internal record of 2026-12-06
;;;; S1's set).
;;;;
;;;; THE KINDS (internal record of 2026-12-06's census, its instruments/kinds.pl patterns):
;;;;   kind 1, internal identifiers: record ids, decision numbers, integration
;;;;     names, host names, worker names, agent model names, branch names,
;;;;     paths into what is not published, the maintainer by name;
;;;;   kind 2, house vocabulary used without explanation: the CORE terms, and
;;;;     the AMBIGUOUS ones (a house sense mixed with an ordinary or a spec
;;;;     sense), reported apart (kind 2a).
;;;; Kinds 3 and 4 (internal concerns, presumed shared history) are a
;;;; reader's judgement, not a word list's: the lint routes pages to a
;;;; reader, it does not judge them. The patterns are Perl's, matched under
;;;; Unicode rules (tools/perl-regex.lisp's :UNICODE), as perl matched the
;;;; decoded pages.
;;;;
;;;; ONLY PROSE IS COUNTED: fenced code, inline code spans, HTML comments and
;;;; (in HTML) code, pre, script and style elements and the tags themselves
;;;; are blanked first. A case name in a code span is an identifier a
;;;; harness reads (decision of 2026-12-06 keeps it), not prose.
;;;;
;;;; THE AUDIENCE of a page (internal record of 2026-12-06 design a) is declared in its first
;;;; lines: in Markdown `<!-- audience: contributor -->', in XHTML
;;;; `<meta name="audience" content="history"/>'; one of user, conformance,
;;;; contributor, history. A page without one takes the audience
;;;; data/audience.tsv gives its path (PREFIX<TAB>AUDIENCE lines, the longest
;;;; prefix wins); a page with neither is a USER page, the strictest. The
;;;; report says each page's audience; check judges every audience alike, by
;;;; growth only (a page's ledger row is its kind-1 count when the ledger was
;;;; written; a page not in the ledger has 0).
;;;;
;;;; LINKED DECISION NUMBERS (internal record of 2026-12-08; decisions of 2026-12-08, 2026-12-08). A decision
;;;; number is allowed in prose only as a link whose text is "decision N" and
;;;; whose target is the rev: URI of register row N at a FULL commit, as
;;;; Markdown [decision N](URI) or HTML <a href="URI">decision N</a>. Such a
;;;; link is not counted when the row exists at that commit in ROOT's git and
;;;; is not marked private="yes"; otherwise it is counted as kind 1 AND
;;;; refused by check whatever the ledger says, by name: UNPINNED (not a
;;;; 40-hex SHA), DANGLING (another repo, path or pointer, an unknown commit,
;;;; no row N), PRIVATE. An unlinked number is counted.
;;;;
;;;; PLACEHOLDERS (internal record of 2026-12-08; decision of 2026-12-08, the standard's rule 7): a note
;;;; to the maintainer or an unresolved marker in prose is counted (the
;;;; report's last column); check REFUSES it on user and conformance pages,
;;;; whatever the ledger, and only reports it on contributor and history
;;;; pages.
;;;;
;;;; MADE (internal record of 2026-12-08; decision of 2026-12-08, the standard's rule 15): every published
;;;; page says how it was made, in its first lines — `<!-- made: hand -->',
;;;; `generated', `ai-drafted' (internal record of 2026-12-08) or `ai-drafted+reviewed' in
;;;; Markdown, `<meta name="made" content="..."/>' in XHTML. check refuses a
;;;; page with none, or another value, by name. A tree states the rule by
;;;; keeping data/made-unmarked.tsv (a page a line): each listed page is
;;;; allowed until it is marked; a listed page that carries one is refused as
;;;; stale. A tree with no such file is not judged.
;;;;
;;;; Exit: 0 (report, summary, ledger; check with no growth and no refusal)
;;;; · 1 check found growth or a refusal · usage: the usage line on the error
;;;; output, exit as perl's die gave it — the errno of the -d or -f test that
;;;; failed (2, no such file), else 255.

(require :asdf)

(require :sb-posix)

(unless (find-package "PERL-REGEX")
  (load (merge-pathnames "perl-regex.lisp"
                         (uiop:pathname-directory-pathname (or *load-truename* *compile-file-truename*)))))

(defpackage #:audience-lint-scan
  (:use #:cl)
  (:export #:run #:main))

(in-package #:audience-lint-scan)

(defparameter *kind-1*
  '(("agent" "\\b(?:Claude|Fable|Opus|Sonnet|Haiku)\\b(?!-)")
    ("branch" "\\b(?:play|local)\\/[a-z0-9][a-z0-9.-]+")
    ("david" "\\bDavid\\b")
    ("decision-no" "\\bdecisions?[ -]\\d{2,4}\\b|\\bdecision-\\d+\\b|\\bd\\d{3,4}\\b(?=[,;) ])" :i)
    ("host" "\\bm4(?:\\.local)?\\b|\\bm5\\b|\\bthe Intel\\b|\\bWSL\\b|\\bthe M5\\b")
    ("integration" "\\bi(?:[1-4]\\d\\d)\\b")
    ("record-id" "\\b(?:plan|ra|ab|inc)-\\d{3,4}\\b")
    ("unpublished-path" "\\.claude/|\\bmemory/(?:narrative|project_|feedback_)|\\bnarrative/[a-z]|\\bCLAUDE\\.md\\b|\\bdocs/rules\\.md\\b|\\bdocs/view/|\\bfeedback_[a-z_]+")
    ("worker" "\\b(?:intel|wsl|the Apple M4 Max machine|the Apple M5 Max machine)-[a-z0-9]{2,5}\\b|\\borchestrator\\b|\\bscene session\\b" :i))
  "Kind 1's sub-kinds, in the report's (sorted) order: (NAME PATTERN [:I]),
   :I for /i. The .pl's patterns, unchanged.")

(defparameter *kind-2*
  '(("gate" "\\b(?:the|a|full|cheap|green|red|landing|part)[- ]gate\\b|\\bgate(?:'s|s| run| check| suite| label|-only)\\b|\\bgated\\b")
    ("booked" "\\bbook(?:ed|ing|s)?\\b(?! ?(?:shelf|keeping))")
    ("lane" "\\blanes?\\b")
    ("ratchet" "\\bratchet(?:s|ed|ing)?\\b")
    ("census" "\\bcensus(?:es)?\\b")
    ("oracle" "\\boracles?\\b")
    ("arm" "\\b(?:falsification |the |an |each |one )arms?\\b|\\barms\\b" :ambiguous)
    ("band" "\\bbands?\\b")
    ("door" "\\bdoors?\\b")
    ("seam" "\\bseams?\\b" :ambiguous)
    ("arc" "\\barcs?\\b")
    ("rung" "\\brungs?\\b")
    ("bucket" "\\bbuckets?\\b")
    ("drain" "\\bdrain(?:s|ed|ing)?\\b")
    ("ledger" "\\bledgers?\\b")
    ("floor/ceiling" "\\b(?:floor|ceiling)s?\\b" :ambiguous)
    ("cold/warm" "\\b(?:cold|warm)(?: image| run| load|ly)?\\b" :ambiguous)
    ("green/red" "\\b(?:went |goes |stays |turned |is |are |was |all )(?:green|red)\\b|\\b(?:green|red)s?\\b(?= (?:gate|run|label|suite))" :ambiguous)
    ("pinned" "\\bpin(?:s|ned|ning)?\\b" :ambiguous)
    ("cell" "\\bcells?\\b")
    ("narrative" "\\bnarratives?\\b")
    ("survey" "\\bsurveys?\\b")
    ("frontier" "\\bfrontiers?\\b")
    ("falsify" "\\bfalsif\\w*")
    ("the record" "\\b(?:the|its|a) (?:process |investigation )?records?\\b")
    ("brief" "\\b(?:the|its|a) brief\\b")
    ("land" "\\b(?:land(?:s|ed|ing)?)\\b(?! ?(?:scape|mark))" :ambiguous)
    ("image" "\\b(?:the|an?|one|pinned|cold|warm|release|development) images?\\b" :ambiguous)
    ("worktree" "\\bworktrees?\\b")
    ("honest" "\\bhonest(?:ly)?\\b")
    ("verdict" "\\bverdicts?\\b")
    ("judgment" "\\bjudg(?:e)?ments?\\b")
    ("substrate" "\\bsubstrates?\\b" :ambiguous)
    ("instrument" "\\binstruments?\\b" :ambiguous)
    ("probe" "\\bprob(?:e|es|ed|ing)\\b" :ambiguous)
    ("label" "\\b(?:the|a|its|gate) labels?\\b|\\blabels?\\b(?= (?:run|green|red))" :ambiguous)
    ("load-bearing" "\\bload-bearing\\b")
    ("scaffold" "\\bscaffold\\w*" :ambiguous)
    ("receptionist" "\\breceptionist\\b")
    ("parity" "\\bparity\\b" :ambiguous)
    ("regime" "\\bregimes?\\b" :ambiguous)
    ("refusal" "\\brefusals?\\b" :ambiguous))
  "Kind 2's terms, every one /i: (NAME PATTERN [:AMBIGUOUS]), :AMBIGUOUS
   for kind 2a. The .pl's patterns and its AMBIGUOUS set, unchanged.")

(defparameter *placeholder*
  "\\[(?:pending|TODO|TBD|to be (?:decided|confirmed))\\]|\\bTODO:|\\bFIXME\\b|\\bTBD\\b|\\bfor (?:the maintainer|[A-Z][a-z]+) to (?:confirm|decide|check)\\b"
  "A placeholder in prose (the .pl's $PH).")

(defvar *compiled* (make-hash-table :test #'equal :synchronized t)
  "(PATTERN . FLAGS) to its compiled regex.")

(defun rx (pattern &rest flags)
  "PATTERN (Perl) compiled under Unicode rules with FLAGS (:CASE-INSENSITIVE
   T, :MULTI-LINE T, :SINGLE-LINE T), once."
  (let ((key (cons pattern flags)))
    (or (gethash key *compiled*)
        (setf (gethash key *compiled*)
              (apply #'perl-regex:compile-perl pattern :rule :unicode flags)))))

(defun count-matches (regex text)
  "How many times REGEX matches in TEXT (perl's () = /RE/g)."
  (length (perl-regex:matches regex text)))

(defun group-of (regex text n)
  "Group N of REGEX's first match in TEXT, or NIL (no match, or the group
   took no part)."
  (let ((m (perl-regex:first-match regex text)))
    (and m (perl-regex:match-group m n text))))

(defun file-type (path)
  "PATH's type by stat (perl's -e, -d, -f): :FILE, :DIRECTORY or :OTHER, or
   (values NIL ERRNO) when it cannot be stat'ed."
  (handler-case
      (case (logand (sb-posix:stat-mode (sb-posix:stat path)) #o170000)
        (#o100000 :file)
        (#o040000 :directory)
        (t :other))
    (sb-posix:syscall-error (e) (values nil (sb-posix:syscall-errno e)))))

(defun decode-utf-8 (octets)
  "OCTETS decoded as perl's :encoding(UTF-8) layer decodes them: each
   well-formed sequence its character; each octet of a malformed one the
   four characters \\xHH (its value in upper-case hex), as perl substitutes."
  (let ((n (length octets)) (i 0))
    (with-output-to-string (out)
      (loop while (< i n)
            do (let* ((b (aref octets i))
                      (len (cond ((< b #x80) 1) ((<= #xC2 b #xDF) 2) ((<= #xE0 b #xEF) 3) ((<= #xF0 b #xF4) 4) (t 0)))
                      (code (and (plusp len) (<= (+ i len) n)
                                 (loop with c = (if (= len 1) b (logand b (ash #xFF (- (1+ len)))))
                                       for k from 1 below len
                                       for x = (aref octets (+ i k))
                                       unless (= (logand x #xC0) #x80) return nil
                                       do (setf c (logior (ash c 6) (logand x #x3F)))
                                       finally (return c)))))
                 (if (and code
                          (case len (3 (>= code #x800)) (4 (<= #x10000 code #x10FFFF)) (t t))
                          (not (<= #xD800 code #xDFFF)))
                     (progn (write-char (code-char code) out) (incf i len))
                     (progn (format out "\\x~2,'0X" b) (incf i))))))))

(defun read-text (path)
  "PATH's text as perl read it through :encoding(UTF-8) (DECODE-UTF-8), or
   NIL when it cannot be read as a file. PATH is a native name: a
   backslash, * or ? in it is itself, not pathname syntax."
  (and (eq (file-type path) :file)
       (handler-case
           (with-open-file (in (sb-ext:parse-native-namestring path) :element-type '(unsigned-byte 8))
             (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8))))
               (decode-utf-8 (subseq v 0 (read-sequence v in)))))
         (error () nil))))

(defun text-lines (text)
  "TEXT's lines as perl reads them, chomped; no empty line after a final
   newline."
  (let ((lines (uiop:split-string text :separator '(#\Newline))))
    (if (and lines (string= (car (last lines)) ""))
        (butlast lines)
        lines)))

(defun star-glob-p (glob path)
  "Whether PATH is GLOB whole, * any run of characters but a newline and
   every other character itself (the .pl's quotemeta'd NOT_PUBLISHED glob
   with \\* made .*)."
  (let ((gn (length glob)) (pn (length path)))
    (labels ((m (g p)
               (cond ((= g gn) (= p pn))
                     ((char= (char glob g) #\*)
                      (loop for k from p to pn
                            thereis (m (1+ g) k)
                            while (and (< k pn) (char/= (char path k) #\Newline))))
                     ((= p pn) nil)
                     (t (and (char= (char glob g) (char path p)) (m (1+ g) (1+ p)))))))
      (m 0 0))))

(defun not-published (root)
  "The globs NOT_PUBLISHED names in ROOT's tools/public-snapshot.sh (the
   first NOT_PUBLISHED='...' at a line's start, a glob a line), or NIL."
  (let ((text (read-text (concatenate 'string root "/tools/public-snapshot.sh"))))
    (when text
      (let ((list (group-of (rx "^NOT_PUBLISHED='(.*?)'" :multi-line t :single-line t) text 1)))
        (and list (remove "" (uiop:split-string list :separator '(#\Newline)) :test #'string=))))))

(defun git-tree-p (root)
  "perl's -e ROOT/.git: ROOT is a git checkout (or worktree)."
  (and (file-type (concatenate 'string root "/.git")) t))

(defun walk-files (root)
  "Every name under ROOT that perl's -f takes (a file, or a symbolic link
   to one), relative to ROOT; a symbolic link to a directory is not entered
   (File::Find's default)."
  (let ((out '()))
    (labels ((walk (abs rel)
               (let ((d (handler-case (sb-posix:opendir abs) (sb-posix:syscall-error () nil))))
                 (when d
                   (unwind-protect
                        (loop for ent = (sb-posix:readdir d)
                              until (sb-alien:null-alien ent)
                              do (let ((name (sb-posix:dirent-name ent)))
                                   (unless (member name '("." "..") :test #'string=)
                                     (let ((a (concatenate 'string abs "/" name))
                                           (r (if rel (concatenate 'string rel "/" name) name)))
                                       (if (handler-case (= (logand (sb-posix:stat-mode (sb-posix:lstat a)) #o170000)
                                                            #o040000)
                                             (sb-posix:syscall-error () nil))
                                           (walk a r)
                                           (when (eq (file-type a) :file) (push r out)))))))
                     (sb-posix:closedir d))))))
      (walk root nil))
    out))

(defun candidates (root)
  "The candidate paths, sorted (perl's sort: code point, UTF-8's byte
   order): a git checkout's tracked files (git ls-files), else every file
   under ROOT."
  (sort (if (git-tree-p root)
            (remove "" (uiop:split-string
                        (uiop:run-program (list "git" "-C" root "ls-files" "-z")
                                          :output :string :external-format :utf-8
                                          :ignore-error-status t)
                        :separator (list (code-char 0)))
                    :test #'string=)
            (walk-files root))
        #'string<))

(defparameter *fixtures*
  '("test/literate/" "tools/literate/experiments/" "xforms/data/" "xforms/substrate/" "web-editor/"
    "test/resource-mirror/")
  "Prefixes of the test fixtures and the literate tools' examples, which are
   no pages (with tools/script-pin-check.xhtml, named whole).")

(defparameter *third-party-copies*
  '("src/net/quic/specs/")
  "Prefixes of third-party documents kept verbatim as a suite's oracle — the
   RFC Editor's HTML of the RFCs published only before RFC XML, which the
   network stack's tests read (internal record of 2026-12-17) — no pages of ours, so no audience,
   no made: marker and nothing of the writing standard to hold them to.")

(defun pages (root)
  "The pages: candidates that are .md, .html or .xhtml, less fixtures and
   less what NOT_PUBLISHED names."
  (let ((globs (not-published root)))
    (remove-if-not
     (lambda (p)
       (and (some (lambda (ext) (uiop:string-suffix-p p ext)) '(".md" ".html" ".xhtml"))
            (notany (lambda (prefix) (uiop:string-prefix-p prefix p)) *fixtures*)
            (notany (lambda (prefix) (uiop:string-prefix-p prefix p)) *third-party-copies*)
            (string/= p "tools/script-pin-check.xhtml")
            (notany (lambda (g) (star-glob-p g p)) globs)))
     (candidates root))))

(defun audience-prefixes (root)
  "ROOT's data/audience.tsv as ((PREFIX . AUDIENCE) ...), longest prefix
   first (a stable sort, as perl's): lines with a tab, not comments."
  (let ((text (read-text (concatenate 'string root "/data/audience.tsv"))))
    (and text
         (stable-sort (loop for line in (text-lines text)
                            unless (or (uiop:string-prefix-p "#" line) (not (find #\Tab line)))
                              collect (let ((tab (position #\Tab line)))
                                        (cons (subseq line 0 tab) (subseq line (1+ tab)))))
                      #'> :key (lambda (entry) (length (car entry)))))))

(defun head (text)
  "TEXT's first 2,000 characters, where the declarations are."
  (subseq text 0 (min 2000 (length text))))

(defun made (text)
  "The page's made: value, or \"\" when it declares none."
  (let ((h (head text)))
    (or (group-of (rx "<!--\\s*made:\\s*(\\S+)\\s*-->" :case-insensitive t) h 1)
        (group-of (rx "<meta\\s+name=\"made\"\\s+content=\"([^\"]*)\"" :case-insensitive t) h 1)
        "")))

(defun audience (page text prefixes)
  "PAGE's audience: its own declaration (lower-cased, as perl's lc), else
   the longest of PREFIXES it begins with, else user."
  (let* ((h (head text))
         (declared (or (group-of (rx "<!--\\s*audience:\\s*([a-z]+)" :case-insensitive t) h 1)
                       (group-of (rx "<meta\\s+name=\"audience\"\\s+content=\"([a-z]+)\"" :case-insensitive t) h 1))))
    (cond (declared (sb-unicode:lowercase declared))
          ((cdr (find-if (lambda (entry) (uiop:string-prefix-p (car entry) page)) prefixes)))
          (t "user"))))

(defparameter *uri*
  "rev:[^\\s()\"<>]*(?:\\([^\\s()\"<>]*\\)[^\\s()\"<>]*)*"
  "A rev: URI in prose (the .pl's $URI): no space, quote or angle bracket,
   parentheses only balanced, one deep.")

(defvar *root*)

(defvar *registers*)

(defvar *refused*)

(defun register-at (sha)
  "docs/decisions/register.xml as *ROOT*'s git holds it at SHA, or NIL (no
   git, no such commit or file); asked once a run per SHA."
  (multiple-value-bind (text found) (gethash sha *registers*)
    (if found
        text
        (setf (gethash sha *registers*)
              (and (git-tree-p *root*)
                   (multiple-value-bind (out err code)
                       (uiop:run-program (list "git" "-C" *root* "show"
                                               (concatenate 'string sha ":docs/decisions/register.xml"))
                                         :output :string :error-output nil :external-format :utf-8
                                         :ignore-error-status t)
                     (declare (ignore err))
                     (and (eql code 0) out)))))))

(defun link-verdict (uri n)
  "NIL when URI is the rev: URI of public register row N at a full commit
   of *ROOT*'s git; else \"dangling\", \"unpinned\" or \"private\"."
  (let ((m (perl-regex:first-match
            (rx (concatenate 'string "^rev:([^@/]+)\\@([^/]+)/docs/decisions/register\\.xml#"
                             "xmlns\\(d=urn:cl-xml-vocabularies:decisions\\)xpointer\\(/d:register/d:row\\[\\@n='(\\d+)'\\]\\)$"))
            uri)))
    (if (not (and m (string= (perl-regex:match-group m 1 uri) "cl-xml-vocabularies")
                  (= (parse-integer (perl-regex:match-group m 3 uri)) (parse-integer n))))
        "dangling"
        (let ((sha (perl-regex:match-group m 2 uri)))
          (if (not (perl-regex:first-match (rx "^[0-9a-f]{40}$") sha))
              "unpinned"
              (let* ((reg (register-at sha))
                     (row (and reg (group-of (rx (concatenate 'string "(<row n=\"" n "\"[\\s>][^>]*)")) reg 1))))
                (cond ((null row) "dangling")
                      ((perl-regex:first-match (rx "\\bprivate=\"yes\"") row) "private")
                      (t nil))))))))

(defun linked (page text)
  "TEXT with each linked decision number taken out of prose: a valid link
   becomes a space; any other keeps its text (\"decision N\", counted) and
   is pushed on *REFUSED* by name. Markdown links first, then HTML anchors,
   as the .pl did."
  (flet ((verdict (uri label n)
           (let ((v (link-verdict uri n)))
             (if (null v)
                 " "
                 (progn (push (format nil "~a: decision ~a ~a" page n v) *refused*)
                        (format nil " ~a " label))))))
    (let* ((md (rx (concatenate 'string "\\[([Dd]ecision (\\d+))\\]\\((" *uri* ")\\)")))
           (html (rx (concatenate 'string "<a\\s[^>]*?href=\"(" *uri* ")\"[^>]*>\\s*([Dd]ecision (\\d+))\\s*</a>")))
           (text (perl-regex:substitute-all
                  md text (lambda (m) (verdict (perl-regex:match-group m 3 text)
                                               (perl-regex:match-group m 1 text)
                                               (perl-regex:match-group m 2 text))))))
      (perl-regex:substitute-all
       html text (lambda (m) (verdict (perl-regex:match-group m 1 text)
                                      (perl-regex:match-group m 2 text)
                                      (perl-regex:match-group m 3 text)))))))

(defun prose (page text)
  "TEXT with all but its prose blanked (each blanked span a space): linked
   decision numbers, HTML comments, and then in HTML the code, pre, script
   and style elements and every tag, in Markdown the fenced blocks and the
   code spans."
  (let ((blank (lambda (m) (declare (ignore m)) " "))
        (text (linked page text)))
    (setf text (perl-regex:substitute-all (rx "<!--.*?-->" :single-line t) text blank))
    (if (uiop:string-suffix-p page "html")
        (progn
          (setf text (perl-regex:substitute-all
                      (rx "<(script|style|pre|code)\\b.*?</\\1>" :case-insensitive t :single-line t) text blank))
          (perl-regex:substitute-all (rx "<[^>]+>") text blank))
        (progn
          (setf text (perl-regex:substitute-all
                      (rx "^(```|~~~).*?^\\1[^\\n]*$" :multi-line t :single-line t) text blank))
          (perl-regex:substitute-all (rx "(`+)(?!`).*?(?<!`)\\1(?!`)" :single-line t) text blank)))))

(defun count-page (root page prefixes)
  "PAGE's counts, a hash table (:audience :made :words :k1 \"1:NAME\" ...
   :k2 :k2a :ph), or NIL when it cannot be read."
  (let ((text (read-text (concatenate 'string root "/" page))))
    (when text
      (let ((c (make-hash-table :test #'equal))
            (s (prose page text)))
        (setf (gethash :audience c) (audience page text prefixes)
              (gethash :made c) (made text)
              (gethash :words c) (count-matches (rx "\\b[A-Za-z][A-Za-z'-]+\\b") s)
              (gethash :k1 c) 0 (gethash :k2 c) 0 (gethash :k2a c) 0)
        (loop for (name pattern i) in *kind-1*
              for n = (count-matches (rx pattern :case-insensitive (and i t)) s)
              do (setf (gethash (concatenate 'string "1:" name) c) n)
                 (incf (gethash :k1 c) n))
        (setf (gethash :ph c) (count-matches (rx *placeholder*) s))
        (loop for (nil pattern ambiguous) in *kind-2*
              do (incf (gethash (if ambiguous :k2a :k2) c)
                       (count-matches (rx pattern :case-insensitive t) s)))
        c))))

(defun perl-number (string)
  "STRING as perl's numeric context reads it: leading space, then a sign,
   digits and a fraction, as far as they go; 0 for NIL or nothing numeric."
  (if (null string)
      0
      (let* ((s (string-left-trim '(#\Space #\Tab #\Newline #\Return #\Page) string))
             (end (or (position-if-not (lambda (c) (or (digit-char-p c) (find c "+-."))) s) (length s)))
             (m (perl-regex:first-match (rx "^[+-]?(?:\\d+\\.?\\d*|\\.\\d+)") (subseq s 0 end))))
        (if m
            (let ((num (subseq s 0 (perl-regex:match-end m))))
              (if (find #\. num)
                  (let ((*read-default-float-format* 'double-float))
                    (coerce (let ((*read-eval* nil))
                              (read-from-string (concatenate 'string (if (char= (char num 0) #\.) "0" "") num "d0")))
                            'double-float))
                  (parse-integer num)))
            0))))

(defun check-mode (out pages counts root ledger)
  "check: each page's kind-1 count against LEDGER, then the refusals
   (decision links met while counting, placeholders on user and
   conformance pages, made markers when ROOT keeps data/made-unmarked.tsv);
   the exit code."
  (let ((rows (make-hash-table :test #'equal))
        (unmarked (make-hash-table :test #'equal)))
    (dolist (line (text-lines (or (read-text ledger) "")))
      (unless (uiop:string-prefix-p "#" line)
        (let ((tab (position #\Tab line)))
          (setf (gethash (if tab (subseq line 0 tab) line) rows)
                (and tab (let ((rest (subseq line (1+ tab))))
                           (subseq rest 0 (position #\Tab rest))))))))
    (flet ((k1 (p) (gethash :k1 (gethash p counts)))
           (row (p) (perl-number (gethash p rows))))
      (let ((grew (remove-if-not (lambda (p) (> (k1 p) (row p))) pages))
            (refused (reverse *refused*)))
        (setf refused
              (append refused
                      (loop for p in pages
                            for c = (gethash p counts)
                            when (and (plusp (gethash :ph c))
                                      (member (gethash :audience c) '("user" "conformance") :test #'string=))
                              collect (format nil "~a: ~d placeholder(s) on a ~a page" p (gethash :ph c) (gethash :audience c)))))
        (let ((listed (read-text (concatenate 'string root "/data/made-unmarked.tsv"))))
          (when listed
            (dolist (line (text-lines listed))
              (unless (uiop:string-prefix-p "#" line)
                (let ((p (subseq line 0 (position #\Tab line))))
                  (when (plusp (length p)) (setf (gethash p unmarked) t)))))
            (setf refused
                  (append refused
                          (loop for p in pages
                                for m = (gethash :made (gethash p counts))
                                for listed-p = (gethash p unmarked)
                                when (and (string= m "") (not listed-p))
                                  collect (format nil "~a: no made: marker (hand, generated, ai-drafted or ai-drafted+reviewed)" p)
                                else when (and (string/= m "")
                                               (not (member m '("hand" "generated" "ai-drafted" "ai-drafted+reviewed") :test #'string=)))
                                       collect (format nil "~a: made: ~a is not hand, generated, ai-drafted or ai-drafted+reviewed" p m)
                                else when (and (string/= m "") listed-p)
                                       collect (format nil "~a: made: ~a, so its line in data/made-unmarked.tsv is stale (take it out)" p m))))))
        (format out "audience-lint check: ~d pages, ~d within the ledger, ~d grew, ~d refused (decision links, placeholders, made markers)~%"
                (length pages) (- (length pages) (length grew)) (length grew) (length refused))
        (dolist (p grew)
          (format out "  GREW ~a: ~d kind-1 hit(s), ledger ~d~%" p (k1 p) (truncate (row p))))
        (dolist (r refused) (format out "  REFUSED ~a~%" r))
        (if (or grew refused) 1 0)))))

(defun totals-mode (out pages counts report)
  "report (REPORT true: a row per page first) and summary: the totals, by
   kind, sub-kind and audience."
  (let* ((keys (append (list :words :k1 :k2 :k2a)
                       (mapcar (lambda (k) (concatenate 'string "1:" (first k))) *kind-1*)))
         (total (make-hash-table :test #'equal))
         (on-pages (make-hash-table :test #'equal))
         (by-audience (make-hash-table :test #'equal)))
    (dolist (p pages)
      (let* ((c (gethash p counts))
             (a (gethash :audience c))
             (at (or (gethash a by-audience) (setf (gethash a by-audience) (make-hash-table :test #'equal)))))
        (incf (gethash :pages at 0))
        (dolist (k keys)
          (let ((v (gethash k c 0)))
            (incf (gethash k total 0) v)
            (incf (gethash k at 0) v)
            (when (and (plusp v) (not (eq k :words))) (incf (gethash k on-pages 0)))))))
    (when report
      (format out "~{~a~^	~}~%" (append '("page" "audience" "words" "k1" "k2" "k2a")
                                    (mapcar (lambda (k) (concatenate 'string "1:" (first k))) *kind-1*)
                                    '("placeholder")))
      (dolist (p pages)
        (let ((c (gethash p counts)))
          (format out "~{~a~^	~}~%"
                  (append (list p (gethash :audience c))
                          (mapcar (lambda (k) (gethash k c 0)) keys)
                          (list (gethash :ph c)))))))
    (flet ((tot (k) (gethash k total 0))
           (on (k) (gethash k on-pages 0)))
      (format out "# pages ~d, words ~d~%" (length pages) (tot :words))
      (format out "# kind 1: ~d hits on ~d pages; kind 2 core: ~d on ~d pages; kind 2 ambiguous: ~d on ~d pages~%"
              (tot :k1) (on :k1) (tot :k2) (on :k2) (tot :k2a) (on :k2a))
      (format out "# kind 1 by sub-kind: ~{~a~^, ~}~%"
              (mapcar (lambda (k) (let ((key (concatenate 'string "1:" (first k))))
                                    (format nil "~a ~d on ~d" (first k) (tot key) (on key))))
                      *kind-1*)))
    (dolist (a (sort (loop for a being the hash-keys of by-audience collect a) #'string<))
      (let ((at (gethash a by-audience)))
        (format out "# audience ~a: ~d pages, kind 1 ~d, kind 2 core ~d, ambiguous ~d~%"
                a (gethash :pages at) (gethash :k1 at 0) (gethash :k2 at 0) (gethash :k2a at 0))))
    0))

(defun usage-code (mode root ledger)
  "NIL when MODE, ROOT and LEDGER are usage; else the exit code perl's die
   gave: the errno of the -d ROOT or -f LEDGER stat that failed, else 255
   (no stat failed, or the path is there but of the wrong type)."
  (let ((errno 0))
    (flet ((is (path type)
             (multiple-value-bind (found e) (file-type path)
               (when e (setf errno e))
               (eq found type))))
      (if (and mode (member mode '("report" "summary" "ledger" "check") :test #'string=)
               root (is root :directory)
               (or (string/= mode "check") (and ledger (is ledger :file))))
          nil
          (if (plusp errno) errno 255)))))

(defun run (args)
  "The lint, as the command line runs it, ARGS its arguments (MODE ROOT
   [LEDGER], strings): (values EXIT-CODE OUTPUT ERROR-OUTPUT)."
  (destructuring-bind (&optional mode root ledger &rest more) args
    (declare (ignore more))
    (let ((code (usage-code mode root ledger)))
      (when code
        (return-from run
          (values code "" (format nil "usage: audience-lint-scan.lisp report|summary|ledger ROOT | check ROOT LEDGER~%")))))
    (let* ((*root* root)
           (*registers* (make-hash-table :test #'equal))
           (*refused* '())
           (prefixes (audience-prefixes root))
           (counts (make-hash-table :test #'equal))
           (pages (loop for p in (pages root)
                        for c = (count-page root p prefixes)
                        when c collect p and do (setf (gethash p counts) c))))
      (with-output-to-string (out)
        (let ((code (cond ((string= mode "ledger")
                           (format out "# tools/audience-lint-scan.lisp ledger: page<TAB>kind-1 prose hits~%")
                           (dolist (p pages) (format out "~a	~d~%" p (gethash :k1 (gethash p counts))))
                           0)
                          ((string= mode "check") (check-mode out pages counts root ledger))
                          (t (totals-mode out pages counts (string= mode "report"))))))
          (return-from run (values code (get-output-stream-string out) "")))))))

(defun main ()
  "The command line: RUN over the arguments after --end-toplevel-options,
   its output to standard output as UTF-8, its error output to standard
   error, its code the exit code."
  ;; an error the run did not expect exits 255 (perl's die), never 1, a finding
  (multiple-value-bind (code output error-output)
      (handler-case (run (uiop:command-line-arguments))
        (error (e)
          (format *error-output* "audience-lint: ~a~%" e)
          (finish-output *error-output*)
          (uiop:quit 255)))
    (let ((out (sb-sys:make-fd-stream 1 :output t :external-format :utf-8 :buffering :full)))
      (write-string output out)
      (finish-output out))
    (write-string error-output *error-output*)
    (finish-output *error-output*)
    (uiop:quit code)))
