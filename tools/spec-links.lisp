;;;; tools/spec-links.lisp — the layered spec link (internal record of 2026-12-02, decision of 2026-12-02).
;;;;
;;;; A verified quote is held twice. THE DURABLE KEY, internal: the spec
;;;; copy's key and digest, an XPath into the tracked copy selecting the
;;;; smallest element whose text holds the quote, and a hash of the quote
;;;; as the copy spells it (whitespace collapsed). THE PUBLIC LINK, for a
;;;; stranger: the canonical URL (data/spec-cache.sexp), the nearest id the
;;;; spec itself carries at or above the quote, and a URL Fragment Text
;;;; Directive for the exact sentence (WICG, `#:~:text=' — percent-encoded,
;;;; the start,end form for a long quote, prefix-,/,-suffix context where
;;;; the text repeats in the page). Never a link to our own copy.
;;;;
;;;; THE POPULATION is what the project already verifies: each fragment
;;;; citation with a curly-quoted title that citation-targets' JUDGE-FRAGMENT
;;;; finds :RESOLVED over spec-cohesion's index, and each declared spec
;;;; rule's quote (src/eval/spec-rules.lisp), which spec-rule-conformance
;;;; finds in its document. WIDENED (internal record of 2026-12-02, decision of 2026-12-02) from src/
;;;; to the living text of tools/, test/ and docs/ (WIDENED-EDGES), each
;;;; citation judged first by the same JUDGE-FRAGMENT; one that does not
;;;; resolve is a classed row with its verdict. The project's own
;;;; docs/techniques/ pages are keys too, doc-PAGE (tools/doc-copies.lisp),
;;;; read through their tracked XHTML form. A citation's title is matched to its target with
;;;; every whitespace removed (citation-targets' SQUEEZE); the quote held
;;;; here is the copy's own spelling of that span, so SQUEEZE of the quote is
;;;; SQUEEZE of the title, and that is how a citation finds its row.
;;;;
;;;; GENERATE writes data/spec-links.sexp; test/spec-links-tests.lisp (label
;;;; spec-links) holds every row against the copies and the citations, so the
;;;; public link and the durable key cannot disagree. A population entry no
;;;; key can be made for is a row too, with its :CLASS (why), never dropped.
;;;;
;;;; RESTRICTED SOURCES (decision of 2026-12-10, internal record of 2026-12-10). A source whose tracked
;;;; terms forbid publishing its text (RESTRICTED-KEY-P: the Unicode
;;;; Standard) is cited, described in our own words and cautioned in
;;;; published code; its words are kept in docs/restricted-quotations/*.md
;;;; under the code site each serves, which the published snapshot drops.
;;;; Those citations are population like any other, verified alike; WRITE-TABLE
;;;; puts their rows in docs/restricted-quotations/spec-links.sexp, and
;;;; RESTRICTED-SITE-PROBLEMS holds quotation and code site to each other.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (load (merge-pathnames "load-without-reload.lisp"
                         #.(or *compile-file-truename* *load-truename*))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SPEC-COPIES")
    (load-without-reload:load-without-reload "cl-xml-vocabularies/spec-copies")))

(defpackage #:spec-links
  (:use #:cl)
  (:export #:generate #:write-table #:read-table #:table-path #:population
           #:make-row #:row-problems #:text-directive #:decode-directive
           #:quote-hash #:copy-digest #:squeeze #:collapse #:ensure-tools
           #:*copy-overrides* #:copy-path #:public-link #:turtle #:widened-edges
           #:restricted-key-p #:restricted-table-path #:read-all-tables
           #:restricted-entries #:restricted-site-problems))

(in-package #:spec-links)

(defun sym (name package)
  "NAME in PACKAGE, or NIL — every engine and tool call goes through this,
   so the file loads cold."
  (let ((p (find-package package))) (and p (find-symbol name p))))

(defun call (name package &rest args)
  (apply (or (sym name package) (error "spec-links: ~A::~A is not loaded" package name)) args))

(defun root () (asdf:system-source-directory :cl-xml-vocabularies))

(defun ensure-tools ()
  "Load what the population and the copies are read through, when absent:
   spec-cohesion (the citation index), tools/spec-queries.lisp (the copies,
   POINTER, EVALUATE) and tools/citation-target-check.lisp (JUDGE-FRAGMENT),
   and the engine parts JUDGE-FRAGMENT abstains without (XSLT, XPointer) —
   an abstaining judge would shrink the population, not fail it."
  (dolist (pair '(("CL-XML-VOCABULARIES/XSLT" . "cl-xml-vocabularies/xslt")
                  ("CL-XML-VOCABULARIES/XPOINTER" . "cl-xml-vocabularies/xpointer")))
    (unless (sym (if (search "XSLT" (car pair)) "TRANSFORM-TO-STRING" "RESOLVE-POINTER-STRING") (car pair))
      (load-without-reload:load-without-reload (cdr pair))))
  (unless (find-package "CL-XML-VOCABULARIES/SPEC-COHESION")
    (load-without-reload:load-without-reload "cl-xml-vocabularies/spec-cohesion"))
  (dolist (pair '(("DOC-COPIES" . "tools/doc-copies.lisp")
                  ("SPEC-QUERIES" . "tools/spec-queries.lisp")
                  ("CITATION-TARGETS" . "tools/citation-target-check.lisp")))
    (unless (find-package (car pair))
      (load (merge-pathnames (cdr pair) (root))))))

;;; ------------------------------------------------------------------
;;; Text: the copy's whitespace, the citation's squeeze, the hashes
;;; ------------------------------------------------------------------

(defun ws-p (c) (member c '(#\Space #\Tab #\Newline #\Return #\Page)))

(defun collapse (s)
  "Runs of whitespace to one space, trimmed — spec-queries'
   COLLAPSE-WHITESPACE, the form a quote is held and hashed in."
  (let ((out (make-string-output-stream)) (pending nil) (started nil))
    (loop for c across s
          do (if (ws-p c)
                 (setf pending started)
                 (progn (when pending (write-char #\Space out))
                        (setf pending nil started t)
                        (write-char c out))))
    (get-output-stream-string out)))

(defun squeeze (s)
  "S with every whitespace character removed — citation-targets' form for
   matching a title to its target."
  (remove-if #'ws-p s))

(defun locate (squeezed text)
  "The span of TEXT whose whitespace-free form is SQUEEZED, as (values
   START END), or NIL: the citation's title found in the copy's spelling."
  (let* ((at (loop for i from 0 below (length text) unless (ws-p (char text i)) collect i))
         (index (coerce at 'vector))
         (bare (map 'string (lambda (i) (char text i)) index))
         (hit (and (plusp (length squeezed)) (search squeezed bare))))
    (when hit
      (values (aref index hit) (1+ (aref index (+ hit (length squeezed) -1)))))))

(defun hex (octets &optional (digits 16))
  (subseq (format nil "~(~{~2,'0x~}~)" (coerce octets 'list)) 0 digits))

(defun quote-hash (quote)
  "The first 16 hex digits of the SHA-256 of QUOTE's UTF-8 (QUOTE already
   COLLAPSEd) — the quote's identity in the durable key."
  (hex (call "DIGEST-SEQUENCE" "IRONCLAD" :sha256
             (sb-ext:string-to-octets quote :external-format :utf-8))))

(defvar *digests* (make-hash-table :test 'equal) "Namestring -> COPY-DIGEST, per image.")

(defun copy-digest (path)
  "The first 16 hex digits of PATH's SHA-256 — the copy's version in the
   durable key (data/spec-cache.sexp holds the whole digest of a seeded
   copy; a held revision has none there)."
  (let ((name (namestring path)))
    (or (gethash name *digests*)
        (setf (gethash name *digests*) (hex (call "DIGEST-FILE" "IRONCLAD" :sha256 path))))))

(defun pct (s)
  "S percent-encoded for a text directive: its UTF-8 octets, every one but
   an ASCII letter, digit, `.', `_' or `~' as %XX — so `-', `,' and `&',
   the directive's own delimiters, are always encoded (URL Fragment Text
   Directives, the syntax's percent-encoding)."
  (with-output-to-string (o)
    (loop for b across (sb-ext:string-to-octets s :external-format :utf-8)
          do (if (or (<= 48 b 57) (<= 65 b 90) (<= 97 b 122) (member b '(46 95 126)))
                 (write-char (code-char b) o)
                 (format o "%~2,'0X" b)))))

(defun unpct (s)
  "PCT's inverse: %XX sequences to octets, the octets read as UTF-8."
  (let ((octets (make-array (length s) :element-type '(unsigned-byte 8) :fill-pointer 0)))
    (loop with i = 0
          while (< i (length s))
          do (if (and (char= (char s i) #\%) (<= (+ i 3) (length s)))
                 (progn (vector-push (parse-integer s :start (1+ i) :end (+ i 3) :radix 16) octets)
                        (incf i 3))
                 (progn (vector-push (char-code (char s i)) octets)
                        (incf i))))
    (sb-ext:octets-to-string (coerce octets '(simple-array (unsigned-byte 8) (*)))
                             :external-format :utf-8)))

(defun text-directive (&key prefix start end suffix)
  "The directive `text=[PREFIX-,]START[,END][,-SUFFIX]', each part PCT-encoded."
  (format nil "text=~@[~A-,~]~A~@[,~A~]~@[,-~A~]"
          (and prefix (pct prefix)) (pct start) (and end (pct end)) (and suffix (pct suffix))))

(defun decode-directive (link)
  "LINK's text directive as a plist (:PREFIX :START :END :SUFFIX), each
   decoded, or NIL when LINK carries none — read back from the link
   itself, so the cell judges what a browser is handed."
  (let ((at (search ":~:text=" link)))
    (when at
      (let* ((body (subseq link (+ at 8)))
             (parts (loop with s = 0
                          for c = (position #\, body :start s)
                          collect (subseq body s c)
                          while c do (setf s (1+ c))))
             (prefix (and (> (length parts) 1)
                          (let ((p (first parts)))
                            (and (plusp (length p)) (char= (char p (1- (length p))) #\-)
                                 (pop parts) (subseq p 0 (1- (length p)))))))
             (suffix (and (> (length parts) 1)
                          (let ((p (car (last parts))))
                            (and (plusp (length p)) (char= (char p 0) #\-)
                                 (setf parts (butlast parts)) (subseq p 1))))))
        (list :prefix (and prefix (unpct prefix))
              :start (unpct (first parts))
              :end (and (second parts) (unpct (second parts)))
              :suffix (and suffix (unpct suffix)))))))

(defvar *copy-overrides* '()
  "(KEY . PATHNAME) pairs read in place of KEY's tracked copy — the planted
   drift (test/spec-links-tests.lisp edits one quoted sentence in a scratch
   copy and judges its rows against it). Empty in every real run.")

(defun copy-path (key)
  "The copy KEY is read from: its override, else spec-queries'
   DOCUMENT-PATH (which signals SPEC-COPIES' COPY-ABSENT for a copy this
   tree lacks, internal record of 2026-12-01)."
  (or (cdr (assoc key *copy-overrides* :test #'string-equal))
      (values (call "DOCUMENT-PATH" "SPEC-QUERIES" key))))

(defvar *documents* (make-hash-table :test 'equal)
  "Namestring -> the raw parse of a copy, per image.")

(defun document (key)
  "KEY's copy, parsed raw (as tracked) — the tree every XPath of the key is
   written against and evaluated on."
  (let ((path (namestring (copy-path key))))
    (or (gethash path *documents*)
        (setf (gethash path *documents*)
              (call "SCAFFOLD-PARSE" "CL-XML-VOCABULARIES/DOM" (pathname path))))))

(defun dom (name &rest args) (apply #'call name "CL-XML-VOCABULARIES/DOM" args))

(defun node-key (node)
  "NODE's identity: a scaffold slice node is made afresh on each access, so
   two accesses of one node are not EQ — (its document . its index) is the
   identity, compared by EQUAL; any other node is itself."
  (let ((p (sym "SLICE-NODE-P" "CL-XML-VOCABULARIES/DOM")))
    (if (and p (funcall p node))
        (cons (funcall (sym "SN-DOCUMENT" "CL-XML-VOCABULARIES/DOM") node)
              (funcall (sym "SN-INDEX" "CL-XML-VOCABULARIES/DOM") node))
        node)))

(defun element-p (node) (and node (eq (dom "NODE-TYPE" node) :element)))

(defun id-of (node)
  "NODE's id attribute's value (an unprefixed `id'), or NIL."
  (when (element-p node)
    (loop for a in (dom "ATTRIBUTES" node)
          when (and (string= (dom "LOCAL-NAME" a) "id")
                    (member (dom "NAMESPACE-URI" a) '(nil "") :test #'equal))
            return (dom "STRING-VALUE" a))))

(defvar *texts* (make-hash-table :test 'equal)
  "NODE-KEY -> (COLLAPSED . SQUEEZED) string-value; GENERATE clears it per
   copy.")

(defun texts (node)
  (let ((k (node-key node)))
    (or (gethash k *texts*)
        (setf (gethash k *texts*)
              (let ((c (collapse (dom "STRING-VALUE" node)))) (cons c (squeeze c)))))))

(defun holds-p (node squeezed) (search squeezed (cdr (texts node))))

(defun bearer (start squeezed)
  "The smallest element whose text holds SQUEEZED, near START: climb from
   START to the first ancestor-or-self holding it, then descend through the
   first element child holding it until none does. NIL when no ancestor of
   START holds it (the title matched only where the raw copy does not put
   it: a section's semantic text)."
  (let ((scope (loop for n = start then (dom "PARENT-NODE" n)
                     while n
                     when (holds-p n squeezed) return n)))
    (when scope
      (loop (let ((child (find-if (lambda (c) (holds-p c squeezed))
                                  (dom "ELEMENT-CHILDREN" scope))))
              (if child (setf scope child) (return scope)))))))

(defun carried-heading (node squeezed)
  "The heading whose id NODE carries BEFORE it, when that heading holds
   SQUEEZED: NODE an EMPTY <a id> whose next element sibling is an h1-h6 —
   specs/to-semantic-xhtml.xsl's `empty-anchor-before' carrier row,
   MediaWiki's (OWL 2 Profiles: `<a id=\"OWL_2_RL\"/><h2>…4 OWL 2 RL…</h2>').
   Such a bearer holds no text, so BEARER climbs from it to the body and takes
   the quote's first occurrence there — the table of contents (internal record of 2026-12-08's F6,
   the row that linked #toctitle). The quote is looked for in that heading
   first (internal record of 2026-12-09, decision of 2026-12-09); NIL for any other NODE."
  (when (and (element-p node)
             (string= (dom "LOCAL-NAME" node) "a")
             (string= (car (texts node)) ""))
    (let* ((sibs (dom "ELEMENT-CHILDREN" (dom "PARENT-NODE" node)))
           (next (second (member (node-key node) sibs
                                 :key #'node-key :test #'equal))))
      (when (and next
                 (member (dom "LOCAL-NAME" next) '("h1" "h2" "h3" "h4" "h5" "h6") :test #'string=)
                 (holds-p next squeezed))
        next))))

(defvar *ids* (make-hash-table :test 'equal)
  "A document's NODE-KEY -> (id -> how many elements carry it).")

(defun unique-id (node doc)
  "NODE's id when exactly one element of DOC carries it — an anchor
   `//*[@id=…]' selects one node — else NIL."
  (let ((id (id-of node))
        (index (or (gethash (node-key doc) *ids*)
                   (setf (gethash (node-key doc) *ids*)
                         (let ((h (make-hash-table :test 'equal)))
                           (labels ((walk (n)
                                      (let ((i (id-of n))) (when i (incf (gethash i h 0))))
                                      (mapc #'walk (dom "ELEMENT-CHILDREN" n))))
                             (walk doc))
                           h)))))
    (and id (= 1 (gethash id index 0)) id)))

(defun xpath-literal (s)
  (if (find #\' s) (format nil "\"~A\"" s) (format nil "'~A'" s)))

(defun xpath-of (node doc)
  "An XPath selecting NODE alone in DOC, from the id nearest at or above it
   (NEAREST-ID), as (values XPATH ID): `//*[@id='I']', up to the ancestor
   that element shares with NODE (`ancestor::*[K]'), then one `*:NAME[N]'
   step a level down to NODE (N counting same-named element siblings, any
   namespace — so the path reads without a namespace context). A spec puts
   its ids on headings' anchors more than on the sections round them, so
   the path climbs from the anchor rather than descending from a section;
   with no id before NODE, it starts at the document element."
  (labels ((step-of (n)
             (let ((name (dom "LOCAL-NAME" n))
                   (sibs (dom "ELEMENT-CHILDREN" (dom "PARENT-NODE" n))))
               (format nil "*:~A[~D]" name
                       (1+ (count-if (lambda (s) (string= (dom "LOCAL-NAME" s) name))
                                     (subseq sibs 0 (position (node-key n) sibs :key #'node-key :test #'equal)))))))
           (ancestry (n)
             ;; N and its element ancestors, N first
             (loop for a = n then (dom "PARENT-NODE" a) while (element-p a) collect a))
           (steps (from to)
             ;; the child steps from FROM (an ancestor-or-self of TO) down to TO
             (loop for a in (ancestry to)
                   until (equal (node-key a) (node-key from))
                   collect (step-of a) into s
                   finally (return (reverse s)))))
    (multiple-value-bind (e id) (nearest-id node doc)
      (if (null e)
          (format nil "/~{~A~^/~}" (steps nil node))
          (let* ((up (ancestry e))
                 (shared (find-if (lambda (a) (member (node-key a) up :key #'node-key :test #'equal))
                                  (ancestry node)))
                 (k (position (node-key shared) up :key #'node-key :test #'equal)))
            (values (format nil "//*[@id=~A]~:[/ancestor::*[~D]~;~*~]~{/~A~}"
                            (xpath-literal id) (zerop k) k (steps shared node))
                    id))))))

(defun nearest-id (node doc)
  "The element carrying a unique id nearest at or above NODE in document
   order — NODE itself, else the last such element before it (a heading's
   `a', a preceding paragraph's, an ancestor's): the id the spec itself
   carries nearest the quote, which the public link names and the XPath
   starts from. (values ELEMENT ID), or NIL when nothing before NODE has
   one. Walked backwards from NODE: each preceding sibling's subtree in
   reverse document order, then the parent.

   A HEADING'S OWN ID ON A CHILD <a> (internal record of 2026-12-08, decision of 2026-12-08): the
   XHTML Recommendations spell a heading's anchor `<h2><a id=\"x\"/>2 …</h2>'
   or `<h3><a id=\"x\">2.3.1. …</a></h3>', so when the quote's bearer is the
   heading its id is INSIDE it, and the walk above, which looks at NODE
   and what precedes it, took a neighbour's: json-result-object linked as
   #introduction (internal record of 2026-12-08's F9). NODE a heading with no id of its own,
   its first child <a> carrying a unique id is the one."
  (when (and (element-p node) (null (unique-id node doc))
             (member (dom "LOCAL-NAME" node) '("h1" "h2" "h3" "h4" "h5" "h6") :test #'string=))
    (let ((a (find-if (lambda (c) (and (string= (dom "LOCAL-NAME" c) "a") (unique-id c doc)))
                      (dom "ELEMENT-CHILDREN" node))))
      (when a (return-from nearest-id (values a (unique-id a doc))))))
  (labels ((last-in (n)
             ;; the last element with a unique id in N's subtree, doc order
             (dolist (c (reverse (dom "ELEMENT-CHILDREN" n)))
               (let ((hit (last-in c))) (when hit (return-from last-in hit))))
             (and (unique-id n doc) n)))
    (loop for n = node then parent
          for parent = (dom "PARENT-NODE" n)
          do (when (unique-id n doc) (return (values n (unique-id n doc))))
             (unless (element-p parent) (return nil))
             (let* ((sibs (dom "ELEMENT-CHILDREN" parent))
                    (before (subseq sibs 0 (position (node-key n) sibs :key #'node-key :test #'equal))))
               (dolist (s (reverse before))
                 (let ((hit (last-in s)))
                   (when hit (return-from nearest-id (values hit (unique-id hit doc))))))))))

(defun page-root (doc)
  "The element a browser's search covers, approximately: the copy's body,
   its document element when it has none."
  (let ((root (find-if #'element-p (dom "CHILD-NODES" doc))))
    (or (find-if (lambda (c) (string-equal (dom "LOCAL-NAME" c) "body"))
                 (dom "ELEMENT-CHILDREN" root))
        root)))

(defun page-text (doc)
  "The text a browser searches, approximately: PAGE-ROOT's, whitespace
   collapsed."
  (car (texts (page-root doc))))

(defvar *offsets* (make-hash-table :test 'equal)
  "A document's NODE-KEY -> (an element's NODE-KEY -> how much of PAGE-TEXT
   precedes it); GENERATE clears it per copy.")

(defun page-offset (node doc)
  "Where NODE's text (TEXTS, collapsed) begins in DOC's PAGE-TEXT: placed by
   NODE itself, not by where that text first occurs — a heading repeated
   verbatim in the contents first occurs there (internal record of 2026-12-09's F5; internal record of 2026-12-09).
   One walk of PAGE-ROOT's text nodes per copy, collapsing as COLLAPSE
   does, notes how much page text precedes each element; NODE's text then
   begins there or one space later. NIL when NODE is outside PAGE-ROOT or
   its text is not found where the walk places it."
  (let* ((page (page-text doc))
         (index (or (gethash (node-key doc) *offsets*)
                    (setf (gethash (node-key doc) *offsets*)
                          (let ((h (make-hash-table :test 'equal)) (len 0) (pending nil) (started nil))
                            (labels ((walk (n)
                                       (case (dom "NODE-TYPE" n)
                                         (:text (loop for c across (dom "STRING-VALUE" n)
                                                      do (if (ws-p c)
                                                             (setf pending started)
                                                             (progn (when pending (incf len))
                                                                    (setf pending nil started t)
                                                                    (incf len)))))
                                         (:element (setf (gethash (node-key n) h) len)
                                                   (mapc #'walk (dom "CHILD-NODES" n))))))
                              (walk (page-root doc)))
                            h))))
         (len (gethash (node-key node) index))
         (text (car (texts node))))
    (when len
      (find-if (lambda (at) (and (<= (+ at (length text)) (length page))
                                 (string= text page :start2 at :end2 (+ at (length text)))))
               (list len (1+ len))))))

(defun xpath-node (xpath doc)
  "The first node XPATH selects in DOC, evaluated as spec-queries' EVALUATE
   evaluates it (the document's vocabulary the default element namespace),
   or NIL — the node a row's durable key names, so its place in the page is
   read where the row was made (PAGE-OFFSET)."
  (let ((v (progv (list (sym "*DEFAULT-ELEMENT-NAMESPACE*" "CL-XML-VOCABULARIES/DOM"))
               (list (call "DOCUMENT-VOCABULARY" "SPEC-QUERIES" doc))
             (call "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL" xpath
                   :environment (call "ENVIRONMENT-FOR" "SPEC-QUERIES" doc)))))
    (if (listp v) (first v) v)))

(defun occurrences (needle hay)
  "How many times NEEDLE occurs in HAY ignoring case, as a text directive
   matches — counted to 2, which is all a uniqueness test needs."
  (loop with n = 0 and from = 0
        for at = (search needle hay :start2 from :test #'char-equal)
        while (and at (< n 2))
        do (incf n) (setf from (1+ at))
        finally (return n)))

(defun words (s)
  (loop with start = 0
        for sp = (position #\Space s :start start)
        for w = (subseq s start sp)
        when (plusp (length w)) collect w
        while sp do (setf start (1+ sp))))

(defparameter +long-words+ 12
  "A quote of more words than this is linked in the start,end form, its
   first and last few words — a long exact string breaks on any difference
   inside it the copy does not show (a soft hyphen, a reflowed list).")

(defun join (words) (format nil "~{~A~^ ~}" words))

(defun directive-parts (quote text qs qe page &optional (bearer-at (search text page)))
  "The text directive's parts for QUOTE, which is TEXT (its bearer's text)
   from QS to QE, in a page whose text is PAGE, as a plist (:PREFIX :START
   :END :SUFFIX :AMBIGUOUS). A browser highlights the FIRST match in
   document order (URL Fragment Text Directives, the WICG draft), so the
   question is always whether a candidate's first occurrence in PAGE
   (ignoring case) is the quote's own, at AT — BEARER-AT, where the bearer
   NODE's text sits in PAGE (MAKE-ROW passes PAGE-OFFSET), plus QS. Not
   where that text first occurs: a heading repeated verbatim in the
   contents first occurs there, and its directive highlighted the contents
   (internal record of 2026-12-09's F5; internal record of 2026-12-09). With BEARER-AT NIL, whether the candidate
   occurs once. A quote of more than +LONG-WORDS+ words is START
   (its first words, four to ten, the fewest whose first occurrence is the
   quote's) and END (its last words, as many as make END's first occurrence
   after START the quote's own end). When START's first occurrence is not
   the quote's, the fewest words before the quote that make PREFIX+START's
   first occurrence the quote's — else, for an exact quote, the fewest after
   it as SUFFIX; failing both, :AMBIGUOUS T. The words are the PAGE's round
   the quote when its place there is known (a heading repeated in the
   contents is told apart only by what follows it, in the next block), else
   the bearer's."
  (let* ((ws (words quote))
         (long (> (length ws) +long-words+))
         (at (and bearer-at (+ bearer-at qs))))
    (flet ((ours-p (needle offset)
             ;; is NEEDLE's first occurrence the one OFFSET before the quote's?
             (if at
                 (eql (search needle page :test #'char-equal) (- at offset))
                 (= 1 (occurrences needle page)))))
      (let* ((start (if long
                        (loop for k from 4 to (min 10 (- (length ws) 4))
                              for s = (join (subseq ws 0 k))
                              when (ours-p s 0) return s
                              finally (return (join (subseq ws 0 4))))
                        quote))
             (end (when long
                    (loop for k from 4 below (- (length ws) (length (words start)))
                          for e = (join (last ws k))
                          when (eql (search e quote :start2 (length start) :test #'char-equal)
                                    (- (length quote) (length e)))
                            return e
                          finally (return (join (nthcdr (length (words start)) ws)))))))
        (if (ours-p start 0)
            (list :start start :end end)
            (multiple-value-bind (text qs qe cut-before cut-after)
                ;; a window of the page round the quote; a word the window
                ;; cuts is not a word
                (if at
                    (let ((from (max 0 (- at 400)))
                          (to (min (length page) (+ at (length quote) 400))))
                      (values (subseq page from to) (- at from) (+ (- at from) (length quote))
                              (plusp from) (< to (length page))))
                    (values text qs qe nil nil))
              (let* ((bw (words (subseq text 0 qs)))
                     (bw (if cut-before (rest bw) bw))
                     (aw (words (subseq text qe)))
                     (aw (if cut-after (butlast aw) aw))
                     (gap (if (and (> qs 0) (char= (char text (1- qs)) #\Space)) " " ""))
                     (gap2 (if (and (< qe (length text)) (char= (char text qe) #\Space)) " " "")))
                (or (loop for n from 1 to (min 6 (length bw))
                          for p = (concatenate 'string (join (last bw n)) gap)
                          when (ours-p (concatenate 'string p start) (length p))
                            return (list :prefix (join (last bw n)) :start start :end end))
                    (unless long
                      (loop for n from 1 to (min 6 (length aw))
                            for s = (join (subseq aw 0 n))
                            when (ours-p (concatenate 'string quote gap2 s) 0)
                              return (list :start start :suffix s)))
                    (list :start start :end end :ambiguous t)))))))))

(defvar *spec-cache* nil "data/spec-cache.sexp's rows, read once.")

(defun doc-page (key)
  "The docs/techniques/ page KEY (doc-PAGE, a held revision's base) names, or
   NIL — tools/doc-copies.lisp loaded first when absent, so a reader that
   loads this file alone (ontology-freshness's terms census) asks it too."
  (unless (find-package "DOC-COPIES")
    (load (merge-pathnames "tools/doc-copies.lisp" (root))))
  (call "KEY-PAGE" "DOC-COPIES" (subseq key 0 (position #\@ key))))

(defun spec-cache ()
  "data/spec-cache.sexp's rows, read once (*SPEC-CACHE*)."
  (or *spec-cache*
      (setf *spec-cache*
            (with-open-file (in (merge-pathnames "data/spec-cache.sexp" (root)) :external-format :utf-8)
              (with-standard-io-syntax
                (let ((*read-eval* nil)) (read in)))))))

(defun spec-url (key)
  "KEY's canonical URL: data/spec-cache.sexp's :URL for the file its
   CURRENT copy is (a held revision KEY@REV links the canonical page too —
   a moving draft's URL is undated, which the row's :NOTE says). A project
   page's key (doc-PAGE, tools/doc-copies.lisp) answers its path in the
   published tree, docs/techniques/PAGE.md, relative: PUBLIC-LINK resolves
   it against the tree's address at its release tag when a link is written
   out, so no table holds the host (tools/home-url-scan.sh)."
  (let ((page (doc-page key)))
    (if page
        (call "PUBLISHED-PATH" "DOC-COPIES" page)
        (let* ((rows (spec-cache))
               (base (subseq key 0 (position #\@ key)))
               (file (file-namestring (call "DOCUMENT-PATH" "SPEC-QUERIES" base))))
          (getf (find file rows :key (lambda (r) (getf r :file)) :test #'string=) :url)))))

;;; ------------------------------------------------------------------
;;; Restricted sources (decision of 2026-12-10, internal record of 2026-12-10): a source whose tracked
;;; terms forbid publishing its text (the Unicode Standard: its Terms of
;;; Use, 3(b)(1)) is cited, described and cautioned in published code; its
;;; verbatim words are kept in docs/restricted-quotations/, which the
;;; published snapshot drops, each under the code site it serves — and
;;; verified here exactly as any other quote, in a table of their own.
;;; ------------------------------------------------------------------

(defun restricted-licences ()
  "The licences whose tracked terms keep a copy private: the PRIVATE-ONLY
   rows of tools/spec-licence-check.lisp's *TERMS* (internal record of 2026-12-10), loaded when
   absent."
  (unless (find-package "SPEC-LICENCE-CHECK")
    (load (merge-pathnames "tools/spec-licence-check.lisp" (root))))
  (loop for (licence nil private-only) in (symbol-value (sym "*TERMS*" "SPEC-LICENCE-CHECK"))
        when private-only collect licence))

(defun restricted-key-p (key)
  "Is KEY (KEY@REV: its base) a source whose terms forbid publishing its
   text — its data/spec-cache.sexp row's :LICENCE one of
   RESTRICTED-LICENCES? Its rows are then written to RESTRICTED-TABLE-PATH,
   not the published table."
  (let* ((base (subseq key 0 (position #\@ key)))
         (row (find base (spec-cache) :key (lambda (r) (getf r :key)) :test #'equal)))
    (and row (member (getf row :licence) (restricted-licences)) t)))

(defun restricted-entries ()
  "Each quotation the tracked docs/restricted-quotations/*.md files keep, as
   a plist (:FILE :LINE :SITE :KEY :FRAGMENT :QUOTE): a fragment citation
   with its quote in curly quotation marks, as in code, SITE the published
   code file the nearest
   `## PATH' heading above it names (NIL when none does) — the site that
   cites, describes and cautions in its place."
  (let ((out '()))
    (dolist (rel (uiop:run-program (list "git" "-C" (namestring (root)) "ls-files" "docs/restricted-quotations/")
                                   :output :lines)
                 (nreverse out))
      (when (equal (pathname-type rel) "md")
        (let ((site nil) (n 0))
          (dolist (line (uiop:read-file-lines (merge-pathnames rel (root)) :external-format :utf-8))
            (incf n)
            (if (eql 0 (search "## " line))
                (setf site (let ((tok (string-trim " `" (subseq line 3))))
                             (string-trim "`" (subseq tok 0 (position #\Space tok)))))
                (loop for at = (search "spec:" line) then (search "spec:" line :start2 (1+ at))
                      while at
                      do (let* ((hash (position #\# line :start at))
                                (fend (and hash (or (position-if (lambda (c) (member c '(#\Space #\Tab))) line :start hash)
                                                    (length line))))
                                (open (and fend (position-if-not (lambda (c) (member c '(#\Space #\Tab))) line :start fend)))
                                (close (and open (char= (char line open) (code-char #x201C))
                                            (position (code-char #x201D) line :start open))))
                           (when close
                             (push (list :file rel :line n :site site
                                         :key (subseq line (+ at 5) hash)
                                         :fragment (subseq line (1+ hash) fend)
                                         :quote (subseq line (1+ open) close))
                                   out)))))))))))

(defun restricted-site-problems (rows &key (entries (restricted-entries)))
  "How the restricted ROWS (RESTRICTED-TABLE-PATH's), the kept quotations
   (RESTRICTED-ENTRIES) and the published code sites fail to key to each
   other, as strings — empty when they agree:
   - every row is of a RESTRICTED-KEY-P source, and every one of its sites
     is a docs/restricted-quotations/ file keeping that quotation;
   - every kept quotation names its code site (a `## PATH' heading above
     it), and that file cites the same fragment, `spec:KEY#FRAGMENT';
   - every tracked file outside internal record docs/investigations/ and
     docs/restricted-quotations/ that cites a fragment of a restricted
     source is the site of a kept quotation of that fragment — so no
     description stands in the code without the source's words held, and
     verified, against it."
  (let ((problems '()) (keys '()))
    (flet ((bad (control &rest args) (push (apply #'format nil control args) problems))
           (cites-p (text key fragment)
             (let ((needle (format nil "spec:~A#~A" key fragment)))
               (loop for at = (search needle text) then (search needle text :start2 (1+ at))
                     while at
                       thereis (let ((after (+ at (length needle))))
                                 (or (= after (length text))
                                     (not (or (alphanumericp (char text after))
                                              (find (char text after) "-_."))))))))
           (entry-for (key fragment quote file)
             (find-if (lambda (e) (and (string= (getf e :key) key) (equal (getf e :fragment) fragment)
                                       (string= (squeeze (getf e :quote)) (squeeze quote))
                                       (or (null file) (string= (getf e :file) file))))
                      entries)))
      (dolist (r rows)
        (let ((key (getf r :key)) (quote (or (getf r :quote) (getf r :title))))
          (unless (restricted-key-p key)
            (bad "~A is not a restricted source, but its row is in the restricted table" key))
          (dolist (site (getf r :sites))
            (cond ((not (eql 0 (search "docs/restricted-quotations/" site)))
                   (bad "~A#~A ~S is quoted in ~A, which the snapshot publishes: cite, describe and caution there, and keep the words in docs/restricted-quotations/"
                        key (getf r :fragment) quote site))
                  ((null (entry-for key (getf r :fragment) quote site))
                   (bad "~A#~A ~S: ~A keeps no such quotation" key (getf r :fragment) quote site))))))
      (dolist (e entries)
        (pushnew (getf e :key) keys :test #'string=)
        (let ((site (getf e :site)))
          (cond ((null site)
                 (bad "~A:~D: ~A#~A names no code site (no `## PATH' heading above it)"
                      (getf e :file) (getf e :line) (getf e :key) (getf e :fragment)))
                ((not (probe-file (merge-pathnames site (root))))
                 (bad "~A:~D: its code site ~A does not exist" (getf e :file) (getf e :line) site))
                ((not (cites-p (uiop:read-file-string (merge-pathnames site (root)) :external-format :utf-8)
                               (getf e :key) (getf e :fragment)))
                 (bad "~A:~D: its code site ~A does not cite spec:~A#~A"
                      (getf e :file) (getf e :line) site (getf e :key) (getf e :fragment))))))
      (dolist (row (spec-cache))
        (let ((key (getf row :key)))
          (when (and key (restricted-key-p key))
            (pushnew key keys :test #'string=))))
      (dolist (key keys)
        (dolist (hit (uiop:run-program (list "git" "-C" (namestring (root)) "grep" "-o" "-E"
                                             (format nil "spec:~A#[A-Za-z0-9_.-]+" key)
                                             "--" "." ":!docs/investigations" ":!docs/restricted-quotations")
                                       :output :lines :ignore-error-status t))
          (let* ((colon (position #\: hit))
                 (file (subseq hit 0 colon))
                 (fragment (string-right-trim "." (subseq hit (1+ (position #\# hit))))))
            (unless (find-if (lambda (e) (and (equal (getf e :site) file) (string= (getf e :key) key)
                                              (equal (getf e :fragment) fragment)))
                             entries)
              (bad "~A cites spec:~A#~A, a restricted source, and docs/restricted-quotations/ keeps no quotation for it there"
                   file key fragment))))))
    (remove-duplicates (nreverse problems) :test #'string=)))

(defun make-row (key fragment title sites)
  "The row for one verified quote: TITLE as cited at FRAGMENT (an id of
   KEY's copy, or NIL for a quote of the whole document), cited from the
   files SITES. A keyed row is

     (:key K :fragment F :digest D :xpath X :hash H :quote Q :id I
      :link L :sites S [:note (…)])

   — the durable key (K, D, X, H), the quote Q as the copy spells it, and
   the public link L (canonical URL, #I, the text directive). A quote no key
   can be made for is (:key K :fragment F :title T :class C :sites S), C
   one of :no-fragment (the fragment resolves to nothing in the raw copy)
   or :not-in-raw (no element around it holds the title)."
  (let* ((doc (document key))
         (squeezed (squeeze title))
         (from (if fragment
                   (let ((n (ignore-errors
                             (call "RESOLVE-POINTER-STRING" "CL-XML-VOCABULARIES/XPOINTER"
                                   fragment doc))))
                     (if (listp n) (first n) n))
                   doc))
         ;; a heading's id carried BEFORE it: the quote is looked for in
         ;; that heading first (CARRIED-HEADING, internal record of 2026-12-09)
         (b (and from (bearer (or (carried-heading from squeezed) from) squeezed))))
    (flet ((classed (class)
             (return-from make-row
               (list :key key :fragment fragment :title title :class class :sites sites))))
      (unless from (classed :no-fragment))
      (unless (element-p b) (classed :not-in-raw))
      (let ((text (car (texts b))))
        (multiple-value-bind (qs qe) (locate squeezed text)
          (multiple-value-bind (xpath id) (xpath-of b doc)
            (let* ((quote (subseq text qs qe))
                   (parts (directive-parts quote text qs qe (page-text doc) (page-offset b doc)))
                   (link (format nil "~A#~@[~A~]:~~:~A" (spec-url key) id
                                 (text-directive :prefix (getf parts :prefix) :start (getf parts :start)
                                                 :end (getf parts :end) :suffix (getf parts :suffix))))
                   (note (append (and (find #\@ key) '(:held-revision))
                                 (and (getf parts :ambiguous) '(:ambiguous))
                                 (and (or (and (> qs 0) (alphanumericp (char text (1- qs))))
                                          (and (< qe (length text)) (alphanumericp (char text qe))))
                                      '(:mid-word)))))
              (append (list :key key :fragment fragment :digest (copy-digest (copy-path key))
                            :xpath xpath :hash (quote-hash quote) :quote quote :id id
                            :link link :sites sites)
                      (and note (list :note note))))))))))

(defparameter +widened-trees+ '("tools" "test" "docs")
  "The trees whose titled fragment citations join src/'s (internal record of 2026-12-02,
   decision of 2026-12-02; internal record of 2026-12-02 R6), read by spec-cohesion's line extractor
   from every tracked text file (+TEXT-TYPES+) — citation-targets' living
   documents: internal record docs/investigations/ is left out, its records' citations
   being measurements of their day (citation-targets'
   LIVING-XML-NAMES-11-FILES rule), not claims kept true.")

(defparameter +text-types+
  '("lisp" "sexp" "md" "xhtml" "xml" "xsl" "sh" "rnc" "sch" "txt" "html" "rq" "ttl" "asd")
  "The file types read for citations in +WIDENED-TREES+: the tree's text.")

(defun widened-edges ()
  "The :SPEC-FRAGMENT edges, with a title, of the tracked text files under
   +WIDENED-TREES+ (internal record docs/investigations/ left out), by EXTRACT-FROM-FILE —
   the extractor BUILD-INDEX runs over src/."
  (let* ((sc "CL-XML-VOCABULARIES/SPEC-COHESION")
         (listing (uiop:run-program (list* "git" "-C" (namestring (root)) "ls-files" +widened-trees+)
                                    :output :lines)))
    (loop for rel in listing
          for path = (merge-pathnames rel (root))
          when (and (not (eql 0 (search "docs/investigations/" rel)))
                    (member (pathname-type path) +text-types+ :test #'equal)
                    (probe-file path))
            nconc (remove-if-not (lambda (e)
                                   (and (eq (call "EDGE-KIND" sc e) :spec-fragment)
                                        (call "EDGE-TITLE" sc e)
                                        (plusp (length (squeeze (call "EDGE-TITLE" sc e))))))
                                 ;; a file that is not UTF-8 text (a mirrored
                                 ;; page in its own encoding) holds no citation
                                 ;; the extractor can read
                                 (handler-case (call "EXTRACT-FROM-FILE" sc path rel)
                                   (sb-int:stream-decoding-error () nil))))))

(defun population ()
  "The quotes, as a list of (KEY FRAGMENT TITLE SITES CLASS), one per (KEY
   FRAGMENT SQUEEZE-of-TITLE), SITES the citing files sorted: every fragment
   citation with a title in spec-cohesion's index (src/) and in the living
   text of +WIDENED-TREES+ (WIDENED-EDGES; internal record of 2026-12-02), judged by
   JUDGE-FRAGMENT (KEY the document it was judged against — KEY@DATE for a
   held revision), and every declared spec rule's quote (FRAGMENT its
   fragment for a (FRAGMENT TEXT) pair, else NIL), sited at
   src/eval/spec-rules.lisp. CLASS is NIL for a VERIFIED quote (judged
   :RESOLVED, or a spec rule's) and otherwise the verdict that keeps it
   from being one (:GHOST, :MISMATCH, :UNKNOWN-REVISION, :UNDATED-REVISION)
   — a row of its own, classed, never dropped. A citation this image cannot
   judge (:ABSTAIN, no engine; :ABSENT, a copy this tree lacks) is not a
   property of the citation and gets no entry: the second value lists
   them, so a table is never written from a host that could not judge it."
  (ensure-tools)
  (let ((seen (make-hash-table :test 'equal)) (order '()) (unjudged '())
        (sc "CL-XML-VOCABULARIES/SPEC-COHESION"))
    (flet ((add (key fragment title site class)
             (let* ((k (list key fragment (squeeze title)))
                    (e (gethash k seen)))
               (if e
                   (pushnew site (fourth e) :test #'string=)
                   (progn (setf (gethash k seen) (list key fragment title (list site) class))
                          (push k order)))))
           (key-name (key)
             (string-downcase
              (if (find #\@ (string key)) (string key) (call "CANONICAL-KEY" "SPEC-QUERIES" key)))))
      (dolist (e (append (remove-if-not (lambda (e) (eql 0 (search "src/" (call "EDGE-FILE" sc e))))
                                        (call "BUILD-INDEX" sc))
                         (widened-edges)))
        (let ((title (call "EDGE-TITLE" sc e)))
          (when (and (eq (call "EDGE-KIND" sc e) :spec-fragment) title (plusp (length (squeeze title))))
            (multiple-value-bind (verdict key fragment) (call "JUDGE-FRAGMENT" "CITATION-TARGETS" e)
              (case verdict
                (:resolved (add (key-name key) fragment title (call "EDGE-FILE" sc e) nil))
                ((:abstain :absent)
                 (push (list verdict (call "EDGE-FILE" sc e) (call "EDGE-LINE" sc e) key fragment) unjudged))
                (t (add (key-name key) fragment title (call "EDGE-FILE" sc e) verdict)))))))
      (let ((rules (symbol-value (sym "*SPEC-RULES*" "CL-XML-VOCABULARIES/EVAL"))))
        (maphash (lambda (id rule)
                   (declare (ignore id))
                   (let ((key (key-name (call "SPEC-RULE-SPEC" "CL-XML-VOCABULARIES/EVAL" rule))))
                     (dolist (q (call "SPEC-RULE-QUOTES" "CL-XML-VOCABULARIES/EVAL" rule))
                       (if (consp q)
                           (add key (first q) (second q) "src/eval/spec-rules.lisp" nil)
                           (add key nil q "src/eval/spec-rules.lisp" nil)))))
                 rules))
      (values (loop for k in (nreverse order)
                    for (key fragment title sites class) = (gethash k seen)
                    collect (list key fragment title (sort (copy-list sites) #'string<) class))
              (nreverse unjudged)))))

(defun row-order (a b)
  "Rows by key, fragment, then quote (or title)."
  (flet ((k (r) (format nil "~A~C~A~C~A" (getf r :key) #\Nul (or (getf r :fragment) "")
                        #\Nul (or (getf r :quote) (getf r :title)))))
    (string< (k a) (k b))))

(defun forget ()
  "Let go of the parsed copies and what was read from them — between copies,
   so one image holds one copy's tree at a time."
  (clrhash *documents*) (clrhash *texts*) (clrhash *ids*) (clrhash *offsets*))

(defun generate (&key (population (population)) verbose)
  "The rows for POPULATION, sorted (ROW-ORDER), each copy parsed once and
   let go after its rows. An entry with a CLASS (POPULATION's verdict) is
   a classed row as it stands; a verified one is MAKE-ROW's."
  (let ((by-key (make-hash-table :test 'equal)) (rows '()))
    (dolist (p population) (push p (gethash (first p) by-key)))
    (loop for key in (sort (loop for k being the hash-keys of by-key collect k) #'string<)
          do (forget)
             (when verbose (format t "~&;; spec-links: ~A, ~D quote(s)~%" key (length (gethash key by-key))))
             (dolist (p (gethash key by-key))
               (push (destructuring-bind (key fragment title sites &optional class) p
                       (if class
                           (list :key key :fragment fragment :title title :class class :sites sites)
                           (make-row key fragment title sites)))
                     rows)))
    (forget)
    (sort rows #'row-order)))

(defun table-path () (merge-pathnames "data/spec-links.sexp" (root)))

(defun restricted-table-path ()
  "The table of a restricted source's rows (RESTRICTED-KEY-P), kept with its
   quotations in docs/restricted-quotations/, which the published snapshot
   drops (decision of 2026-12-10, internal record of 2026-12-10)."
  (merge-pathnames "docs/restricted-quotations/spec-links.sexp" (root)))

(defparameter +table-header+
  ";;;; data/spec-links.sexp — the layered spec link (internal record of 2026-12-02, decision of 2026-12-02):
;;;; a row per verified quote — a fragment citation in src/, or in the living
;;;; text of tools/, test/ and docs/ (internal record of 2026-12-02), whose curly-quoted title
;;;; citation-targets finds at its anchor, or a declared spec rule's quote.
;;;; A doc-PAGE key is a docs/techniques/ page (tools/doc-copies.lisp): its
;;;; :LINK is relative to the published tree, resolved at the release tag
;;;; by SPEC-LINKS:PUBLIC-LINK.
;;;; THE DURABLE KEY, held here: :KEY (spec-queries' key; KEY@DATE a held
;;;; revision), :DIGEST (the copy's SHA-256, first 16 hex digits), :XPATH
;;;; (selects, in the tracked copy, the smallest element holding the quote;
;;;; `*:NAME[K]' steps, so it reads without a namespace context) and :HASH
;;;; (SHA-256 of the quote's UTF-8, first 16 hex digits); :QUOTE as the copy
;;;; spells it, whitespace collapsed. THE PUBLIC LINK, :LINK: the canonical
;;;; URL (data/spec-cache.sexp), #:ID the nearest id the page itself carries
;;;; at or above the quote, and a URL Fragment Text Directive for the quote.
;;;; Written by SPEC-LINKS:WRITE-TABLE (tools/spec-links.lisp); re-run it
;;;; when a citation or a copy moves. test/spec-links-tests.lisp (label
;;;; spec-links) holds every row against the copies and the citations. A row
;;;; with :CLASS is a quote no key could be made for, and why: the citation's
;;;; verdict (:ghost, :mismatch, a revision refused) or the copy's (:no-fragment,
;;;; :not-in-raw). A source whose tracked terms forbid publishing its text has
;;;; its rows in a private table instead, which the published snapshot drops
;;;; (SPEC-LINKS:RESTRICTED-KEY-P; decision of 2026-12-10, internal record of 2026-12-10).
")

(defparameter +restricted-header+
  ";;;; docs/restricted-quotations/spec-links.sexp — the rows of data/spec-links.sexp
;;;; (its header says what a row holds) for a source whose tracked terms forbid
;;;; publishing its text: a licence PRIVATE-ONLY in tools/spec-licence-check.lisp's
;;;; *TERMS* (the Unicode Standard: its Terms of Use, 3(b)(1)). Decision of 2026-12-10,
;;;; internal record of 2026-12-10: published code cites the source in its own recommended format,
;;;; describes the rule in our own words and cautions that the source is what to
;;;; read; the source's words are kept here, beside docs/restricted-quotations/*.md
;;;; that keys each to its code site, and tools/public-snapshot.sh drops the
;;;; directory. Written by SPEC-LINKS:WRITE-TABLE with data/spec-links.sexp;
;;;; test/spec-links-tests.lisp holds these rows exactly as those.
")

(defun write-table (&key (rows (generate)) (path (table-path)) (restricted-path (restricted-table-path)))
  "ROWS to PATH, one row a line under +TABLE-HEADER+ — less the rows of a
   RESTRICTED-KEY-P source, which go to RESTRICTED-PATH under
   +RESTRICTED-HEADER+ (decision of 2026-12-10, internal record of 2026-12-10: the published snapshot
   drops it, so no published table holds their words); RESTRICTED-PATH NIL
   writes every row to PATH. The row count, both tables."
  (flet ((out (rows path header)
           (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
             (with-standard-io-syntax
               (let ((*print-case* :downcase) (*print-pretty* nil) (*print-readably* nil))
                 (write-string header o)
                 (write-line "(" o)
                 (dolist (r rows) (write-char #\Space o) (prin1 r o) (terpri o))
                 (write-line ")" o))))))
    (if restricted-path
        (let ((restricted (remove-if-not (lambda (r) (restricted-key-p (getf r :key))) rows)))
          (out (remove-if (lambda (r) (member r restricted :test #'eq)) rows) path +table-header+)
          (out restricted restricted-path +restricted-header+))
        (out rows path +table-header+)))
  (length rows))

(defun read-table (&optional (path (table-path)))
  "PATH's rows, or NIL when there is no table."
  (when (probe-file path)
    (with-open-file (in path :external-format :utf-8)
      (with-standard-io-syntax
        (let ((*read-eval* nil)) (read in))))))

(defun read-all-tables (&key (path (table-path)) (restricted-path (restricted-table-path)))
  "Every row: PATH's (the published table) and RESTRICTED-PATH's (a
   restricted source's, internal record of 2026-12-10), in ROW-ORDER — what the population is
   held to. NIL when neither table is there."
  (sort (append (read-table path) (and restricted-path (read-table restricted-path)))
        #'row-order))

(defun public-link (row)
  "ROW's public link as a stranger follows it: its :LINK, or — for a
   project page's row, whose :LINK is relative to the published tree — the
   tree's address at its published commit (DOC-COPIES:PUBLIC-BASE,
   data/published-engine.txt) and the link."
  (let ((link (getf row :link)))
    (if (and link (not (search "://" link)) (doc-page (getf row :key)))
        (concatenate 'string (call "PUBLIC-BASE" "DOC-COPIES") link)
        link)))

(defun turtle (&key (rows (read-table)))
  "The keyed ROWS as Turtle, in the ontology's terms (spec-cohesion's
   *LINK-VOCABULARY*, defined in docs/ontology/specs.ttl): a :Quote per row
   — its text, hash, document key, copy digest, XPath and public link — and
   each citing file :quotes it. The `quotes' link kind internal record of 2026-12-02 found named
   and unused, used (internal record of 2026-12-02); a classed row has no key to give and is
   left out."
  (let ((esc (lambda (s) (call "ESCAPE-TTL-STRING" "CL-XML-VOCABULARIES/SPEC-COHESION" s))))
    (with-output-to-string (s)
      (format s "@prefix : <https://afluentlife.com/cl-xml-vocabularies/ontology/> .~%~%")
      (dolist (r rows)
        (when (getf r :xpath)
          (let ((quote (format nil ":Quote-~A-~A" (getf r :hash) (getf r :digest))))
            (format s "~A a :Quote ;~%    :quoteText \"~A\" ;~%    :quoteHash \"~A\" ;~%    :quotedIn \"~A\" ;~%    :copyDigest \"~A\" ;~%    :quoteXPath \"~A\" ;~%    :publicLink <~A> .~%"
                    quote (funcall esc (getf r :quote)) (getf r :hash) (getf r :key) (getf r :digest)
                    (funcall esc (getf r :xpath)) (public-link r))
            (dolist (site (getf r :sites))
              (format s "<~A> :quotes ~A .~%" (call "FILE-IRI" "CL-XML-VOCABULARIES/IRI" site) quote))
            (terpri s)))))))

(defun row-problems (row)
  "What makes keyed ROW's durable key and public link disagree with its
   copy or with each other, as strings — empty when they agree: the copy's
   digest is the key's; the XPath, evaluated on the copy, selects exactly
   one node whose text holds the quote; the quote's hash is the key's; the
   link is the canonical URL, #:ID an id the copy carries once, then a text
   directive denoting the quote (START the quote, or START and END its ends
   with END's first occurrence after START the quote's end) with any
   PREFIX / SUFFIX the page's text adjoining the quote where the XPath's
   node sits in the page (PAGE-OFFSET)."
  (let* ((key (getf row :key)) (quote (getf row :quote)) (xpath (getf row :xpath))
         (id (getf row :id)) (link (getf row :link))
         (doc (document key)) (problems '()))
    (flet ((bad (control &rest args) (push (apply #'format nil control args) problems))
           (ev (x) (call "EVALUATE" "SPEC-QUERIES" x doc)))
      (let ((digest (copy-digest (copy-path key))))
        (unless (string= digest (getf row :digest))
          (bad "the copy's digest is ~A, the key's ~A" digest (getf row :digest))))
      (let ((n (ev (format nil "count(~A)" xpath)))
            (text (collapse (ev (format nil "string((~A)[1])" xpath)))))
        (unless (string= n "1") (bad "its XPath ~A selects ~A nodes" xpath n))
        (let ((at (search quote text)))
          (if (null at)
              (bad "its XPath ~A selects text without the quote" xpath)
              (let* ((d (decode-directive link))
                     ;; context is read where DIRECTIVE-PARTS took it: the
                     ;; page round the quote where the XPath's NODE sits in
                     ;; it (PAGE-OFFSET; internal record of 2026-12-09), else the node's text
                     (page (page-text doc))
                     (node (xpath-node xpath doc))
                     (in-page (and node (page-offset node doc)))
                     (around (if in-page page text))
                     (at (if in-page (+ in-page at) at))
                     (before (string-right-trim " " (subseq around 0 at)))
                     (after (string-left-trim " " (subseq around (+ at (length quote))))))
                (cond ((null d) (bad "its link carries no text directive"))
                      ((getf d :end)
                       (let ((s (getf d :start)) (e (getf d :end)))
                         (unless (and (eql 0 (search s quote))
                                      (eql (search e quote :start2 (length s) :test #'char-equal)
                                           (- (length quote) (length e))))
                           (bad "its directive ~S,~S does not denote the quote" s e))))
                      ((not (string= (getf d :start) quote))
                       (bad "its directive's text ~S is not the quote" (getf d :start))))
                (when (and d (getf d :prefix)
                           (not (eql (search (getf d :prefix) before :from-end t)
                                     (- (length before) (length (getf d :prefix))))))
                  (bad "its prefix ~S does not adjoin the quote" (getf d :prefix)))
                (when (and d (getf d :suffix) (not (eql 0 (search (getf d :suffix) after))))
                  (bad "its suffix ~S does not adjoin the quote" (getf d :suffix)))))))
      (unless (string= (quote-hash quote) (getf row :hash))
        (bad "the quote's hash is ~A, the key's ~A" (quote-hash quote) (getf row :hash)))
      (let ((head (format nil "~A#~@[~A~]:~~:text=" (spec-url key) id)))
        (unless (eql 0 (search head link))
          (bad "its link does not begin ~A" head)))
      (when (and id (not (string= (ev (format nil "count(//*[@id=~A])" (xpath-literal id))) "1")))
        (bad "the copy does not carry its id ~A once" id)))
    (nreverse problems)))
