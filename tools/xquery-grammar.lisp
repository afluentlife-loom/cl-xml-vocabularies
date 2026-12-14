;;;; tools/xquery-grammar.lisp — stage two and three of the spec-to-code
;;;; pipeline for the XQuery reader.
;;;;
;;;; THE PIPELINE, and where this file sits in it:
;;;;
;;;;   specs/xquery-rec31.xml              the W3C Recommendation, TRACKED
;;;;     |  specs/to-semantic-xhtml.xsl     raises div soup to HTML5
;;;;     |                                  sectioning: this is what puts an
;;;;     |                                  id on a node that CONTAINS the
;;;;     |                                  section it names (235 of them)
;;;;     |  tools/xquery-grammar.xsl        structural copy, run through
;;;;     |                                  bin/cl-xslt - interprets nothing
;;;;     |  both stages: tools/xquery-grammar.sh
;;;;     v
;;;;   src/xquery/grammar-31.xml           TRACKED artefact: 239 productions,
;;;;     |                                 7 note anchors, A.3's names, the
;;;;     |                                 note prose
;;;;     |  THIS FILE                      tokenize the metasyntax, build EBNF
;;;;     |                                 terms, analyse, emit
;;;;     v
;;;;   src/xquery/grammar-31.lisp          GENERATED: one DEFINE-PRODUCTION
;;;;     |                                 form per production, each citing [N]
;;;;     |  src/xquery/peg.lisp            hand-written ONCE: what a term means
;;;;     |  src/xquery/notes.lisp          hand-written SEVEN times, each
;;;;     |                                 quoting its anchor's prose verbatim
;;;;     v
;;;;   parse tree keyed by production names
;;;;     |  src/xquery/actions.lisp        hand-written, one entry per
;;;;     v                                 production, each citing [N]
;;;;   s-xquery  ->  XQ:EVAL-S-XQUERY      already exists and already works
;;;;
;;;; WHAT IS AND IS NOT INTERPRETED HERE. The reference graph arrives as
;;;; markup and is not parsed at all. What this file parses is the six
;;;; metasyntax operators the REC writes as TEXT - "..." '...' ( ) | ? *
;;;; + - [charclass] - and nothing else. That is the whole of the
;;;; judgement between the specification and the generated grammar, and
;;;; it is one tokenizer in one place rather than 239 readings.
;;;;
;;;; RUN IT
;;;;   sbcl --dynamic-space-size 3072 --non-interactive \
;;;;        --eval '(asdf:load-system "cl-xml-vocabularies/xpath")' \
;;;;        --load tools/xquery-grammar.lisp \
;;;;        --eval '(xquery-grammar:generate)'    ; writes grammar-31.lisp
;;;;        --eval '(xquery-grammar:report)'      ; coverage + analysis

(defpackage #:xquery-grammar
  (:use #:cl)
  (:export #:generate #:generate-40 #:generate-patterns #:pattern-grammar #:report #:check #:grammar #:productions #:notes
           #:reserved-function-names #:prose #:*artefact*))

(in-package #:xquery-grammar)

(defparameter *artefact* "src/xquery/grammar-31.xml")
(defparameter *output*   "src/xquery/grammar-31.lisp")

(defun repo (relative)
  (merge-pathnames relative (asdf:system-source-directory :cl-xml-vocabularies)))

(defun sym (name package)
  (let ((p (find-package package))) (and p (find-symbol name p))))

;;; ---------------------------------------------------------------
;;; reading the artefact
;;;
;;; Through this engine's own XPath, the way tools/spec-corpus.lisp
;;; reads the spec corpus. The queries below encode nonterminal
;;; references as «Name» and imported ones as «XML:Name»: guillemets do
;;; not occur anywhere in the grammar's own text (measured over all 239
;;; right-hand sides), so the encoding cannot collide with the notation
;;; it carries.

(defvar *env* nil)

(defun open-artefact ()
  (let* ((doc (funcall (sym "SCAFFOLD-PARSE" "CL-XML-VOCABULARIES/DOM") (repo *artefact*))))
    (setf *env* (funcall (sym "ENV-WITH-CONTEXT-ITEM" "CL-XML-VOCABULARIES/EVAL")
                         (funcall (sym "MAKE-ENVIRONMENT" "CL-XML-VOCABULARIES/EVAL"))
                         doc))))

(defun xq (expr)
  (funcall (sym "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL") expr :environment *env*))

(defun split-on (char string)
  (let ((acc '()) (start 0))
    (loop for i = (position char string :start start)
          do (push (subseq string start (or i (length string))) acc)
             (if i (setf start (1+ i)) (return)))
    (nreverse acc)))

(defstruct prod   ; one production of the grammar
  number name id notes rhs-source term)

(defun read-productions ()
  "The 239 canonical productions, in specification order."
  (let* ((rows (xq (format nil "string-join(for $p in //production return
                       string-join(($p/@n, $p/@name, $p/@id,
                         string-join($p/note/@anchor,' '),
                         normalize-space(translate(string-join(
                           for $x in $p/rhs/node() return
                             if ($x/self::nt or $x/self::xpath-nt) then concat('«',$x/@name,'»')
                             else if ($x/self::xml-nt) then concat('«XML:',$x/@name,'»')
                             else if ($x/self::br) then ' '
                             else if ($x/self::t) then string($x)
                             else '', ''), '~C~C', '  '))), '~C'), '~C')"
                           #\Newline #\Tab #\Tab #\Newline))))
    (loop for line in (split-on #\Newline rows)
          unless (zerop (length line))
            collect (destructuring-bind (n name id notes rhs) (split-on #\Tab line)
                      (make-prod :number (parse-integer n) :name name :id id
                                 :notes (remove "" (split-on #\Space notes) :test #'string=)
                                 :rhs-source rhs)))))

(defun read-notes ()
  "The note catalogue: anchor, label, and how many productions it governs.
   The AUDIT SURFACE. Read from the artefact rather than typed here, so
   that `every note is implemented' is checked against the REC's list."
  (loop for line in (split-on #\Newline
                              (xq (format nil "string-join(for $n in //notes/note return
                                     string-join(($n/@anchor,$n/@label,$n/@governs),'~C'),'~C')"
                                          #\Tab #\Newline)))
        unless (zerop (length line))
          collect (destructuring-bind (a l g) (split-on #\Tab line)
                    (list :anchor a :label l :governs (parse-integer g)))))

(defun read-reserved ()
  (remove "" (split-on #\Space (xq "string-join(//reserved-function-names/name,' ')"))
          :test #'string=))

(defun read-terminals ()
  "A.2.2's two terminal classes. The REC states the separation rule over
   these lists by name, so an implementation without them is guessing at
   something the specification says exactly.

   The members arrive three ways and all three are read, none skipped:
   nonterminals as markup, ordinary terminals as \"quoted\" text, and
   four written as ENGLISH WORDS — (comma), (dot), (colon),
   (semi-colon) — because the list is itself comma-separated prose and a
   quoted comma would not survive it. That last is a property of the
   document, not of XQuery, and it is recorded as a finding rather than
   silently absorbed here."
  (loop for kind in '("delimiting" "non-delimiting")
        collect
        (cons kind
              (let* ((raw (xq (format nil "string-join(for $x in //terminals[@kind='~A']/node() return
                                   if ($x/self::nt) then concat('«',$x/@name,'»') else string($x), '')"
                                      kind)))
                     (start (search "are: " raw))
                     (body (subseq raw (+ start 5)))
                     (out '()) (i 0) (n (length body)))
                (unless start (error "A.2.2's ~A list has lost its `are:' marker" kind))
                (loop while (< i n)
                      do (let ((c (char body i)))
                           (cond
                             ((member c '(#\Space #\Tab #\Newline #\, #\])) (incf i))
                             ((char= c #\«)
                              (let ((e (position #\» body :start i)))
                                (push (list :nt (subseq body (1+ i) e)) out)
                                (setf i (1+ e))))
                             ((char= c #\")
                              (let ((e (position #\" body :start (1+ i))))
                                (push (list :lit (subseq body (1+ i) e)) out)
                                (setf i (1+ e))))
                             ((char= c #\()
                              (let* ((e (position #\) body :start i))
                                     (word (subseq body (1+ i) e))
                                     (ch (cdr (assoc word '(("comma" . ",") ("dot" . ".")
                                                            ("colon" . ":") ("semi-colon" . ";"))
                                                     :test #'string=))))
                                (unless ch
                                  (error "A.2.2 spells a terminal as the word ~S and this ~
                                          reader knows only comma/dot/colon/semi-colon" word))
                                (push (list :lit ch) out)
                                (setf i (1+ e))))
                             (t (error "unreadable member of A.2.2's ~A list at ~D: ~S"
                                       kind i (subseq body i (min n (+ i 30))))))))
                (nreverse out)))))

(defun read-outbound ()
  "For each annotated anchor, what its own prose POINTS AT. The other
   direction. A specification's links are one-way, so the reverse edges
   are synthesised in READ-ANCHOR-GRAPH; carrying both is what lets a
   reader traverse from either end, which is the DITA reltable idea
   applied to a spec that has no reltable."
  (loop for line in (split-on #\Newline
                              (xq (format nil "string-join(for $b in //prose/block[references] return
                                     string-join(($b/@anchor,
                                       string-join(for $r in $b/references/ref
                                                   return concat($r/@target,':',$r/@count,':',$r/@annotated),' ')),'~C'),'~C')"
                                          #\Tab #\Newline)))
        unless (zerop (length line))
          collect (destructuring-bind (id &optional (refs "")) (split-on #\Tab line)
                    (cons id
                          (loop for r in (remove "" (split-on #\Space refs) :test #'string=)
                                for parts = (split-on #\: r)
                                collect (list (first parts)
                                              (parse-integer (second parts))
                                              (string= (third parts) "yes")))))))

(defun read-anchor-graph ()
  "For each annotated anchor: its home section, and the sections that
   reference it, with counts, most-referencing first. Inbound, because
   inbound is the direction that answers `what should I read about this
   note'."
  (loop for line in (split-on #\Newline
                              (xq (format nil "string-join(for $a in //anchor-graph/anchor return
                                     string-join(($a/@id, string($a/@section), string($a/@inbound),
                                       string-join(for $r in $a/referenced-by
                                                   return concat($r/@section,':',$r/@count),' ')),'~C'),'~C')"
                                          #\Tab #\Newline)))
        unless (zerop (length line))
          collect (destructuring-bind (id home inbound &optional (refs "")) (split-on #\Tab line)
                    (list :anchor id :section home :inbound (parse-integer inbound)
                          :referenced-by
                          (loop for r in (remove "" (split-on #\Space refs) :test #'string=)
                                for c = (or (position #\: r :from-end t)
                                            ;; A section id with a space in it would
                                            ;; split across this encoding and arrive
                                            ;; here as a fragment. Say so rather than
                                            ;; failing three frames later on (1+ NIL).
                                            (error "anchor-graph token ~S has no count; a ~
                                                    section label must be one token" r))
                                collect (cons (subseq r 0 c)
                                              (parse-integer (subseq r (1+ c)))))))))

(defun read-prose ()
  "Anchor -> the spec's own paragraphs. What notes.lisp inlines verbatim."
  (loop for line in (split-on #\Newline
                              (xq (format nil "string-join(for $b in //prose/block return
                                     string-join(($b/@anchor,$b/@label,string-join($b/p,' ')),'~C'),'~C')"
                                          #\Tab #\Newline)))
        unless (zerop (length line))
          collect (destructuring-bind (a l &optional (text "")) (split-on #\Tab line)
                    (list :anchor a :label l :text text))))

;;; ---------------------------------------------------------------
;;; the metasyntax: the ONE place this pipeline reads notation as text
;;;
;;; XML-style EBNF, as A.1 writes it. Precedence, loosest first:
;;;
;;;   alt   ::= seq ("|" seq)*
;;;   seq   ::= diff+
;;;   diff  ::= post ("-" post)*          A but not B
;;;   post  ::= prim ("?" | "*" | "+")*
;;;   prim  ::= "(" alt ")" | literal | charclass | nonterminal
;;;
;;; A bare "-" is always the difference operator: every terminal in this
;;; grammar is quoted, so a hyphen that is part of a token is inside
;;; quotes or inside a character class, and neither reaches here.

(define-condition metasyntax-error (error)
  ((production :initarg :production :reader metasyntax-error-production)
   (detail     :initarg :detail     :reader metasyntax-error-detail))
  (:report (lambda (c s)
             (format s "~A: ~A" (metasyntax-error-production c)
                     (metasyntax-error-detail c)))))

(defun tokenize (source where)
  "SOURCE is one RHS with nonterminals already encoded as «Name».
   Returns a list of tokens; signals rather than skipping anything it
   has not been shown - a tokenizer that drops what it cannot read
   reports full coverage of a grammar it never saw."
  (let ((i 0) (n (length source)) (out '()))
    (flet ((peek () (and (< i n) (char source i))))
      (loop while (< i n)
            for c = (peek)
            do (cond
                 ((member c '(#\Space #\Tab #\Newline)) (incf i))
                 ((char= c #\«)
                  (let ((end (or (position #\» source :start i)
                                 (error 'metasyntax-error :production where
                                        :detail "unterminated nonterminal reference"))))
                    (let ((name (subseq source (1+ i) end)))
                      (push (if (and (> (length name) 4) (string= "XML:" name :end2 4))
                                (list :xml-nt (subseq name 4))
                                (list :nt name))
                            out))
                    (setf i (1+ end))))
                 ((or (char= c #\") (char= c #\'))
                  (let ((end (or (position c source :start (1+ i))
                                 (error 'metasyntax-error :production where
                                        :detail "unterminated literal"))))
                    (push (list :lit (subseq source (1+ i) end)) out)
                    (setf i (1+ end))))
                 ((char= c #\[)
                  (let ((end (or (position #\] source :start (1+ i))
                                 (error 'metasyntax-error :production where
                                        :detail "unterminated character class"))))
                    (push (list :class (subseq source (1+ i) end)) out)
                    (setf i (1+ end))))
                 ((or (alpha-char-p c) (char= c #\_))
                  ;; AN UNLINKED NONTERMINAL. The claim that every
                  ;; nonterminal reference in an RHS is already an <a>
                  ;; is very nearly true and NOT true: [106]
                  ;; PragmaContents links the first `Char' and leaves
                  ;; the other two as bare text. Read as a reference and
                  ;; COUNTED, because a silent acceptance here would
                  ;; quietly weaken the claim the whole pipeline rests
                  ;; on. VERIFY-UNLINKED checks each one names a real
                  ;; production before the term is trusted.
                  (let ((end (or (position-if-not
                                  (lambda (ch) (or (alphanumericp ch) (find ch "-_")))
                                  source :start i)
                                 n)))
                    (push (list :nt-unlinked (subseq source i end)) out)
                    (setf i end)))
                 ;; THE SEPARATED REPETITIONS, new in the XQuery 4.0 draft's
                 ;; A.1.1: `(A ++ B)' is one or more A separated by B,
                 ;; `(A ** B)' zero or more. Two characters, read before
                 ;; the one-character operators; neither pair occurs in
                 ;; the 3.1 REC's right-hand sides (2026-10-11:
                 ;; regenerating grammar-31.lisp is byte-identical).
                 ((and (find c "+*") (< (1+ i) n) (char= (char source (1+ i)) c))
                  (push (list (if (char= c #\+) :sep-plus :sep-star)) out)
                  (incf i 2))
                 ((find c "()|?*+-")
                  (push (list (ecase c (#\( :open) (#\) :close) (#\| :bar)
                                (#\? :opt) (#\* :star) (#\+ :plus) (#\- :minus)))
                        out)
                  (incf i))
                 (t (error 'metasyntax-error :production where
                           :detail (format nil "unexpected ~S at ~D in ~S" c i source))))))
    (nreverse out)))

(defun parse-terms (tokens where)
  (let ((ts tokens))
    (labels ((peek () (first (first ts)))
             (next () (pop ts))
             (prim ()
               (case (peek)
                 (:open (next)
                        (let ((inner (alt)))
                          (unless (eq (peek) :close)
                            (error 'metasyntax-error :production where :detail "missing )"))
                          (next) inner))
                 ((:lit :nt :nt-unlinked :xml-nt :class)
                  (let ((tok (next)))
                    (list (first tok) (second tok))))
                 (t (error 'metasyntax-error :production where
                           :detail (format nil "expected a primary, saw ~S" (first ts))))))
             (post ()
               (let ((x (prim)))
                 (loop for op = (peek)
                       while (member op '(:opt :star :plus))
                       do (next)
                          (setf x (list (ecase op (:opt :opt) (:star :star) (:plus :plus)) x)))
                 x))
             (diff ()
               (let ((x (post)))
                 (loop while (eq (peek) :minus)
                       do (next) (setf x (list :diff x (post))))
                 ;; `A ++ B' and `A ** B' (XQuery 4.0 A.1.1), rewritten
                 ;; into the six operators the recogniser already has:
                 ;; A (B A)*, and that made optional.
                 (loop while (member (peek) '(:sep-plus :sep-star))
                       do (let* ((op (first (next)))
                                 (sep (post))
                                 (run (list :seq x (list :star (list :seq sep x)))))
                            (setf x (if (eq op :sep-plus) run (list :opt run)))))
                 x))
             (seq ()
               (let ((parts (list (diff))))
                 (loop while (member (peek) '(:lit :nt :nt-unlinked :xml-nt :class :open))
                       do (push (diff) parts))
                 (if (rest parts) (cons :seq (nreverse parts)) (first parts))))
             (alt ()
               (let ((parts (list (seq))))
                 (loop while (eq (peek) :bar)
                       do (next) (push (seq) parts))
                 (if (rest parts) (cons :alt (nreverse parts)) (first parts)))))
      (prog1 (alt)
        (when ts (error 'metasyntax-error :production where
                        :detail (format nil "trailing tokens ~S" ts)))))))

;;; ---------------------------------------------------------------
;;; analysis - properties of the grammar, computed rather than believed

(defun term-nonterminals (term)
  (case (first term)
    ((:nt :nt-unlinked) (list (second term)))
    ((:lit :class :xml-nt) '())
    (t (loop for sub in (rest term) append (term-nonterminals sub)))))

(defun nullable-p (term table)
  "Can TERM match the empty string? Needed for the left-recursion test:
   a nullable leading symbol makes the NEXT symbol a left corner too."
  (case (first term)
    ((:opt :star) t)
    ((:lit) (zerop (length (second term))))
    ((:class :xml-nt) nil)
    ((:nt :nt-unlinked) (let ((p (gethash (second term) table)))
           (and p (prod-term p) (nullable-p (prod-term p) table))))
    (:plus (nullable-p (second term) table))
    (:diff (nullable-p (second term) table))
    (:seq (every (lambda (s) (nullable-p s table)) (rest term)))
    (:alt (some (lambda (s) (nullable-p s table)) (rest term)))
    (t nil)))

(defun left-corners (term table)
  "The nonterminals TERM can begin with, following nullable prefixes."
  (case (first term)
    ((:nt :nt-unlinked) (list (second term)))
    ((:lit :class :xml-nt) '())
    ((:opt :star :plus) (left-corners (second term) table))
    (:diff (left-corners (second term) table))
    (:alt (loop for s in (rest term) append (left-corners s table)))
    (:seq (loop for s in (rest term)
                append (left-corners s table)
                while (nullable-p s table)))
    (t '())))

(defun all-references (prods)
  (loop for p in prods append (term-nonterminals (prod-term p))))

(defun verify-unlinked (prods)
  "Every bare-text nonterminal must name a real production. If one did
   not, reading it as a reference would be an invention rather than a
   copy - so this is the check that keeps the tokenizer's one liberty
   honest."
  (let ((defined (make-hash-table :test #'equal)) (bad '()))
    (dolist (p prods) (setf (gethash (prod-name p) defined) t))
    (dolist (p prods)
      (labels ((walk (te) (case (first te)
                            (:nt-unlinked
                             (unless (gethash (second te) defined)
                               (push (cons (prod-name p) (second te)) bad)))
                            ((:lit :nt :class :xml-nt) nil)
                            (t (mapc #'walk (rest te))))))
        (walk (prod-term p))))
    bad))

(defun left-recursive (prods)
  "Productions that can reach themselves as a left corner. A recursive-
   descent recogniser generated straight from the EBNF terminates only
   if this is EMPTY, so it is computed, not assumed."
  (let ((table (make-hash-table :test #'equal))
        (edges (make-hash-table :test #'equal)))
    (dolist (p prods) (setf (gethash (prod-name p) table) p))
    (dolist (p prods)
      (setf (gethash (prod-name p) edges) (left-corners (prod-term p) table)))
    (let ((reach (make-hash-table :test #'equal)))
      (labels ((walk (start name seen)
                 (dolist (next (gethash name edges))
                   (when (string= next start) (setf (gethash start reach) t))
                   (unless (gethash next seen)
                     (setf (gethash next seen) t)
                     (walk start next seen)))))
        (dolist (p prods)
          (walk (prod-name p) (prod-name p) (make-hash-table :test #'equal))))
      (loop for p in prods when (gethash (prod-name p) reach) collect (prod-name p)))))

(defun undefined-references (prods)
  (let ((defined (make-hash-table :test #'equal)) (missing '()))
    (dolist (p prods) (setf (gethash (prod-name p) defined) t))
    (dolist (p prods)
      (dolist (nt (term-nonterminals (prod-term p)))
        (unless (gethash nt defined) (pushnew (cons (prod-name p) nt) missing :test #'equal))))
    missing))

(defun unreachable-from (prods goal)
  (let ((table (make-hash-table :test #'equal)) (seen (make-hash-table :test #'equal)))
    (dolist (p prods) (setf (gethash (prod-name p) table) p))
    (labels ((walk (name)
               (unless (gethash name seen)
                 (setf (gethash name seen) t)
                 (let ((p (gethash name table)))
                   (when p (mapc #'walk (term-nonterminals (prod-term p))))))))
      (walk goal))
    (loop for p in prods unless (gethash (prod-name p) seen) collect (prod-name p))))

;;; ---------------------------------------------------------------
;;; the grammar, assembled

(defun grammar ()
  "Read the artefact and build every production's term. Also asserts the
   invariants that make the artefact trustworthy as a source."
  (open-artefact)
  (let ((prods (read-productions)))
    (dolist (p prods)
      (setf (prod-term p) (parse-terms (tokenize (prod-rhs-source p) (prod-name p))
                                       (prod-name p))))
    (let ((bad (verify-unlinked prods)))
      (when bad
        (error "unlinked nonterminal names no production: ~S" bad)))
    (list :productions prods
          :notes (read-notes)
          :reserved (read-reserved)
          :terminals (read-terminals)
          :anchor-graph (read-anchor-graph)
          :outbound (read-outbound)
          :prose (read-prose))))

(defun productions () (getf (grammar) :productions))
(defun notes ()       (getf (grammar) :notes))
(defun reserved-function-names () (getf (grammar) :reserved))
(defun prose ()       (getf (grammar) :prose))

;;; ---------------------------------------------------------------
;;; emission

(defun lexical-p (p) (member "ws-explicit" (prod-notes p) :test #'string=))

(defun emit-term (term stream indent)
  (let ((pad (make-string indent :initial-element #\Space)))
    (case (first term)
      ((:lit) (format stream "(:lit ~S)" (second term)))
      ;; (:nt NAME :xpath t): a pattern grammar's reference to XPath's
      ;; production NAME, a link into the XPath spec (GENERATE-PATTERNS)
      ((:nt)  (format stream "(:nt ~S~:[~; :xpath t~])" (second term) (getf (cddr term) :xpath)))
      ((:nt-unlinked) (format stream "(:nt ~S :unlinked t)" (second term)))
      ((:xml-nt) (format stream "(:xml-nt ~S)" (second term)))
      ((:class) (format stream "(:class ~S)" (second term)))
      ((:opt :star :plus)
       (format stream "(:~(~A~) " (first term))
       (emit-term (second term) stream indent)
       (format stream ")"))
      (:diff (format stream "(:diff ")
             (emit-term (second term) stream indent)
             (format stream " ")
             (emit-term (third term) stream indent)
             (format stream ")"))
      ((:seq :alt)
       (format stream "(:~(~A~)" (first term))
       (dolist (sub (rest term))
         (format stream "~%~A  " pad)
         (emit-term sub stream (+ indent 2)))
       (format stream ")")))))

(defparameter +grammars+
  '((:xquery-31 :artefact "src/xquery/grammar-31.xml" :output "src/xquery/grammar-31.lisp"
     :file "grammar-31.lisp" :title "The XQuery 3.1 grammar" :suffix ""
     :spec "xquery-rec31" :command "(xquery-grammar:generate)")
    (:xpath-31 :artefact "src/xquery/grammar-xpath-31.xml" :output "src/xquery/grammar-xpath-31.lisp"
     :file "grammar-xpath-31.lisp" :title "The XPath 3.1 grammar" :suffix "-xpath-31"
     :spec "xpath-rec31" :command "(xquery-grammar:generate :grammar :xpath-31)"))
  "The grammars GENERATE writes from a REC's appendix A.1, each through the
   same stylesheet and this file: the XQuery 3.1 REC's (grammar-31, the
   reader's) and the XPath 3.1 REC's (grammar-xpath-31, internal record of 2026-10-28 S2,
   2026-10-28). SUFFIX names the registrations the generated file calls:
   empty for grammar-31, so its forms fill the reader's own tables;
   -xpath-31 for XPath, whose tables are its own (peg.lisp).")

(defun generate (&key (grammar :xquery-31) output)
  "Write src/xquery/grammar-31.lisp (GRAMMAR :XQUERY-31, the default) or
   src/xquery/grammar-xpath-31.lisp (:XPATH-31; +GRAMMARS+). One form per
   production, in specification order, each carrying its number, its id,
   its notes and the REC's own right-hand side as a comment - so the
   generated file READS as appendix A.1 and a reviewer can check it
   against the REC by eye without holding this generator in their head."
  (destructuring-bind (&key artefact ((:output default-output)) file title suffix spec command)
      (or (cdr (assoc grammar +grammars+))
          (error "xquery-grammar: no grammar ~s (~{~s~^, ~})" grammar (mapcar #'car +grammars+)))
    (let* ((*artefact* artefact)
           (g (grammar))
           (prods (getf g :productions))
           (path (repo (or output default-output)))
           (xpath (not (string= suffix ""))))
      (with-open-file (s path :direction :output :if-exists :supersede)
        (format s ";;;; src/xquery/~a — GENERATED. Do not edit.~%" file)
        (format s ";;;;~%;;;; ~a, appendix A.1, as ~D DEFINE-PRODUCTION~:@(~a~)~%"
                title (length prods) suffix)
        (format s ";;;; forms in specification order. Regenerate with:~%;;;;~%")
        (if xpath
            (format s ";;;;   tools/xquery-grammar.sh ~a~%" spec)
            (progn
              (format s ";;;;   bin/cl-xslt -xsl:tools/xquery-grammar.xsl \\~%")
              (format s ";;;;               -s:specs/xquery-rec31.xhtml \\~%")
              (format s ";;;;               -o:src/xquery/grammar-31.xml~%")))
        ;; RUNNABLE AS PRINTED. `(xquery-grammar:generate)' alone was not:
        ;; the package does not exist until the file is loaded, so a paste
        ;; into a cold REPL dies at READ time — the same defect the
        ;; spec-cohesion headers carried until 2026-09-01, and the same
        ;; cause (an absent package, not a hidden nickname; see
        ;; `regen-command' in src/spec-cohesion/emit.lisp). The `;
        ;; tools/xquery-grammar.lisp' trailer named the file without saying
        ;; to load it, which is a hint rather than a command.
        ;;
        ;; This header is NOT machine-checked — grammar-31.lisp is in
        ;; ontology-freshness's *UNRENDERABLE* because its input,
        ;; specs/xquery-rec31.xhtml, is a gitignored build output — so the
        ;; tracked file's copy was edited to match by hand, in the same
        ;; commit. Nothing here will catch it if the two drift again.
        (format s ";;;;   sbcl --non-interactive --eval '(load \"tools/xquery-grammar.lisp\")' --eval '~a'~%;;;;~%"
                command)
        (format s ";;;; Every form here traces to a numbered production. Nothing in~%")
        (format s ";;;; this file was written by reading the specification; the~%")
        (format s ";;;; judgement between the REC and these terms is one tokenizer~%")
        (format s ";;;; over six operators, in tools/xquery-grammar.lisp.~%")
        (when xpath
          (format s ";;;;~%;;;; Its registrations fill the XPath 3.1 tables (peg.lisp), not the~%")
          (format s ";;;; XQuery reader's: a parse reads them only under *GRAMMAR* :XPATH-31.~%"))
        (format s "~%(in-package #:cl-xml-vocabularies/xquery)~%~%")
        (format s ";;; The note catalogue, copied from the REC. NOTES.LISP must~%")
        (format s ";;; implement each of these and is checked against this list.~%")
        (format s "(register-grammar-notes~a~%" suffix)
        (dolist (n (getf g :notes))
          (format s "  (:anchor ~S :label ~S :governs ~D)~%"
                  (getf n :anchor) (getf n :label) (getf n :governs)))
        (format s "  )~%~%")
        (format s ";;; A.3 Reserved Function Names — the list xgc:reserved-function-~%")
        (format s ";;; names points at, copied rather than transcribed.~%")
        (format s "(register-reserved-function-names~a~%" suffix)
        (dolist (r (getf g :reserved)) (format s "  ~S~%" r))
        (format s "  )~%~%")
        (format s ";;; The REC's own cross-references INTO each annotated anchor.~%")
        (format s ";;; Prose carries links as markup exactly as scrap tables do, and~%")
        (format s ";;; the inbound set of a grammar note is a reading list. See~%")
        (format s ";;; FINDINGS.LISP, follow-the-anchor-graph-backwards.~%")
        (format s "(register-anchor-graph~a~%" suffix)
        (dolist (a (getf g :anchor-graph))
          (let ((out (cdr (assoc (getf a :anchor) (getf g :outbound) :test #'string=))))
            (format s "  (~S :section ~S :inbound ~D~%   :referenced-by (~{(~S . ~D)~^ ~})~%   :references (~{(~S ~D ~A)~^ ~}))~%"
                    (getf a :anchor) (getf a :section) (getf a :inbound)
                    (loop for (sec . n) in (getf a :referenced-by) append (list sec n))
                    (loop for (tgt n annotated) in out append (list tgt n (if annotated "T" "NIL"))))))
        (format s "  )~%~%")
        (format s ";;; A.2.2's two terminal classes, copied. The REC states the~%")
        (format s ";;; separation rule between adjacent terminals over exactly these~%")
        (format s ";;; two lists; see NOTES.LISP, id-terminal-delimitation.~%")
        (format s "(register-terminal-classes~a~%" suffix)
        (dolist (class (getf g :terminals))
          (format s "  (~S~{~%   ~S~})~%" (car class) (cdr class)))
        (format s "  )~%~%")
        (format s ";;; The specification's own prose for each note, so that a~%")
        (format s ";;; hand-written decision can be read against the sentence it~%")
        (format s ";;; comes from. NOTES.LISP inlines these verbatim and~%")
        (format s ";;; CHECK-INLINED-PROSE compares the inlined copy to this one.~%")
        (format s "(register-grammar-prose~a~%" suffix)
        (dolist (b (getf g :prose))
          (format s "  (~S ~S~%   ~S)~%" (getf b :anchor) (getf b :label) (getf b :text)))
        (format s "  )~%~%")
        (dolist (p prods)
          ;; The comment renders the REC's own right-hand side. The
          ;; guillemets that carried link-ness through the tokenizer are
          ;; stripped here: the comment is for reading against appendix
          ;; A.1, and the term below records which references were markup.
          (format s ";;; [~D] ~A ::= ~A~%" (prod-number p) (prod-name p)
                  (remove #\» (remove #\« (prod-rhs-source p))))
          (format s "(define-production~a (~D ~S :id ~S~@[ :notes ~S~]~@[ :lexical ~A~])~%  "
                  suffix (prod-number p) (prod-name p) (prod-id p)
                  (and (prod-notes p) (prod-notes p))
                  (and (lexical-p p) "t"))
          (emit-term (prod-term p) s 2)
          (format s ")~%~%")))
      (format t "~&wrote ~A (~D productions)~%" path (length prods))
      path)))

(defparameter +grammars-40+
  '((:xquery-40 :artefact "src/xquery/grammar-40.xml" :output "src/xquery/grammar-40.lisp"
     :file "grammar-40.lisp" :title "The XQuery 4.0 grammar"
     :suffix "-40" :spec "xquery-40" :command "(xquery-grammar:generate-40)"
     :delta "the reader's 4.0 grammar is the 3.1 grammar with~%;;;; the adopted productions replaced.")
    (:xpath-40 :artefact "src/xquery/grammar-xpath-40.xml" :output "src/xquery/grammar-xpath-40.lisp"
     :file "grammar-xpath-40.lisp" :title "The XPath 4.0 grammar"
     :suffix "-xpath-40" :spec "xpath-40" :command "(xquery-grammar:generate-40 :grammar :xpath-40)"
     :delta "the XPath mode's 4.0 grammar is grammar-xpath-31~%;;;; with the adopted productions replaced."))
  "The grammars GENERATE-40 writes from a 4.0 draft's appendix A.1, each
   through tools/xquery-grammar-40.xsl and this file: the XQuery 4.0 draft's
   (grammar-40) and the XPath 4.0 draft's (grammar-xpath-40, internal record of 2026-10-28 S5,
   2026-10-28). SUFFIX names the forms the generated file calls; each fills
   tables of its own (peg.lisp). The Editor's Draft's date is not here: the
   artefact carries it as the draft states it (ARTEFACT-DRAFT-DATE).")

(defun artefact-draft-date ()
  "The date of the Editor's Draft the open 4.0 artefact was extracted from,
   `13 October 2026': its root's @draft, which tools/xquery-grammar-40.xsl
   reads off the draft's own `w3c-doctype' heading. Until internal record of 2026-10-29 S0
   (2026-10-29) the date was a literal in +GRAMMARS-40+, and grammar-40's
   header named the draft of 15 September after the artefact had been
   re-extracted from the draft of 13 October. An artefact without it is
   refused: a header must not guess which draft it came from."
  (let ((date (xq "string(/grammar/@draft)")))
    (when (string= date "")
      (error "xquery-grammar: ~a carries no draft date (/grammar/@draft); re-extract it with tools/xquery-grammar.sh"
             *artefact*))
    date))

(defun read-terminals-40 ()
  "A 4.0 draft's two terminal classes, ((\"delimiting\" . TERMS)
   (\"non-delimiting\" . TERMS)), each TERM (:LIT TEXT) or (:NT NAME) in the
   draft's order: XPath 4.0 A.3.2 Terminal Delimitation (or XQuery 4.0
   A.3.2), which tools/xquery-grammar-40.xsl copies as markup — a literal
   terminal's own <code> as <lit>, a nonterminal's link as <nt> — so,
   unlike READ-TERMINALS over the 3.1 REC's prose list, nothing is
   tokenized here (internal record of 2026-11-18, decision of 2026-11-17). An artefact with no terminal
   classes, or with either class empty, is refused: the reader would
   delimit the generation's keywords by another generation's list, which
   is how `$a butwith $b' was read until internal record of 2026-11-18."
  (loop for kind in '("delimiting" "non-delimiting")
        for rows = (xq (format nil "string-join(for $x in //terminals[@kind='~a']/* return
                                    if ($x/self::lit) then concat('L~c', string($x))
                                    else concat('N~c', $x/@name), '~c')"
                               kind #\Tab #\Tab #\Newline))
        for terms = (loop for line in (split-on #\Newline rows)
                          unless (zerop (length line))
                            collect (destructuring-bind (tag text) (split-on #\Tab line)
                                      (list (if (string= tag "L") :lit :nt) text)))
        do (unless terms
             (error "xquery-grammar: ~a carries no ~a terminal class (//terminals[@kind='~a']); re-extract it with tools/xquery-grammar.sh"
                    *artefact* kind kind))
        collect (cons kind terms)))

(defun generate-40 (&key (grammar :xquery-40) artefact output)
  "Write src/xquery/grammar-40.lisp (GRAMMAR :XQUERY-40, the default): the
   XQuery 4.0 draft's appendix A.1 (specs/xquery-40.xml) as one
   DEFINE-PRODUCTION-40 form per production, in the draft's order; or
   src/xquery/grammar-xpath-40.lisp (:XPATH-40, internal record of 2026-10-28 S5): the XPath 4.0
   draft's, as DEFINE-PRODUCTION-XPATH-40 forms (+GRAMMARS-40+).

   The 4.0 artefact carries the productions, A.4's reserved function
   names, A.1.2's unreserved-name keywords and A.3.2's terminal classes
   (READ-TERMINALS-40, internal record of 2026-11-18) and nothing else
   (tools/xquery-grammar-40.xsl says why), so this reads those and asserts
   the same invariants GRAMMAR does over the productions: every unlinked
   name is a production, no reference is undefined.
   The draft numbers no production; the number written is the row's
   ordinal in the draft (2026-10-11)."
  (destructuring-bind (&key ((:artefact default-artefact)) ((:output default-output))
                         file title suffix spec command delta)
      (or (cdr (assoc grammar +grammars-40+))
          (error "xquery-grammar: no 4.0 grammar ~s (~{~s~^, ~})" grammar (mapcar #'car +grammars-40+)))
    (let ((*artefact* (or artefact default-artefact)))
      (open-artefact)
      (let* ((prods (read-productions))
             (reserved (read-reserved))
             (terminals (read-terminals-40))
             (draft (artefact-draft-date))
             (path (repo (or output default-output))))
        (dolist (p prods)
          (setf (prod-term p) (parse-terms (tokenize (prod-rhs-source p) (prod-name p))
                                           (prod-name p))))
        (let ((bad (verify-unlinked prods)))
          (when bad (error "unlinked nonterminal names no production: ~S" bad)))
        (let ((missing (undefined-references prods)))
          (when missing (error "reference to an undefined production: ~S" missing)))
        (with-open-file (s path :direction :output :if-exists :supersede)
          (format s ";;;; src/xquery/~a — GENERATED. Do not edit.~%" file)
          (format s ";;;;~%;;;; ~a, appendix A.1 of the QT4CG Editor's Draft~%" title)
          (format s ";;;; of ~a, as ~D DEFINE-PRODUCTION~:@(~a~) forms in the~%"
                  draft (length prods) suffix)
          (format s ";;;; draft's order. Regenerate with:~%;;;;~%")
          (format s ";;;;   tools/xquery-grammar.sh ~a~%" spec)
          (format s ";;;;   sbcl --non-interactive --eval '(load \"tools/xquery-grammar.lisp\")' --eval '~a'~%;;;;~%"
                  command)
          (format s ";;;; The draft numbers no production: the number in each form is the~%")
          (format s ";;;; row's ordinal in the draft. Nothing in this file was written by~%")
          (format s ";;;; reading the specification. A form here is INERT until its name~%")
          (format s ";;;; is adopted (ADOPT-40-PRODUCTIONS, called beside the actions in~%")
          (format s ";;;; actions.lisp): ~?~%~%" delta '())
          (format s "(in-package #:cl-xml-vocabularies/xquery)~%~%")
          (format s ";;; A.4 Reserved Function Names, copied from the draft.~%")
          (format s "(register-reserved-function-names~a~%" suffix)
          (dolist (r reserved) (format s "  ~S~%" r))
          (format s "  )~%~%")
          (format s ";;; A.1.2 Constraint: unreserved-name — the literal terminals a~%")
          (format s ";;; computed node constructor's plain name must not be, copied.~%")
          (format s "(register-unreserved-name-keywords~a~%" suffix)
          (dolist (k (remove "" (split-on #\Space (xq "string-join(//unreserved-name-keywords/name,' ')"))
                             :test #'string=))
            (format s "  ~S~%" k))
          (format s "  )~%~%")
          (format s ";;; A.3.2 Terminal Delimitation's two terminal classes, copied. The~%")
          (format s ";;; draft states the separation rule between adjacent terminals over~%")
          (format s ";;; exactly these two lists; NON-DELIMITING-LITERAL-P reads them under~%")
          (format s ";;; 4.0 (peg.lisp; internal record of 2026-11-18).~%")
          (format s "(register-terminal-classes~a~%" suffix)
          (dolist (class terminals)
            (format s "  (~S~{~%   ~S~})~%" (car class) (cdr class)))
          (format s "  )~%~%")
          (dolist (p prods)
            (format s ";;; ~A ::= ~A~%" (prod-name p)
                    (remove #\» (remove #\« (prod-rhs-source p))))
            (format s "(define-production~a (~D ~S :id ~S~@[ :notes ~S~]~@[ :lexical ~A~])~%  "
                    suffix (prod-number p) (prod-name p) (prod-id p)
                    (and (prod-notes p) (prod-notes p))
                    (and (lexical-p p) "t"))
            (emit-term (prod-term p) s 2)
            (format s ")~%~%")))
        (format t "~&wrote ~A (~D productions)~%" path (length prods))
        path))))

;;; ---------------------------------------------------------------
;;; the XSLT pattern grammars (internal record of 2026-10-29 S1, 2026-10-29)
;;;
;;; XSLT 3.0 §5.5.2's Pattern30 and the XSLT 4.0 draft's appendix E,
;;; extracted by tools/xslt-pattern-grammar.xsl (tools/xquery-grammar.sh
;;; xslt-patterns-30 / -40) and generated here through the same tokenizer
;;; and term parser, unchanged. A pattern grammar is LAID OVER an XPath
;;; grammar: its right-hand sides link to XPath's productions as markup
;;; (<xpath-nt>), and those references are generated (:nt NAME :xpath t),
;;; checked against the XPath grammar named here, not against the pattern
;;; grammar. Which XPath production a pattern production RESTRICTS is read
;;; by the specification's own rule (+RESTRICTS-SENTENCE+), applied only when
;;; the artefact's copied prose carries that sentence.

(defparameter +pattern-grammars+
  '((:xslt-patterns-30 :artefact "src/xquery/grammar-xslt-patterns-30.xml"
     :output "src/xquery/grammar-xslt-patterns-30.lisp" :file "grammar-xslt-patterns-30.lisp"
     :title "XSLT 3.0 §5.5.2 Syntax of Patterns" :suffix "-xslt-patterns-30"
     :spec "xslt-patterns-30" :goal "Pattern30"
     :xpath :xpath-31 :xpath-artefact "src/xquery/grammar-xpath-31.xml"
     :command "(xquery-grammar:generate-patterns)")
    (:xslt-patterns-40 :artefact "src/xquery/grammar-xslt-patterns-40.xml"
     :output "src/xquery/grammar-xslt-patterns-40.lisp" :file "grammar-xslt-patterns-40.lisp"
     :title "The XSLT 4.0 draft's appendix E, Pattern Syntax Summary" :suffix "-xslt-patterns-40"
     :spec "xslt-patterns-40" :goal "Pattern"
     :xpath :xpath-40 :xpath-artefact "src/xquery/grammar-xpath-40.xml"
     :command "(xquery-grammar:generate-patterns :grammar :xslt-patterns-40)"))
  "The pattern grammars GENERATE-PATTERNS writes. XPATH names the XPath
   grammar each is laid over, XPATH-ARTEFACT its tracked artefact (the
   names an <xpath-nt> must be among): XSLT 3.0's XP30 links read as XPath
   3.1's, which XSLT 3.0 §5.5.2 makes the definitions in force under the XPath 3.1
   Feature (`the definitions that apply to constructs labeled with the
   suffix \"XP30\" are those in [XPath 3.1]'); the 4.0 draft's XP links as
   the XPath 4.0 draft's. GOAL is the start production.")

(defparameter +restricts-sentence+
  "Constructs whose names are suffixed with P are restricted forms of the corresponding XPath"
  "The beginning of the sentence that states which XPath construct a
   pattern production restricts: XSLT 3.0 §5.5.2 `Constructs whose names
   are suffixed with P are restricted forms of the corresponding XPath 3.0
   construct without the suffix', kept by the XSLT 4.0 draft's 6.3.2 with
   `XPath 4.0'. PATTERN-GRAMMAR applies the rule only when a block of the
   artefact's copied prose contains this text, so the link is the
   specification's statement, not a list typed here.")

(defun read-references (element)
  "Production name -> the names its right-hand side's ELEMENT children
   carry, in the open artefact: \"nt\" the pattern grammar's own links,
   \"xpath-nt\" the links into XPath."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (line (split-on #\Newline
                            (xq (format nil "string-join(for $p in //production return
                                   string-join(($p/@name, $p/rhs/~a/@name), ' '), '~C')"
                                        element #\Newline)))
                  table)
      (let ((names (remove "" (split-on #\Space line) :test #'string=)))
        (when names
          (setf (gethash (first names) table) (remove-duplicates (rest names) :test #'string=)))))))

(defun mark-xpath-references (term names)
  "TERM with each (:nt NAME) whose NAME is among NAMES — the production's
   links into XPath — made (:nt NAME :xpath t). The tokenizer reads both
   kinds of link as «NAME» (READ-PRODUCTIONS); the kind is markup, carried
   here from the artefact rather than inferred from where a name is
   defined."
  (case (first term)
    (:nt (if (member (second term) names :test #'string=)
             (list :nt (second term) :xpath t)
             term))
    ((:lit :class :xml-nt :nt-unlinked) term)
    (t (cons (first term)
             (mapcar (lambda (sub) (mark-xpath-references sub names)) (rest term))))))

(defun pattern-grammar (which)
  "Pattern grammar WHICH (+PATTERN-GRAMMARS+) read and analysed: a plist of
   :PRODUCTIONS (each term's XPath links marked), :PROSE, :RULE (the anchor
   of the prose block that states the restricts rule, or NIL), :RESTRICTS
   ((name . xpath-name) …), :XPATH-NAMES (every XPath name linked),
   :UNDEFINED ((production . name) …: a pattern name the pattern grammar
   does not define, an XPath name the XPath grammar does not), :UNREACHABLE
   from the goal, and :LEFT-RECURSIVE (an XPath name a terminal here: XPath's
   productions never refer back to a pattern's; :UNMEASURED if the walk
   exhausts the stack, as it does on the 4.0 XQuery artefacts, internal record of 2026-10-28 R3)."
  (destructuring-bind (&key artefact xpath-artefact goal &allow-other-keys)
      (or (cdr (assoc which +pattern-grammars+))
          (error "xquery-grammar: no pattern grammar ~s (~{~s~^, ~})" which (mapcar #'car +pattern-grammars+)))
    (let ((xpath-names (make-hash-table :test #'equal)))
      (let ((*artefact* xpath-artefact))
        (open-artefact)
        (dolist (n (split-on #\Space (xq "string-join(//production/@name,' ')")))
          (setf (gethash n xpath-names) t)))
      (let* ((*artefact* artefact)
             ;; GRAMMAR's productions and prose, without the XQuery
             ;; appendix's terminal classes, notes and anchor graph, which a
             ;; pattern artefact does not carry
             (g (progn
                  (open-artefact)
                  (let ((ps (read-productions)))
                    (dolist (p ps)
                      (setf (prod-term p) (parse-terms (tokenize (prod-rhs-source p) (prod-name p))
                                                       (prod-name p))))
                    (let ((bad (verify-unlinked ps)))
                      (when bad (error "unlinked nonterminal names no production: ~S" bad)))
                    (list :productions ps :prose (read-prose)))))
             (prods (getf g :productions))
             (xrefs (read-references "xpath-nt"))
             (nrefs (read-references "nt"))
             (local (make-hash-table :test #'equal)))
        (dolist (p prods) (setf (gethash (prod-name p) local) t))
        (dolist (p prods)
          (let ((both (intersection (gethash (prod-name p) xrefs) (gethash (prod-name p) nrefs)
                                    :test #'string=)))
            (when both
              (error "xquery-grammar: ~a links ~s both into the pattern grammar and into XPath"
                     (prod-name p) both)))
          (setf (prod-term p) (mark-xpath-references (prod-term p) (gethash (prod-name p) xrefs))))
        (let ((rule (find-if (lambda (b) (search +restricts-sentence+ (getf b :text))) (getf g :prose))))
          (list :productions prods
                :prose (getf g :prose)
                :rule (and rule (getf rule :anchor))
                :restricts (and rule
                                (loop for p in prods
                                      for name = (prod-name p)
                                      for stem = (subseq name 0 (max 0 (1- (length name))))
                                      when (and (> (length name) 1)
                                                (char= (char name (1- (length name))) #\P)
                                                (gethash stem xpath-names))
                                        collect (cons name stem)))
                :xpath-names (sort (remove-duplicates (loop for p in prods append (gethash (prod-name p) xrefs))
                                                      :test #'string=)
                                   #'string<)
                :undefined (remove-duplicates
                            (loop for p in prods
                                  append (labels ((walk (te)
                                                    (case (first te)
                                                      ((:nt :nt-unlinked)
                                                       (unless (gethash (second te)
                                                                        (if (getf (cddr te) :xpath) xpath-names local))
                                                         (list (cons (prod-name p) (second te)))))
                                                      ((:lit :class :xml-nt) '())
                                                      (t (loop for s in (rest te) append (walk s))))))
                                           (walk (prod-term p))))
                            :test #'equal)
                :unreachable (unreachable-from prods goal)
                :left-recursive (handler-case (left-recursive prods)
                                  (storage-condition () :unmeasured))))))))

(defun generate-patterns (&key (grammar :xslt-patterns-30) output)
  "Write pattern grammar GRAMMAR's generated file (+PATTERN-GRAMMARS+):
   the copied prose, then one DEFINE-PRODUCTION<suffix> form per production
   in the specification's order, carrying :RESTRICTS where the rule reads
   one. Refuses a grammar with an undefined name. Answers the path and
   PATTERN-GRAMMAR's analysis."
  (destructuring-bind (&key ((:output default-output)) file title suffix spec xpath command
                       &allow-other-keys)
      (cdr (assoc grammar +pattern-grammars+))
    (let* ((g (pattern-grammar grammar))
           (prods (getf g :productions))
           (restricts (getf g :restricts))
           (path (repo (or output default-output))))
      (when (getf g :undefined)
        (error "xquery-grammar: ~a has undefined names ~s" grammar (getf g :undefined)))
      (with-open-file (s path :direction :output :if-exists :supersede :external-format :utf-8)
        (format s ";;;; src/xquery/~a — GENERATED. Do not edit.~%" file)
        (format s ";;;;~%;;;; ~a, as ~D DEFINE-PRODUCTION~:@(~a~)~%" title (length prods) suffix)
        (format s ";;;; forms in specification order. Regenerate with:~%;;;;~%")
        (format s ";;;;   tools/xquery-grammar.sh ~a~%" spec)
        (format s ";;;;   sbcl --non-interactive --eval '(load \"tools/xquery-grammar.lisp\")' --eval '~a'~%;;;;~%"
                command)
        (format s ";;;; A pattern grammar is laid over XPath's (~(~a~)): a term (:nt NAME~%" xpath)
        (format s ";;;; :xpath t) is a link into the XPath specification, NAME XPath's~%")
        (format s ";;;; production; every other (:nt NAME) is this grammar's own. :RESTRICTS~%")
        (format s ";;;; names the XPath production a production restricts, read by the rule~%")
        (format s ";;;; the copied prose states (~a): a name suffixed with P restricts~%"
                (or (getf g :rule) "no block states it, so none is read"))
        (format s ";;;; the XPath production without the suffix. Nothing here was written~%")
        (format s ";;;; by reading the specification (internal record of 2026-10-29 S1).~%")
        (format s "~%(in-package #:cl-xml-vocabularies/xquery)~%~%")
        (format s ";;; The specification's own prose for the pattern grammar, copied.~%")
        (format s "(register-grammar-prose~a~%" suffix)
        (dolist (b (getf g :prose))
          (format s "  (~S ~S~%   ~S)~%" (getf b :anchor) (getf b :label) (getf b :text)))
        (format s "  )~%~%")
        (dolist (p prods)
          (format s ";;; [~D] ~A ::= ~A~%" (prod-number p) (prod-name p)
                  (remove #\» (remove #\« (prod-rhs-source p))))
          (format s "(define-production~a (~D ~S :id ~S~@[ :notes ~S~]~@[ :lexical ~A~]~@[ :restricts ~S~])~%  "
                  suffix (prod-number p) (prod-name p) (prod-id p)
                  (prod-notes p)
                  (and (lexical-p p) "t")
                  (cdr (assoc (prod-name p) restricts :test #'string=)))
          (emit-term (prod-term p) s 2)
          (format s ")~%~%")))
      (format t "~&wrote ~A (~D productions, ~D restricting an XPath production)~%"
              path (length prods) (length restricts))
      (values path g))))

;;; ---------------------------------------------------------------
;;; the report - the standalone coverage tool

(defun report (&key (goal "Module"))
  (let* ((g (grammar))
         (prods (getf g :productions))
         (lex (remove-if-not #'lexical-p prods))
         (lr (left-recursive prods))
         (missing (undefined-references prods))
         (unreached (unreachable-from prods goal)))
    (format t "~&~A grammar — extracted from ~A~%~%"
            (xq "string(/grammar/@spec)") *artefact*)
    (format t "  productions ................ ~D~%" (length prods))
    (format t "  named grammar notes ........ ~D  (~{~A~^, ~})~%"
            (length (getf g :notes)) (mapcar (lambda (n) (getf n :label)) (getf g :notes)))
    (format t "  note attachments ........... ~D~%"
            (reduce #'+ (getf g :notes) :key (lambda (n) (getf n :governs))))
    (format t "  ws:explicit (lexical) ...... ~D~%" (length lex))
    (format t "  imported from XML/Names .... ~D~%"
            (length (remove-duplicates
                     (loop for p in prods append
                           (labels ((walk (te) (case (first te)
                                                 (:xml-nt (list (second te)))
                                                 ((:lit :nt :nt-unlinked :class) '())
                                                 (t (loop for s in (rest te) append (walk s))))))
                             (walk (prod-term p))))
                     :test #'string=)))
    (format t "  reserved function names .... ~D~%" (length (getf g :reserved)))
    (let ((unlinked (loop for p in prods append
                          (labels ((walk (te) (case (first te)
                                                (:nt-unlinked (list (cons (prod-name p) (second te))))
                                                ((:lit :nt :class :xml-nt) '())
                                                (t (loop for sub in (rest te) append (walk sub))))))
                            (walk (prod-term p))))))
      (format t "  references as markup ....... ~D of ~D~%"
              (- (length (all-references prods)) (length unlinked))
              (length (all-references prods)))
      (format t "  UNLINKED references ........ ~D~@[  ~S~]~%" (length unlinked) unlinked))
    (format t "  undefined references ....... ~D~@[  ~S~]~%" (length missing) missing)
    (format t "  unreachable from ~A ..... ~D~@[  ~S~]~%" goal (length unreached) unreached)
    (format t "  LEFT-RECURSIVE ............. ~D~@[  ~S~]~%" (length lr) lr)
    (format t "~%  lexical productions: ~{~A~^ ~}~%" (mapcar #'prod-name lex))
    (list :productions (length prods) :lexical (length lex)
          :left-recursive lr :undefined missing :unreachable unreached)))
