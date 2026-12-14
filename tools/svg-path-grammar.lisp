;;;; tools/svg-path-grammar.lisp — SVG 1.1's path data grammar (§8.3.9),
;;;; read from the tracked Recommendation and emitted as the Rust port's
;;;; path parser (internal record of 2026-11-14, decision of 2026-11-14).
;;;;
;;;; THE PIPELINE, the XQuery reader's (tools/xquery-grammar.lisp) in small:
;;;;
;;;;   specs/svg11-rec2e.xml             the Recommendation, TRACKED (the
;;;;     |                               single-page edition, its DOCTYPE
;;;;     |                               removed and nothing else)
;;;;     |  GRAMMAR-TEXT                 the one pre.grammar after
;;;;     |                               h3#paths-PathDataBNF, through this
;;;;     |                               engine's XPath — interprets nothing
;;;;     |  SPLIT-PRODUCTIONS, TOKENIZE  the BNF's metasyntax, and only it:
;;;;     |  READ-TERM                    `name:' heads, | ? * + ( ),
;;;;     |                               "literals", #xN — anything else is
;;;;     |                               refused, naming it
;;;;     v
;;;;   43 productions as terms           ANALYSE: references resolved, all
;;;;     |                               reachable, list shapes found
;;;;     |  EMIT-RUST                    one function per production
;;;;     v
;;;;   rust-xml-vocabularies             GENERATED, never edited:
;;;;     crates/svg-syntax/src/path_grammar.rs
;;;;
;;;; WHAT THE BNF MEANS, and the one judgement this file makes. §8.3.9
;;;; says: "The processing of the BNF must consume as much of a given BNF
;;;; production as possible, stopping at the point when a character is
;;;; encountered which no longer satisfies the production." Its
;;;; alternatives are written shortest first (`number: sign?
;;;; integer-constant | sign? floating-point-constant'), so the ordered
;;;; choice of a PEG — the XQuery reader's — takes the integer part of
;;;; every decimal. An alternation here is LONGEST-MATCH: every
;;;; alternative is tried from the same place and the one that ends
;;;; furthest is kept (the first of equals). Within a sequence each part is
;;;; its own longest match and `? * +' are greedy, nothing given back.
;;;; PARSE interprets the terms that way (and, for the record's known-bad
;;;; cell, with :CHOICE :FIRST as a PEG would).
;;;;
;;;; LISTS. Eleven productions are right-recursive lists, `P: A | A S P'
;;;; (S zero or more separator terms): eight of the argument sequences
;;;; (moveto's ends in lineto's, so it is not one), the two command lists,
;;;; and digit-sequence. Recursion as written grows the
;;;; stack with the input — a stroke is a path of thousands of points —
;;;; so the emitter writes each as a loop: A, then (S A) while it matches,
;;;; a separator given back when no A follows it. Under the reading above
;;;; the two are the same parse. They are the same LANGUAGE only if no
;;;; character a separator can consume can begin an A (else a greedy S
;;;; could eat the start of the next A); ANALYSE checks that for every list
;;;; and refuses to emit without it.
;;;;
;;;; THE ERROR RULE needs no machinery. SVG 1.1 F.5: "render a ‘path’
;;;; element up to (but not including) the path command containing the
;;;; first error"; "If a path data command contains an incorrect set of
;;;; parameters, then the given path data command is rendered up to and
;;;; including the last correctly defined path segment". svg-path matches
;;;; every input from 0 (all of it is optional), and under the reading
;;;; above it ends at the end of the last complete segment: the port's
;;;; actions take the segments it holds, and an end short of the input is
;;;; the error's offset.
;;;;
;;;; THE SECOND READING. No SVG reader exists in this engine (internal record of 2026-11-14's
;;;; instruments). PARSE is a second reading of the GENERATION: it walks
;;;; the terms as written, recursion and all, and its SPINE of every input
;;;; in the crate's cells and the spec's examples is written beside the
;;;; generated file (tests/data/path-oracle.tsv), so the crate's tests
;;;; hold the emitted loops to the grammar as written.
;;;;
;;;; THE EXAMPLES. EXAMPLE-CELLS lifts every micro-syntax attribute value
;;;; (d, transform, style, class, paint, colour, length) and every style
;;;; sheet's declaration block out of the examples (pre.xml) of chapters 4,
;;;; 6, 7, 8, 11 and appendix F, into tests/data/spec-examples.tsv: the
;;;; cells "every example in the chapters" names, read from the copy.
;;;;
;;;; RUN IT (a cold pinned sbcl, the Rust checkout's crate directory given):
;;;;   sbcl --dynamic-space-size 3072 --non-interactive \
;;;;        --eval '(asdf:load-system "cl-xml-vocabularies/xpath")' \
;;;;        --load tools/svg-path-grammar.lisp \
;;;;        --eval '(svg-path-grammar:generate "…/crates/svg-syntax/")'
;;;; and THE REGENERATION CHECK, which writes nothing:
;;;;        --eval '(svg-path-grammar:check "…/crates/svg-syntax/")'
;;;; (true when every generated file is byte-for-byte what a run makes).
;;;; THE GATE SUITE (internal record of 2026-11-14): run-all's svg-path-grammar-drift, opt-in
;;;; with :include-rust T beside rust-emit-drift and on its terms, is
;;;; CHECK-DRIFT on CRATE-DIR — the port discovered as RUST-TREE discovers
;;;; it, a checkout without the crate a skip.

(defpackage #:svg-path-grammar
  (:use #:cl)
  (:export #:generate #:check #:check-drift #:crate-dir #:grammar #:analyse #:parse #:spine
           #:example-cells #:generated-files #:*spec*))

(in-package #:svg-path-grammar)

(defparameter *spec* "specs/svg11-rec2e.xml"
  "The tracked SVG 1.1 (Second Edition), relative to the repository.")

(defparameter *chapters* '("types" "styling" "coords" "paths" "painting" "implnote")
  "The chapters whose examples EXAMPLE-CELLS reads, by the id prefix the
   single-page edition gives every id in them: 4 basic data types, 6
   styling, 7 coordinate systems (the transform attribute), 8 paths, 11
   painting (paint), appendix F.")

(defun repo (relative)
  (merge-pathnames relative (asdf:system-source-directory :cl-xml-vocabularies)))

(defun sym (name package)
  (or (let ((p (find-package package))) (and p (find-symbol name p)))
      (error "svg-path-grammar: ~a::~a is not loaded (load cl-xml-vocabularies/xpath first)"
             package name)))

(defvar *env* nil
  "The XPath environment over the parsed copy; XQ makes it on first use.")

(defun xq (expr)
  "EXPR, an XPath, over the tracked copy (parsed once)."
  (unless *env*
    (let ((doc (funcall (sym "SCAFFOLD-PARSE" "CL-XML-VOCABULARIES/DOM") (repo *spec*))))
      (setf *env* (funcall (sym "ENV-WITH-CONTEXT-ITEM" "CL-XML-VOCABULARIES/EVAL")
                           (funcall (sym "MAKE-ENVIRONMENT" "CL-XML-VOCABULARIES/EVAL"))
                           doc))))
  (funcall (sym "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL") expr :environment *env*))

(defun grammar-text ()
  "§8.3.9's BNF as the copy writes it: the string value of the first
   pre.grammar after h3#paths-PathDataBNF."
  (let ((text (xq "string((//*:h3[@id = 'paths-PathDataBNF']/following-sibling::*:pre[tokenize(@class, '\\s+') = 'grammar'])[1])")))
    (when (zerop (length text))
      (error "svg-path-grammar: no pre.grammar after h3#paths-PathDataBNF in ~a" *spec*))
    text))

(defun split-productions (text)
  "TEXT, the BNF → ((NAME . RHS-SOURCE) …) in the copy's order. A head is a
   line at column 0 ending in a colon; every other non-blank line continues
   the production above it, joined with one space."
  (let ((prods '()) (name nil) (rhs '()))
    (flet ((flush ()
             (when name
               (push (cons name (format nil "~{~a~^ ~}" (reverse rhs))) prods))))
      (with-input-from-string (in text)
        (loop for line = (read-line in nil)
              while line
              do (let ((trimmed (string-trim '(#\Space #\Tab #\Return) line)))
                   (cond ((zerop (length trimmed)))
                         ((and (not (member (char line 0) '(#\Space #\Tab)))
                               (char= (char trimmed (1- (length trimmed))) #\:))
                          (flush)
                          (setf name (subseq trimmed 0 (1- (length trimmed))) rhs '()))
                         (name (push trimmed rhs))
                         (t (error "§8.3.9: text before the first production: ~s" line))))))
      (flush))
    (nreverse prods)))

(defun tokenize (rhs)
  "RHS-SOURCE → tokens: one of the characters ( ) | ? * + for an operator,
   (:LIT \"text\") for a double-quoted literal, (:CHAR code) for #xN, (:NT
   \"name\") for a production name. The metasyntax §8.3.9 lists, and the
   #xN its wsp production uses; any other character is refused."
  (let ((i 0) (n (length rhs)) (out '()))
    (flet ((name-char-p (c) (or (alphanumericp c) (char= c #\-))))
      (loop while (< i n)
            do (let ((c (char rhs i)))
                 (cond
                   ((member c '(#\Space #\Tab #\Newline #\Return)) (incf i))
                   ((find c "()|?*+") (push c out) (incf i))
                   ((char= c #\")
                    (let ((e (position #\" rhs :start (1+ i))))
                      (unless e (error "§8.3.9: unterminated literal in ~s" rhs))
                      (push (list :lit (subseq rhs (1+ i) e)) out)
                      (setf i (1+ e))))
                   ((and (char= c #\#) (< (1+ i) n) (char= (char rhs (1+ i)) #\x))
                    (let ((e (or (position-if-not (lambda (d) (digit-char-p d 16)) rhs :start (+ i 2)) n)))
                      (when (= e (+ i 2)) (error "§8.3.9: #x with no digits in ~s" rhs))
                      (push (list :char (parse-integer rhs :start (+ i 2) :end e :radix 16)) out)
                      (setf i e)))
                   ((name-char-p c)
                    (let ((e (or (position-if-not #'name-char-p rhs :start i) n)))
                      (push (list :nt (subseq rhs i e)) out)
                      (setf i e)))
                   (t (error "§8.3.9: unreadable ~s at ~d in ~s" c i rhs))))))
    (nreverse out)))

(defun read-term (tokens)
  "TOKENS → a term: (:ALT T…), (:SEQ T…), (:OPT T), (:STAR T), (:PLUS T),
   (:LIT s), (:CHAR c), (:NT name). A one-part sequence or alternation is
   its part. Refuses tokens left over."
  (let ((rest tokens))
    (labels ((peek () (first rest))
             (alt ()
               (let ((parts (list (seq))))
                 (loop while (eql (peek) #\|)
                       do (pop rest) (push (seq) parts))
                 (if (rest parts) (cons :alt (nreverse parts)) (first parts))))
             (seq ()
               (let ((parts '()))
                 (loop while (and rest (not (member (peek) '(#\| #\)))))
                       do (push (postfix) parts))
                 (cond ((null parts) (error "§8.3.9: an empty alternative in ~s" tokens))
                       ((rest parts) (cons :seq (nreverse parts)))
                       (t (first parts)))))
             (postfix ()
               (let ((term (primary)))
                 (loop while (member (peek) '(#\? #\* #\+))
                       do (setf term (list (ecase (pop rest) (#\? :opt) (#\* :star) (#\+ :plus))
                                           term)))
                 term))
             (primary ()
               (let ((tok (pop rest)))
                 (cond ((eql tok #\()
                        (prog1 (alt)
                          (unless (eql (pop rest) #\))
                            (error "§8.3.9: unbalanced ( in ~s" tokens))))
                       ((consp tok) tok)
                       (t (error "§8.3.9: ~s where a term was expected in ~s" tok tokens))))))
      (prog1 (alt)
        (when rest (error "§8.3.9: ~s left over in ~s" rest tokens))))))

(defstruct prod   ; one production of §8.3.9
  name source term list-shape)

(defun grammar (&optional (text (grammar-text)))
  "§8.3.9 as PROD structures, in the copy's order, each with its source
   (the right-hand side as written, lines joined) and its term."
  (loop for (name . source) in (split-productions text)
        collect (make-prod :name name :source source :term (read-term (tokenize source)))))

(defun find-prod (name prods)
  (or (find name prods :key #'prod-name :test #'string=)
      (error "§8.3.9: no production ~s" name)))

(defun term-names (term)
  "Every production name TERM refers to, in order, with repeats."
  (case (first term)
    (:nt (list (second term)))
    ((:lit :char) '())
    ((:opt :star :plus) (term-names (second term)))
    (t (mapcan #'term-names (rest term)))))

(defun nullable-p (term prods &optional seen)
  "Can TERM match the empty string? (No production of §8.3.9 is left
   recursive; SEEN refuses one if the grammar ever grows it.)"
  (ecase (first term)
    ((:lit) (zerop (length (second term))))
    ((:char) nil)
    ((:opt :star) t)
    ((:plus) (nullable-p (second term) prods seen))
    ((:seq) (every (lambda (x) (nullable-p x prods seen)) (rest term)))
    ((:alt) (some (lambda (x) (nullable-p x prods seen)) (rest term)))
    ((:nt) (let ((name (second term)))
             (when (member name seen :test #'string=)
               (error "§8.3.9: ~s is left recursive" name))
             (nullable-p (prod-term (find-prod name prods)) prods (cons name seen))))))

(defun first-chars (term prods &optional seen)
  "The characters (codes) a match of TERM can begin with."
  (ecase (first term)
    ((:lit) (let ((s (second term))) (and (plusp (length s)) (list (char-code (char s 0))))))
    ((:char) (list (second term)))
    ((:opt :star :plus) (first-chars (second term) prods seen))
    ((:alt) (remove-duplicates (mapcan (lambda (x) (first-chars x prods seen)) (rest term))))
    ((:seq) (let ((out '()))
              (dolist (x (rest term) out)
                (setf out (union out (first-chars x prods seen)))
                (unless (nullable-p x prods) (return out)))))
    ((:nt) (let ((name (second term)))
             (unless (member name seen :test #'string=)
               (first-chars (prod-term (find-prod name prods)) prods (cons name seen)))))))

(defun all-chars (term prods &optional seen)
  "Every character (code) a match of TERM can consume, at any position."
  (ecase (first term)
    ((:lit) (remove-duplicates (map 'list #'char-code (second term))))
    ((:char) (list (second term)))
    ((:opt :star :plus) (all-chars (second term) prods seen))
    ((:alt :seq) (remove-duplicates (mapcan (lambda (x) (all-chars x prods seen)) (rest term))))
    ((:nt) (let ((name (second term)))
             (unless (member name seen :test #'string=)
               (all-chars (prod-term (find-prod name prods)) prods (cons name seen)))))))

(defun list-shape (prod)
  "(A . SEPARATORS) when PROD is a right-recursive list `P: A | A S… P',
   else NIL. A is the item term, SEPARATORS the terms between an item and
   the recursion (none for digit-sequence)."
  (let ((term (prod-term prod)))
    (when (and (eq (first term) :alt) (= (length term) 3))
      (destructuring-bind (a b) (rest term)
        (when (and (eq (first b) :seq)
                   (equal (second b) a)
                   (equal (car (last b)) (list :nt (prod-name prod))))
          (cons a (butlast (cddr b))))))))

(defun check-repeats (term prods where)
  "Refuse a ? * + over a term that can match empty (a loop that never
   moves) anywhere in TERM."
  (case (first term)
    ((:star :plus)
     (when (nullable-p (second term) prods)
       (error "§8.3.9: ~a repeats a term that can match empty: ~s" where term))
     (check-repeats (second term) prods where))
    (:opt (check-repeats (second term) prods where))
    ((:alt :seq) (dolist (x (rest term)) (check-repeats x prods where)))))

(defun analyse (prods)
  "Check PRODS and mark the lists. Refuses: a reference to no production,
   a production svg-path cannot reach, a repeat over an empty match, a list
   whose item can match empty, and a list whose separators can consume a
   character its item can begin with (the loop would then not be the
   grammar's language). Returns PRODS, each list's LIST-SHAPE set, and a
   plist report."
  (let* ((names (mapcar #'prod-name prods))
         (unresolved (remove-duplicates
                      (loop for p in prods
                            append (remove-if (lambda (n) (member n names :test #'string=))
                                              (term-names (prod-term p))))
                      :test #'string=))
         (reached '()))
    (when unresolved (error "§8.3.9: references to no production: ~{~a~^, ~}" unresolved))
    (labels ((reach (name)
               (unless (member name reached :test #'string=)
                 (push name reached)
                 (mapc #'reach (term-names (prod-term (find-prod name prods)))))))
      (reach (first names)))
    (let ((unreachable (set-difference names reached :test #'string=)))
      (when unreachable (error "§8.3.9: unreachable from ~a: ~{~a~^, ~}" (first names) unreachable)))
    (dolist (p prods)
      (check-repeats (prod-term p) prods (prod-name p))
      (let ((shape (list-shape p)))
        (when shape
          (destructuring-bind (item . seps) shape
            (when (nullable-p item prods)
              (error "§8.3.9: list ~a's item can match empty" (prod-name p)))
            (let ((clash (intersection (first-chars item prods)
                                       (all-chars (cons :seq seps) prods))))
              (when (and seps clash)
                (error "§8.3.9: list ~a: its separators can consume ~{~s~^ ~}, which can begin its item"
                       (prod-name p) (mapcar #'code-char clash)))))
          (setf (prod-list-shape p) shape))))
    (values prods
            (list :productions (length prods)
                  :references (reduce #'+ prods :key (lambda (p) (length (term-names (prod-term p)))))
                  :lists (loop for p in prods when (prod-list-shape p) collect (prod-name p))))))

(defun parse (prods input &key (choice :longest) (start (prod-name (first prods))))
  "THE SECOND READING: the terms interpreted as written, recursion and all.
   Match production START of PRODS against INPUT from 0. Returns the end
   (a position, or NIL) and the events: (:OPEN name pos) and (:CLOSE pos)
   in order, a node per production matched. CHOICE :LONGEST is §8.3.9's
   \"consume as much as possible\"; :FIRST is a PEG's ordered choice (the
   record's known-bad reading)."
  (let ((events (make-array 64 :adjustable t :fill-pointer 0))
        (n (length input)))
    (labels ((restore (fp) (setf (fill-pointer events) fp))
             (m (term pos)
               (ecase (first term)
                 (:lit (let* ((s (second term)) (e (+ pos (length s))))
                         (and (<= e n) (string= s input :start2 pos :end2 e) e)))
                 (:char (and (< pos n) (= (char-code (char input pos)) (second term)) (1+ pos)))
                 (:opt (or (m (second term) pos) pos))
                 (:star (loop for e = (m (second term) pos) while e do (setf pos e)) pos)
                 (:plus (let ((e (m (second term) pos)))
                          (and e (m (list :star (second term)) e))))
                 (:seq (let ((fp (fill-pointer events)))
                         (dolist (x (rest term) pos)
                           (setf pos (m x pos))
                           (unless pos (restore fp) (return nil)))))
                 (:alt (let ((fp (fill-pointer events)) (best nil) (best-events nil))
                         (dolist (x (rest term))
                           (let ((e (m x pos)))
                             (when (and e (or (null best) (> e best)))
                               (setf best e best-events (subseq events fp)))
                             (restore fp)
                             (when (and best (eq choice :first)) (return))))
                         (when best
                           (loop for ev across best-events do (vector-push-extend ev events)))
                         best))
                 (:nt (let ((fp (fill-pointer events)))
                        (vector-push-extend (list :open (second term) pos) events)
                        (let ((e (m (prod-term (find-prod (second term) prods)) pos)))
                          (if e
                              (progn (vector-push-extend (list :close e) events) e)
                              (progn (restore fp) nil))))))))
      (let ((end (m (list :nt start) 0)))
        (values end (coerce events 'list))))))

(defparameter +command-productions+
  '("moveto" "closepath" "lineto" "horizontal-lineto" "vertical-lineto" "curveto"
    "smooth-curveto" "quadratic-bezier-curveto" "smooth-quadratic-bezier-curveto"
    "elliptical-arc")
  "The productions that are one command letter and its arguments.")

(defparameter +argument-productions+ '("coordinate" "nonnegative-number" "number" "flag")
  "The productions whose text is one argument of a command; the outermost
   of them is the argument (number inside coordinate is not another).")

(defun spine (input end events)
  "The parse as one comparable line: each command as its letter and its
   arguments' text, `M(100 -200) L(20 20)', then `|END' (the first offset
   not consumed; INPUT's length when all of it was). The crate's
   path_grammar tests render their own events the same way and compare."
  (let ((stack '()) (args '()) (out '()))
    (dolist (ev events)
      (ecase (first ev)
        (:open (push (list (second ev) (third ev)) stack))
        (:close
         (destructuring-bind (name start) (pop stack)
           (cond ((and (member name +argument-productions+ :test #'string=)
                       (notany (lambda (s) (member (first s) +argument-productions+ :test #'string=))
                               stack))
                  (push (subseq input start (second ev)) args))
                 ((member name +command-productions+ :test #'string=)
                  (push (format nil "~c(~{~a~^ ~})" (char input start) (reverse args)) out)
                  (setf args '())))))))
    (format nil "~{~a ~}|~a" (reverse out) (or end "fail"))))

(defun split-string (string char)
  (loop with start = 0
        for i = (position char string :start start)
        collect (subseq string start (or i (length string)))
        while i
        do (setf start (1+ i))))

(defun example-pres ()
  "Every example (pre.xml) of *CHAPTERS*, as (CHAPTER . TEXT) in document
   order; a pre's chapter is the prefix of the nearest id before it."
  (let ((rs (string (code-char 30))) (us (string (code-char 31))))
    (loop for record in (split-string
                         (xq (format nil "string-join(for $p in //*:pre[tokenize(@class, '\\s+') = 'xml'] return concat(substring-before((($p/preceding::*[@id])[last()])/@id, '-'), '~a', string($p)), '~a')"
                                     us rs))
                         (char rs 0))
          for sep = (position (char us 0) record)
          for chapter = (and sep (subseq record 0 sep))
          when (and chapter (member chapter *chapters* :test #'string=))
            collect (cons chapter (subseq record (1+ sep))))))

(defun scan-example (text)
  "An example's SVG source TEXT → its start tags, (ELEMENT ((ATTR . VALUE)
   …)) in order, and the text of its style elements. A scanner for the
   example code the copy prints (some of it fragments, many naming an
   external DTD), not an XML parser: it reads `<name', then `attr=\"…\"'
   or `attr='…'' pairs to the tag's end, and skips comments, CDATA
   markers, declarations and end tags."
  (let ((i 0) (n (length text)) (tags '()) (styles '()))
    (flet ((name-char-p (c) (or (alphanumericp c) (find c ":_-."))))
      (loop
        (let ((lt (position #\< text :start i)))
          (unless lt (return))
          (setf i (1+ lt))
          (cond
            ((and (< (+ lt 3) n) (string= "<!--" text :start2 lt :end2 (+ lt 4)))
             (setf i (let ((e (search "-->" text :start2 lt))) (if e (+ e 3) n))))
            ((or (>= i n) (not (alpha-char-p (char text i)))))
            (t
             (let* ((e (or (position-if-not #'name-char-p text :start i) n))
                    (element (subseq text i e))
                    (attrs '()))
               (setf i e)
               (loop
                 (setf i (or (position-if-not (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return))) text :start i) n))
                 (when (or (>= i n) (find (char text i) "/>")) (return))
                 (let* ((ae (or (position-if-not #'name-char-p text :start i) n))
                        (attr (subseq text i ae))
                        (equals (position-if-not (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return))) text :start ae)))
                   (unless (and (plusp (length attr)) equals (char= (char text equals) #\=)) (return))
                   (let* ((q (position-if-not (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return))) text :start (1+ equals)))
                          (qc (and q (char text q)))
                          (close (and qc (find qc "\"'") (position qc text :start (1+ q)))))
                     (unless close (return))
                     (push (cons attr (subseq text (1+ q) close)) attrs)
                     (setf i (1+ close)))))
               (push (list element (nreverse attrs)) tags)
               (when (string= element "style")
                 (let* ((gt (position #\> text :start i))
                        (end (and gt (search "</style>" text :start2 gt))))
                   (when end
                     (push (subseq text (1+ gt) end) styles)
                     (setf i end))))))))))
    (values (nreverse tags) (nreverse styles))))

(defun cell-kind (element attr)
  "Which micro-syntax ATTR on ELEMENT is written in, or NIL: path,
   transform, style, class, paint, color, length, or coordinates (a text
   element's x / y, a list)."
  (cond ((string= attr "d") "path")
        ((string= attr "transform") "transform")
        ((string= attr "style") "style")
        ((string= attr "class") "class")
        ((member attr '("fill" "stroke") :test #'string=) "paint")
        ((member attr '("color" "stop-color" "flood-color" "lighting-color") :test #'string=) "color")
        ((and (member attr '("x" "y") :test #'string=)
              (member element '("text" "tspan" "tref" "altGlyph") :test #'string=))
         "coordinates")
        ((member attr '("x" "y" "width" "height" "rx" "ry" "cx" "cy" "r" "x1" "y1" "x2" "y2"
                        "stroke-width" "font-size")
                 :test #'string=)
         "length")))

(defun example-cells ()
  "Every micro-syntax value in the chapters' examples, as (KIND CHAPTER
   EXAMPLE ATTR VALUE) in document order: each attribute CELL-KIND names,
   and each declaration block of a style element (KIND \"declarations\",
   ATTR the selector). EXAMPLE is the example's own name from its title
   (`Example cubic01 - …' gives cubic01), else CHAPTER#N."
  (let ((cells '()) (ordinal (make-hash-table :test #'equal)))
    (loop for (chapter . text) in (example-pres)
          for k = (incf (gethash chapter ordinal 0))
          for title = (search "<title>Example " text)
          for label = (if title
                          (let* ((s (+ title (length "<title>Example ")))
                                 (e (position-if (lambda (c) (member c '(#\Space #\Newline #\< #\-))) text :start s)))
                            (subseq text s e))
                          (format nil "~a#~d" chapter k))
          do (multiple-value-bind (tags styles) (scan-example text)
               (loop for (element attrs) in tags
                     do (loop for (attr . value) in attrs
                              for kind = (cell-kind element attr)
                              when kind do (push (list kind chapter label attr value) cells)))
               (dolist (sheet styles)
                 (loop with i = 0
                       for open = (position #\{ sheet :start i)
                       for close = (and open (position #\} sheet :start open))
                       while close
                       do (let* ((from (max i
                                            (1+ (or (position #\Newline sheet :end open :from-end t) -1))
                                            (let ((cd (search "[CDATA[" sheet :end2 open :from-end t)))
                                              (if cd (+ cd 7) 0))))
                                 (selector (string-trim '(#\Space #\Tab #\Newline #\Return) (subseq sheet from open))))
                            (push (list "declarations" chapter label selector (subseq sheet (1+ open) close)) cells)
                            (setf i (1+ close)))))))
    (nreverse cells)))

(defun keyword-cells ()
  "§4.4's table of recognized colour keywords as cells (\"color-keyword\"
   \"types\" \"4.4\" NAME VALUE), VALUE the table's rgb(…) as written: what
   the crate's hand-written table is checked against."
  (let ((rs (string (code-char 30))) (us (string (code-char 31))))
    (loop for row in (split-string
                      (xq (format nil "string-join(for $r in //*:table[tokenize(@class, '\\s+') = 'color-keywords']//*:tr[matches(*:td/*:span[@class = 'prop-value'], '^\\s*[a-z]+\\s*$')] return concat(normalize-space($r/*:td/*:span[@class = 'prop-value']), '~a', $r/*:td/*:span[@class = 'color-keyword-value']), '~a')"
                                  us rs))
                      (char rs 0))
          for sep = (position (char us 0) row)
          when sep
            collect (list "color-keyword" "types" "4.4" (subseq row 0 sep) (subseq row (1+ sep))))))

(defun rust-fn-name (name)
  "A production's function: svg-path → svg_path."
  (substitute #\_ #\- name))

(defun rust-variant (name)
  "A production's Rule variant: svg-path → SvgPath."
  (remove #\- (string-capitalize name)))

(defun rust-byte-string (string)
  "STRING (ASCII, as every literal of §8.3.9 is) as a Rust byte string."
  (with-output-to-string (out)
    (write-string "b\"" out)
    (loop for c across string
          do (unless (< 31 (char-code c) 127)
               (error "§8.3.9: a literal outside printable ASCII: ~s" string))
             (when (find c "\"\\") (write-char #\\ out))
             (write-char c out))
    (write-char #\" out)))

(defun rust-term (term owner helpers)
  "TERM as a Rust expression of type bool over `p: &mut Parser' that, on
   failure, leaves the parser as it found it. A compound term below a
   production becomes a helper function OWNER_tN, pushed onto HELPERS (a
   cons whose car is the list and whose cdr counts); the expression calls
   it. Leaves are inline calls."
  (labels ((helper (body)
             (let ((name (format nil "~a_t~d" (rust-fn-name owner) (incf (cdr helpers)))))
               (push (format nil "fn ~a(p: &mut Parser) -> bool {~%~a}~%" name body) (car helpers))
               (format nil "~a(p)" name)))
           (callable (x)
             ;; an alternative, as a fn(&mut Parser) -> bool value
             (let ((e (rust-term x owner helpers)))
               (if (and (> (length e) 3) (string= "(p)" e :start2 (- (length e) 3))
                        (not (find #\. e)))
                   (subseq e 0 (- (length e) 3))
                   (format nil "|p: &mut Parser| ~a" e)))))
    (ecase (first term)
      (:lit (format nil "p.lit(~a)" (rust-byte-string (second term))))
      (:char (format nil "p.byte(0x~2,'0x)" (second term)))
      (:nt (format nil "~a(p)" (rust-fn-name (second term))))
      (:opt (helper (format nil "    let _ = ~a;~%    true~%" (rust-term (second term) owner helpers))))
      (:star (helper (format nil "    while ~a {}~%    true~%" (rust-term (second term) owner helpers))))
      (:plus (let ((x (rust-term (second term) owner helpers)))
               (helper (format nil "    if !~a {~%        return false;~%    }~%    while ~a {}~%    true~%" x x))))
      (:seq (helper (format nil "    let m = p.mark();~%~{    if !~a {~%        p.reset(m);~%        return false;~%    }~%~}    true~%"
                            (mapcar (lambda (x) (rust-term x owner helpers)) (rest term)))))
      (:alt (format nil "p.longest(&[~{~a~^, ~}])" (mapcar #'callable (rest term)))))))

(defun rust-production (prod)
  "PROD as Rust: its helpers, then its function, which opens a node for it,
   matches its term (a list as a loop: the item, then separators and item
   while they match) and closes the node or abandons it. The doc comment
   is the production as the copy writes it."
  (let* ((helpers (cons '() 0))
         (name (prod-name prod))
         (shape (prod-list-shape prod))
         (body (if shape
                   (let ((item (rust-term (car shape) name helpers))
                         (next (rust-term (cons :seq (append (cdr shape) (list (car shape)))) name helpers)))
                     (format nil "    // a list, `~a: A | A S ~a', read as A (S A)*~%    if ~a {~%        while ~a {}~%        p.close();~%        true~%    } else {~%        p.abandon(m);~%        false~%    }~%"
                             name name item next))
                   (format nil "    if ~a {~%        p.close();~%        true~%    } else {~%        p.abandon(m);~%        false~%    }~%"
                           (rust-term (prod-term prod) name helpers)))))
    (format nil "~{~a~%~}/// ~a:~%///     ~a~%pub fn ~a(p: &mut Parser) -> bool {~%    let m = p.open(Rule::~a);~%~a}~%"
            (reverse (car helpers)) name (prod-source prod) (rust-fn-name name) (rust-variant name) body)))

(defun emit-rust (prods text)
  "The whole of path_grammar.rs: the provenance, §8.3.9 as the copy writes
   it, the Rule enum, then one function per production in the copy's order."
  (with-output-to-string (out)
    (format out "// GENERATED by cl-xml-vocabularies tools/svg-path-grammar.lisp (internal record of 2026-11-14)
// from specs/svg11-rec2e.xml, SVG 1.1 (Second Edition) §8.3.9 \"The grammar
// for path data\" (h3#paths-PathDataBNF). DO NOT EDIT: regenerate, and check
// with (svg-path-grammar:check \"…/crates/svg-syntax/\") — a re-run, no diff.
//
// Every alternation is LONGEST-MATCH (Parser::longest), as §8.3.9 says: \"The
// processing of the BNF must consume as much of a given BNF production as
// possible, stopping at the point when a character is encountered which no
// longer satisfies the production.\" Each right-recursive list `P: A | A S P'
// is a loop (A, then S A while they match), the generator having checked that
// no character S can consume can begin A. Each production opens a node
// (Rule) in the parser's events; crate::path reads them.
//
// The grammar, verbatim:
//~%")
    (with-input-from-string (in text)
      (loop for line = (read-line in nil)
            while line
            do (format out "//~@[ ~a~]~%" (and (plusp (length (string-right-trim " " line)))
                                               (string-right-trim " " line)))))
    (format out "~%use crate::cst::Parser;~%~%/// The productions of §8.3.9, one node kind each.~%#[derive(Clone, Copy, Debug, PartialEq, Eq)]~%pub enum Rule {~%~{    ~a,~%~}}~%~%"
            (mapcar (lambda (p) (rust-variant (prod-name p))) prods))
    (format out "impl Rule {~%    /// The production's name as §8.3.9 writes it.~%    pub fn name(self) -> &'static str {~%        match self {~%~{            ~a~%~}        }~%    }~%}~%"
            (mapcar (lambda (p) (format nil "Rule::~a => ~s," (rust-variant (prod-name p)) (prod-name p))) prods))
    (dolist (p prods)
      (format out "~%~a" (rust-production p)))))

(defun tsv-field (string)
  "STRING as one TSV field: backslash, tab, newline and return escaped as
   \\\\ \\t \\n \\r (the crate's tests unescape the same four)."
  (with-output-to-string (out)
    (loop for c across string
          do (case c
               (#\\ (write-string "\\\\" out))
               (#\Tab (write-string "\\t" out))
               (#\Newline (write-string "\\n" out))
               (#\Return (write-string "\\r" out))
               (t (write-char c out))))))

(defun tsv-unfield (field)
  "TSV-FIELD's inverse."
  (with-output-to-string (out)
    (loop with i = 0
          while (< i (length field))
          do (let ((c (char field i)))
               (if (and (char= c #\\) (< (1+ i) (length field)))
                   (progn (write-char (ecase (char field (1+ i))
                                        (#\\ #\\) (#\t #\Tab) (#\n #\Newline) (#\r #\Return))
                                      out)
                          (incf i 2))
                   (progn (write-char c out) (incf i)))))))

(defun tsv-line (fields)
  "FIELDS (strings) as one TSV line, each TSV-FIELD-escaped, tab-separated."
  (format nil "~{~a~}" (loop for (f . more) on fields
                                collect (tsv-field f)
                                when more collect (string #\Tab))))

(defun hand-cell-inputs (crate-dir)
  "The inputs of the crate's own path cells, tests/data/path-cells.tsv (the
   first field of each line; `#' lines are comments), so the second reading
   covers them too. None when the file is not there yet."
  (let ((file (merge-pathnames "tests/data/path-cells.tsv" crate-dir)))
    (when (probe-file file)
      (with-open-file (in file :external-format :utf-8)
        (loop for line = (read-line in nil)
              while line
              unless (or (zerop (length line)) (char= (char line 0) #\#))
                collect (tsv-unfield (subseq line 0 (position #\Tab line))))))))

(defun generated-files (crate-dir)
  "What a run writes into CRATE-DIR, as ((RELATIVE-PATH . TEXT) …):
   src/path_grammar.rs, the parser; tests/data/spec-examples.tsv, the
   examples' micro-syntax values (kind, chapter, example, attribute,
   value) and §4.4's keyword table (KEYWORD-CELLS); tests/data/path-oracle.tsv, this file's own reading (PARSE) of
   every path input — the examples' d values, then the crate's cells — as
   (source, input, longest-match spine, first-match spine)."
  (let* ((text (grammar-text))
         (prods (analyse (grammar text)))
         (cells (example-cells))
         (inputs (append (loop for (kind chapter label nil value) in cells
                               when (string= kind "path")
                                 collect (cons (format nil "~a:~a" chapter label) value))
                         (mapcar (lambda (in) (cons "cell" in)) (hand-cell-inputs crate-dir)))))
    (list
     (cons "src/path_grammar.rs" (emit-rust prods text))
     (cons "tests/data/spec-examples.tsv"
           (with-output-to-string (out)
             (format out "# GENERATED by cl-xml-vocabularies tools/svg-path-grammar.lisp (internal record of 2026-11-14) from~%# specs/svg11-rec2e.xml: every micro-syntax value in the examples of chapters~%# ~{~a~^, ~}. kind, chapter, example, attribute, value.~%"
                     *chapters*)
             (loop for cell in (append cells (keyword-cells))
                   do (format out "~a~%" (tsv-line cell)))))
     (cons "tests/data/path-oracle.tsv"
           (with-output-to-string (out)
             (format out "# GENERATED by cl-xml-vocabularies tools/svg-path-grammar.lisp (internal record of 2026-11-14): its own~%# reading of §8.3.9 (PARSE, the terms as written, recursion and all) of every~%# path input. source, input, longest-match spine, first-match spine.~%")
             (loop for (source . input) in inputs
                   do (format out "~a~%"
                              (tsv-line
                               (list source input
                                     (multiple-value-call #'spine input (parse prods input))
                                     (multiple-value-call #'spine input (parse prods input :choice :first)))))))))))

(defun generate (crate-dir)
  "Write GENERATED-FILES into CRATE-DIR (the Rust checkout's
   crates/svg-syntax/). Returns the paths written."
  (loop for (relative . text) in (generated-files crate-dir)
        for path = (merge-pathnames relative crate-dir)
        do (ensure-directories-exist path)
           (with-open-file (out path :direction :output :if-exists :supersede
                                     :external-format :utf-8)
             (write-string text out))
        collect (namestring path)))

(defun check (crate-dir)
  "THE REGENERATION CHECK: is every generated file in CRATE-DIR
   byte-for-byte what a run makes now? Writes nothing. Returns T, or NIL
   and one line per file that differs or is missing, naming the first
   differing position."
  (let ((problems
          (loop for (relative . want) in (generated-files crate-dir)
                for path = (merge-pathnames relative crate-dir)
                for have = (and (probe-file path)
                                (with-open-file (in path :external-format :utf-8)
                                  (let ((s (make-string (file-length in))))
                                    (subseq s 0 (read-sequence s in)))))
                unless (equal have want)
                  collect (if have
                              (format nil "~a: differs at character ~d (~d / ~d)"
                                      relative (mismatch have want) (length have) (length want))
                              (format nil "~a: missing" relative)))))
    (format t "~&svg-path-grammar check: ~:[~d file~:p differ~;every generated file is what a run makes~*~]~%~{  ~a~%~}"
            (null problems) (length problems) problems)
    (values (null problems) problems)))

(defun crate-dir ()
  "The Rust port's crates/svg-syntax/, DISCOVERED as
   tools/compile-stylesheet-rust.lisp's RUST-TREE discovers the port: the
   checkout RUST_XML_VOCABULARIES names; else one nested in this tree or
   beside it, whichever holds a Cargo.toml. NIL when that checkout has no
   crates/svg-syntax/Cargo.toml (a checkout from before internal record of 2026-11-14) or there
   is no checkout (internal record of 2026-11-14)."
  (let* ((named (uiop:getenv "RUST_XML_VOCABULARIES"))
         (candidates (if (and named (plusp (length named)))
                         (list (uiop:ensure-directory-pathname named))
                         (list (repo "rust-xml-vocabularies/") (repo "../rust-xml-vocabularies/"))))
         (tree (find-if (lambda (d) (probe-file (merge-pathnames "Cargo.toml" d))) candidates))
         (crate (and tree (merge-pathnames "crates/svg-syntax/" tree))))
    (and crate (probe-file (merge-pathnames "Cargo.toml" crate)) crate)))

(defun check-drift (&key (crate-dir (crate-dir)))
  "THE REGENERATION CHECK AS A GATE SUITE'S VERDICT (internal record of 2026-11-14, decision
   429), on rust-emit's CHECK-DRIFT terms: :MISSING-CHECKOUT when there is
   no crate to examine (CRATE-DIR NIL) — a skip, never a pass, since CHECK
   itself calls every generated file of a checkout without the crate
   `missing' and would redden every host whose port predates it; :OK when
   CHECK finds every generated file what a run makes; else CHECK's lines,
   one per file that differs or is missing. *ENV* is bound here, so the
   parsed copy is the run's, not the gate image's: run-all's RETAINED for
   the suite was 216 MB unbound, 190 MB bound — gate-shards' figure as the
   first suite of the same image (internal record of 2026-11-14 S3)."
  (if (null crate-dir)
      :missing-checkout
      (let ((*env* nil))
        (multiple-value-bind (ok problems) (check crate-dir)
          (if ok :ok problems)))))
