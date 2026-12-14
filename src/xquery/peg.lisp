;;;; src/xquery/peg.lisp — what a generated production MEANS.
;;;;
;;;; This file is hand-written ONCE and is the whole interpretation of
;;;; the 239 forms in grammar-31.lisp. Everything specific to XQuery
;;;; that a recogniser cannot get from the productions alone lives next
;;;; door in notes.lisp, one implementation per named grammar note.
;;;;
;;;; WHY A SCANNERLESS RECURSIVE-DESCENT RECOGNISER IS ADMISSIBLE HERE.
;;;; Not because it usually works — because the extracted grammar was
;;;; measured (tools/xquery-grammar.lisp REPORT, 2026-08-29):
;;;;
;;;;   productions .................. 239
;;;;   undefined references ......... 0
;;;;   LEFT-RECURSIVE ............... 0      <- the one that matters
;;;;   unreachable from Module ...... 2      Comment, CommentContents
;;;;   references carried as markup . 469 of 479
;;;;
;;;; Zero left-recursive productions is what makes descent terminate,
;;;; and it is COMPUTED from the extracted terms rather than assumed
;;;; from the reputation of the grammar. The two unreachable
;;;; productions are not a defect either: gn:comments says in so many
;;;; words that "the Comment symbol does not explicitly appear on the
;;;; right-hand side of the grammar (except in its own production)", so
;;;; the reachability graph independently states the note.
;;;;
;;;; ORDERED CHOICE. `|' in the REC is unordered; a PEG's is ordered,
;;;; and the difference is not cosmetic. Three of the seven notes exist
;;;; precisely because the grammar as written is ambiguous or needs
;;;; lookahead — so the places where ordering matters are places the
;;;; specification already names. Where a note governs a production,
;;;; notes.lisp installs the disambiguation and cites the anchor.
;;;;
;;;; PROTOTYPE HONESTY. This is a prototype of a WORKFLOW. It does not
;;;; claim to parse all of XQuery 3.1; it claims that every part of it
;;;; traces to a numbered production or a named note, and it reports
;;;; what it covers rather than asserting coverage.

(in-package #:cl-xml-vocabularies/xquery)

;;; Defined in notes.lisp, which loads after this file because it needs
;;; the term matcher. Declared here so the forward reference is stated
;;; rather than warned about: these three ARE the seams where the
;;; generated recogniser hands control to a named grammar note.
(declaim (ftype function skip-whitespace-and-comments   ; gn:comments + A.2.4.1
                         keyword-boundary-ok-p          ; A.2.4.1
                         production-lexical-p           ; ws:explicit + xgc:xml-version
                         match-xml-production))         ; xgc:xml-version

;;; ---------------------------------------------------------------
;;; registries — filled by the GENERATED file

(defstruct production
  number name id term notes
  ;; True when the REC marks this production /* ws: explicit */. NOT the
  ;; same question as "is this production lexical" — see
  ;; PRODUCTION-LEXICAL-P in notes.lisp, which two notes answer, not one.
  explicit-ws)

(defvar *productions* (make-hash-table :test #'equal)
  "Production name -> PRODUCTION. Populated by grammar-31.lisp.")

(defvar *production-order* '()
  "Production names in specification order (reversed while loading).")

(defvar *grammar-notes* '()
  "The REC's note catalogue: (:anchor :label :governs). THE AUDIT
   SURFACE — notes.lisp is checked against this and not against a list
   anybody typed.")

(defvar *reserved-function-names* '()
  "A.3, copied from the REC.")

(defvar *grammar-prose* (make-hash-table :test #'equal)
  "Anchor -> (label . text), the specification's own words. notes.lisp
   inlines these verbatim; CHECK-INLINED-PROSE compares the two.")

(defmacro register-grammar-notes (&rest entries)
  `(setf *grammar-notes* ',entries))

(defmacro register-reserved-function-names (&rest names)
  `(setf *reserved-function-names* ',names))

(defvar *anchor-graph* (make-hash-table :test #'equal)
  "Anchor -> a plist: :section (where it lives), :inbound (count),
   :referenced-by ((section . count) ...), :references ((target count
   annotated-p) ...).

   THE SPECIFICATION'S OWN CROSS-REFERENCE GRAPH, BOTH WAYS. The prose
   of a specification carries links as markup exactly as its grammar
   does — a fact this pipeline got right for scrap tables and wrong for
   prose until it was asked about. The REC's links are one-way, so the
   inbound direction is SYNTHESISED here: that is the DITA reltable
   idea applied to a document that has no reltable, and it is the
   direction that answers `what should I read about this rule'.
   See findings.lisp, follow-the-anchor-graph-backwards.")

(defmacro register-anchor-graph (&rest entries)
  `(dolist (e ',entries)
     (setf (gethash (first e) *anchor-graph*) (rest e))))

(defun reading-list-for (anchor)
  "The sections that reference ANCHOR, most-referencing first. Starting
   from a grammar note, this is what to read before writing code
   against it."
  (getf (gethash anchor *anchor-graph*) :referenced-by))

(defun references-from (anchor &key annotated-only)
  "What ANCHOR's own prose points at."
  (let ((refs (getf (gethash anchor *anchor-graph*) :references)))
    (if annotated-only (remove-if-not #'third refs) refs)))

(defun anchor-home (anchor) (getf (gethash anchor *anchor-graph*) :section))

(defun reltable ()
  "Every edge between two ANNOTATED anchors, as (FROM TO COUNT) — the
   relationship table the REC does not publish, derived from the links
   it does."
  (let ((out '()))
    (maphash (lambda (anchor plist)
               (declare (ignore plist))
               (dolist (r (references-from anchor :annotated-only t))
                 (push (list anchor (first r) (second r)) out)))
             *anchor-graph*)
    (sort out (lambda (a b) (or (string< (first a) (first b))
                                (and (string= (first a) (first b))
                                     (string< (second a) (second b))))))))

(defun check-graph-closure ()
  "SIMULATED BIDIRECTIONALITY, asserted rather than assumed. For every
   outbound edge from anchor A to an annotated anchor T, T's inbound
   list must record the section A lives in. If it does not, the two
   halves of the graph disagree and at least one of them is lying about
   the document.

   Returns NIL when closed, else the broken edges."
  (let ((broken '()))
    (maphash
     (lambda (anchor plist)
       (let ((home (getf plist :section)))
         (dolist (r (remove-if-not #'third (getf plist :references)))
           (let* ((target (first r))
                  (inbound (getf (gethash target *anchor-graph*) :referenced-by)))
             (unless (assoc home inbound :test #'string=)
               (push (list :from anchor :in home :to target
                           :not-in (mapcar #'car inbound))
                     broken))))))
     *anchor-graph*)
    broken))

(defvar *terminal-classes* (make-hash-table :test #'equal)
  "A.2.2's \"delimiting\" and \"non-delimiting\" lists, copied from the
   REC. The separation rule between adjacent terminals is stated over
   exactly these two sets — see notes.lisp, id-terminal-delimitation.")

(defmacro register-terminal-classes (&rest classes)
  `(dolist (c ',classes)
     (setf (gethash (first c) *terminal-classes*) (rest c))))

(defvar *prose-order* '()
  "Anchors in the order the artefact carries them. A hash table has no
   order, and the annotated document must follow the specification's.")

(defmacro register-grammar-prose (&rest blocks)
  `(dolist (b ',blocks)
     (setf (gethash (first b) *grammar-prose*) (cons (second b) (third b)))
     (setf *prose-order* (append *prose-order* (list (first b))))))

(defmacro define-production ((number name &key id notes lexical) term)
  "One production of XQuery 3.1. Every call to this macro was written by
   tools/xquery-grammar.lisp out of the REC's own markup; none was
   written by reading the specification."
  `(let ((p (make-production :number ,number :name ,name :id ,id
                             :notes ',notes :explicit-ws ,lexical
                             :term ',term)))
     (setf (gethash ,name *productions*) p)
     (pushnew ,name *production-order* :test #'string=)
     p))

(defvar *productions-40* (make-hash-table :test #'equal)
  "Production name -> PRODUCTION, the XQuery 4.0 draft's appendix A.1 (the
   QT4CG Editor's Draft grammar-40.lisp's header names). Populated by
   grammar-40.lisp, complete: all 299. A production here is INERT until
   its name is in *ADOPTED-40-PRODUCTIONS* (2026-10-11).")

(defvar *reserved-function-names-40* '()
  "XQuery 4.0 A.4 Reserved Function Names, copied from the draft by
   grammar-40.lisp — the 3.1 list and xnode, enum, fn, jnode, record,
   type. What RESERVED-FUNCTION-NAME-P reads under :4.0.")

(defmacro register-reserved-function-names-40 (&rest names)
  `(setf *reserved-function-names-40* ',names))

(defvar *unreserved-name-keywords-40* '()
  "XQuery 4.0 A.1.2 Constraint: unreserved-name's list, copied from the
   draft by grammar-40.lisp — the literal terminals (and, div, for, return,
   union, …) that a computed node constructor's name may not be when it is
   written as a plain NCName. What UNRESERVED-NODE-NAME-P reads under
   :4.0 (notes.lisp; 2026-10-12, Y3).")

(defmacro register-unreserved-name-keywords-40 (&rest names)
  `(setf *unreserved-name-keywords-40* ',names))

(defvar *terminal-classes-40* '()
  "XQuery 4.0 A.3.2 Terminal Delimitation's two lists, ((\"delimiting\" .
   TERMS) (\"non-delimiting\" . TERMS)), copied from the draft by
   grammar-40.lisp — XQuery 3.1 A.2.2's and the 28 literal terminals the
   draft adds (but, with, otherwise, follows, precedes, coerce, …). What
   NON-DELIMITING-LITERAL-P reads for the XQuery reader under :4.0
   (internal record of 2026-11-18, decision of 2026-11-17).")

(defmacro register-terminal-classes-40 (&rest classes)
  `(setf *terminal-classes-40* ',classes))

(defmacro define-production-40 ((number name &key id notes lexical) term)
  "One production of the XQuery 4.0 draft, written by
   tools/xquery-grammar.lisp (GENERATE-40) out of the draft's own markup.
   NUMBER is the row's ordinal in the draft, which numbers no production."
  `(setf (gethash ,name *productions-40*)
         (make-production :number ,number :name ,name :id ,id
                          :notes ',notes :explicit-ws ,lexical
                          :term ',term)))

(defvar *adopted-40-productions* (make-hash-table :test #'equal)
  "The names whose XQuery 4.0 production the reader reads under :4.0 — a
   set, name -> T, filled by ADOPT-40-PRODUCTIONS beside the actions that
   read each one (actions.lisp). THE 4.0 GRAMMAR IS A DELTA: the 3.1
   grammar with the adopted productions replaced, so a 4.0 production the
   reader has no action for cannot change how a 3.1 query reads under
   :4.0, and the list of adopted names is the measure of what 4.0 syntax
   is read (2026-10-11).

   :ALL instead of a table makes every 4.0 production the reading — the
   whole draft grammar as a RECOGNISER, for measuring which production a
   refused query needs (no action exists for most of it).")

(defun adopt-40-productions (&rest names)
  "Make each of NAMES read as its XQuery 4.0 production under :4.0. A name
   the draft's grammar does not define is refused, and so is an adopted
   production that refers to a name neither grammar defines: the delta
   must close over the 3.1 grammar it replaces part of."
  (dolist (name names names)
    (let ((p (or (gethash name *productions-40*)
                 (error "~S is not a production of the XQuery 4.0 draft" name))))
      (labels ((walk (term)
                 (case (first term)
                   (:nt (unless (or (gethash (second term) *productions-40*)
                                    (gethash (second term) *productions*))
                          (error "4.0 production ~S refers to ~S, which no grammar defines"
                                 name (second term))))
                   ((:lit :class :xml-nt) nil)
                   (t (mapc #'walk (rest term))))))
        (walk (production-term p)))
      (setf (gethash name *adopted-40-productions*) t))))

;;; ---------------------------------------------------------------
;;; a second named grammar: XPath 3.1 (internal record of 2026-10-28, 2026-10-28)
;;;
;;; The XPath 3.1 REC's appendix A.1, extracted by the same stylesheet and
;;; generator as grammar-31 (tools/xquery-grammar.sh xpath-rec31) into
;;; grammar-xpath-31.lisp. Its registrations go into tables of their own,
;;; so loading it changes nothing the XQuery reader reads; a parse reads it
;;; only while *GRAMMAR* is :XPATH-31 (PARSE-XPATH-31, reader.lisp).

(defvar *grammar* :xquery
  "The named grammar a parse reads: :XQUERY — the XQuery 3.1 REC's
   (grammar-31), with the adopted XQuery 4.0 productions under :4.0 — or
   :XPATH-31, the XPath 3.1 REC's (grammar-xpath-31) and nothing else
   XQuery's, with the adopted XPath 4.0 productions (grammar-xpath-40)
   under :4.0 (internal record of 2026-10-28 S5). The name is the family's; the generation is
   CK:*LANGUAGE-VERSION*'s, as it is for XQuery.")

(defvar *productions-xpath-31* (make-hash-table :test #'equal)
  "Production name -> PRODUCTION, the XPath 3.1 REC's appendix A.1, all of
   them. Populated by grammar-xpath-31.lisp.")

(defvar *grammar-xpath-31* '()
  "The XPath 3.1 REC's registrations as grammar-xpath-31.lisp makes them: a
   plist of :NOTES, :RESERVED, :ANCHOR-GRAPH, :TERMINAL-CLASSES and :PROSE,
   each the entries as written there.")

(defmacro define-xpath-31-registrations (&rest pairs)
  "Define, for each (MACRO KEY) of PAIRS, the registration MACRO that
   grammar-xpath-31.lisp writes: it stores its entries, as written, under
   KEY of *GRAMMAR-XPATH-31*. The XQuery grammar's registrations under the
   same names without -XPATH-31 fill the XQuery reader's own tables."
  `(progn
     ,@(loop for (name key) in pairs
             collect `(defmacro ,name (&rest entries)
                        `(setf (getf *grammar-xpath-31* ,',key) ',entries)))))

(define-xpath-31-registrations
  (register-grammar-notes-xpath-31 :notes)
  (register-reserved-function-names-xpath-31 :reserved)
  (register-anchor-graph-xpath-31 :anchor-graph)
  (register-terminal-classes-xpath-31 :terminal-classes)
  (register-grammar-prose-xpath-31 :prose))

(defmacro define-production-xpath-31 ((number name &key id notes lexical) term)
  "One production of the XPath 3.1 REC, written by tools/xquery-grammar.lisp
   (GENERATE :GRAMMAR :XPATH-31) out of the REC's own markup."
  `(setf (gethash ,name *productions-xpath-31*)
         (make-production :number ,number :name ,name :id ,id
                          :notes ',notes :explicit-ws ,lexical
                          :term ',term)))

;;; ---------------------------------------------------------------
;;; the XPath 4.0 draft's grammar (internal record of 2026-10-28 S5, 2026-10-28)
;;;
;;; The XPath 4.0 draft's appendix A.1 (specs/xpath-40.xml, the QT4CG
;;; Editor's Draft of 13 October 2026), extracted by the XQuery 4.0
;;; draft's stylesheet and generator (tools/xquery-grammar.sh xpath-40)
;;; into grammar-xpath-40.lisp. It is to grammar-xpath-31 what grammar-40
;;; is to grammar-31: a DELTA. Under *GRAMMAR* :XPATH-31 and
;;; CK:*LANGUAGE-VERSION* :4.0 (PARSE-XPATH-40), a name the reader has
;;; adopted (*ADOPTED-40-PRODUCTIONS*) answers the XPath 4.0 draft's
;;; production, every other name the XPath 3.1 REC's (BASE-PRODUCTION).
(defvar *productions-xpath-40* (make-hash-table :test #'equal)
  "Production name -> PRODUCTION, the XPath 4.0 draft's appendix A.1, all
   of them. Populated by grammar-xpath-40.lisp; read only as a delta over
   *PRODUCTIONS-XPATH-31* (BASE-PRODUCTION).")

(defvar *grammar-xpath-40* '()
  "The XPath 4.0 draft's registrations as grammar-xpath-40.lisp makes them:
   a plist of :RESERVED (A.4 Reserved Function Names), :UNRESERVED (the
   unreserved-name keywords; none in XPath, which has no computed
   constructors) and :TERMINAL-CLASSES (XPath 4.0 A.3.2 Terminal
   Delimitation's two lists, which NON-DELIMITING-LITERAL-P reads under
   :4.0; internal record of 2026-11-18), each the entries as written there.")

(defvar *adopted-xpath-40-productions* (make-hash-table :test #'equal)
  "The names whose XPath 4.0 draft production the reader's XPath mode reads
   under :4.0 BESIDES the XQuery reader's (*ADOPTED-40-PRODUCTIONS*, which
   it reads too): names of XPath 3.1 productions that XQuery has no
   production of (XPath, ForExpr, LetExpr), or whose XQuery 4.0 production
   the XQuery reader does not adopt (QuantifiedExpr: its 3.1 production
   already has XQuery's TypeDeclaration). A table of its own, so adopting
   one for XPath cannot move how XQuery reads (internal record of 2026-10-29, 2026-10-29).
   Filled by ADOPT-XPATH-40-PRODUCTIONS beside the actions (actions.lisp).")

(defun adopt-xpath-40-productions (&rest names)
  "Make each of NAMES read, in the XPath mode under :4.0, as its XPath 4.0
   draft production. A name the XPath draft does not define is refused, and
   so is one whose production refers to a name neither XPath grammar
   defines, as ADOPT-40-PRODUCTIONS refuses for XQuery."
  (dolist (name names names)
    (let ((p (or (gethash name *productions-xpath-40*)
                 (error "~S is not a production of the XPath 4.0 draft" name))))
      (labels ((walk (term)
                 (case (first term)
                   (:nt (unless (or (gethash (second term) *productions-xpath-40*)
                                    (gethash (second term) *productions-xpath-31*))
                          (error "XPath 4.0 production ~S refers to ~S, which no XPath grammar defines"
                                 name (second term))))
                   ((:lit :class :xml-nt) nil)
                   (t (mapc #'walk (rest term))))))
        (walk (production-term p)))
      (setf (gethash name *adopted-xpath-40-productions*) t))))

(defmacro register-reserved-function-names-xpath-40 (&rest names)
  `(setf (getf *grammar-xpath-40* :reserved) ',names))

(defmacro register-unreserved-name-keywords-xpath-40 (&rest names)
  `(setf (getf *grammar-xpath-40* :unreserved) ',names))

(defmacro register-terminal-classes-xpath-40 (&rest classes)
  `(setf (getf *grammar-xpath-40* :terminal-classes) ',classes))

(defmacro define-production-xpath-40 ((number name &key id notes lexical) term)
  "One production of the XPath 4.0 draft, written by tools/xquery-grammar.lisp
   (GENERATE-40 :GRAMMAR :XPATH-40) out of the draft's own markup. NUMBER is
   the row's ordinal in the draft, which numbers no production."
  `(setf (gethash ,name *productions-xpath-40*)
         (make-production :number ,number :name ,name :id ,id
                          :notes ',notes :explicit-ws ,lexical
                          :term ',term)))

;;; ---------------------------------------------------------------
;;; the XSLT pattern grammars (internal record of 2026-10-29 S1, 2026-10-29)
;;;
;;; XSLT 3.0 §5.5.2's Pattern30 (grammar-xslt-patterns-30.lisp) and the XSLT
;;; 4.0 draft's appendix E (grammar-xslt-patterns-40.lisp), generated by
;;; tools/xquery-grammar.lisp (GENERATE-PATTERNS) out of the specifications'
;;; own markup. A pattern grammar is laid over XPath's: its terms name
;;; XPath's productions as (:nt NAME :xpath t). Each fills tables of its own;
;;; a parse reads one only while *PATTERN-PRODUCTIONS* is bound to it
;;; (RECOGNISE-XSLT-PATTERN-30, reader.lisp), over the XPath grammar in force.

(defmacro define-xslt-pattern-grammar (productions registrations define-production register-prose)
  "Define pattern grammar tables and the two forms its generated file
   writes: PRODUCTIONS (name -> PRODUCTION), REGISTRATIONS (a plist of
   :PROSE, the copied paragraphs, and :RESTRICTS, name -> the XPath
   production the pattern production restricts, or NIL), DEFINE-PRODUCTION
   and REGISTER-PROSE."
  `(progn
     (defvar ,productions (make-hash-table :test #'equal))
     (defvar ,registrations (list :prose '() :restricts (make-hash-table :test #'equal)))
     (defmacro ,register-prose (&rest blocks)
       `(setf (getf ,',registrations :prose) ',blocks))
     (defmacro ,define-production ((number name &key id notes lexical restricts) term)
       `(progn
          (setf (gethash ,name (getf ,',registrations :restricts)) ,restricts)
          (setf (gethash ,name ,',productions)
                (make-production :number ,number :name ,name :id ,id
                                 :notes ',notes :explicit-ws ,lexical
                                 :term ',term))))))

(define-xslt-pattern-grammar *productions-xslt-patterns-30* *grammar-xslt-patterns-30*
  define-production-xslt-patterns-30 register-grammar-prose-xslt-patterns-30)

(define-xslt-pattern-grammar *productions-xslt-patterns-40* *grammar-xslt-patterns-40*
  define-production-xslt-patterns-40 register-grammar-prose-xslt-patterns-40)

(defvar *pattern-productions* nil
  "A pattern grammar's productions table (*PRODUCTIONS-XSLT-PATTERNS-30*),
   laid over the grammar in force while bound: PRODUCTION answers a name
   it defines from it, every other name — the XPath productions its terms
   link to — from the grammar beneath. NIL, the default, reads no pattern
   grammar.")

(defun non-delimiting-literal-p (text)
  ;; The non-delimiting list of the grammar in force, by family and
  ;; generation: under *GRAMMAR* :XPATH-31 the XPath 3.1 REC's own (XPath
  ;; 3.1 A.2.2; internal record of 2026-10-28), or under :4.0 the XPath 4.0 draft's (XPath 4.0
  ;; A.3.2 Terminal Delimitation); else XQuery 3.1 A.2.2's, or under :4.0
  ;; XQuery 4.0 A.3.2's. Each 4.0 list is its 3.1 list with the draft's
  ;; keywords added (but, with, otherwise, follows, precedes, coerce, …),
  ;; so under 4.0 those need a separator too: until internal record of 2026-11-18 (decision
  ;; 590) every 4.0 reading delimited by the 3.1 list, and `$a butwith $b'
  ;; read as but-with. Defined after the XPath tables rather than beside
  ;; REGISTER-TERMINAL-CLASSES, which is why it reads them by name.
  (let ((v40 (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)))
    (member text (cond ((eq *grammar* :xpath-31)
                        (rest (assoc "non-delimiting"
                                     (getf (if v40 *grammar-xpath-40* *grammar-xpath-31*) :terminal-classes)
                                     :test #'string=)))
                       (v40 (rest (assoc "non-delimiting" *terminal-classes-40* :test #'string=)))
                       (t (gethash "non-delimiting" *terminal-classes*)))
            :test (lambda (tx entry) (and (eq (first entry) :lit) (string= tx (second entry)))))))

;;; ---------------------------------------------------------------
;;; grammar extensions — an optional extension's productions
;;; (docs/backlog/xquery-update.xhtml, 2026-10-23)

(defstruct grammar-extension
  key
  ;; name -> PRODUCTION, the productions only the extension defines
  (productions (make-hash-table :test #'equal))
  ;; ((NAME KIND . ARGS) …), the deltas on base productions
  deltas
  ;; (NAME . language version) -> PRODUCTION, each delta's result, filled
  ;; by every parse that first asks for a name (DERIVED-EXTENSION-
  ;; PRODUCTION) while the extension, registered once, is every thread's:
  ;; synchronized, or two threads' first parses corrupt it (internal record of 2026-11-24)
  (derived (host:make-hash-table* :test #'equal :synchronized t)))

(defvar *grammar-extensions* '()
  "(KEY . GRAMMAR-EXTENSION) for every optional extension whose system
   registered a grammar (REGISTER-GRAMMAR-EXTENSION). PRODUCTION reads one
   only while its KEY is in EVAL::*LOADED-EXTENSIONS*, so the core grammar
   is the grammar whenever no extension is on.")

(defun register-grammar-extension (key &key productions deltas)
  "Register the grammar of the optional extension KEY: PRODUCTIONS, each
   (NUMBER NAME TERM), the productions it adds, and DELTAS, each (NAME KIND
   . ARGS), what it does to a production of the grammar the language
   version selects, whichever that is:
     (NAME :add-alternatives TERM …)   NAME's (:alt …) gains the TERMs;
     (NAME :replace-term OLD NEW)      OLD, a term of NAME's, becomes NEW;
     (NAME :insert-level NUMBER LEVEL SUFFIX)
                                       NAME's first operand X becomes LEVEL,
                                       and LEVEL ::= X SUFFIX? is production
                                       NUMBER.
   A delta that does not apply to the base it meets is an error when it is
   first read: the extension was written against another grammar."
  (let ((ext (make-grammar-extension :key key :deltas deltas)))
    (loop for (number name term) in productions
          do (setf (gethash name (grammar-extension-productions ext))
                   (make-production :number number :name name
                                    :id (format nil "~(~a~)-~a" key name) :term term)))
    (setf *grammar-extensions*
          (acons key ext (remove key *grammar-extensions* :key #'car)))
    ext))

(defun derive-extension-production (ext name)
  "The production NAME has under EXT's deltas over the base grammar in
   force, or NIL when EXT has no delta for it (DERIVED-EXTENSION-PRODUCTION
   caches it)."
  (flet ((derived (base term)
           (let ((p (copy-production base)))
             (setf (production-term p) term)
             p))
         (first-operand (base)
           (let ((term (production-term base)))
             (unless (and (eq (first term) :seq) (eq (first (second term)) :nt))
               (error "grammar extension ~s: ~a does not begin with a nonterminal (~s)"
                      (grammar-extension-key ext) (production-name base) term))
             (second term))))
    (let ((delta (assoc name (grammar-extension-deltas ext) :test #'string=))
          (level (find-if (lambda (d) (and (eq (second d) :insert-level)
                                           (string= (fourth d) name)))
                          (grammar-extension-deltas ext))))
      (cond
        (level
         ;; LEVEL ::= X SUFFIX?, X the operand the level is inserted over
         (destructuring-bind (over kind number level-name suffix) level
           (declare (ignore kind level-name))
           (let ((base (base-production over)))
             (make-production :number number :name name
                              :id (format nil "~(~a~)-~a" (grammar-extension-key ext) name)
                              :term (list :seq (first-operand base) (list :opt suffix))))))
        (delta
         (let* ((base (base-production name))
                (term (production-term base)))
           (destructuring-bind (kind &rest args) (rest delta)
             (ecase kind
               (:add-alternatives
                (unless (eq (first term) :alt)
                  (error "grammar extension ~s: ~a is no alternation (~s)"
                         (grammar-extension-key ext) name term))
                (derived base (append term args)))
               (:replace-term
                (destructuring-bind (old new) args
                  (let ((replaced (subst new old term :test #'equal)))
                    (when (equal replaced term)
                      (error "grammar extension ~s: ~a has no term ~s"
                             (grammar-extension-key ext) name old))
                    (derived base replaced))))
               (:insert-level
                (destructuring-bind (number level-name suffix) args
                  (declare (ignore number suffix))
                  (first-operand base)
                  (derived base (list* :seq (list :nt level-name) (cddr term)))))))))))))

(defun derived-extension-production (ext name)
  "DERIVE-EXTENSION-PRODUCTION, once per NAME and language version."
  (let ((key (cons name cl-xml-vocabularies/coercion-kernel:*language-version*))
        (cache (grammar-extension-derived ext)))
    (multiple-value-bind (p hit) (gethash key cache)
      (if hit
          p
          (setf (gethash key cache) (derive-extension-production ext name))))))

(defun extension-production (name)
  "The production NAME has in the first extension that is on and defines
   or changes it, or NIL."
  (loop for (key . ext) in *grammar-extensions*
        when (member key eval::*loaded-extensions*)
          do (let ((p (or (gethash name (grammar-extension-productions ext))
                          (derived-extension-production ext name))))
               (when p (return p)))))

(defun production (name)
  "The production named NAME: the bound pattern grammar's
   (*PATTERN-PRODUCTIONS*, internal record of 2026-10-29), else an optional extension's that is on
   (EXTENSION-PRODUCTION), else BASE-PRODUCTION's.

   The extensions are XQuery's alone: XQUF 3.0 extends the XQuery grammar,
   so the XPath mode (*GRAMMAR* :XPATH-31) never reads one. It also keeps
   DERIVED-EXTENSION-PRODUCTION's cache, keyed by name and language version,
   to derivations over XQuery's productions: an ExprSingle derived over
   XPath's, naming ForExpr, had been answering the XQuery reader under :4.0
   (gate i37g, 2026-10-29: 12,668 qt4-gate cases, `no production named
   ForExpr')."
  (or (and *pattern-productions* (gethash name *pattern-productions*))
      (and *grammar-extensions* eval::*loaded-extensions*
           (not (eq *grammar* :xpath-31))
           (extension-production name))
      (base-production name)))

(defun base-production (name)
  "The production named NAME in the grammar of the language version in
   force: under :4.0 (CK:*LANGUAGE-VERSION*) an ADOPTED name answers the
   XQuery 4.0 draft's production (*ADOPTED-40-PRODUCTIONS*), every other
   name — and every name under :3.1 — the XQuery 3.1 REC's. A parse reads
   the version once per call here and the memo lives for one parse, so one
   parse never mixes the two readings of a name.

   A name ONLY the draft defines is the draft's under :4.0 without being
   adopted (2026-10-12, Y4): no 3.1 production refers to such a name, so it
   is reachable only from an adopted production, whose right-hand side
   means what the draft says it means — CastTarget's ArrayType, say. What
   the reader has no action for is then refused by NAME when it is read
   (XQUERY-UNSUPPORTED-PRODUCTION), not by a missing production.

   Under *GRAMMAR* :XPATH-31 the name is the XPath 3.1 REC's and nothing
   else's: that grammar is read whole, never mixed with XQuery's
   (internal record of 2026-10-28, 2026-10-28). Under :4.0 as well, the XPath 4.0 draft's is
   its delta, as XQuery 4.0's is grammar-31's: an adopted name the XPath
   draft defines answers its production, a name only the XPath draft
   defines answers it too, every other name the XPath 3.1 REC's
   (internal record of 2026-10-28 S5). The XPath mode's adopted names are the XQuery reader's
   and its own (*ADOPTED-XPATH-40-PRODUCTIONS*, internal record of 2026-10-29)."
  (when (eq *grammar* :xpath-31)
    (return-from base-production
      (let ((v40 (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)))
        (or (and v40
                 (let ((adopted *adopted-40-productions*))
                   (and (or (eq adopted :all) (gethash name adopted)
                            (gethash name *adopted-xpath-40-productions*))
                        (gethash name *productions-xpath-40*))))
            (gethash name *productions-xpath-31*)
            (and v40 (gethash name *productions-xpath-40*))
            (error "no XPath ~:[3.1~;4.0~] production named ~S" v40 name)))))
  (or (and (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
           (let ((adopted *adopted-40-productions*))
             (and (or (eq adopted :all) (gethash name adopted))
                  (gethash name *productions-40*))))
      (gethash name *productions*)
      (and (eq cl-xml-vocabularies/coercion-kernel:*language-version* :4.0)
           (gethash name *productions-40*))
      (error "no production named ~S" name)))

(defun productions-in-order ()
  (sort (loop for p being the hash-values of *productions* collect p) #'< :key #'production-number))

(defun productions-with-note (anchor)
  (remove-if-not (lambda (p) (member anchor (production-notes p) :test #'string=))
                 (productions-in-order)))

;;; ---------------------------------------------------------------
;;; character classes
;;;
;;; The REC writes these as text, e.g. [^"&] or [#x20-#xD7FF] or
;;; [a-zA-Z]. Compiled once per distinct source string.

(defstruct charclass negate ranges source)

(defvar *charclasses* (host:make-hash-table* :test #'equal :synchronized t)
  "Character-class source -> its compiled ranges (COMPILE-CHARCLASS).
   Synchronized because readers on several threads compile at once
   (internal record of 2026-11-24).")

(defun compile-charclass (source)
  (or (gethash source *charclasses*)
      (setf (gethash source *charclasses*)
            (let ((i 0) (n (length source)) (negate nil) (ranges '()))
              (when (and (plusp n) (char= (char source 0) #\^))
                (setf negate t i 1))
              (labels ((one ()
                         ;; #xHHHH or a literal character
                         (if (and (char= (char source i) #\#)
                                  (< (1+ i) n) (char-equal (char source (1+ i)) #\x))
                             (let ((end (or (position-if-not
                                             (lambda (c) (digit-char-p c 16))
                                             source :start (+ i 2))
                                            n)))
                               (prog1 (code-char (parse-integer source :start (+ i 2)
                                                                :end end :radix 16))
                                 (setf i end)))
                             (prog1 (char source i) (incf i)))))
                (loop while (< i n)
                      do (let ((lo (one)))
                           (if (and (< i n) (char= (char source i) #\-) (< (1+ i) n))
                               (progn (incf i) (push (cons lo (one)) ranges))
                               (push (cons lo lo) ranges)))))
              (make-charclass :negate negate :ranges (nreverse ranges) :source source)))))

(defun charclass-match-p (cc ch)
  (let ((hit (loop for (lo . hi) in (charclass-ranges cc)
                     thereis (char<= lo ch hi))))
    (if (charclass-negate cc) (not hit) hit)))

;;; ---------------------------------------------------------------
;;; the difference operator
;;;
;;; XML EBNF's `A - B' means "matched by A but not by B". Ten uses, in
;;; exactly two shapes (measured over all 239 productions):
;;;
;;;   SINGLE   Char - '-'   /   Char - [{}<&]              5 uses
;;;            One character that A matches and B does not: a negative
;;;            lookahead on B, then A. Exact.
;;;
;;;   SPAN     Char* - (Char* S Char*)   [and one Char+]   5 uses
;;;            "the longest run of Char containing no S". A PEG's
;;;            greedy Char* would swallow S, so the naive reading is
;;;            WRONG here; the standard and equivalent rendering is
;;;            (!S Char)*. Recognised by shape and rewritten.
;;;
;;; Any third shape is REFUSED rather than approximated. An extractor
;;; that quietly guesses at notation it has not been shown reports
;;; coverage of a grammar it never read.

(defun same-grammar-item-p (x y)
  "Whether two grammar items name the SAME thing, ignoring how the spec's
   markup linked them. The extractor marks a nonterminal's repeated
   mentions within one production `:unlinked t' (only its first is a
   hyperlink in the REC), so `Char* - (Char* S Char*)' arrives as
   (:nt \"Char\") against (:nt \"Char\" :unlinked t). Compared with EQUAL —
   as until 2026-10-07 — every one of the five SPAN uses was REFUSED
   (CDataSectionContents, CommentContents, DirPIContents, PragmaContents,
   StringConstructorChars), though this file's header still said all five
   were handled: the annotation arrived with a re-extraction, and the
   refusal below, not a test, was all that noticed."
  (flet ((kind (i) (if (member (first i) '(:nt :nt-unlinked)) :nt (first i))))
    (and (consp x) (consp y)
         (eq (kind x) (kind y))
         (equal (second x) (second y)))))

(defun diff-shape (term)
  (destructuring-bind (a b) (rest term)
    (cond
      ;; SPAN: (X* | X+) - (X* S X*)
      ((and (member (first a) '(:star :plus))
            (eq (first b) :seq) (= 4 (length b))
            (eq (first (second b)) :star)
            (eq (first (fourth b)) :star)
            (same-grammar-item-p (second (second b)) (second a))
            (same-grammar-item-p (second (fourth b)) (second a)))
       (list :span (first a) (second a) (third b)))
      ;; SINGLE: one item minus something that must not start here
      ((member (first a) '(:nt :nt-unlinked :class :xml-nt :lit))
       (list :single a b))
      (t nil))))

(defun expand-diff (term)
  (let ((shape (diff-shape term)))
    (unless shape
      (error "unsupported difference shape in the grammar: ~S~%~
              Two shapes were measured in XQuery 3.1 and both are ~
              handled; a third means the extracted grammar changed and ~
              the rendering must be argued again, not guessed."
             term))
    (ecase (first shape)
      ;; The SPAN is matched :LEXICAL — character by character, with no
      ;; ignorable whitespace or comment skipped between its items. It is
      ;; a run of [2] Char, and a whitespace character IS a Char: XQuery
      ;; 3.1 §3.22, `The content of a pragma may consist of any string of
      ;; characters that does not contain the ending delimiter #)'. Four
      ;; of the five SPAN productions are ws:explicit in the REC and were
      ;; lexical already; [106] PragmaContents is not marked, so until
      ;; 2026-10-07 each Char skipped the whitespace in front of it, the
      ;; run swallowed the space before `#)', and every pragma with
      ;; contents — `(# p:x a #)' — was a syntax error.
      (:span (destructuring-bind (rep item sep) (rest shape)
               (list :lexical (list rep (list :seq (list :not sep) item)))))
      (:single (destructuring-bind (a b) (rest shape)
                 (list :seq (list :not b) a))))))

;;; ---------------------------------------------------------------
;;; parser state

(defvar *source* "")
(defvar *length* 0)
(defvar *memo* nil)

(defvar *production-memo* nil
  "Production name -> #(PRODUCTION OVERRIDE LEXICAL-P INDEX), what
   PRODUCTION-ENTRY resolved the name to in this parse; an EQ table on the
   name object a grammar term holds. Bound per parse with *MEMO*.")

(defvar *lexical* nil
  "True while matching a production carrying ws:explicit. NOT inherited
   by the productions it references — see notes.lisp, ws-explicit,
   which says so in as many words.")
(defvar *furthest* 0
  "Furthest position any match reached, for the error message.")
(defvar *furthest-expecting* '())

;;; ---------------------------------------------------------------
;;; the parse tree

(defstruct (pnode (:print-object
                   (lambda (p s) (format s "#<~A ~D..~D>" (pnode-name p)
                                         (pnode-start p) (pnode-end p)))))
  name number start end children)

(defun pnode-text (p) (subseq *source* (pnode-start p) (pnode-end p)))

(defun child (node name)
  "The first child production named NAME, or NIL."
  (find-if (lambda (c) (and (pnode-p c) (string= (pnode-name c) name)))
           (pnode-children node)))

(defun children (node name)
  (remove-if-not (lambda (c) (and (pnode-p c) (string= (pnode-name c) name)))
                 (pnode-children node)))

(defun tokens (node)
  "The literal terminals matched directly under NODE, in order."
  (loop for c in (pnode-children node) when (stringp c) collect c))

;;; ---------------------------------------------------------------
;;; the matcher

(defun report-xquery-syntax-error (c s)
  "XQUERY-SYNTAX-ERROR's report: the code, the line and column, the
   terminals that were expected, and the line with a caret under the
   failure."
  (let* ((src (xquery-syntax-error-source c))
         (pos (xquery-syntax-error-position c))
         (line (1+ (count #\Newline src :end (min pos (length src)))))
         (bol (or (position #\Newline src :end (min pos (length src)) :from-end t) -1)))
    (format s "XPST0003: syntax error at line ~D column ~D~@[, expecting ~{~A~^ or ~}~]~%  ~A~%  ~v@T^"
            line (- pos bol) (remove-duplicates (xquery-syntax-error-expecting c)
                                                :test #'equal)
            (subseq src (1+ bol) (min (length src)
                                      (or (position #\Newline src :start (min pos (length src)))
                                          (length src))))
            (- pos bol 1))))

(define-condition xquery-syntax-error (xquery-error)
  ((position :initarg :position :reader xquery-syntax-error-position)
   (expecting :initarg :expecting :reader xquery-syntax-error-expecting)
   (source :initarg :source :reader xquery-syntax-error-source))
  (:report report-xquery-syntax-error))

(define-condition xquery-optional-syntax-error (xquery-syntax-error)
  ((hint :initarg :hint :reader xquery-optional-syntax-error-hint)
   (production :initarg :production :initform nil
               :reader xquery-optional-syntax-error-production))
  (:report (lambda (c s)
             (report-xquery-syntax-error c s)
             (format s "~%  ~A" (xquery-optional-syntax-error-hint c))))
  (:documentation
   "XPST0003 for syntax an optional extension defines while that extension
    is not loaded: the ordinary report, then the sentence naming the
    extension, the production and the system to load
    (EVAL::OPTIONAL-EXTENSION-HINT). Still an XQUERY-SYNTAX-ERROR, so every
    caller that judges XPST0003 judges this one the same way."))

(define-condition xquery-limit-error (xquery-syntax-error)
  ((limit :initarg :limit :reader xquery-limit-error-limit
          :documentation "The limit's name: recursion-stack (the descent,
   REFUSE-DESCENT-PAST-STACK) or ir-nesting (the form read,
   REFUSE-FORM-PAST-NESTING-LIMIT).")
   (detail :initarg :detail :reader xquery-limit-error-detail))
  (:report (lambda (c s)
             (format s "XPST0003: ~a: ~a, at character ~:d of the text"
                     (xquery-limit-error-limit c) (xquery-limit-error-detail c)
                     (xquery-syntax-error-position c))))
  (:documentation "A text refused XPST0003 at one of the reader's named
   limits rather than read (internal record of 2026-11-27, decision of 2026-11-27): XPST0003 led by the
   limit's name, as internal record of 2026-11-25's host limits refuse a text past theirs. Its
   report names no line, unlike its parent's: a text that reaches a limit
   is typically one long line, and the parent prints the line whole."))

(defun %name-char-p (c)
  (or (alphanumericp c) (member c '(#\- #\_ #\.))))

(defun %token-after (text pos)
  "The token that begins at POS or after the whitespace there: a name, or
   the one character `$', as (VALUES TOKEN END), or NIL."
  (let ((p (or (position-if-not (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return))) text
                                :start (min pos (length text)))
               (length text))))
    (cond ((>= p (length text)) nil)
          ((char= (char text p) #\$) (values "$" (1+ p)))
          ((%name-char-p (char text p))
           (let ((end (or (position-if-not #'%name-char-p text :start p) (length text))))
             (values (subseq text p end) end))))))

(defun %name-before (text pos)
  "The name that ends before POS and the whitespace in front of it, or NIL
   when there is none or it is not a whole name — part of a QName, a
   variable's name, an attribute's (`x:insert', `$insert', `@insert')."
  (let* ((end (let ((e (position-if-not (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return)))
                                        text :end (min pos (length text)) :from-end t)))
                (and e (1+ e))))
         (start (and end (let ((s (position-if-not #'%name-char-p text :end end :from-end t)))
                           (if s (1+ s) 0)))))
    (when (and end (< start end)
               (not (and (plusp start) (member (char text (1- start)) '(#\$ #\: #\@)))))
      (subseq text start end))))

(defun optional-syntax-hint (text pos)
  "EVAL::OPTIONAL-EXTENSION-HINT for a parse of TEXT that failed furthest
   at POS, or NIL: the token before POS with the one at it, then the one at
   it with the next, against the :syntax shapes of the extensions not
   loaded. The parser fails AT the second word of `insert node' (an
   `insert' step was read) and at the FIRST of `transform with' (a whole
   expression was), so both pairs are asked. Second value: the production."
  (multiple-value-bind (at at-end) (%token-after text pos)
    (when at
      (let ((before (%name-before text pos))
            (after (%token-after text at-end)))
        (multiple-value-bind (hint production)
            (and before (eval::optional-extension-hint :syntax (list before at)))
          (if hint
              (values hint production)
              (and after (eval::optional-extension-hint :syntax (list at after)))))))))

(defun note-failure (pos what &optional kind)
  "Record WHAT as expected at POS when POS is as far as any match has
   reached. KIND :LITERAL or :CLASS keeps WHAT as the terminal's own text,
   written (EXPECTED-TEXT) only when a failed parse builds its error: the
   notes of a parse that succeeds are never read, and MATCH-LITERAL wrote
   one with FORMAT ~S at every failed literal — PRIN1 on the stack in 12.2%
   of the peg reader's samples (internal record of 2026-11-19 S1)."
  (when (>= pos *furthest*)
    (let ((note (if kind (cons kind what) what)))
      (if (> pos *furthest*)
          (setf *furthest* pos *furthest-expecting* (list note))
          (push note *furthest-expecting*))))
  nil)

(defun expected-text (note)
  "NOTE-FAILURE's NOTE as the text an XQUERY-SYNTAX-ERROR's EXPECTING
   holds: a literal written as PRIN1 writes it, a class in brackets, any
   other note as it was given."
  (if (consp note)
      (ecase (car note)
        (:literal (format nil "~S" (cdr note)))
        (:class (format nil "[~A]" (cdr note))))
      note))

(defun skip-ignorable (pos)
  "Ignorable whitespace and comments, per A.2.4.1 and gn:comments — both
   implemented in notes.lisp, which is where their prose is."
  (if *lexical* pos (skip-whitespace-and-comments pos)))

(defun match-literal (text pos)
  (let* ((p (skip-ignorable pos))
         (end (+ p (length text))))
    (if (and (<= end *length*) (string= *source* text :start1 p :end1 end)
             (keyword-boundary-ok-p text end))
        (values end (list text))
        (note-failure p text :literal))))

(defun match-class (source pos)
  (let* ((cc (compile-charclass source))
         (p (skip-ignorable pos)))
    (if (and (< p *length*) (charclass-match-p cc (char *source* p)))
        (values (1+ p) (list (string (char *source* p))))
        (note-failure p source :class))))

(defun match-wrapper-term (term pos)
  "MATCH-TERM for the three terms that WRAP one other term without
   consuming input of their own: :not (negative lookahead, consumes
   nothing), :diff (matched as its EXPAND-DIFF expansion) and :lexical (a
   SPAN difference's run: no ignorable whitespace between its characters —
   the memo stays sound, since a production's result is keyed on the
   position it starts matching at, which is all this binding changes).
   Split out of MATCH-TERM on 2026-10-08, when :lexical took that function
   past its complexity ceiling (crap-cc-ratchet MATCH-TERM 26 > 25)."
  (ecase (first term)
    (:not (if (match-term (second term) pos) nil (values pos '())))
    (:diff (match-term (expand-diff term) pos))
    (:lexical (let ((*lexical* t)) (match-term (second term) pos)))))

(defun match-term (term pos)
  "Returns (values END CHILDREN), or NIL on failure."
  (case (first term)
    (:lit    (match-literal (second term) pos))
    (:class  (match-class (second term) pos))
    ((:nt :nt-unlinked) (match-production (second term) pos))
    (:xml-nt (match-xml-production (second term) pos))
    ((:not :diff :lexical) (match-wrapper-term term pos))
    (:opt    (multiple-value-bind (e c) (match-term (second term) pos)
               (if e (values e c) (values pos '()))))
    ;; A repetition's and a sequence's children are joined through a tail
    ;; pointer (EVAL:MAKE-STEP-SEGMENTS): an NCONC per repetition walked
    ;; everything matched so far, so a 64,000-item comma sequence took
    ;; 7.9 s to read rather than 3.2 (2026-10-10, afl-ps PS3).
    (:star   (let ((acc (eval:make-step-segments)))
               (declare (dynamic-extent acc))
               (loop with p = pos
                     do (multiple-value-bind (e c) (match-term (second term) p)
                          (if (and e (> e p))
                              (setf p e acc (eval:add-step-segment acc (copy-list c)))
                              (return (values p (eval:step-segments-head acc))))))))
    (:plus   (multiple-value-bind (e c) (match-term (second term) pos)
               (when e
                 (multiple-value-bind (e2 c2) (match-term (list :star (second term)) e)
                   (values e2 (nconc (copy-list c) c2))))))
    (:seq    (let ((acc (eval:make-step-segments)))
               (declare (dynamic-extent acc))
               (loop with p = pos
                     for sub in (rest term)
                     do (multiple-value-bind (e c) (match-term sub p)
                          (unless e (return nil))
                          (setf p e acc (eval:add-step-segment acc (copy-list c))))
                     finally (return (values p (eval:step-segments-head acc))))))
    ;; ALTERNATION IS UNORDERED, SO IT TAKES THE LONGEST MATCH.
    ;;
    ;; This is the single most consequential decision in the runtime and
    ;; it is a decision about the NOTATION, not about XQuery. The REC's
    ;; `|' is unordered; a PEG's is ordered, first-wins. Taking it as
    ;; ordered silently reads [218] NumericLiteral ::= IntegerLiteral |
    ;; DecimalLiteral | DoubleLiteral as "an integer, and never mind the
    ;; rest of the number", so `2.5' parses as `2' and then fails at the
    ;; dot — measured 2026-08-29, along with `1e2'. Nothing in the seven
    ;; notes covers that, because from the REC's point of view there is
    ;; nothing to cover: the alternation was never ordered.
    ;;
    ;; So each alternative is tried and the longest match wins. Local
    ;; longest-match is not globally optimal — a shorter branch here can
    ;; occasionally permit a longer parse overall, which is the standard
    ;; caveat and is why this is a prototype rather than a claim of
    ;; conformance. What it is NOT is a heuristic: it is what the
    ;; notation says, applied uniformly, in one place.
    (:alt    (let ((best nil) (best-kids nil))
               (dolist (sub (rest term))
                 (multiple-value-bind (e c) (match-term sub pos)
                   (when (and e (or (null best) (> e best)))
                     (setf best e best-kids c))))
               (when best (values best best-kids))))
    (t (error "unknown grammar term ~S" term))))

(defvar *overrides* (make-hash-table :test #'equal)
  "Production name -> (lambda (pos) ...) installed by a grammar note.
   Every entry must cite its anchor; NOTE-OVERRIDES lists them.")

(defun production-entry (name)
  "NAME resolved once per parse: #(PRODUCTION OVERRIDE LEXICAL-P INDEX) —
   PRODUCTION's answer, the grammar note's override (*OVERRIDES*), whether
   XQuery 3.1 A.2.4.1 Default Whitespace Handling is off inside it
   (PRODUCTION-LEXICAL-P), and its index, the half of *MEMO*'s key that is
   not the position. Kept in *PRODUCTION-MEMO* by the name OBJECT: a
   grammar's terms hold their names as constants, so each is resolved by
   its EQUAL lookups once a parse, where every MATCH-PRODUCTION call, a memo
   hit included, made two to four of them, an *OVERRIDES* lookup and a
   consed (NAME . POS) key — GETHASH/EQUAL on the stack in 26.2% of the
   XPath reader's samples, PRODUCTION-LEXICAL-P's STRING= tests in 11.3%
   (internal record of 2026-11-19 S1). A parse never changes what a name resolves to: the
   language version, the grammar and its extensions are bound around it."
  (or (gethash name *production-memo*)
      (let ((index (hash-table-count *production-memo*)))
        (assert (< index 65536) () "more than 65,536 production names in one parse")
        (let ((p (production name)))
          (setf (gethash name *production-memo*)
                (vector p (gethash name *overrides*) (production-lexical-p p) index))))))

(defun refuse-descent-past-stack (name pos)
  "XPST0003 led by the limit's name, recursion-stack (XQUERY-LIMIT-ERROR),
   when the descent into production NAME at POS would begin with the control
   stack's headroom under DOM:*RECURSION-STACK-RESERVE*
   (DOM:CONTROL-STACK-EXHAUSTED-P); else NIL. Asked by MATCH-PRODUCTION
   before it matches a production (a memo hit descends no further), so
   every PEG grammar's descent is bounded: XQuery 3.1 and 4.0, XPath 4.0,
   the XSLT patterns. The interpreter recurses once a production and more
   a term — ~4.8 KB of stack for one nested parenthesis (internal record of 2026-11-27 S1,
   x86-64) — and until internal record of 2026-11-27 100,000 nested parentheses, or calls,
   ran it into the guard page and ended the image. A limit, not an
   iterative descent, for internal record of 2026-11-25 R5's reason: the reader's overrides
   recurse into the interpreter, and its actions and every walker after
   the parse recurse over the same depth."
  (when (dom:control-stack-exhausted-p)
    (error 'xquery-limit-error
           :limit "recursion-stack"
           :detail (format nil "the descent into ~a refused with under ~:d bytes of control stack left (DOM:*RECURSION-STACK-RESERVE*)"
                           name dom:*recursion-stack-reserve*)
           :position pos :expecting '() :source *source*)))

(defun match-production (name pos)
  ;; ENTERING a ws:explicit production from ordinary context still
  ;; crosses a gap between two terminals, and A.2.4.1 allows whitespace
  ;; there: ws:explicit governs what happens INSIDE the production, not
  ;; in front of it. Measured 2026-08-29 — without this line both
  ;; `xquery version "3.1"; 1+1' and `... return <n>{$i}</n>' fail, at
  ;; the space before a lexical production's first terminal.
  (let* ((entry (production-entry name))
         (p (svref entry 0))
         ;; ONE RULE: skip on entry unless we are already inside a
         ;; production whose whitespace is explicit. For an ordinary
         ;; production this is semantically free — its first terminal
         ;; would have skipped anyway — but it puts the node's START at
         ;; the first real character instead of in front of the
         ;; whitespace. Without it, `(: a comment :) 42' gave the
         ;; IntegerLiteral node a start of 0 and PARSE-INTEGER was
         ;; handed the whole query.
         (pos (if *lexical* pos (skip-whitespace-and-comments pos)))
         ;; The memo is keyed on the ADJUSTED position, which is what
         ;; keeps it sound: the adjustment is the only way a caller's
         ;; context can reach this production's result. Its other half is
         ;; the production's index in this parse (PRODUCTION-ENTRY), so the
         ;; key is a fixnum and *MEMO* an EQL table: no key consed, none
         ;; hashed by its name's characters (internal record of 2026-11-19 R2b).
         (key (+ (* pos 65536) (svref entry 3)))
         (hit (gethash key *memo* :miss)))
    (if (not (eq hit :miss))
        (when hit (values (first hit) (rest hit)))
        (let ((result
                (let ((*lexical* (svref entry 2))
                      ;; ws:explicit is NOT inherited, so a production's
                      ;; behaviour depends only on (name, position) and
                      ;; the memo below is sound.
                      (override (svref entry 1)))
                  ;; the stack's reserve before descending (internal record of 2026-11-27)
                  (refuse-descent-past-stack name pos)
                  (multiple-value-bind (end kids)
                      (if override (funcall override p pos) (match-term (production-term p) pos))
                    (when end
                      (cons end (list (make-pnode :name name :number (production-number p)
                                                  :start pos :end end
                                                  :children kids))))))))
          (setf (gethash key *memo*) result)
          (when result (values (first result) (rest result)))))))

;;; ---------------------------------------------------------------
;;; entry point

(defun parse-production (text name)
  "Parse TEXT against production NAME. Returns the PNODE, or signals
   XQUERY-SYNTAX-ERROR. An engine entry point (internal record of 2026-11-19): outside every
   engine scope it re-enters itself inside DOM:WITH-ENGINE-SCOPE."
  (dom:enter-engine-scope parse-production (parse-production text name))
  (let* ((*source* text)
         (*length* (length text))
         (*memo* (make-hash-table :test #'eql))
         (*production-memo* (make-hash-table :test #'eq))
         (*furthest* 0)
         (*furthest-expecting* '())
         (*lexical* nil))
    (multiple-value-bind (end kids) (match-production name 0)
      ;; A.2.4.1: "Whitespace is allowed before the first terminal and
      ;; after the last terminal of a module."
      (let ((end (and end (skip-whitespace-and-comments end))))
        (if (and end (= end *length*))
            (first kids)
            (let ((pos (max *furthest* (or end 0)))
                  (expecting (mapcar #'expected-text *furthest-expecting*)))
              ;; syntax an optional extension defines, while it is off:
              ;; still XPST0003, naming the extension (OPTIONAL-SYNTAX-HINT)
              (multiple-value-bind (hint production) (optional-syntax-hint text pos)
                (if hint
                    (error 'xquery-optional-syntax-error :position pos
                                                         :expecting expecting
                                                         :source text :hint hint
                                                         :production production)
                    (error 'xquery-syntax-error :position pos
                                                :expecting expecting
                                                :source text)))))))))
