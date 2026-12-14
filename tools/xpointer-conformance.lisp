;;;; tools/xpointer-conformance.lisp — what XPointer does, against the
;;;; document that says what it should.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Why this exists
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; cl-xml-vocabularies/xpointer was 582 lines with no test file and no
;;;; gate entry. Unlike its sibling /xinclude it at least COMPILED, which
;;;; is the only reason its ungatedness was never noticed — a system that
;;;; loads and is never exercised looks exactly like a system that works.
;;;;
;;;; It was written against a specification the repository did not hold.
;;;; specs/xptr-framework-rec03.xml arrived on 2026-08-30, and reading the
;;;; code against it rather than against itself found two conformance gaps
;;;; and three false citations in one pass. Every cell below is anchored to
;;;; a section of that tracked document, so each is checkable in both
;;;; directions: change the code and the cell fails; change the quoted rule
;;;; and the citation stops matching the document.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; The two gaps, and why they were invisible
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; §3.2  "If no element information item is identified by a shorthand
;;;;        pointer's NCName, the pointer is in error."
;;;; §3.3  "If no pointer part identifies subresources, it is an error."
;;;;
;;;; RESOLVE-POINTER returned NIL for both. XPOINTER-UNRESOLVED had been
;;;; defined AND exported since the module was written, with not one line
;;;; signalling it — the same dead-condition shape XINCLUDE-UNRESOLVED was
;;;; in before its own repair, two systems and one week apart.
;;;;
;;;; §3 [4] NCName ::= Name - (Char* ':' Char*), via XML 1.0 §2.3 [4]
;;;;        NameStartChar.
;;;;
;;;; NCNAME-START-CHAR-P read `(or (alpha-char-p c) (char= c #\_))`, the
;;;; 1998 FIRST edition's `Letter | '_'`. The citation said "Rec 1998 §3"
;;;; and the section was right, which is what made it read as correct.
;;;;
;;;; THE FIRST CELL WRITTEN FOR THIS WAS INERT, and the way it was inert
;;;; is the point. It used a CJK ideograph, on the reasoning that
;;;; ALPHA-CHAR-P rejects most of Unicode. It does not — SBCL's is
;;;; Unicode-aware — so the cell passed against the UNFIXED code and
;;;; proved nothing. Falsifying it (revert the fix, expect red; got
;;;; green) is what surfaced that.
;;;;
;;;; Enumerating the two predicates over U+0001..U+FFFD found the real
;;;; disagreement, and it runs BOTH ways:
;;;;
;;;;   under-accepted  U+02C2..U+02C5, U+02D2..U+02D5 — modifier letters,
;;;;                   inside NameStartChar's [#xF8-#x2FF], ALPHA-CHAR-P nil
;;;;   over-accepted   U+00AA U+00B5 U+00BA — ordinal indicators and the
;;;;                   micro sign, ALPHA-CHAR-P t, in no NameStartChar range
;;;;
;;;; Both directions get a cell. A one-sided oracle here would have seen
;;;; only the narrowing and rewarded the over-acceptance.
;;;;
;;;; Usage (cold image):
;;;;   sbcl --non-interactive --load ~/quicklisp/setup.lisp \
;;;;        --eval '(load "tools/xpointer-conformance.lisp")' \
;;;;        --eval '(cl-xml-vocabularies/xpointer-conformance:run)'

(defpackage #:cl-xml-vocabularies/xpointer-conformance
  (:nicknames #:xpointer-conformance)
  (:use #:cl)
  (:export #:run))

(in-package #:cl-xml-vocabularies/xpointer-conformance)

(defvar *failures* nil)

(defun fail (label fmt &rest args)
  (push (cons label (apply #'format nil fmt args)) *failures*))

(defun parse-doc (xml)
  (fxml:parse xml (fxml.rune-dom:make-dom-builder)))

(defun resolve (pointer xml)
  (funcall (find-symbol "RESOLVE-POINTER-STRING" "CL-XML-VOCABULARIES/XPOINTER")
           pointer (parse-doc xml)))

(defun located-name (result)
  "The local-name of a single located node, or a marker describing why
   RESULT is not one. Compared instead of the node itself so a failure
   message says what was found rather than printing a DOM object."
  (cond
    ((null result) "<nil>")
    ((listp result) (format nil "<~D nodes>" (length result)))
    (t (or (fxml.dom:local-name result) "<unnamed>"))))

;;; ── The corpus
;;;
;;; One document, in no namespace, with xml:id — src/xpointer/id-source.lisp
;;; implements the host-language ID rule, under which a plain `id` in a
;;; no-namespace document is NOT an ID. A fixture using one fails while the
;;; code is right, which cost a wrong diagnosis once already.

(defparameter +doc+
  "<r><a xml:id=\"A1\">alpha</a><b xml:id=\"B1\">beta</b></r>")

;;; A shorthand pointer whose NCName starts with U+02C2 MODIFIER LETTER
;;; LEFT ARROWHEAD — a NameStartChar via [#xF8-#x2FF] that ALPHA-CHAR-P
;;; rejects. Chosen by enumerating the two predicates rather than guessed
;;; at: the guess (a CJK ideograph) is accepted by BOTH and made an inert
;;; cell.
(defparameter +unicode-doc+
  (format nil "<r><x xml:id=\"~Cid\">modifier-letter</x></r>" (code-char #x02C2)))

(defparameter +xhtml-doc+
  "<r xmlns=\"http://www.w3.org/1999/xhtml\"><a xml:id=\"A1\">alpha</a><b xml:id=\"B1\">beta</b></r>"
  "The same shape as +DOC+ but IN the XHTML namespace, which is what every
   W3C document in specs/ is. Addressing one by structure needs a prefix,
   and that is the case the xmlns() scheme exists to serve.")

(defparameter *cases*
  `(;; ── §3.2 Shorthand Pointer ──
    ("shorthand resolves via xml:id" "B1" ,+doc+ (:node "b"))
    ;; The gap. §3.2: "If no element information item is identified by a
    ;; shorthand pointer's NCName, the pointer is in error."
    ("shorthand that matches nothing is an error" "nosuchid" ,+doc+
     (:error "XPOINTER-UNRESOLVED"))
    ;; §3 [4] NCName, via XML NameStartChar — MEASURED discriminators, one
    ;; per direction. Both fail as SYNTAX errors when wrong, because the
    ;; pointer never reaches resolution, which is what separates these
    ;; from the two "is an error" cells below.
    ;;
    ;; U+02C2 MODIFIER LETTER LEFT ARROWHEAD: in [#xF8-#x2FF], and
    ;; ALPHA-CHAR-P rejects it. Red under the old predicate.
    ("shorthand may start with a modifier letter"
     ,(format nil "~Cid" (code-char #x02C2)) ,+unicode-doc+ (:node "x"))
    ;; U+00B5 MICRO SIGN: ALPHA-CHAR-P accepts it and NameStartChar does
    ;; not list it, so it must NOT parse as a shorthand pointer. This is
    ;; the direction a "does it still resolve" oracle cannot see, and the
    ;; direction in which the old predicate was too permissive.
    ("a non-NameStartChar that ALPHA-CHAR-P likes is rejected"
     ,(format nil "~Cid" (code-char #x00B5)) ,+doc+
     (:error "XPOINTER-SYNTAX-ERROR"))

    ;; ── §3.3 Scheme-Based Pointer ──
    ("element() scheme resolves" "element(/1/2)" ,+doc+ (:node "b"))
    ;; "If the XPointer processor does not support the scheme used in a
    ;; pointer part, it skips that pointer part." Then the next part is
    ;; evaluated, and its result is the result of the pointer as a whole.
    ("an unsupported scheme is skipped and a later part wins"
     "nosuch(whatever)element(/1/2)" ,+doc+ (:node "b"))
    ;; "The result of the FIRST pointer part whose evaluation identifies
    ;; one or more subresources is reported ... and evaluation stops."
    ("the first part that identifies anything wins"
     "element(/1/2)element(/1/1)" ,+doc+ (:node "b"))
    ;; "If a pointer part does not identify any subresources, evaluation
    ;; continues and the next pointer part, if any, is evaluated."
    ("a part identifying nothing falls through to the next"
     "element(/1/9)element(/1/1)" ,+doc+ (:node "a"))
    ;; The gap. §3.3: "If no pointer part identifies subresources, it is
    ;; an error."
    ("no part identifying anything is an error"
     "element(/1/9)element(/1/8)" ,+doc+ (:error "XPOINTER-UNRESOLVED"))

    ;; ── §3.4 Namespace Binding Context ──
    ;;
    ;; "These bindings contribute to a namespace binding context that
    ;; applies to all pointer parts to the right of the pointer part
    ;; making the binding."
    ;;
    ;; RESOLVE-XPOINTER-SCHEME accepted the bindings and DISCARDED them
    ;; until 2026-08-30, behind a TODO saying the static-context surface
    ;; was not exposed yet and that "most workloads don't need
    ;; element-name namespace prefixes inside xpointer bodies". Both
    ;; halves had expired: the setf-able ENVIRONMENT-NAMESPACE-BINDINGS
    ;; was already there, and pointing an xpointer() at any document in
    ;; specs/ is exactly the workload — they are all XHTML, so EVERY
    ;; xmlns()xpointer() pointer failed with XPST0081, including
    ;; trivial ones. Found by aiming one at specs/xinclude-rec10.xml.
    ("xmlns() binds a prefix for the xpointer() body that follows"
     "xmlns(h=http://www.w3.org/1999/xhtml)xpointer(//h:b)" ,+xhtml-doc+
     (:node "b"))
    ;; The negative half: without the binding the same body must NOT
    ;; quietly resolve. This is what makes the cell above load-bearing
    ;; rather than a restatement of "xpointer() evaluates XPath".
    ("an unbound prefix in an xpointer() body is an error"
     "xpointer(//h:b)" ,+xhtml-doc+
     (:error "XPOINTER-SYNTAX-ERROR"))
    ;; "ALL pointer parts to the right": past an xpointer() part that
    ;; identified nothing too. Found by internal record of 2026-12-03's differential against the
    ;; Rust port: RESOLVE-SCHEME-BASED handed the part (NREVERSE BINDINGS),
    ;; and NREVERSE left BINDINGS holding only its last cell, so every
    ;; binding but the latest was gone for the parts after — here `a', and
    ;; the second part failed as a syntax error (XPST0081).
    ("xmlns() bindings survive a part that identifies nothing"
     "xmlns(a=urn:a)xmlns(b=urn:b)xpointer(//a:none)xpointer(//a:x)"
     "<r xmlns:a=\"urn:a\"><a:x/></r>"
     (:node "x"))

    ;; ── Syntax errors stay syntax errors ──
    ;;
    ;; The separation XInclude depends on: XPOINTER-SYNTAX-ERROR is a
    ;; malformed pointer and stays FATAL there, where XPOINTER-UNRESOLVED
    ;; is a resource error and triggers xi:fallback. If these two ever
    ;; collapse into one condition, an author's typo starts rendering as
    ;; a successfully degraded include.
    ("an unbalanced scheme body is a syntax error" "element(/1/2" ,+doc+
     (:error "XPOINTER-SYNTAX-ERROR"))
    ("an empty pointer is a syntax error" "" ,+doc+
     (:error "XPOINTER-SYNTAX-ERROR"))))

(defun check-case (label pointer xml expectation)
  (destructuring-bind (kind want) expectation
    (handler-case
        (let ((got (located-name (resolve pointer xml))))
          (cond
            ((eq kind :error) (fail label "expected ~A, resolved to ~A" want got))
            ((string= got want) t)
            (t (fail label "want node ~S, got ~S" want got))))
      (error (c)
        (let ((type (and (eq kind :error)
                         (find-symbol want "CL-XML-VOCABULARIES/XPOINTER"))))
          (cond
            ((and type (typep c type)) t)
            ((eq kind :error) (fail label "expected ~A, got ~A: ~A" want (type-of c) c))
            (t (fail label "signalled ~A: ~A" (type-of c) c))))))))

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(defun run ()
  "Returns (values pass fail)."
  (let ((*failures* nil) (checks 0))
    (handler-case (load-without-reload:load-without-reload "cl-xml-vocabularies/xpointer")
      (error (c)
        (format t "~&  xpointer-conformance: /xpointer will not load — ~A~%" c)
        (return-from run (values 0 1))))
    (dolist (c *cases*)
      (destructuring-bind (label pointer xml expectation) c
        (incf checks)
        (check-case label pointer xml expectation)))
    (let ((failed (length *failures*)))
      (when *failures*
        (format t "~&  xpointer-conformance failures:~%")
        (dolist (f (reverse *failures*))
          (format t "    ~A: ~A~%" (car f) (cdr f))))
      (values (- checks failed) failed))))
