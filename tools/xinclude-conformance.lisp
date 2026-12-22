;;;; tools/xinclude-conformance.lisp — what XInclude does, pinned.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Why this exists
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; cl-xml-vocabularies/xinclude and /xpointer were 954 lines with zero
;;;; test files and zero gate suites. On 2026-08-30 that bill came due:
;;;; /xinclude had not compiled standalone since 2026-08-18, when
;;;; cxml-stp left the default dependency graph and took the `stp:`
;;;; package its 42 call sites needed with it. Twelve days, and the only
;;;; reason nothing went red is that no check ever asked this system to
;;;; do anything.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; The rule this suite was written under
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; MEASURE FIRST, THEN ASSERT. Every expectation below was taken from
;;;; the pre-port implementation running against these exact fixtures
;;;; (with /dom-stp forced in so it would compile at all), or from
;;;; XInclude 1.0 where the implementation was WRONG. That distinction
;;;; is the whole point: a suite written from the docstrings would have
;;;; asserted that xi:fallback works, because the docstrings say it
;;;; does, and it did not. Four behaviours were preserved by
;;;; measurement; two were repaired against the specification.
;;;;
;;;;   simple href                  measured, preserved (byte-identical)
;;;;   xpointer shorthand (xml:id)  measured, preserved
;;;;   xpointer element(/1/2)       measured, preserved
;;;;   mutual include loop          measured, preserved
;;;;   parse="text"                 measured, preserved
;;;;   xi:fallback                  BROKEN before; §4.4
;;;;   missing href, no fallback    BROKEN before; §4.4 (fatal)
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Why the assertions are on SERIALISED TEXT
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; Because a node-property assertion passes on output that is wrong.
;;;; FXML's CREATE-ELEMENT-NS records a namespace on the node, and
;;;; rune-dom's serialiser emits only declarations that exist as real
;;;; attribute nodes — so an htmx stub can read back as XHTML through
;;;; both fxml.dom and the navigator while serialising as a bare `<div>`
;;;; in no namespace at all. STP computed declarations at serialisation
;;;; time and had no such gap, so this is a hazard the port introduced
;;;; and only emitted text can see. HTMX-STUB-IS-IN-THE-XHTML-NAMESPACE
;;;; below is the assertion that holds it.
;;;;
;;;; Usage (cold image):
;;;;   sbcl --non-interactive --load ~/quicklisp/setup.lisp \
;;;;        --eval '(load "tools/xinclude-conformance.lisp")' \
;;;;        --eval '(cl-xml-vocabularies/xinclude-conformance:run)'

(defpackage #:cl-xml-vocabularies/xinclude-conformance
  (:nicknames #:xinclude-conformance)
  (:use #:cl)
  (:export #:run))

(in-package #:cl-xml-vocabularies/xinclude-conformance)

(defvar *failures* nil)

(defun fail (label fmt &rest args)
  (push (cons label (apply #'format nil fmt args)) *failures*))

(defun fixture (name)
  (merge-pathnames (format nil "test/xinclude/~A" name)
                   (asdf:system-source-directory "cl-xml-vocabularies")))

(defun serialise (document)
  "DOCUMENT as XML text, without the XML declaration.

   The declaration is dropped because it is the serialiser's business,
   not XInclude's, and repeating it in nine expected strings would
   only make them harder to read. Everything else is verbatim — this is
   the level at which the namespace hazard above is visible.

   Through the SYSTEM's serialiser (SERIALIZE-TO-STRING, the engine's own)
   since internal record of 2026-11-25: the facade answers an engine document, and fxml's sink
   is no longer in the system. Every expected string below was measured
   through fxml's sink at 94914347 and is answered byte for byte through
   the engine's (internal record of 2026-11-25 s1-base-outputs.sexp)."
  (let* ((raw (funcall (find-symbol "SERIALIZE-TO-STRING" "CL-XML-VOCABULARIES/XINCLUDE")
                       document))
         (end (search "?>" raw)))
    (string-left-trim '(#\Newline #\Return)
                      (if end (subseq raw (+ end 2)) raw))))

;;; ── The cases
;;;
;;; (LABEL FIXTURE EXPECTATION), EXPECTATION being either
;;;   (:text "…")       the exact serialisation, or
;;;   (:error "NAME")   the condition RESOLVE-FILE must signal, named as
;;;                     a STRING and resolved at run time.
;;;
;;; A string, not a symbol, because this file is READ before RUN loads
;;; /xinclude — writing `cl-xml-vocabularies/xinclude:xinclude-error`
;;; here would make the file unreadable in any image that has not
;;; already loaded the system it is meant to test. That is the same
;;; read-time package dependency that made /xinclude's own breakage
;;; invisible, reproduced inside its suite.

(defparameter +xi+ "xmlns:xi=\"http://www.w3.org/2001/XInclude\"")

(defparameter *cases*
  `(;; ── Measured against the pre-port implementation, preserved ──
    ;; §4.5.5 Base URI Fixup (2026-09-29): an included element whose
    ;; base URI differs from its include parent's carries an xml:base —
    ;; frag.xml is not host-*.xml, so every element included from it
    ;; does. These expectations were measured before the fixup existed
    ;; and are amended to the spec, not to the implementation.
    ("simple href" "host-simple.xml"
     (:text ,(format nil "<host ~A><frag xml:base=\"frag.xml\"><a xml:id=\"A1\">alpha</a>~
                          <b xml:id=\"B1\">beta</b></frag></host>" +xi+)))
    ;; The shorthand pointer resolves through src/xpointer/id-source.lisp's
    ;; host-language ID rule. It needs xml:id — a plain `id` attribute in a
    ;; no-namespace document is NOT an ID, and a fixture using one fails
    ;; while the code is right. That cost a wrong diagnosis once already.
    ("xpointer shorthand (xml:id)" "host-xptr-shorthand.xml"
     (:text ,(format nil "<host ~A><b xml:base=\"frag.xml\" xml:id=\"B1\">beta</b></host>" +xi+)))
    ("xpointer element(/1/2)" "host-xptr-element.xml"
     (:text ,(format nil "<host ~A><b xml:base=\"frag.xml\" xml:id=\"B1\">beta</b></host>" +xi+)))
    ("parse=\"text\"" "host-text.xml"
     (:text ,(format nil "<host ~A>raw &lt;text&gt; &amp; stuff</host>" +xi+)))
    ;; Mutual recursion escapes structural loop detection (the two
    ;; includes are never the same node). Measured when the 128-expansion
    ;; backstop stopped it; since internal record of 2026-11-25 the inclusion chain names it
    ;; (XINCLUDE-LOOP, K3 below), and since internal record of 2026-11-26 the backstop bounds
    ;; the chain's depth only. A FATAL error, and it must stay fatal: if
    ;; xi:fallback recovery ever widens to catch it, an include loop
    ;; becomes a silently rendered fallback.
    ("mutual include loop" "loop-a.xml"
     (:error "XINCLUDE-ERROR"))

    ;; ── Repaired against XInclude 1.0 §4.4 ──
    ;;
    ;; Before the port both of these raised SIMPLE-FILE-ERROR out of the
    ;; TRUENAME that computes the parse cache's key — past the handler,
    ;; which only caught XINCLUDE-UNRESOLVED. So xi:fallback never ran
    ;; once and XINCLUDE-UNRESOLVED was never signalled by anything.
    ("xi:fallback on a missing href" "host-fallback.xml"
     (:text ,(format nil "<host ~A><oops>fell back</oops></host>" +xi+)))
    ;; §4.4: the include is replaced by the fallback's CHILDREN, so an
    ;; empty xi:fallback removes it. Distinct from the case above in the
    ;; only way that matters — it exercises the empty replacement path,
    ;; where "insert nothing, then delete" has to still delete.
    ("empty xi:fallback removes the include" "host-fallback-empty.xml"
     (:text ,(format nil "<host ~A/>" +xi+)))
    ;; A resource error is not only a missing file: unparseable content
    ;; is one too, and it must reach fallback by the same route.
    ("malformed target falls back" "host-malformed.xml"
     (:text ,(format nil "<host ~A><recovered/></host>" +xi+)))
    ;; No xi:fallback makes the resource error fatal.
    ("missing href, no fallback" "host-nofallback.xml"
     (:error "XINCLUDE-UNRESOLVED"))
    ;; ── The boundary of §4.4: what is NOT a resource error ──
    ;;
    ;; This include HAS an xi:fallback, and must still fail. "We do not
    ;; speak HTTP" is an implementation limit, not a resource that could
    ;; not be fetched, and rendering the fallback for it would report a
    ;; missing feature as a successfully degraded include. It is also
    ;; the assertion that holds XINCLUDE-RESOURCE-ERROR narrow: widen
    ;; that type to `error' and this case, alone, goes red.
    ("unsupported remote href is fatal" "host-remote.xml"
     (:error "XINCLUDE-ERROR"))
    ;; ── A behaviour the port CHANGED, pinned deliberately ──
    ;;
    ;; §4.4: fallback content is processed as if it were the content of
    ;; the parent, so an xi:include inside an xi:fallback must itself
    ;; resolve. The pre-port code did not: its `(dolist (c clones)
    ;; (funcall recurse c))` sat in the successful-include branch only,
    ;; and the fallback branch called RECURSE nowhere. Hoisting the
    ;; recursion out of the recovery handler — done so that a nested
    ;; include's failure can no longer trigger an ANCESTOR's fallback —
    ;; gave this for free. It is a behaviour CHANGE, so it gets a cell
    ;; rather than a claim in a commit message.
    ;; ── The XPointer coupling ──
    ;;
    ;; A pointer that identifies nothing is a RESOURCE error for XInclude
    ;; (§4.4), so xi:fallback runs. This cell exists because XPointer
    ;; changed underneath it on 2026-08-30: Framework §3.2/§3.3 make an
    ;; unresolved pointer an ERROR, so RESOLVE-POINTER-STRING stopped
    ;; returning the NIL that INCLUDE-SUBSTITUTION was reading as "nothing
    ;; found". Without XPOINTER-UNRESOLVED in the resource-error type the
    ;; condition sails past the recovery handler and a recoverable include
    ;; becomes fatal — which is what this cell caught, before the wiring.
    ("xpointer that identifies nothing falls back" "host-badptr.xml"
     (:text ,(format nil "<host ~A><nopointer/></host>" +xi+)))
    ;; ── XInclude 1.1 fragid (WG Note 2016, §3.1 / §3.1.1), 2026-10-01 ──
    ;;
    ;; For text, fragid is the media type's fragment identifier — RFC 5147
    ;; for text/plain, which parse="text" is. Positions fall BETWEEN lines
    ;; and characters, 0-based: line=2,5 is the third to fifth lines
    ;; (the Note's own example takes a script's `use' lines this way).
    ("fragid line=2,5 (RFC 5147)" "host-fragid-lines.xml"
     (:text ,(format nil "<host ~A>use English;~%use Getopt::Std;~%use vars qw($opt_p);~%</host>" +xi+)))
    ("fragid char=2,6 (RFC 5147)" "host-fragid-char.xml"
     (:text ,(format nil "<host ~A>/usr</host>" +xi+)))
    ;; An integrity check is of the WHOLE text (RFC 5147 §3): this md5 is
    ;; code.txt's, and the four characters are included.
    ("fragid with a holding md5= check" "host-fragid-md5.xml"
     (:text ,(format nil "<host ~A>#!/u</host>" +xi+)))
    ;; … and one that fails is a RESOURCE error: xi:fallback runs.
    ("fragid whose length= check fails falls back" "host-fragid-length.xml"
     (:text ,(format nil "<host ~A><wrong-length/></host>" +xi+)))
    ;; A fragid that cannot be READ is the author's error — fatal even
    ;; with an xi:fallback, as a malformed XPointer is.
    ("unreadable fragid is fatal" "host-fragid-syntax.xml"
     (:error "XINCLUDE-ERROR"))
    ;; For XML, fragid is an XPointer …
    ("fragid as the XPointer" "host-fragid-xml.xml"
     (:text ,(format nil "<host ~A><b xml:base=\"frag.xml\" xml:id=\"B1\">beta</b></host>" +xi+)))
    ;; … and beside a different xpointer it is the recoverable error whose
    ;; recovery is to use the xpointer.
    ("xpointer and fragid differ: xpointer is used" "host-fragid-both.xml"
     (:text ,(format nil "<host ~A><b xml:base=\"frag.xml\" xml:id=\"B1\">beta</b></host>" +xi+)))
    ("xpointer with text processing is fatal" "host-text-xpointer.xml"
     (:error "XINCLUDE-ERROR"))
    ;; parse is a media type: text/* is text, an XML type is XML, anything
    ;; else is not processed here — and says so rather than parse as XML.
    ("a parse media type that is neither text nor XML is fatal" "host-parse-unknown.xml"
     (:error "XINCLUDE-ERROR"))
    ("a fragid for a text type with no interpreter is fatal" "host-fragid-type.xml"
     (:error "XINCLUDE-ERROR"))
    ("xi:include inside xi:fallback resolves" "host-fallback-nested.xml"
     (:text ,(format nil "<host ~A><wrap><frag xml:base=\"frag.xml\"><a xml:id=\"A1\">alpha</a>~
                          <b xml:id=\"B1\">beta</b></frag></wrap></host>" +xi+)))
    ;; ── Repaired against XInclude 1.0 on the engine core (internal record of 2026-11-25) ──
    ;;
    ;; K1, XInclude 1.0 §4.1: an href resolves against the base URI of ITS
    ;; xi:include, so sub/inner.xml's `leaf.xml' is sub/leaf.xml. Resolved
    ;; against the host's directory before, XINCLUDE-UNRESOLVED.
    ("nested include resolves against its own document" "host-nested-base.xml"
     (:text ,(format nil "<host ~A><inner xml:base=\"sub/inner.xml\">~
                          <leaf xml:base=\"leaf.xml\">deep</leaf></inner></host>" +xi+)))
    ;; K2, XInclude 1.0 §4.5.6: frag has no language, its include parent
    ;; `en', so it takes xml:lang="". No language fixup before. (The host's
    ;; declaration now precedes its attribute: the host is rebuilt, and the
    ;; engine's serialiser writes declarations first.)
    ("language fixup" "host-lang.xml"
     (:text ,(format nil "<host ~A xml:lang=\"en\"><frag xml:base=\"frag.xml\" xml:lang=\"\">~
                          <a xml:id=\"A1\">alpha</a><b xml:id=\"B1\">beta</b></frag></host>" +xi+)))
    ;; K3, XInclude 1.0 §4.2.7: the loop above, named at its first
    ;; repetition, not at the 128th expansion.
    ("an inclusion loop is named" "loop-a.xml"
     (:error "XINCLUDE-LOOP"))
    ;; K4, XInclude 1.0 §4.3: a text resource that does not exist is a
    ;; resource error, so xi:fallback runs. It was a fatal err:FOUT1170.
    ("missing text resource falls back" "host-text-missing.xml"
     (:text ,(format nil "<host ~A><no-text/></host>" +xi+)))))

(defun check-case (label file expectation)
  (destructuring-bind (kind want) expectation
    (handler-case
        (let ((got (serialise
                    (funcall (find-symbol "RESOLVE-FILE" "CL-XML-VOCABULARIES/XINCLUDE")
                             (fixture file)))))
          (cond
            ((eq kind :error)
             (fail label "expected ~A, but it resolved to ~S" want got))
            ((string= got want) t)
            (t (fail label "~%      want ~S~%      got  ~S" want got))))
      (error (c)
        (let ((type (and (eq kind :error)
                         (find-symbol want "CL-XML-VOCABULARIES/XINCLUDE"))))
          (cond
            ((and type (typep c type)) t)
            ((eq kind :error)
             (fail label "expected ~A, got ~A: ~A" want (type-of c) c))
            (t (fail label "signalled ~A: ~A" (type-of c) c))))))))

;;; ── The htmx rewrite, and the one assertion that sees the hazard

(defparameter *default-stub-content* "Loading…"
  "Mirrors xinclude:*DEFAULT-STUB-CONTENT*. Named here as a literal
   rather than read from the system, so that a change to the default
   has to be made in two places deliberately instead of agreeing with
   itself silently.

   ABOVE its readers, and it was not: written below CHECK-HTMX-STUB, it
   produced `undefined variable` on the next cold compile — the DEFVAR-
   after-its-first-reader half of exactly the class
   tools/cold-compile-guard.lisp exists for, committed inside this
   arc's own suite and caught by that guard on its first gate run.
   Source ORDER is the only reliable guard; the compiler warns about
   the READER, never the binder.")


(defun check-htmx-stub ()
  "The rewrite emits an XHTML div carrying the fragment URL — and the
   namespace DECLARATION, which is the half a node-property check
   cannot see. Two assertions, counted separately, because they fail
   independently: the stub can be structurally perfect and still go out
   in no namespace."
  (let ((got (handler-case
                 (serialise
                  (funcall (find-symbol "REWRITE-TO-HTMX-FILE"
                                        "CL-XML-VOCABULARIES/XINCLUDE")
                           (fixture "host-xptr-shorthand.xml")))
               (error (c)
                 (fail "htmx rewrite" "signalled ~A: ~A" (type-of c) c)
                 nil))))
    (when got
      (unless (search "hx-get=\"/fragment?doc=frag.xml&amp;xpointer=B1\"" got)
        (fail "htmx stub carries the fragment URL" "got ~S" got))
      (unless (search "xmlns=\"http://www.w3.org/1999/xhtml\"" got)
        (fail "htmx stub is in the XHTML namespace"
              "no xmlns declaration in the SERIALISED stub — ~
               CREATE-ELEMENT-NS sets the property without emitting the ~
               declaration, so this is invisible to a node check. Got ~S"
              got))
      ;; No xi:fallback on that fixture, so the stub body is the default
      ;; placeholder. The OTHER branch of BUILD-HTMX-STUB — the one that
      ;; imports xi:fallback content to use as the visible placeholder —
      ;; is checked below, because a ported branch nothing exercises is
      ;; a ported branch nobody has run.
      (unless (search *default-stub-content* got)
        (fail "htmx stub without fallback shows the default placeholder"
              "got ~S" got)))
    3))

(defun check-htmx-fallback-placeholder ()
  "xi:fallback content becomes the stub's visible placeholder.

   The second branch of BUILD-HTMX-STUB, and the only place in the htmx
   path that imports nodes. Untested until 2026-08-30, which for ported
   code means unrun."
  (handler-case
      (let ((got (serialise
                  (funcall (find-symbol "REWRITE-TO-HTMX-FILE"
                                        "CL-XML-VOCABULARIES/XINCLUDE")
                           (fixture "host-fallback.xml")))))
        ;; xmlns="" since internal record of 2026-11-25 (K5): the fallback's <oops> is in NO
        ;; namespace, and the stub declares XHTML the default. fxml wrote
        ;; it bare, which re-reads as an XHTML element; the engine's
        ;; builder keeps it where it was.
        (unless (search "<oops xmlns=\"\">fell back</oops>" got)
          (fail "htmx stub uses xi:fallback as its placeholder" "got ~S" got))
        (when (search *default-stub-content* got)
          (fail "htmx stub with a fallback omits the default placeholder"
                "got ~S" got)))
    (error (c) (fail "htmx stub uses xi:fallback as its placeholder"
                     "signalled ~A: ~A" (type-of c) c)))
  2)

(defun check-file-output ()
  "RESOLVE-FILE :OUTPUT-PATH writes the same document it would return.

   This is the only case that exercises SERIALIZE-TO-FILE, and the
   reason it is worth a cell is hazard two of the port: an FXML DOM fed
   to a CXML sink emits deprecation warnings and INVALID output — the
   SAX events do not cross the library boundary cleanly. The pre-port
   code serialised through CXML:MAKE-OCTET-STREAM-SINK, which was right
   for an STP tree, and a faithful port would have kept it. Nothing
   else here ever writes a file, so nothing else would notice."
  (let ((out (merge-pathnames "xinclude-conformance-output.xml"
                              (uiop:temporary-directory))))
    (unwind-protect
         (handler-case
             (let* ((resolve (find-symbol "RESOLVE-FILE"
                                          "CL-XML-VOCABULARIES/XINCLUDE"))
                    (want (serialise (funcall resolve (fixture "host-simple.xml")))))
               (funcall resolve (fixture "host-simple.xml") :output-path out)
               (let ((got (uiop:read-file-string out)))
                 (unless (search want got)
                   (fail "resolve-file :output-path writes the resolved document"
                         "~%      want to find ~S~%      in file    ~S" want got))))
           (error (c) (fail "resolve-file :output-path writes the resolved document"
                            "signalled ~A: ~A" (type-of c) c)))
      (ignore-errors (delete-file out))))
  1)

;;; ── The source document is not consumed

(defun check-no-aliasing ()
  "One source, included TWICE in one document, must appear twice.

   This is the assertion the representation change put at risk, though
   MEASUREMENT moved where the risk actually lives. fxml turns out to
   police the two directions differently: reparenting ACROSS documents
   signals WRONG_DOCUMENT_ERR, so dropping the import on the include
   path fails loudly (verified by doing it); reparenting WITHIN one
   document moves the node silently. The include path is therefore
   guarded by the library, and the fallback path — which is
   same-document — is where a silent move would be possible, though
   there it is also harmless, since the xi:include that owned the
   xi:fallback is deleted in the same breath.

   What is left for this case to hold is the parse CACHE: two includes
   of one href resolve against ONE parsed tree, and each has to come
   away with its own copy of it. That is a property of this resolver,
   not of fxml, and no single-include fixture — which is every other
   case in this file — can see it."
  (handler-case
      (let ((got (serialise
                  (funcall (find-symbol "RESOLVE-FILE" "CL-XML-VOCABULARIES/XINCLUDE")
                           (fixture "host-twice.xml"))))
            (want (format nil "<host ~A><frag xml:base=\"frag.xml\"><a xml:id=\"A1\">alpha</a>~
                               <b xml:id=\"B1\">beta</b></frag>~
                               <frag xml:base=\"frag.xml\"><a xml:id=\"A1\">alpha</a>~
                               <b xml:id=\"B1\">beta</b></frag></host>" +xi+)))
        (unless (string= got want)
          (fail "one source included twice appears twice"
                "~%      want ~S~%      got  ~S" want got)))
    (error (c) (fail "one source included twice appears twice"
                     "signalled ~A: ~A" (type-of c) c)))
  1)

;;; ── The core, driven directly (internal record of 2026-11-25, decision of 2026-11-25)
;;;
;;; The facade is a thin composition over core.lisp's generics, and these
;;; pins hold that the core is usable on its own terms: a policy that is
;;; NOT the specification's, defined here as any caller would define one,
;;; changes only what it drives — RUN calls this before the cases, so
;;; every case above is answered with the policy's class and method
;;; already in the image. Every symbol of the system is found at run
;;; time, for the reason the cases name their conditions as strings.

(defun xi-call (name &rest args)
  "Call /xinclude's (or, NAME qualified, another package's) function NAME."
  (let ((colon (position #\: name)))
    (apply (if colon
               (find-symbol (subseq name (1+ colon)) (subseq name 0 colon))
               (find-symbol name "CL-XML-VOCABULARIES/XINCLUDE"))
           args)))

(defun define-frag-only-policy ()
  "A processor that resolves only the includes whose href is frag.xml:
   INCLUDE-WANTED-P, the core's WHEN, answered by a predicate. Read at
   run time, after /xinclude loads."
  (eval (read-from-string
         "(progn
            (defclass cl-xml-vocabularies/xinclude-conformance::frag-only
                (cl-xml-vocabularies/xinclude:xinclude-processor) ())
            (defmethod cl-xml-vocabularies/xinclude:include-wanted-p
                ((processor cl-xml-vocabularies/xinclude-conformance::frag-only) include)
              (equal (cl-xml-vocabularies/xinclude:include-href include) \"frag.xml\")))")))

(defun pin (label want thunk)
  "One pin: THUNK's document serialised must be WANT."
  (handler-case
      (let ((got (serialise (funcall thunk))))
        (unless (string= got want)
          (fail label "~%      want ~S~%      got  ~S" want got)))
    (error (c) (fail label "signalled ~A: ~A" (type-of c) c)))
  1)

(defun check-core-pins ()
  "The policy beyond the specification (INCLUDE-WANTED-P naming one
   include: the other left an xi:include), the specification's processor
   over the same host, both fixups suppressed at user option (XInclude 1.0
   §4.5), the source untouched by RESOLVE, and a remote include fixed up
   like a local one (XInclude 1.0 §4.5.5; it had no xml:base before)."
  (define-frag-only-policy)
  (let ((frag (format nil "<frag xml:base=\"frag.xml\"><a xml:id=\"A1\">alpha</a>~
                           <b xml:id=\"B1\">beta</b></frag>")))
    (+ (pin "a policy resolves only the includes it wants"
            (format nil "<host ~A>~A<xi:include href=\"plain.txt\" parse=\"text\"/></host>" +xi+ frag)
            (lambda ()
              (xi-call "PROCESS-DOCUMENT"
                       (make-instance (find-symbol "FRAG-ONLY" "CL-XML-VOCABULARIES/XINCLUDE-CONFORMANCE"))
                       (xi-call "PARSE-DOCUMENT" (fixture "host-mixed.xml")))))
       (pin "the specification's processor resolves both"
            (format nil "<host ~A>~Araw &lt;text&gt; &amp; stuff</host>" +xi+ frag)
            (lambda () (xi-call "RESOLVE-FILE" (fixture "host-mixed.xml"))))
       (pin "base and language fixup suppressed at user option"
            (format nil "<host ~A xml:lang=\"en\"><frag><a xml:id=\"A1\">alpha</a>~
                         <b xml:id=\"B1\">beta</b></frag></host>" +xi+)
            (lambda ()
              (xi-call "PROCESS-DOCUMENT"
                       (make-instance (find-symbol "XINCLUDE-PROCESSOR" "CL-XML-VOCABULARIES/XINCLUDE")
                                      :fixup-base nil :fixup-language nil)
                       (xi-call "PARSE-DOCUMENT" (fixture "host-lang.xml")))))
       (pin "resolve leaves its source untouched"
            (format nil "<host ~A><xi:include href=\"frag.xml\"/></host>" +xi+)
            (lambda ()
              (let ((source (xi-call "PARSE-DOCUMENT" (fixture "host-simple.xml")))
                    (builder (xi-call "CL-XML-VOCABULARIES/DOM:MAKE-PIECE-BUILDER")))
                (xi-call "RESOLVE" source)
                ;; the scaffold source, copied as it now stands into a
                ;; piece document the serialiser writes
                (xi-call "CL-XML-VOCABULARIES/DOM:PB-APPEND-COPY" builder source)
                (xi-call "CL-XML-VOCABULARIES/DOM:PIECE-BUILDER-ROOT" builder))))
       (pin "a remote include takes xml:base"
            (format nil "<host ~A><frag xml:base=\"http://example.test/frag.xml\">~
                         <a xml:id=\"A1\">alpha</a><b xml:id=\"B1\">beta</b></frag></host>" +xi+)
            (lambda ()
              (progv (list (find-symbol "*URI-RESOURCE-OVERRIDES*" "CL-XML-VOCABULARIES/FN"))
                  (list (list (cons "http://example.test/frag.xml"
                                    ;; an override's value is a local PATH, not a URI
                                    (namestring (fixture "frag.xml")))))
                (xi-call "RESOLVE-FILE" (fixture "host-remote-mirror.xml"))))))))

;;; ── The limit bounds the inclusion chain's depth, not the count (internal record of 2026-11-26)
;;;
;;; XInclude 1.0 §4.2.7 names a loop by the inclusion chain, and sets no
;;; limit. *INCLUDE-LOOP-LIMIT* counted every expansion of a document until
;;; internal record of 2026-11-26, so any document of more than 128 xi:include elements was
;;; refused (internal record of 2026-11-25 F4); now it bounds the chain's depth alone.

(defun with-limit (limit thunk)
  "THUNK's value with /xinclude's *INCLUDE-LOOP-LIMIT* bound to LIMIT."
  (progv (list (find-symbol "*INCLUDE-LOOP-LIMIT*" "CL-XML-VOCABULARIES/XINCLUDE"))
      (list limit)
    (funcall thunk)))

(defun refused-not-loop (label thunk)
  "One pin: THUNK must signal an XINCLUDE-ERROR that is not an XINCLUDE-LOOP
   — the depth limit, never a loop. A SERIOUS-CONDITION is caught too: an
   unbounded chain ends in stack exhaustion, which is not an ERROR."
  (handler-case
      (progn (funcall thunk)
             (fail label "expected the depth limit's XINCLUDE-ERROR, but it resolved"))
    (serious-condition (c)
      (unless (and (typep c (find-symbol "XINCLUDE-ERROR" "CL-XML-VOCABULARIES/XINCLUDE"))
                   (not (typep c (find-symbol "XINCLUDE-LOOP" "CL-XML-VOCABULARIES/XINCLUDE"))))
        (fail label "expected the depth limit's XINCLUDE-ERROR, got ~A: ~A" (type-of c) c))))
  1)

(defun define-no-chain-policy ()
  "A processor whose CHECK-INCLUSION-LOOP adds no link to the chain, so
   only the depth limit can stop a loop. Read at run time."
  (eval (read-from-string
         "(progn
            (defclass cl-xml-vocabularies/xinclude-conformance::no-chain
                (cl-xml-vocabularies/xinclude:xinclude-processor) ())
            (defmethod cl-xml-vocabularies/xinclude:check-inclusion-loop
                ((processor cl-xml-vocabularies/xinclude-conformance::no-chain) include)
              (declare (ignore include))
              nil))")))

(defun check-depth-limit ()
  "Four pins: 429 includes in one document resolve under the default limit;
   a chain three deep (chain-1.xml to chain-3.xml, then frag.xml) resolves
   with the limit 3 and is refused with 2; a policy with no chain check is
   stopped by the depth limit, not by the stack."
  (define-no-chain-policy)
  (let ((host (merge-pathnames "xinclude-conformance-429.xml" (uiop:temporary-directory))))
    (unwind-protect
         (progn
           (with-open-file (o host :direction :output :if-exists :supersede)
             (format o "<host ~A>" +xi+)
             (dotimes (i 429)
               (format o "<xi:include href=\"~A\"/>" (cl-xml-vocabularies/fn::path-to-file-uri (namestring (fixture "frag.xml")))))
             (format o "</host>"))
           (handler-case
               (let* ((got (serialise (xi-call "RESOLVE-FILE" host)))
                      (frags (loop with start = 0
                                   for at = (search "<frag " got :start2 start)
                                   while at count t do (setf start (1+ at)))))
                 (unless (= frags 429)
                   (fail "more includes than *include-loop-limit* resolve"
                         "~D frag elements, not 429" frags)))
             (error (c) (fail "more includes than *include-loop-limit* resolve"
                              "signalled ~A: ~A" (type-of c) c))))
      (ignore-errors (delete-file host))))
  (+ 1
     (pin "an inclusion chain as deep as the limit resolves"
          (format nil "<chain1 ~A><chain2 xml:base=\"chain-2.xml\"><chain3 xml:base=\"chain-3.xml\">~
                       <frag xml:base=\"frag.xml\"><a xml:id=\"A1\">alpha</a><b xml:id=\"B1\">beta</b>~
                       </frag></chain3></chain2></chain1>" +xi+)
          (lambda () (with-limit 3 (lambda () (xi-call "RESOLVE-FILE" (fixture "chain-1.xml"))))))
     (refused-not-loop "an inclusion chain deeper than the limit is refused"
                       (lambda ()
                         (with-limit 2 (lambda () (xi-call "RESOLVE-FILE" (fixture "chain-1.xml"))))))
     (refused-not-loop "a policy with no chain check stops at the depth limit"
                       (lambda ()
                         (with-limit 8
                           (lambda ()
                             (xi-call "PROCESS-DOCUMENT"
                                      (make-instance (find-symbol "NO-CHAIN" "CL-XML-VOCABULARIES/XINCLUDE-CONFORMANCE"))
                                      (xi-call "PARSE-DOCUMENT" (fixture "loop-a.xml")))))))))

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(defun run ()
  "Returns (values pass fail)."
  (let ((*failures* nil) (checks 0))
    (handler-case (load-without-reload:load-without-reload "cl-xml-vocabularies/xinclude")
      (error (c)
        (format t "~&  xinclude-conformance: /xinclude will not load — ~A~%" c)
        (return-from run (values 0 1))))
    ;; the pins first: the cases then run with a non-spec policy defined
    (incf checks (check-core-pins))
    (incf checks (check-depth-limit))
    (dolist (c *cases*)
      (destructuring-bind (label file expectation) c
        (incf checks)
        (check-case label file expectation)))
    (incf checks (check-htmx-stub))
    (incf checks (check-htmx-fallback-placeholder))
    (incf checks (check-file-output))
    (incf checks (check-no-aliasing))
    (let ((failed (length *failures*)))
      (when *failures*
        (format t "~&  xinclude-conformance failures:~%")
        (dolist (f (reverse *failures*))
          (format t "    ~A: ~A~%" (car f) (cdr f))))
      (values (- checks failed) failed))))
