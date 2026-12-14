;;;; eqname.lisp — the lexical rules of an EQName's URI part, in the
;;;; one layer every consumer of them already depends on.
;;;;
;;;; Three systems read `Q{uri}local` spellings and none of them can
;;;; see the others: the XPath lexer (xpath-syntax), the navigator's
;;;; runtime name resolver (dom), and the XSLT compiler's attribute
;;;; name resolvers (xslt). Each had its own `Q{` splitter and each
;;;; passed the URI through VERBATIM — found in the rung-3 phase-2
;;;; review (2026-08-22) when a new `$Q{uri}local` lexer rule was
;;;; checked against the spec's own prod/EQName cases and turned out to
;;;; inherit the older rules' gap. The parser and dom are siblings with
;;;; no code-bearing ancestor but this umbrella, so the rule lives here,
;;;; once, in an implementation package (the vocab files beside it are
;;;; symbol homes only, per the project's package convention).

(defpackage #:cl-xml-vocabularies/eqname
  (:use #:cl)
  ;; the implementation's interface (src/host/interface.lisp, internal record of 2026-12-09):
  ;; the weak tables below
  (:local-nicknames (#:host #:cl-xml-vocabularies/host))
  (:export #:normalize-braced-uri #:collapse-xml-whitespace #:canonical-eqname
           #:uri-qualified-name-without-prefix
           ;; the identity layer (docs/naming-substrate-spec.md §2):
           ;; one package per namespace URI, one home for no namespace,
           ;; one interning door. Re-exported by NAV: and EVAL:.
           #:*no-namespace-package* #:namespace-home-p
           #:scaffold-namespace-package #:fresh-namespace-package #:fn-home #:name-symbol
           #:name-uri #:name-string #:component-key #:function-key
           ;; the homes' lifetimes and the pin (internal record of 2026-11-20, decision of 2026-11-19)
           #:home-lifetime #:home-pinned-p #:with-home-pins #:pin-homes
           #:note-home-read #:mark-sighted-home #:define-home))

(in-package #:cl-xml-vocabularies/eqname)

(defun normalize-braced-uri (uri)
  "The namespace URI a BracedURILiteral `Q{...}` denotes: leading and
   trailing whitespace removed, each internal run of whitespace
   collapsed to one space. Nothing else — in particular NO
   percent-decoding.

   The XPath 3.1 conformance cases are the authority, not an
   inference from the grammar: prod/EQName eqname-024 binds
   `$Q{ urn:foo bar }x` and reads it back as `$Q{urn:foo   bar}x` and
   `$Q{urn:foo bar}x` — ONE variable; eqname-025 reads `$Q{}T` back as
   `$Q{  }T`; eqname-033 keeps `Q{foo%20bar}` and `Q{foo bar}`
   DISTINCT. Whitespace here is the XML set: space, tab, CR, LF."
  (collapse-xml-whitespace uri))

(defun collapse-xml-whitespace (string)
  "fn:normalize-space over the XML whitespace set (space, tab, CR, LF):
   leading and trailing runs removed, each internal run collapsed to one
   space. Lifted out of NORMALIZE-BRACED-URI 2026-10-07 because the
   grammar needs the same operation for `processing-instruction(\" p \")'
   (XPath 3.1 §2.5.5.2: the target is fn:normalize-space(N)), and both
   readers — the XPath parser and the XQuery reader — must call ONE
   function for it."
  (let ((out (make-string-output-stream))
        (pending nil) (started nil))
    (loop for c across string
          do (if (member c '(#\Space #\Tab #\Newline #\Return))
                 (setf pending started)
                 (progn (when pending (write-char #\Space out))
                        (setf pending nil started t)
                        (write-char c out))))
    (get-output-stream-string out)))

;;; CANONICAL-COMPONENT-NAME lived here until phase B of the symbol
;;; conversion (2026-08-23). It spelled an unprefixed name `Q{}local`
;;; so that two spellings of ONE name would collide in a STRING-keyed
;;; component table — the whole of the naming truth table's mechanism
;;; D, addressed one component kind at a time (rung 3 phase 3). None
;;; of that is needed once a name is interned: NAME-SYMBOL gives one
;;; object per expanded name, for every lexical form at once, and the
;;; tables key on identity. It had no callers left and is deleted
;;; rather than kept as a synonym, because a second way to spell a
;;; name is exactly what this rung removes.

(defun canonical-eqname (name)
  "NAME with its braced URI normalised, if it has one; any other
   string unchanged. For the `Q{...}local` passthrough arms of the
   name resolvers, which are otherwise idempotent by construction —
   this is what makes `Q{  u  }x` and `Q{u}x` the same table key on
   every side of every boundary."
  (if (and (stringp name) (> (length name) 1) (string= "Q{" name :end2 2))
      (let ((close (position #\} name)))
        (if close
            (let ((uri (subseq name 2 close)))
              (if (find-if (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return))) uri)
                  (concatenate 'string "Q{" (normalize-braced-uri uri) (subseq name close))
                  name))
            name))
      name))

(defun uri-qualified-name-without-prefix (name)
  "NAME, a `Q{uri}…' spelling, with the prefix a 4.0 URIQualifiedName may
   carry taken off: (values `Q{uri}local' PREFIX), or NAME and NIL when it
   has none (or is no `Q{…}' spelling at all). spec:xpath-40#id-namespaces-and-qnames “Namespaces and QNames” Namespaces
   and QNames: `A URIQualifiedName may now supply a prefix as well as a URI
   and local name. [Issue 2079 PR 2227]' — `URIQualifiedName ::=
   BracedURILiteral (NCName \":\")? NCName' — and `When comparing two
   expanded QNames, the prefixes are ignored', so the identity (NAME-SYMBOL)
   is the URI and the local part. The caller decides whether 4.0 is in
   force: XPath 3.1's production has no prefix there. afl-q4c Q3c,
   2026-10-22."
  (let ((close (and (stringp name) (> (length name) 1) (string= "Q{" name :end2 2)
                    (position #\} name))))
    (let ((colon (and close (position #\: name :start (1+ close)))))
      (if colon
          (values (concatenate 'string (subseq name 0 (1+ close)) (subseq name (1+ colon)))
                  (subseq name (1+ close) colon))
          (values name nil)))))

;;; ---- the identity layer: moved here from src/dom/navigator.lisp ----
;;; (phase-A review, 2026-08-23 — see the note left there).

(defvar *no-namespace-package*
  ;; NECESSARY (internal record of 2026-11-19): the definition itself; no namespace has no URI to register
  (or (find-package "com.afluentlife.no-namespace")
      (make-package "com.afluentlife.no-namespace" :use '()))
  "Home for names in NO namespace.

   XML Namespaces reserves nothing for absence — it reserves only the
   `xml` and `xmlns` prefixes — so a sentinel has to be CHOSEN, and one
   common package is the faithful choice because absence is a single
   GLOBAL scope: unprefixed `para` in two documents is the same
   expanded name, and //para must match both.

   This package's NAME is a local convention and is NOT a namespace
   URI. Nothing may derive a namespace URI from it — NAMESPACE-URI
   answers \"\" for these names regardless of where the symbol lives.
   Expect it to hold more ATTRIBUTE names than you would guess:
   unprefixed attributes are never in the default namespace.")

(defun namespace-home-p (package)
  "Is PACKAGE a NAMESPACE HOME — a package the engine may intern a
   document's names in? Exactly when CL-XML-XMLNS has a namespace URI
   registered for it (a vocabulary's own registration, or one
   SCAFFOLD-NAMESPACE-PACKAGE made), or it is *NO-NAMESPACE-PACKAGE*.

   The one judgment, asked by two parties: SCAFFOLD-NAMESPACE-PACKAGE,
   which may answer a URI with no other package, and DOCRECORD's
   NAMESPACE-PACKAGE-P, which decides that `xs:decimal` in a docstring
   names a vocabulary term rather than a definition. A package's NAME
   decides nothing: a code package can be called anything a document's
   URI spells (CL, KEYWORD, CL-XML-VOCABULARIES/EVAL, FXML.DOM), and
   internal record of 2026-11-06 S1 measured every one of them taken as a namespace's home
   by name. Measured 2026-11-06 in an image with the engine loaded: the
   dotted-name arm this replaces in DOCRECORD answered only for code
   packages (FXML.DOM, QURI.URI, TRIVIA.LEVEL0 …) beyond the registered
   homes, and changed one docstring record, `fdom:parent-node`, from
   vocabulary to the definition it is."
  (and package
       (or (eq package *no-namespace-package*)
           (cl-xml-xmlns:find-namespace-uri package))
       t))

(defun fresh-namespace-package (uri)
  "A new, empty package for namespace URI, whose name no code package has.

   Named by the URI itself, the repo's URI-as-package-name convention,
   when the URI carries a colon and no package has that name: a colon
   cannot stand unescaped in a package prefix, so no code package is
   called that (none in the loaded image, internal record of 2026-11-06 S2). Otherwise —
   a bare word such as CL or XSL, or a name some package already
   holds — `Q{URI}`, the URIQualifiedName's own braces, which no code
   package spells either, with a counter if even that is taken. The
   name is a convenience for a reader of the image and nothing more:
   NAME-URI answers the URI from the registration."
  ;; NECESSARY (internal record of 2026-11-19): the FIND-PACKAGEs probe for a NAME collision, the one question by name
  (let ((name (if (and (find #\: uri) (not (find-package uri)))
                  uri
                  (loop for k from 0
                        for name = (format nil "Q{~a}~@[~d~]" uri (and (plusp k) k))
                        unless (find-package name) return name))))
    (make-package name :use '())))

;;; ---- the homes' lifetimes (internal record of 2026-11-20, decision of 2026-11-19) ----
;;; A DEFINED vocabulary's home is permanent; a home a COMPILE has read names
;;; from (a stylesheet, an XQuery module, a schema) is pinned by the compiled
;;; unit for that unit's life; a home only a parsed document has used is
;;; releasable IN PRINCIPLE. David: parsing a document can be the lexer stage
;;; of a compiler. The lifetimes and the pin are built here; RELEASE is not
;;; (a later plan, with its own retained-memory measurement), so nothing
;;; below ever unregisters or deletes a home.

(defvar *sighted-homes* (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "Each namespace home made ON SIGHT rather than by a definition, with how:
   :DOCUMENT — by SCAFFOLD-NAMESPACE-PACKAGE, for a name met in a document,
   a pattern or an expression; :PROVISIONAL — by the XSD walker, for a
   namespace a schema reaches before its own vocabulary is defined
   (MARK-SIGHTED-HOME). A home not here is DEFINED (HOME-LIFETIME): a
   DEFINE-XML-VOCABULARY's, a function library's (DEFINE-HOME), the
   no-namespace home. Weak on the home, so a home a later release deletes
   leaves no entry.")

(defvar *home-pins* (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "Compiled unit → the namespace homes it read names from (PIN-HOMES): a
   compiled stylesheet, an XQuery module's form, a walked schema's
   vocabulary. Weak on the UNIT, strong on the homes: the pin lasts exactly
   as long as the unit, which holds the names (symbols) it was compiled
   against — a template's pattern matches an element by EQ on its name
   (internal record of 2026-11-19), so a home released under a live unit would leave it matching
   nothing a later parse makes (internal record of 2026-11-20 S1, the unconditional drop).")

(defvar *home-reads* nil
  "NIL, or the collector a compile binds (WITH-HOME-PINS): a cons whose CAR
   is the namespace homes the compile's name doors have handed out, each
   once (NOTE-HOME-READ). NIL outside a compile, so a document's parse pays
   one special read per home asked for.")

(defun home-reads-noted-p ()
  "Is a compile in progress noting the homes its name doors hand out
   (*HOME-READS*)? NAV:SLICE-NAME-TEST-SYMBOL takes the door whenever one
   is, so the compile pins every home it read; otherwise it may answer a
   name it has answered before by identity (internal record of 2026-11-30 R7)."
  (and *home-reads* t))

(defun note-home-read (home)
  "HOME, noted as read by the compile in progress (*HOME-READS*), when one
   is and HOME is a namespace home; HOME returned either way, so a name door
   wraps the home it answers. The doors that call it: SCAFFOLD-NAMESPACE-
   PACKAGE (every name a compile interns or finds), the XSD walker's
   ENSURE-VOCABULARY, and a compile's walk of a tree parsed before it began
   (the stylesheet's own)."
  (let ((reads *home-reads*))
    (when (and reads home (not (member home (car reads) :test #'eq))
               (namespace-home-p home))
      (push home (car reads))))
  home)

(defun pin-homes (unit homes)
  "UNIT, a compiled unit, pins HOMES (namespace homes) for its life
   (*HOME-PINS*): none of them is RELEASABLE while UNIT is reachable.
   Returns UNIT."
  (when (and unit homes)
    (setf (gethash unit *home-pins*) (union homes (gethash unit *home-pins*) :test #'eq)))
  unit)

(defmacro with-home-pins (&body body)
  "BODY, a compile, evaluated with a fresh collector of the namespace homes
   its name doors hand out (*HOME-READS*); its primary value, the compiled
   unit, then pins them (PIN-HOMES), and an enclosing compile's collector
   is given them too — a stylesheet pins what the schemas and modules it
   compiles read. Every value of BODY is returned."
  (let ((reads (gensym "READS")) (values (gensym "VALUES")))
    `(let* ((,reads (list nil))
            (,values (let ((*home-reads* ,reads))
                       (multiple-value-list (progn ,@body)))))
       (pin-homes (first ,values) (car ,reads))
       (dolist (home (car ,reads))
         (note-home-read home))
       (values-list ,values))))

(defun mark-sighted-home (home how)
  "Record that HOME was made on sight, HOW being :DOCUMENT or :PROVISIONAL
   (*SIGHTED-HOMES*), by the door that made it. Returns HOME."
  (setf (gethash home *sighted-homes*) how)
  home)

(defun define-home (home)
  "HOME is DEFINED from now on: a door that defines a namespace's names in a
   home first made on sight says so. REGISTER-FUNCTION-LIBRARY is one — the
   EXPath modules make their homes through SCAFFOLD-NAMESPACE-PACKAGE when
   they load, then define their functions there. Returns HOME."
  (when home
    (remhash home *sighted-homes*))
  home)

(defun home-pinned-p (home)
  "Does a live compiled unit pin HOME (*HOME-PINS*)?"
  (block pinned
    (maphash (lambda (unit homes)
               (declare (ignore unit))
               (when (member home homes :test #'eq)
                 (return-from pinned t)))
             *home-pins*)
    nil))

(defun home-lifetime (home)
  "HOME's lifetime in the registry: :DEFINED — a home no on-sight door made
   (a DEFINE-XML-VOCABULARY's, a function library's, the no-namespace home),
   or a provisional one its vocabulary has since adopted — permanent;
   :PINNED — made on sight, and some live compiled unit read names from it;
   :RELEASABLE — made on sight and pinned by nothing: only parsed documents
   have used it, which a release (not built: internal record of 2026-11-20) could drop. NIL for
   a package that is no namespace home (NAMESPACE-HOME-P)."
  ;; A home made on sight, by a schema walk (:PROVISIONAL) or a document or
  ;; stylesheet (:DOCUMENT), that the registry no longer calls provisional
  ;; has been ADOPTED by its namespace's vocabulary: DEFINED (internal record of 2026-11-07;
  ;; the document's since internal record of 2026-12-01, whose SCAFFOLD-NAMESPACE-PACKAGE
  ;; registers it provisional).
  (let ((sighted (and home (gethash home *sighted-homes*))))
    (cond ((not (namespace-home-p home)) nil)
          ((or (null sighted)
               (not (cl-xml-xmlns:namespace-provisional-p
                     (cl-xml-xmlns:find-namespace-uri home))))
           :defined)
          ((home-pinned-p home) :pinned)
          (t :releasable))))

(defun scaffold-namespace-package (uri)
  "The package a name with namespace URI belongs in, created and
   registered on first sight.

   Registered vocabularies (xsl:, fn:, the wml: family …) resolve
   through CL-XML-XMLNS, so the scaffold's symbols are the SAME objects
   the rest of the engine already uses rather than a parallel set. A URI
   nothing has registered gets a FRESH package (FRESH-NAMESPACE-PACKAGE),
   registered so the next document agrees with this one.

   The registration is the ONLY way a URI finds a package. Until internal record of 2026-11-06
   an unregistered URI was looked up as a package NAME first, so
   xmlns:a=\"CL\" made COMMON-LISP the namespace's home (a package-lock
   error at the first local name), \"CL-XML-VOCABULARIES/EVAL\" interned
   the document's names among the engine's own, and
   \"com.afluentlife.fn\" re-registered the fn package under that URI, so
   fn:concat's name answered it. Namespaces in XML §2.2 deprecates such
   relative URI references without forbidding them, so the document is
   accepted and the namespace silently gets a package of its own."
  ;; …and a home made here is made ON SIGHT, its lifetime a document's until
  ;; a compiled unit pins it; every home answered is noted for the compile
  ;; in progress, if any (internal record of 2026-11-20, decision of 2026-11-19). It is registered
  ;; PROVISIONAL, as a schema walk's is (internal record of 2026-11-07): a document or stylesheet
  ;; that meets a namespace before the namespace's vocabulary loads holds
  ;; the home for it, and the vocabulary's DEFINE-XML-VOCABULARY ADOPTS it —
  ;; renames this package, so every name already interned here, in a node
  ;; or a compiled pattern, is the vocabulary's own symbol, its NAME-URI the
  ;; registration's — instead of being refused (internal record of 2026-12-01, decision of 2026-12-01:
  ;; reltable-complete's stylesheet met XLink, and cl-xmlns-xlink could not
  ;; load after it). A second vocabulary is still refused: an adopted home
  ;; is no longer provisional.
  (note-home-read
   (if (zerop (length uri))
       *no-namespace-package*
       (or (cl-xml-xmlns:find-namespace-package uri)
           (let ((package (fresh-namespace-package uri)))
             (cl-xml-xmlns:register-namespace uri package :provisional t)
             (mark-sighted-home package :document))))))

(defun fn-home ()
  "The namespace home of the XPath functions namespace,
   http://www.w3.org/2005/xpath-functions — the package fn:concat's name is
   interned in — as the registry has it (CL-XML-XMLNS). The engine reaches
   it here, by its URI, never by the package's name: until internal record of 2026-11-19
   (decision of 2026-11-19; internal record of 2026-11-18 R4) twelve sites spelled
   (FIND-PACKAGE \"com.afluentlife.fn\"), and a home's name is a convenience
   for a reader of the image, not its identity (FRESH-NAMESPACE-PACKAGE)."
  (cl-xml-xmlns:find-namespace-package "http://www.w3.org/2005/xpath-functions"))

(defun drop-global-nicknames (prefixes)
  "Take each of PREFIXES off the global nicknames of the home the registry
   has for it (CL-XML-XMLNS:FIND-PREFIX-PACKAGE), leaving its name and any
   other nickname. CL-XML-XMLNS's DEFINE-XML-VOCABULARY gives every
   vocabulary its prefix as a GLOBAL nickname, lower-case, so the reader,
   which upcases an unescaped prefix, never reaches it: internal record of 2026-11-18 found no
   reader in src/, and internal record of 2026-11-19 none in tools/, test/ or with the nicknames
   removed under the labels (decision of 2026-11-19). A reader writes the home's
   package-local nickname, or asks the registry; the names stay
   com.afluentlife.PREFIX (decision of 2026-11-18)."
  (dolist (prefix prefixes)
    (let ((home (cl-xml-xmlns:find-prefix-package prefix)))
      (when (and home (member prefix (package-nicknames home) :test #'string=))
        (rename-package home (package-name home)
                        (remove prefix (package-nicknames home) :test #'string=))))))

;; the nine standard vocabularies src/vocab defines, every one loaded before
;; this file (the module is :SERIAL)
(drop-global-nicknames '("xml" "xs" "xsi" "fn" "math" "map" "array" "op" "xsl"))

(defun name-uri (name)
  "The namespace URI of NAME's expanded name — \"\" for no namespace.

   The reverse of SCAFFOLD-NAMESPACE-PACKAGE, and it is total because
   that function REGISTERS every package it creates: CL-XML-XMLNS
   keeps both directions of the correspondence. The URI is read from
   that registration and NEVER from the package's name — a fresh
   namespace package is often not named by its URI (`Q{CL}` for the URI
   CL), and a package nothing registered is no namespace's home
   (NAMESPACE-HOME-P), so a symbol homed there, a keyword or an engine
   symbol, is in no namespace and answers \"\", as SXML-NAME-URI already
   did. A gensym (no home package) and *NO-NAMESPACE-PACKAGE* answer \"\"
   too. Until internal record of 2026-11-06 the package name was the fallback, and KEYWORD
   or CL-XML-VOCABULARIES/EVAL answered as namespace URIs."
  (if (symbolp name)
      (let ((pkg (symbol-package name)))
        (or (and pkg (not (eq pkg *no-namespace-package*))
                 (cl-xml-xmlns:find-namespace-uri pkg))
            ""))
      ""))

(defun name-string (name)
  "NAME rendered as the EQName `Q{uri}local` — for ERROR MESSAGES and
   anywhere a name has to become text again.

   Not `(format nil \"~a\" name)`: printing a symbol gives its name
   without its package, which is the namespace silently dropped. This
   is also the spelling the component tables held as strings before
   rung 3 phase B, so the messages that show a component name keep
   saying what they said."
  (if (symbolp name)
      (format nil "Q{~a}~a" (name-uri name) (symbol-name name))
      name))

(defun component-key (kind name &optional arity)
  "The table key for the component (KIND, NAME[, ARITY]) — the
   identity XSLT 3.0 \u00a73.5.1 gives a component, as a key.

   A CONS, not a string. It used to be `(format nil \"~a|~a\" kind
   name)`, which cannot survive NAME becoming a symbol: ~A prints a
   symbol's name WITHOUT its package, so `Q{u}x` and `x` would collide
   on the key `variable|x` — the exact defect rung 3 exists to remove.
   Under EQUAL a cons of (string, symbol) compares its parts, so every
   existing `:test 'equal` table keeps working untouched."
  (if arity (list kind name arity) (cons kind name)))

(defun function-key (name arity)
  "The table key for a function component: name AND arity together,
   which is what \u00a710.3 says identifies one. Was `~a/~d`; a cons for
   the same reason COMPONENT-KEY is one."
  (cons name arity))

(defun name-symbol (name)
  "NAME as the SYMBOL that IS that expanded name — interned in the
   package representing its namespace URI (SCAFFOLD-NAMESPACE-PACKAGE),
   or in *NO-NAMESPACE-PACKAGE* when it has none.

   This is the naming substrate's invariant I1 (docs/naming-substrate-
   spec.md) as one function: the symbol returned here is EQ to the one
   NAV:NAME returns for a NODE with the same expanded name, so a
   variable `$Q{urn:x}v` and an element `<v xmlns=\"urn:x\"/>` are one
   object. What separates a variable from an element of the same name
   is the TABLE it is looked up in, not its spelling — the Lisp-2
   model, and the spec's own (kind, name[, arity]) component identity.

   Accepts a symbol (returned unchanged) or a RESOLVED name string:
   `Q{uri}local`, or a bare `local`. It does NOT resolve prefixes —
   that needs the static context, which the lexer does not have and
   every caller already has its own site for (NAV:RESOLVE-LEXICAL-
   QNAME for XPath, the XSLT compiler's RESOLVE-VARIABLE-NAME, XQuery's
   own parser). A string that arrives UNRESOLVED (`p:x` from XQuery,
   `?x!term` from SPARQL) interns under that literal name, which is
   exactly what comparing it as a string did.

   That is the safety argument for the conversion: interning is
   INJECTIVE on the resolved-string space — two different strings give
   two different symbols, the same string always the same one — so no
   pair that used to differ starts matching, and no pair that used to
   match stops. Exactly one thing changes, and it is the one intended:
   `x` and `Q{}x` are now the SAME symbol, which is the naming truth
   table's mechanism D for variables, the residue phases 1-3 could
   not close as strings.

   WHO CALLS IT, and when (the phase-A review's performance finding):
   the XPath lexer, ONCE per `$x` / `$Q{u}x` token — those are
   context-free (a variable is R-0: no default namespace ever applies,
   and a braced URI is already expanded), so the IR carries the symbol
   from the start and the evaluator's reference arm does one SYMBOLP
   test. Interning per EVALUATION instead — phase A's first cut — made
   every variable-heavy benchmark 5-25% slower than the STRING= alist
   it replaced, and a memo table keyed on the string object was slower
   still. `$p:x` stays a string in the IR and is resolved + interned
   per evaluation, as it was resolved before.

   TRANSITIONAL, per docs/symbol-conversion-scope.md §4: the string
   arm is the accept-both half that lets the ~30 binding sites across
   XQuery, SPARQL and XSLT migrate one at a time."
  (if (symbolp name)
      name
      (let ((len (length name)))
        (if (and (> len 1) (string= "Q{" name :end2 2))
            (let ((close (position #\} name)))
              (if close
                  (let ((uri (subseq name 2 close))
                        (local (subseq name (1+ close))))
                    ;; The BracedURILiteral whitespace rule — the
                    ;; resolvers normalise on their passthrough arms,
                    ;; but a name minted at runtime (XQuery's and
                    ;; XSLT's try/catch `Q{...}code` family) never met
                    ;; one. Guarded so the common case does not cons.
                    (when (find-if (lambda (c)
                                     (member c '(#\Space #\Tab #\Newline #\Return)))
                                   uri)
                      (setf uri (normalize-braced-uri uri)))
                    (intern local (scaffold-namespace-package uri)))
                  ;; `Q{` with no closing brace is not an EQName at
                  ;; all; intern it verbatim rather than inventing a
                  ;; parse for it.
                  (intern name *no-namespace-package*)))
            (intern name *no-namespace-package*)))))
