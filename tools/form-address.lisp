;;;; tools/form-address.lisp — addresses for top-level Lisp forms, by what
;;;; they DEFINE or by what they CONTAIN.
;;;;
;;;; The structure editors (ai-interact-mcp's lisp-patch-form /
;;;; lisp-edit-form, copied from cl-mcp) name a target by form-type + form-name,
;;;; which reaches only a form that HAS a name. A top-level `(dolist ...)',
;;;; `(let ...)' or `(eval-when ...)' has none, and was unaddressable — on
;;;; 2026-10-02 one such registration form had to be edited as raw text.
;;;;
;;;; The invisible-XML lesson: once a grammar maps every construct to a
;;;; node, every construct has an address, named or not. An ADDRESS here is
;;;; one of two things, told apart by its shape:
;;;;
;;;;   - a REVISION-URI POINTER — the identity a revision URI's fragment
;;;;     uses (docs/design-revision-uris.md, tools/rev-uri.lisp), naming a
;;;;     form by what it defines or where it stands:
;;;;       function(pkg::f)  variable(pkg::*v*)  type(pkg::c)  package(p)
;;;;       method(pkg::m :around (t))  form(define-x pkg::n)  form(3)
;;;;       local(pkg::outer helper)   → the definition holding that labels
;;;;     Parts fall back left to right (XPointer Framework §3.3). Resolved by
;;;;     rev-uri's own scanner, so an editor address and a rev: URI fragment
;;;;     are one vocabulary;
;;;;   - otherwise an XPATH over the file's LOSSLESS code DOM
;;;;     (CD:FILE-DOCUMENT, the vocabulary `code-query' answers), naming a
;;;;     form by what it CONTAINS:
;;;;       dolist[.//call[@name='REGISTER-IR-EXTENSION']]
;;;;       *[head='defmethod'][@qualifiers='AFTER']
;;;;       *[comment()[contains(., 'XTSE0010')]]
;;;;     selects any node inside the target — an element, or a comment the
;;;;     form owns; the resolver climbs to the enclosing top-level form.
;;;;     Symbol names are UPPER case there. code-query's CL-qualified name
;;;;     test, `pkg::sym', is REFUSED in an address (internal record of 2026-11-18): it can
;;;;     select only forms that use the symbol, never its definition.
;;;;
;;;; IDENTITY by the pointer, CONTENT by XPath; an address reaching several
;;;; forms is refused on either route, never resolved to one of them.
;;;;
;;;; A pointer is recognised when every part is one of the Lisp schemes; a
;;;; bare name (an XPointer shorthand) or anything else is XPath.
;;;;
;;;; Every route ends on the editors' own CST (the copied cl-mcp PARSE-TOP-LEVEL-FORMS,
;;;; read exactly as the editors read the file): the form a pointer, an XPath
;;;; or a name reaches is mapped to the CST node whose span CONTAINS its start
;;;; — two readers of one text, so not by equality. Until 2026-10-06 the XPath
;;;; route queried a projection built FROM the CST with FORM-TO-DOM (no
;;;; heads, no comments, a second vocabulary beside code-query's); the
;;;; lossless DOM replaced it once its top-level spans were shown to agree
;;;; with the forms (code-dom-heads-2026-10: every form of src).
;;;;
;;;; The address must reach exactly one top-level form; otherwise the error
;;;; says what it reached. The resolver returns that form's start offset —
;;;; a coordinate, but one computed from the same text the edit then reads
;;;; and never kept: the ADDRESS is what a caller holds.
;;;;
;;;; NAMES, too (2026-10-06). The editors' own form-type + form-name match
;;;; compares printed strings — SYMBOL-NAMEs, and a method's lambda list
;;;; PRIN1'd outside the file's package — so a package-qualified defmethod
;;;; named nothing. NAME-MATCHES reads a name as the LOSSLESS code DOM
;;;; (CD:FILE-DOCUMENT: <head>, @name, @qualifiers, params) names the
;;;; definition, and RESOLVE-NAME answers the editors' *FORM-NAME-RESOLVER*
;;;; protocol with that form's offset, or NIL to leave the name to cl-mcp.
;;;; The lossless DOM can serve where FILE-TO-DOM could not: its top-level
;;;; elements are spans over the file, agreeing with rev-uri's forms on every
;;;; form of src (code-dom-heads-2026-10). test/form-address-tests.lisp.
;;;;
;;;; Load it as the cl-xml-vocabularies/form-address system (preloaded with
;;;; the other editor protocols by cl-xml-vocabularies/editor-protocols) into
;;;; an image that has the editors (the ai-interact-mcp server). It loads
;;;; cl-xml-vocabularies/code-dom (and cl-xml-vocabularies/rev-uri when a
;;;; pointer first needs it) and registers itself as
;;;; AI-INTERACT-MCP:*FORM-ADDRESS-RESOLVER* and *FORM-NAME-RESOLVER* when
;;;; that package is present, as tools/literate.lisp registers its
;;;; managed-file hook.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "CL-XML-VOCABULARIES/CODE-DOM")
    (asdf:load-system "cl-xml-vocabularies/code-dom")))

(defpackage #:form-address
  (:use #:cl)
  (:local-nicknames (#:cd #:cl-xml-vocabularies/code-dom))
  (:export #:resolve #:resolve-xpath #:resolve-pointer #:resolve-name #:name-matches #:pointer-parts
           #:xpath-forms))

(in-package #:form-address)

(defparameter +editors-package-prefixes+
  '("AI-INTERACT-MCP/CL-MCP/" "CL-MCP/SRC/")
  "Where the structure editors' packages live, in order of preference:
   ai-interact-mcp's own copy of cl-mcp's editors, then a cl-mcp checkout
   (an ai-interact-mcp from before the copy).")

(defun %editors-prefix ()
  "The prefix of the loaded editors' packages, the copy before cl-mcp. Every
   lookup goes to ONE set, so the offsets are those of the CST the editors
   read with, even when a real cl-mcp is loaded beside the copy."
  (or (find-if (lambda (prefix) (find-package (concatenate 'string prefix "CST")))
               +editors-package-prefixes+)
      (error "form-address needs the structure editors — load ai-interact-mcp ~
              (its src/cl-mcp copy of cl-mcp's editors) first")))

(defun %cl-mcp (name module)
  "The editors' NAME in their MODULE (\"CST\", \"UTILS/LENIENT-READ\"),
   looked up at run time: this file does not depend on the editors' system,
   it serves it."
  (let ((package (concatenate 'string (%editors-prefix) module)))
    (or (and (find-package package) (find-symbol name package))
        (error "form-address needs the editors' ~A::~A — load ai-interact-mcp first"
               package name))))

(defun %rev-uri (name)
  "tools/rev-uri.lisp's NAME, loading its system the first time a pointer
   needs it. By SYSTEM, not by a path beside this file: loaded as the
   cl-xml-vocabularies/form-address system, this file's *LOAD-TRUENAME* is
   its FASL in the cache, and no rev-uri.lisp lives there."
  (unless (find-package "REV-URI")
    (asdf:load-system "cl-xml-vocabularies/rev-uri"))
  (or (find-symbol name "REV-URI")
      (error "tools/rev-uri.lisp has no ~A" name)))

(defun %read-whole-file (file)
  "FILE's whole text, decoded exactly as cl-mcp's FS-READ-WHOLE-FILE
   decodes it (default external format, CHARACTER elements) so character
   offsets agree — but without its project-root sandbox: the resolver
   only reads, and the edit that follows reads through the sandbox."
  (with-open-file (in file :direction :input :element-type 'character)
    (let* ((buf (make-string (file-length in)))
           (count (read-sequence buf in)))
      (subseq buf 0 count))))

(defun file-expressions (file &optional (text (%read-whole-file file)))
  "FILE's top-level expression nodes, read exactly as cl-mcp's structure
   editors read it — the whole text, lenient about real packages — so
   their start offsets are the editors' own. Only those offsets are used,
   so the read runs with *PACKAGE* a scratch package made for it and
   deleted after: the editors' reader reads a file's forms up to and
   including the first after its IN-PACKAGE in the CALLER's package
   (internal record of 2026-11-19, decision of 2026-11-18: 6 names of src/dom/navigator.lisp's
   namespace-node defstruct into a fresh caller package, 1 of
   src/code-dom/edit.lisp into COMMON-LISP-USER)."
  (let* ((scratch (loop for name = (symbol-name (gensym "FORM-ADDRESS-READ-"))
                        unless (find-package name)
                          return (make-package name :use (cd::default-package-uses))))
         (nodes (unwind-protect
                     (let ((*package* scratch))
                       (funcall (%cl-mcp "CALL-WITH-LENIENT-REAL-PACKAGES" "UTILS/LENIENT-READ")
                                (lambda ()
                                  (funcall (%cl-mcp "PARSE-TOP-LEVEL-FORMS" "CST")
                                           text :source-path file))))
                  (delete-package scratch)))
         (kind (%cl-mcp "CST-NODE-KIND" "CST")))
    (remove-if-not (lambda (n) (eq (funcall kind n) :expr)) nodes)))

;;; ---------------------------------------------------------------------------
;;; By what a form CONTAINS: XPath over the code projection

(defun %top-level-node (node file-node)
  "The child of FILE-NODE that NODE lies within, or NIL."
  (loop for n = node then parent
        for parent = (and n (cd:node-parent n))
        while n
        when (eq parent file-node) return n))

(defun %describe-node (node)
  "NODE, a top-level form, as an ambiguity list names it: its first line,
   past the comments it owns."
  (let* ((s (cd:source-text node))
         (from (%form-offset s)))
    (subseq s from (or (position #\Newline s :start from) (length s)))))

(defun %cl-qualified-tests (address)
  "The CL-qualified name tests of ADDRESS — `pkg::sym', as (PKG . SYM) in
   source order — as CODE-QUERY's grammar reads it
   (PARSER:*CL-QUALIFIED-NAMES*), or NIL; NIL too for an ADDRESS that does
   not parse, which CODE-QUERY then refuses itself."
  (let ((ir (ignore-errors
             (let ((cl-xml-vocabularies/parser:*cl-qualified-names* t))
               (cl-xml-vocabularies/parser:parse-xpath address))))
        (tests '()))
    (labels ((walk (x)
               (when (consp x)
                 (if (and (eq (car x) :cl-qualified) (consp (cdr x)) (stringp (second x)))
                     (push (cons (second x) (third x)) tests)
                     (progn (walk (car x)) (walk (cdr x)))))))
      (walk ir))
    (nreverse tests)))

(defun xpath-forms (file-node address)
  "The top-level forms of FILE-NODE (a lossless code-DOM file element) that
   ADDRESS — an XPath evaluated with FILE-NODE as context — selects a node
   within, in source order. Signals when it selects a value that is not a
   node, the file itself, or a comment or whitespace that lies BETWEEN
   forms (one a form owns, leading it, selects that form).

   Refuses an ADDRESS testing a CL-qualified name, `pkg::sym' (internal record of 2026-11-18):
   a definer's element records no @package — only a call or a symbol does
   (src/code-dom/builder.lisp) — so the test can select only the forms that
   USE the symbol, and an editor addressing `the defun' took its one caller
   silently. A definition is addressed by its pointer, function(pkg::sym);
   what a form contains, by @name."
  (let ((qualified (%cl-qualified-tests address)))
    (when qualified
      (error "address ~S tests ~{~A::~A~^, ~} — in an editor's address a CL-qualified name ~
              can select only the forms that USE the symbol (a definer records no package), ~
              never its definition: address a definition by its pointer, ~
              function(~A::~A), or what a form contains by name, ~
              .//call[@name='~:@(~A~)']"
             address (loop for (p . s) in qualified collect p collect s)
             (car (first qualified)) (cdr (first qualified)) (cdr (first qualified)))))
  (let* ((result (cd:code-query file-node address))
         (hits (if (listp result) result (list result)))
         (forms '()))
    (dolist (hit hits)
      (unless (typep hit '(or cd:code-node cd:code-comment cd:code-text))
        (error "address ~S selects ~S, which is not a node of the code DOM" address hit))
      (let ((top (%top-level-node hit file-node)))
        (cond ((null top)
               (error "address ~S selects the file itself, not a form within it" address))
              ((typep top '(or cd:code-comment cd:code-text))
               (error "address ~S selects a comment or whitespace between forms, not a form"
                      address))
              (t (pushnew top forms)))))
    (sort forms #'< :key (lambda (n) (car (cd:node-byte-span n))))))

(defun resolve-xpath (file address)
  "The start offset, as the editors count it, of the one top-level form in
   FILE that ADDRESS — an XPath over FILE's LOSSLESS code DOM
   (CD:FILE-DOCUMENT, the vocabulary `code-query' and NAME-MATCHES read:
   <head>, comments, @qualifiers, ...) — selects a node within
   (XPATH-FORMS). Until 2026-10-06 the projection was built from the
   editors' CST with FORM-TO-DOM, a second vocabulary with no heads and no
   comments; the lossless DOM's top-level spans agree with the forms."
  (let* ((text (%read-whole-file file))
         (forms (xpath-forms (first (cd:node-children (cd:file-document file))) address)))
    (case (length forms)
      (0 (error "address ~S selects nothing in ~A" address (file-namestring file)))
      (1 (%node-cst-start file text (first forms) (format nil "address ~S" address)))
      (t (error "address ~S reaches ~D top-level forms; narrow it:~%~{  ~A~%~}"
                address (length forms) (mapcar #'%describe-node forms))))))

;;; ---------------------------------------------------------------------------
;;; By what a form DEFINES: a revision-URI pointer

(defparameter +pointer-schemes+
  '("function" "method" "variable" "type" "package" "form" "local")
  "The Lisp schemes of a revision-URI pointer (rev-uri's *LISP-SCHEMES*
   and local()) — the ones that name a definition, so a top-level form.
   lines() is not among them: a line range is not a form.")

(defun pointer-parts (address)
  "ADDRESS's parts when it is a revision-URI pointer every part of which
   names a definition (+POINTER-SCHEMES+), else NIL — which makes it
   XPath. A bare name parses as an XPointer shorthand, no Lisp scheme."
  (let ((parts (ignore-errors (funcall (%rev-uri "%PARTS") address))))
    (and parts
         (every (lambda (p) (member (car p) +pointer-schemes+ :test #'string=)) parts)
         parts)))

(defun %pointer-form-start (text parts)
  "Where the top-level form the first identifying part of PARTS names
   begins in TEXT — XPointer Framework §3.3, left to right, as rev-uri's
   %LISP-PART tries them — or NIL. local(p::outer name) names the
   definition holding that local function, and only when it does hold it.

   A part is matched against EVERY definition (SCAN-DEFINITIONS, so one
   inside a top-level eval-when or progn too), and one that identifies more than one
   is REFUSED, each named by its line: FIND-DEFINITION's last, the
   definition in force, is a reader's answer, and an editor taking it
   edited one of several silently (a redefinition, a #+/#- pair; review
   2026-11-18, internal record of 2026-11-18)."
  (let ((forms (funcall (%rev-uri "SCAN-DEFINITIONS") text))
        (find (%rev-uri "FIND-DEFINITION"))
        (line-of (%rev-uri "%LINE-OF")))
    (flet ((only (part matches)
             (when (rest matches)
               (error "pointer part ~A identifies ~D definitions; an editor takes none of ~
                       several — remove the duplicate, or address one by an XPath:~%~{  ~A~%~}"
                      part (length matches)
                      (mapcar (lambda (f)
                                (let ((s (getf f :start)))
                                  (format nil "line ~D: ~A" (funcall line-of text s)
                                          (subseq text s (or (position #\Newline text :start s)
                                                             (length text))))))
                              matches)))
             (first matches)))
      (dolist (p parts)
        (destructuring-bind (scheme . body) p
          (let ((f (if (string= scheme "local")
                       (let* ((b (string-trim " " body))
                              (sp (position #\Space b :from-end t))
                              (outer (and sp (only (format nil "local(~A)" body)
                                                   (funcall find forms "function" (subseq b 0 sp)
                                                            :all t)))))
                         (and outer
                              (funcall (%rev-uri "%LOCAL-SPAN") text (getf outer :start)
                                       (subseq b (1+ sp)))
                              outer))
                       (only (format nil "~A(~A)" scheme body)
                             (funcall find forms scheme body :all t)))))
            (when f (return (getf f :start)))))))))

(defun resolve-pointer (file address &optional (parts (pointer-parts address)))
  "The start offset, as the editors count it, of the top-level form in
   FILE that the revision-URI pointer ADDRESS identifies. Signals when no
   part identifies anything, or one identifies several (%POINTER-FORM-START)."
  (let* ((text (%read-whole-file file))
         (start (or (%pointer-form-start text parts)
                    (error "pointer ~S identifies nothing in ~A (rev-uri:form-pointers ~
                            lists every form's pointer)"
                           address (file-namestring file)))))
    (%cst-start-containing file text start (format nil "pointer ~S" address))))

;;; ---------------------------------------------------------------------------
;;; Either

(defun %name-tokens (text &key (limit most-positive-fixnum))
  "The Lisp tokens of TEXT at its top level, at most LIMIT of them: a
   parenthesised group, a string, a |barred| symbol and a #\\ character
   are one token each, and ; and #| |# comments are skipped —
   `m :after ((x a) y)' -> (\"m\" \":after\" \"((x a) y)\"). Reads
   names, not code: enough of the reader to find a form's head, name,
   qualifiers and lambda list."
  (let ((tokens '()) (i 0) (n (length text)))
    (labels ((ws-p (c) (member c '(#\Space #\Tab #\Newline #\Return #\Page)))
             (skip-string (j)               ; J at the opening quote
               (loop for k from (1+ j) below n
                     do (case (char text k)
                          (#\\ (incf k))
                          (#\" (return (1+ k))))
                     finally (return n)))
             (skip-bars (j)
               (let ((e (position #\| text :start (1+ j)))) (if e (1+ e) n)))
             (token-end (j)                 ; J at a token's first character
               (let ((depth 0))
                 (loop with k = j
                       while (< k n)
                       do (let ((c (char text k)))
                            (cond ((char= c #\") (setf k (skip-string k)))
                                  ((char= c #\|) (setf k (skip-bars k)))
                                  ((and (char= c #\#) (< (1+ k) n) (char= (char text (1+ k)) #\\))
                                   (setf k (min n (+ k 3))))
                                  ((char= c #\;) (if (plusp depth)
                                                     (setf k (or (position #\Newline text :start k) n))
                                                     (return k)))
                                  ((char= c #\() (incf depth) (incf k))
                                  ((char= c #\))
                                   (if (plusp depth)
                                       (progn (decf depth) (incf k)
                                              (when (zerop depth) (return k)))
                                       (return k)))
                                  ((and (zerop depth) (ws-p c)) (return k))
                                  (t (incf k))))
                       finally (return k)))))
      (loop while (and (< i n) (< (length tokens) limit))
            do (let ((c (char text i)))
                 (cond ((ws-p c) (incf i))
                       ((char= c #\;) (setf i (or (position #\Newline text :start i) n)))
                       ((and (char= c #\#) (< (1+ i) n) (char= (char text (1+ i)) #\|))
                        (setf i (let ((e (search "|#" text :start2 (+ i 2)))) (if e (+ e 2) n))))
                       ((char= c #\)) (incf i))
                       (t (let ((e (max (1+ i) (token-end i))))
                            (push (subseq text i e) tokens)
                            (setf i e)))))))
    (nreverse tokens)))

(defun %local-name (token)
  "TOKEN's name as the code DOM's @name spells it: the symbol name after
   any package marker or `#:', upper case except where |barred| —
   `closer-mop::x' and `#:x' are \"X\", `fn:|floor|' is \"floor\"; a list
   names its first element (a defstruct's `(name (:conc-name ...))'),
   except `(setf x)', which is \"(SETF X)\"."
  (cond
    ((zerop (length token)) "")
    ((char= (char token 0) #\()
     (let ((parts (%name-tokens (subseq token 1 (max 1 (1- (length token)))))))
       (if (and parts (string= (%local-name (first parts)) "SETF"))
           (format nil "(~{~A~^ ~})" (mapcar #'%local-name parts))
           (%local-name (or (first parts) "")))))
    (t
     (let ((local-start 0) (in-bars nil))
       ;; the local part begins after the last package marker outside bars
       (loop for i from 0 below (length token)
             for c = (char token i)
             do (cond ((char= c #\|) (setf in-bars (not in-bars)))
                      ((and (char= c #\:) (not in-bars)) (setf local-start (1+ i)))))
       (with-output-to-string (s)
         (let ((bars nil))
           (loop for c across (subseq token local-start)
                 do (cond ((char= c #\|) (setf bars (not bars)))
                          (bars (write-char c s))
                          (t (write-char (char-upcase c) s))))))))))

(defun %prefix (token)
  "TOKEN's written package prefix — the text before its first package
   marker outside |bars| — as the reader cases it: upper case except where
   barred, bars removed (`fx' -> \"FX\", `|fx|' -> \"fx\"; until internal record of 2026-11-18
   the bars went and the case they kept with them, so `|p|::x' was taken
   for P). \"\" for a keyword or `#:', NIL when it has none."
  (let ((c (let ((in-bars nil))
             (loop for i from 0 below (length token)
                   for ch = (char token i)
                   do (cond ((char= ch #\|) (setf in-bars (not in-bars)))
                            ((and (char= ch #\:) (not in-bars)) (return i)))))))
    (and c
         (with-output-to-string (s)
           (let ((bars nil))
             (loop for ch across (string-right-trim "#" (subseq token 0 c))
                   do (cond ((char= ch #\|) (setf bars (not bars)))
                            (bars (write-char ch s))
                            (t (write-char (char-upcase ch) s)))))))))

(defun %same-package-p (a b &optional reading)
  "Whether package designators A and B, each as the reader cases it
   (%PREFIX), name one package: the same name, or one package by
   FIND-PACKAGE in READING — the package the form is read in, so its
   package-local nicknames first (internal record of 2026-11-18: a source qualifier written
   `fx::' with fx a nickname of the reading package's named nothing
   through the global FIND-PACKAGE) — when the image has READING."
  (or (string= a b)
      (let* ((*package* (or (and reading (find-package reading)) *package*))
             (pa (find-package a))
             (pb (find-package b)))
        (and pa (eq pa pb)))))

(defun %specializer-names (lambda-list-token)
  "The specializers of a written method lambda list, as code-dom names
   them: a class's local name, T for an unspecialized parameter, and the
   normalised text of anything else ((eql 5) -> \"(EQL 5)\")."
  (loop for p in (%name-tokens (subseq lambda-list-token 1 (1- (length lambda-list-token))))
        until (char= (char p 0) #\&)
        collect (if (char= (char p 0) #\()
                    (let ((spec (second (%name-tokens (subseq p 1 (1- (length p)))))))
                      (cond ((null spec) "T")
                            ((char= (char spec 0) #\()
                             (string-upcase (format nil "~{~A~^ ~}" (%name-tokens spec))))
                            (t (%local-name spec))))
                    "T")))

(defun %form-specializer-names (node)
  "NODE's method specializers, read from its params the way
   %SPECIALIZER-NAMES reads a written lambda list."
  (loop for entry in (let ((r (cd:code-query node "for $p in params/* return if ($p/self::call) then (if ($p/*[2]/self::symbol) then string($p/*[2]/@name) else upper-case(normalize-space($p/*[2]))) else if (starts-with(string($p/@name), '&')) then '&' else 'T'")))
                       (if (listp r) r (list r)))
        until (string= entry "&")
        collect entry))

(defun %form-offset (source)
  "Where the form itself begins in SOURCE, a top-level node's lossless
   source text: past the leading whitespace and the ; and #| |# comments
   the node owns. A form's span INCLUDES its leading comments (the code
   DOM's ownership rule), so the span's start is the comment's, not the
   form's — on 2026-10-06 the census found every commented definer
   resolved to a comment."
  (let ((i 0) (n (length source)))
    (loop
      (cond ((>= i n) (return n))
            ((member (char source i) '(#\Space #\Tab #\Newline #\Return #\Page)) (incf i))
            ((char= (char source i) #\;)
             (setf i (or (position #\Newline source :start i) n)))
            ((and (char= (char source i) #\#) (< (1+ i) n) (char= (char source (1+ i)) #\|))
             (setf i (let ((e (search "|#" source :start2 (+ i 2)))) (if e (+ e 2) n))))
            (t (return i))))))

(defun %form-tokens (node &key (limit 4))
  "The first LIMIT tokens of NODE's form — head, name, and what follows —
   as the source writes them, its leading comments skipped."
  (let* ((s (cd:source-text node))
         (form (first (%name-tokens (subseq s (%form-offset s)) :limit 1))))
    (and form (> (length form) 1) (char= (char form 0) #\()
         (%name-tokens (subseq form 1 (1- (length form))) :limit limit))))

(defun %written-name-token (node)
  "The name token of NODE's definition as the source writes it: the token
   after the head."
  (second (%form-tokens node :limit 2)))

(defun %byte-to-char-offset (text byte)
  "The character offset in TEXT (the file decoded as UTF-8) of BYTE, a
   UTF-8 byte offset: code-dom spans count bytes, the editors characters."
  (loop with bytes = 0
        for i from 0 below (length text)
        when (>= bytes byte) return i
        do (incf bytes (let ((c (char-code (char text i))))
                         (cond ((< c #x80) 1) ((< c #x800) 2) ((< c #x10000) 3) (t 4))))
        finally (return (length text))))

(defun %cst-start-containing (file text start what)
  "The editors' start offset of the top-level form whose span contains the
   character offset START — two readers of one text, so by containment, as
   RESOLVE-POINTER maps rev-uri's forms."
  (let* ((cst-start (%cl-mcp "CST-NODE-START" "CST"))
         (cst-end (%cl-mcp "CST-NODE-END" "CST"))
         (node (find-if (lambda (n) (and (<= (funcall cst-start n) start)
                                         (< start (funcall cst-end n))))
                        (file-expressions file text))))
    (unless node
      (error "~A names the form at offset ~D, where the editors read no form" what start))
    (funcall cst-start node)))

(defun %node-cst-start (file text node what)
  "The editors' start offset of the top-level form that NODE, a top-level
   element of FILE's lossless code DOM, is. Its span counts BYTES and
   begins at the comments it owns; the form begins %FORM-OFFSET characters
   past the span's start, mapped onto the editors' CST by containment."
  (%cst-start-containing file text
                         (+ (%byte-to-char-offset text (car (cd:node-byte-span node)))
                            (%form-offset (cd:source-text node)))
                         what))

(defun %written-name-tokens (text form-type)
  "TEXT's name tokens (%NAME-TOKENS): NAME [QUALIFIER ...] [LAMBDA-LIST].
A method written as lisp-outline prints it — `(char-node-charset (node
rx-property) case-insensitive)', the name and the lambda list's ELEMENTS in
one list — is read as name, qualifiers and lambda list: the outline's own
printed form named nothing, and read as one token it named all three
char-node-charset methods (heddle, 2026-10-09). `(setf x)' stays a name."
  (let ((tokens (%name-tokens text)))
    (or (and (string-equal (%local-name form-type) "DEFMETHOD")
             (= (length tokens) 1)
             (char= (char (first tokens) 0) #\()
             (let ((inner (%name-tokens (subseq (first tokens) 1 (1- (length (first tokens)))))))
               (and inner (not (string-equal (%local-name (first inner)) "SETF"))
                    (let* ((quals (loop for tk in (rest inner) while (char= (char tk 0) #\:) collect tk))
                           (elements (nthcdr (length quals) (rest inner))))
                      (append (list (first inner)) quals
                              (list (format nil "(~{~A~^ ~})" elements)))))))
        tokens)))

(defun %form-package (node file-node)
  "The package the nearest IN-PACKAGE before NODE's top-level form in
   FILE-NODE names, as the source writes it, or NIL when none precedes it:
   the package that form is read in, as the code DOM and rev-uri track it."
  (let* ((top (or (%top-level-node node file-node) node))
         (p (cd:code-query top "string((preceding-sibling::*[lower-case(string(head))='in-package'])[last()]/*[not(self::head)]/@name)")))
    (and (plusp (length p)) p)))

(defun name-matches (file-node form-type form-name)
  "The top-level forms of FILE-NODE (a lossless code-DOM file element,
   CD:FILE-DOCUMENT's child) that FORM-TYPE + FORM-NAME names, in source
   order: (values NODES BASE INDEX), BASE being FORM-NAME without its
   `[N]' suffix and INDEX that N or NIL.

   Names are compared as the code DOM names a definition — its <head>,
   @name, @qualifiers and the specializers in its params — not as printed
   strings. cl-mcp's matcher compares SYMBOL-NAMEs and PRIN1s the lambda
   list outside the file's package, so neither
   `closer-mop:compute-effective-slot-definition' nor its lambda list ever
   matched the method in src/xsd/mop.lisp (2026-10-06).

   FORM-NAME is the editors' own syntax: NAME [QUALIFIER ...] [LAMBDA-LIST]
   [`[N]']. A package prefix on NAME must name the package the source
   writes there (or, unprefixed there, the IN-PACKAGE in force where the
   form stands — %FORM-PACKAGE; the file's first one until internal record of 2026-11-18, so a
   form under a second IN-PACKAGE was compared against the wrong package,
   review 2026-11-18 cell 4.4); qualifiers
   and a lambda list narrow a method when they are given. A method may also be
   named as lisp-outline prints it (%WRITTEN-NAME-TOKENS)."
  (multiple-value-bind (base index)
      (let ((m (nth-value 1 (cl-ppcre:scan-to-strings "^(.+?)\\[(\\d+)\\]$" form-name))))
        (if m (values (aref m 0) (parse-integer (aref m 1))) (values form-name nil)))
    (let* ((tokens (%written-name-tokens (string-trim " " base) form-type))
           (name-token (first tokens))
           (quals (loop for tk in (rest tokens)
                        unless (char= (char tk 0) #\() collect (%local-name tk)))
           (lambda-list (find-if (lambda (tk) (char= (char tk 0) #\()) (rest tokens)))
           (prefix (and name-token (char/= (char name-token 0) #\() (%prefix name-token)))
           (want (and name-token (%local-name (string-trim "\"" name-token))))
           (file-package
             (and want
                  (cd:code-query file-node "string((*[lower-case(string(head))='in-package']/*[not(self::head)]/@name)[1])"))))
      (values
       (and want
            (remove-if-not
             (lambda (n)
               (let ((attrs (cd:node-attributes-alist n)))
                 (and (equal (cdr (assoc "name" attrs :test #'string=)) want)
                      (string-equal (%local-name (cd:code-query n "string(head)"))
                                    (%local-name form-type))
                      (or (null prefix) (string= prefix "")
                          (let ((reading (or (%form-package n file-node) file-package)))
                            (%same-package-p prefix
                                             (or (%prefix (or (%written-name-token n) "")) reading)
                                             reading)))
                      (or (null quals)
                          (equal (format nil "~{~A~^ ~}" quals)
                                 (cdr (assoc "qualifiers" attrs :test #'string=))))
                      (or (null lambda-list)
                          (equal (%specializer-names lambda-list)
                                 (%form-specializer-names n))))))
             ;; definers only: a <call>'s @name is its operator. A definer
             ;; inside a #+/#- arm is one too, whichever arm the image's
             ;; features select: the code DOM holds both (2026-10-09)
             (let ((r (cd:code-query file-node "(*|feature/*)[@name][not(self::call)]")))
               (if (listp r) r (list r)))))
       base index))))

(defun %code-dom-definer-p (form-type)
  "True when the code DOM names the definitions of head FORM-TYPE (its
   *DEFINING-FORMS*): a name it matches to nothing then names nothing,
   and is refused rather than left to cl-mcp's matcher (internal record of 2026-11-18)."
  (let ((head (%local-name form-type)))
    (and (find head cd::*defining-forms* :key #'symbol-name :test #'string=) t)))

(defun %near-names (file-node form-type form-name)
  "The first lines of FILE-NODE's FORM-TYPE definitions whose name is
   FORM-NAME's ignoring package and case: what a refusal offers instead."
  (let ((want (%local-name (string-trim "\"" (or (first (%name-tokens form-name :limit 1)) ""))))
        (head (%local-name form-type)))
    (loop for n in (let ((r (cd:code-query file-node "(*|feature/*)[@name][not(self::call)]")))
                     (if (listp r) r (list r)))
          when (and (string-equal (cdr (assoc "name" (cd:node-attributes-alist n) :test #'string=)) want)
                    (string-equal (%local-name (cd:code-query n "string(head)")) head))
            collect (%describe-node (or (%top-level-node n file-node) n)))))

(defun resolve-name (file form-type form-name)
  "The editors' start offset of the top-level FORM-TYPE form in FILE that
   FORM-NAME names (NAME-MATCHES over FILE's lossless code DOM), or NIL
   when the code DOM names no definition of that head (a project's own
   definer, define-x) — the editors then fall back to their own matcher.
   A head the code DOM does name (*DEFINING-FORMS*) matching nothing is
   REFUSED (internal record of 2026-11-18): NIL handed the name to cl-mcp's SYMBOL-NAME
   matcher, which answered `defun other-package::f' and `defun camelcase'
   with an f and a |camelCase| the code DOM had rightly not matched.
   Several matches without an index signal, listing them by what tells
   them apart."
  (let ((text (%read-whole-file file)))
    (multiple-value-bind (matches base index)
        (name-matches (first (cd:node-children (cd:file-document file))) form-type form-name)
      (flet ((start-of (n)
               (%node-cst-start file text n (format nil "~A ~A" form-type form-name))))
        (cond ((and (null matches) (%code-dom-definer-p form-type))
               (error "~A ~A names no form in ~A: the code DOM reads every ~(~A~) of it, ~
                       and cl-mcp's matcher, which compares names without their package ~
                       or case, is not asked~@[ — of that name in another package or case:~%~{  ~A~%~}~]"
                      form-type form-name (file-namestring file) (%local-name form-type)
                      (%near-names (first (cd:node-children (cd:file-document file)))
                                   form-type base)))
              ((null matches) nil)
              (index (if (< index (length matches))
                         (start-of (nth index matches))
                         (error "Index [~D] out of range: ~D ~A form~:P named ~A"
                                index (length matches) form-type base)))
              ((null (rest matches)) (start-of (first matches)))
              (t (error "~D ~A forms are named ~A in ~A; narrow them by qualifiers and ~
                         lambda list, or suffix an index, e.g. ~S:~%~{  ~A~%~}"
                        (length matches) form-type base (file-namestring file)
                        (format nil "~A[0]" base)
                        ;; name, qualifiers and lambda list: what tells them apart
                        (loop for n in matches for i from 0
                              for params = (let ((p (cd:code-query n "params")))
                                             (if (listp p) (first p) p))
                              collect (format nil "[~D] ~A~@[ ~(~A~)~]~@[ ~A~]" i base
                                              (cdr (assoc "qualifiers" (cd:node-attributes-alist n)
                                                          :test #'string=))
                                              (and params (cd:source-text params)))))))))))

(defun %declinable-pointer-p (parts)
  "True when PARTS is one form(TYPE NAME) part whose NAME rev-uri gives no
   symbol to — a list such as (41 \"FLWORExpr\"), which lisp-outline prints
   and rev-uri reads as an anonymous form: RESOLVE then DECLINES it (NIL),
   and the editors' own matcher, which takes the name as printed, answers.
   Every other pointer identifying nothing is refused (internal record of 2026-11-18)."
  (and (= 1 (length parts))
       (string= (car (first parts)) "form")
       (let ((items (funcall (%rev-uri "%BODY-ITEMS") (cdr (first parts)))))
         (and (= 2 (length items))
              (consp (second items))
              (null (funcall (%rev-uri "CANONICAL-SYMBOL") (second items) ""))))))

(defun resolve (file address)
  "The start offset of the one top-level form in FILE that ADDRESS names:
   by identity when ADDRESS is a revision-URI pointer (RESOLVE-POINTER),
   by content when it is an XPath (RESOLVE-XPATH). NIL — the editors'
   protocol for DECLINING — only for a form(TYPE NAME) pointer that
   identifies nothing and whose NAME rev-uri gives no symbol to
   (%DECLINABLE-POINTER-P): the editors' matcher answers it as printed. A
   refusal is final: the editors no longer retry it as a name (internal record of 2026-11-18)."
  (let ((parts (pointer-parts address)))
    (cond ((and parts (%declinable-pointer-p parts)
                (null (%pointer-form-start (%read-whole-file file) parts)))
           nil)
          (parts (resolve-pointer file address parts))
          ;; a pointer of line ranges only: rev-uri's, but it names text
          ((let ((raw (ignore-errors (funcall (%rev-uri "%PARTS") address))))
             (and raw (every (lambda (p) (string= (car p) "lines")) raw)))
           (error "~S names a line range, not a form: address a form by a definition ~
                   pointer (function(pkg::f), form(3), ...) or by an XPath" address))
          (t (resolve-xpath file address)))))

;;; ---------------------------------------------------------------------------
;;; Register with ai-interact-mcp's structure editors when they are present.

(let ((s (and (find-package "AI-INTERACT-MCP")
              (find-symbol "*FORM-ADDRESS-RESOLVER*" "AI-INTERACT-MCP"))))
  (when s (setf (symbol-value s) 'resolve)))

;; ... and as its *FORM-NAME-RESOLVER*: form-type + form-name through the
;; code DOM first, the editors' own matcher when RESOLVE-NAME answers NIL
(let ((s (and (find-package "AI-INTERACT-MCP")
              (find-symbol "*FORM-NAME-RESOLVER*" "AI-INTERACT-MCP"))))
  (when s (setf (symbol-value s) 'resolve-name)))
